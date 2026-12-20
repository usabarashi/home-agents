{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.GitHub.WorkspaceState
  ( BaseManifest (..)
  , saveBaseManifest
  , loadBaseManifest
  , maxBaseManifestBytes
  ) where

import Control.Exception (IOException, bracket, mask, onException, try)
import Control.Monad (void)
import Data.Aeson (FromJSON (..), ToJSON (..), eitherDecodeStrict', encode, object, withObject, (.:), (.:?), (.=))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Map.Strict (Map)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (UTCTime)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Foreign.C (CInt (..), CString, withCString)
import Foreign.C.Error (throwErrnoIfMinus1_)
import HomeAgents.GitHub.Snapshot (BaseFile (..))
import HomeAgents.Types (TaskId, TaskPullRequestBinding, mkTaskId, taskIdText)
import System.Directory (createDirectoryIfMissing, makeAbsolute)
import System.FilePath (isAbsolute, splitDirectories, (</>))
import System.IO (Handle, hClose)
import System.IO.Error (isAlreadyExistsError, isDoesNotExistError)
import System.Posix.Files (FileStatus, fileSize, getFdStatus, isDirectory, isRegularFile, linkCount, setFdMode)
import System.Posix.IO (OpenFileFlags (..), OpenMode (ReadOnly, WriteOnly), closeFd, defaultFileFlags, fdToHandle, openFd, openFdAt)
import qualified System.Posix.IO.ByteString as PIO
import System.Posix.Process (getProcessID)
import System.Posix.Types (CMode (..), Fd (..), ProcessID)
import System.Posix.Unistd (fileSynchronise)

foreign import ccall unsafe "mkdirat" c_mkdirat :: CInt -> CString -> CMode -> IO CInt

foreign import ccall unsafe "renameat" c_renameat :: CInt -> CString -> CInt -> CString -> IO CInt

foreign import ccall unsafe "unlinkat" c_unlinkat :: CInt -> CString -> CInt -> IO CInt

maxBaseManifestBytes :: Int
maxBaseManifestBytes = 1024 * 1024

data BaseManifest = BaseManifest
  { manifestTaskId :: TaskId
  , manifestRepositoryId :: Integer
  , manifestBaseSha :: Text
  , manifestPullRequest :: Maybe TaskPullRequestBinding
  , manifestCapturedAt :: UTCTime
  , manifestFiles :: Map Text BaseFile
  }
  deriving stock (Eq, Show)

instance ToJSON BaseFile where
  toJSON file = object ["executable" .= baseExecutable file, "digest" .= baseDigest file]

instance FromJSON BaseFile where
  parseJSON = withObject "BaseFile" $ \objectValue ->
    BaseFile <$> objectValue .: "executable" <*> objectValue .: "digest"

instance ToJSON BaseManifest where
  toJSON manifest =
    object
      [ "task_id" .= taskIdText (manifestTaskId manifest)
      , "repository_id" .= manifestRepositoryId manifest
      , "base_sha" .= manifestBaseSha manifest
      , "pull_request" .= manifestPullRequest manifest
      , "captured_at" .= manifestCapturedAt manifest
      , "files" .= manifestFiles manifest
      ]

instance FromJSON BaseManifest where
  parseJSON = withObject "BaseManifest" $ \objectValue -> do
    rawTaskId <- objectValue .: "task_id"
    taskIdValue <- case mkTaskId rawTaskId of
      Left err -> fail (show err)
      Right parsed -> pure parsed
    repositoryId <- objectValue .: "repository_id"
    BaseManifest taskIdValue repositoryId
      <$> objectValue .: "base_sha"
      <*> objectValue .:? "pull_request"
      <*> objectValue .: "captured_at"
      <*> objectValue .: "files"

baseManifestName :: TaskId -> FilePath
baseManifestName tid = T.unpack (taskIdText tid) <> ".json"

saveBaseManifest :: FilePath -> BaseManifest -> IO (Either Text ())
saveBaseManifest stateRoot manifest = mask $ \restore -> do
  let targetName = baseManifestName (manifestTaskId manifest)
      bytes = BL.toStrict (encode manifest)
  result <- try $ do
    createDirectoryIfMissing True stateRoot
    rootFd <- openAbsoluteDirectory stateRoot
    bracket (pure rootFd) closeFd $ \rootDirectory -> do
      directoryFd <- openOrCreateBaseDirectory rootDirectory
      bracket (pure directoryFd) closeFd $ \baseFd -> restore $ do
        setFdMode baseFd 0o700
        pid <- getProcessID
        now <- getPOSIXTime
        created <- createTemp baseFd targetName pid (floor (now * 1000000) :: Integer) 0
        case created of
          Left exception -> ioError exception
          Right (tempName, tempFd) -> do
            let cleanup = do
                  void (try (closeFd tempFd) :: IO (Either IOException ()))
                  void (try (unlinkAt baseFd tempName) :: IO (Either IOException ()))
            written <- try (restore (writeAllFd tempFd bytes >> fileSynchronise tempFd)) `onException` cleanup :: IO (Either IOException ())
            case written of
              Left exception -> throwIO' exception
              Right () -> do
                closed <- try (closeFd tempFd) `onException` cleanup :: IO (Either IOException ())
                case closed of
                  Left exception -> throwIO' exception
                  Right () -> pure ()
                renamed <- try (renameAt baseFd tempName targetName) `onException` cleanup :: IO (Either IOException ())
                case renamed of
                  Left exception -> throwIO' exception
                  Right () -> do
                    synced <- try (fileSynchronise baseFd) `onException` cleanup :: IO (Either IOException ())
                    case synced of
                      Left exception -> throwIO' exception
                      Right () -> pure ()
  case result of
    Left (_ :: IOException) -> pure (Left "base_manifest_write_failed")
    Right () -> pure (Right ())
  where
    throwIO' exception = ioError (userError (show exception))

openOrCreateBaseDirectory :: Fd -> IO Fd
openOrCreateBaseDirectory rootFd = do
  opened <- try (openFdAt (Just rootFd) "base" ReadOnly directoryFlags) :: IO (Either IOException Fd)
  case opened of
    Right fd -> pure fd
    Left err
      | isDoesNotExistError err -> do
          mkdirAt rootFd "base" 0o700
          result <- try (openFdAt (Just rootFd) "base" ReadOnly directoryFlags) :: IO (Either IOException Fd)
          either ioError pure result
      | otherwise -> ioError err

loadBaseManifest :: FilePath -> TaskId -> IO (Either Text BaseManifest)
loadBaseManifest stateRoot tid = do
  opened <- try (openAbsoluteDirectory (stateRoot </> "base")) :: IO (Either IOException Fd)
  case opened of
    Left err
      | isDoesNotExistError err -> pure (Left "base_manifest_missing")
      | otherwise -> pure (Left "base_manifest_unreadable")
    Right baseFd -> bracket (pure baseFd) closeFd $ \directoryFd -> do
      fileResult <- try (openFdAt (Just directoryFd) (baseManifestName tid) ReadOnly defaultFileFlags {nofollow = True, cloexec = True, nonBlock = True}) :: IO (Either IOException Fd)
      case fileResult of
        Left err
          | isDoesNotExistError err -> pure (Left "base_manifest_missing")
          | otherwise -> pure (Left "base_manifest_unreadable")
        Right fd -> bracket (pure fd) closeFd $ \fileFd -> do
          statusResult <- try (getFdStatus fileFd) :: IO (Either IOException FileStatus)
          case statusResult of
            Left _ -> pure (Left "base_manifest_unreadable")
            Right status
              | not (isRegularFile status) || linkCount status /= 1 -> pure (Left "base_manifest_unreadable")
              | fileSize status > fromIntegral maxBaseManifestBytes -> pure (Left "base_manifest_invalid")
              | otherwise -> do
                  handleResult <- try (fdToHandle fileFd) :: IO (Either IOException Handle)
                  case handleResult of
                    Left _ -> pure (Left "base_manifest_unreadable")
                    Right handle -> do
                      bytesResult <- try (bracket (pure handle) hClose (\h -> BS.hGet h (maxBaseManifestBytes + 1))) :: IO (Either IOException BS.ByteString)
                      pure $ case bytesResult of
                        Left _ -> Left "base_manifest_unreadable"
                        Right bytes
                          | BS.length bytes > maxBaseManifestBytes -> Left "base_manifest_invalid"
                          | otherwise -> case eitherDecodeStrict' bytes of
                              Left _ -> Left "base_manifest_invalid"
                              Right manifest
                                | manifestTaskId manifest /= tid -> Left "base_manifest_mismatch"
                                | otherwise -> Right manifest

openAbsoluteDirectory :: FilePath -> IO Fd
openAbsoluteDirectory rawPath = do
  path <- if isAbsolute rawPath then pure rawPath else makeAbsolute rawPath
  let components = filter (/= "/") (splitDirectories path)
  rootFd <- openFd "/" ReadOnly directoryFlags
  walk rootFd components
  where
    walk fd [] = checkDirectory fd
    walk fd (part : rest) = do
      nextResult <- try (openFdAt (Just fd) part ReadOnly directoryFlags) :: IO (Either IOException Fd)
      void (try (closeFd fd) :: IO (Either IOException ()))
      case nextResult of
        Left err -> ioError err
        Right next -> walk next rest
    checkDirectory fd = do
      status <- getFdStatus fd
      if isDirectory status
        then pure fd
        else closeFd fd >> ioError (userError "base manifest path is not a directory")

createTemp :: Fd -> FilePath -> ProcessID -> Integer -> Int -> IO (Either IOException (FilePath, Fd))
createTemp directory targetName pid timestamp attempt = do
  let name = "." <> targetName <> ".tmp-" <> show pid <> "-" <> show timestamp <> "-" <> show attempt
  opened <- try (openFdAt (Just directory) name WriteOnly defaultFileFlags {creat = Just 0o600, exclusive = True, nofollow = True, cloexec = True, trunc = True}) :: IO (Either IOException Fd)
  case opened of
    Right fd -> do
      setFdMode fd 0o600
      pure (Right (name, fd))
    Left err
      | isAlreadyExistsError err && attempt < 16 -> createTemp directory targetName pid timestamp (attempt + 1)
      | otherwise -> pure (Left err)

writeAllFd :: Fd -> BS.ByteString -> IO ()
writeAllFd fd bytes = go bytes
  where
    go remaining
      | BS.null remaining = pure ()
      | otherwise = do
          written <- PIO.fdWrite fd remaining
          if written <= 0
            then ioError (userError "base manifest write made no progress")
            else go (BS.drop (fromIntegral written) remaining)

renameAt :: Fd -> FilePath -> FilePath -> IO ()
renameAt directory oldName newName =
  withCString oldName $ \oldPath ->
    withCString newName $ \newPath ->
      throwErrnoIfMinus1_ "renameat" (c_renameat (fdNumber directory) oldPath (fdNumber directory) newPath)

mkdirAt :: Fd -> FilePath -> CMode -> IO ()
mkdirAt directory name mode =
  withCString name $ \path ->
    throwErrnoIfMinus1_ "mkdirat" (c_mkdirat (fdNumber directory) path mode)

unlinkAt :: Fd -> FilePath -> IO ()
unlinkAt directory name =
  withCString name $ \path ->
    throwErrnoIfMinus1_ "unlinkat" (c_unlinkat (fdNumber directory) path 0)

fdNumber :: Fd -> CInt
fdNumber (Fd fd) = fd

directoryFlags :: OpenFileFlags
directoryFlags = defaultFileFlags {directory = True, nofollow = True, cloexec = True}
