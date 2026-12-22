{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.Workspace
  ( WorkspaceEntry (..)
  , WorkspaceEntryKind (..)
  , WorkspaceFile (..)
  , WorkspaceError (..)
  , maxWorkspaceFileBytes
  , maxWorkspaceEntries
  , maxWorkspacePathBytes
  , maxWorkspacePathComponents
  , listWorkspace
  , listWorkspaceFd
  , readWorkspaceFile
  , readWorkspaceFileFd
  , saveWorkspaceFile
  , saveWorkspaceFileFd
  ) where

import Control.Exception (IOException, bracket, mask, onException, try)
import Control.Monad (forM, void)
import qualified Data.ByteString as BS
import Data.Bits ((.&.))
import Data.List (sortOn)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock.POSIX (getPOSIXTime)
import Foreign.C.Error (Errno (..), eLOOP, eNOENT, eNOTDIR, throwErrnoIfMinus1_)
import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CChar, CInt (..), CSize (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (peek)
import GHC.IO.Exception (ioe_errno)
import System.FilePath (isAbsolute, splitDirectories, (</>))
import System.IO (IOMode (ReadMode), withBinaryFile)
import System.IO.Error (isEOFError)
import System.Posix.Files (FileStatus, fileMode, fileSize, getFdStatus, isDirectory, isRegularFile, linkCount, setFdMode)
import System.Posix.IO
  ( OpenFileFlags (..)
  , OpenMode (ReadOnly, WriteOnly)
  , closeFd
  , defaultFileFlags
  , dup
  , openFd
  , openFdAt
  )
import qualified System.Posix.IO.ByteString as PIO
import System.Posix.Process (getProcessID)
import System.Posix.Types (Fd)

maxWorkspaceFileBytes :: Int
maxWorkspaceFileBytes = 96 * 1024

maxWorkspaceEntries :: Int
maxWorkspaceEntries = 500

maxWorkspacePathBytes :: Int
maxWorkspacePathBytes = 4096

maxWorkspacePathComponents :: Int
maxWorkspacePathComponents = 64

data WorkspaceEntryKind = WorkspaceFileEntry | WorkspaceDirectoryEntry
  deriving stock (Eq, Show)

data WorkspaceEntry = WorkspaceEntry
  { workspaceEntryName :: Text
  , workspaceEntryPath :: Text
  , workspaceEntryKind :: WorkspaceEntryKind
  , workspaceEntrySize :: Maybe Int
  }
  deriving stock (Eq, Show)

data WorkspaceFile = WorkspaceFile
  { workspaceFilePath :: Text
  , workspaceFileContent :: Text
  , workspaceFileSize :: Int
  }
  deriving stock (Eq, Show)

data WorkspaceError
  = WorkspaceInvalidPath
  | WorkspaceMissing
  | WorkspaceNotRegular
  | WorkspaceTooLarge
  | WorkspaceListingTooLarge
  | WorkspaceNotText
  | WorkspaceConflict
  | WorkspaceIO String
  deriving stock (Eq, Show)

foreign import ccall unsafe "renameat"
  c_renameat :: CInt -> CString -> CInt -> CString -> IO CInt

foreign import ccall unsafe "unlinkat"
  c_unlinkat :: CInt -> CString -> CInt -> IO CInt

foreign import ccall unsafe "fsync"
  c_fsync :: CInt -> IO CInt

foreign import ccall unsafe "home_agents_list_dir"
  c_list_dir :: CInt -> Ptr CSize -> CSize -> Ptr CInt -> IO (Ptr CChar)

foreign import ccall unsafe "home_agents_free"
  c_list_dir_free :: Ptr CChar -> IO ()

listWorkspace :: FilePath -> Text -> IO (Either WorkspaceError [WorkspaceEntry])
listWorkspace root rawPath =
  withRoot root $ \rootFd -> listWorkspaceFd rootFd rawPath

listWorkspaceFd :: Fd -> Text -> IO (Either WorkspaceError [WorkspaceEntry])
listWorkspaceFd rootFd rawPath =
  case validatePath rawPath of
    Left err -> pure (Left err)
    Right components -> mask $ \restore -> do
      walked <- openDirectory rootFd components
      case walked of
        Left err -> pure (Left err)
        Right directoryFd ->
          bracket (pure directoryFd) closeFd $ \fd -> restore $ do
            result <- try (listEntries fd components) :: IO (Either IOException (Either WorkspaceError [WorkspaceEntry]))
            pure $ case result of
              Left exception -> Left (WorkspaceIO (show exception))
              Right value -> value

readWorkspaceFile :: FilePath -> Text -> IO (Either WorkspaceError WorkspaceFile)
readWorkspaceFile root rawPath =
  withRoot root $ \rootFd -> readWorkspaceFileFd rootFd rawPath

readWorkspaceFileFd :: Fd -> Text -> IO (Either WorkspaceError WorkspaceFile)
readWorkspaceFileFd rootFd rawPath =
  case validatePathAndFile rawPath of
    Left err -> pure (Left err)
    Right pathComponents -> mask $ \restore -> do
      opened <- openParent rootFd pathComponents
      case opened of
        Left err -> pure (Left err)
        Right (parentFd, name) ->
          bracket (pure parentFd) closeFd $ \fd -> restore $ do
            result <- try (readFileAt fd name rawPath) :: IO (Either IOException (Either WorkspaceError WorkspaceFile))
            pure $ case result of
              Left exception -> Left (WorkspaceIO (show exception))
              Right value -> value
  where
    validatePathAndFile value =
      case validatePath value of
        Left err -> Left err
        Right components -> validateFile components >> Right components

saveWorkspaceFile :: FilePath -> Text -> Text -> Text -> IO (Either WorkspaceError WorkspaceFile)
saveWorkspaceFile root rawPath expected content =
  withRoot root $ \rootFd -> saveWorkspaceFileFd rootFd rawPath expected content

saveWorkspaceFileFd :: Fd -> Text -> Text -> Text -> IO (Either WorkspaceError WorkspaceFile)
saveWorkspaceFileFd rootFd rawPath expected content =
  case validatePath rawPath >>= \components -> validateFile components >> Right components of
    Left err -> pure (Left err)
    Right pathComponents -> mask $ \restore -> do
      let bytes = TE.encodeUtf8 content
          expectedBytes = TE.encodeUtf8 expected
      if BS.length bytes > maxWorkspaceFileBytes
        then pure (Left WorkspaceTooLarge)
        else
          if T.any (== '\NUL') content
            then pure (Left WorkspaceNotText)
            else do
              opened <- openParent rootFd pathComponents
              case opened of
                Left err -> pure (Left err)
                Right (parentFd, name) ->
                  bracket (pure parentFd) closeFd $ \fd -> restore $ do
                    result <- try (saveFileAt fd name rawPath expectedBytes bytes) :: IO (Either IOException (Either WorkspaceError WorkspaceFile))
                    pure $ case result of
                      Left exception -> Left (WorkspaceIO (show exception))
                      Right value -> value

validatePath :: Text -> Either WorkspaceError [FilePath]
validatePath raw
  | T.null raw = Right []
  | T.any (== '\NUL') raw || isAbsolute (T.unpack raw) || BS.length (TE.encodeUtf8 raw) > maxWorkspacePathBytes = Left WorkspaceInvalidPath
  | otherwise =
      let components = splitPath raw
       in if length components > maxWorkspacePathComponents || any invalidComponent components || any isGitDirectory components
            then Left WorkspaceInvalidPath
            else Right components

validateFile :: [FilePath] -> Either WorkspaceError ()
validateFile components =
  if null components || any invalidComponent components || any isGitDirectory components
    then Left WorkspaceInvalidPath
    else Right ()

splitPath :: Text -> [FilePath]
splitPath raw = filter (not . null) (splitDirectories (T.unpack raw))

invalidComponent :: FilePath -> Bool
invalidComponent component =
  null component || component == "." || component == ".." || any (== '\NUL') component || BS.length (TE.encodeUtf8 (T.pack component)) > 255

isGitDirectory :: FilePath -> Bool
isGitDirectory component = T.toLower (T.pack component) == ".git"

withRoot :: FilePath -> (Fd -> IO (Either WorkspaceError a)) -> IO (Either WorkspaceError a)
withRoot root action =
  mask $ \restore -> do
    opened <- try (openFd root ReadOnly defaultFileFlags {directory = True, nofollow = True}) :: IO (Either IOException Fd)
    case opened of
      Left err -> pure (Left (openError err))
      Right fd -> bracket (pure fd) closeFd (restore . action)

openDirectory :: Fd -> [FilePath] -> IO (Either WorkspaceError Fd)
openDirectory rootFd components = do
  walked <- walk rootFd components
  case walked of
    Left err -> pure (Left err)
    Right fd -> do
      statusResult <- try (getFdStatus fd) :: IO (Either IOException FileStatus)
      case statusResult of
        Left err -> closeFd fd >> pure (Left (ioFailure err))
        Right status ->
          if isDirectory status
            then pure (Right fd)
            else closeFd fd >> pure (Left WorkspaceNotRegular)
  where
    walk parent [] = tryOpenDirectoryAt parent "."
    walk parent (component : rest) = mask $ \restore -> do
      next <- tryOpenDirectoryAt parent component
      case next of
        Left err -> pure (Left err)
        Right fd ->
          if null rest
            then pure (Right fd)
            else do
              nested <- restore (walk fd rest) `onException` closeFd fd
              closeFd fd
              pure nested

openParent :: Fd -> [FilePath] -> IO (Either WorkspaceError (Fd, FilePath))
openParent rootFd components =
  case reverse components of
    [] -> pure (Left WorkspaceInvalidPath)
    name : reversedParents -> walk rootFd (reverse reversedParents) name
  where
    walk parent [] name = do
      duplicated <- try (dup parent) :: IO (Either IOException Fd)
      pure $ case duplicated of
        Left err -> Left (ioFailure err)
        Right fd -> Right (fd, name)
    walk parent (component : rest) name = mask $ \restore -> do
      next <- tryOpenDirectoryAt parent component
      case next of
        Left err -> pure (Left err)
        Right fd -> do
          result <- restore (walk fd rest name) `onException` closeFd fd
          closeFd fd
          pure result

tryOpenDirectoryAt :: Fd -> FilePath -> IO (Either WorkspaceError Fd)
tryOpenDirectoryAt parent name = do
  opened <- try (openFdAt (Just parent) name ReadOnly defaultFileFlags {directory = True, nofollow = True}) :: IO (Either IOException Fd)
  pure (either (Left . openError) Right opened)

openError :: IOException -> WorkspaceError
openError err
  | isMissingErrno err = WorkspaceMissing
  | otherwise = ioFailure err

isMissingErrno :: IOException -> Bool
isMissingErrno err =
  case ioe_errno err of
    Nothing -> False
    Just code -> code == unErrno eNOENT || code == unErrno eNOTDIR || code == unErrno eLOOP

unErrno :: Errno -> CInt
unErrno (Errno code) = code

ioFailure :: IOException -> WorkspaceError
ioFailure = WorkspaceIO . show

readFileAt :: Fd -> FilePath -> Text -> IO (Either WorkspaceError WorkspaceFile)
readFileAt parent name rawPath =
  fmap (fmap fst) (readFileAtWithStatus parent name rawPath)

readFileAtWithStatus :: Fd -> FilePath -> Text -> IO (Either WorkspaceError (WorkspaceFile, FileStatus))
readFileAtWithStatus parent name rawPath =
  mask $ \restore -> do
    opened <- try (openFdAt (Just parent) name ReadOnly defaultFileFlags {nofollow = True, nonBlock = True}) :: IO (Either IOException Fd)
    case opened of
      Left err -> pure (Left (openError err))
      Right fd ->
        bracket (pure fd) closeFd $ \fd' -> restore $ do
          statusResult <- try (getFdStatus fd') :: IO (Either IOException FileStatus)
          case statusResult of
            Left err -> pure (Left (ioFailure err))
            Right status
              | not (isRegularFile status) || linkCount status /= 1 -> pure (Left WorkspaceNotRegular)
              | fileSize status > fromIntegral maxWorkspaceFileBytes -> pure (Left WorkspaceTooLarge)
              | otherwise -> do
                  bytesResult <- try (readBoundedFd fd' (maxWorkspaceFileBytes + 1)) :: IO (Either IOException BS.ByteString)
                  case bytesResult of
                    Left err -> pure (Left (ioFailure err))
                    Right bytes
                      | BS.length bytes > maxWorkspaceFileBytes -> pure (Left WorkspaceTooLarge)
                      | otherwise -> case TE.decodeUtf8' bytes of
                          Left _ -> pure (Left WorkspaceNotText)
                          Right content
                            | T.any (== '\NUL') content -> pure (Left WorkspaceNotText)
                            | otherwise -> pure (Right (WorkspaceFile rawPath content (BS.length bytes), status))


readBoundedFd :: Fd -> Int -> IO BS.ByteString
readBoundedFd fd limit = go 0 []
  where
    go total chunks
      | total >= limit = pure (BS.concat (reverse chunks))
      | otherwise = do
          chunkResult <- try (PIO.fdRead fd (fromIntegral (limit - total))) :: IO (Either IOException BS.ByteString)
          case chunkResult of
            Left err
              | isEOFError err -> pure (BS.concat (reverse chunks))
              | otherwise -> ioError err
            Right chunk
              | BS.null chunk -> pure (BS.concat (reverse chunks))
              | otherwise -> go (total + BS.length chunk) (chunk : chunks)

saveFileAt :: Fd -> FilePath -> Text -> BS.ByteString -> BS.ByteString -> IO (Either WorkspaceError WorkspaceFile)
saveFileAt parent name rawPath expected bytes = do
  current <- readFileAtWithStatus parent name rawPath
  case current of
    Left err -> pure (Left err)
    Right (file, status)
      | TE.encodeUtf8 (workspaceFileContent file) /= expected -> pure (Left WorkspaceConflict)
      | otherwise -> mask $ \restore -> do
          created <- createTempFile parent
          case created of
            Left err -> pure (Left err)
            Right (tempPath, tempFd) -> writeAndReplace restore parent name rawPath expected bytes status tempPath tempFd

writeAndReplace :: (forall a. IO a -> IO a) -> Fd -> FilePath -> Text -> BS.ByteString -> BS.ByteString -> FileStatus -> FilePath -> Fd -> IO (Either WorkspaceError WorkspaceFile)
writeAndReplace restore parent name rawPath expected bytes status tempPath tempFd = do
  let cleanup = do
        _ <- try (closeFd tempFd) :: IO (Either IOException ())
        removeTemp parent tempPath
  written <- (try (restore (writeAllFd tempFd status bytes)) :: IO (Either IOException ())) `onException` cleanup
  case written of
    Left _ -> cleanup >> pure (Left (WorkspaceIO "cannot write temporary file"))
    Right () -> do
      closed <- try (closeFd tempFd) :: IO (Either IOException ())
      case closed of
        Left _ -> removeTemp parent tempPath >> pure (Left (WorkspaceIO "cannot close temporary file"))
        Right () -> verifyBeforeReplace restore parent name rawPath expected bytes tempPath

verifyBeforeReplace :: (forall a. IO a -> IO a) -> Fd -> FilePath -> Text -> BS.ByteString -> BS.ByteString -> FilePath -> IO (Either WorkspaceError WorkspaceFile)
verifyBeforeReplace restore parent name rawPath expected bytes tempPath = do
  recheck <- readFileAtWithStatus parent name rawPath
  case recheck of
    Left _ -> removeTemp parent tempPath >> pure (Left WorkspaceConflict)
    Right (currentAgain, _)
      | TE.encodeUtf8 (workspaceFileContent currentAgain) /= expected ->
          removeTemp parent tempPath >> pure (Left WorkspaceConflict)
      | otherwise -> replaceAndSync restore parent name rawPath bytes tempPath

replaceAndSync :: (forall a. IO a -> IO a) -> Fd -> FilePath -> Text -> BS.ByteString -> FilePath -> IO (Either WorkspaceError WorkspaceFile)
replaceAndSync restore parent name rawPath bytes tempPath = do
  renamed <- (try (restore (renameAt parent tempPath name)) :: IO (Either IOException ())) `onException` removeTemp parent tempPath
  case renamed of
    Left _ -> removeTemp parent tempPath >> pure (Left (WorkspaceIO "cannot replace workspace file"))
    Right () -> do
      synced <- try (restore (syncFd parent)) :: IO (Either IOException ())
      case synced of
        Left _ -> pure (Left (WorkspaceIO "cannot sync workspace directory"))
        Right () -> pure (Right (WorkspaceFile rawPath (either (const "") id (TE.decodeUtf8' bytes)) (BS.length bytes)))

writeAllFd :: Fd -> FileStatus -> BS.ByteString -> IO ()
writeAllFd fd status bytes = do
  writeBytesFd fd bytes
  setFdMode fd (fileMode status .&. 0o777)
  throwErrnoIfMinus1_ "fsync" (c_fsync (fromIntegral fd))

writeBytesFd :: Fd -> BS.ByteString -> IO ()
writeBytesFd fd bytes
  | BS.null bytes = pure ()
  | otherwise = do
      written <- PIO.fdWrite fd bytes
      if written <= 0
        then ioError (userError "short write")
        else writeBytesFd fd (BS.drop (fromIntegral written) bytes)

renameAt :: Fd -> FilePath -> FilePath -> IO ()
renameAt parent from to =
  withCString from $ \fromPath ->
    withCString to $ \toPath ->
      throwErrnoIfMinus1_ "renameat" (c_renameat (fromIntegral parent) fromPath (fromIntegral parent) toPath)

unlinkAt :: Fd -> FilePath -> IO ()
unlinkAt parent path =
  withCString path $ \pathC ->
    throwErrnoIfMinus1_ "unlinkat" (c_unlinkat (fromIntegral parent) pathC 0)

removeTemp :: Fd -> FilePath -> IO ()
removeTemp parent path = void (try (unlinkAt parent path) :: IO (Either IOException ()))

syncFd :: Fd -> IO ()
syncFd fd = throwErrnoIfMinus1_ "fsync" (c_fsync (fromIntegral fd))

createTempFile :: Fd -> IO (Either WorkspaceError (FilePath, Fd))
createTempFile parent = attempt (3 :: Int)
  where
    attempt remaining
      | remaining <= 0 = pure (Left (WorkspaceIO "cannot create temporary file"))
      | otherwise = do
          tempPathResult <- tempFileName
          case tempPathResult of
            Left err -> pure (Left err)
            Right tempPath -> do
              created <- try (openFdAt (Just parent) tempPath WriteOnly defaultFileFlags {creat = Just 0o600, exclusive = True, nofollow = True, trunc = True}) :: IO (Either IOException Fd)
              case created of
                Left _ -> attempt (remaining - 1)
                Right fd -> pure (Right (tempPath, fd))

tempFileName :: IO (Either WorkspaceError FilePath)
tempFileName = do
  randomResult <- try (withBinaryFile "/dev/urandom" ReadMode (\handle -> BS.hGet handle 8)) :: IO (Either IOException BS.ByteString)
  case randomResult of
    Right bytes
      | BS.length bytes == 8 -> do
          pid <- getProcessID
          now <- getPOSIXTime
          pure (Right (".home-agents-save-" <> hexBytes bytes <> "-" <> show pid <> "-" <> show (floor (now * 1000000) :: Integer)))
    _ -> pure (Left (WorkspaceIO "cannot generate temporary file name"))

hexBytes :: BS.ByteString -> String
hexBytes = concatMap byteHex . BS.unpack
  where
    byteHex byte =
      let (high, low) = byte `divMod` 16
       in [hexDigit high, hexDigit low]
    hexDigit value
      | value < 10 = toEnum (fromEnum '0' + fromIntegral value)
      | otherwise = toEnum (fromEnum 'a' + fromIntegral value - 10)

listEntries :: Fd -> [FilePath] -> IO (Either WorkspaceError [WorkspaceEntry])
listEntries fd parentPath = mask $ \restore -> do
  copied <- dup fd
  namesResult <- alloca $ \lengthPtr ->
    alloca $ \overflowPtr -> do
      pointer <- c_list_dir (fromIntegral copied) lengthPtr (fromIntegral (maxWorkspaceEntries + 1)) overflowPtr
      if pointer == nullPtr
        then pure (Left (WorkspaceIO "cannot list workspace directory"))
        else bracket (pure pointer) c_list_dir_free $ \ptr -> restore $ do
          lengthValue <- peek lengthPtr
          overflowed <- peek overflowPtr
          bytes <- BS.packCStringLen (ptr, fromIntegral lengthValue)
          if overflowed /= 0
            then pure (Left WorkspaceListingTooLarge)
            else pure (Right (filter (not . BS.null) (BS.split 0 bytes)))
  case namesResult of
    Left err -> pure (Left err)
    Right rawNames -> do
      let names = [name | raw <- rawNames, Right name <- [TE.decodeUtf8' raw]]
      entries <- fmap concat $ forM (take (maxWorkspaceEntries + 1) names) $ \nameText ->
        let name = T.unpack nameText
         in if name == "." || name == ".." || isGitDirectory name
          then pure []
          else do
            entry <- try (openFdAt (Just fd) name ReadOnly defaultFileFlags {nofollow = True, nonBlock = True}) :: IO (Either IOException Fd)
            case entry of
              Left _ -> pure []
              Right entryFd -> bracket (pure entryFd) closeFd $ \entryFd' -> restore $ do
                statusResult <- try (getFdStatus entryFd') :: IO (Either IOException FileStatus)
                case statusResult of
                  Left _ -> pure []
                  Right status -> do
                    let relative = T.pack (joinPath (parentPath <> [name]))
                    if isDirectory status
                      then pure [WorkspaceEntry nameText relative WorkspaceDirectoryEntry Nothing]
                      else if isRegularFile status && linkCount status == 1
                        then pure [WorkspaceEntry nameText relative WorkspaceFileEntry (Just (fromIntegral (fileSize status)))]
                        else pure []
      if length entries > maxWorkspaceEntries
        then pure (Left WorkspaceListingTooLarge)
        else pure (Right (sortOn (T.toLower . workspaceEntryName) entries))

joinPath :: [FilePath] -> FilePath
joinPath [] = ""
joinPath components = foldr1 (</>) components
