{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE OverloadedStrings #-}

module InnerLoop.Workspace
  ( WorkspaceEntry (..)
  , WorkspaceEntryKind (..)
  , WorkspaceFile (..)
  , WorkspaceError (..)
  , maxWorkspaceFileBytes
  , listWorkspace
  , listWorkspaceFd
  , readWorkspaceFile
  , readWorkspaceFileFd
  , saveWorkspaceFile
  , saveWorkspaceFileFd
  ) where

import Control.Exception (IOException, bracket, mask, onException, try)
import Control.Monad (forM)
import qualified Data.ByteString as BS
import Data.Bits ((.&.))
import Data.List (sortOn)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock.POSIX (getPOSIXTime)
import Foreign.C.Error (throwErrnoIfMinus1_)
import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CChar, CInt (..), CSize (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (peek)
import System.FilePath (isAbsolute, splitDirectories, (</>))
import System.IO (Handle, hClose, hFlush)
import System.Posix.Files (FileStatus, fileMode, fileSize, getFdStatus, isDirectory, isRegularFile, linkCount, setFdMode)
import System.Posix.IO
  ( OpenFileFlags (..)
  , OpenMode (ReadOnly, WriteOnly)
  , closeFd
  , defaultFileFlags
  , dup
  , fdToHandle
  , openFd
  , openFdAt
  )
import System.Posix.Process (getProcessID)
import System.Posix.Types (Fd)

maxWorkspaceFileBytes :: Int
maxWorkspaceFileBytes = 96 * 1024

maxWorkspaceEntries :: Int
maxWorkspaceEntries = 500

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

foreign import ccall unsafe "inner_loop_list_dir"
  c_list_dir :: CInt -> Ptr CSize -> CSize -> Ptr CInt -> IO (Ptr CChar)

foreign import ccall unsafe "inner_loop_free"
  c_list_dir_free :: Ptr CChar -> IO ()

listWorkspace :: FilePath -> Text -> IO (Either WorkspaceError [WorkspaceEntry])
listWorkspace root rawPath =
  withRoot root $ \rootFd -> listWorkspaceFd rootFd rawPath

listWorkspaceFd :: Fd -> Text -> IO (Either WorkspaceError [WorkspaceEntry])
listWorkspaceFd rootFd rawPath =
  case validatePath rawPath of
    Left err -> pure (Left err)
    Right components -> do
        walked <- openDirectory rootFd components
        case walked of
          Left err -> pure (Left err)
          Right directoryFd -> bracket (pure directoryFd) closeFd $ \fd -> do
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
    Right pathComponents -> do
        opened <- openParent rootFd pathComponents
        case opened of
          Left err -> pure (Left err)
          Right (parentFd, name) -> bracket (pure parentFd) closeFd $ \fd -> do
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
    Right pathComponents -> do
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
                Right (parentFd, name) -> bracket (pure parentFd) closeFd $ \fd -> do
                  result <- try (saveFileAt fd name rawPath expectedBytes bytes) :: IO (Either IOException (Either WorkspaceError WorkspaceFile))
                  pure $ case result of
                    Left exception -> Left (WorkspaceIO (show exception))
                    Right value -> value

validatePath :: Text -> Either WorkspaceError [FilePath]
validatePath raw
  | T.null raw = Right []
  | T.any (== '\NUL') raw || isAbsolute (T.unpack raw) = Left WorkspaceInvalidPath
  | otherwise =
      let components = splitPath raw
       in if any invalidComponent components || any isGitDirectory components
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
  null component || component == "." || component == ".." || any (== '\NUL') component || length component > 255

isGitDirectory :: FilePath -> Bool
isGitDirectory component = T.toLower (T.pack component) == ".git"

withRoot :: FilePath -> (Fd -> IO a) -> IO a
withRoot root action =
  bracket
    (openFd root ReadOnly defaultFileFlags {directory = True})
    closeFd
    action

openDirectory :: Fd -> [FilePath] -> IO (Either WorkspaceError Fd)
openDirectory rootFd [] = Right <$> dup rootFd
openDirectory rootFd components = do
  opened <- walk rootFd components
  case opened of
    Left err -> pure (Left err)
    Right fd -> do
      status <- getFdStatus fd
      if isDirectory status then pure (Right fd) else closeFd fd >> pure (Left WorkspaceNotRegular)
  where
    walk parent [] = pure (Right parent)
    walk parent (component : rest) = do
      next <- try (openFdAt (Just parent) component ReadOnly defaultFileFlags {directory = True, nofollow = True}) :: IO (Either IOException Fd)
      case next of
        Left _ -> pure (Left WorkspaceMissing)
        Right fd ->
          if null rest
            then pure (Right fd)
            else do
              walked <- walk fd rest
              closeFd fd
              pure walked

openParent :: Fd -> [FilePath] -> IO (Either WorkspaceError (Fd, FilePath))
openParent rootFd components =
  case reverse components of
    [] -> pure (Left WorkspaceInvalidPath)
    name : reversedParents -> walk rootFd (reverse reversedParents) name
  where
    walk parent [] name = do
      duplicated <- dup parent
      pure (Right (duplicated, name))
    walk parent (component : rest) name = do
      next <- try (openFdAt (Just parent) component ReadOnly defaultFileFlags {directory = True, nofollow = True}) :: IO (Either IOException Fd)
      case next of
        Left _ -> pure (Left WorkspaceMissing)
        Right fd -> do
          walked <- walk fd rest name
          closeFd fd
          pure walked

readFileAt :: Fd -> FilePath -> Text -> IO (Either WorkspaceError WorkspaceFile)
readFileAt parent name rawPath = do
  opened <- try (openFdAt (Just parent) name ReadOnly defaultFileFlags {nofollow = True, nonBlock = True}) :: IO (Either IOException Fd)
  case opened of
    Left _ -> pure (Left WorkspaceMissing)
    Right fd -> do
      status <- getFdStatus fd
      if not (isRegularFile status) || linkCount status /= 1
        then closeFd fd >> pure (Left WorkspaceNotRegular)
        else
          if fileSize status > fromIntegral maxWorkspaceFileBytes
            then closeFd fd >> pure (Left WorkspaceTooLarge)
            else bracket (fdToHandle fd) hClose $ \handle -> do
              bytes <- readBounded handle (maxWorkspaceFileBytes + 1)
              if BS.length bytes > maxWorkspaceFileBytes
                then pure (Left WorkspaceTooLarge)
                else case TE.decodeUtf8' bytes of
                  Left _ -> pure (Left WorkspaceNotText)
                  Right content
                    | T.any (== '\NUL') content -> pure (Left WorkspaceNotText)
                    | otherwise -> pure (Right (WorkspaceFile rawPath content (BS.length bytes)))


readBounded :: Handle -> Int -> IO BS.ByteString
readBounded handle limit = go 0 []
  where
    go total chunks
      | total >= limit = pure (BS.concat (reverse chunks))
      | otherwise = do
          chunk <- BS.hGet handle (limit - total)
          if BS.null chunk
            then pure (BS.concat (reverse chunks))
            else go (total + BS.length chunk) (chunk : chunks)

saveFileAt :: Fd -> FilePath -> Text -> BS.ByteString -> BS.ByteString -> IO (Either WorkspaceError WorkspaceFile)
saveFileAt parent name rawPath expected bytes = do
  current <- readFileAt parent name rawPath
  case current of
    Left err -> pure (Left err)
    Right file
      | TE.encodeUtf8 (workspaceFileContent file) /= expected -> pure (Left WorkspaceConflict)
      | otherwise -> do
          statusResult <- try (openFdAt (Just parent) name ReadOnly defaultFileFlags {nofollow = True, nonBlock = True}) :: IO (Either IOException Fd)
          case statusResult of
            Left _ -> pure (Left WorkspaceMissing)
            Right fd -> do
              status <- getFdStatus fd
              closeFd fd
              tempPath <- tempFileName
              created <- try (openFdAt (Just parent) tempPath WriteOnly defaultFileFlags {creat = Just 0o600, exclusive = True, nofollow = True, trunc = True}) :: IO (Either IOException Fd)
              case created of
                Left _ -> pure (Left (WorkspaceIO "cannot create temporary file"))
                Right tempFd -> mask $ \restore -> do
                  let cleanup = unlinkAt parent tempPath
                  written <- try (restore (writeAll tempFd status bytes) `onException` cleanup) :: IO (Either IOException ())
                  case written of
                    Left _ -> cleanup >> pure (Left (WorkspaceIO "cannot write temporary file"))
                    Right () -> do
                      renamed <- try (restore (renameAt parent tempPath name)) :: IO (Either IOException ())
                      case renamed of
                        Left _ -> cleanup >> pure (Left (WorkspaceIO "cannot replace workspace file"))
                        Right () -> do
                          _ <- try (syncFd parent) :: IO (Either IOException ())
                          pure (Right (WorkspaceFile rawPath (either (const "") id (TE.decodeUtf8' bytes)) (BS.length bytes)))

writeAll :: Fd -> FileStatus -> BS.ByteString -> IO ()
writeAll fd status bytes = do
  setFdMode fd (fileMode status .&. 0o777)
  bracket (fdToHandle fd) hClose $ \handle -> do
    BS.hPut handle bytes
    hFlush handle
    throwErrnoIfMinus1_ "fsync" (c_fsync (fromIntegral fd))

renameAt :: Fd -> FilePath -> FilePath -> IO ()
renameAt parent from to =
  withCString from $ \fromPath ->
    withCString to $ \toPath ->
      throwErrnoIfMinus1_ "renameat" (c_renameat (fromIntegral parent) fromPath (fromIntegral parent) toPath)

unlinkAt :: Fd -> FilePath -> IO ()
unlinkAt parent path =
  withCString path $ \pathC ->
    throwErrnoIfMinus1_ "unlinkat" (c_unlinkat (fromIntegral parent) pathC 0)

syncFd :: Fd -> IO ()
syncFd fd = throwErrnoIfMinus1_ "fsync" (c_fsync (fromIntegral fd))

tempFileName :: IO FilePath
tempFileName = do
  pid <- getProcessID
  now <- getPOSIXTime
  pure (".inner-loop-save-" <> show pid <> "-" <> show (floor (now * 1000000) :: Integer))

listEntries :: Fd -> [FilePath] -> IO (Either WorkspaceError [WorkspaceEntry])
listEntries fd parentPath = do
  copied <- dup fd
  namesResult <- alloca $ \lengthPtr ->
    alloca $ \overflowPtr -> do
      pointer <- c_list_dir (fromIntegral copied) lengthPtr (fromIntegral (maxWorkspaceEntries + 1)) overflowPtr
      if pointer == nullPtr
        then pure (Left (WorkspaceIO "cannot list workspace directory"))
        else do
          lengthValue <- peek lengthPtr
          overflowed <- peek overflowPtr
          let releasePointer = c_list_dir_free pointer
          bytes <- BS.packCStringLen (pointer, fromIntegral lengthValue) `onException` releasePointer
          releasePointer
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
              Right entryFd -> bracket (pure entryFd) closeFd $ \entryFd' -> do
                status <- getFdStatus entryFd'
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
