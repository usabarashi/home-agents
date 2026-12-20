{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.Retention
  ( RetentionPhase (..)
  , RetentionFailure (..)
  , RetentionRecord (..)
  , retentionPath
  , readRetentionRecord
  , readRetentionRecordAt
  , writeRetentionRecord
  , writeRetentionRecordAt
  , retentionRecordFitsWithHeadroom
  , blocksResume
  , exclusionReason
  , recoverableRetentionRecord
  ) where

import Control.Exception (IOException, bracket, mask, onException, try)
import Control.Monad (void)
import Data.Aeson (FromJSON, ToJSON, eitherDecodeStrict', encode)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.Text (Text, unpack)
import Data.Time.Clock (UTCTime)
import Foreign.C (CInt (..), CString, withCString)
import Foreign.C.Error (throwErrnoIfMinus1_)
import GHC.Generics (Generic)
import HomeAgents.Types (TaskId, taskIdText)
import System.FilePath (isAbsolute, splitDirectories, (</>))
import System.IO (Handle, hClose, hFlush)
import System.IO.Error (isAlreadyExistsError, isDoesNotExistError)
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.Files (FileStatus, fileSize, getFdStatus, isDirectory, isRegularFile)
import System.Posix.IO (OpenFileFlags (cloexec, creat, directory, exclusive, nofollow, nonBlock, trunc), OpenMode (ReadOnly, WriteOnly), closeFd, defaultFileFlags, fdToHandle, openFd, openFdAt)
import System.Posix.Process (getProcessID)
import System.Posix.Types (CMode (..), Fd (..))
import System.Posix.Unistd (fileSynchronise)

foreign import ccall unsafe "mkdirat" c_mkdirat :: CInt -> CString -> CMode -> IO CInt
foreign import ccall unsafe "renameat" c_renameat :: CInt -> CString -> CInt -> CString -> IO CInt
foreign import ccall unsafe "unlinkat" c_unlinkat :: CInt -> CString -> CInt -> IO CInt

data RetentionPhase
  = RetentionDeleting
  | RetentionDeleted
  | RetentionFailed
  deriving (Eq, Show, Generic)

instance ToJSON RetentionPhase
instance FromJSON RetentionPhase

data RetentionFailure = RetentionFailure
  { retentionFailureFinishedAt :: UTCTime
  , retentionFailureOperator :: Text
  , retentionFailureOperatorUid :: Maybe Integer
  , retentionFailureError :: Maybe Text
  }
  deriving (Eq, Show, Generic)

instance ToJSON RetentionFailure
instance FromJSON RetentionFailure

data RetentionRecord = RetentionRecord
  { retentionTaskId :: Text
  , retentionGeneration :: Integer
  , retentionStoppedAt :: UTCTime
  , retentionPhase :: RetentionPhase
  , retentionStartedAt :: UTCTime
  , retentionFinishedAt :: Maybe UTCTime
  , retentionOperator :: Text
  , retentionError :: Maybe Text
  , retentionOperatorUid :: Maybe Integer
  , retentionOriginalFailure :: Maybe RetentionFailure
  }
  deriving (Eq, Show, Generic)

instance ToJSON RetentionRecord
instance FromJSON RetentionRecord

maxRetentionBytes :: Int
maxRetentionBytes = 16384

retentionPath :: FilePath -> TaskId -> FilePath
retentionPath root taskId = root </> "state" </> "retention" </> unpack (taskIdText taskId) <> ".json"

fileFlags :: OpenFileFlags
fileFlags = defaultFileFlags {nofollow = True, cloexec = True, nonBlock = True}

readRetentionRecord :: FilePath -> TaskId -> IO (Either String (Maybe RetentionRecord))
readRetentionRecord root taskId = mask $ \restore -> do
  walked <- openRetentionRoot root
  case walked of
    Left reason -> pure (Left reason)
    Right Nothing -> pure (Right Nothing)
    Right (Just rootFd) -> bracket (pure rootFd) closeFd $ \rootHandle -> do
      opened <- try (openFdAt (Just rootHandle) "state" ReadOnly defaultFileFlags {directory = True, nofollow = True, cloexec = True}) :: IO (Either IOException Fd)
      case opened of
        Left err
          | isDoesNotExistError err -> pure (Right Nothing)
          | otherwise -> pure (Left "state_unreadable")
        Right stateFd -> do
          result <- try (bracket (pure stateFd) closeFd (\fd -> restore (readRetentionRecordAt fd taskId))) :: IO (Either IOException (Either String (Maybe RetentionRecord)))
          pure $ either (const (Left "state_unreadable")) id result

openRetentionRoot :: FilePath -> IO (Either String (Maybe Fd))
openRetentionRoot path = mask $ \_ ->
  if not (isAbsolute path) || any (\part -> part == "." || part == "..") (splitDirectories path)
    then pure (Left "state_unreadable")
    else do
      opened <- try (openFd "/" ReadOnly directoryFlags) :: IO (Either IOException Fd)
      case opened of
        Left _ -> pure (Left "state_unreadable")
        Right rootFd -> walk rootFd (filter (/= "/") (splitDirectories path))
  where
    walk fd components =
      case components of
        [] -> checkDirectory fd
        part : rest -> do
          nextResult <- try (openFdAt (Just fd) part ReadOnly directoryFlags) :: IO (Either IOException Fd)
          closeQuietly fd
          case nextResult of
            Left err
              | isDoesNotExistError err -> pure (Right Nothing)
              | otherwise -> pure (Left "state_unreadable")
            Right next -> walk next rest
    checkDirectory fd = do
      statusResult <- try (getFdStatus fd) :: IO (Either IOException FileStatus)
      case statusResult of
        Left _ -> closeQuietly fd >> pure (Left "state_unreadable")
        Right status
          | isDirectory status -> pure (Right (Just fd))
          | otherwise -> closeQuietly fd >> pure (Left "state_unreadable")

readRetentionRecordAt :: Fd -> TaskId -> IO (Either String (Maybe RetentionRecord))
readRetentionRecordAt stateFd taskId = mask $ \restore -> do
  opened <- try (openFdAt (Just stateFd) "retention" ReadOnly defaultFileFlags {directory = True, nofollow = True, cloexec = True}) :: IO (Either IOException Fd)
  case opened of
    Left err
      | isDoesNotExistError err -> pure (Right Nothing)
      | otherwise -> pure (Left "state_unreadable")
    Right retentionFd -> do
      result <- try (bracket (pure retentionFd) closeFd (\fd -> restore (readRecordIn fd taskId))) :: IO (Either IOException (Either String (Maybe RetentionRecord)))
      pure $ either (const (Left "state_unreadable")) id result

readRecordIn :: Fd -> TaskId -> IO (Either String (Maybe RetentionRecord))
readRecordIn retentionFd taskId = mask $ \_ -> do
  opened <- try (openFdAt (Just retentionFd) name ReadOnly fileFlags) :: IO (Either IOException Fd)
  case opened of
    Left err
      | isDoesNotExistError err -> pure (Right Nothing)
      | otherwise -> pure (Left "state_unreadable")
    Right fd -> do
      statusResult <- (try (getFdStatus fd) :: IO (Either IOException FileStatus)) `onException` closeQuietly fd
      case statusResult of
        Left _ -> closeQuietly fd >> pure (Left "state_unreadable")
        Right status
          | not (isRegularFile status) -> closeQuietly fd >> pure (Left "unsafe_file_type")
          | fileSize status > fromIntegral maxRetentionBytes -> closeQuietly fd >> pure (Left "state_too_large")
          | otherwise -> do
              handleResult <- (try (fdToHandle fd) :: IO (Either IOException Handle)) `onException` closeQuietly fd
              case handleResult of
                Left _ -> closeQuietly fd >> pure (Left "state_unreadable")
                Right handle -> do
                  bytesResult <- try (bracket (pure handle) hClose (\h -> BS.hGet h (maxRetentionBytes + 1))) :: IO (Either IOException BS.ByteString)
                  pure $ case bytesResult of
                    Left _ -> Left "state_unreadable"
                    Right bytes
                      | BS.length bytes > maxRetentionBytes -> Left "state_too_large"
                      | otherwise -> case eitherDecodeStrict' bytes >>= validateRetentionRecord of
                          Left _ -> Left "invalid_state"
                          Right record
                            | retentionTaskId record /= taskIdText taskId -> Left "inconsistent_state"
                            | otherwise -> Right (Just record)
  where
    name = unpack (taskIdText taskId) <> ".json"

-- | A 'Left' after the rename may still leave the new record visible; callers
-- must re-read under the task lock before retrying.
writeRetentionRecord :: FilePath -> TaskId -> RetentionRecord -> IO (Either String ())
writeRetentionRecord root taskId record = mask $ \restore -> do
  walked <- openRetentionRoot root
  case walked of
    Left _ -> pure (Left "state_unreadable")
    Right Nothing -> pure (Left "state_unreadable")
    Right (Just rootFd) -> do
      result <- try
        (bracket (pure rootFd) closeFd $ \rootHandle -> do
          stateOpened <- try (openFdAt (Just rootHandle) "state" ReadOnly directoryFlags) :: IO (Either IOException Fd)
          case stateOpened of
            Left _ -> pure (Left "state_unreadable")
            Right stateFd -> do
              written <- try
                (bracket (pure stateFd) closeFd $ \stateHandle -> do
                  result <- try (restore (writeRetentionRecordAt stateHandle taskId record)) :: IO (Either IOException (Either String ()))
                  case result of
                    Left _ -> pure (Left "state_unreadable")
                    Right (Left err) -> pure (Left err)
                    Right (Right ()) -> do
                      synced <- try (restore (fileSynchronise rootHandle)) :: IO (Either IOException ())
                      pure $ either (const (Left "state_unwritable")) (const (Right ())) synced
                ) :: IO (Either IOException (Either String ()))
              pure $ either (const (Left "state_unwritable")) id written
        ) :: IO (Either IOException (Either String ()))
      pure $ either (const (Left "state_unwritable")) id result

-- | The caller keeps ownership of the state directory and must sync the root
-- directory.
writeRetentionRecordAt :: Fd -> TaskId -> RetentionRecord -> IO (Either String ())
writeRetentionRecordAt stateFd taskId record = mask $ \restore -> do
  stateStatus <- try (getFdStatus stateFd) :: IO (Either IOException FileStatus)
  case stateStatus of
    Left _ -> pure (Left "state_unreadable")
    Right status
      | not (isDirectory status) -> pure (Left "unsafe_file_type")
      | retentionTaskId record /= taskIdText taskId -> pure (Left "inconsistent_state")
      | Left _ <- validateRetentionRecord record -> pure (Left "invalid_state")
      | otherwise -> do
          opened <- openRetentionDirectory stateFd
          case opened of
            Left err -> pure (Left err)
            Right retentionFd -> do
              written <- try
                (bracket (pure retentionFd) closeFd $ \fd -> do
                  result <- try (restore (writeRecordIn stateFd fd taskId record)) :: IO (Either IOException (Either String ()))
                  pure $ either (const (Left "state_unwritable")) id result
                ) :: IO (Either IOException (Either String ()))
              pure $ either (const (Left "state_unwritable")) id written

openRetentionDirectory :: Fd -> IO (Either String Fd)
openRetentionDirectory stateFd = do
  opened <- tryOpen
  case opened of
    Right fd -> checkDirectory fd
    Left err
      | isDoesNotExistError err -> createAndOpen
      | otherwise -> pure (Left "state_unreadable")
  where
    tryOpen = try (openFdAt (Just stateFd) "retention" ReadOnly retentionDirectoryFlags) :: IO (Either IOException Fd)
    createAndOpen = do
      created <- try (withCString "retention" (\name -> throwErrnoIfMinus1_ "mkdirat" (c_mkdirat (fdNumber stateFd) name 0o700))) :: IO (Either IOException ())
      case created of
        Left err
          | isAlreadyExistsError err -> retryOpen
          | otherwise -> pure (Left "state_unwritable")
        Right () -> retryOpen
    retryOpen = do
      opened <- tryOpen
      case opened of
        Right fd -> checkDirectory fd
        Left _ -> pure (Left "state_unreadable")
    checkDirectory fd = do
      statusResult <- try (getFdStatus fd) :: IO (Either IOException FileStatus)
      case statusResult of
        Left _ -> closeQuietly fd >> pure (Left "state_unreadable")
        Right status
          | isDirectory status -> pure (Right fd)
          | otherwise -> closeQuietly fd >> pure (Left "unsafe_file_type")

retentionRecordFitsWithHeadroom :: RetentionRecord -> Bool
retentionRecordFitsWithHeadroom record = BS.length (BL.toStrict (encode record)) + 64 <= maxRetentionBytes

writeRecordIn :: Fd -> Fd -> TaskId -> RetentionRecord -> IO (Either String ())
writeRecordIn stateFd retentionFd taskId record = mask $ \restore -> do
  let bytes = BL.toStrict (encode record)
      finalName = unpack (taskIdText taskId) <> ".json"
  if BS.length bytes > maxRetentionBytes
    then pure (Left "state_too_large")
    else do
      created <- createTemporary retentionFd
      case created of
        Left err -> pure (Left err)
        Right (tempName, fd) -> do
          let discard = removeTemporary retentionFd tempName
          written <- try (writeBytes fd bytes) `onException` discard :: IO (Either IOException ())
          case written of
            Left _ -> do
              discard
              pure (Left "state_unwritable")
            Right () -> do
              renamed <- try (restore (renameAt retentionFd tempName finalName)) `onException` discard :: IO (Either IOException ())
              case renamed of
                Left _ -> do
                  discard
                  pure (Left "state_unwritable")
                Right () -> do
                  synced <- try (restore (fileSynchronise retentionFd >> fileSynchronise stateFd)) :: IO (Either IOException ())
                  pure $ either (const (Left "state_unwritable")) (const (Right ())) synced

createTemporary :: Fd -> IO (Either String (FilePath, Fd))
createTemporary retentionFd = go (0 :: Int)
  where
    go attempts
      | attempts >= 16 = pure (Left "state_unwritable")
      | otherwise = do
          name <- nextTemporaryName
          opened <- try (openFdAt (Just retentionFd) name WriteOnly temporaryFlags) :: IO (Either IOException Fd)
          case opened of
            Right fd -> pure (Right (name, fd))
            Left err
              | isAlreadyExistsError err -> go (attempts + 1)
              | otherwise -> pure (Left "state_unwritable")

nextTemporaryName :: IO FilePath
nextTemporaryName = do
  pid <- getProcessID
  counter <- atomicModifyIORef' temporaryCounter (\value -> (value + 1, value + 1))
  pure (".tmp-" <> show pid <> "-" <> show counter)

{-# NOINLINE temporaryCounter #-}
temporaryCounter :: IORef Int
temporaryCounter = unsafePerformIO (newIORef 0)

-- writeBytes takes ownership of fd and closes it on every path.
writeBytes :: Fd -> BS.ByteString -> IO ()
writeBytes fd bytes = bracket (fdToHandle fd `onException` closeFd fd) hClose $ \handle -> do
  BS.hPut handle bytes
  hFlush handle
  fileSynchronise fd

renameAt :: Fd -> FilePath -> FilePath -> IO ()
renameAt directory oldName newName =
  withCString oldName $ \oldPath ->
    withCString newName $ \newPath ->
      throwErrnoIfMinus1_ "renameat" (c_renameat (fdNumber directory) oldPath (fdNumber directory) newPath)

removeTemporary :: Fd -> FilePath -> IO ()
removeTemporary directory name =
  void (try (withCString name (\path -> throwErrnoIfMinus1_ "unlinkat" (c_unlinkat (fdNumber directory) path 0))) :: IO (Either IOException ()))

fdNumber :: Fd -> CInt
fdNumber (Fd fd) = fd

directoryFlags :: OpenFileFlags
directoryFlags = defaultFileFlags {directory = True, nofollow = True, cloexec = True}

retentionDirectoryFlags :: OpenFileFlags
retentionDirectoryFlags = defaultFileFlags {nofollow = True, cloexec = True, nonBlock = True}

temporaryFlags :: OpenFileFlags
temporaryFlags = defaultFileFlags {creat = Just 0o600, exclusive = True, trunc = False, nofollow = True, cloexec = True}

blocksResume :: RetentionRecord -> Bool
blocksResume _ = True

closeQuietly :: Fd -> IO ()
closeQuietly fd = void (try (closeFd fd) :: IO (Either IOException ()))

exclusionReason :: RetentionRecord -> Text
exclusionReason record =
  case retentionPhase record of
    RetentionDeleting -> "deletion_in_progress"
    RetentionDeleted -> "deletion_recorded"
    RetentionFailed -> "deletion_failed"

validateRetentionRecord :: RetentionRecord -> Either String RetentionRecord
validateRetentionRecord record
  | retentionGeneration record < 1 = Left "invalid retention generation"
  | maybe False (< 0) (retentionOperatorUid record) = Left "invalid retention operator uid"
  | not (validPhase record) = Left "invalid retention phase"
  | maybe False invalidFailure (retentionOriginalFailure record) = Left "invalid original failure"
  | otherwise = Right record

validRetentionError :: Text -> Bool
validRetentionError code = code `elem` ["delete_failed"]

invalidFailure :: RetentionFailure -> Bool
invalidFailure failure =
  maybe False (< 0) (retentionFailureOperatorUid failure)
    || maybe True (not . validRetentionError) (retentionFailureError failure)

recoverableRetentionRecord :: RetentionRecord -> Bool
recoverableRetentionRecord record =
  case retentionPhase record of
    RetentionFailed -> True
    RetentionDeleting -> maybe False (const True) (retentionOriginalFailure record)
    RetentionDeleted -> False

validPhase :: RetentionRecord -> Bool
validPhase record =
  case retentionPhase record of
    RetentionDeleting ->
      retentionFinishedAt record == Nothing && retentionError record == Nothing
    RetentionDeleted ->
      retentionFinishedAt record /= Nothing && retentionError record == Nothing
    RetentionFailed ->
      retentionFinishedAt record /= Nothing && maybe False validRetentionError (retentionError record)
