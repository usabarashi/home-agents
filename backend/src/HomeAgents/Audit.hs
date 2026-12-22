{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.Audit
  ( AuditEvent (..)
  , AuditResult (..)
  , appendAuditEvent
  , AuditPrune (..)
  , auditLogPath
  , pruneAuditEvents
  , pruneAuditEventsConfirmed
  , readAuditEvents
  ) where

import Control.Exception (IOException, bracket, mask, try)
import Control.Monad (void)
import Data.Aeson (FromJSON (..), ToJSON (..), Value (String), eitherDecodeStrict', encode, withText)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BL
import Data.Bits ((.&.))
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (UTCTime)
import Foreign.C (CInt (..), CString, withCString)
import Foreign.C.Error (Errno (..), eACCES, eAGAIN, throwErrnoIfMinus1_)
import GHC.IO.Exception (ioe_errno)
import GHC.Generics (Generic)
import HomeAgents.GitHub.Sha256 (sha256Hex)
import System.FilePath (isAbsolute, splitDirectories, (</>))
import System.IO (Handle, SeekMode (AbsoluteSeek), hClose, hFlush, hSeek, hSetFileSize)
import System.IO.Error (isAlreadyExistsError, isDoesNotExistError, isEOFError)
import System.Posix.Files (FileStatus, fileMode, fileOwner, fileSize, getFdStatus, isDirectory, isRegularFile, linkCount)
import System.Posix.IO (LockRequest (ReadLock, WriteLock), OpenFileFlags (append, cloexec, creat, directory, exclusive, nofollow, nonBlock), OpenMode (ReadOnly, ReadWrite), closeFd, defaultFileFlags, fdSeek, fdToHandle, openFd, openFdAt, setLock)
import System.Posix.IO.ByteString (fdWrite)
import qualified System.Posix.IO.ByteString as PIO
import System.Posix.Types (CMode (..), Fd (..), FileOffset)
import System.Posix.User (getEffectiveUserID)
import System.Posix.Unistd (fileSynchronise)

foreign import ccall unsafe "mkdirat" c_mkdirat :: CInt -> CString -> CMode -> IO CInt

foreign import ccall unsafe "unlinkat" c_unlinkat :: CInt -> CString -> CInt -> IO CInt

data AuditResult
  = AuditStarted
  | AuditCompleted
  | AuditFailed
  deriving (Eq, Show, Generic)

instance ToJSON AuditResult where
  toJSON result = String (resultText result)

instance FromJSON AuditResult where
  parseJSON = withText "AuditResult" $ \value ->
    case value of
      "started" -> pure AuditStarted
      "completed" -> pure AuditCompleted
      "failed" -> pure AuditFailed
      _ -> fail "invalid audit result"

data AuditEvent = AuditEvent
  { auditEventId :: Text
  , auditTimestamp :: UTCTime
  , auditOperation :: Text
  , auditResult :: AuditResult
  , auditTaskId :: Text
  , auditGeneration :: Integer
  , auditOperator :: Text
  , auditOperatorUid :: Maybe Integer
  , auditReason :: Maybe Text
  }
  deriving (Eq, Show, Generic)

instance ToJSON AuditEvent
instance FromJSON AuditEvent

openAuditRoot :: FilePath -> IO (Either String Fd)
openAuditRoot path = mask $ \_ ->
  if not (isAbsolute path) || any (\part -> part == "." || part == "..") (splitDirectories path)
    then pure (Left "state_unreadable")
    else do
      opened <- try (openFd "/" ReadOnly rootFlags) :: IO (Either IOException Fd)
      case opened of
        Left _ -> pure (Left "state_unreadable")
        Right rootFd -> walk rootFd (filter (/= "/") (splitDirectories path))
  where
    walk fd components =
      case components of
        [] -> checkDirectory fd
        part : rest -> do
          nextResult <- try (openFdAt (Just fd) part ReadOnly directoryFlags) :: IO (Either IOException Fd)
          void (try (closeFd fd) :: IO (Either IOException ()))
          case nextResult of
            Left _ -> pure (Left "state_unreadable")
            Right next -> walk next rest
    checkDirectory fd = do
      statusResult <- try (getFdStatus fd) :: IO (Either IOException FileStatus)
      case statusResult of
        Left _ -> void (try (closeFd fd) :: IO (Either IOException ())) >> pure (Left "state_unreadable")
        Right status
          | isDirectory status -> pure (Right fd)
          | otherwise -> void (try (closeFd fd) :: IO (Either IOException ())) >> pure (Left "state_unreadable")

withRootAndState :: FilePath -> (Fd -> IO (Either String a)) -> IO (Either String a)
withRootAndState root action = do
  opened <- openAuditRoot root
  case opened of
    Left _ -> pure (Left "state_unreadable")
    Right rootFd -> bracket (pure rootFd) closeFd $ \rootHandle -> do
      stateOpened <- try (openFdAt (Just rootHandle) "state" ReadOnly directoryFlags) :: IO (Either IOException Fd)
      case stateOpened of
        Left _ -> pure (Left "state_unreadable")
        Right stateFd -> bracket (pure stateFd) closeFd action

withExistingAuditDir :: FilePath -> (Fd -> Fd -> IO (Either String a)) -> IO (Either String (Maybe a))
withExistingAuditDir root action =
  withRootAndState root $ \stateHandle -> do
    auditOpened <- try (openFdAt (Just stateHandle) "audit" ReadOnly directoryFlags) :: IO (Either IOException Fd)
    case auditOpened of
      Left err
        | isDoesNotExistError err -> pure (Right Nothing)
        | otherwise -> pure (Left "state_unreadable")
      Right auditFd -> bracket (pure auditFd) closeFd $ \auditHandle -> do
        result <- action stateHandle auditHandle
        pure (Just <$> result)

withCreatedAuditDir :: FilePath -> (Fd -> Fd -> IO (Either String a)) -> IO (Either String a)
withCreatedAuditDir root action =
  withRootAndState root $ \stateHandle -> do
    auditOpened <- openAuditDirectory stateHandle
    case auditOpened of
      Left reason -> pure (Left reason)
      Right auditFd -> bracket (pure auditFd) closeFd $ \auditHandle -> action stateHandle auditHandle

readAuditEvents :: FilePath -> IO (Either String [AuditEvent])
readAuditEvents root = mask $ \restore -> do
  result <- withExistingAuditDir root $ \_ auditHandle -> do
    fileOpened <- try (openFdAt (Just auditHandle) "audit.jsonl" ReadOnly readFlags) :: IO (Either IOException Fd)
    case fileOpened of
      Left err
        | isDoesNotExistError err -> pure (Right [])
        | otherwise -> pure (Left "state_unreadable")
      Right fd -> do
        valid <- validateFile fd
        case valid of
          Left reason -> closeFd fd >> pure (Left reason)
          Right () -> do
            locked <- try (setLock fd (ReadLock, AbsoluteSeek, 0, 0)) :: IO (Either IOException ())
            case locked of
              Left _ -> closeFd fd >> pure (Left "audit_busy")
              Right () -> do
                status <- try (getFdStatus fd) :: IO (Either IOException FileStatus)
                case status of
                  Left _ -> closeFd fd >> pure (Left "state_unreadable")
                  Right info
                    | fileSize info > fromIntegral maxAuditReadBytes -> closeFd fd >> pure (Left "state_too_large")
                    | otherwise -> do
                        handleResult <- try (fdToHandle fd) :: IO (Either IOException Handle)
                        case handleResult of
                          Left _ -> closeFd fd >> pure (Left "state_unreadable")
                          Right handle -> do
                            bytesResult <- try (bracket (pure handle) hClose (\h -> restore (BS.hGet h (fromIntegral (fileSize info) + 1)))) :: IO (Either IOException BS.ByteString)
                            pure $ case bytesResult of
                              Left _ -> Left "state_unreadable"
                              Right bytes
                                | BS.length bytes > maxAuditReadBytes -> Left "state_too_large"
                                | not (BS.null bytes) && BS.last bytes /= 10 -> Left "audit_corrupt"
                                | otherwise -> traverse eitherDecodeStrict' (BS8.lines bytes)
  pure $ case result of
    Left reason -> Left reason
    Right Nothing -> Right []
    Right (Just events) -> Right events

data AuditPrune = AuditPrune
  { auditPrunedCount :: Int
  , auditRetainedCount :: Int
  , auditPruneDigest :: Text
  }
  deriving (Eq, Show)

emptyPruneDigest :: Text
emptyPruneDigest = T.pack (sha256Hex BS.empty)

emptyPruneResult :: Maybe (Int, Text) -> Either String AuditPrune
emptyPruneResult expected =
  case expected of
    Just (expectedCount, expectedDigest)
      | expectedCount /= 0 || expectedDigest /= emptyPruneDigest -> Left "plan_changed"
    _ -> Right (AuditPrune 0 0 emptyPruneDigest)

pruneAuditEvents :: FilePath -> UTCTime -> Bool -> IO (Either String AuditPrune)
pruneAuditEvents root cutoff dryRun = pruneAuditEventsWithConfirm root cutoff dryRun Nothing

pruneAuditEventsConfirmed :: FilePath -> UTCTime -> Int -> Text -> IO (Either String AuditPrune)
pruneAuditEventsConfirmed root cutoff expectedCount expectedDigest =
  pruneAuditEventsWithConfirm root cutoff False (Just (expectedCount, expectedDigest))

pruneAuditEventsWithConfirm :: FilePath -> UTCTime -> Bool -> Maybe (Int, Text) -> IO (Either String AuditPrune)
pruneAuditEventsWithConfirm root cutoff dryRun expected = mask $ \restore -> do
  result <- withExistingAuditDir root $ \_ auditHandle -> do
    let mode = if dryRun then ReadOnly else ReadWrite
        flags = if dryRun then readFlags else readWriteFlags
    fileOpened <- try (openFdAt (Just auditHandle) "audit.jsonl" mode flags) :: IO (Either IOException Fd)
    case fileOpened of
      Left err
        | isDoesNotExistError err -> pure (emptyPruneResult expected)
        | otherwise -> pure (Left "state_unreadable")
      Right fd -> bracket (pure fd) closeQuietly $ \fileFd -> do
        valid <- validateFile fileFd
        case valid of
          Left reason -> pure (Left reason)
          Right () -> do
            locked <- lockAuditFile dryRun fileFd
            case locked of
              Left reason -> pure (Left reason)
              Right () -> pruneLockedAuditFile restore dryRun expected cutoff auditHandle fileFd
  pure $ case result of
    Left reason -> Left reason
    Right Nothing -> emptyPruneResult expected
    Right (Just value) -> Right value

lockAuditFile :: Bool -> Fd -> IO (Either String ())
lockAuditFile dryRun fileFd = do
  let lockRequest = if dryRun then ReadLock else WriteLock
  locked <- try (setLock fileFd (lockRequest, AbsoluteSeek, 0, 0)) :: IO (Either IOException ())
  pure $ case locked of
    Left _ -> Left "audit_busy"
    Right () -> Right ()

pruneLockedAuditFile :: (forall a. IO a -> IO a) -> Bool -> Maybe (Int, Text) -> UTCTime -> Fd -> Fd -> IO (Either String AuditPrune)
pruneLockedAuditFile restore dryRun expected cutoff auditHandle fileFd = do
  status <- try (getFdStatus fileFd) :: IO (Either IOException FileStatus)
  case status of
    Left _ -> pure (Left "state_unreadable")
    Right info
      | fileSize info > fromIntegral maxAuditReadBytes -> pure (Left "state_too_large")
      | otherwise -> do
          handleResult <- try (fdToHandle fileFd) :: IO (Either IOException Handle)
          case handleResult of
            Left _ -> pure (Left "state_unreadable")
            Right handle -> bracket (pure handle) hClose $ \h -> do
              bytesResult <- try (restore (BS.hGet h (fromIntegral (fileSize info) + 1))) :: IO (Either IOException BS.ByteString)
              case bytesResult of
                Left _ -> pure (Left "state_unreadable")
                Right bytes -> pruneAuditBytes dryRun expected cutoff auditHandle h fileFd bytes

pruneAuditBytes :: Bool -> Maybe (Int, Text) -> UTCTime -> Fd -> Handle -> Fd -> BS.ByteString -> IO (Either String AuditPrune)
pruneAuditBytes dryRun expected cutoff auditHandle handle fileFd bytes
  | BS.length bytes > maxAuditReadBytes = pure (Left "state_too_large")
  | not (BS.null bytes) && BS.last bytes /= 10 = pure (Left "audit_corrupt")
  | otherwise =
      case traverse eitherDecodeStrict' (BS8.lines bytes) of
        Left _ -> pure (Left "audit_corrupt")
        Right events -> applyPruneDecision dryRun expected cutoff auditHandle handle fileFd bytes events

applyPruneDecision :: Bool -> Maybe (Int, Text) -> UTCTime -> Fd -> Handle -> Fd -> BS.ByteString -> [AuditEvent] -> IO (Either String AuditPrune)
applyPruneDecision dryRun expected cutoff auditHandle handle fileFd bytes events = do
  let linesWithEvents = zip (BS8.lines bytes) events
      keptLines = [line | (line, event) <- linesWithEvents, auditTimestamp event >= cutoff]
      prunedLines = [line | (line, event) <- linesWithEvents, auditTimestamp event < cutoff]
      pruned = length prunedLines
      digest = T.pack (sha256Hex (BS.concat (map (<> "\n") prunedLines)))
      resultValue = AuditPrune pruned (length keptLines) digest
  case expected of
    Just (expectedCount, expectedDigest)
      | pruned /= expectedCount || digest /= expectedDigest -> pure (Left "plan_changed")
    _ ->
      if dryRun || pruned == 0
        then pure (Right resultValue)
        else do
          rewritten <- rewriteAuditFile auditHandle handle fileFd bytes (BS8.unlines keptLines)
          pure (resultValue <$ rewritten)

rewriteAuditFile :: Fd -> Handle -> Fd -> BS.ByteString -> BS.ByteString -> IO (Either String ())
rewriteAuditFile directory handle fileFd original kept = do
  backup <- try (openFdAt (Just directory) backupName ReadWrite createFlags) :: IO (Either IOException Fd)
  case backup of
    Left err
      | isAlreadyExistsError err -> pure (Left "backup_exists")
      | otherwise -> pure (Left "state_unwritable")
    Right backupFd -> bracket (pure backupFd) closeFd $ \backupHandle -> do
      backed <- try (writeBytes backupHandle original >> fileSynchronise backupHandle >> fileSynchronise directory) :: IO (Either IOException ())
      case backed of
        Left _ -> do
          cleanup <- removeBackup directory
          pure $ case cleanup of
            Left reason -> Left reason
            Right () -> Left "state_unwritable"
        Right () -> do
          rewritten <- try (do
            hSeek handle AbsoluteSeek 0
            BS.hPut handle kept
            hSetFileSize handle (fromIntegral (BS.length kept))
            hFlush handle
            fileSynchronise fileFd
            fileSynchronise directory) :: IO (Either IOException ())
          case rewritten of
            Left _ -> do
              restored <- try (do
                hSeek handle AbsoluteSeek 0
                BS.hPut handle original
                hSetFileSize handle (fromIntegral (BS.length original))
                hFlush handle
                fileSynchronise fileFd
                fileSynchronise directory) :: IO (Either IOException ())
              case restored of
                Right () -> do
                  cleanup <- removeBackup directory
                  pure $ case cleanup of
                    Left reason -> Left reason
                    Right () -> Left "state_unwritable"
                Left _ -> pure (Left "state_unwritable")
            Right () -> removeBackup directory

backupName :: FilePath
backupName = "audit.jsonl.pruned-backup"

unlinkFileAt :: Fd -> FilePath -> IO ()
unlinkFileAt directory name =
  withCString name (\raw -> throwErrnoIfMinus1_ "unlinkat" (c_unlinkat (fdNumber directory) raw 0))

removeBackup :: Fd -> IO (Either String ())
removeBackup directory = do
  removed <- try (unlinkFileAt directory backupName) :: IO (Either IOException ())
  case removed of
    Left _ -> pure (Left "backup_remove_failed")
    Right () -> do
      synced <- try (fileSynchronise directory) :: IO (Either IOException ())
      pure $ either (const (Left "state_unwritable")) (const (Right ())) synced

readWriteFlags :: OpenFileFlags
readWriteFlags = defaultFileFlags {nofollow = True, cloexec = True, nonBlock = True}

createFlags :: OpenFileFlags
createFlags = defaultFileFlags {creat = Just 0o600, exclusive = True, nofollow = True, cloexec = True, nonBlock = True}

maxAuditReadBytes :: Int
maxAuditReadBytes = 64 * 1024 * 1024

readFlags :: OpenFileFlags
readFlags = defaultFileFlags {nofollow = True, cloexec = True, nonBlock = True}

auditLogPath :: FilePath -> FilePath
auditLogPath root = root </> "state" </> "audit" </> "audit.jsonl"

appendAuditEvent :: FilePath -> AuditEvent -> IO (Either String ())
appendAuditEvent root event = mask $ \restore -> do
  withCreatedAuditDir root $ \stateHandle auditHandle -> do
    result <- try (writeEvent auditHandle event) :: IO (Either IOException (Either String ()))
    case result of
      Left _ -> pure (Left "state_unwritable")
      Right (Left reason) -> pure (Left reason)
      Right (Right ()) -> do
        synced <- try (restore (fileSynchronise stateHandle)) :: IO (Either IOException ())
        pure $ either (const (Left "state_unwritable")) (const (Right ())) synced

readBoundedFd :: Fd -> Int -> IO (Either IOException BS.ByteString)
readBoundedFd fd limit = do
  seekResult <- try (fdSeek fd AbsoluteSeek 0) :: IO (Either IOException FileOffset)
  case seekResult of
    Left err -> pure (Left err)
    Right _ -> go 0 []
  where
    go total chunks
      | total >= limit = pure (Right (BS.concat (reverse chunks)))
      | otherwise = do
          chunkResult <- try (PIO.fdRead fd (fromIntegral (limit - total))) :: IO (Either IOException BS.ByteString)
          case chunkResult of
            Left err
              | isEOFError err -> pure (Right (BS.concat (reverse chunks)))
              | otherwise -> pure (Left err)
            Right chunk
              | BS.null chunk -> pure (Right (BS.concat (reverse chunks)))
              | otherwise -> go (total + BS.length chunk) (chunk : chunks)

validateExistingAudit :: Fd -> BS.ByteString -> IO (Either String ())
validateExistingAudit fd line = do
  status <- try (getFdStatus fd) :: IO (Either IOException FileStatus)
  case status of
    Left _ -> pure (Left "state_unreadable")
    Right info
      | fileSize info > fromIntegral maxAuditReadBytes -> pure (Left "state_too_large")
      | fromIntegral (fileSize info) + BS.length line > maxAuditReadBytes -> pure (Left "state_too_large")
      | otherwise -> do
          existing <- readBoundedFd fd (maxAuditReadBytes + 1)
          pure $ case existing of
            Left _ -> Left "state_unreadable"
            Right bytes
              | BS.length bytes > maxAuditReadBytes -> Left "state_too_large"
              | not (BS.null bytes) && BS.last bytes /= 10 -> Left "audit_corrupt"
              | Left _ <- traverse (eitherDecodeStrict' :: BS.ByteString -> Either String AuditEvent) (BS8.lines bytes) -> Left "audit_corrupt"
              | otherwise -> Right ()

validateFile :: Fd -> IO (Either String ())
validateFile fd = do
  status <- try (getFdStatus fd) :: IO (Either IOException FileStatus)
  case status of
    Left _ -> pure (Left "state_unreadable")
    Right info
      | not (isRegularFile info) -> pure (Left "unsafe_file_type")
      | linkCount info /= 1 -> pure (Left "unsafe_file_type")
      | fileMode info .&. 0o7777 /= 0o600 -> pure (Left "unsafe_file_type")
      | otherwise -> do
          uid <- getEffectiveUserID
          pure $ if fileOwner info == uid then Right () else Left "unsafe_file_type"

writeEvent :: Fd -> AuditEvent -> IO (Either String ())
writeEvent directory event = mask $ \_ -> do
  opened <- try (openFdAt (Just directory) "audit.jsonl" ReadWrite fileFlags) :: IO (Either IOException Fd)
  case opened of
    Left _ -> pure (Left "state_unwritable")
    Right fd -> bracket (pure fd) closeFd $ \handle -> do
      locked <- try (setLock handle (WriteLock, AbsoluteSeek, 0, 0)) :: IO (Either IOException ())
      case locked of
        Left err ->
          pure $ Left $
            case Errno <$> ioe_errno err of
              Just errno
                | errno == eAGAIN || errno == eACCES -> "audit_busy"
              _ -> "state_unwritable"
        Right () -> do
          valid <- validateFile handle
          case valid of
            Left reason -> pure (Left reason)
            Right () -> do
              backupCheck <- checkBackupAbsent directory
              case backupCheck of
                Left reason -> pure (Left reason)
                Right () -> do
                  let line = BL.toStrict (encode event) <> "\n"
                  contentCheck <- validateExistingAudit handle line
                  case contentCheck of
                    Left reason -> pure (Left reason)
                    Right () -> do
                      stored <- try (writeBytes handle line >> fileSynchronise handle) :: IO (Either IOException ())
                      case stored of
                        Left _ -> pure (Left "state_unwritable")
                        Right () -> do
                          synced <- try (fileSynchronise directory) :: IO (Either IOException ())
                          pure $ either (const (Left "state_unwritable")) (const (Right ())) synced

checkBackupAbsent :: Fd -> IO (Either String ())
checkBackupAbsent directory = do
  opened <- try (openFdAt (Just directory) backupName ReadOnly readFlags) :: IO (Either IOException Fd)
  case opened of
    Left err
      | isDoesNotExistError err -> pure (Right ())
      | otherwise -> pure (Left "state_unreadable")
    Right fd -> closeQuietly fd >> pure (Left "backup_exists")

writeBytes :: Fd -> BS.ByteString -> IO ()
writeBytes fd = go
  where
    go bytes
      | BS.null bytes = pure ()
      | otherwise = do
          written <- fdWrite fd bytes
          if written <= 0
            then ioError (userError "audit write made no progress")
            else go (BS.drop (fromIntegral written) bytes)

openAuditDirectory :: Fd -> IO (Either String Fd)
openAuditDirectory stateFd = do
  opened <- tryOpen
  case opened of
    Right fd -> checkDirectory fd
    Left err
      | isDoesNotExistError err -> createAndOpen
      | otherwise -> pure (Left "state_unreadable")
  where
    tryOpen = try (openFdAt (Just stateFd) "audit" ReadOnly directoryFlags) :: IO (Either IOException Fd)
    createAndOpen = do
      created <- try (withCString "audit" (\name -> throwErrnoIfMinus1_ "mkdirat" (c_mkdirat (fdNumber stateFd) name 0o700))) :: IO (Either IOException ())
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
      status <- try (getFdStatus fd) :: IO (Either IOException FileStatus)
      case status of
        Left _ -> closeQuietly fd >> pure (Left "state_unreadable")
        Right info
          | isDirectory info -> pure (Right fd)
          | otherwise -> closeQuietly fd >> pure (Left "unsafe_file_type")

rootFlags :: OpenFileFlags
rootFlags = defaultFileFlags {directory = True, nofollow = True, cloexec = True, nonBlock = True}

directoryFlags :: OpenFileFlags
directoryFlags = defaultFileFlags {directory = True, nofollow = True, cloexec = True, nonBlock = True}

fileFlags :: OpenFileFlags
fileFlags = defaultFileFlags {append = True, creat = Just 0o600, nofollow = True, cloexec = True, nonBlock = True}


fdNumber :: Fd -> CInt
fdNumber (Fd fd) = fd

closeQuietly :: Fd -> IO ()
closeQuietly fd = void (try (closeFd fd) :: IO (Either IOException ()))

resultText :: AuditResult -> Text
resultText result = case result of
  AuditStarted -> "started"
  AuditCompleted -> "completed"
  AuditFailed -> "failed"
