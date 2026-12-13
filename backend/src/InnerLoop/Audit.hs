{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

module InnerLoop.Audit
  ( AuditEvent (..)
  , AuditResult (..)
  , appendAuditEvent
  , auditLogPath
  , readAuditEvents
  ) where

import Control.Exception (IOException, bracket, mask, try)
import Control.Monad (void)
import Data.Aeson (FromJSON (..), ToJSON (..), Value (String), eitherDecodeStrict', encode, withText)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BL
import Data.Bits ((.&.))
import Data.Text (Text, unpack)
import Data.Time.Clock (UTCTime)
import Foreign.C (CInt (..), CString, withCString)
import Foreign.C.Error (Errno (..), eACCES, eAGAIN, throwErrnoIfMinus1_)
import GHC.IO.Exception (ioe_errno)
import GHC.Generics (Generic)
import System.FilePath ((</>))
import System.IO (Handle, SeekMode (AbsoluteSeek), hClose)
import System.IO.Error (isAlreadyExistsError, isDoesNotExistError)
import System.Posix.Files (FileStatus, fileMode, fileOwner, fileSize, getFdStatus, isDirectory, isRegularFile, linkCount)
import System.Posix.IO (LockRequest (ReadLock, WriteLock), OpenFileFlags (append, cloexec, creat, directory, nofollow, nonBlock), OpenMode (ReadOnly, ReadWrite), closeFd, defaultFileFlags, fdRead, fdSeek, fdToHandle, openFd, openFdAt, setLock)
import System.Posix.IO.ByteString (fdWrite)
import System.Posix.Types (ByteCount, CMode (..), Fd (..), FileOffset)
import System.Posix.User (getEffectiveUserID)
import System.Posix.Unistd (fileSynchronise)

foreign import ccall unsafe "mkdirat" c_mkdirat :: CInt -> CString -> CMode -> IO CInt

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

readAuditEvents :: FilePath -> IO (Either String [AuditEvent])
readAuditEvents root = mask $ \restore -> do
  opened <- try (openFd root ReadOnly rootFlags) :: IO (Either IOException Fd)
  case opened of
    Left _ -> pure (Left "state_unreadable")
    Right rootFd -> bracket (pure rootFd) closeFd $ \rootHandle -> do
      stateOpened <- try (openFdAt (Just rootHandle) "state" ReadOnly directoryFlags) :: IO (Either IOException Fd)
      case stateOpened of
        Left _ -> pure (Left "state_unreadable")
        Right stateFd -> bracket (pure stateFd) closeFd $ \stateHandle -> do
          auditOpened <- try (openFdAt (Just stateHandle) "audit" ReadOnly directoryFlags) :: IO (Either IOException Fd)
          case auditOpened of
            Left err
              | isDoesNotExistError err -> pure (Right [])
              | otherwise -> pure (Left "state_unreadable")
            Right auditFd -> bracket (pure auditFd) closeFd $ \auditHandle -> do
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

maxAuditReadBytes :: Int
maxAuditReadBytes = 64 * 1024 * 1024

readFlags :: OpenFileFlags
readFlags = defaultFileFlags {nofollow = True, cloexec = True, nonBlock = True}

auditLogPath :: FilePath -> FilePath
auditLogPath root = root </> "state" </> "audit" </> "audit.jsonl"

appendAuditEvent :: FilePath -> AuditEvent -> IO (Either String ())
appendAuditEvent root event = mask $ \restore -> do
  opened <- try (openFd root ReadOnly rootFlags) :: IO (Either IOException Fd)
  case opened of
    Left _ -> pure (Left "state_unreadable")
    Right rootFd -> bracket (pure rootFd) closeFd $ \rootHandle -> do
      stateOpened <- try (openFdAt (Just rootHandle) "state" ReadOnly directoryFlags) :: IO (Either IOException Fd)
      case stateOpened of
        Left _ -> pure (Left "state_unreadable")
        Right stateFd -> bracket (pure stateFd) closeFd $ \stateHandle -> do
          auditOpened <- openAuditDirectory stateHandle
          case auditOpened of
            Left reason -> pure (Left reason)
            Right auditFd -> bracket (pure auditFd) closeFd $ \auditHandle -> do
              result <- try (writeEvent auditHandle event) :: IO (Either IOException (Either String ()))
              case result of
                Left _ -> pure (Left "state_unwritable")
                Right (Left reason) -> pure (Left reason)
                Right (Right ()) -> do
                  synced <- try (restore (fileSynchronise stateHandle)) :: IO (Either IOException ())
                  pure $ either (const (Left "state_unwritable")) (const (Right ())) synced

checkTail :: Fd -> IO (Either String ())
checkTail fd = do
  status <- try (getFdStatus fd) :: IO (Either IOException FileStatus)
  case status of
    Left _ -> pure (Left "state_unreadable")
    Right info ->
      if fileSize info == 0
        then pure (Right ())
        else do
          seekResult <- try (fdSeek fd AbsoluteSeek (fileSize info - 1)) :: IO (Either IOException FileOffset)
          case seekResult of
            Left _ -> pure (Left "state_unreadable")
            Right _ -> do
              readResult <- try (fdRead fd 1) :: IO (Either IOException (String, ByteCount))
              pure $ case readResult of
                Right ("\n", 1) -> Right ()
                Right _ -> Left "audit_corrupt"
                Left _ -> Left "state_unreadable"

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
              tailCheck <- checkTail handle
              case tailCheck of
                Left reason -> pure (Left reason)
                Right () -> do
                  stored <- try (writeBytes handle (BL.toStrict (encode event) <> "\n") >> fileSynchronise handle) :: IO (Either IOException ())
                  case stored of
                    Left _ -> pure (Left "state_unwritable")
                    Right () -> do
                      synced <- try (fileSynchronise directory) :: IO (Either IOException ())
                      pure $ either (const (Left "state_unwritable")) (const (Right ())) synced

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
