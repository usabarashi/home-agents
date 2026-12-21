{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.GitHub.Audit
  ( BrokerAuditEvent (..)
  , appendBrokerAudit
  , readBrokerAudit
  ) where

import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Exception (IOException, bracket, mask, try)

import Data.Aeson (FromJSON, ToJSON, eitherDecodeStrict', encode)
import Data.Bits ((.&.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BL
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import GHC.Generics (Generic)
import System.FilePath (takeDirectory)
import System.IO.Error (isDoesNotExistError)
import System.IO (Handle, IOMode (ReadWriteMode), hClose, hFileSize, hSeek, SeekMode (AbsoluteSeek), withBinaryFile)
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.Files (FileStatus, fileMode, fileOwner, fileSize, getFdStatus, getFileStatus, getSymbolicLinkStatus, isRegularFile, isSymbolicLink, setFdSize, setFileMode, setFileSize)
import System.Posix.IO (OpenFileFlags (..), OpenMode (WriteOnly, ReadOnly), closeFd, defaultFileFlags, fdToHandle, openFd)
import System.Posix.Types (Fd, FileOffset)
import System.Posix.IO.ByteString (fdWrite)
import System.Posix.Unistd (fileSynchronise)
import System.Posix.User (getEffectiveUserID)

data BrokerAuditEvent = BrokerAuditEvent
  { auditEventId :: Text
  , auditTime :: UTCTime
  , auditOperation :: Text
  , auditResult :: Text
  , auditTaskId :: Maybe Text
  , auditPublicationId :: Maybe Text
  , auditRepositoryId :: Maybe Integer
  , auditInstallationId :: Maybe Integer
  , auditRequesterId :: Maybe Text
  , auditOperatorUid :: Maybe Integer
  , auditSnapshotDigest :: Maybe Text
  , auditDetail :: Maybe Text
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON BrokerAuditEvent
instance FromJSON BrokerAuditEvent

auditWriteLock :: MVar ()
auditWriteLock = unsafePerformIO (newMVar ())
{-# NOINLINE auditWriteLock #-}

appendBrokerAudit :: FilePath -> BrokerAuditEvent -> IO (Either Text ())
appendBrokerAudit path event = mask $ \restore -> do
  validated <- validateAuditPath path
  case validated of
    Left err -> pure (Left err)
    Right () -> withMVar auditWriteLock $ \_ -> do
      recovered <- recoverIncompleteAuditTail path
      case recovered of
        Left err -> pure (Left err)
        Right () -> do
          result <- try $ bracket
            ( openFd path WriteOnly defaultFileFlags {creat = Just 0o600, nofollow = True, cloexec = True, append = True}
            )
            closeFd
            (\fd -> do
               _ <- restore (setFileMode path 0o600)
               infoResult <- try (getFdStatus fd) :: IO (Either IOException FileStatus)
               let originalSize = case infoResult of
                     Right info -> fromIntegral (fileSize info) :: Integer
                     Left _ -> 0
                   line = BL.toStrict (encode event) <> "\n"
               written <- restore (writeAll fd line)
               if written
                 then do
                   synced <- try (restore (fileSynchronise fd)) :: IO (Either IOException ())
                   pure $ case synced of
                     Left _ -> Left "audit_write_failed"
                     Right () -> Right ()
                 else do
                   _ <- try (setFdSize fd (fromIntegral originalSize)) :: IO (Either IOException ())
                   _ <- try (restore (fileSynchronise fd)) :: IO (Either IOException ())
                   pure (Left "audit_write_failed")
            )
          pure $ case result of
            Left (_ :: IOException) -> Left "audit_write_failed"
            Right value -> value

recoverIncompleteAuditTail :: FilePath -> IO (Either Text ())
recoverIncompleteAuditTail path = do
  result <- try $ withBinaryFile path ReadWriteMode $ \handle -> do
    size <- hFileSize handle
    if size <= 0
      then pure ()
      else do
        let sizeOffset = fromIntegral size :: FileOffset
        lastByte <- readAt handle (sizeOffset - 1) 1
        if lastByte == BS.singleton 10
          then pure ()
          else do
            keep <- findLastNewline handle sizeOffset
            _ <- hClose handle
            setFileSize path keep
  pure $ case result of
    Left (_ :: IOException) -> Left "audit_write_failed"
    Right () -> Right ()
  where
    readAt :: Handle -> FileOffset -> Int -> IO BS.ByteString
    readAt handle offset count = do
      hSeek handle AbsoluteSeek (fromIntegral offset)
      BS.hGet handle count
    findLastNewline :: Handle -> FileOffset -> IO FileOffset
    findLastNewline handle size = go size
      where
        go offset
          | offset <= 0 = pure 0
          | otherwise = do
              let chunkSize = min 4096 offset
                  start = offset - chunkSize
              bytes <- readAt handle start (fromIntegral chunkSize)
              case BS.elemIndexEnd 10 bytes of
                Just index -> pure (start + fromIntegral index + 1)
                Nothing -> go start

writeAll :: Fd -> BS.ByteString -> IO Bool
writeAll fd bytes = go 0
  where
    go offset
      | offset >= BS.length bytes = pure True
      | otherwise = do
          written <- fdWrite fd (BS.drop offset bytes)
          let count = fromIntegral written :: Int
          if count <= 0 then pure False else go (offset + count)

validateAuditPath :: FilePath -> IO (Either Text ())
validateAuditPath path = do
  uid <- getEffectiveUserID
  dirInfo <- try (getFileStatus (takeDirectory path)) :: IO (Either IOException FileStatus)
  case dirInfo of
    Left _ -> pure (Left "audit_directory_unavailable")
    Right info
      | fileOwner info /= uid ->
          pure (Left "audit_directory_unsafe")
      | fileMode info .&. 0o066 /= 0 ->
          pure (Left "audit_directory_unsafe")
      | otherwise -> checkFile
  where
    checkFile = do
      existing <- try (getSymbolicLinkStatus path) :: IO (Either IOException FileStatus)
      case existing of
        Left err
          | isDoesNotExistError err -> pure (Right ())
          | otherwise -> pure (Left "audit_path_unavailable")
        Right info
          | isSymbolicLink info -> pure (Left "audit_path_unsafe")
          | isRegularFile info -> pure (Right ())
          | otherwise -> pure (Left "audit_path_unsafe")

readBrokerAudit :: FilePath -> IO (Either Text [BrokerAuditEvent])
readBrokerAudit path = do
  result <- try $ bracket
    (do
       fd <- openFd path ReadOnly defaultFileFlags {nofollow = True, cloexec = True}
       infoResult <- try (getFdStatus fd) :: IO (Either IOException FileStatus)
       case infoResult of
         Left err -> closeFd fd >> ioError err
         Right info
           | not (isRegularFile info) || fileMode info .&. 0o077 /= 0 ->
               closeFd fd >> ioError (userError "audit_path_unsafe")
           | otherwise -> do
               converted <- try (fdToHandle fd) :: IO (Either IOException Handle)
               case converted of
                 Left err -> closeFd fd >> ioError err
                 Right handle -> pure handle
    )
    hClose
    (\handle -> do
       bytes <- BS.hGetContents handle
       pure (traverse eitherDecodeStrict' (filter (not . BS.null) (BS8.lines bytes)))
    )
  pure $ case result of
    Left (_ :: IOException) -> Left "audit_unavailable"
    Right (Left _) -> Left "audit_corrupt"
    Right (Right events) -> Right events
