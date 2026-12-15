{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

module InnerLoop.GitHub.Audit
  ( BrokerAuditEvent (..)
  , appendBrokerAudit
  , readBrokerAudit
  ) where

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
import System.IO (hClose)
import System.Posix.Files (FileStatus, fileMode, fileOwner, getFileStatus, getSymbolicLinkStatus, isRegularFile, isSymbolicLink, setFileMode)
import System.Posix.IO (OpenFileFlags (..), OpenMode (WriteOnly, ReadOnly), closeFd, defaultFileFlags, fdToHandle, openFd)
import System.Posix.Types (Fd)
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

appendBrokerAudit :: FilePath -> BrokerAuditEvent -> IO (Either Text ())
appendBrokerAudit path event = mask $ \restore -> do
  validated <- validateAuditPath path
  case validated of
    Left err -> pure (Left err)
    Right () -> do
      result <- try $ bracket
        ( openFd path WriteOnly defaultFileFlags {creat = Just 0o600, nofollow = True, cloexec = True, append = True}
        )
        closeFd
        (\fd -> do
           _ <- restore (setFileMode path 0o600)
           let line = BL.toStrict (encode event) <> "\n"
           written <- restore (writeAll fd line)
           if written then restore (fileSynchronise fd) >> pure (Right ()) else pure (Left "audit_write_failed")
        )
      pure $ case result of
        Left (_ :: IOException) -> Left "audit_write_failed"
        Right value -> value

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
      | fromIntegral (fileOwner info) /= fromIntegral uid ->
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
       info <- getFileStatus path
       if not (isRegularFile info) || fileMode info .&. 0o077 /= 0
         then closeFd fd >> ioError (userError "audit_path_unsafe")
         else fdToHandle fd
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
