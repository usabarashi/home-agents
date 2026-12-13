{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

module InnerLoop.Retention
  ( RetentionPhase (..)
  , RetentionRecord (..)
  , retentionPath
  , readRetentionRecord
  , readRetentionRecordAt
  , blocksResume
  , exclusionReason
  ) where

import Control.Exception (IOException, bracket, mask, onException, try)
import Data.Aeson (FromJSON, ToJSON, eitherDecodeStrict')
import qualified Data.ByteString as BS
import Data.Text (Text, unpack)
import Data.Time.Clock (UTCTime)
import GHC.Generics (Generic)
import InnerLoop.Types (TaskId, taskIdText)
import System.FilePath ((</>))
import Control.Monad (void)
import System.IO (Handle, hClose)
import System.IO.Error (isDoesNotExistError)
import System.Posix.Files (FileStatus, fileSize, getFdStatus, isRegularFile)
import System.Posix.IO (OpenFileFlags (cloexec, directory, nofollow, nonBlock), OpenMode (ReadOnly), closeFd, defaultFileFlags, fdToHandle, openFd, openFdAt)
import System.Posix.Types (Fd)

data RetentionPhase
  = RetentionDeleting
  | RetentionDeleted
  | RetentionFailed
  deriving (Eq, Show, Generic)

instance ToJSON RetentionPhase
instance FromJSON RetentionPhase

data RetentionRecord = RetentionRecord
  { retentionTaskId :: Text
  , retentionGeneration :: Integer
  , retentionStoppedAt :: UTCTime
  , retentionPhase :: RetentionPhase
  , retentionStartedAt :: UTCTime
  , retentionFinishedAt :: Maybe UTCTime
  , retentionOperator :: Text
  , retentionError :: Maybe Text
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
  opened <- try (openFd (root </> "state") ReadOnly defaultFileFlags {directory = True, nofollow = True, cloexec = True}) :: IO (Either IOException Fd)
  case opened of
    Left err
      | isDoesNotExistError err -> pure (Right Nothing)
      | otherwise -> pure (Left "state_unreadable")
    Right stateFd -> do
      result <- try (bracket (pure stateFd) closeFd (\fd -> restore (readRetentionRecordAt fd taskId))) :: IO (Either IOException (Either String (Maybe RetentionRecord)))
      pure $ either (const (Left "state_unreadable")) id result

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
  | not (validPhase record) = Left "invalid retention phase"
  | otherwise = Right record

validRetentionError :: Text -> Bool
validRetentionError code = code `elem` ["delete_failed"]

validPhase :: RetentionRecord -> Bool
validPhase record =
  case retentionPhase record of
    RetentionDeleting ->
      retentionFinishedAt record == Nothing && retentionError record == Nothing
    RetentionDeleted ->
      retentionFinishedAt record /= Nothing && retentionError record == Nothing
    RetentionFailed ->
      retentionFinishedAt record /= Nothing && maybe False validRetentionError (retentionError record)
