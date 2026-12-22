{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.Types.Session
  ( SessionAttempt (..)
  , SessionSummary (..)
  , SessionInfo (..)
  , SessionDetail (..)
  , taskSessionAttempt
  , taskSessionSummary
  , taskSessionInfo
  , taskSessionDetail
  , sessionPromptExcerpt
  , TaskStatus (..)
  , taskStatus
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), Value, object, withObject, (.:), (.:?), (.=))
import Data.Aeson.Types (Parser)
import Data.Maybe (fromMaybe)
import qualified Data.List.NonEmpty as NE
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (UTCTime)
import HomeAgents.Types.Attachment (Attachment (..))
import HomeAgents.Types.Core
import HomeAgents.Types.GitHub (TaskRepositoryBinding)

data SessionAttempt = SessionAttempt
  { sessionAttemptId :: AttemptId
  , sessionAttemptState :: TaskState
  , sessionAttemptPrompt :: Maybe Text
  , sessionAttemptStartedAt :: Maybe UTCTime
  , sessionAttemptFinishedAt :: Maybe UTCTime
  , sessionAttemptAttachments :: [Attachment]
  }
  deriving stock (Eq, Show)

data SessionSummary = SessionSummary
  { summaryTaskId :: TaskId
  , summaryCreatedAt :: UTCTime
  , summaryUpdatedAt :: UTCTime
  , summaryState :: TaskState
  , summaryPromptExcerpt :: Text
  , summaryRepository :: Maybe Text
  , summaryClient :: ClientLabel
  }
  deriving stock (Eq, Show)

data SessionInfo = SessionInfo
  { infoTaskId :: TaskId
  , infoCreatedAt :: UTCTime
  , infoUpdatedAt :: UTCTime
  , infoState :: TaskState
  , infoPrompt :: Text
  , infoRepository :: Maybe Text
  , infoClient :: ClientLabel
  }
  deriving stock (Eq, Show)

data SessionDetail = SessionDetail
  { detailSession :: SessionInfo
  , detailAttempts :: [SessionAttempt]
  , detailChangedFiles :: [Text]
  , detailLogCursor :: Text
  }
  deriving stock (Eq, Show)

taskSessionAttempt :: Attempt -> SessionAttempt
taskSessionAttempt attempt =
  SessionAttempt
    { sessionAttemptId = attemptId attempt
    , sessionAttemptState = attemptState attempt
    , sessionAttemptPrompt = attemptPrompt attempt
    , sessionAttemptStartedAt = attemptStartedAt attempt
    , sessionAttemptFinishedAt = attemptFinishedAt attempt
    , sessionAttemptAttachments = attemptAttachments attempt
    }

taskSessionSummary :: Task -> SessionSummary
taskSessionSummary task =
  SessionSummary
    { summaryTaskId = taskId task
    , summaryCreatedAt = taskCreatedAt task
    , summaryUpdatedAt = attemptUpdatedAt attempt
    , summaryState = attemptState attempt
    , summaryPromptExcerpt = sessionPromptExcerpt (taskPrompt (taskSpec task))
    , summaryRepository = taskRepository (taskSpec task)
    , summaryClient = taskClient task
    }
  where
    attempt = currentAttempt task

taskSessionInfo :: Task -> SessionInfo
taskSessionInfo task =
  SessionInfo
    { infoTaskId = taskId task
    , infoCreatedAt = taskCreatedAt task
    , infoUpdatedAt = attemptUpdatedAt attempt
    , infoState = attemptState attempt
    , infoPrompt = taskPrompt (taskSpec task)
    , infoRepository = taskRepository (taskSpec task)
    , infoClient = taskClient task
    }
  where
    attempt = currentAttempt task

taskSessionDetail :: Task -> [LogEntry] -> SessionDetail
taskSessionDetail task logs =
  SessionDetail
    { detailSession = taskSessionInfo task
    , detailAttempts = map taskSessionAttempt (NE.toList (taskAttempts task))
    , detailChangedFiles = attemptChangedFiles (currentAttempt task)
    , detailLogCursor = T.pack (show (foldr (max . logSeq) 0 logs))
    }

sessionPromptExcerpt :: Text -> Text
sessionPromptExcerpt = T.take 200

instance ToJSON SessionAttempt where
  toJSON attempt =
    object
      [ "attempt_id" .= sessionAttemptId attempt
      , "state" .= sessionAttemptState attempt
      , "prompt" .= sessionAttemptPrompt attempt
      , "started_at" .= sessionAttemptStartedAt attempt
      , "finished_at" .= sessionAttemptFinishedAt attempt
      , "attachments" .= sessionAttemptAttachments attempt
      ]

instance FromJSON SessionAttempt where
  parseJSON = withObject "SessionAttempt" $ \objectValue ->
    SessionAttempt
      <$> objectValue .: "attempt_id"
      <*> objectValue .: "state"
      <*> objectValue .:? "prompt"
      <*> objectValue .:? "started_at"
      <*> objectValue .:? "finished_at"
      <*> (fromMaybe [] <$> objectValue .:? "attachments")

instance ToJSON SessionSummary where
  toJSON summary =
    object
      [ "task_id" .= summaryTaskId summary
      , "created_at" .= summaryCreatedAt summary
      , "updated_at" .= summaryUpdatedAt summary
      , "state" .= summaryState summary
      , "prompt_excerpt" .= summaryPromptExcerpt summary
      , "repository" .= summaryRepository summary
      , "client" .= sessionClientJSON (summaryClient summary)
      ]

instance FromJSON SessionSummary where
  parseJSON = withObject "SessionSummary" $ \objectValue ->
    SessionSummary
      <$> objectValue .: "task_id"
      <*> objectValue .: "created_at"
      <*> objectValue .: "updated_at"
      <*> objectValue .: "state"
      <*> objectValue .: "prompt_excerpt"
      <*> objectValue .:? "repository"
      <*> (objectValue .: "client" >>= parseSessionClient)

instance ToJSON SessionInfo where
  toJSON info =
    object
      [ "task_id" .= infoTaskId info
      , "created_at" .= infoCreatedAt info
      , "updated_at" .= infoUpdatedAt info
      , "state" .= infoState info
      , "prompt" .= infoPrompt info
      , "repository" .= infoRepository info
      , "client" .= sessionClientJSON (infoClient info)
      ]

instance FromJSON SessionInfo where
  parseJSON = withObject "SessionInfo" $ \objectValue ->
    SessionInfo
      <$> objectValue .: "task_id"
      <*> objectValue .: "created_at"
      <*> objectValue .: "updated_at"
      <*> objectValue .: "state"
      <*> objectValue .: "prompt"
      <*> objectValue .:? "repository"
      <*> (objectValue .: "client" >>= parseSessionClient)

instance ToJSON SessionDetail where
  toJSON detail =
    object
      [ "session" .= detailSession detail
      , "attempts" .= detailAttempts detail
      , "changed_files" .= detailChangedFiles detail
      , "log_cursor" .= detailLogCursor detail
      ]

instance FromJSON SessionDetail where
  parseJSON = withObject "SessionDetail" $ \objectValue ->
    SessionDetail
      <$> objectValue .: "session"
      <*> objectValue .: "attempts"
      <*> objectValue .: "changed_files"
      <*> objectValue .: "log_cursor"

sessionClientJSON :: ClientLabel -> Value
sessionClientJSON client = object ["label" .= clientLabelText client]

parseSessionClient :: Value -> Parser ClientLabel
parseSessionClient = withObject "SessionClient" $ \objectValue -> do
  label <- objectValue .: "label"
  either (fail . T.unpack . taskErrorText) pure (mkClientLabel label)


data TaskStatus = TaskStatus
  { statusTaskId :: TaskId
  , statusAttemptId :: AttemptId
  , statusState :: TaskState
  , statusStep :: Maybe Text
  , statusCreatedAt :: UTCTime
  , statusUpdatedAt :: UTCTime
  , statusStartedAt :: Maybe UTCTime
  , statusFinishedAt :: Maybe UTCTime
  , statusRecentLogs :: [LogEntry]
  , statusChangedFiles :: [Text]
  , statusExitCode :: Maybe Int
  , statusReason :: Maybe FailureReason
  , statusClient :: ClientLabel
  , statusRepositoryBinding :: Maybe TaskRepositoryBinding
  , statusPublication :: Maybe Value
  }
  deriving stock (Eq, Show)

taskStatus :: Task -> [LogEntry] -> TaskStatus
taskStatus task logs =
  TaskStatus
    { statusTaskId = taskId task
    , statusAttemptId = attemptId attempt
    , statusState = attemptState attempt
    , statusStep = attemptStep attempt
    , statusCreatedAt = taskCreatedAt task
    , statusUpdatedAt = attemptUpdatedAt attempt
    , statusStartedAt = attemptStartedAt attempt
    , statusFinishedAt = attemptFinishedAt attempt
    , statusRecentLogs = logs
    , statusChangedFiles = attemptChangedFiles attempt
    , statusExitCode = attemptExitCode attempt
    , statusReason = attemptReason attempt
    , statusClient = taskClient task
    , statusRepositoryBinding = taskRepositoryBinding task
    , statusPublication = Nothing
    }
  where
    attempt = currentAttempt task

instance ToJSON TaskStatus where
  toJSON status =
    object
      [ "task_id" .= statusTaskId status
      , "attempt_id" .= statusAttemptId status
      , "state" .= statusState status
      , "step" .= statusStep status
      , "created_at" .= statusCreatedAt status
      , "updated_at" .= statusUpdatedAt status
      , "started_at" .= statusStartedAt status
      , "finished_at" .= statusFinishedAt status
      , "recent_logs" .= statusRecentLogs status
      , "changed_files" .= statusChangedFiles status
      , "exit" .= fmap (\code -> object ["code" .= code]) (statusExitCode status)
      , "reason" .= statusReason status
      , "client" .= object ["label" .= clientLabelText (statusClient status)]
      , "repository_binding" .= statusRepositoryBinding status
      , "publication" .= statusPublication status
      ]
