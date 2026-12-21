{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.Types.Core
  ( TaskId
  , taskIdText
  , mkTaskId
  , AttemptId
  , attemptIdText
  , mkAttemptId
  , ClientLabel
  , clientLabelText
  , mkClientLabel
  , TaskState (..)
  , initialState
  , isTerminal
  , stateToText
  , parseState
  , FailureReason (..)
  , failureReasonToText
  , parseFailureReason
  , TaskSpec (..)
  , Resources (..)
  , resourcePolicyError
  , LogStream (..)
  , LogLevel (..)
  , LogEntry (..)
  , Attempt (..)
  , Task (..)
  , newTask
  , currentAttempt
  , findAttempt
  , TaskError (..)
  , taskErrorText
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), Value (String), object, withObject, withText, (.:), (.:?), (.=))
import Data.Aeson.Types (Parser)
import Data.Char (isControl)
import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (UTCTime)
import HomeAgents.Types.Attachment (Attachment (..))
import HomeAgents.Types.GitHub (TaskRepositoryBinding (..))

newtype TaskId = TaskId Text
  deriving stock (Eq, Ord, Show)

newtype AttemptId = AttemptId Text
  deriving stock (Eq, Ord, Show)

newtype ClientLabel = ClientLabel Text
  deriving stock (Eq, Ord, Show)

taskIdText :: TaskId -> Text
taskIdText (TaskId t) = t

attemptIdText :: AttemptId -> Text
attemptIdText (AttemptId t) = t

clientLabelText :: ClientLabel -> Text
clientLabelText (ClientLabel t) = t

mkTaskId :: Text -> Either TaskError TaskId
mkTaskId t
  | T.null t || T.length t > 128 || isReserved t || not (validFirst (T.head t)) = Left (InvalidTaskId t)
  | T.all valid t = Right (TaskId t)
  | otherwise = Left (InvalidTaskId t)
  where
    valid c =
      (c >= 'a' && c <= 'z')
        || (c >= 'A' && c <= 'Z')
        || (c >= '0' && c <= '9')
        || c == '-'
        || c == '_'
        || c == '.'

mkAttemptId :: Text -> Either TaskError AttemptId
mkAttemptId t
  | T.null t || T.length t > 128 || isReserved t || not (validFirst (T.head t)) = Left (InvalidAttemptId t)
  | T.all valid t = Right (AttemptId t)
  | otherwise = Left (InvalidAttemptId t)
  where
    valid c =
      (c >= 'a' && c <= 'z')
        || (c >= 'A' && c <= 'Z')
        || (c >= '0' && c <= '9')
        || c == '-'
        || c == '_'
        || c == '.'

validFirst :: Char -> Bool
validFirst c =
  (c >= 'a' && c <= 'z')
    || (c >= 'A' && c <= 'Z')
    || (c >= '0' && c <= '9')
    || c == '_'

isReserved :: Text -> Bool
isReserved t = t == "." || t == ".."

mkClientLabel :: Text -> Either TaskError ClientLabel
mkClientLabel t
  | T.null t || T.length t > 64 || T.any isControl t = Left (InvalidClientLabel t)
  | otherwise = Right (ClientLabel t)

data TaskState
  = Queued
  | Starting
  | Running
  | Cancelling
  | Succeeded
  | Failed
  | Cancelled
  | Interrupted
  deriving stock (Eq, Ord, Show, Enum, Bounded)

initialState :: TaskState
initialState = Queued

isTerminal :: TaskState -> Bool
isTerminal state = case state of
  Succeeded -> True
  Failed -> True
  Cancelled -> True
  Interrupted -> True
  Queued -> False
  Starting -> False
  Running -> False
  Cancelling -> False

stateToText :: TaskState -> Text
stateToText state = case state of
  Queued -> "queued"
  Starting -> "starting"
  Running -> "running"
  Cancelling -> "cancelling"
  Succeeded -> "succeeded"
  Failed -> "failed"
  Cancelled -> "cancelled"
  Interrupted -> "interrupted"

parseState :: Text -> Maybe TaskState
parseState text = case text of
  "queued" -> Just Queued
  "starting" -> Just Starting
  "running" -> Just Running
  "cancelling" -> Just Cancelling
  "succeeded" -> Just Succeeded
  "failed" -> Just Failed
  "cancelled" -> Just Cancelled
  "interrupted" -> Just Interrupted
  _ -> Nothing

data FailureReason
  = StartupError
  | AgentError
  | Timeout
  | TeardownError
  | InternalError
  deriving stock (Eq, Ord, Show, Enum, Bounded)

failureReasonToText :: FailureReason -> Text
failureReasonToText reason = case reason of
  StartupError -> "startup_error"
  AgentError -> "agent_error"
  Timeout -> "timeout"
  TeardownError -> "teardown_error"
  InternalError -> "internal_error"

parseFailureReason :: Text -> Maybe FailureReason
parseFailureReason text = case text of
  "startup_error" -> Just StartupError
  "agent_error" -> Just AgentError
  "timeout" -> Just Timeout
  "teardown_error" -> Just TeardownError
  "internal_error" -> Just InternalError
  _ -> Nothing

data Resources = Resources
  { resourceCpu :: Maybe Int
  , resourceMemoryMiB :: Maybe Int
  , resourceTimeoutSeconds :: Maybe Int
  }
  deriving stock (Eq, Show)

instance ToJSON Resources where
  toJSON resources =
    object
      [ "cpu" .= resourceCpu resources
      , "memory_mib" .= resourceMemoryMiB resources
      , "timeout_seconds" .= resourceTimeoutSeconds resources
      ]

instance FromJSON Resources where
  parseJSON = withObject "Resources" $ \objectValue ->
    Resources
      <$> objectValue .:? "cpu"
      <*> objectValue .:? "memory_mib"
      <*> objectValue .:? "timeout_seconds"

resourcePolicyError :: Resources -> Maybe Text
resourcePolicyError resources
  | isJust (resourceCpu resources) || isJust (resourceMemoryMiB resources) =
      Just "resources cpu and memory_mib are not supported"
  | maybe False (<= 0) (resourceTimeoutSeconds resources) =
      Just "resources.timeout_seconds must be positive"
  | otherwise = Nothing

data TaskSpec = TaskSpec
  { taskPrompt :: Text
  , taskRepository :: Maybe Text
  , taskModel :: Maybe Text
  , taskResources :: Maybe Resources
  , taskSessionFile :: Maybe FilePath
  , taskAttachments :: [Attachment]
  }
  deriving stock (Eq, Show)

instance ToJSON TaskSpec where
  toJSON spec =
    object
      [ "prompt" .= taskPrompt spec
      , "repository" .= taskRepository spec
      , "model" .= taskModel spec
      , "resources" .= taskResources spec
      , "attachments" .= taskAttachments spec
      ]

instance FromJSON TaskSpec where
  parseJSON = withObject "TaskSpec" $ \objectValue ->
    TaskSpec
      <$> objectValue .: "prompt"
      <*> objectValue .:? "repository"
      <*> objectValue .:? "model"
      <*> objectValue .:? "resources"
      <*> pure Nothing
      <*> (maybe [] id <$> objectValue .:? "attachments")

data LogStream
  = AgentStream
  | RunnerStream
  | SystemStream
  | StderrStream
  deriving stock (Eq, Ord, Show, Enum, Bounded)

data LogLevel
  = DebugLevel
  | InfoLevel
  | WarnLevel
  | ErrorLevel
  deriving stock (Eq, Ord, Show, Enum, Bounded)

logStreamToText :: LogStream -> Text
logStreamToText stream = case stream of
  AgentStream -> "agent"
  RunnerStream -> "runner"
  SystemStream -> "system"
  StderrStream -> "stderr"

parseLogStream :: Text -> Maybe LogStream
parseLogStream text = case text of
  "agent" -> Just AgentStream
  "runner" -> Just RunnerStream
  "system" -> Just SystemStream
  "stderr" -> Just StderrStream
  _ -> Nothing

logLevelToText :: LogLevel -> Text
logLevelToText level = case level of
  DebugLevel -> "debug"
  InfoLevel -> "info"
  WarnLevel -> "warn"
  ErrorLevel -> "error"

parseLogLevel :: Text -> Maybe LogLevel
parseLogLevel text = case text of
  "debug" -> Just DebugLevel
  "info" -> Just InfoLevel
  "warn" -> Just WarnLevel
  "error" -> Just ErrorLevel
  _ -> Nothing

data LogEntry = LogEntry
  { logSeq :: Int
  , logTs :: UTCTime
  , logStream :: LogStream
  , logLevel :: LogLevel
  , logMessage :: Text
  }
  deriving stock (Eq, Show)

data Attempt = Attempt
  { attemptId :: AttemptId
  , attemptState :: TaskState
  , attemptStep :: Maybe Text
  , attemptPrompt :: Maybe Text
  , attemptCreatedAt :: UTCTime
  , attemptUpdatedAt :: UTCTime
  , attemptStartedAt :: Maybe UTCTime
  , attemptFinishedAt :: Maybe UTCTime
  , attemptReason :: Maybe FailureReason
  , attemptExitCode :: Maybe Int
  , attemptChangedFiles :: [Text]
  , attemptAttachments :: [Attachment]
  }
  deriving stock (Eq, Show)

data Task = Task
  { taskId :: TaskId
  , taskSpec :: TaskSpec
  , taskClient :: ClientLabel
  , taskCreatedAt :: UTCTime
  , taskAttempts :: NonEmpty Attempt
  , taskRepositoryBinding :: Maybe TaskRepositoryBinding
  }
  deriving stock (Eq, Show)

newTask :: TaskId -> AttemptId -> ClientLabel -> UTCTime -> TaskSpec -> Task
newTask tid aid client now spec =
  Task
    { taskId = tid
    , taskSpec = spec
    , taskClient = client
    , taskCreatedAt = now
    , taskAttempts = attempt :| []
    , taskRepositoryBinding = Nothing
    }
  where
    attempt =
      Attempt
        { attemptId = aid
        , attemptState = initialState
        , attemptStep = Nothing
        , attemptPrompt = Just (taskPrompt spec)
        , attemptCreatedAt = now
        , attemptUpdatedAt = now
        , attemptStartedAt = Nothing
        , attemptFinishedAt = Nothing
        , attemptReason = Nothing
        , attemptExitCode = Nothing
        , attemptChangedFiles = []
        , attemptAttachments = taskAttachments spec
        }

currentAttempt :: Task -> Attempt
currentAttempt = NE.last . taskAttempts

findAttempt :: AttemptId -> Task -> Maybe Attempt
findAttempt aid task = find ((== aid) . attemptId) (NE.toList (taskAttempts task))

instance ToJSON Attempt where
  toJSON attempt =
    object
      [ "attempt_id" .= attemptId attempt
      , "state" .= attemptState attempt
      , "step" .= attemptStep attempt
      , "prompt" .= attemptPrompt attempt
      , "created_at" .= attemptCreatedAt attempt
      , "updated_at" .= attemptUpdatedAt attempt
      , "started_at" .= attemptStartedAt attempt
      , "finished_at" .= attemptFinishedAt attempt
      , "reason" .= attemptReason attempt
      , "exit_code" .= attemptExitCode attempt
      , "changed_files" .= attemptChangedFiles attempt
      , "attachments" .= attemptAttachments attempt
      ]

instance FromJSON Attempt where
  parseJSON = withObject "Attempt" $ \objectValue ->
    Attempt
      <$> objectValue .: "attempt_id"
      <*> objectValue .: "state"
      <*> objectValue .:? "step"
      <*> objectValue .:? "prompt"
      <*> objectValue .: "created_at"
      <*> objectValue .: "updated_at"
      <*> objectValue .:? "started_at"
      <*> objectValue .:? "finished_at"
      <*> objectValue .:? "reason"
      <*> objectValue .:? "exit_code"
      <*> objectValue .: "changed_files"
      <*> (maybe [] id <$> objectValue .:? "attachments")

instance ToJSON Task where
  toJSON task =
    object
      [ "task_id" .= taskId task
      , "spec" .= taskSpec task
      , "client" .= taskClient task
      , "created_at" .= taskCreatedAt task
      , "attempts" .= NE.toList (taskAttempts task)
      , "repository_binding" .= taskRepositoryBinding task
      ]

instance FromJSON Task where
  parseJSON = withObject "Task" $ \objectValue -> do
    attempts <- objectValue .: "attempts" :: Parser [Attempt]
    case attempts of
      [] -> fail "task must have at least one attempt"
      first : rest ->
        Task
          <$> objectValue .: "task_id"
          <*> objectValue .: "spec"
          <*> objectValue .: "client"
          <*> objectValue .: "created_at"
          <*> pure (first :| rest)
          <*> (maybe Nothing id <$> objectValue .:? "repository_binding")

data TaskError
  = InvalidTaskId Text
  | InvalidAttemptId Text
  | InvalidClientLabel Text
  deriving stock (Eq, Show)

taskErrorText :: TaskError -> Text
taskErrorText err = case err of
  InvalidTaskId t -> "invalid task id: " <> t
  InvalidAttemptId t -> "invalid attempt id: " <> t
  InvalidClientLabel t -> "invalid client label: " <> t

instance ToJSON TaskId where
  toJSON = String . taskIdText

instance FromJSON TaskId where
  parseJSON = withText "TaskId" $ \text ->
    either (fail . T.unpack . taskErrorText) pure (mkTaskId text)

instance ToJSON AttemptId where
  toJSON = String . attemptIdText

instance FromJSON AttemptId where
  parseJSON = withText "AttemptId" $ \text ->
    either (fail . T.unpack . taskErrorText) pure (mkAttemptId text)

instance ToJSON ClientLabel where
  toJSON = String . clientLabelText

instance FromJSON ClientLabel where
  parseJSON = withText "ClientLabel" $ \text ->
    either (fail . T.unpack . taskErrorText) pure (mkClientLabel text)

instance ToJSON TaskState where
  toJSON = String . stateToText

instance FromJSON TaskState where
  parseJSON = withText "TaskState" $ \text ->
    maybe (fail ("unknown task state: " <> T.unpack text)) pure (parseState text)

instance ToJSON FailureReason where
  toJSON = String . failureReasonToText

instance FromJSON FailureReason where
  parseJSON = withText "FailureReason" $ \text ->
    maybe (fail ("unknown failure reason: " <> T.unpack text)) pure (parseFailureReason text)

instance ToJSON LogStream where
  toJSON = String . logStreamToText

instance FromJSON LogStream where
  parseJSON = withText "LogStream" $ \text ->
    maybe (fail ("unknown log stream: " <> T.unpack text)) pure (parseLogStream text)

instance ToJSON LogLevel where
  toJSON = String . logLevelToText

instance FromJSON LogLevel where
  parseJSON = withText "LogLevel" $ \text ->
    maybe (fail ("unknown log level: " <> T.unpack text)) pure (parseLogLevel text)

instance ToJSON LogEntry where
  toJSON entry =
    object
      [ "seq" .= logSeq entry
      , "ts" .= logTs entry
      , "stream" .= logStream entry
      , "level" .= logLevel entry
      , "message" .= logMessage entry
      ]

instance FromJSON LogEntry where
  parseJSON = withObject "LogEntry" $ \objectValue ->
    LogEntry
      <$> objectValue .: "seq"
      <*> objectValue .: "ts"
      <*> objectValue .: "stream"
      <*> objectValue .: "level"
      <*> objectValue .: "message"
