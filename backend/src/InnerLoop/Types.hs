{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

module InnerLoop.Types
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
  , TaskRepositoryCapability (..)
  , TaskPullRequestBinding (..)
  , PullRequestCheckRun (..)
  , PullRequestCommitStatus (..)
  , PullRequestCiEvidence (..)
  , PullRequestMergeTarget (..)
  , MergeExecutionResult (..)
  , MergeReconciliationResult (..)
  , PullRequestUpdateTarget (..)
  , PullRequestUpdateExecutionResult (..)
  , PullRequestUpdateReconciliationResult (..)
  , TaskRepositoryBinding (..)
  , Task (..)
  , newTask
  , currentAttempt
  , findAttempt
  , TaskStatus (..)
  , taskStatus
  , SessionAttempt (..)
  , SessionSummary (..)
  , SessionInfo (..)
  , SessionDetail (..)
  , taskSessionAttempt
  , taskSessionSummary
  , taskSessionInfo
  , taskSessionDetail
  , sessionPromptExcerpt
  , TaskError (..)
  , taskErrorText
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), Value (String), object, withObject, withText, (.:), (.:?), (.=))
import qualified Data.Aeson as Aeson
import Data.Aeson.Types (Parser)
import Data.Char (isControl)
import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isJust)
import qualified Data.List.NonEmpty as NE
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (UTCTime)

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
  }
  deriving stock (Eq, Show)

instance ToJSON TaskSpec where
  toJSON spec =
    object
      [ "prompt" .= taskPrompt spec
      , "repository" .= taskRepository spec
      , "model" .= taskModel spec
      , "resources" .= taskResources spec
      ]

instance FromJSON TaskSpec where
  parseJSON = withObject "TaskSpec" $ \objectValue ->
    TaskSpec
      <$> objectValue .: "prompt"
      <*> objectValue .:? "repository"
      <*> objectValue .:? "model"
      <*> objectValue .:? "resources"
      <*> pure Nothing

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
  }
  deriving stock (Eq, Show)

data TaskRepositoryCapability = TaskRepositoryReadOnly | TaskRepositoryEditable
  deriving stock (Eq, Show)

data PullRequestCheckRun = PullRequestCheckRun
  { pullRequestCheckRunId :: Integer
  , pullRequestCheckRunName :: Text
  , pullRequestCheckRunStatus :: Text
  , pullRequestCheckRunConclusion :: Maybe Text
  , pullRequestCheckRunHeadSha :: Text
  , pullRequestCheckRunAppId :: Maybe Integer
  , pullRequestCheckRunAppSlug :: Maybe Text
  }
  deriving stock (Eq, Show)

instance ToJSON PullRequestCheckRun where
  toJSON run =
    object
      [ "id" .= pullRequestCheckRunId run
      , "name" .= pullRequestCheckRunName run
      , "status" .= pullRequestCheckRunStatus run
      , "conclusion" .= pullRequestCheckRunConclusion run
      , "head_sha" .= pullRequestCheckRunHeadSha run
      , "app_id" .= pullRequestCheckRunAppId run
      , "app_slug" .= pullRequestCheckRunAppSlug run
      ]

instance FromJSON PullRequestCheckRun where
  parseJSON = withObject "PullRequestCheckRun" $ \objectValue ->
    PullRequestCheckRun
      <$> objectValue .: "id"
      <*> objectValue .: "name"
      <*> objectValue .: "status"
      <*> objectValue .:? "conclusion"
      <*> objectValue .: "head_sha"
      <*> objectValue .:? "app_id"
      <*> objectValue .:? "app_slug"

data PullRequestCommitStatus = PullRequestCommitStatus
  { pullRequestStatusContext :: Text
  , pullRequestStatusState :: Text
  , pullRequestStatusHeadSha :: Text
  , pullRequestStatusCreatorId :: Maybe Integer
  , pullRequestStatusCreatorLogin :: Maybe Text
  }
  deriving stock (Eq, Show)

instance ToJSON PullRequestCommitStatus where
  toJSON status =
    object
      [ "context" .= pullRequestStatusContext status
      , "state" .= pullRequestStatusState status
      , "head_sha" .= pullRequestStatusHeadSha status
      , "creator_id" .= pullRequestStatusCreatorId status
      , "creator_login" .= pullRequestStatusCreatorLogin status
      ]

instance FromJSON PullRequestCommitStatus where
  parseJSON = withObject "PullRequestCommitStatus" $ \objectValue ->
    PullRequestCommitStatus
      <$> objectValue .: "context"
      <*> objectValue .: "state"
      <*> objectValue .: "head_sha"
      <*> objectValue .:? "creator_id"
      <*> objectValue .:? "creator_login"

data PullRequestCiEvidence = PullRequestCiEvidence
  { ciRepositoryId :: Integer
  , ciPullRequestNumber :: Integer
  , ciHeadSha :: Text
  , ciComplete :: Bool
  , ciState :: Text
  , ciReason :: Maybe Text
  , ciCheckRuns :: [PullRequestCheckRun]
  , ciStatuses :: [PullRequestCommitStatus]
  }
  deriving stock (Eq, Show)

instance ToJSON PullRequestCiEvidence where
  toJSON evidence =
    object
      [ "repository_id" .= ciRepositoryId evidence
      , "pull_request_number" .= ciPullRequestNumber evidence
      , "head_sha" .= ciHeadSha evidence
      , "complete" .= ciComplete evidence
      , "state" .= ciState evidence
      , "reason" .= ciReason evidence
      , "check_runs" .= ciCheckRuns evidence
      , "statuses" .= ciStatuses evidence
      ]

instance FromJSON PullRequestCiEvidence where
  parseJSON = withObject "PullRequestCiEvidence" $ \objectValue ->
    PullRequestCiEvidence
      <$> objectValue .: "repository_id"
      <*> objectValue .: "pull_request_number"
      <*> objectValue .: "head_sha"
      <*> objectValue .: "complete"
      <*> objectValue .: "state"
      <*> objectValue .:? "reason"
      <*> objectValue .: "check_runs"
      <*> objectValue .: "statuses"

data TaskPullRequestBinding = TaskPullRequestBinding
  { taskPullRequestNumber :: Integer
  , taskPullRequestId :: Integer
  , taskPullRequestBaseRef :: Text
  , taskPullRequestBaseSha :: Text
  , taskPullRequestHeadRepositoryId :: Integer
  , taskPullRequestHeadRef :: Text
  , taskPullRequestHeadSha :: Text
  }
  deriving stock (Eq, Show)

instance ToJSON TaskPullRequestBinding where
  toJSON binding =
    object
      [ "pull_request_number" .= taskPullRequestNumber binding
      , "pull_request_id" .= taskPullRequestId binding
      , "base_ref" .= taskPullRequestBaseRef binding
      , "base_sha" .= taskPullRequestBaseSha binding
      , "head_repository_id" .= taskPullRequestHeadRepositoryId binding
      , "head_ref" .= taskPullRequestHeadRef binding
      , "head_sha" .= taskPullRequestHeadSha binding
      ]

instance FromJSON TaskPullRequestBinding where
  parseJSON = withObject "TaskPullRequestBinding" $ \objectValue ->
    TaskPullRequestBinding
      <$> objectValue .: "pull_request_number"
      <*> objectValue .: "pull_request_id"
      <*> objectValue .: "base_ref"
      <*> objectValue .: "base_sha"
      <*> objectValue .: "head_repository_id"
      <*> objectValue .: "head_ref"
      <*> objectValue .: "head_sha"

data PullRequestMergeTarget = PullRequestMergeTarget
  { mergeTargetRepositoryId :: Integer
  , mergeTargetPullRequestNumber :: Integer
  , mergeTargetPullRequestId :: Integer
  , mergeTargetHeadRepositoryId :: Integer
  , mergeTargetHeadSha :: Text
  , mergeTargetBaseRef :: Text
  , mergeTargetBaseSha :: Text
  , mergeTargetMethod :: Text
  }
  deriving stock (Eq, Show)

data MergeExecutionResult
  = MergeExecutionMerged Text
  | MergeExecutionOutcomeUnknown
  | MergeExecutionDenied Text
  deriving stock (Eq, Show)

data MergeReconciliationResult
  = MergeReconciledMerged (Maybe Text)
  | MergeReconciledOpen
  | MergeReconciledClosed
  deriving stock (Eq, Show)

data PullRequestUpdateTarget = PullRequestUpdateTarget
  { updateOperationId :: Text
  , updateRepositoryId :: Integer
  , updatePullRequestNumber :: Integer
  , updatePullRequestId :: Integer
  , updateHeadRepositoryId :: Integer
  , updateHeadRef :: Text
  , updateExpectedHeadSha :: Text
  , updateBaseRef :: Text
  , updateBaseSha :: Text
  , updateTreeSha :: Text
  , updateCommitMessage :: Text
  }
  deriving stock (Eq, Show)

data PullRequestUpdateExecutionResult
  = PullRequestUpdateCompleted Text
  | PullRequestUpdateOutcomeUnknown
  | PullRequestUpdateDenied Text
  deriving stock (Eq, Show)

data PullRequestUpdateReconciliationResult
  = UpdateReconciledSucceeded Text
  | UpdateReconciledNotApplied
  | UpdateReconciledConflict
  deriving stock (Eq, Show)

data TaskRepositoryBinding = TaskRepositoryBinding
  { taskBindingRepositoryUrl :: Text
  , taskBindingRepositoryId :: Integer
  , taskBindingOwnerId :: Integer
  , taskBindingOwnerLogin :: Text
  , taskBindingRepositoryName :: Text
  , taskBindingInstallationId :: Maybe Integer
  , taskBindingCapability :: TaskRepositoryCapability
  , taskBindingDefaultBranch :: Text
  , taskBindingPullRequest :: Maybe TaskPullRequestBinding
  , taskBindingPublicationMode :: Maybe Text
  }
  deriving stock (Eq, Show)

instance ToJSON TaskRepositoryBinding where
  toJSON binding =
    object
      [ "repository_url" .= taskBindingRepositoryUrl binding
      , "repository_id" .= taskBindingRepositoryId binding
      , "owner_id" .= taskBindingOwnerId binding
      , "owner_login" .= taskBindingOwnerLogin binding
      , "repository_name" .= taskBindingRepositoryName binding
      , "installation_id" .= taskBindingInstallationId binding
      , "capability" .= capabilityText (taskBindingCapability binding)
      , "default_branch" .= taskBindingDefaultBranch binding
      , "pull_request" .= taskBindingPullRequest binding
      , "publication_mode" .= taskBindingPublicationMode binding
      ]

instance FromJSON TaskRepositoryBinding where
  parseJSON = withObject "TaskRepositoryBinding" $ \objectValue -> do
    capability <- objectValue .: "capability"
    parsedCapability <- case (capability :: Text) of
      "editable" -> pure TaskRepositoryEditable
      "read_only" -> pure TaskRepositoryReadOnly
      _ -> fail "unknown repository capability"
    TaskRepositoryBinding
      <$> objectValue .: "repository_url"
      <*> objectValue .: "repository_id"
      <*> objectValue .: "owner_id"
      <*> objectValue .: "owner_login"
      <*> objectValue .: "repository_name"
      <*> objectValue .:? "installation_id"
      <*> pure parsedCapability
      <*> objectValue .: "default_branch"
      <*> objectValue .:? "pull_request"
      <*> objectValue .:? "publication_mode"

capabilityText :: TaskRepositoryCapability -> Text
capabilityText capability = case capability of
  TaskRepositoryEditable -> "editable"
  TaskRepositoryReadOnly -> "read_only"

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

data SessionAttempt = SessionAttempt
  { sessionAttemptId :: AttemptId
  , sessionAttemptState :: TaskState
  , sessionAttemptPrompt :: Maybe Text
  , sessionAttemptStartedAt :: Maybe UTCTime
  , sessionAttemptFinishedAt :: Maybe UTCTime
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
      ]

instance FromJSON SessionAttempt where
  parseJSON = withObject "SessionAttempt" $ \objectValue ->
    SessionAttempt
      <$> objectValue .: "attempt_id"
      <*> objectValue .: "state"
      <*> objectValue .:? "prompt"
      <*> objectValue .:? "started_at"
      <*> objectValue .:? "finished_at"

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
