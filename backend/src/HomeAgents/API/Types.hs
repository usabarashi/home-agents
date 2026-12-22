{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeOperators #-}

module HomeAgents.API.Types
  ( maxRequestBodyBytes
  , maxWorkspaceRequestBodyBytes
  , maxLogLimit
  , maxSessionLimit
  , maxResponseBytes
  , maxPromptBytes
  , maxAttachmentRequestBodyBytes
  , repositoryWaitMicros
  , CancelResponses
  , API
  , AttachmentUpload (..)
  , StartTaskRequest (..)
  , MessageTaskRequest (..)
  , WorkspaceListing (..)
  , WorkspaceFileResponse (..)
  , SaveFileRequest (..)
  , SaveFileResponse (..)
  , StartTaskResponse (..)
  , CancelTaskResponse (..)
  , ResumeTaskResponse (..)
  , LogsResponse (..)
  , SessionsResponse (..)
  , Health (..)
  , ErrorResponse (..)
  , GitHubAccess (..)
  , ApiConfig (..)
  , AppEnv (..)
  , newAppEnv
  , newAppEnvWithPersistence
  , newAppEnvWithPersistenceAndAttachmentStore
  ) where

import Control.Concurrent (ThreadId)
import Control.Monad (unless)
import Control.Concurrent.MVar (MVar, newMVar)
import Control.Concurrent.STM (TVar, newTVarIO)
import Data.Aeson (FromJSON (..), ToJSON (..), Value (..), object, withObject, (.:), (.:?), (.=))
import Data.Aeson.Types (Parser)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import Data.IORef (IORef, newIORef)
import Data.Foldable (toList)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import HomeAgents.Attachment (AttachmentStore, AttachmentUpload (..), defaultAttachmentConfig, newAttachmentStore)
import HomeAgents.GitHub.Gateway (GitHubGatewayConfig)
import HomeAgents.Persistence (Persistence, acquirePersistenceLock, persistenceErrorText)
import HomeAgents.Repository (RepositoryPolicy)
import HomeAgents.Runner (Runner)
import HomeAgents.Store (Store)
import HomeAgents.Types
import HomeAgents.Workspace (WorkspaceEntry (..), WorkspaceEntryKind (..))
import Servant

maxRequestBodyBytes :: Int
maxRequestBodyBytes = 256 * 1024

maxWorkspaceRequestBodyBytes :: Int
maxWorkspaceRequestBodyBytes = 2 * 1024 * 1024

maxLogLimit :: Int
maxLogLimit = 1000

maxSessionLimit :: Int
maxSessionLimit = 100

maxResponseBytes :: Int
maxResponseBytes = 1024 * 1024

maxPromptBytes :: Int
maxPromptBytes = 128 * 1024

maxAttachmentRequestBodyBytes :: Int
maxAttachmentRequestBodyBytes = 16 * 1024 * 1024

repositoryWaitMicros :: Int
repositoryWaitMicros = 30 * 1000000

type CancelResponses = '[WithStatus 200 CancelTaskResponse, WithStatus 202 CancelTaskResponse]

type API =
  "healthz" :> Get '[JSON] Health
    :<|> "v1" :> "tasks" :> ReqBody '[JSON] StartTaskRequest :> Header "X-Home-Agents-Client" Text :> Verb 'POST 202 '[JSON] StartTaskResponse
    :<|> "v1" :> "tasks" :> Capture "task_id" Text :> Get '[JSON] TaskStatus
    :<|> "v1" :> "tasks" :> Capture "task_id" Text :> "cancel" :> UVerb 'POST '[JSON] CancelResponses
    :<|> "v1" :> "tasks" :> Capture "task_id" Text :> "resume" :> Header "X-Home-Agents-Client" Text :> Verb 'POST 202 '[JSON] ResumeTaskResponse
    :<|> "v1" :> "tasks" :> Capture "task_id" Text :> "messages" :> ReqBody '[JSON] MessageTaskRequest :> Header "X-Home-Agents-Client" Text :> Verb 'POST 202 '[JSON] ResumeTaskResponse
    :<|> "v1" :> "tasks" :> Capture "task_id" Text :> "attachments" :> Capture "attachment_id" Text :> Raw
    :<|> "v1" :> "tasks" :> Capture "task_id" Text :> "files" :> QueryParam "path" Text :> Get '[JSON] WorkspaceListing
    :<|> "v1" :> "tasks" :> Capture "task_id" Text :> "file" :> QueryParam "path" Text :> Get '[JSON] WorkspaceFileResponse
    :<|> "v1" :> "tasks" :> Capture "task_id" Text :> "file" :> ReqBody '[JSON] SaveFileRequest :> Put '[JSON] SaveFileResponse
    :<|> "v1" :> "tasks" :> Capture "task_id" Text :> "logs" :> QueryParam "since" Text :> QueryParam "limit" Int :> Get '[JSON] LogsResponse
    :<|> "v1" :> "sessions" :> QueryParam "limit" Int :> QueryParam "cursor" Text :> Get '[JSON] SessionsResponse
    :<|> "v1" :> "sessions" :> Capture "session_id" Text :> Get '[JSON] SessionDetail

data StartTaskRequest = StartTaskRequest
  { startPrompt :: Text
  , startRepository :: Maybe Text
  , startResearchRepository :: Maybe Text
  , startPullRequest :: Maybe Integer
  , startPublicationMode :: Maybe Text
  , startModel :: Maybe Text
  , startResources :: Maybe Resources
  , startAttachments :: [AttachmentUpload]
  }
  deriving stock (Eq, Show)

instance FromJSON StartTaskRequest where
  parseJSON = withObject "StartTaskRequest" $ \objectValue ->
    StartTaskRequest
      <$> objectValue .: "prompt"
      <*> objectValue .:? "repository"
      <*> objectValue .:? "research_repository"
      <*> objectValue .:? "pull_request"
      <*> (objectValue .:? "publication" >>= parsePublicationIntent)
      <*> objectValue .:? "model"
      <*> objectValue .:? "resources"
      <*> parseAttachmentList objectValue

parsePublicationIntent :: Maybe Value -> Parser (Maybe Text)
parsePublicationIntent Nothing = pure Nothing
parsePublicationIntent (Just (Object objectValue))
  | KM.size objectValue == 1 =
      case KM.lookup "mode" objectValue of
        Just (String mode)
          | mode == "create_draft_pr" || mode == "create_pr" -> pure (Just mode)
        _ -> fail "unsupported publication mode"
  | otherwise = fail "invalid publication intent"
parsePublicationIntent _ = fail "invalid publication intent"

parseAttachmentList :: KM.KeyMap Value -> Parser [AttachmentUpload]
parseAttachmentList objectValue = do
  let badKeys =
        [ Key.toText key
        | (key, _) <- KM.toList objectValue
        , let lower = T.toLower (Key.toText key)
        , lower == "attachments" && Key.toText key /= "attachments"
        ]
  unless (null badKeys) (fail "invalid attachment field")
  case KM.lookup "attachments" objectValue of
    Nothing -> pure []
    Just Null -> fail "attachments must be an array"
    Just (Array values) -> traverse parseJSON (toList values)
    Just _ -> fail "attachments must be an array"

data MessageTaskRequest = MessageTaskRequest
  { messagePrompt :: Text
  , messageModel :: Maybe Text
  , messageAttachments :: [AttachmentUpload]
  }
  deriving stock (Eq, Show)

instance FromJSON MessageTaskRequest where
  parseJSON = withObject "MessageTaskRequest" $ \objectValue ->
    MessageTaskRequest
      <$> objectValue .: "prompt"
      <*> objectValue .:? "model"
      <*> parseAttachmentList objectValue

newtype WorkspaceListing = WorkspaceListing
  { listingEntries :: [WorkspaceEntry]
  }
  deriving stock (Eq, Show)

instance ToJSON WorkspaceListing where
  toJSON listing = object ["entries" .= map entryJSON (listingEntries listing)]

entryJSON :: WorkspaceEntry -> Value
entryJSON entry =
  object
    [ "name" .= workspaceEntryName entry
    , "path" .= workspaceEntryPath entry
    , "kind" .= entryKindJSON (workspaceEntryKind entry)
    , "size" .= workspaceEntrySize entry
    ]

entryKindJSON :: WorkspaceEntryKind -> Text
entryKindJSON kind = case kind of
  WorkspaceFileEntry -> "file"
  WorkspaceDirectoryEntry -> "directory"

data WorkspaceFileResponse = WorkspaceFileResponse
  { responseFilePath :: Text
  , responseFileContent :: Text
  , responseFileSize :: Int
  }
  deriving stock (Eq, Show)

instance ToJSON WorkspaceFileResponse where
  toJSON response =
    object
      [ "path" .= responseFilePath response
      , "content" .= responseFileContent response
      , "size" .= responseFileSize response
      ]

data SaveFileRequest = SaveFileRequest
  { saveFilePath :: Text
  , saveFileContent :: Text
  , saveFileExpectedContent :: Text
  }
  deriving stock (Eq, Show)

instance FromJSON SaveFileRequest where
  parseJSON = withObject "SaveFileRequest" $ \objectValue ->
    SaveFileRequest
      <$> objectValue .: "path"
      <*> objectValue .: "content"
      <*> objectValue .: "expected_content"

data SaveFileResponse = SaveFileResponse
  { savedFilePath :: Text
  , savedFileSize :: Int
  }
  deriving stock (Eq, Show)

instance ToJSON SaveFileResponse where
  toJSON response =
    object
      [ "path" .= savedFilePath response
      , "size" .= savedFileSize response
      ]

newtype StartTaskResponse = StartTaskResponse
  { startedTaskId :: TaskId
  }
  deriving stock (Eq, Show)

instance ToJSON StartTaskResponse where
  toJSON response = object ["task_id" .= startedTaskId response]

instance FromJSON StartTaskResponse where
  parseJSON = withObject "StartTaskResponse" $ \objectValue ->
    StartTaskResponse <$> objectValue .: "task_id"

data CancelTaskResponse = CancelTaskResponse
  { cancelledTaskId :: TaskId
  , cancelledAttemptId :: AttemptId
  , cancelledState :: TaskState
  }
  deriving stock (Eq, Show)

instance ToJSON CancelTaskResponse where
  toJSON response =
    object
      [ "task_id" .= cancelledTaskId response
      , "attempt_id" .= cancelledAttemptId response
      , "state" .= cancelledState response
      ]

data ResumeTaskResponse = ResumeTaskResponse
  { resumedTaskId :: TaskId
  , resumedAttemptId :: AttemptId
  , resumedState :: TaskState
  }
  deriving stock (Eq, Show)

instance ToJSON ResumeTaskResponse where
  toJSON response =
    object
      [ "task_id" .= resumedTaskId response
      , "attempt_id" .= resumedAttemptId response
      , "state" .= resumedState response
      ]

instance FromJSON ResumeTaskResponse where
  parseJSON = withObject "ResumeTaskResponse" $ \objectValue ->
    ResumeTaskResponse
      <$> objectValue .: "task_id"
      <*> objectValue .: "attempt_id"
      <*> objectValue .: "state"

data LogsResponse = LogsResponse
  { logsEntries :: [LogEntry]
  , logsNextCursor :: Text
  }
  deriving stock (Eq, Show)

instance ToJSON LogsResponse where
  toJSON response =
    object
      [ "entries" .= logsEntries response
      , "next_cursor" .= logsNextCursor response
      ]

instance FromJSON LogsResponse where
  parseJSON = withObject "LogsResponse" $ \objectValue ->
    LogsResponse
      <$> objectValue .: "entries"
      <*> objectValue .: "next_cursor"

data SessionsResponse = SessionsResponse
  { sessionItems :: [SessionSummary]
  , sessionsNextCursor :: Maybe Text
  , sessionsUnfinishedCount :: Int
  }
  deriving stock (Eq, Show)

instance ToJSON SessionsResponse where
  toJSON response =
    object
      [ "items" .= sessionItems response
      , "next_cursor" .= sessionsNextCursor response
      , "unfinished_count" .= sessionsUnfinishedCount response
      ]

instance FromJSON SessionsResponse where
  parseJSON = withObject "SessionsResponse" $ \objectValue ->
    SessionsResponse
      <$> objectValue .: "items"
      <*> objectValue .:? "next_cursor"
      <*> objectValue .: "unfinished_count"

newtype Health = Health
  { healthStatus :: Text
  }
  deriving stock (Eq, Show)

instance ToJSON Health where
  toJSON health = object ["status" .= healthStatus health]

instance FromJSON Health where
  parseJSON = withObject "Health" $ \objectValue ->
    Health <$> objectValue .: "status"

data ErrorResponse = ErrorResponse
  { errorCode :: Text
  , errorMessage :: Text
  , errorDetails :: Value
  }
  deriving stock (Eq, Show)

instance ToJSON ErrorResponse where
  toJSON response =
    object
      [ "error" .= object ["code" .= errorCode response, "message" .= errorMessage response, "details" .= errorDetails response]
      ]

instance FromJSON ErrorResponse where
  parseJSON = withObject "ErrorResponse" $ \objectValue -> do
    errorObject <- objectValue .: "error"
    ErrorResponse
      <$> errorObject .: "code"
      <*> errorObject .: "message"
      <*> (maybe (object []) id <$> errorObject .:? "details")

data GitHubAccess
  = GitHubAccessDisabled
  | GitHubAccessBroker FilePath
  | GitHubAccessGateway GitHubGatewayConfig
  deriving stock (Eq, Show)

data ApiConfig = ApiConfig
  { apiPort :: Int
  , apiBindHost :: String
  , apiAllowedHosts :: [BS.ByteString]
  , apiRepositoryPolicy :: RepositoryPolicy
  , apiGitHubAccess :: GitHubAccess
  }
  deriving stock (Eq, Show)

data AppEnv = AppEnv
  { envStore :: TVar Store
  , envPersistence :: Maybe Persistence
  , envRunner :: Runner
  , envWorkspaceRoot :: FilePath
  , envApiConfig :: ApiConfig
  , envAccepting :: TVar Bool
  , envIdCounter :: IORef Int
  , envRepositorySlots :: TVar Bool
  , envCheckouts :: TVar (Map (TaskId, Int) (ThreadId, MVar ()))
  , envWorkspaceLocks :: MVar (Map TaskId (MVar ()))
  , envBeforeLaunch :: TaskId -> IO ()
  , envBeforeMessageLock :: TaskId -> IO ()
  , envAttachmentStore :: AttachmentStore
  , envAttachmentDownloadSlots :: MVar Int
  , envLargeBodySlots :: MVar Int
  }

newAppEnv :: TVar Store -> Runner -> FilePath -> ApiConfig -> IO AppEnv
newAppEnv = newAppEnvWithPersistence Nothing

newAppEnvWithPersistence :: Maybe Persistence -> TVar Store -> Runner -> FilePath -> ApiConfig -> IO AppEnv
newAppEnvWithPersistence persistence store runner workspaceRoot config = do
  attachmentStore <- newAttachmentStore (defaultAttachmentConfig workspaceRoot)
  newAppEnvWithPersistenceAndAttachmentStore persistence store runner workspaceRoot config attachmentStore

newAppEnvWithPersistenceAndAttachmentStore :: Maybe Persistence -> TVar Store -> Runner -> FilePath -> ApiConfig -> AttachmentStore -> IO AppEnv
newAppEnvWithPersistenceAndAttachmentStore persistence store runner workspaceRoot config attachmentStore = do
  case persistence of
    Nothing -> pure ()
    Just handle -> do
      locked <- acquirePersistenceLock handle
      case locked of
        Left err -> ioError (userError (T.unpack (persistenceErrorText err)))
        Right () -> pure ()
  counter <- newIORef 0
  accepting <- newTVarIO True
  repositorySlots <- newTVarIO True
  checkouts <- newTVarIO Map.empty
  workspaceLocks <- newMVar Map.empty
  attachmentDownloadSlots <- newMVar 0
  largeBodySlots <- newMVar 0
  pure (AppEnv store persistence runner workspaceRoot config accepting counter repositorySlots checkouts workspaceLocks (\_ -> pure ()) (\_ -> pure ()) attachmentStore attachmentDownloadSlots largeBodySlots)
