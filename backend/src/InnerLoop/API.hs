{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

module InnerLoop.API
  ( API
  , ApiConfig (..)
  , GitHubAccess (..)
  , AppEnv (..)
  , newAppEnv
  , newAppEnvWithPersistence
  , apiApp
  , StartTaskRequest (..)
  , StartTaskResponse (..)
  , MessageTaskRequest (..)
  , WorkspaceListing (..)
  , WorkspaceFileResponse (..)
  , SaveFileRequest (..)
  , SaveFileResponse (..)
  , CancelTaskResponse (..)
  , ResumeTaskResponse (..)
  , LogsResponse (..)
  , SessionsResponse (..)
  , Health (..)
  , ErrorResponse (..)
  , maxRequestBodyBytes
  , startGitHubLeaseLoop
  , startTaskPublicationLoop
  , runTaskPublicationOnce
  , shutdownApp
  ) where

import Control.Concurrent (ThreadId, forkIO, killThread, myThreadId, threadDelay)
import Control.Concurrent.MVar (MVar, modifyMVar, newEmptyMVar, newMVar, putMVar, takeMVar, withMVar)
import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVar, readTVarIO, registerDelay, retry, writeTVar)
import Control.Monad (filterM, forM_, unless, void, when)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (FromJSON (..), ToJSON (..), Value (..), eitherDecode, encode, object, withObject, (.:), (.:?), (.=))
import Data.Aeson.Types (Parser, parseEither)
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Char (isControl, isSpace)
import Control.Exception (IOException, SomeAsyncException, SomeException, bracket, finally, fromException, mask, onException, throwIO, try)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.SOP.BasicFunctors (I (..))
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import Data.Time.Clock (UTCTime, getCurrentTime)
import Data.Time.Clock.POSIX (getPOSIXTime)
import InnerLoop.Container (ContainerRequest (..), encodeContainerRequest)
import InnerLoop.GitHub (RepositoryCapability (..), RepositoryResolution (..), RepositoryUrl (..), parseRepositoryUrl, repositoryUrlText)
import InnerLoop.GitHub.Broker (BrokerOperatorRequest, BrokerRequest (..), BrokerResponse (..), sendBrokerRequest)
import InnerLoop.GitHub.Gateway (GitHubGatewayConfig, gatewayClonePullRequest, gatewayCloneRepository, gatewayInspectPullRequest, gatewayPullRequestCi, gatewayResolveRepository)
import InnerLoop.Container.Resume (ClaimPhase)
import InnerLoop.Persistence
import InnerLoop.PiSession
import InnerLoop.Repository
import InnerLoop.Runner
import InnerLoop.StateMachine (TaskEvent (..))
import InnerLoop.Store
import InnerLoop.Types
import InnerLoop.Workspace
import System.Directory (canonicalizePath, doesDirectoryExist, listDirectory, removeDirectoryRecursive)
import Network.HTTP.Types (Status, hContentLength, hContentType, hHost, status400, status403, status404, status409, status413, status500, status501, status502, status503, statusCode, statusMessage)
import Network.Wai (Request (..), RequestBodyLength (KnownLength), getRequestBodyChunk, requestMethod, responseLBS, setRequestBodyChunks)
import Servant
import System.FilePath ((</>), takeExtension)
import System.Posix.Files (FileStatus, getFdStatus, isDirectory)
import System.Posix.IO (OpenFileFlags (..), OpenMode (ReadOnly), closeFd, defaultFileFlags, openFd, openFdAt)
import System.Posix.Types (Fd)
import System.Posix.User (getEffectiveUserID)
import Text.Read (readMaybe)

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

repositoryWaitMicros :: Int
repositoryWaitMicros = 30 * 1000000

type CancelResponses = '[WithStatus 200 CancelTaskResponse, WithStatus 202 CancelTaskResponse]

type API =
  "healthz" :> Get '[JSON] Health
    :<|> "v1" :> "tasks" :> ReqBody '[JSON] StartTaskRequest :> Header "X-Inner-Loop-Client" Text :> Verb 'POST 202 '[JSON] StartTaskResponse
    :<|> "v1" :> "tasks" :> Capture "task_id" Text :> Get '[JSON] TaskStatus
    :<|> "v1" :> "tasks" :> Capture "task_id" Text :> "cancel" :> UVerb 'POST '[JSON] CancelResponses
    :<|> "v1" :> "tasks" :> Capture "task_id" Text :> "resume" :> Header "X-Inner-Loop-Client" Text :> Verb 'POST 202 '[JSON] ResumeTaskResponse
    :<|> "v1" :> "tasks" :> Capture "task_id" Text :> "messages" :> ReqBody '[JSON] MessageTaskRequest :> Header "X-Inner-Loop-Client" Text :> Verb 'POST 202 '[JSON] ResumeTaskResponse
    :<|> "v1" :> "tasks" :> Capture "task_id" Text :> "files" :> QueryParam "path" Text :> Get '[JSON] WorkspaceListing
    :<|> "v1" :> "tasks" :> Capture "task_id" Text :> "file" :> QueryParam "path" Text :> Get '[JSON] WorkspaceFileResponse
    :<|> "v1" :> "tasks" :> Capture "task_id" Text :> "file" :> ReqBody '[JSON] SaveFileRequest :> Put '[JSON] SaveFileResponse
    :<|> "v1" :> "tasks" :> Capture "task_id" Text :> "publications" :> ReqBody '[JSON] Value :> Verb 'POST 202 '[JSON] Value
    :<|> "v1" :> "tasks" :> Capture "task_id" Text :> "publications" :> Capture "operation_id" Text :> Get '[JSON] Value
    :<|> "v1" :> "tasks" :> Capture "task_id" Text :> "pull-request-ci" :> Get '[JSON] PullRequestCiEvidence
    :<|> "v1" :> "tasks" :> Capture "task_id" Text :> "pull-request-merges" :> ReqBody '[JSON] Value :> Verb 'POST 202 '[JSON] Value
    :<|> "v1" :> "tasks" :> Capture "task_id" Text :> "pull-request-merges" :> Capture "operation_id" Text :> Get '[JSON] Value
    :<|> "v1" :> "tasks" :> Capture "task_id" Text :> "pull-request-updates" :> ReqBody '[JSON] Value :> Verb 'POST 202 '[JSON] Value
    :<|> "v1" :> "tasks" :> Capture "task_id" Text :> "pull-request-updates" :> Capture "operation_id" Text :> Get '[JSON] Value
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

parsePublicationIntent :: Maybe Value -> Parser (Maybe Text)
parsePublicationIntent Nothing = pure Nothing
parsePublicationIntent (Just (Object objectValue))
  | KM.size objectValue == 1 =
      case KM.lookup "mode" objectValue of
        Just (String mode)
          | mode == "create_draft_pr" -> pure (Just mode)
        _ -> fail "unsupported publication mode"
  | otherwise = fail "invalid publication intent"
parsePublicationIntent _ = fail "invalid publication intent"

data MessageTaskRequest = MessageTaskRequest
  { messagePrompt :: Text
  , messageModel :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON MessageTaskRequest where
  parseJSON = withObject "MessageTaskRequest" $ \objectValue ->
    MessageTaskRequest
      <$> objectValue .: "prompt"
      <*> objectValue .:? "model"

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
  }
  deriving stock (Eq, Show)

instance ToJSON SessionsResponse where
  toJSON response =
    object
      [ "items" .= sessionItems response
      , "next_cursor" .= sessionsNextCursor response
      ]

instance FromJSON SessionsResponse where
  parseJSON = withObject "SessionsResponse" $ \objectValue ->
    SessionsResponse
      <$> objectValue .: "items"
      <*> objectValue .:? "next_cursor"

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
  }

newAppEnv :: TVar Store -> Runner -> FilePath -> ApiConfig -> IO AppEnv
newAppEnv = newAppEnvWithPersistence Nothing

newAppEnvWithPersistence :: Maybe Persistence -> TVar Store -> Runner -> FilePath -> ApiConfig -> IO AppEnv
newAppEnvWithPersistence persistence store runner workspaceRoot config = do
  counter <- newIORef 0
  accepting <- newTVarIO True
  repositorySlots <- newTVarIO True
  checkouts <- newTVarIO Map.empty
  workspaceLocks <- newMVar Map.empty
  pure (AppEnv store persistence runner workspaceRoot config accepting counter repositorySlots checkouts workspaceLocks (\_ -> pure ()))

apiApp :: AppEnv -> Application
apiApp env = hostGuard env (bodyLimitGuard (serve (Proxy @API) (apiServer env)))

hostGuard :: AppEnv -> Application -> Application
hostGuard env app requestValue sendResponse
  | allowedHost (envApiConfig env) (lookup hHost (requestHeaders requestValue)) = app requestValue sendResponse
  | otherwise =
      sendResponse $
        responseLBS
          status400
          [(hContentType, "application/json")]
          (encode (ErrorResponse "invalid_host" "invalid Host header" (object [])))

allowedHost :: ApiConfig -> Maybe BS.ByteString -> Bool
allowedHost config host =
  case host of
    Nothing -> False
    Just value -> case TE.decodeUtf8' value of
      Left _ -> False
      Right decoded -> T.toLower decoded `elem` configured
  where
    port = T.pack (show (apiPort config))
    configured =
      [ "127.0.0.1:" <> port
      , "localhost:" <> port
      , "[::1]:" <> port
      ]
        <> map (T.toLower . TE.decodeUtf8With lenientDecode) (apiAllowedHosts config)

bodyLimitGuard :: Application -> Application
bodyLimitGuard app requestValue sendResponse =
  case lookup hContentLength (requestHeaders requestValue) >>= readMaybe . T.unpack . TE.decodeUtf8With lenientDecode of
    Just lengthValue
      | lengthValue > limit -> reject
    _ -> do
      body <- readRequestBody limit requestValue
      case body of
        Left () -> reject
        Right bytes -> do
          bodyRef <- newIORef (Just bytes)
          let nextChunk =
                atomicModifyIORef' bodyRef $ \value ->
                  case value of
                    Nothing -> (Nothing, BS.empty)
                    Just chunk -> (Nothing, chunk)
              requestWithBody =
                (setRequestBodyChunks nextChunk requestValue)
                  { requestBodyLength = KnownLength (fromIntegral (BS.length bytes))
                  }
          app requestWithBody sendResponse
  where
    limit =
      if requestMethod requestValue == "PUT" && isWorkspaceSavePath (pathInfo requestValue)
        then maxWorkspaceRequestBodyBytes
        else maxRequestBodyBytes
    reject =
      sendResponse $
        responseLBS
          status413
          [(hContentType, "application/json")]
          (encode (ErrorResponse "payload_too_large" "request body is too large" (object [])))

isWorkspaceSavePath :: [Text] -> Bool
isWorkspaceSavePath segments =
  case segments of
    ["v1", "tasks", _, "file"] -> True
    _ -> False

readRequestBody :: Int -> Request -> IO (Either () BS.ByteString)
readRequestBody limit requestValue = go 0 []
  where
    go total chunks = do
      chunk <- getRequestBodyChunk requestValue
      if BS.null chunk
        then pure (Right (BS.concat (reverse chunks)))
        else
          let total' = total + BS.length chunk
           in if total' > limit
                then pure (Left ())
                else go total' (chunk : chunks)

apiServer :: AppEnv -> Server API
apiServer env =
  healthHandler
    :<|> startHandler env
    :<|> statusHandler env
    :<|> cancelHandler env
    :<|> resumeHandler env
    :<|> messageHandler env
    :<|> filesHandler env
    :<|> fileHandler env
    :<|> saveFileHandler env
    :<|> publicationHandler env
    :<|> publicationStatusHandler env
    :<|> pullRequestCiHandler env
    :<|> pullRequestMergeRequestHandler env
    :<|> pullRequestMergeStatusHandler env
    :<|> pullRequestUpdateRequestHandler env
    :<|> pullRequestUpdateStatusHandler env
    :<|> logsHandler env
    :<|> sessionsHandler env
    :<|> sessionHandler env

healthHandler :: Handler Health
healthHandler = pure (Health "ok")

withRepositorySlot :: AppEnv -> IO (Either RepositoryError FilePath) -> IO (Either RepositoryError FilePath)
withRepositorySlot env action = mask $ \restore -> do
  expired <- registerDelay repositoryWaitMicros
  acquired <- atomically $ do
    free <- readTVar (envRepositorySlots env)
    if free
      then writeTVar (envRepositorySlots env) False >> pure True
      else do
        timedOut <- readTVar expired
        if timedOut then pure False else retry
  if not acquired
    then pure (Left RepositoryBusy)
    else do
      let release = atomically $ writeTVar (envRepositorySlots env) True
      result <- restore action `onException` release
      release
      pure result

withCheckout :: AppEnv -> TaskId -> IO a -> IO (Maybe a)
withCheckout env tid action = mask $ \restore -> do
  done <- newEmptyMVar
  worker <- myThreadId
  requestKey <- (,) tid <$> atomicModifyIORef' (envIdCounter env) (\value -> (value + 1, value + 1))
  accepted <- atomically $ do
    accepting <- readTVar (envAccepting env)
    if accepting
      then do
        modifyTVar' (envCheckouts env) (Map.insert requestKey (worker, done))
        pure True
      else pure False
  if not accepted
    then pure Nothing
    else Just <$> restore action `finally` do
      atomically $ modifyTVar' (envCheckouts env) (Map.delete requestKey)
      putMVar done ()


withTaskWorkspaceLock :: AppEnv -> TaskId -> IO a -> IO a
withTaskWorkspaceLock env tid action = mask $ \restore -> do
  lock <- modifyMVar (envWorkspaceLocks env) $ \locks ->
    case Map.lookup tid locks of
      Just existing -> pure (locks, existing)
      Nothing -> do
        created <- newMVar ()
        pure (Map.insert tid created locks, created)
  restore (withMVar lock (\_ -> action))


withTaskRoot :: AppEnv -> TaskId -> (Fd -> IO (Either (Status, Text, Text) a)) -> IO (Either (Status, Text, Text) a)
withTaskRoot env tid action =
  mask $ \restore -> do
    let root = envWorkspaceRoot env
    openedRoot <- try (openFd root ReadOnly defaultFileFlags {directory = True, nofollow = True}) :: IO (Either IOException Fd)
    case openedRoot of
      Left _ -> pure (Left (status404, "workspace_missing", "task workspace is missing"))
      Right rootFd ->
        bracket (pure rootFd) closeFd $ \fd -> do
          openedTask <- try (openFdAt (Just fd) (T.unpack (taskIdText tid)) ReadOnly defaultFileFlags {directory = True, nofollow = True}) :: IO (Either IOException Fd)
          case openedTask of
            Left _ -> pure (Left (status404, "workspace_missing", "task workspace is missing"))
            Right taskFd ->
              bracket (pure taskFd) closeFd $ \taskDirectoryFd -> restore $ do
                statusResult <- try (getFdStatus taskDirectoryFd) :: IO (Either IOException FileStatus)
                case statusResult of
                  Left _ -> pure (Left (status500, "internal_error", "workspace status unavailable"))
                  Right status ->
                    if isDirectory status
                      then action taskDirectoryFd
                      else pure (Left (status404, "workspace_missing", "task workspace is missing"))


revalidateTaskRepository :: AppEnv -> Task -> IO (Either (Status, Text, Text) ())
revalidateTaskRepository env task =
  case taskRepositoryBinding task of
    Nothing -> pure (Right ())
    Just binding ->
      case apiGitHubAccess (envApiConfig env) of
        GitHubAccessDisabled -> pure (Right ())
        GitHubAccessBroker socketPath -> do
          response <- sendBrokerOrFailure socketPath (BrokerRevalidateRepository (taskId task))
          pure $ case response of
            Left err -> Left err
            Right (BrokerFailure code message) -> Left (brokerFailureStatus code, code, message)
            Right (BrokerSuccess _) -> Right ()
        GitHubAccessGateway gatewayConfig -> do
          case parseRepositoryUrl (taskBindingRepositoryUrl binding) of
            Left _ -> pure (Left (status400, "invalid_repository_url", "repository binding URL is invalid"))
            Right repositoryUrl -> do
              resolved <- gatewayResolveRepository gatewayConfig repositoryUrl
              case resolved of
                Left code -> pure (Left (brokerFailureStatus code, code, "GitHub gateway repository is no longer authorized"))
                Right resolution
                  | not (gatewayResolutionMatchesBinding binding resolution) ->
                      pure (Left (status403, "repository_identity_changed", "repository binding no longer matches the gateway resolution"))
                  | otherwise ->
                      case taskBindingPullRequest binding of
                        Nothing -> pure (Right ())
                        Just pullRequest -> do
                          inspected <-
                            gatewayInspectPullRequest
                              gatewayConfig
                              repositoryUrl
                              (resolvedRepositoryId resolution)
                              (taskPullRequestNumber pullRequest)
                          pure $ case inspected of
                            Left code -> Left (brokerFailureStatus code, code, "GitHub pull request binding is no longer valid")
                            Right current
                              | current == pullRequest -> Right ()
                              | otherwise -> Left (status409, "pull_request_changed", "GitHub pull request changed since the task was bound")

gatewayResolutionMatchesBinding :: TaskRepositoryBinding -> RepositoryResolution -> Bool
gatewayResolutionMatchesBinding binding resolution =
  resolvedRepositoryId resolution == taskBindingRepositoryId binding
    && resolvedRepositoryOwnerId resolution == taskBindingOwnerId binding
    && resolvedRepositoryOwnerLogin resolution == taskBindingOwnerLogin binding
    && resolvedRepositoryName resolution == taskBindingRepositoryName binding
    && resolvedRepositoryDefaultBranch resolution == taskBindingDefaultBranch binding
    && taskBindingCapability binding == TaskRepositoryReadOnly
    && case taskBindingPullRequest binding of
      Just _ -> True
      Nothing ->
        resolvedRepositoryInstallationId resolution == taskBindingInstallationId binding
          && resolvedRepositoryCapability resolution == RepositoryReadOnly

withEditableWorkspace :: AppEnv -> TaskId -> (Fd -> IO (Either (Status, Text, Text) a)) -> IO (Either (Status, Text, Text) a)
withEditableWorkspace env tid action = do
  store <- readTVarIO (envStore env)
  case getTask tid store of
    Right task -> do
      revalidated <- revalidateTaskRepository env task
      case revalidated of
        Left err -> pure (Left err)
        Right () -> withEditableWorkspaceUnlocked env tid action
    Left _ -> withEditableWorkspaceUnlocked env tid action

withEditableWorkspaceUnlocked :: AppEnv -> TaskId -> (Fd -> IO (Either (Status, Text, Text) a)) -> IO (Either (Status, Text, Text) a)
withEditableWorkspaceUnlocked env tid action =
  withTaskWorkspaceLock env tid $ do
    store <- readTVarIO (envStore env)
    case getTask tid store of
      Left (StoreTaskNotFound _) -> pure (Left (status404, "task_not_found", "task not found"))
      Left _ -> pure (Left (status500, "internal_error", "internal server error"))
      Right task -> case taskRepository (taskSpec task) of
        Nothing -> pure (Left (status409, "workspace_not_editable", "the shared workspace is not editable"))
        Just _ -> case taskRepositoryBinding task of
          Just binding | taskBindingCapability binding == TaskRepositoryReadOnly ->
            pure (Left (status409, "workspace_read_only", "read-only repository workspace cannot be edited"))
          _ ->
            if attemptState (currentAttempt task) == Interrupted
              then pure (Left (status409, "task_not_editable", "interrupted task requires verified cleanup before its workspace can be edited"))
              else if not (isTerminal (attemptState (currentAttempt task)))
                then pure (Left (status409, "task_not_editable", "task must finish before its workspace can be edited"))
                else do
                  live <- runnerHasLiveTask (envRunner env) tid
                  if live
                    then pure (Left (status409, "task_not_editable", "task still has a live runner"))
                    else do
                      captureCheck <- ensurePublicationCaptureComplete env task
                      case captureCheck of
                        Left err -> pure (Left err)
                        Right () -> withTaskRoot env tid action

ensurePublicationCaptureComplete :: AppEnv -> Task -> IO (Either (Status, Text, Text) ())
ensurePublicationCaptureComplete env task =
  case (apiGitHubAccess (envApiConfig env), taskRepositoryBinding task) of
    (GitHubAccessBroker socketPath, Just _) -> do
      response <- sendBrokerOrFailure socketPath (BrokerGetLatestPublication (taskId task))
      pure $ case response of
        Left err -> Left err
        Right (BrokerFailure code message) -> Left (brokerFailureStatus code, code, message)
        Right (BrokerSuccess value) ->
          case parseEither (withObject "latest publication" (\objectValue -> objectValue .: "publication")) value :: Either String Value of
            Left _ -> Left (status502, "github_invalid_response", "GitHub broker returned an invalid publication")
            Right Null -> Right ()
            Right publicationValue' ->
              case parseEither (withObject "publication" (\objectValue -> objectValue .: "state")) publicationValue' :: Either String Text of
                Left _ -> Left (status502, "github_invalid_response", "GitHub broker returned an invalid publication")
                Right "snapshot_pending" -> Left (status409, "publication_preparing", "publication snapshot capture is in progress")
                Right _ -> Right ()
    _ -> pure (Right ())

workspaceFailure :: WorkspaceError -> (Status, Text, Text)
workspaceFailure err = case err of
  WorkspaceInvalidPath -> (status400, "invalid_path", "invalid workspace path")
  WorkspaceMissing -> (status404, "file_not_found", "file not found")
  WorkspaceNotRegular -> (status400, "file_not_regular", "only regular single-link files are editable")
  WorkspaceTooLarge -> (status413, "file_too_large", "file is too large")
  WorkspaceListingTooLarge -> (status413, "listing_too_large", "directory has too many entries")
  WorkspaceNotText -> (status400, "file_not_text", "file is not valid UTF-8 text")
  WorkspaceConflict -> (status409, "file_conflict", "file changed since it was loaded")
  WorkspaceIO _ -> (status500, "internal_error", "workspace operation failed")


isPersistenceFailure :: StoreError -> Bool
isPersistenceFailure err = case err of
  StorePersistenceError _ -> True
  _ -> False

insertTaskIfAccepting :: AppEnv -> Task -> IO (Maybe Bool)
insertTaskIfAccepting env task =
  case envPersistence env of
    Nothing ->
      atomically $ do
        accepting <- readTVar (envAccepting env)
        if not accepting
          then pure Nothing
          else do
            store <- readTVar (envStore env)
            case insertTask task store of
              Left _ -> pure (Just False)
              Right newStore -> writeTVar (envStore env) newStore >> pure (Just True)
    Just persistence -> do
      accepting <- readTVarIO (envAccepting env)
      if not accepting
        then pure Nothing
        else do
          result <- withMetadataPendingInsert persistence (envStore env) $ \store -> (, taskId task) <$> insertTask task store
          case result of
            Right () -> pure (Just True)
            Left err -> do
              when (isPersistenceFailure err) $
                void (discardPersistedTask persistence (envStore env) task)
              pure (Just False)

decodeBrokerBinding :: TaskId -> BrokerResponse -> Either (Status, Text, Text) TaskRepositoryBinding
decodeBrokerBinding tid response = case response of
  BrokerFailure code message -> Left (brokerFailureStatus code, code, message)
  BrokerSuccess result ->
    case parseEither (withObject "binding response" (\objectValue -> objectValue .: "binding")) result
      >>= parseEither (withObject "binding" parseBindingFields) of
      Left _ -> Left (status502, "github_invalid_response", "GitHub broker returned an invalid repository binding")
      Right binding -> Right binding
  where
    parseBindingFields objectValue = do
      taskIdTextValue <- objectValue .: "task_id" :: Parser Text
      if taskIdTextValue /= taskIdText tid
        then fail "binding task id mismatch"
        else pure ()
      repositoryUrl <- objectValue .: "repository_url"
      repositoryId <- objectValue .: "repository_id"
      ownerId <- objectValue .: "owner_id"
      ownerLogin <- objectValue .: "owner_login"
      repositoryNameValue <- objectValue .: "repository_name"
      installationIdValue <- objectValue .:? "installation_id"
      capabilityTextValue <- objectValue .: "capability" :: Parser Text
      capability <- case capabilityTextValue of
        "editable" -> pure TaskRepositoryEditable
        "read_only" -> pure TaskRepositoryReadOnly
        _ -> fail "unknown capability"
      defaultBranch <- objectValue .: "default_branch"
      pullRequest <- objectValue .:? "pull_request" :: Parser (Maybe TaskPullRequestBinding)
      pure
        TaskRepositoryBinding
          { taskBindingRepositoryUrl = repositoryUrl
          , taskBindingRepositoryId = repositoryId
          , taskBindingOwnerId = ownerId
          , taskBindingOwnerLogin = ownerLogin
          , taskBindingRepositoryName = repositoryNameValue
          , taskBindingInstallationId = installationIdValue
          , taskBindingCapability = capability
          , taskBindingDefaultBranch = defaultBranch
          , taskBindingPullRequest = pullRequest
          , taskBindingPublicationMode = Nothing
          }

brokerFailureStatus :: Text -> Status
brokerFailureStatus code = case code of
  "invalid_repository_url" -> status400
  "invalid_request" -> status400
  "repository_not_editable" -> status409
  "repository_identity_changed" -> status403
  "invalid_pull_request" -> status400
  "pull_request_unavailable" -> status409
  "pull_request_not_found" -> status404
  "pull_request_denied" -> status403
  "pull_request_changed" -> status409
  "pull_request_mismatch" -> status403
  "invalid_merge_method" -> status400
  "pull_request_merge_unavailable" -> status409
  "merge_not_found" -> status404
  "merge_invalid_state" -> status409
  "merge_policy_denied" -> status403
  "workflow_change_denied" -> status403
  "merge_permission_denied" -> status403
  "merge_policy_changed" -> status409
  "merge_pr_mismatch" -> status409
  "merge_base_changed" -> status409
  "merge_head_changed" -> status409
  "merge_pr_not_ready" -> status409
  "merge_not_ready" -> status409
  "merge_ci_unavailable" -> status409
  "merge_ci_pending" -> status409
  "merge_ci_failed" -> status409
  "merge_evidence_incomplete" -> status409
  "merge_replay_mismatch" -> status409
  "merge_failed" -> status409
  "merge_outcome_unknown" -> status409
  "merge_reconciliation_required" -> status409
  "merge_in_progress" -> status409
  "approval_expired" -> status409
  "pull_request_update_unavailable" -> status409
  "invalid_update_request" -> status400
  "update_not_found" -> status404
  "update_invalid_state" -> status409
  "update_policy_denied" -> status403
  "update_policy_changed" -> status409
  "update_replay_mismatch" -> status409
  "pull_request_mismatch" -> status409
  "pull_request_head_changed" -> status409
  "pull_request_base_changed" -> status409
  "pull_request_not_open" -> status409
  "update_evidence_incomplete" -> status409
  "executable_update_unsupported" -> status409
  "empty_update" -> status409
  "base_manifest_mismatch" -> status409
  "update_permission_denied" -> status403
  "update_outcome_unknown" -> status409
  "update_in_progress" -> status409
  "update_reconciliation_required" -> status409
  "update_reconciliation_conflict" -> status409
  "update_failed" -> status409
  "reconciled_not_applied" -> status409
  "publication_unavailable" -> status409
  "publication_preparing" -> status409
  "snapshot_failed" -> status409
  "snapshot_storage_failed" -> status500
  "preparation_failed" -> status500
  "capture_interrupted" -> status503
  "publication_not_found" -> status404
  "binding_missing" -> status404
  "workspace_exists" -> status409
  "github_repository_denied" -> status403
  "github_policy_error" -> status403
  "github_app_identity_mismatch" -> status403
  "github_unavailable" -> status503
  "github_invalid_response" -> status502
  "github_jwt_failed" -> status502
  "github_transport_failed" -> status502
  "github_checkout_failed" -> status502
  "github_checkout_unavailable" -> status503
  _ -> status500

sendBrokerOrFailure :: FilePath -> BrokerRequest -> IO (Either (Status, Text, Text) BrokerResponse)
sendBrokerOrFailure socketPath request = do
  result <- sendBrokerRequest socketPath request
  pure $ case result of
    Left _ -> Left (status503, "github_broker_unavailable", "GitHub broker is unavailable")
    Right response -> Right response

prepareGitHubTaskRepository ::
  AppEnv ->
  GitHubAccess ->
  TaskId ->
  Maybe Text ->
  Maybe Integer ->
  IO (Either (Status, Text, Text) (FilePath, Maybe TaskRepositoryBinding))
prepareGitHubTaskRepository env access tid repositoryValue pullRequestValue =
  case repositoryValue of
    Nothing
      | isJust pullRequestValue -> pure (Left (status400, "invalid_request", "pull_request requires repository"))
      | otherwise -> pure (Right (envWorkspaceRoot env, Nothing))
    Just rawUrl ->
      case parseRepositoryUrl rawUrl of
        Left _ -> pure (Left (status400, "invalid_repository_url", "repository must be a canonical GitHub URL"))
        Right parsed -> case access of
          GitHubAccessBroker socketPath -> do
            resolved <- case pullRequestValue of
              Nothing -> sendBrokerOrFailure socketPath (BrokerResolveRepository tid rawUrl)
              Just pullRequestNumber ->
                sendBrokerOrFailure socketPath (BrokerResolvePullRequest tid rawUrl pullRequestNumber)
            case resolved >>= decodeBrokerBinding tid of
              Left err -> pure (Left err)
              Right binding -> do
                checked <- sendBrokerOrFailure socketPath (BrokerCheckoutRepository tid)
                case checked of
                  Left err -> pure (Left err)
                  Right (BrokerFailure code message) -> pure (Left (brokerFailureStatus code, code, message))
                  Right (BrokerSuccess _) -> done tid binding
          GitHubAccessGateway gatewayConfig -> do
            resolved <- gatewayResolveRepository gatewayConfig parsed
            case resolved of
              Left code -> pure (Left (brokerFailureStatus code, code, "GitHub gateway repository resolution failed"))
              Right resolution -> do
                inspected <- case pullRequestValue of
                  Nothing -> pure (Right Nothing)
                  Just pullRequestNumber ->
                    fmap Just <$> gatewayInspectPullRequest gatewayConfig parsed (resolvedRepositoryId resolution) pullRequestNumber
                case inspected of
                  Left code -> pure (Left (brokerFailureStatus code, code, "GitHub gateway pull request inspection failed"))
                  Right pullRequestBinding -> do
                    checkoutResult <- case pullRequestBinding of
                      Nothing -> gatewayCloneRepository gatewayConfig (envWorkspaceRoot env) tid parsed
                      Just pullRequest ->
                        gatewayClonePullRequest
                          gatewayConfig
                          (envWorkspaceRoot env)
                          tid
                          parsed
                          (taskPullRequestNumber pullRequest)
                          (taskPullRequestHeadSha pullRequest)
                    case checkoutResult of
                      Left code -> pure (Left (brokerFailureStatus code, code, "GitHub gateway checkout failed"))
                      Right () -> done tid (gatewayBinding parsed resolution pullRequestBinding)
          GitHubAccessDisabled
            | isJust pullRequestValue -> pure (Left (status409, "pull_request_unavailable", "pull request checkout is not available without a GitHub gateway"))
            | otherwise -> pure (Left (status503, "github_broker_unavailable", "GitHub access is not configured"))
  where
    done taskId binding = do
      let cwd = envWorkspaceRoot env </> T.unpack (taskIdText taskId)
      exists <- doesDirectoryExist cwd
      if exists
        then pure (Right (cwd, Just binding))
        else pure (Left (status502, "github_checkout_failed", "checked out workspace is missing"))

gatewayBinding :: RepositoryUrl -> RepositoryResolution -> Maybe TaskPullRequestBinding -> TaskRepositoryBinding
gatewayBinding parsed resolution pullRequest =
  TaskRepositoryBinding
    { taskBindingRepositoryUrl = repositoryUrlText parsed
    , taskBindingRepositoryId = resolvedRepositoryId resolution
    , taskBindingOwnerId = resolvedRepositoryOwnerId resolution
    , taskBindingOwnerLogin = resolvedRepositoryOwnerLogin resolution
    , taskBindingRepositoryName = resolvedRepositoryName resolution
    , taskBindingInstallationId = Nothing
    , taskBindingCapability = TaskRepositoryReadOnly
    , taskBindingDefaultBranch = resolvedRepositoryDefaultBranch resolution
    , taskBindingPullRequest = pullRequest
    , taskBindingPublicationMode = Nothing
    }

startPrepared :: AppEnv -> StartTaskRequest -> ClientLabel -> UTCTime -> TaskId -> AttemptId -> IO (Either (Status, Text, Text) StartTaskResponse)
startPrepared env request client now tid aid = mask $ \restore -> do
  prepared <- restore $
    case apiGitHubAccess (envApiConfig env) of
      GitHubAccessDisabled ->
        let legacyResult result = case result of
              Left err -> Left (repositoryErrorStatus err, repositoryErrorCode err, repositoryErrorText err)
              Right cwd -> Right (cwd, Nothing)
        in case startRepository request of
          Nothing ->
            legacyResult <$> prepareRepository
              (apiRepositoryPolicy (envApiConfig env))
              (envWorkspaceRoot env)
              tid
              Nothing
          Just _ ->
            legacyResult <$> withRepositorySlot env
              (prepareRepository
                (apiRepositoryPolicy (envApiConfig env))
                (envWorkspaceRoot env)
                tid
                (startRepository request))
      access -> prepareGitHubTaskRepository env access tid (startRepository request) (startPullRequest request)
  case prepared of
    Left err -> pure (Left err)
    Right (cwd, rawReferenceBinding) -> do
      let repositoryBinding =
            rawReferenceBinding >>= \binding ->
              case startPublicationMode request of
                Nothing -> Just binding
                Just _ ->
                  if taskBindingCapability binding == TaskRepositoryEditable
                    then Just binding {taskBindingPublicationMode = startPublicationMode request}
                    else Nothing
      case (startPublicationMode request, rawReferenceBinding, repositoryBinding) of
        (Just _, _, Nothing) -> do
          when (isJust (startRepository request)) $
            void (try (removeDirectoryRecursive cwd) :: IO (Either IOException ()))
          pure (Left (status409, "task_publication_unavailable", "repository is not editable for automatic publication"))
        _ -> startWithBinding cwd repositoryBinding
  where
    startWithBinding cwd repositoryBinding = do
      owned <- newIORef False
      inserted <- newIORef False
      let cleanup =
            when (isJust (startRepository request)) $
              void (try (removeDirectoryRecursive cwd) :: IO (Either IOException ()))
          failTask = do
            failedAt <- getCurrentTime
            let transition store = (, tid) <$> applyTaskEventForAttempt failedAt tid aid (Fail StartupError) store
            result <- case envPersistence env of
              Nothing -> do
                atomically $ modifyTVar' (envStore env) (\store -> case transition store of { Left _ -> store; Right (updated, _) -> updated })
                pure (Right ())
              Just persistence -> withMetadata persistence (envStore env) transition
            case result of
              Left (StorePersistenceError _) ->
                forM_ (envPersistence env) $ \persistence ->
                  void (deletePersistedTask persistence (envStore env) tid)
              _ -> pure ()
          repositoryField =
            case repositoryBinding of
              Just binding -> Just (taskBindingRepositoryUrl binding)
              Nothing -> startRepository request
          promptText =
            case startPublicationMode request of
              Nothing -> startPrompt request
              Just _ ->
                startPrompt request
                  <> "\n\nAfter this task finishes successfully, the workspace changes will be automatically published as a draft pull request. Leave no untracked build artifacts such as node_modules or caches."
          spec =
            TaskSpec
              { taskPrompt = promptText
              , taskRepository = repositoryField
              , taskModel = startModel request
              , taskResources = startResources request
              , taskSessionFile = Nothing
              }
          newTaskValue =
            (newTask tid aid client now spec)
              { taskRepositoryBinding = repositoryBinding
              }
          task = newTaskValue
          run = do
            insertResult <- insertTaskIfAccepting env task
            case insertResult of
              Nothing -> do
                cleanup
                pure (Left (status503, "unavailable", "server is shutting down"))
              Just False -> do
                cleanup
                pure (Left (status500, "internal_error", "internal server error"))
              Just True -> do
                writeIORef inserted True
                logged <- appendRunnerLog (envRunner env) tid now RunnerStream ("client=" <> clientLabelText client)
                case logged of
                  Left _ -> do
                    failTask
                    cleanup
                    pure (Left (status500, "internal_error", "internal server error"))
                  Right () -> do
                    envBeforeLaunch env tid
                    launched <- launchTask (envRunner env) tid aid cwd spec
                    case launched of
                      Right () -> do
                        forM_ (envPersistence env) $ \persistence -> confirmPendingInsert persistence tid
                        writeIORef owned True
                        pure (Right (StartTaskResponse tid))
                      Left _ -> do
                        failTask
                        cleanup
                        pure (Left (status500, "internal_error", "internal server error"))
      (run `onException` do
        isOwned <- readIORef owned
        wasInserted <- readIORef inserted
        when (wasInserted && not isOwned) failTask
        unless isOwned cleanup)

startHandler :: AppEnv -> StartTaskRequest -> Maybe Text -> Handler StartTaskResponse
startHandler env request clientHeader = do
  client <- parseClientHeader clientHeader
  when (T.null (T.strip (startPrompt request))) $
    throwApiError status400 "invalid_request" "prompt must not be empty"
  when (BS.length (TE.encodeUtf8 (startPrompt request)) > maxPromptBytes) $
    throwApiError status400 "invalid_request" "prompt is too large"
  case startModel request of
    Nothing -> pure ()
    Just model
      | not (validModel model) -> throwApiError status400 "invalid_request" "invalid model"
      | otherwise -> pure ()
  case startResources request >>= resourcePolicyError of
    Nothing -> pure ()
    Just message -> throwApiError status400 "invalid_request" message
  case startPullRequest request of
    Nothing -> pure ()
    Just pullRequestNumber
      | pullRequestNumber <= 0 || pullRequestNumber > 1000000000 ->
          throwApiError status400 "invalid_request" "invalid pull_request"
      | otherwise -> pure ()
  when (isJust (startPullRequest request) && not (isJust (startRepository request))) $
    throwApiError status400 "invalid_request" "pull_request requires repository"
  case (apiGitHubAccess (envApiConfig env), startRepository request, startPullRequest request) of
    (GitHubAccessDisabled, _, Just _) ->
      throwApiError status409 "pull_request_unavailable" "pull request checkout is not available without a GitHub gateway"
    (GitHubAccessDisabled, _, Nothing) -> pure ()
    (_, Just rawUrl, _) ->
      case parseRepositoryUrl rawUrl of
        Left _ -> throwApiError status400 "invalid_repository_url" "repository must be a canonical GitHub URL"
        Right _ -> pure ()
    _ -> pure ()
  when (isJust (startPublicationMode request)) $ do
    unless (isJust (startRepository request)) $
      throwApiError status400 "invalid_request" "publication requires repository"
    when (isJust (startPullRequest request)) $
      throwApiError status400 "invalid_request" "automatic publication cannot be combined with pull_request"
    case apiGitHubAccess (envApiConfig env) of
      GitHubAccessBroker _ -> pure ()
      _ -> throwApiError status409 "task_publication_unavailable" "automatic task publication requires the GitHub broker"
  when (isJust (startRepository request) && isJust (startResearchRepository request)) $
    throwApiError status400 "invalid_request" "repository and research_repository are mutually exclusive"
  when (isJust (startResearchRepository request)) $
    throwApiError status400 "research_repository_unavailable" "read-only research repositories are not supported yet"

  now <- liftIO getCurrentTime
  (tid, aid) <- liftIO (newIds env)
  result <- liftIO $ withCheckout env tid (startPrepared env request client now tid aid)
  case result of
    Nothing -> throwApiError status503 "unavailable" "server is shutting down"
    Just (Left (status, code, message)) -> throwApiError status code message
    Just (Right response) -> pure response

parseClientHeader :: Maybe Text -> Handler ClientLabel
parseClientHeader clientHeader =
  case mkClientLabel (maybe "unknown" id clientHeader) of
    Left _ -> throwApiError status400 "invalid_request" "invalid client label"
    Right label -> pure label

rejectActiveMergeForTask :: AppEnv -> TaskId -> Handler ()
rejectActiveMergeForTask env tid = case apiGitHubAccess (envApiConfig env) of
  GitHubAccessBroker socketPath -> do
    result <- liftIO $ sendBrokerOrFailure socketPath (BrokerGetLatestMerge tid)
    case result of
      Right (BrokerSuccess value) -> do
        case parseEither (withObject "latest merge" (\objectValue -> objectValue .: "merge" :: Parser (Maybe Value))) value of
          Right (Just mergeValue) -> case parseEither (withObject "merge" (\objectValue -> objectValue .: "state" :: Parser Text)) mergeValue of
            Right stateText
              | stateText `elem` ["awaiting_approval", "approved", "executing", "outcome_unknown"] ->
                  throwApiError status409 "merge_pending" "pending pull request merge must complete or be rejected before changing the task attempt"
            _ -> pure ()
          _ -> pure ()
        updateResponse <- liftIO $ sendBrokerOrFailure socketPath (BrokerGetLatestPullRequestUpdate tid)
        case updateResponse of
          Right (BrokerSuccess updateResult) ->
            case parseEither (withObject "latest update" (\objectValue -> objectValue .: "update" :: Parser (Maybe Value))) updateResult of
              Right (Just updateValue) ->
                case parseEither (withObject "update" (\objectValue -> objectValue .: "state" :: Parser Text)) updateValue of
                  Right stateText
                    | stateText `elem` ["preparing", "awaiting_approval", "approved", "executing", "outcome_unknown"] ->
                        throwApiError status409 "update_pending" "pending pull request update must complete or be rejected before changing the task attempt"
                  _ -> pure ()
              _ -> pure ()
          _ -> pure ()
      _ -> pure ()
  _ -> pure ()

resumePromptText :: Text
resumePromptText = "Continue the previous task from where it stopped."

resumeHandler :: AppEnv -> Text -> Maybe Text -> Handler ResumeTaskResponse
resumeHandler env rawTaskId clientHeader = do
  tid <- parseTaskId rawTaskId
  rejectActiveMergeForTask env tid
  client <- parseClientHeader clientHeader
  unless (runnerResumeSupported (runnerConfig (envRunner env))) $
    throwApiError status501 "resume_unavailable" "resume is not supported by this runner"
  now <- liftIO getCurrentTime
  aid <- liftIO (newAttemptId env)
  result <- liftIO $ withCheckout env tid (resumePrepared env tid aid client now resumePromptText Nothing)
  case result of
    Nothing -> throwApiError status503 "unavailable" "server is shutting down"
    Just (Left (status, code, message)) -> throwApiError status code message
    Just (Right response) -> pure response

messageHandler :: AppEnv -> Text -> MessageTaskRequest -> Maybe Text -> Handler ResumeTaskResponse
messageHandler env rawTaskId request clientHeader = do
  tid <- parseTaskId rawTaskId
  rejectActiveMergeForTask env tid
  client <- parseClientHeader clientHeader
  let prompt = messagePrompt request
  when (T.null (T.strip prompt)) $
    throwApiError status400 "invalid_request" "prompt must not be empty"
  when (BS.length (TE.encodeUtf8 prompt) > maxPromptBytes) $
    throwApiError status400 "invalid_request" "prompt is too large"
  case messageModel request of
    Nothing -> pure ()
    Just model
      | not (validModel model) -> throwApiError status400 "invalid_request" "invalid model"
      | helperResumeConfigured (runnerConfig (envRunner env)) -> throwApiError status409 "model_override_unavailable" "model override is not supported by this runner"
      | otherwise -> pure ()
  unless (runnerResumeSupported (runnerConfig (envRunner env))) $
    throwApiError status501 "resume_unavailable" "additional instructions are not supported by this runner"
  now <- liftIO getCurrentTime
  aid <- liftIO (newAttemptId env)
  result <- liftIO $ withCheckout env tid (resumePrepared env tid aid client now prompt (messageModel request))
  case result of
    Nothing -> throwApiError status503 "unavailable" "server is shutting down"
    Just (Left (status, code, message)) -> throwApiError status code message
    Just (Right response) -> pure response

filesHandler :: AppEnv -> Text -> Maybe Text -> Handler WorkspaceListing
filesHandler env rawTaskId rawPath = do
  tid <- parseTaskId rawTaskId
  result <- liftIO $ withEditableWorkspace env tid $ \root ->
    fmap (either (Left . workspaceFailure) (Right . WorkspaceListing)) (listWorkspaceFd root (maybe "" id rawPath))
  case result of
    Left (status, code, message) -> throwApiError status code message
    Right listing -> pure listing

fileHandler :: AppEnv -> Text -> Maybe Text -> Handler WorkspaceFileResponse
fileHandler env rawTaskId rawPath = do
  tid <- parseTaskId rawTaskId
  case rawPath of
    Nothing -> throwApiError status400 "invalid_path" "path is required"
    Just path -> do
      result <- liftIO $ withEditableWorkspace env tid $ \root ->
        fmap (either (Left . workspaceFailure) (Right . fileResponse)) (readWorkspaceFileFd root path)
      case result of
        Left (status, code, message) -> throwApiError status code message
        Right response -> pure response

saveFileHandler :: AppEnv -> Text -> SaveFileRequest -> Handler SaveFileResponse
saveFileHandler env rawTaskId request = do
  tid <- parseTaskId rawTaskId
  let contentBytes = BS.length (TE.encodeUtf8 (saveFileContent request))
      expectedBytes = BS.length (TE.encodeUtf8 (saveFileExpectedContent request))
  when (contentBytes > maxWorkspaceFileBytes || expectedBytes > maxWorkspaceFileBytes) $
    throwApiError status413 "file_too_large" "file is too large"
  result <- liftIO $ withEditableWorkspace env tid $ \root ->
    fmap
      (either (Left . workspaceFailure) (Right . saveResponse))
      (saveWorkspaceFileFd root (saveFilePath request) (saveFileExpectedContent request) (saveFileContent request))
  case result of
    Left (status, code, message) -> throwApiError status code message
    Right response -> pure response

fileResponse :: WorkspaceFile -> WorkspaceFileResponse
fileResponse file =
  WorkspaceFileResponse
    { responseFilePath = workspaceFilePath file
    , responseFileContent = workspaceFileContent file
    , responseFileSize = workspaceFileSize file
    }

saveResponse :: WorkspaceFile -> SaveFileResponse
saveResponse file =
  SaveFileResponse
    { savedFilePath = workspaceFilePath file
    , savedFileSize = workspaceFileSize file
    }

resumePrepared :: AppEnv -> TaskId -> AttemptId -> ClientLabel -> UTCTime -> Text -> Maybe Text -> IO (Either (Status, Text, Text) ResumeTaskResponse)
resumePrepared env tid aid client now prompt model = do
  store <- readTVarIO (envStore env)
  case getTask tid store of
    Right task -> do
      revalidated <- revalidateTaskRepository env task
      case revalidated of
        Left err -> pure (Left err)
        Right () -> withTaskWorkspaceLock env tid (resumePreparedUnlocked env tid aid client now prompt model)
    Left _ -> withTaskWorkspaceLock env tid (resumePreparedUnlocked env tid aid client now prompt model)

resumePreparedUnlocked :: AppEnv -> TaskId -> AttemptId -> ClientLabel -> UTCTime -> Text -> Maybe Text -> IO (Either (Status, Text, Text) ResumeTaskResponse)
resumePreparedUnlocked env tid aid client now prompt model = do
  store <- readTVarIO (envStore env)
  captureCheck <- case getTask tid store of
    Right task -> ensurePublicationCaptureComplete env task
    Left _ -> pure (Right ())
  case captureCheck of
    Left err -> pure (Left err)
    Right () ->
      if helperResumeConfigured (runnerConfig (envRunner env)) && not (nspawnPromptFits tid aid 1 prompt)
        then pure (Left (status400, "prompt_too_large", "prompt is too large for the nspawn helper"))
        else resumePreparedWithPrompt env tid aid client now prompt model


resumePreparedWithPrompt :: AppEnv -> TaskId -> AttemptId -> ClientLabel -> UTCTime -> Text -> Maybe Text -> IO (Either (Status, Text, Text) ResumeTaskResponse)
resumePreparedWithPrompt env tid aid client now prompt model = do
  store <- readTVarIO (envStore env)
  case getTask tid store of
    Left (StoreTaskNotFound _) -> pure (Left (status404, "task_not_found", "task not found"))
    Left _ -> pure (Left (status500, "internal_error", "internal server error"))
    Right task
      | Just message <- taskResources (taskSpec task) >>= resourcePolicyError ->
          pure (Left (status400, "invalid_request", message))
    Right task -> do
      unprivileged <- (/= 0) <$> getEffectiveUserID
      let current = currentAttempt task
      if not unprivileged
        then pure (Left (status409, "resume_requires_unprivileged_runner", "resume requires a runner that cannot bypass session permissions"))
        else if attemptState current == Interrupted
        then pure (Left (status409, "resume_interrupted_unverified", "interrupted task requires verified cleanup before resume"))
        else if not (isTerminal (attemptState current))
        then pure (Left (status409, "task_not_resumable", "task is not resumable"))
        else do
          live <- runnerHasLiveTask (envRunner env) tid
          if live
            then pure (Left (status409, "task_not_resumable", "task is not resumable"))
            else if helperResumeConfigured (runnerConfig (envRunner env)) then
              case (runnerResumeStatus (runnerConfig (envRunner env)), runnerResumeClaim (runnerConfig (envRunner env)), runnerResumeStart (runnerConfig (envRunner env))) of
                (Just status, Just claim, Just start) -> resumeNspawnPrepared env task tid aid client now prompt status claim start
                _ -> pure (Left (status500, "internal_error", "internal server error"))
            else do
                let cwd = resumeWorkspace env task
                workspaceExists <- doesDirectoryExist cwd
                if not workspaceExists
                  then pure (Left (status409, "resume_workspace_missing", "task workspace is missing"))
                  else do
                    sessionFile <- resumeSessionFile env tid cwd
                    case sessionFile of
                      Nothing -> pure (Left (status409, "resume_session_missing", "task session is missing"))
                      Just selectedSession -> mask $ \restore -> do
                        owned <- newIORef False
                        let cleanup = do
                              isOwned <- readIORef owned
                              unless isOwned (failResumedAttemptBestEffort env tid aid)
                        appended <- restore (applyResumeTransition env now tid (attemptId current) aid prompt) `onException` cleanup
                        case appended of
                          Left (StoreResumeNotTerminal _) -> pure (Left (status409, "task_not_resumable", "task is not resumable"))
                          Left (StoreResumeNotCurrent _ _) -> pure (Left (status409, "task_not_resumable", "task is not resumable"))
                          Left (StoreTaskNotFound _) -> pure (Left (status404, "task_not_found", "task not found"))
                          Left _ -> pure (Left (status500, "internal_error", "internal server error"))
                          Right () -> do
                            logged <- restore (appendRunnerLog (envRunner env) tid now RunnerStream ("client=" <> clientLabelText client <> " resume")) `onException` cleanup
                            case logged of
                              Left _ -> do
                                cleanup
                                pure (Left (status500, "internal_error", "internal server error"))
                              Right () -> do
                                restore (envBeforeLaunch env tid) `onException` cleanup
                                launched <- launchTask (envRunner env) tid aid cwd (followUpSpec task selectedSession prompt model) `onException` cleanup
                                case launched of
                                  Right () -> do
                                    writeIORef owned True
                                    pure (Right (ResumeTaskResponse tid aid Queued))
                                  Left _ -> do
                                    cleanup
                                    pure (Left (status500, "internal_error", "internal server error"))

resumeNspawnPrepared :: AppEnv -> Task -> TaskId -> AttemptId -> ClientLabel -> UTCTime -> Text -> (TaskId -> IO (Either String (Maybe Integer))) -> (TaskId -> AttemptId -> Integer -> IO (Either String ClaimPhase)) -> (TaskId -> AttemptId -> Integer -> Text -> IO (Either String RunnerTarget)) -> IO (Either (Status, Text, Text) ResumeTaskResponse)
resumeNspawnPrepared env task tid aid client now prompt status claim start = mask $ \restore -> do
  slotOwned <- newIORef False
  let releaseSlot = do
        owned <- readIORef slotOwned
        when owned $ do
          writeIORef slotOwned False
          releaseRunnerSlot (envRunner env)
      cleanup = releaseSlot >> failResumedAttemptBestEffort env tid aid
      current = currentAttempt task
  preflight <- restore (status tid)
  case preflight of
    Left code -> do
      let (responseStatus, message) = helperError code
      pure (Left (responseStatus, message, "resume status unavailable"))
    Right Nothing -> pure (Left (status409, "resume_not_stopped", "task has no verified stopped generation"))
    Right (Just expected)
      | not (nspawnPromptFits tid aid expected prompt) ->
          pure (Left (status400, "prompt_too_large", "prompt is too large for the nspawn helper"))
      | otherwise -> do
      appended <- restore (applyResumeTransition env now tid (attemptId current) aid prompt) `onException` cleanup
      case appended of
        Left (StoreResumeNotTerminal _) -> pure (Left (status409, "task_not_resumable", "task is not resumable"))
        Left (StoreResumeNotCurrent _ _) -> pure (Left (status409, "task_not_resumable", "task is not resumable"))
        Left (StoreTaskNotFound _) -> pure (Left (status404, "task_not_found", "task not found"))
        Left _ -> pure (Left (status500, "internal_error", "internal server error"))
        Right () -> do
          logged <- restore (appendRunnerLog (envRunner env) tid now RunnerStream ("client=" <> clientLabelText client <> " resume")) `onException` cleanup
          case logged of
            Left _ -> cleanup >> pure (Left (status500, "internal_error", "internal server error"))
            Right () -> do
              restore (envBeforeLaunch env tid) `onException` cleanup
              acquireRunnerSlot (envRunner env) `onException` cleanup
              writeIORef slotOwned True
              generation <- restore (status tid) `onException` cleanup
              case generation of
                Left code -> do
                  let (status, message) = helperError code
                  cleanup >> pure (Left (status, message, "resume status unavailable"))
                Right Nothing -> cleanup >> pure (Left (status409, "resume_not_stopped", "task has no verified stopped generation"))
                Right (Just observed) ->
                  if observed /= expected
                    then cleanup >> pure (Left (status409, "generation_mismatch", "resume generation changed"))
                    else if not (nspawnPromptFits tid aid observed prompt)
                      then cleanup >> pure (Left (status400, "prompt_too_large", "prompt is too large for the nspawn helper"))
                      else do
                        claimed <- restore (claim tid aid observed) `onException` releaseSlot
                        case claimed of
                          Left code
                            | isDefiniteClaimCode code -> do
                                let (status, message) = helperError code
                                cleanup >> pure (Left (status, message, "resume claim rejected"))
                            | otherwise -> releaseSlot >> pure (Left (status409, "resume_claim_unknown", "resume claim outcome is unknown"))
                          Right _ -> do
                            started <- restore (start tid aid observed prompt) `onException` releaseSlot
                            case started of
                              Left code
                                | code `elem` ["not_ready", "not_claimed", "generation_mismatch", "already_started", "resume_state_unreadable", "resume_deleted", "invalid_task_id", "session_missing", "session_ambiguous", "session_invalid"] -> do
                                    let (status, message) = helperError code
                                    cleanup >> pure (Left (status, message, "resume start rejected"))
                                | otherwise -> releaseSlot >> pure (Left (status409, "resume_launch_unknown", "resume launch outcome is unknown"))
                              Right target -> do
                                adopted <- try (adoptTaskReserved (envRunner env) tid aid (resumeWorkspace env task) ((taskSpec task) { taskPrompt = prompt }) target) :: IO (Either SomeException (Either RunnerError ()))
                                case adopted of
                                  Left exception ->
                                    case (fromException exception :: Maybe SomeAsyncException) of
                                      Just async -> releaseSlot >> throwIO async
                                      Nothing -> releaseSlot >> pure (Left (status409, "resume_launch_unknown", "resume adoption outcome is unknown"))
                                  Right (Right ()) -> do
                                    writeIORef slotOwned False
                                    pure (Right (ResumeTaskResponse tid aid Queued))
                                  Right (Left (RunnerAdoptionStopped _)) -> do
                                    releaseSlot
                                    pure (Left (status409, "resume_launch_unknown", "resume adoption outcome is unknown"))
                                  Right (Left _) -> do
                                    cleanup
                                    pure (Left (status500, "internal_error", "internal server error"))

isDefiniteClaimCode :: String -> Bool
isDefiniteClaimCode code = code `elem`
  [ "not_stopped"
  , "generation_mismatch"
  , "stale_generation"
  , "fenced"
  , "already_claimed"
  , "already_started"
  , "claim_active"
  , "stop_pending"
  , "workspace_missing"
  , "session_missing"
  , "session_ambiguous"
  , "session_invalid"
  , "resume_state_unreadable"
  , "resume_deleted"
  , "invalid_task_id"
  , "not_ready"
  ]

nspawnPromptFits :: TaskId -> AttemptId -> Integer -> Text -> Bool
nspawnPromptFits tid aid generation prompt =
    case encodeContainerRequest (StartResume tid aid generation prompt) of
      Left _ -> False
      Right value -> BL.length (encode value) <= 65536


helperError :: String -> (Status, Text)
helperError code
  | not (null code) && length code <= 64 && all valid code = (status409, T.pack code)
  | otherwise = (status500, "internal_error")
  where
    valid c = (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c == '_' || c == '-'

followUpSpec :: Task -> FilePath -> Text -> Maybe Text -> TaskSpec
followUpSpec task sessionFile prompt model =
  (taskSpec task)
    { taskPrompt = prompt
    , taskSessionFile = Just sessionFile
    , taskModel = maybe (taskModel (taskSpec task)) Just model
    }

resumeWorkspace :: AppEnv -> Task -> FilePath
resumeWorkspace env task =
  case taskRepository (taskSpec task) of
    Nothing -> envWorkspaceRoot env
    Just _ -> envWorkspaceRoot env </> T.unpack (taskIdText (taskId task))

resumeSessionFile :: AppEnv -> TaskId -> FilePath -> IO (Maybe FilePath)
resumeSessionFile env tid cwd =
  case runnerSessionRoot (runnerConfig (envRunner env)) of
    Nothing -> pure Nothing
    Just root -> do
      let directory = root </> T.unpack (taskIdText tid)
      exists <- doesDirectoryExist directory
      if not exists
        then pure Nothing
        else do
          canonical <- try (canonicalizePath cwd) :: IO (Either IOException FilePath)
          case canonical of
            Left _ -> pure Nothing
            Right expectedCwd -> do
              listed <- try (listDirectory directory) :: IO (Either IOException [FilePath])
              case listed of
                Left _ -> pure Nothing
                Right files -> firstMatching directory expectedCwd (filter ((== ".jsonl") . takeExtension) files)
  where
    firstMatching _ _ [] = pure Nothing
    firstMatching directory expectedCwd (file : rest) = do
      header <- readPiSessionHeader (directory </> file)
      case header of
        Just value | matches expectedCwd value -> pure (Just (directory </> file))
        _ -> firstMatching directory expectedCwd rest

    matches expectedCwd header =
      piSessionHeaderType header == "session"
        && piSessionHeaderId header == taskIdText tid
        && piSessionHeaderCwd header == expectedCwd

applyResumeTransition :: AppEnv -> UTCTime -> TaskId -> AttemptId -> AttemptId -> Text -> IO (Either StoreError ())
applyResumeTransition env now tid predecessor aid prompt =
  let transition store = (, tid) <$> resumeTaskExpectedPendingWithPrompt now tid predecessor prompt aid store
   in case envPersistence env of
        Nothing -> atomically $ do
          store <- readTVar (envStore env)
          case transition store of
            Left err -> pure (Left err)
            Right (updated, _) -> writeTVar (envStore env) updated >> pure (Right ())
        Just persistence -> withMetadata persistence (envStore env) transition

failResumedAttemptBestEffort :: AppEnv -> TaskId -> AttemptId -> IO ()
failResumedAttemptBestEffort env tid aid =
  mask $ \_ -> retry 5
  where
    retry 0 = do
      now <- getCurrentTime
      void $ appendRunnerLog (envRunner env) tid now RunnerStream "pending resume cleanup deferred to startup reconciliation"
    retry remaining = do
      result <- try (failResumedAttempt env tid aid) :: IO (Either IOException (Either StoreError ()))
      case result of
        Right (Right ()) -> pure ()
        Right (Left (StorePersistenceError _)) -> threadDelay 1000000 >> retry (remaining - 1)
        Right (Left _) -> pure ()
        Left _ -> threadDelay 1000000 >> retry (remaining - 1)
failResumedAttempt :: AppEnv -> TaskId -> AttemptId -> IO (Either StoreError ())
failResumedAttempt env tid aid = do
  now <- getCurrentTime
  let transition store = (, tid) <$> applyTaskEventForAttempt now tid aid (Fail StartupError) store
  case envPersistence env of
    Nothing -> atomically $ do
      store <- readTVar (envStore env)
      case transition store of
        Left err -> pure (Left err)
        Right (updated, _) -> writeTVar (envStore env) updated >> pure (Right ())
    Just persistence -> withMetadata persistence (envStore env) transition

repositoryErrorStatus :: RepositoryError -> Status
repositoryErrorStatus RepositoryNotAllowed = status400
repositoryErrorStatus RepositoryProvisioningUnavailable = status400
repositoryErrorStatus RepositoryCloneFailed = status500
repositoryErrorStatus RepositoryBusy = status503

repositoryErrorCode :: RepositoryError -> Text
repositoryErrorCode RepositoryNotAllowed = "repository_not_allowed"
repositoryErrorCode RepositoryProvisioningUnavailable = "repository_unavailable"
repositoryErrorCode RepositoryCloneFailed = "repository_clone_failed"
repositoryErrorCode RepositoryBusy = "repository_busy"

statusHandler :: AppEnv -> Text -> Handler TaskStatus
statusHandler env rawTaskId = do
  tid <- parseTaskId rawTaskId
  result <- liftIO $ do
    store <- readTVarIO (envStore env)
    case getTask tid store of
      Left _ -> pure (Left (status404, "task_not_found", "task not found"))
      Right taskValue -> do
        revalidated <- revalidateTaskRepository env taskValue
        case revalidated of
          Left err -> pure (Left err)
          Right () -> do
            publicationValue <-
              case (apiGitHubAccess (envApiConfig env), taskRepositoryBinding taskValue) of
                (GitHubAccessBroker socketPath, Just binding)
                  | isJust (taskBindingPublicationMode binding) -> do
                      result <- sendBrokerRequest socketPath (BrokerGetLatestPublication tid)
                      pure $ case result of
                        Right (BrokerSuccess value) ->
                          case parseEither (withObject "latest publication" (\objectValue -> objectValue .: "publication" :: Parser (Maybe Value))) value of
                            Right parsed -> parsed
                            Left _ -> Nothing
                        _ -> Nothing
                _ -> pure Nothing
            pure $ case logsFor tid store of
              Left _ -> Left (status500, "internal_error", "internal server error")
              Right entries ->
                Right ((taskStatus taskValue (recentLogs entries)) {statusPublication = publicationValue})
  case result of
    Left (status, code, message) -> throwApiError status code message
    Right status -> pure status

cancelHandler :: AppEnv -> Text -> Handler (Union CancelResponses)
cancelHandler env rawTaskId = do
  tid <- parseTaskId rawTaskId
  taskCheck <- liftIO $ do
    store <- readTVarIO (envStore env)
    case getTask tid store of
      Left _ -> pure (Left (status404, "task_not_found", "task not found"))
      Right taskValue -> revalidateTaskRepository env taskValue
  case taskCheck of
    Left (status, code, message) -> throwApiError status code message
    Right () -> pure ()
  result <- liftIO $ cancelTask (envRunner env) tid
  case result of
    Left (RunnerTaskNotFound _) -> throwApiError status404 "task_not_found" "task not found"
    Left (RunnerStoreFailure (StoreTaskNotFound _)) -> throwApiError status404 "task_not_found" "task not found"
    Left (RunnerTaskNotCancellable attempt state) ->
      throwApiErrorWithDetails status409 "task_not_cancellable" "task is not cancellable" (cancelConflictDetails tid attempt state)
    Left (RunnerCancelConflict attempt state) ->
      throwApiErrorWithDetails status409 "task_not_cancellable" "task is not cancellable" (cancelConflictDetails tid attempt state)
    Left (RunnerAttemptMismatch _) ->
      throwApiError status409 "attempt_not_current" "attempt is no longer current"
    Left _ -> throwApiError status500 "internal_error" "internal server error"
    Right () -> do
      task <- liftIO $ atomically $ getTask tid <$> readTVar (envStore env)
      case task of
        Left _ -> throwApiError status500 "internal_error" "internal server error"
        Right taskValue -> do
          let state = attemptState (currentAttempt taskValue)
              response = CancelTaskResponse tid (attemptId (currentAttempt taskValue)) state
          case state of
            Cancelled -> pure (inject (I (WithStatus response :: WithStatus 200 CancelTaskResponse)))
            _ -> pure (inject (I (WithStatus response :: WithStatus 202 CancelTaskResponse)))

publicationHandler :: AppEnv -> Text -> Value -> Handler Value
publicationHandler env rawTaskId body = do
  tid <- parseTaskId rawTaskId
  case body of
    Object objectValue
      | KM.null objectValue -> pure ()
    _ -> throwApiError status400 "invalid_request" "publication request body must be an empty object"
  socketPath <- publicationBrokerSocket env
  store <- liftIO $ readTVarIO (envStore env)
  task <- case getTask tid store of
    Left (StoreTaskNotFound _) -> throwApiError status404 "task_not_found" "task not found"
    Left _ -> throwApiError status500 "internal_error" "internal server error"
    Right value -> pure value
  case taskRepositoryBinding task of
    Just binding
      | taskBindingCapability binding == TaskRepositoryEditable -> pure ()
    _ -> throwApiError status409 "repository_not_editable" "task repository is not editable"
  result <-
    liftIO $
      withTaskWorkspaceLock env tid $ do
        live <- runnerHasLiveTask (envRunner env) tid
        if live
          then pure (Left (status409, "task_not_publishable", "task still has a live runner"))
          else do
            currentStore <- readTVarIO (envStore env)
            case getTask tid currentStore of
              Left (StoreTaskNotFound _) -> pure (Left (status404, "task_not_found", "task not found"))
              Left _ -> pure (Left (status500, "internal_error", "internal server error"))
              Right currentTask
                | attemptState (currentAttempt currentTask) /= Succeeded ->
                    pure (Left (status409, "task_not_publishable", "only a succeeded task can be published"))
                | otherwise -> do
                    revalidated <- revalidateTaskRepository env currentTask
                    case revalidated of
                      Left err -> pure (Left err)
                      Right () -> do
                        response <- sendBrokerOrFailure socketPath (BrokerRequestPublication tid (attemptId (currentAttempt currentTask)))
                        pure $ case response of
                          Left err -> Left err
                          Right (BrokerFailure code message) -> Left (brokerFailureStatus code, code, message)
                          Right (BrokerSuccess value) -> Right value
  case result of
    Left (status, code, message) -> throwApiError status code message
    Right value -> pure value

publicationBrokerSocket :: AppEnv -> Handler FilePath
publicationBrokerSocket env = case apiGitHubAccess (envApiConfig env) of
  GitHubAccessBroker path -> pure path
  GitHubAccessGateway _ -> throwApiError status503 "publication_unavailable" "publication is not available through the read-only GitHub gateway"
  GitHubAccessDisabled -> throwApiError status503 "publication_unavailable" "publication broker is not configured"

publicationStatusHandler :: AppEnv -> Text -> Text -> Handler Value
publicationStatusHandler env rawTaskId rawOperationId = do
  tid <- parseTaskId rawTaskId
  operationId <- parsePublicationOperationId rawOperationId
  socketPath <- publicationBrokerSocket env
  store <- liftIO $ readTVarIO (envStore env)
  task <- case getTask tid store of
    Left (StoreTaskNotFound _) -> throwApiError status404 "task_not_found" "task not found"
    Left _ -> throwApiError status500 "internal_error" "internal server error"
    Right value -> pure value
  revalidated <- liftIO $ revalidateTaskRepository env task
  case revalidated of
    Left (status, code, message) -> throwApiError status code message
    Right () -> pure ()
  response <- liftIO $ sendBrokerOrFailure socketPath (BrokerGetPublication operationId)
  case response of
    Left (status, code, message) -> throwApiError status code message
    Right (BrokerFailure code message) -> throwApiError (brokerFailureStatus code) code message
    Right (BrokerSuccess value) ->
      case parseEither (withObject "publication" (\objectValue -> objectValue .: "task_id")) value :: Either String Text of
        Right publicationTaskId | publicationTaskId == taskIdText tid -> pure value
        _ -> throwApiError status404 "publication_not_found" "publication not found"

pullRequestCiHandler :: AppEnv -> Text -> Handler PullRequestCiEvidence
pullRequestCiHandler env rawTaskId = do
  tid <- parseTaskId rawTaskId
  store <- liftIO $ readTVarIO (envStore env)
  task <-
    case getTask tid store of
      Left (StoreTaskNotFound _) -> throwApiError status404 "task_not_found" "task not found"
      Left _ -> throwApiError status500 "internal_error" "internal server error"
      Right value -> pure value
  binding <-
    case taskRepositoryBinding task of
      Nothing -> throwApiError status409 "pull_request_unavailable" "task is not bound to a repository"
      Just value -> pure value
  pullRequest <-
    case taskBindingPullRequest binding of
      Nothing -> throwApiError status409 "pull_request_unavailable" "task is not bound to a pull request"
      Just value -> pure value
  result <- liftIO $
    case apiGitHubAccess (envApiConfig env) of
      GitHubAccessBroker socketPath -> do
        response <- sendBrokerOrFailure socketPath (BrokerGetPullRequestCi tid)
        pure $ case response of
          Left err -> Left err
          Right (BrokerFailure code message) -> Left (brokerFailureStatus code, code, message)
          Right (BrokerSuccess value) ->
            case eitherDecode (encode value) :: Either String PullRequestCiEvidence of
              Left _ -> Left (status502, "github_invalid_response", "GitHub broker returned invalid pull request CI evidence")
              Right evidence -> Right evidence
      GitHubAccessGateway gatewayConfig ->
        case parseRepositoryUrl (taskBindingRepositoryUrl binding) of
          Left _ -> pure (Left (status400, "invalid_repository_url", "repository binding URL is invalid"))
          Right parsed -> do
            checked <-
              gatewayPullRequestCi
                gatewayConfig
                parsed
                (taskBindingRepositoryId binding)
                (taskPullRequestNumber pullRequest)
                (taskPullRequestHeadSha pullRequest)
            pure $ case checked of
              Left code -> Left (brokerFailureStatus code, code, "GitHub gateway pull request CI inspection failed")
              Right evidence -> Right evidence
      GitHubAccessDisabled ->
        pure (Left (status409, "pull_request_unavailable", "pull request CI is not available without a GitHub gateway"))
  case result of
    Left (status, code, message) -> throwApiError status code message
    Right evidence -> pure evidence

mergeBrokerSocket :: AppEnv -> Handler FilePath
mergeBrokerSocket env = case apiGitHubAccess (envApiConfig env) of
  GitHubAccessBroker path -> pure path
  GitHubAccessGateway _ -> throwApiError status503 "pull_request_merge_unavailable" "pull request merge is not available through the read-only GitHub gateway"
  GitHubAccessDisabled -> throwApiError status503 "pull_request_merge_unavailable" "GitHub broker is not configured"

parseMergeMethod :: Value -> Handler Text
parseMergeMethod body = case body of
  Object objectValue
    | KM.null objectValue -> pure "merge"
    | KM.size objectValue == 1 ->
        case KM.lookup "merge_method" objectValue of
          Just (String method)
            | method == "merge" || method == "squash" || method == "rebase" -> pure method
          _ -> throwApiError status400 "invalid_merge_method" "merge_method must be merge, squash, or rebase"
  _ -> throwApiError status400 "invalid_request" "merge request body must contain only merge_method"

pullRequestMergeRequestHandler :: AppEnv -> Text -> Value -> Handler Value
pullRequestMergeRequestHandler env rawTaskId body = do
  tid <- parseTaskId rawTaskId
  mergeMethod <- parseMergeMethod body
  socketPath <- mergeBrokerSocket env
  store <- liftIO $ readTVarIO (envStore env)
  task <-
    case getTask tid store of
      Left (StoreTaskNotFound _) -> throwApiError status404 "task_not_found" "task not found"
      Left _ -> throwApiError status500 "internal_error" "internal server error"
      Right value -> pure value
  case taskRepositoryBinding task of
    Just binding
      | isJust (taskBindingPullRequest binding) -> pure ()
    _ -> throwApiError status409 "pull_request_unavailable" "task is not bound to a pull request"
  result <-
    liftIO $
      withTaskWorkspaceLock env tid $ do
        live <- runnerHasLiveTask (envRunner env) tid
        if live
          then pure (Left (status409, "task_not_publishable", "task still has a live runner"))
          else do
            currentStore <- readTVarIO (envStore env)
            case getTask tid currentStore of
              Left (StoreTaskNotFound _) -> pure (Left (status404, "task_not_found", "task not found"))
              Left _ -> pure (Left (status500, "internal_error", "internal server error"))
              Right currentTask
                | attemptState (currentAttempt currentTask) /= Succeeded ->
                    pure (Left (status409, "task_not_publishable", "only a succeeded task can request a pull request merge"))
                | otherwise -> do
                    revalidated <- revalidateTaskRepository env currentTask
                    case revalidated of
                      Left err -> pure (Left err)
                      Right () -> do
                        response <-
                          sendBrokerOrFailure
                            socketPath
                            (BrokerRequestMerge tid (attemptId (currentAttempt currentTask)) mergeMethod)
                        pure $ case response of
                          Left err -> Left err
                          Right (BrokerFailure code message) -> Left (brokerFailureStatus code, code, message)
                          Right (BrokerSuccess value) -> Right value
  case result of
    Left (status, code, message) -> throwApiError status code message
    Right value -> pure value

pullRequestMergeStatusHandler :: AppEnv -> Text -> Text -> Handler Value
pullRequestMergeStatusHandler env rawTaskId rawOperationId = do
  tid <- parseTaskId rawTaskId
  operationId <- parsePublicationOperationId rawOperationId
  socketPath <- mergeBrokerSocket env
  store <- liftIO $ readTVarIO (envStore env)
  task <-
    case getTask tid store of
      Left (StoreTaskNotFound _) -> throwApiError status404 "task_not_found" "task not found"
      Left _ -> throwApiError status500 "internal_error" "internal server error"
      Right value -> pure value
  case taskRepositoryBinding task of
    Just binding
      | isJust (taskBindingPullRequest binding) -> pure ()
    _ -> throwApiError status409 "pull_request_unavailable" "task is not bound to a pull request"
  response <- liftIO $ sendBrokerOrFailure socketPath (BrokerGetMerge operationId)
  case response of
    Left (status, code, message) -> throwApiError status code message
    Right (BrokerFailure code message) -> throwApiError (brokerFailureStatus code) code message
    Right (BrokerSuccess value) ->
      case parseEither (withObject "merge" (\objectValue -> objectValue .: "task_id")) value :: Either String Text of
        Right mergeTaskIdValue | mergeTaskIdValue == taskIdText tid -> pure value
        _ -> throwApiError status404 "merge_not_found" "merge operation not found"

prUpdateBrokerSocket :: AppEnv -> Handler FilePath
prUpdateBrokerSocket env = case apiGitHubAccess (envApiConfig env) of
  GitHubAccessBroker path -> pure path
  GitHubAccessGateway _ -> throwApiError status503 "pull_request_update_unavailable" "pull request updates are not available through the read-only GitHub gateway"
  GitHubAccessDisabled -> throwApiError status503 "pull_request_update_unavailable" "GitHub broker is not configured"

pullRequestUpdateRequestHandler :: AppEnv -> Text -> Value -> Handler Value
pullRequestUpdateRequestHandler env rawTaskId body = do
  tid <- parseTaskId rawTaskId
  case body of
    Object objectValue | KM.null objectValue -> pure ()
    _ -> throwApiError status400 "invalid_request" "pull request update body must be an empty object"
  socketPath <- prUpdateBrokerSocket env
  store <- liftIO $ readTVarIO (envStore env)
  task <-
    case getTask tid store of
      Left (StoreTaskNotFound _) -> throwApiError status404 "task_not_found" "task not found"
      Left _ -> throwApiError status500 "internal_error" "internal server error"
      Right value -> pure value
  case taskRepositoryBinding task of
    Just binding | isJust (taskBindingPullRequest binding) -> pure ()
    _ -> throwApiError status409 "pull_request_unavailable" "task is not bound to a pull request"
  result <-
    liftIO $
      withTaskWorkspaceLock env tid $ do
        live <- runnerHasLiveTask (envRunner env) tid
        if live
          then pure (Left (status409, "task_not_publishable", "task still has a live runner"))
          else do
            currentStore <- readTVarIO (envStore env)
            case getTask tid currentStore of
              Left (StoreTaskNotFound _) -> pure (Left (status404, "task_not_found", "task not found"))
              Left _ -> pure (Left (status500, "internal_error", "internal server error"))
              Right currentTask
                | attemptState (currentAttempt currentTask) /= Succeeded ->
                    pure (Left (status409, "task_not_publishable", "only a succeeded task can request a pull request update"))
                | otherwise -> do
                    revalidated <- revalidateTaskRepository env currentTask
                    case revalidated of
                      Left err -> pure (Left err)
                      Right () -> do
                        response <-
                          sendBrokerOrFailure
                            socketPath
                            (BrokerRequestPullRequestUpdate tid (attemptId (currentAttempt currentTask)))
                        pure $ case response of
                          Left err -> Left err
                          Right (BrokerFailure code message) -> Left (brokerFailureStatus code, code, message)
                          Right (BrokerSuccess value) -> Right value
  case result of
    Left (status, code, message) -> throwApiError status code message
    Right value -> pure value

pullRequestUpdateStatusHandler :: AppEnv -> Text -> Text -> Handler Value
pullRequestUpdateStatusHandler env rawTaskId rawOperationId = do
  tid <- parseTaskId rawTaskId
  operationId <- parsePublicationOperationId rawOperationId
  socketPath <- prUpdateBrokerSocket env
  store <- liftIO $ readTVarIO (envStore env)
  task <-
    case getTask tid store of
      Left (StoreTaskNotFound _) -> throwApiError status404 "task_not_found" "task not found"
      Left _ -> throwApiError status500 "internal_error" "internal server error"
      Right value -> pure value
  case taskRepositoryBinding task of
    Just binding | isJust (taskBindingPullRequest binding) -> pure ()
    _ -> throwApiError status409 "pull_request_unavailable" "task is not bound to a pull request"
  response <- liftIO $ sendBrokerOrFailure socketPath (BrokerGetPullRequestUpdate operationId)
  case response of
    Left (status, code, message) -> throwApiError status code message
    Right (BrokerFailure code message) -> throwApiError (brokerFailureStatus code) code message
    Right (BrokerSuccess value) ->
      case parseEither (withObject "update" (\objectValue -> objectValue .: "task_id")) value :: Either String Text of
        Right updateTaskIdValue | updateTaskIdValue == taskIdText tid -> pure value
        _ -> throwApiError status404 "update_not_found" "pull request update not found"

parsePublicationOperationId :: Text -> Handler Text
parsePublicationOperationId raw
  | T.null raw || T.length raw > 256 || T.any (\c -> isControl c || isSpace c) raw =
      throwApiError status400 "invalid_request" "invalid publication operation_id"
  | otherwise = pure raw

logsHandler :: AppEnv -> Text -> Maybe Text -> Maybe Int -> Handler LogsResponse
logsHandler env rawTaskId sinceText limit = do
  tid <- parseTaskId rawTaskId
  since <- parseLogCursor sinceText
  taskCheck <- liftIO $ do
    store <- readTVarIO (envStore env)
    case getTask tid store of
      Left _ -> pure (Left (status404, "task_not_found", "task not found"))
      Right taskValue -> revalidateTaskRepository env taskValue
  case taskCheck of
    Left (status, code, message) -> throwApiError status code message
    Right () -> pure ()
  when (maybe False (\value -> value <= 0 || value > maxLogLimit) limit) $
    throwApiError status400 "invalid_request" "invalid log limit"
  entries <- liftIO $ atomically $ logsFor tid <$> readTVar (envStore env)
  case entries of
    Left (StoreTaskNotFound _) -> throwApiError status404 "task_not_found" "task not found"
    Left _ -> throwApiError status500 "internal_error" "internal server error"
    Right allEntries -> do
      let firstSeq = case allEntries of
            [] -> Nothing
            entry : _ -> Just (logSeq entry)
      case (since, firstSeq) of
        (Just cursor, Just first) | cursor > 0 && cursor < first - 1 ->
          throwApiError status400 "log_cursor_too_old" "log cursor is too old"
        _ -> pure ()
      case boundedLogsResponse (maybe 100 id limit) since allEntries of
        Left () -> throwApiError status500 "response_too_large" "log response is too large"
        Right response -> pure response

parseTaskId :: Text -> Handler TaskId
parseTaskId raw =
  case mkTaskId raw of
    Left _ -> throwApiError status400 "invalid_request" "invalid task_id"
    Right tid -> pure tid

parseSessionId :: Text -> Handler TaskId
parseSessionId raw =
  case mkTaskId raw of
    Left _ -> throwApiError status400 "invalid_request" "invalid session_id"
    Right tid -> pure tid

parseSessionCursor :: Maybe Text -> Handler (Maybe TaskId)
parseSessionCursor Nothing = pure Nothing
parseSessionCursor (Just raw) =
  case mkTaskId raw of
    Left _ -> throwApiError status400 "invalid_cursor" "invalid session cursor"
    Right cursor -> pure (Just cursor)

sessionsHandler :: AppEnv -> Maybe Int -> Maybe Text -> Handler SessionsResponse
sessionsHandler env limit cursor = do
  let count = maybe 50 id limit
  when (count <= 0 || count > maxSessionLimit) $
    throwApiError status400 "invalid_request" "invalid session limit"
  cursorId <- parseSessionCursor cursor
  result <- liftIO $ atomically $ listSessionsPage count cursorId <$> readTVar (envStore env)
  case result of
    Left (StoreTaskNotFound _) -> throwApiError status400 "invalid_cursor" "session cursor not found"
    Left _ -> throwApiError status500 "internal_error" "internal server error"
    Right (tasks, nextCursor) -> do
      authorized <- liftIO $ filterM (\taskValue -> do
        revalidated <- revalidateTaskRepository env taskValue
        pure (either (const False) (const True) revalidated)) tasks
      pure
        SessionsResponse
          { sessionItems = map taskSessionSummary authorized
          , sessionsNextCursor = fmap taskIdText nextCursor
          }

sessionHandler :: AppEnv -> Text -> Handler SessionDetail
sessionHandler env rawSessionId = do
  tid <- parseSessionId rawSessionId
  taskCheck <- liftIO $ do
    store <- readTVarIO (envStore env)
    case getTask tid store of
      Left _ -> pure (Left (status404, "session_not_found", "session not found"))
      Right taskValue -> revalidateTaskRepository env taskValue
  case taskCheck of
    Left (status, code, message) -> throwApiError status code message
    Right () -> pure ()
  result <- liftIO $ atomically $ do
    store <- readTVar (envStore env)
    pure $ do
      task <- getTask tid store
      logs <- logsFor tid store
      pure (taskSessionDetail task logs)
  case result of
    Left (StoreTaskNotFound _) -> throwApiError status404 "session_not_found" "session not found"
    Left _ -> throwApiError status500 "internal_error" "internal server error"
    Right detail -> pure detail

parseLogCursor :: Maybe Text -> Handler (Maybe Int)
parseLogCursor Nothing = pure Nothing
parseLogCursor (Just raw) =
  case readMaybe (T.unpack raw) of
    Just cursor | cursor >= 0 -> pure (Just cursor)
    _ -> throwApiError status400 "invalid_request" "invalid log cursor"

cancelConflictDetails :: TaskId -> AttemptId -> TaskState -> Value
cancelConflictDetails tid attempt state =
  object
    [ "task_id" .= tid
    , "attempt_id" .= attempt
    , "state" .= state
    ]

newAttemptId :: AppEnv -> IO AttemptId
newAttemptId env = do
  counter <- atomicModifyIORef' (envIdCounter env) $ \value -> (value + 1, value + 1)
  timestamp <- floor . (* 1000000) <$> getPOSIXTime :: IO Integer
  let suffix = show timestamp <> "-" <> show counter
  case mkAttemptId ("attempt-" <> T.pack suffix) of
    Right aid -> pure aid
    Left _ -> ioError (userError "generated invalid attempt identifier")

newIds :: AppEnv -> IO (TaskId, AttemptId)
newIds env = do
  counter <- atomicModifyIORef' (envIdCounter env) $ \value -> (value + 1, value + 1)
  timestamp <- floor . (* 1000000) <$> getPOSIXTime :: IO Integer
  let suffix = show timestamp <> "-" <> show counter
  case (mkTaskId ("task-" <> T.pack suffix), mkAttemptId ("attempt-" <> T.pack suffix)) of
    (Right tid, Right aid) -> pure (tid, aid)
    _ -> ioError (userError "generated invalid task identifier")

boundedLogsResponse :: Int -> Maybe Int -> [LogEntry] -> Either () LogsResponse
boundedLogsResponse count since entries =
  let page = take count (filter (\entry -> maybe True (logSeq entry >) since) entries)
      limited = limitEntriesByBytes maxLogPayloadBytes page
      initialCursor = maybe 0 id since
      cursor = maybe initialCursor logSeq (lastMay limited)
   in if null page
        then Right (LogsResponse [] (T.pack (show initialCursor)))
        else if null limited
          then Left ()
          else Right (LogsResponse limited (T.pack (show cursor)))

maxLogPayloadBytes :: Int
maxLogPayloadBytes = maxResponseBytes - 2048

recentLogs :: [LogEntry] -> [LogEntry]
recentLogs entries =
  reverse (limitEntriesByBytes maxLogPayloadBytes (reverse (drop (max 0 (length entries - 50)) entries)))

limitEntriesByBytes :: Int -> [LogEntry] -> [LogEntry]
limitEntriesByBytes limit = go 0 []
  where
    go _ kept [] = reverse kept
    go total kept (entry : rest)
      | total + size > limit = reverse kept
      | otherwise = go (total + size) (entry : kept) rest
      where
        size = fromIntegral (BL.length (encode entry))

validModel :: Text -> Bool
validModel model =
  not (T.null (T.strip model))
    && T.length model <= 128
    && not (T.isPrefixOf "-" model)
    && not (T.any (\character -> isControl character || isSpace character) model)


lastMay :: [a] -> Maybe a
lastMay [] = Nothing
lastMay values = Just (last values)

runTaskPublicationOnce :: AppEnv -> IO ()
runTaskPublicationOnce env = do
  store <- readTVarIO (envStore env)
  mapM_ (processTask env) (getTasks store)
  where
    processTask appEnv task =
      case (apiGitHubAccess (envApiConfig appEnv), taskRepositoryBinding task) of
        (GitHubAccessBroker socketPath, Just binding)
          | taskBindingPublicationMode binding == Just "create_draft_pr" ->
              if attemptState (currentAttempt task) /= Succeeded
                then pure ()
                else do
                  latest <- sendBrokerRequest socketPath (BrokerGetLatestPublication (taskId task))
                  case latest of
                    Right (BrokerSuccess value) ->
                      case parseEither (withObject "latest publication" (\objectValue -> objectValue .: "publication" :: Parser (Maybe Value))) value of
                        Right Nothing -> requestAutomatic appEnv socketPath task
                        Right (Just publicationValue) ->
                          case parseEither (withObject "publication" (\objectValue -> objectValue .: "state" :: Parser Text)) publicationValue of
                            Right "snapshot_ready" ->
                              case parseEither (withObject "publication" (\objectValue -> objectValue .: "operation_id" :: Parser Text)) publicationValue of
                                Right operationId ->
                                  void (sendBrokerRequest socketPath (BrokerAutoApprovePublication (taskId task) operationId))
                                Left _ -> pure ()
                            _ -> pure ()
                        Left _ -> pure ()
                    _ -> pure ()
        _ -> pure ()

    requestAutomatic appEnv socketPath task =
      let tid = taskId task
       in withTaskWorkspaceLock appEnv tid $ do
            live <- runnerHasLiveTask (envRunner appEnv) tid
            unless live $ do
              currentStore <- readTVarIO (envStore appEnv)
              case getTask tid currentStore of
                Right currentTask
                  | attemptState (currentAttempt currentTask) == Succeeded -> do
                      revalidated <- revalidateTaskRepository appEnv currentTask
                      case revalidated of
                        Left _ -> pure ()
                        Right () -> do
                          _ <-
                            sendBrokerRequest
                              socketPath
                              (BrokerRequestAutomaticPublication tid (attemptId (currentAttempt currentTask)))
                          pure ()
                _ -> pure ()

startTaskPublicationLoop :: AppEnv -> IO ThreadId
startTaskPublicationLoop env = forkIO loop
  where
    loop = do
      runTaskPublicationOnce env
      threadDelay 1000000
      loop

startGitHubLeaseLoop :: AppEnv -> Int -> IO ThreadId
startGitHubLeaseLoop env seconds =
  forkIO $ loop
  where
    interval = max 1 seconds * 1000000
    loop = do
      threadDelay interval
      accepting <- readTVarIO (envAccepting env)
      if not accepting
        then pure ()
        else do
          store <- readTVarIO (envStore env)
          let activeTasks = filter (\taskValue -> not (isTerminal (attemptState (currentAttempt taskValue))) && taskRepositoryBinding taskValue /= Nothing) (getTasks store)
          mapM_ (checkTask) activeTasks
          loop
    checkTask taskValue = do
      revalidated <- revalidateTaskRepository env taskValue
      case revalidated of
        Left _ -> void (cancelTask (envRunner env) (taskId taskValue))
        Right () -> pure ()

shutdownApp :: AppEnv -> IO ()
shutdownApp env = do
  atomically $ writeTVar (envAccepting env) False
  checkouts <- atomically $ readTVar (envCheckouts env)
  mapM_ (killThread . fst) (Map.elems checkouts)
  mapM_ (takeMVar . snd) (Map.elems checkouts)
  cancelAllTasks (envRunner env)
  waitForTasks (envRunner env) 100

waitForTasks :: Runner -> Int -> IO ()
waitForTasks runner attempts = do
  tasks <- runnerTasks runner
  if all (isTerminal . attemptState . currentAttempt) tasks || attempts <= 0
    then pure ()
    else threadDelay 100000 >> waitForTasks runner (attempts - 1)

throwApiError :: Status -> Text -> Text -> Handler a
throwApiError status code message = throwApiErrorWithDetails status code message (object [])

throwApiErrorWithDetails :: Status -> Text -> Text -> Value -> Handler a
throwApiErrorWithDetails status code message details =
  throwError
    err400
      { errHTTPCode = statusCode status
      , errReasonPhrase = T.unpack (TE.decodeUtf8 (statusMessage status))
      , errBody = encode (ErrorResponse code message details)
      , errHeaders = [(hContentType, "application/json")]
      }
