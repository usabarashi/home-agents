{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

module HomeAgents.API
  ( API
  , ApiConfig (..)
  , GitHubAccess (..)
  , AppEnv (..)
  , newAppEnv
  , newAppEnvWithPersistence
  , newAppEnvWithPersistenceAndAttachmentStore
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
  , revalidateTaskRepository
  , gatewayResolutionMatchesBinding
  , startGitHubLeaseLoop
  , startTaskPublicationLoop
  , runTaskPublicationOnce
  , shutdownApp
  ) where

import Control.Concurrent (ThreadId, forkIO, killThread, myThreadId, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.STM (atomically, modifyTVar', readTVar, readTVarIO, registerDelay, retry, writeTVar)
import Control.Monad (forM_, unless, void, when)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (Value (..), eitherDecode, encode, object, withObject, (.:), (.:?), (.=))
import Data.Aeson.Types (Parser, parseEither)
import qualified Data.Aeson.Key as Key
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BL
import Data.Char (isControl, isSpace)
import Control.Exception (IOException, SomeAsyncException, SomeException, bracket, finally, fromException, mask, onException, throwIO, try)
import Data.IORef (atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.List (foldl')
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.SOP.BasicFunctors (I (..))
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock (UTCTime, getCurrentTime)
import Data.Time.Clock.POSIX (getPOSIXTime)
import HomeAgents.API.Middleware (bodyLimitGuard, hostGuard, withAdmissionSlot)
import HomeAgents.API.Attachment (attachmentHandler)
import HomeAgents.API.Common
import HomeAgents.API.Publication
import HomeAgents.API.Resume
import HomeAgents.API.Types
import HomeAgents.API.Workspace (fileResponse, saveResponse, withTaskRoot, withTaskWorkspaceLock, workspaceFailure)
import HomeAgents.Attachment (attachmentErrorCode, attachmentErrorStatus, attachmentErrorText, attachmentModelSupportsImages, attachmentStoreEnabled, deleteAttachments, loadAttachment, markTaskImages, storeUploads, taskHasImages, unmarkTaskImages)
import HomeAgents.Container (ContainerRequest (..), encodeContainerRequest)
import HomeAgents.GitHub (RepositoryCapability (..), RepositoryResolution (..), RepositoryUrl (..), parseRepositoryUrl, repositoryUrlText)
import HomeAgents.GitHub.Broker (BrokerRequest (..), BrokerResponse (..), sendBrokerRequest)
import HomeAgents.GitHub.Gateway (gatewayClonePullRequest, gatewayCloneRepository, gatewayInspectPullRequest, gatewayResolveRepository)
import HomeAgents.Container.Resume (ClaimPhase)
import HomeAgents.Persistence
import HomeAgents.PiSession
import HomeAgents.Repository
import HomeAgents.Runner
import HomeAgents.SafeDelete (deleteTreeAt)
import HomeAgents.StateMachine (TaskEvent (..))
import HomeAgents.Store
import HomeAgents.Types
import HomeAgents.Workspace
import System.Directory (canonicalizePath, doesDirectoryExist, listDirectory)
import Network.Wai (Application, Response, requestMethod, responseLBS)
import Network.HTTP.Types (Status, hContentType, methodGet, status200, status400, status405, status403, status404, status409, status413, status500, status501, status502, status503, statusCode, statusMessage)
import Servant
import System.FilePath ((</>), takeExtension, takeFileName)
import System.Posix.IO (OpenFileFlags (..), OpenMode (ReadOnly), closeFd, defaultFileFlags, openFd)
import System.Posix.Types (Fd)
import System.Posix.User (getEffectiveUserID)
import Text.Read (readMaybe)


apiApp :: AppEnv -> Application
apiApp env = hostGuard (envApiConfig env) (bodyLimitGuard (envLargeBodySlots env) (serve (Proxy @API) (apiServer env)))

apiServer :: AppEnv -> Server API
apiServer env =
  healthHandler
    :<|> startHandler env
    :<|> statusHandler env
    :<|> cancelHandler env
    :<|> resumeHandler env
    :<|> messageHandler env
    :<|> attachmentHandler env
    :<|> filesHandler env
    :<|> fileHandler env
    :<|> saveFileHandler env
    :<|> logsHandler env
    :<|> sessionsHandler env
    :<|> sessionHandler env

healthHandler :: Handler Health
healthHandler = pure (Health "ok")

withRepositorySlot :: AppEnv -> IO a -> IO (Maybe a)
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
    then pure Nothing
    else do
      let release = atomically $ writeTVar (envRepositorySlots env) True
      result <- restore action `onException` release
      release
      pure (Just result)

withEditableWorkspace :: AppEnv -> TaskId -> (Fd -> IO (Either (Status, Text, Text) a)) -> IO (Either (Status, Text, Text) a)
withEditableWorkspace = withEditableWorkspaceUnlocked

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
  BrokerFailure code _ -> Left (brokerFailureResult code)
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

deleteWorkspaceCheckout :: AppEnv -> FilePath -> IO ()
deleteWorkspaceCheckout env cwd = do
  let root = envWorkspaceRoot env
      name = takeFileName cwd
  opened <- try (openFd root ReadOnly defaultFileFlags {directory = True, nofollow = True, cloexec = True}) :: IO (Either IOException Fd)
  case opened of
    Left _ -> pure ()
    Right rootFd -> bracket (pure rootFd) closeFd $ \directoryFd -> do
      _ <- try (deleteTreeAt directoryFd (BS8.pack name)) :: IO (Either IOException (Either String ()))
      pure ()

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
                  Right (BrokerFailure code _) -> pure (Left (brokerFailureResult code))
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

startPrepared :: AppEnv -> StartTaskRequest -> [Attachment] -> ClientLabel -> UTCTime -> TaskId -> AttemptId -> IO (Either (Status, Text, Text) StartTaskResponse)
startPrepared env request attachments client now tid aid = mask $ \restore -> do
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
          Just _ -> do
            slotted <-
              withRepositorySlot env
                (prepareRepository
                  (apiRepositoryPolicy (envApiConfig env))
                  (envWorkspaceRoot env)
                  tid
                  (startRepository request))
            pure $ case slotted of
              Nothing -> Left (repositoryErrorStatus RepositoryBusy, repositoryErrorCode RepositoryBusy, repositoryErrorText RepositoryBusy)
              Just outcome -> legacyResult outcome
      access ->
        if isJust (startRepository request)
          then do
            slotted <-
              withRepositorySlot env
                (prepareGitHubTaskRepository env access tid (startRepository request) (startPullRequest request))
            pure $ case slotted of
              Nothing -> Left (status503, "repository_busy", "repository checkout queue is full")
              Just outcome -> outcome
          else prepareGitHubTaskRepository env access tid (startRepository request) (startPullRequest request)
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
          publicationHandledByTask =
            case (startPublicationMode request, apiGitHubAccess (envApiConfig env)) of
              (Just _, GitHubAccessDisabled) -> True
              _ -> False
      case (startPublicationMode request, rawReferenceBinding, repositoryBinding) of
        (Just _, _, Nothing)
          | not publicationHandledByTask -> do
              when (isJust (startRepository request)) $
                deleteWorkspaceCheckout env cwd
              pure (Left (status409, "task_publication_unavailable", "repository is not editable for automatic publication"))
        (Just mode, _, Just _) ->
          case apiGitHubAccess (envApiConfig env) of
            GitHubAccessBroker socketPath -> do
              let cleanupCheckout =
                    when (isJust (startRepository request)) $
                      deleteWorkspaceCheckout env cwd
              stored <- restore (sendBrokerRequest socketPath (BrokerSetPublicationIntent tid mode)) `onException` cleanupCheckout
              case stored of
                Left _ -> do
                  cleanupCheckout
                  pure (Left (status503, "github_broker_unavailable", "GitHub broker is unavailable"))
                Right (BrokerSuccess _) -> startWithBinding cwd repositoryBinding
                Right (BrokerFailure code _) -> do
                  cleanupCheckout
                  pure (Left (brokerFailureResult code))
            _ -> startWithBinding cwd repositoryBinding
        _ -> startWithBinding cwd repositoryBinding
  where
    startWithBinding cwd repositoryBinding = do
      owned <- newIORef False
      inserted <- newIORef False
      let cleanup =
            when (isJust (startRepository request)) $
              deleteWorkspaceCheckout env cwd
          failTask = do
            failedAt <- getCurrentTime
            let transition store = (, tid) <$> applyTaskEventForAttempt failedAt tid aid (Fail StartupError) store
            result <- applyStoreTransition env transition
            case result of
              Left (StorePersistenceError _) ->
                forM_ (envPersistence env) $ \persistence ->
                  void (deletePersistedTask persistence (envStore env) tid)
              Left _ -> pure () -- In-memory transition failures leave the store unchanged, as before.
              Right () -> pure ()
          repositoryField =
            case repositoryBinding of
              Just binding -> Just (taskBindingRepositoryUrl binding)
              Nothing -> startRepository request
          promptText =
            case (startPublicationMode request, apiGitHubAccess (envApiConfig env)) of
              (Just mode, GitHubAccessDisabled) ->
                let draftFlag = if mode == "create_draft_pr" then " --draft" else "" :: Text
                    guidance =
                      T.intercalate
                        "\n"
                        [ "Write a pull request title and body that explain the change:"
                        , "- `--title`: a concise, descriptive English title summarizing the change (an imperative or verb phrase is fine). Do not use a generic boilerplate title such as `home-agents: task <task-id>`."
                        , "- `--body`: Markdown with the same structure as this repository's existing pull requests (for example #104-#107):"
                        , "  - `## Why`: the problem or background this change addresses."
                        , "  - `## What`: bullet points for the main changes, including the verification and tests you ran and their results."
                        , "  - `## References`: `Closes #<N>` if there is a corresponding issue, otherwise `N/A` (you may also include the task ID for traceability)."
                        , "- Pass the multi-line body safely through the shell, for example by writing it to a temporary file and using `--body \"$(cat /tmp/pr-body.md)\"`."
                        ]
                 in startPrompt request
                      <> "\n\nAfter finishing the task, commit your changes, push a new branch, and create a pull request with `create-pr --repo OWNER/REPO --head BRANCH --base BASE --title TITLE --body BODY"
                      <> draftFlag
                      <> "`. Leave no untracked build artifacts such as node_modules or caches.\n\n"
                      <> guidance
              (Just _, _) ->
                startPrompt request
                  <> "\n\nAfter this task finishes successfully, the workspace changes will be automatically published as a draft pull request. Leave no untracked build artifacts such as node_modules or caches."
              _ -> startPrompt request
          spec =
            TaskSpec
              { taskPrompt = promptText
              , taskRepository = repositoryField
              , taskModel = startModel request
              , taskResources = startResources request
              , taskSessionFile = Nothing
              , taskAttachments = attachments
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
  when (isJust (startRepository request) && helperResumeConfigured (runnerConfig (envRunner env))) $
    throwApiError status409 "repository_checkout_unavailable" "repository checkout is not supported by this runner"
  when (isJust (startRepository request) && isJust (startResearchRepository request)) $
    throwApiError status400 "invalid_request" "repository and research_repository are mutually exclusive"
  when (isJust (startResearchRepository request)) $
    throwApiError status400 "research_repository_unavailable" "read-only research repositories are not supported yet"

  now <- liftIO getCurrentTime
  (tid, aid) <- liftIO (newIds env)
  when (not (null (startAttachments request)) && attachmentStoreEnabled (envAttachmentStore env) && not (attachmentModelSupportsImages (envAttachmentStore env) (startModel request))) $
    throwApiError status409 "attachments_model_unsupported" "the selected model does not support image input"
  preparedAttachments <- liftIO (storeUploads (envAttachmentStore env) tid aid (startAttachments request))
  case preparedAttachments of
    Left err -> throwApiError (attachmentErrorStatus err) (attachmentErrorCode err) (attachmentErrorText err)
    Right attachments -> do
      when (helperResumeConfigured (runnerConfig (envRunner env)) && not (nspawnStartPromptFits tid (startPrompt request) attachments)) $ do
        liftIO (deleteAttachments (envAttachmentStore env) tid aid attachments)
        throwApiError status400 "prompt_too_large" "prompt is too large for the nspawn helper"
      when (not (null attachments)) $ liftIO (markTaskImages (envAttachmentStore env) tid)
      result <-
        liftIO $
          (withCheckout env tid (startPrepared env request attachments client now tid aid))
            `onException` cleanupUnusedAttachments env tid aid attachments
      case result of
        Nothing -> do
          liftIO (cleanupUnusedAttachments env tid aid attachments)
          throwApiError status503 "unavailable" "server is shutting down"
        Just (Left (status, code, message)) -> do
          liftIO (cleanupUnusedAttachments env tid aid attachments)
          throwApiError status code message
        Just (Right response) -> pure response

filesHandler :: AppEnv -> Text -> Maybe Text -> Handler WorkspaceListing
filesHandler env rawTaskId rawPath = do
  tid <- parseTaskId rawTaskId
  result <- liftIO $ withEditableWorkspace env tid $ \root ->
    fmap (either (Left . workspaceFailure) (Right . WorkspaceListing)) (listWorkspaceFd root (fromMaybe "" rawPath))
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

statusHandler :: AppEnv -> Text -> Handler TaskStatus
statusHandler env rawTaskId = do
  tid <- parseTaskId rawTaskId
  result <- liftIO $ do
    store <- readTVarIO (envStore env)
    case getTask tid store of
      Left _ -> pure (Left (status404, "task_not_found", "task not found"))
      Right taskValue -> do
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

logsHandler :: AppEnv -> Text -> Maybe Text -> Maybe Int -> Handler LogsResponse
logsHandler env rawTaskId sinceText limit = do
  tid <- parseTaskId rawTaskId
  since <- parseLogCursor sinceText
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
      case boundedLogsResponse (fromMaybe 100 limit) since allEntries of
        Left () -> throwApiError status500 "response_too_large" "log response is too large"
        Right response -> pure response

sessionsHandler :: AppEnv -> Maybe Int -> Maybe Text -> Handler SessionsResponse
sessionsHandler env limit cursor = do
  let count = fromMaybe 50 limit
  when (count <= 0 || count > maxSessionLimit) $
    throwApiError status400 "invalid_request" "invalid session limit"
  cursorId <- parseSessionCursor cursor
  result <- liftIO $ atomically $ do
    store <- readTVar (envStore env)
    pure ((, unfinishedTaskCount store) <$> listSessionsPage count cursorId store)
  case result of
    Left (StoreTaskNotFound _) -> throwApiError status400 "invalid_cursor" "session cursor not found"
    Left _ -> throwApiError status500 "internal_error" "internal server error"
    Right ((tasks, nextCursor), unfinished) ->
      pure
        SessionsResponse
          { sessionItems = map taskSessionSummary tasks
          , sessionsNextCursor = fmap (TE.decodeUtf8 . BL.toStrict . encode) nextCursor
          , sessionsUnfinishedCount = unfinished
          }

sessionHandler :: AppEnv -> Text -> Handler SessionDetail
sessionHandler env rawSessionId = do
  tid <- parseSessionId rawSessionId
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

