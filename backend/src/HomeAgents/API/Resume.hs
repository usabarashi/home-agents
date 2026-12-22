{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

module HomeAgents.API.Resume
  ( resumeHandler
  , messageHandler
  , nspawnStartPromptFits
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


parseLatestOperationState :: String -> String -> Value -> Either (Status, Text, Text) (Maybe Text)
parseLatestOperationState fieldName label value =
  case parseEither parser value of
    Left _ -> Left (status502, "github_invalid_response", T.pack ("GitHub broker returned invalid " <> label))
    Right parsed -> Right parsed
  where
    parser = withObject "latest operation" $ \objectValue -> do
      maybeValue <- objectValue .: Key.fromString fieldName :: Parser (Maybe Value)
      case maybeValue of
        Nothing -> pure Nothing
        Just operationValue -> Just <$> withObject "operation" (\operation -> operation .: "state") operationValue

rejectActiveOperationsForTask :: AppEnv -> TaskId -> IO (Either (Status, Text, Text) ())
rejectActiveOperationsForTask env tid = case apiGitHubAccess (envApiConfig env) of
  GitHubAccessBroker socketPath -> do
    mergeResponse <- sendBrokerOrFailure socketPath (BrokerGetLatestMerge tid)
    updateResponse <- sendBrokerOrFailure socketPath (BrokerGetLatestPullRequestUpdate tid)
    pure $ do
      mergeValue <- case mergeResponse of
        Left err -> Left err
        Right response -> brokerSuccessValue response
      updateValue <- case updateResponse of
        Left err -> Left err
        Right response -> brokerSuccessValue response
      mergeStateValue <- parseLatestOperationState "merge" "merge state" mergeValue
      updateStateValue <- parseLatestOperationState "update" "update state" updateValue
      case mergeStateValue of
        Just stateText | stateText `elem` ["awaiting_approval", "approved", "executing", "outcome_unknown"] ->
          Left (status409, "merge_pending", "pending pull request merge must complete or be rejected before changing the task attempt")
        _ -> case updateStateValue of
          Just stateText | stateText `elem` ["preparing", "awaiting_approval", "approved", "executing", "outcome_unknown"] ->
            Left (status409, "update_pending", "pending pull request update must complete or be rejected before changing the task attempt")
          _ -> Right ()
  _ -> pure (Right ())
  where
    brokerSuccessValue response = case response of
      BrokerSuccess value -> Right value
      BrokerFailure code _ -> Left (brokerFailureResult code)

resumePromptText :: Text
resumePromptText = "Continue the previous task from where it stopped."

resumeHandler :: AppEnv -> Text -> Maybe Text -> Handler ResumeTaskResponse
resumeHandler env rawTaskId clientHeader = do
  tid <- parseTaskId rawTaskId
  client <- parseClientHeader clientHeader
  unless (runnerResumeSupported (runnerConfig (envRunner env))) $
    throwApiError status501 "resume_unavailable" "resume is not supported by this runner"
  now <- liftIO getCurrentTime
  aid <- liftIO (newAttemptId env)
  result <- liftIO $ withCheckout env tid (resumePrepared env tid aid client now resumePromptText Nothing [])
  case result of
    Nothing -> throwApiError status503 "unavailable" "server is shutting down"
    Just (Left (status, code, message)) -> throwApiError status code message
    Just (Right response) -> pure response

messageHandler :: AppEnv -> Text -> MessageTaskRequest -> Maybe Text -> Handler ResumeTaskResponse
messageHandler env rawTaskId request clientHeader = do
  tid <- parseTaskId rawTaskId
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
  existingModel <- liftIO $ do
    store <- readTVarIO (envStore env)
    pure $ case getTask tid store of
      Right task -> taskModel (taskSpec task)
      Left _ -> Nothing
  hasImages <- liftIO $ if null (messageAttachments request) then taskHasImages (envAttachmentStore env) tid else pure True
  let effectiveModel = case messageModel request of
        Just modelValue -> Just modelValue
        Nothing -> existingModel
  let modelCheckApplies =
        (not (null (messageAttachments request)) && attachmentStoreEnabled (envAttachmentStore env))
          || (null (messageAttachments request) && hasImages)
  when (modelCheckApplies && not (attachmentModelSupportsImages (envAttachmentStore env) effectiveModel)) $
    throwApiError status409 "attachments_model_unsupported" "the selected model does not support image input"
  preparedAttachments <- liftIO (storeUploads (envAttachmentStore env) tid aid (messageAttachments request))
  attachments <- case preparedAttachments of
    Left err -> throwApiError (attachmentErrorStatus err) (attachmentErrorCode err) (attachmentErrorText err)
    Right values -> pure values
  when (helperResumeConfigured (runnerConfig (envRunner env)) && not (nspawnPromptFits tid aid 1 prompt attachments)) $ do
    liftIO (deleteAttachments (envAttachmentStore env) tid aid attachments)
    throwApiError status400 "prompt_too_large" "prompt is too large for the nspawn helper"
  expectedAttempt <- liftIO $ do
    store <- readTVarIO (envStore env)
    pure $ case getTask tid store of
      Right task -> Just (attemptId (currentAttempt task))
      Left _ -> Nothing
  liftIO (envBeforeMessageLock env tid)
  result <- liftIO $ (withCheckout env tid $ withTaskWorkspaceLock env tid $ do
    stopResult <- stopActiveAttemptForMessage env tid expectedAttempt
    case stopResult of
      Left err -> pure (Left err)
      Right () -> resumePreparedUnlocked env tid aid client now prompt (messageModel request) attachments)
    `onException` cleanupUnusedAttachments env tid aid attachments
  case result of
    Nothing -> do
      liftIO (cleanupUnusedAttachments env tid aid attachments)
      throwApiError status503 "unavailable" "server is shutting down"
    Just (Left (status, code, message)) -> do
      liftIO (cleanupUnusedAttachments env tid aid attachments)
      throwApiError status code message
    Just (Right response) -> pure response

stopActiveAttemptForMessage :: AppEnv -> TaskId -> Maybe AttemptId -> IO (Either (Status, Text, Text) ())
stopActiveAttemptForMessage env tid expectedAttempt = do
  store <- readTVarIO (envStore env)
  case getTask tid store of
    Left (StoreTaskNotFound _) -> pure (Right ())
    Left _ -> pure (Left (status500, "internal_error", "internal server error"))
    Right task ->
      let current = currentAttempt task
          state = attemptState current
       in if expectedAttempt /= Nothing && Just (attemptId current) /= expectedAttempt
            then pure (Left (status409, "attempt_not_current", "attempt is no longer current"))
            else if isTerminal state
              then pure (Right ())
              else if state == Running
                then do
                  cancelResult <- cancelTask (envRunner env) tid
                  case cancelResult of
                    Left (RunnerTaskNotFound _) -> pure (Left (status404, "task_not_found", "task not found"))
                    Left (RunnerStoreFailure (StoreTaskNotFound _)) -> pure (Left (status404, "task_not_found", "task not found"))
                    Left (RunnerTaskNotCancellable _ _) -> recoverTerminal
                    Left (RunnerCancelConflict _ _) -> recoverTerminal
                    Left (RunnerAttemptMismatch _) -> pure (Left (status409, "attempt_not_current", "attempt is no longer current"))
                    Left _ -> pure (Left (status500, "internal_error", "internal server error"))
                    Right () -> waitForStopped 400
                else pure (Left (status409, "task_not_resumable", "task is not resumable"))
  where
    recoverTerminal = do
      store <- readTVarIO (envStore env)
      live <- runnerHasLiveTask (envRunner env) tid
      case getTask tid store of
        Left (StoreTaskNotFound _) -> pure (Left (status404, "task_not_found", "task not found"))
        Left _ -> pure (Left (status500, "internal_error", "internal server error"))
        Right task ->
          let current = currentAttempt task
           in if expectedAttempt /= Nothing && Just (attemptId current) /= expectedAttempt
                then pure (Left (status409, "attempt_not_current", "attempt is no longer current"))
                else if isTerminal (attemptState current)
                  then if live then waitForStopped 400 else pure (Right ())
                  else pure (Left (status409, "task_not_resumable", "task is not resumable"))

    waitForStopped remaining = do
      store <- readTVarIO (envStore env)
      live <- runnerHasLiveTask (envRunner env) tid
      case getTask tid store of
        Left (StoreTaskNotFound _) -> pure (Left (status404, "task_not_found", "task not found"))
        Left _ -> pure (Left (status500, "internal_error", "internal server error"))
        Right task ->
          let state = attemptState (currentAttempt task)
           in if isTerminal state && not live
                then pure (Right ())
                else if remaining <= 0
                  then pure (Left (status409, "task_not_resumable", "task did not stop in time"))
                  else threadDelay 50000 >> waitForStopped (remaining - 1)

resumePrepared :: AppEnv -> TaskId -> AttemptId -> ClientLabel -> UTCTime -> Text -> Maybe Text -> [Attachment] -> IO (Either (Status, Text, Text) ResumeTaskResponse)
resumePrepared env tid aid client now prompt model attachments =
  withTaskWorkspaceLock env tid (resumePreparedUnlocked env tid aid client now prompt model attachments)

resumePreparedUnlocked :: AppEnv -> TaskId -> AttemptId -> ClientLabel -> UTCTime -> Text -> Maybe Text -> [Attachment] -> IO (Either (Status, Text, Text) ResumeTaskResponse)
resumePreparedUnlocked env tid aid client now prompt model attachments = do
  operationCheck <- rejectActiveOperationsForTask env tid
  case operationCheck of
    Left err -> pure (Left err)
    Right () -> resumePreparedAfterOperationCheck env tid aid client now prompt model attachments

resumePreparedAfterOperationCheck :: AppEnv -> TaskId -> AttemptId -> ClientLabel -> UTCTime -> Text -> Maybe Text -> [Attachment] -> IO (Either (Status, Text, Text) ResumeTaskResponse)
resumePreparedAfterOperationCheck env tid aid client now prompt model attachments = do
  store <- readTVarIO (envStore env)
  captureCheck <- case getTask tid store of
    Right task -> ensurePublicationCaptureComplete env task
    Left _ -> pure (Right ())
  case captureCheck of
    Left err -> pure (Left err)
    Right () ->
      if helperResumeConfigured (runnerConfig (envRunner env)) && not (nspawnPromptFits tid aid 1 prompt attachments)
        then pure (Left (status400, "prompt_too_large", "prompt is too large for the nspawn helper"))
        else resumePreparedWithPrompt env tid aid client now prompt model attachments


resumePreparedWithPrompt :: AppEnv -> TaskId -> AttemptId -> ClientLabel -> UTCTime -> Text -> Maybe Text -> [Attachment] -> IO (Either (Status, Text, Text) ResumeTaskResponse)
resumePreparedWithPrompt env tid aid client now prompt model attachments = do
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
      historicalImages <- taskHasImages (envAttachmentStore env) tid
      let effectiveModel = case model of
            Just modelValue -> Just modelValue
            Nothing -> taskModel (taskSpec task)
      if historicalImages && not (attachmentModelSupportsImages (envAttachmentStore env) effectiveModel)
        then pure (Left (status409, "attachments_model_unsupported", "the selected model does not support image input"))
        else if not unprivileged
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
                (Just status, Just claim, Just start) -> resumeNspawnPrepared env task tid aid client now prompt status claim start attachments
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
                        appended <- restore (applyResumeTransition env now tid (attemptId current) aid prompt attachments) `onException` cleanup
                        case appended of
                          Left (StoreResumeNotTerminal _) -> pure (Left (status409, "task_not_resumable", "task is not resumable"))
                          Left (StoreResumeNotCurrent _ _) -> pure (Left (status409, "task_not_resumable", "task is not resumable"))
                          Left (StoreTaskNotFound _) -> pure (Left (status404, "task_not_found", "task not found"))
                          Left _ -> pure (Left (status500, "internal_error", "internal server error"))
                          Right () -> do
                            when (not (null attachments)) (restore (markTaskImages (envAttachmentStore env) tid) `onException` cleanup)
                            logged <- restore (appendRunnerLog (envRunner env) tid now RunnerStream ("client=" <> clientLabelText client <> " resume")) `onException` cleanup
                            case logged of
                              Left _ -> do
                                cleanup
                                pure (Left (status500, "internal_error", "internal server error"))
                              Right () -> do
                                restore (envBeforeLaunch env tid) `onException` cleanup
                                launched <- launchTask (envRunner env) tid aid cwd (followUpSpec task selectedSession prompt model attachments) `onException` cleanup
                                case launched of
                                  Right () -> do
                                    writeIORef owned True
                                    pure (Right (ResumeTaskResponse tid aid Queued))
                                  Left _ -> do
                                    cleanup
                                    pure (Left (status500, "internal_error", "internal server error"))

resumeNspawnPrepared :: AppEnv -> Task -> TaskId -> AttemptId -> ClientLabel -> UTCTime -> Text -> (TaskId -> IO (Either String (Maybe Integer))) -> (TaskId -> AttemptId -> Integer -> IO (Either String ClaimPhase)) -> (TaskId -> AttemptId -> Integer -> Text -> [Attachment] -> IO (Either String RunnerTarget)) -> [Attachment] -> IO (Either (Status, Text, Text) ResumeTaskResponse)
resumeNspawnPrepared env task tid aid client now prompt status claim start attachments = mask $ \restore -> do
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
      | not (nspawnPromptFits tid aid expected prompt attachments) ->
          pure (Left (status400, "prompt_too_large", "prompt is too large for the nspawn helper"))
      | otherwise -> do
      appended <- restore (applyResumeTransition env now tid (attemptId current) aid prompt attachments) `onException` cleanup
      case appended of
        Left (StoreResumeNotTerminal _) -> pure (Left (status409, "task_not_resumable", "task is not resumable"))
        Left (StoreResumeNotCurrent _ _) -> pure (Left (status409, "task_not_resumable", "task is not resumable"))
        Left (StoreTaskNotFound _) -> pure (Left (status404, "task_not_found", "task not found"))
        Left _ -> pure (Left (status500, "internal_error", "internal server error"))
        Right () -> do
          when (not (null attachments)) (restore (markTaskImages (envAttachmentStore env) tid) `onException` cleanup)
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
                  let (responseStatus, message) = helperError code
                  cleanup >> pure (Left (responseStatus, message, "resume status unavailable"))
                Right Nothing -> cleanup >> pure (Left (status409, "resume_not_stopped", "task has no verified stopped generation"))
                Right (Just observed) ->
                  if observed /= expected
                    then cleanup >> pure (Left (status409, "generation_mismatch", "resume generation changed"))
                    else if not (nspawnPromptFits tid aid observed prompt attachments)
                      then cleanup >> pure (Left (status400, "prompt_too_large", "prompt is too large for the nspawn helper"))
                      else do
                        claimed <- restore (claim tid aid observed) `onException` releaseSlot
                        case claimed of
                          Left code
                            | isDefiniteClaimCode code -> do
                                let (responseStatus, message) = helperError code
                                cleanup >> pure (Left (responseStatus, message, "resume claim rejected"))
                            | otherwise -> releaseSlot >> pure (Left (status409, "resume_claim_unknown", "resume claim outcome is unknown"))
                          Right _ -> do
                            started <- restore (start tid aid observed prompt attachments) `onException` releaseSlot
                            case started of
                              Left code
                                | code `elem` ["not_ready", "not_claimed", "generation_mismatch", "already_started", "resume_state_unreadable", "resume_deleted", "invalid_task_id", "session_missing", "session_ambiguous", "session_invalid", "attachment_storage_full", "attachment_copy_failed", "attachments_unavailable", "invalid_attachment"] -> do
                                    let (responseStatus, message) = helperError code
                                    cleanup >> pure (Left (responseStatus, message, "resume start rejected"))
                                | otherwise -> releaseSlot >> pure (Left (status409, "resume_launch_unknown", "resume launch outcome is unknown"))
                              Right target ->
                                adoptResumedTask
                                  env
                                  task
                                  tid
                                  aid
                                  prompt
                                  attachments
                                  releaseSlot
                                  cleanup
                                  (writeIORef slotOwned False)
                                  target

adoptResumedTask ::
  AppEnv ->
  Task ->
  TaskId ->
  AttemptId ->
  Text ->
  [Attachment] ->
  IO () ->
  IO () ->
  IO () ->
  RunnerTarget ->
  IO (Either (Status, Text, Text) ResumeTaskResponse)
adoptResumedTask env task tid aid prompt attachments releaseSlot cleanup markAdopted target = do
  adopted <-
    try
      ( adoptTaskReserved
          (envRunner env)
          tid
          aid
          (resumeWorkspace env task)
          ((taskSpec task) {taskPrompt = prompt, taskAttachments = attachments})
          target
      ) :: IO (Either SomeException (Either RunnerError ()))
  case adopted of
    Left exception ->
      case (fromException exception :: Maybe SomeAsyncException) of
        Just async -> releaseSlot >> throwIO async
        Nothing -> releaseSlot >> pure (Left (status409, "resume_launch_unknown", "resume adoption outcome is unknown"))
    Right (Right ()) -> do
      markAdopted
      pure (Right (ResumeTaskResponse tid aid Queued))
    Right (Left (RunnerAdoptionStopped _)) ->
      releaseSlot >> pure (Left (status409, "resume_launch_unknown", "resume adoption outcome is unknown"))
    Right (Left _) ->
      cleanup >> pure (Left (status500, "internal_error", "internal server error"))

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

nspawnStartPromptFits :: TaskId -> Text -> [Attachment] -> Bool
nspawnStartPromptFits tid prompt attachments =
  case encodeContainerRequest (StartContainer tid prompt attachments) of
    Left _ -> False
    Right value -> BL.length (encode value) <= 65536

nspawnPromptFits :: TaskId -> AttemptId -> Integer -> Text -> [Attachment] -> Bool
nspawnPromptFits tid aid generation prompt attachments =
    case encodeContainerRequest (StartResume tid aid generation prompt attachments) of
      Left _ -> False
      Right value -> BL.length (encode value) <= 65536


helperError :: String -> (Status, Text)
helperError code
  | not (null code) && length code <= 64 && all valid code = (status409, T.pack code)
  | otherwise = (status500, "internal_error")
  where
    valid c = (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c == '_' || c == '-'

followUpSpec :: Task -> FilePath -> Text -> Maybe Text -> [Attachment] -> TaskSpec
followUpSpec task sessionFile prompt model attachments =
  (taskSpec task)
    { taskPrompt = prompt
    , taskSessionFile = Just sessionFile
    , taskModel = maybe (taskModel (taskSpec task)) Just model
    , taskAttachments = attachments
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

applyResumeTransition :: AppEnv -> UTCTime -> TaskId -> AttemptId -> AttemptId -> Text -> [Attachment] -> IO (Either StoreError ())
applyResumeTransition env now tid predecessor aid prompt attachments =
  applyStoreTransition env $ \store ->
    (, tid) <$> resumeTaskExpectedPendingWithAttachments now tid predecessor prompt attachments aid store

failResumedAttemptBestEffort :: AppEnv -> TaskId -> AttemptId -> IO ()
failResumedAttemptBestEffort env tid aid =
  mask $ \_ -> go (5 :: Int)
  where
    go 0 = do
      now <- getCurrentTime
      void $ appendRunnerLog (envRunner env) tid now RunnerStream "pending resume cleanup deferred to startup reconciliation"
    go remaining = do
      result <- try (failResumedAttempt env tid aid) :: IO (Either IOException (Either StoreError ()))
      case result of
        Right (Right ()) -> pure ()
        Right (Left (StorePersistenceError _)) -> threadDelay 1000000 >> go (remaining - 1)
        Right (Left _) -> pure ()
        Left _ -> threadDelay 1000000 >> go (remaining - 1)
failResumedAttempt :: AppEnv -> TaskId -> AttemptId -> IO (Either StoreError ())
failResumedAttempt env tid aid = do
  now <- getCurrentTime
  applyStoreTransition env $ \store ->
    (, tid) <$> applyTaskEventForAttempt now tid aid (Fail StartupError) store

