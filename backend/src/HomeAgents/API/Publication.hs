{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.API.Publication
  ( revalidateTaskRepository
  , gatewayResolutionMatchesBinding
  , brokerFailureResult
  , brokerFailureStatus
  , sendBrokerOrFailure
  , runTaskPublicationOnce
  , startTaskPublicationLoop
  , startGitHubLeaseLoop
  ) where

import Control.Concurrent (ThreadId, forkIO, threadDelay)
import Control.Concurrent.STM (readTVarIO)
import Control.Monad (unless, void, when)
import Control.Monad.Except (ExceptT (..), runExceptT, throwError)
import Data.Aeson (Value (..), withObject, (.:))
import Data.Aeson.Types (Parser, parseEither)
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import HomeAgents.API.Types
import HomeAgents.API.Workspace (withTaskWorkspaceLock)
import HomeAgents.GitHub (RepositoryCapability (..), RepositoryResolution (..), RepositoryUrl (..), parseRepositoryUrl)
import HomeAgents.GitHub.Broker (BrokerRequest (..), BrokerResponse (..), sendBrokerRequest)
import HomeAgents.GitHub.Gateway (GitHubGatewayConfig, gatewayInspectPullRequest, gatewayResolveRepository)
import HomeAgents.Runner (cancelTask, runnerHasLiveTask)
import HomeAgents.Store (getTask, getTasks)
import HomeAgents.Types
import Network.HTTP.Types (Status, status400, status403, status404, status409, status500, status502, status503)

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
            Right (BrokerFailure code _) -> Left (brokerFailureResult code)
            Right (BrokerSuccess _) -> Right ()
        GitHubAccessGateway gatewayConfig ->
          runExceptT (revalidateWithGateway gatewayConfig binding)

revalidateWithGateway :: GitHubGatewayConfig -> TaskRepositoryBinding -> ExceptT (Status, Text, Text) IO ()
revalidateWithGateway gatewayConfig binding = do
  repositoryUrl <-
    case parseRepositoryUrl (taskBindingRepositoryUrl binding) of
      Left _ -> throwError (status400, "invalid_repository_url", "repository binding URL is invalid")
      Right url -> pure url
  resolution <-
    ExceptT $
      fmap
        (either (\code -> Left (brokerFailureStatus code, code, "GitHub gateway repository is no longer authorized")) Right)
        (gatewayResolveRepository gatewayConfig repositoryUrl)
  when (not (gatewayResolutionMatchesBinding binding resolution)) $
    throwError (status403, "repository_identity_changed", "repository binding no longer matches the gateway resolution")
  case taskBindingPullRequest binding of
    Nothing -> pure ()
    Just expectedPullRequest -> do
      inspected <-
        ExceptT $
          fmap
            (either (\code -> Left (brokerFailureStatus code, code, "GitHub pull request is no longer authorized")) Right)
            (gatewayInspectPullRequest gatewayConfig repositoryUrl (resolvedRepositoryId resolution) (taskPullRequestNumber expectedPullRequest))
      when (not (currentPullRequestMatches expectedPullRequest inspected)) $
        throwError (status403, "repository_identity_changed", "pull request binding no longer matches the gateway inspection")

currentPullRequestMatches :: TaskPullRequestBinding -> TaskPullRequestBinding -> Bool
currentPullRequestMatches expected current =
  taskPullRequestNumber current == taskPullRequestNumber expected
    && taskPullRequestId current == taskPullRequestId expected
    && taskPullRequestBaseRef current == taskPullRequestBaseRef expected
    && taskPullRequestHeadRepositoryId current == taskPullRequestHeadRepositoryId expected
    && taskPullRequestHeadRef current == taskPullRequestHeadRef expected

gatewayResolutionMatchesBinding :: TaskRepositoryBinding -> RepositoryResolution -> Bool
gatewayResolutionMatchesBinding binding resolution =
  resolvedRepositoryId resolution == taskBindingRepositoryId binding
    && resolvedRepositoryOwnerId resolution == taskBindingOwnerId binding
    && resolvedRepositoryOwnerLogin resolution == taskBindingOwnerLogin binding
    && resolvedRepositoryName resolution == taskBindingRepositoryName binding
    && resolvedRepositoryDefaultBranch resolution == taskBindingDefaultBranch binding
    && taskBindingCapability binding == TaskRepositoryReadOnly
    && case taskBindingPullRequest binding of
      Just _ -> resolvedReadOnlyCapabilityConsistent resolution
      Nothing ->
        resolvedRepositoryInstallationId resolution == taskBindingInstallationId binding
          && resolvedRepositoryCapability resolution == RepositoryReadOnly
          && resolvedReadOnlyCapabilityConsistent resolution

resolvedReadOnlyCapabilityConsistent :: RepositoryResolution -> Bool
resolvedReadOnlyCapabilityConsistent resolution =
  case resolvedRepositoryCapability resolution of
    RepositoryReadOnly -> isNothing (resolvedRepositoryInstallationId resolution)
    RepositoryEditable -> isJust (resolvedRepositoryInstallationId resolution)

brokerFailureResult :: Text -> (Status, Text, Text)
brokerFailureResult code =
  (brokerFailureStatus code, code, "GitHub broker request failed: " <> code)

brokerFailureStatus :: Text -> Status
brokerFailureStatus code = case code of
  "invalid_repository_url" -> status400
  "invalid_request" -> status400
  "repository_not_editable" -> status409
  "repository_checkout_unavailable" -> status409
  "repository_busy" -> status503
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
  "merge_method_conflict" -> status409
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
  "merge_rate_limited" -> status503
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
  "pull_request_head_changed" -> status409
  "pull_request_base_changed" -> status409
  "pull_request_not_open" -> status409
  "update_evidence_incomplete" -> status409
  "empty_update" -> status409
  "base_manifest_mismatch" -> status409
  "update_permission_denied" -> status403
  "update_outcome_unknown" -> status409
  "update_in_progress" -> status409
  "update_reconciliation_required" -> status409
  "update_reconciliation_conflict" -> status409
  "update_failed" -> status409
  "update_rate_limited" -> status503
  "upstream_unavailable" -> status503
  "reconciled_not_applied" -> status409
  "publication_unavailable" -> status409
  "publication_preparing" -> status409
  "snapshot_failed" -> status409
  "snapshot_storage_failed" -> status500
  "preparation_failed" -> status500
  "capture_interrupted" -> status503
  "publication_not_found" -> status404
  "binding_missing" -> status404
  "binding_in_progress" -> status409
  "repository_identity_mismatch" -> status403
  "base_manifest_repository_mismatch" -> status409
  "base_manifest_pull_request_mismatch" -> status409
  "workspace_exists" -> status409
  "github_repository_denied" -> status403
  "github_policy_error" -> status403
  "github_unavailable" -> status503
  "github_invalid_response" -> status502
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

parseLatestPublicationAttempt :: Value -> Parser (Maybe Text)
parseLatestPublicationAttempt = withObject "latest publication" $ \objectValue -> do
  maybePublication <- objectValue .: "publication" :: Parser (Maybe Value)
  case maybePublication of
    Nothing -> pure Nothing
    Just publication -> Just <$> withObject "publication" (\value -> value .: "attempt_id") publication

runTaskPublicationOnce :: AppEnv -> IO ()
runTaskPublicationOnce env = do
  store <- readTVarIO (envStore env)
  mapM_ (processTask env) (getTasks store)

processTask :: AppEnv -> Task -> IO ()
processTask env task =
  case (apiGitHubAccess (envApiConfig env), taskRepositoryBinding task) of
    (GitHubAccessBroker socketPath, Just binding)
      | taskBindingPublicationMode binding == Just "create_draft_pr"
          && attemptState (currentAttempt task) == Succeeded ->
          withTaskWorkspaceLock env (taskId task) $ do
            let tid = taskId task
            live <- runnerHasLiveTask (envRunner env) tid
            unless live (refreshAutomaticPublication env socketPath task)
    _ -> pure ()

refreshAutomaticPublication :: AppEnv -> FilePath -> Task -> IO ()
refreshAutomaticPublication env socketPath task = do
  let tid = taskId task
  currentStore <- readTVarIO (envStore env)
  case getTask tid currentStore of
    Right currentTask
      | attemptState (currentAttempt currentTask) == Succeeded ->
          advanceAutomaticPublication env socketPath tid (attemptId (currentAttempt currentTask))
    _ -> pure ()

advanceAutomaticPublication :: AppEnv -> FilePath -> TaskId -> AttemptId -> IO ()
advanceAutomaticPublication env socketPath tid fallbackAttempt = do
  latest <- sendBrokerRequest socketPath (BrokerGetLatestPublication tid)
  case latest of
    Right (BrokerSuccess value) ->
      case parseEither parseLatestPublicationAttempt value of
        Right Nothing -> advance fallbackAttempt
        Right (Just attemptText) ->
          case mkAttemptId attemptText of
            Right recordedAttempt -> advance recordedAttempt
            Left _ -> pure ()
        Left _ -> pure ()
    _ -> pure ()
  where
    advance attemptIdValue =
      void (sendBrokerRequest socketPath (BrokerAdvanceAutomaticPublication tid attemptIdValue))


startTaskPublicationLoop :: AppEnv -> IO ThreadId
startTaskPublicationLoop env = forkIO loop
  where
    loop = do
      runTaskPublicationOnce env
      threadDelay 1000000
      loop

startGitHubLeaseLoop :: AppEnv -> Int -> IO ThreadId
startGitHubLeaseLoop env seconds = forkIO loop
  where
    interval = max 1 seconds * 1000000
    loop = do
      threadDelay interval
      accepting <- readTVarIO (envAccepting env)
      unless (not accepting) $ do
        store <- readTVarIO (envStore env)
        mapM_ (checkTask env) (filter needsLeaseCheck (getTasks store))
        loop

needsLeaseCheck :: Task -> Bool
needsLeaseCheck taskValue =
  not (isTerminal (attemptState (currentAttempt taskValue)))
    && taskRepositoryBinding taskValue /= Nothing

checkTask :: AppEnv -> Task -> IO ()
checkTask env taskValue = do
  let selectedAttempt = attemptId (currentAttempt taskValue)
  revalidated <- revalidateTaskRepository env taskValue
  case revalidated of
    Left _ -> cancelIfAttemptCurrent env (taskId taskValue) selectedAttempt
    Right () -> pure ()

cancelIfAttemptCurrent :: AppEnv -> TaskId -> AttemptId -> IO ()
cancelIfAttemptCurrent env tid selectedAttempt = do
  currentStore <- readTVarIO (envStore env)
  case getTask tid currentStore of
    Right currentTask
      | attemptId (currentAttempt currentTask) == selectedAttempt ->
          void (cancelTask (envRunner env) tid)
    _ -> pure ()
