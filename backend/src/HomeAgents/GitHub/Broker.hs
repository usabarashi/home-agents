{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module HomeAgents.GitHub.Broker
  ( BrokerMode (..)
  , BrokerConfig (..)
  , BrokerActions (..)
  , RunningBroker (..)
  , BrokerRequest (..)
  , BrokerOperatorRequest (..)
  , BrokerResponse (..)
  , startGitHubBroker
  , stopGitHubBroker
  , sendBrokerRequest
  , sendOperatorRequest
  , handleBrokerRequest
  , handleOperatorRequest
  , bindingMatchesResolution
  ) where

import Control.Concurrent (ThreadId, forkFinally, forkIO, killThread, threadDelay)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, readMVar, takeMVar)
import Control.Concurrent.QSem (QSem, newQSem, signalQSem, waitQSem)
import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVarIO)
import Control.Exception (AsyncException, IOException, SomeAsyncException, SomeException, bracket, catch, evaluate, finally, fromException, mask_, onException, throwIO, try)
import Control.Monad (unless, void, when)
import Data.Aeson (FromJSON (..), ToJSON (..), Value, eitherDecodeStrict', encode, object, withObject, (.:), (.=))
import Data.Aeson.Types (Parser)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Bits ((.&.))
import Data.Char (isControl, isSpace)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime, defaultTimeLocale, formatTime)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Foreign.C.Types (CUInt)
import HomeAgents.GitHub
  ( RepositoryCapability (..)
  , RepositoryResolution (..)
  , RepositoryUrl
  , parseRepositoryUrl
  , repositoryUrlKey
  , repositoryUrlText
  , taskBranchName
  )
import HomeAgents.GitHub.BrokerStore
import HomeAgents.GitHub.Publication (preparationFailureCode)
import HomeAgents.Types (AttemptId, MergeExecutionResult (..), MergeReconciliationResult (..), PullRequestCiEvidence, PullRequestMergeTarget (..), PullRequestUpdateExecutionResult (..), PullRequestUpdateReconciliationResult, TaskId, TaskPullRequestBinding (..), attemptIdText, mkAttemptId, mkTaskId, taskIdText)
import Network.Socket
import qualified Network.Socket.ByteString as NSB
import System.Directory (removeFile)
import System.FilePath (takeDirectory)
import System.IO.Error (isDoesNotExistError, isResourceVanishedError)
import System.Posix.Files (FileStatus, fileMode, fileOwner, getFileStatus, getSymbolicLinkStatus, isSymbolicLink, setFileCreationMask, setFileMode, setOwnerAndGroup)
import System.Posix.Types (CGid, CUid)
import System.Posix.User (getEffectiveUserID)
import System.Timeout (timeout)

data BrokerMode = PublicReadOnlyMode | GatewayPublicationMode
  deriving stock (Eq, Show)

brokerHasOperatorSocket :: BrokerMode -> Bool
brokerHasOperatorSocket mode = mode /= PublicReadOnlyMode

data BrokerActions = BrokerActions
  { brokerResolveRepository :: TaskId -> RepositoryUrl -> IO (Either Text RepositoryResolution)
  , brokerResolvePullRequest :: TaskId -> RepositoryUrl -> Integer -> IO (Either Text (RepositoryResolution, TaskPullRequestBinding))
  , brokerPullRequestCi :: RepositoryBinding -> IO (Either Text PullRequestCiEvidence)
  , brokerVerifyMerge :: PullRequestMergeTarget -> IO (Either Text Text)
  , brokerExecuteMerge :: MergeOperationRecord -> IO (Either Text MergeExecutionResult)
  , brokerReconcileMerge :: MergeOperationRecord -> IO (Either Text MergeReconciliationResult)
  , brokerPreparePullRequestUpdate :: TaskId -> PullRequestUpdateRecord -> RepositoryBinding -> IO (Either Text (Text, Text, Text, Text))
  , brokerExecutePullRequestUpdate :: PullRequestUpdateRecord -> IO (Either Text PullRequestUpdateExecutionResult)
  , brokerReconcilePullRequestUpdate :: PullRequestUpdateRecord -> IO (Either Text PullRequestUpdateReconciliationResult)
  , brokerCheckoutRepository :: TaskId -> RepositoryBinding -> IO (Either Text ())
  , brokerListNewWorkspaceFiles :: TaskId -> IO (Either Text [Text])
  , brokerPreparePublication :: PublicationRecord -> IO (Either Text ())
  , brokerPrepareCommit :: PublicationRecord -> IO (Either Text ())
  , brokerRevalidateRepository :: RepositoryBinding -> IO (Either Text ())
  , brokerExecutePublication :: PublicationRecord -> IO (Either Text ())
  , brokerNow :: IO UTCTime
  }

data BrokerConfig = BrokerConfig
  { brokerStore :: BrokerStore
  , brokerRequestSocketPath :: FilePath
  , brokerOperatorSocketPath :: FilePath
  , brokerRequestAllowedUid :: CUInt
  , brokerOperatorAllowedUid :: CUInt
  , brokerRequestSocketOwner :: Maybe (CUid, CGid)
  , brokerOperatorSocketOwner :: Maybe (CUid, CGid)
  , brokerRequireProtectedDirectory :: Bool
  , brokerMaxConnections :: Int
  , brokerRequestTimeoutMicros :: Int
  , brokerUpdatePreparationTimeoutMicros :: Int
  , brokerMaxMessageBytes :: Int
  , brokerActions :: BrokerActions
  , brokerMode :: BrokerMode
  }

data RunningBroker = RunningBroker
  { brokerListenerThreads :: [ThreadId]
  , brokerWorkerThreads :: TVar (Map ThreadId ())
  , brokerSocketsToRemove :: [FilePath]
  , brokerPreparationWorker :: Maybe (ThreadId, MVar ())
  , brokerPublicationWorker :: Maybe (ThreadId, MVar ())
  , brokerMergeWorker :: Maybe (ThreadId, MVar ())
  , brokerUpdateWorker :: Maybe (ThreadId, MVar ())
  , brokerUpdatePreparationWorker :: Maybe (ThreadId, MVar ())
  , brokerStopAction :: IO ()
  }

data BrokerRequest
  = BrokerResolveRepository TaskId Text
  | BrokerResolvePullRequest TaskId Text Integer
  | BrokerGetPullRequestCi TaskId
  | BrokerRequestMerge TaskId AttemptId Text
  | BrokerGetMerge Text
  | BrokerGetLatestMerge TaskId
  | BrokerRequestPullRequestUpdate TaskId AttemptId
  | BrokerGetPullRequestUpdate Text
  | BrokerGetLatestPullRequestUpdate TaskId
  | BrokerGetBinding TaskId
  | BrokerRequestPublication TaskId AttemptId
  | BrokerSetPublicationIntent TaskId Text
  | BrokerRequestAutomaticPublication TaskId AttemptId
  | BrokerAdvanceAutomaticPublication TaskId AttemptId
  | BrokerAutoApprovePublication TaskId AttemptId Text
  | BrokerCheckoutRepository TaskId
  | BrokerRevalidateRepository TaskId
  | BrokerGetPublication Text
  | BrokerGetLatestPublication TaskId
  deriving stock (Eq, Show)

data BrokerOperatorRequest
  = OperatorInspectPublication Text
  | OperatorApprovePublication Text Text
  | OperatorRejectPublication Text
  | OperatorListPublications TaskId
  | OperatorIncludePublicationFiles Text [Text]
  | OperatorInspectMerge Text
  | OperatorApproveMerge Text Text
  | OperatorRejectMerge Text
  | OperatorListMerges TaskId
  | OperatorReconcileMerge Text
  | OperatorInspectPullRequestUpdate Text
  | OperatorApprovePullRequestUpdate Text Text
  | OperatorRejectPullRequestUpdate Text
  | OperatorListPullRequestUpdates TaskId
  | OperatorReconcilePullRequestUpdate Text
  deriving stock (Eq, Show)

data BrokerResponse = BrokerSuccess Value | BrokerFailure Text Text
  deriving stock (Eq, Show)

instance ToJSON BrokerResponse where
  toJSON response = case response of
    BrokerSuccess value -> object ["ok" .= True, "result" .= value]
    BrokerFailure code message -> object ["ok" .= False, "code" .= code, "message" .= message]

instance FromJSON BrokerResponse where
  parseJSON = withObject "BrokerResponse" $ \objectValue -> do
    ok <- objectValue .: "ok"
    if ok
      then BrokerSuccess <$> objectValue .: "result"
      else BrokerFailure <$> objectValue .: "code" <*> objectValue .: "message"

instance FromJSON BrokerRequest where
  parseJSON = withObject "BrokerRequest" $ \objectValue -> do
    operation <- objectValue .: "op" :: Parser Text
    case operation of
      "resolve_repository" -> do
        onlyKeys objectValue ["op", "task_id", "repository_url"]
        BrokerResolveRepository
          <$> (objectValue .: "task_id" >>= parseTaskIdField)
          <*> objectValue .: "repository_url"
      "resolve_pull_request" -> do
        onlyKeys objectValue ["op", "task_id", "repository_url", "pull_request_number"]
        BrokerResolvePullRequest
          <$> (objectValue .: "task_id" >>= parseTaskIdField)
          <*> objectValue .: "repository_url"
          <*> objectValue .: "pull_request_number"
      "get_pull_request_ci" -> do
        onlyKeys objectValue ["op", "task_id"]
        BrokerGetPullRequestCi <$> (objectValue .: "task_id" >>= parseTaskIdField)
      "request_merge" -> do
        onlyKeys objectValue ["op", "task_id", "attempt_id", "merge_method"]
        BrokerRequestMerge
          <$> (objectValue .: "task_id" >>= parseTaskIdField)
          <*> (objectValue .: "attempt_id" >>= parseAttemptIdField)
          <*> objectValue .: "merge_method"
      "get_merge" -> do
        onlyKeys objectValue ["op", "operation_id"]
        BrokerGetMerge <$> objectValue .: "operation_id"
      "get_latest_merge" -> do
        onlyKeys objectValue ["op", "task_id"]
        BrokerGetLatestMerge <$> (objectValue .: "task_id" >>= parseTaskIdField)
      "request_pull_request_update" -> do
        onlyKeys objectValue ["op", "task_id", "attempt_id"]
        BrokerRequestPullRequestUpdate
          <$> (objectValue .: "task_id" >>= parseTaskIdField)
          <*> (objectValue .: "attempt_id" >>= parseAttemptIdField)
      "get_pull_request_update" -> do
        onlyKeys objectValue ["op", "operation_id"]
        BrokerGetPullRequestUpdate <$> objectValue .: "operation_id"
      "get_latest_pull_request_update" -> do
        onlyKeys objectValue ["op", "task_id"]
        BrokerGetLatestPullRequestUpdate <$> (objectValue .: "task_id" >>= parseTaskIdField)
      "get_binding" -> do
        onlyKeys objectValue ["op", "task_id"]
        BrokerGetBinding <$> (objectValue .: "task_id" >>= parseTaskIdField)
      "request_publication" -> do
        onlyKeys objectValue ["op", "task_id", "attempt_id"]
        BrokerRequestPublication
          <$> (objectValue .: "task_id" >>= parseTaskIdField)
          <*> (objectValue .: "attempt_id" >>= parseAttemptIdField)
      "set_publication_intent" -> do
        onlyKeys objectValue ["op", "task_id", "mode"]
        BrokerSetPublicationIntent
          <$> (objectValue .: "task_id" >>= parseTaskIdField)
          <*> objectValue .: "mode"
      "request_automatic_publication" -> do
        onlyKeys objectValue ["op", "task_id", "attempt_id"]
        BrokerRequestAutomaticPublication
          <$> (objectValue .: "task_id" >>= parseTaskIdField)
          <*> (objectValue .: "attempt_id" >>= parseAttemptIdField)
      "advance_automatic_publication" -> do
        onlyKeys objectValue ["op", "task_id", "attempt_id"]
        BrokerAdvanceAutomaticPublication
          <$> (objectValue .: "task_id" >>= parseTaskIdField)
          <*> (objectValue .: "attempt_id" >>= parseAttemptIdField)
      "auto_approve_publication" -> do
        onlyKeys objectValue ["op", "task_id", "attempt_id", "operation_id"]
        BrokerAutoApprovePublication
          <$> (objectValue .: "task_id" >>= parseTaskIdField)
          <*> (objectValue .: "attempt_id" >>= parseAttemptIdField)
          <*> objectValue .: "operation_id"
      "checkout_repository" -> do
        onlyKeys objectValue ["op", "task_id"]
        BrokerCheckoutRepository <$> (objectValue .: "task_id" >>= parseTaskIdField)
      "revalidate_repository" -> do
        onlyKeys objectValue ["op", "task_id"]
        BrokerRevalidateRepository <$> (objectValue .: "task_id" >>= parseTaskIdField)
      "get_publication" -> do
        onlyKeys objectValue ["op", "operation_id"]
        BrokerGetPublication <$> objectValue .: "operation_id"
      "get_latest_publication" -> do
        onlyKeys objectValue ["op", "task_id"]
        BrokerGetLatestPublication <$> (objectValue .: "task_id" >>= parseTaskIdField)
      _ -> fail "unknown broker request operation"

instance ToJSON BrokerRequest where
  toJSON request = case request of
    BrokerResolveRepository tid url ->
      object ["op" .= ("resolve_repository" :: Text), "task_id" .= taskIdText tid, "repository_url" .= url]
    BrokerResolvePullRequest tid url number ->
      object
        [ "op" .= ("resolve_pull_request" :: Text)
        , "task_id" .= taskIdText tid
        , "repository_url" .= url
        , "pull_request_number" .= number
        ]
    BrokerGetPullRequestCi tid ->
      object ["op" .= ("get_pull_request_ci" :: Text), "task_id" .= taskIdText tid]
    BrokerRequestMerge tid aid mergeMethod ->
      object
        [ "op" .= ("request_merge" :: Text)
        , "task_id" .= taskIdText tid
        , "attempt_id" .= attemptIdText aid
        , "merge_method" .= mergeMethod
        ]
    BrokerGetMerge operationId ->
      object ["op" .= ("get_merge" :: Text), "operation_id" .= operationId]
    BrokerGetLatestMerge tid ->
      object ["op" .= ("get_latest_merge" :: Text), "task_id" .= taskIdText tid]
    BrokerRequestPullRequestUpdate tid aid ->
      object
        [ "op" .= ("request_pull_request_update" :: Text)
        , "task_id" .= taskIdText tid
        , "attempt_id" .= attemptIdText aid
        ]
    BrokerGetPullRequestUpdate operationId ->
      object ["op" .= ("get_pull_request_update" :: Text), "operation_id" .= operationId]
    BrokerGetLatestPullRequestUpdate tid ->
      object ["op" .= ("get_latest_pull_request_update" :: Text), "task_id" .= taskIdText tid]
    BrokerGetBinding tid ->
      object ["op" .= ("get_binding" :: Text), "task_id" .= taskIdText tid]
    BrokerRequestPublication tid aid ->
      object ["op" .= ("request_publication" :: Text), "task_id" .= taskIdText tid, "attempt_id" .= attemptIdText aid]
    BrokerSetPublicationIntent tid mode ->
      object ["op" .= ("set_publication_intent" :: Text), "task_id" .= taskIdText tid, "mode" .= mode]
    BrokerRequestAutomaticPublication tid aid ->
      object ["op" .= ("request_automatic_publication" :: Text), "task_id" .= taskIdText tid, "attempt_id" .= attemptIdText aid]
    BrokerAdvanceAutomaticPublication tid aid ->
      object ["op" .= ("advance_automatic_publication" :: Text), "task_id" .= taskIdText tid, "attempt_id" .= attemptIdText aid]
    BrokerAutoApprovePublication tid aid operationId ->
      object ["op" .= ("auto_approve_publication" :: Text), "task_id" .= taskIdText tid, "attempt_id" .= attemptIdText aid, "operation_id" .= operationId]
    BrokerCheckoutRepository tid ->
      object ["op" .= ("checkout_repository" :: Text), "task_id" .= taskIdText tid]
    BrokerRevalidateRepository tid ->
      object ["op" .= ("revalidate_repository" :: Text), "task_id" .= taskIdText tid]
    BrokerGetPublication operationId ->
      object ["op" .= ("get_publication" :: Text), "operation_id" .= operationId]
    BrokerGetLatestPublication tid ->
      object ["op" .= ("get_latest_publication" :: Text), "task_id" .= taskIdText tid]

instance ToJSON BrokerOperatorRequest where
  toJSON request = case request of
    OperatorInspectPublication operationId ->
      object ["op" .= ("inspect_publication" :: Text), "operation_id" .= operationId]
    OperatorApprovePublication operationId digest ->
      object ["op" .= ("approve_publication" :: Text), "operation_id" .= operationId, "snapshot_digest" .= digest]
    OperatorRejectPublication operationId ->
      object ["op" .= ("reject_publication" :: Text), "operation_id" .= operationId]
    OperatorListPublications tid ->
      object ["op" .= ("list_publications" :: Text), "task_id" .= taskIdText tid]
    OperatorIncludePublicationFiles operationId paths ->
      object ["op" .= ("include_publication_files" :: Text), "operation_id" .= operationId, "paths" .= paths]
    OperatorInspectMerge operationId ->
      object ["op" .= ("inspect_merge" :: Text), "operation_id" .= operationId]
    OperatorApproveMerge operationId digest ->
      object ["op" .= ("approve_merge" :: Text), "operation_id" .= operationId, "payload_digest" .= digest]
    OperatorRejectMerge operationId ->
      object ["op" .= ("reject_merge" :: Text), "operation_id" .= operationId]
    OperatorListMerges tid ->
      object ["op" .= ("list_merges" :: Text), "task_id" .= taskIdText tid]
    OperatorReconcileMerge operationId ->
      object ["op" .= ("reconcile_merge" :: Text), "operation_id" .= operationId]
    OperatorInspectPullRequestUpdate operationId ->
      object ["op" .= ("inspect_update" :: Text), "operation_id" .= operationId]
    OperatorApprovePullRequestUpdate operationId digest ->
      object ["op" .= ("approve_update" :: Text), "operation_id" .= operationId, "payload_digest" .= digest]
    OperatorRejectPullRequestUpdate operationId ->
      object ["op" .= ("reject_update" :: Text), "operation_id" .= operationId]
    OperatorListPullRequestUpdates tid ->
      object ["op" .= ("list_updates" :: Text), "task_id" .= taskIdText tid]
    OperatorReconcilePullRequestUpdate operationId ->
      object ["op" .= ("reconcile_update" :: Text), "operation_id" .= operationId]

instance FromJSON BrokerOperatorRequest where
  parseJSON = withObject "BrokerOperatorRequest" $ \objectValue -> do
    operation <- objectValue .: "op" :: Parser Text
    case operation of
      "inspect_publication" -> do
        onlyKeys objectValue ["op", "operation_id"]
        OperatorInspectPublication <$> objectValue .: "operation_id"
      "approve_publication" -> do
        onlyKeys objectValue ["op", "operation_id", "snapshot_digest"]
        OperatorApprovePublication
          <$> objectValue .: "operation_id"
          <*> objectValue .: "snapshot_digest"
      "reject_publication" -> do
        onlyKeys objectValue ["op", "operation_id"]
        OperatorRejectPublication <$> objectValue .: "operation_id"
      "list_publications" -> do
        onlyKeys objectValue ["op", "task_id"]
        OperatorListPublications <$> (objectValue .: "task_id" >>= parseTaskIdField)
      "include_publication_files" -> do
        onlyKeys objectValue ["op", "operation_id", "paths"]
        OperatorIncludePublicationFiles
          <$> objectValue .: "operation_id"
          <*> objectValue .: "paths"
      "inspect_merge" -> do
        onlyKeys objectValue ["op", "operation_id"]
        OperatorInspectMerge <$> objectValue .: "operation_id"
      "approve_merge" -> do
        onlyKeys objectValue ["op", "operation_id", "payload_digest"]
        OperatorApproveMerge
          <$> objectValue .: "operation_id"
          <*> objectValue .: "payload_digest"
      "reject_merge" -> do
        onlyKeys objectValue ["op", "operation_id"]
        OperatorRejectMerge <$> objectValue .: "operation_id"
      "list_merges" -> do
        onlyKeys objectValue ["op", "task_id"]
        OperatorListMerges <$> (objectValue .: "task_id" >>= parseTaskIdField)
      "reconcile_merge" -> do
        onlyKeys objectValue ["op", "operation_id"]
        OperatorReconcileMerge <$> objectValue .: "operation_id"
      "inspect_update" -> do
        onlyKeys objectValue ["op", "operation_id"]
        OperatorInspectPullRequestUpdate <$> objectValue .: "operation_id"
      "approve_update" -> do
        onlyKeys objectValue ["op", "operation_id", "payload_digest"]
        OperatorApprovePullRequestUpdate
          <$> objectValue .: "operation_id"
          <*> objectValue .: "payload_digest"
      "reject_update" -> do
        onlyKeys objectValue ["op", "operation_id"]
        OperatorRejectPullRequestUpdate <$> objectValue .: "operation_id"
      "list_updates" -> do
        onlyKeys objectValue ["op", "task_id"]
        OperatorListPullRequestUpdates <$> (objectValue .: "task_id" >>= parseTaskIdField)
      "reconcile_update" -> do
        onlyKeys objectValue ["op", "operation_id"]
        OperatorReconcilePullRequestUpdate <$> objectValue .: "operation_id"
      _ -> fail "unknown operator request operation"

onlyKeys :: KM.KeyMap Value -> [Key.Key] -> Parser ()
onlyKeys objectValue allowed =
  unless (all (`elem` allowed) (KM.keys objectValue)) $
    fail "unknown field"

parseTaskIdField :: Text -> Parser TaskId
parseTaskIdField raw =
  case mkTaskId raw of
    Left _ -> fail "invalid task_id"
    Right tid -> pure tid

parseAttemptIdField :: Text -> Parser AttemptId
parseAttemptIdField raw =
  case mkAttemptId raw of
    Left _ -> fail "invalid attempt_id"
    Right aid -> pure aid

handleBrokerRequest :: BrokerConfig -> BrokerRequest -> IO BrokerResponse
handleBrokerRequest config request = case request of
  BrokerResolveRepository tid rawUrl ->
    case parseRepositoryUrl rawUrl of
      Left err -> pure (failure "invalid_repository_url" (T.pack (show err)))
      Right parsed -> do
        resolved <- brokerResolveRepository (brokerActions config) tid parsed
        case resolved of
          Left code -> pure (failure code "repository resolution failed")
          Right resolution ->
            case bindingFromResolution tid parsed resolution of
              Left (code, message) -> pure (failure code message)
              Right binding -> do
                now <- brokerNow (brokerActions config)
                let stored = binding {bindingCreatedAt = now, bindingUpdatedAt = now}
                result <- upsertBinding (brokerStore config) stored
                pure $ case result of
                  Left err -> storeFailure err
                  Right () -> success (object ["binding" .= bindingValue stored])
  BrokerResolvePullRequest tid rawUrl pullRequestNumber ->
    case parseRepositoryUrl rawUrl of
      Left err -> pure (failure "invalid_repository_url" (T.pack (show err)))
      Right parsed -> do
        resolved <- brokerResolvePullRequest (brokerActions config) tid parsed pullRequestNumber
        case resolved of
          Left code -> pure (failure code "pull request resolution failed")
          Right (resolution, pullRequest) ->
            case bindingFromResolutionWithPullRequest tid parsed resolution pullRequest of
              Left (code, message) -> pure (failure code message)
              Right binding -> do
                now <- brokerNow (brokerActions config)
                let stored = binding {bindingCreatedAt = now, bindingUpdatedAt = now}
                result <- upsertBinding (brokerStore config) stored
                pure $ case result of
                  Left err -> storeFailure err
                  Right () -> success (object ["binding" .= bindingValue stored])
  BrokerGetPullRequestCi tid -> do
    bindingResult <- getBinding (brokerStore config) tid
    case bindingResult of
      Left err -> pure (storeFailure err)
      Right Nothing -> pure (storeFailure (BrokerBindingMissing tid))
      Right (Just binding) ->
        case bindingPullRequest binding of
          Nothing -> pure (failure "pull_request_unavailable" "task is not bound to a pull request")
          Just _ -> do
            checked <- brokerPullRequestCi (brokerActions config) binding
            pure $ case checked of
              Left code -> failure code "pull request CI inspection failed"
              Right evidence -> success (toJSON evidence)
  BrokerRequestMerge tid aid requestedMergeMethod ->
    if brokerMode config == PublicReadOnlyMode
      then pure (failure "pull_request_merge_unavailable" "pull request merge is disabled in public read-only mode")
      else
        if requestedMergeMethod /= "merge" && requestedMergeMethod /= "squash" && requestedMergeMethod /= "rebase"
          then pure (failure "invalid_merge_method" "merge_method must be merge, squash, or rebase")
          else do
            bindingResult <- getBinding (brokerStore config) tid
            case bindingResult of
              Left err -> pure (storeFailure err)
              Right Nothing -> pure (storeFailure (BrokerBindingMissing tid))
              Right (Just binding) ->
                case bindingPullRequest binding of
                  Nothing -> pure (failure "pull_request_unavailable" "task is not bound to a pull request")
                  Just pullRequest -> do
                    latestResult <- getLatestMergeForTask (brokerStore config) tid
                    case latestResult of
                      Left err -> pure (storeFailure err)
                      Right (Just existing)
                        | mergeState existing `elem` [MergeAwaitingApproval, MergeApproved, MergeExecuting, MergeOutcomeUnknown] ->
                            if mergeMethod existing == requestedMergeMethod
                              then pure (success (mergeValue existing))
                              else pure (failure "merge_method_conflict" "an active merge operation uses a different merge method")
                      _ -> do
                        let target =
                              PullRequestMergeTarget
                                { mergeTargetRepositoryId = bindingRepositoryId binding
                                , mergeTargetPullRequestNumber = taskPullRequestNumber pullRequest
                                , mergeTargetPullRequestId = taskPullRequestId pullRequest
                                , mergeTargetHeadRepositoryId = taskPullRequestHeadRepositoryId pullRequest
                                , mergeTargetHeadSha = taskPullRequestHeadSha pullRequest
                                , mergeTargetBaseRef = taskPullRequestBaseRef pullRequest
                                , mergeTargetBaseSha = taskPullRequestBaseSha pullRequest
                                , mergeTargetMethod = requestedMergeMethod
                                }
                        verified <- brokerVerifyMerge (brokerActions config) target
                        case verified of
                          Left code -> pure (failure code "pull request merge verification failed")
                          Right policyDigest -> do
                            now <- brokerNow (brokerActions config)
                            let candidate =
                                  MergeOperationRecord
                                    { mergeOperationId = ""
                                    , mergeTaskId = tid
                                    , mergeAttemptId = aid
                                    , mergeRevision = 0
                                    , mergeRepositoryId = bindingRepositoryId binding
                                    , mergePullRequestNumber = taskPullRequestNumber pullRequest
                                    , mergePullRequestId = taskPullRequestId pullRequest
                                    , mergeHeadRepositoryId = taskPullRequestHeadRepositoryId pullRequest
                                    , mergeHeadSha = taskPullRequestHeadSha pullRequest
                                    , mergeBaseRef = taskPullRequestBaseRef pullRequest
                                    , mergeBaseSha = taskPullRequestBaseSha pullRequest
                                    , mergeMethod = requestedMergeMethod
                                    , mergePolicyDigest = policyDigest
                                    , mergePayloadDigest = ""
                                    , mergeState = MergeAwaitingApproval
                                    , mergeCommitSha = Nothing
                                    , mergeOperatorUid = Nothing
                                    , mergeRequestedAt = now
                                    , mergeApprovedAt = Nothing
                                    , mergeRejectedAt = Nothing
                                    , mergeConsumedAt = Nothing
                                    , mergeExpiresAt = Nothing
                                    , mergeErrorCode = Nothing
                                    }
                            stored <- requestMergeOperation (brokerStore config) now candidate
                            pure $ case stored of
                              Left err -> storeFailure err
                              Right (record, _) -> success (mergeValue record)
  BrokerGetMerge operationId -> do
    result <- getMergeOperation (brokerStore config) operationId
    pure $ case result of
      Left err -> storeFailure err
      Right Nothing -> failure "merge_not_found" "merge operation not found"
      Right (Just record) -> success (mergeValue record)
  BrokerGetLatestMerge tid -> do
    result <- getLatestMergeForTask (brokerStore config) tid
    pure $ case result of
      Left err -> storeFailure err
      Right Nothing -> success (object ["merge" .= (Nothing :: Maybe Value)])
      Right (Just record) -> success (object ["merge" .= mergeValue record])
  BrokerRequestPullRequestUpdate tid aid ->
    if brokerMode config == PublicReadOnlyMode
      then pure (failure "pull_request_update_unavailable" "pull request update is disabled in public read-only mode")
      else do
        bindingResult <- getBinding (brokerStore config) tid
        case bindingResult of
          Left err -> pure (storeFailure err)
          Right Nothing -> pure (storeFailure (BrokerBindingMissing tid))
          Right (Just binding) ->
            case bindingPullRequest binding of
              Nothing -> pure (failure "pull_request_unavailable" "task is not bound to a pull request")
              Just pullRequest -> do
                now <- brokerNow (brokerActions config)
                let candidate =
                      PullRequestUpdateRecord
                        { pruOperationId = ""
                        , pruTaskId = tid
                        , pruAttemptId = aid
                        , pruRevision = 0
                        , pruRepositoryId = bindingRepositoryId binding
                        , pruInstallationId = maybe 0 id (bindingInstallationId binding)
                        , pruPullRequestNumber = taskPullRequestNumber pullRequest
                        , pruPullRequestId = taskPullRequestId pullRequest
                        , pruHeadRepositoryId = taskPullRequestHeadRepositoryId pullRequest
                        , pruHeadRef = taskPullRequestHeadRef pullRequest
                        , pruExpectedHeadSha = taskPullRequestHeadSha pullRequest
                        , pruBaseRef = taskPullRequestBaseRef pullRequest
                        , pruBaseSha = taskPullRequestBaseSha pullRequest
                        , pruSnapshotDigest = ""
                        , pruTreeSha = ""
                        , pruDeltaDigest = ""
                        , pruCommitMessage = ""
                        , pruPayloadDigest = ""
                        , pruPolicyDigest = ""
                        , pruState = UpdatePreparing
                        , pruNewCommitSha = Nothing
                        , pruOperatorUid = Nothing
                        , pruRequestedAt = now
                        , pruApprovedAt = Nothing
                        , pruRejectedAt = Nothing
                        , pruConsumedAt = Nothing
                        , pruExpiresAt = Nothing
                        , pruErrorCode = Nothing
                        }
                stored <- requestPullRequestUpdateOperation (brokerStore config) now candidate
                pure $ case stored of
                  Left err -> storeFailure err
                  Right (record, _) -> success (updateValue record)
  BrokerGetPullRequestUpdate operationId -> do
    result <- getPullRequestUpdate (brokerStore config) operationId
    pure $ case result of
      Left err -> storeFailure err
      Right Nothing -> failure "update_not_found" "pull request update not found"
      Right (Just record) -> success (updateValue record)
  BrokerGetLatestPullRequestUpdate tid -> do
    result <- getLatestPullRequestUpdate (brokerStore config) tid
    pure $ case result of
      Left err -> storeFailure err
      Right Nothing -> success (object ["update" .= (Nothing :: Maybe Value)])
      Right (Just record) -> success (object ["update" .= updateValue record])
  BrokerGetBinding tid -> do
    result <- getBinding (brokerStore config) tid
    pure $ case result of
      Left err -> storeFailure err
      Right value -> success (maybe (object ["binding" .= (Nothing :: Maybe Value)]) bindingValue value)
  BrokerRequestPublication tid aid ->
    if brokerMode config == PublicReadOnlyMode
      then pure (failure "repository_not_editable" "publication is disabled in public read-only mode")
      else do
    now <- brokerNow (brokerActions config)
    let branchFor taskIdValue revision =
          taskBranchName taskIdValue <> "/" <> T.pack (show revision)
    result <- requestPublicationWithStatusBranch (brokerStore config) now tid aid branchFor
    case result of
      Left err -> pure (storeFailure err)
      Right (record, created)
        | publicationState record == PublicationSnapshotPending && created -> do
            prepared <-
              brokerPreparePublication (brokerActions config) record
                `onException` failPreparation config record "capture_interrupted"
            case prepared of
              Left code -> do
                failPreparation config record code
                pure (failure (preparationFailureCode code) "publication snapshot preparation failed")
              Right () -> do
                refreshed <- getPublication (brokerStore config) (publicationOperationId record)
                pure (either storeFailure (success . publicationValue) refreshed)
        | otherwise -> pure (success (publicationValue record))
  BrokerSetPublicationIntent tid mode -> do
    if mode /= "create_draft_pr"
      then pure (failure "invalid_request" "unsupported publication mode")
      else if brokerMode config /= GatewayPublicationMode
      then pure (failure "task_publication_unavailable" "automatic publication requires gateway-publication mode")
      else do
        bindingResult <- getBinding (brokerStore config) tid
        case bindingResult of
          Left err -> pure (storeFailure err)
          Right Nothing -> pure (storeFailure (BrokerBindingMissing tid))
          Right (Just binding)
            | bindingCapability binding /= RepositoryEditable || isJust (bindingPullRequest binding) ->
                pure (failure "repository_not_editable" "repository is not editable for automatic publication")
            | otherwise -> do
                now <- brokerNow (brokerActions config)
                stored <- setPublicationIntent (brokerStore config) now tid mode
                pure $ case stored of
                  Left err -> storeFailure err
                  Right () -> success (object ["task_id" .= taskIdText tid, "mode" .= mode])
  BrokerRequestAutomaticPublication tid aid -> do
    allowed <- automaticPublicationAllowed config tid
    case allowed of
      Left code -> pure (failure code "automatic publication intent is not enabled for this task")
      Right () -> startAutomaticPublication config tid aid
  BrokerAdvanceAutomaticPublication tid aid -> do
    allowed <- automaticPublicationAllowed config tid
    case allowed of
      Left code -> pure (failure code "automatic publication intent is not enabled for this task")
      Right () -> do
        latest <- getPublicationByTask (brokerStore config) tid
        case latest of
          Left err -> pure (storeFailure err)
          Right Nothing -> startAutomaticPublication config tid aid
          Right (Just record)
            | publicationState record == PublicationSnapshotReady && publicationAttemptId record /= aid ->
                pure (failure "publication_attempt_mismatch" "publication snapshot belongs to a different attempt")
            | publicationState record == PublicationSnapshotReady -> do
                now <- brokerNow (brokerActions config)
                approved <- autoApprovePublication (brokerStore config) now (publicationOperationId record) aid
                pure $ either storeFailure (success . publicationValue) approved
            | otherwise -> pure (success (publicationValue record))
  BrokerAutoApprovePublication tid aid operationId -> do
    allowed <- automaticPublicationAllowed config tid
    case allowed of
      Left code -> pure (failure code "automatic publication intent is not enabled for this task")
      Right () -> do
        existing <- getPublication (brokerStore config) operationId
        case existing of
          Left err -> pure (storeFailure err)
          Right record
            | publicationTaskId record /= tid -> pure (failure "publication_not_found" "publication does not belong to task")
            | publicationAttemptId record /= aid -> pure (failure "publication_attempt_mismatch" "publication snapshot belongs to a different attempt")
            | otherwise -> do
                now <- brokerNow (brokerActions config)
                result <- autoApprovePublication (brokerStore config) now operationId aid
                pure $ either storeFailure (success . publicationValue) result
  BrokerCheckoutRepository tid -> do
    bindingResult <- getBinding (brokerStore config) tid
    case bindingResult of
      Left err -> pure (storeFailure err)
      Right Nothing -> pure (storeFailure (BrokerBindingMissing tid))
      Right (Just binding) -> do
        if brokerMode config == PublicReadOnlyMode && bindingCapability binding == RepositoryEditable
          then pure (failure "repository_not_editable" "editable repository access is disabled in public read-only mode")
          else do
            checked <- brokerCheckoutRepository (brokerActions config) tid binding
            pure $ case checked of
              Left code -> failure code "repository checkout failed"
              Right () -> success (object ["task_id" .= taskIdText tid, "checked_out" .= True])
  BrokerRevalidateRepository tid -> do
    bindingResult <- getBinding (brokerStore config) tid
    case bindingResult of
      Left err -> pure (storeFailure err)
      Right Nothing -> pure (storeFailure (BrokerBindingMissing tid))
      Right (Just binding) -> do
        if brokerMode config == PublicReadOnlyMode && bindingCapability binding == RepositoryEditable
          then pure (failure "repository_identity_changed" "editable binding is disabled in public read-only mode")
          else do
            checked <- brokerRevalidateRepository (brokerActions config) binding
            case checked of
              Left code -> pure (failure code "repository is no longer authorized")
              Right () -> revalidatePullRequestIdentity config binding
  BrokerGetPublication operationId -> do
    result <- getPublication (brokerStore config) operationId
    pure $ either storeFailure (success . publicationValue) result
  BrokerGetLatestPublication tid -> do
    result <- getPublicationByTask (brokerStore config) tid
    pure $ case result of
      Left err -> storeFailure err
      Right Nothing -> success (object ["publication" .= (Nothing :: Maybe Value)])
      Right (Just record) -> success (object ["publication" .= publicationValue record])

revalidatePullRequestIdentity :: BrokerConfig -> RepositoryBinding -> IO BrokerResponse
revalidatePullRequestIdentity config binding = case bindingPullRequest binding of
  Nothing -> pure (success (object ["task_id" .= taskIdText (bindingTaskId binding), "valid" .= True]))
  Just pullRequest ->
    case parseRepositoryUrl (bindingRepositoryUrl binding) of
      Left _ -> pure (failure "repository_identity_changed" "repository binding URL is invalid")
      Right parsed -> do
        resolved <- brokerResolvePullRequest (brokerActions config) (bindingTaskId binding) parsed (taskPullRequestNumber pullRequest)
        pure $ case resolved of
          Left code -> failure code "pull request revalidation failed"
          Right (resolution, currentPullRequest)
            | bindingMatchesResolution binding resolution && pullRequestIdentityMatches pullRequest currentPullRequest ->
                success (object ["task_id" .= taskIdText (bindingTaskId binding), "valid" .= True])
            | otherwise -> failure "repository_identity_changed" "pull request binding no longer matches"

pullRequestIdentityMatches :: TaskPullRequestBinding -> TaskPullRequestBinding -> Bool
pullRequestIdentityMatches expected current =
  taskPullRequestNumber current == taskPullRequestNumber expected
    && taskPullRequestId current == taskPullRequestId expected
    && taskPullRequestBaseRef current == taskPullRequestBaseRef expected
    && taskPullRequestHeadRepositoryId current == taskPullRequestHeadRepositoryId expected
    && taskPullRequestHeadRef current == taskPullRequestHeadRef expected

handleOperatorRequest :: BrokerConfig -> Integer -> BrokerOperatorRequest -> IO BrokerResponse
handleOperatorRequest config operatorUid request
  | brokerMode config == PublicReadOnlyMode = pure (failure "publication_unavailable" "publication is disabled in public read-only mode")
  | otherwise = case request of
  OperatorReconcileMerge operationId -> do
    existing <- getMergeOperation (brokerStore config) operationId
    case existing of
      Left err -> pure (storeFailure err)
      Right Nothing -> pure (failure "merge_not_found" "merge operation not found")
      Right (Just record)
        | mergeState record /= MergeOutcomeUnknown && mergeState record /= MergeExecuting ->
            pure (storeFailure (BrokerMergeInvalidState record))
        | otherwise -> do
            reconciled <- brokerReconcileMerge (brokerActions config) record
            case reconciled of
              Left code -> pure (failure code "merge reconciliation failed")
              Right result -> do
                now <- brokerNow (brokerActions config)
                updated <- reconcileMergeOperation (brokerStore config) now operationId result
                pure $ either storeFailure (success . mergeValue) updated
  OperatorInspectPullRequestUpdate operationId -> do
    result <- getPullRequestUpdate (brokerStore config) operationId
    pure $ case result of
      Left err -> storeFailure err
      Right Nothing -> failure "update_not_found" "pull request update not found"
      Right (Just record) -> success (updateValue record)
  OperatorApprovePullRequestUpdate operationId expectedDigest -> do
    now <- brokerNow (brokerActions config)
    result <- approvePullRequestUpdate (brokerStore config) now operationId operatorUid expectedDigest
    pure $ either storeFailure (success . updateValue) result
  OperatorRejectPullRequestUpdate operationId -> do
    now <- brokerNow (brokerActions config)
    result <- rejectPullRequestUpdate (brokerStore config) now operationId operatorUid
    pure $ either storeFailure (success . updateValue) result
  OperatorListPullRequestUpdates tid -> do
    result <- listPullRequestUpdatesForTask (brokerStore config) tid
    pure $ case result of
      Left err -> storeFailure err
      Right records -> success (object ["updates" .= map updateValue records])
  OperatorReconcilePullRequestUpdate operationId -> do
    existing <- getPullRequestUpdate (brokerStore config) operationId
    case existing of
      Left err -> pure (storeFailure err)
      Right Nothing -> pure (failure "update_not_found" "pull request update not found")
      Right (Just record)
        | pruState record /= UpdateOutcomeUnknown && pruState record /= UpdateExecuting ->
            pure (storeFailure (BrokerUpdateInvalidState record))
        | otherwise -> do
            reconciled <- brokerReconcilePullRequestUpdate (brokerActions config) record
            case reconciled of
              Left code -> pure (failure code "pull request update reconciliation failed")
              Right result -> do
                now <- brokerNow (brokerActions config)
                updated <- reconcilePullRequestUpdate (brokerStore config) now operationId result
                pure $ either storeFailure (success . updateValue) updated
  OperatorInspectMerge operationId -> do
    result <- getMergeOperation (brokerStore config) operationId
    pure $ case result of
      Left err -> storeFailure err
      Right Nothing -> failure "merge_not_found" "merge operation not found"
      Right (Just record) -> success (mergeValue record)
  OperatorApproveMerge operationId expectedDigest -> do
    now <- brokerNow (brokerActions config)
    result <- approveMergeOperation (brokerStore config) now operationId operatorUid expectedDigest
    pure $ case result of
      Left err -> storeFailure err
      Right approved -> success (mergeValue approved)
  OperatorRejectMerge operationId -> do
    now <- brokerNow (brokerActions config)
    result <- rejectMergeOperation (brokerStore config) now operationId operatorUid
    pure $ either storeFailure (success . mergeValue) result
  OperatorListMerges tid -> do
    result <- listMergesForTask (brokerStore config) tid
    pure $ case result of
      Left err -> storeFailure err
      Right records -> success (object ["merges" .= map mergeValue records])
  OperatorInspectPublication operationId -> do
    result <- getPublication (brokerStore config) operationId
    pure $ either storeFailure (success . publicationValue) result
  OperatorApprovePublication operationId expectedDigest -> do
    existing <- getPublication (brokerStore config) operationId
    case existing of
      Left err -> pure (storeFailure err)
      Right record
        | publicationState record /= PublicationSnapshotReady ->
            pure (storeFailure (BrokerInvalidState record PublicationSnapshotReady))
        | publicationApprovalDigest record /= expectedDigest ->
            pure (failure "approval_snapshot_mismatch" "approved publication digest does not match")
        | otherwise -> do
            now <- brokerNow (brokerActions config)
            result <- approvePublication (brokerStore config) now operationId operatorUid expectedDigest
            case result of
              Left err -> pure (storeFailure err)
              Right approved ->
                if brokerMode config == GatewayPublicationMode
                  then pure (success (publicationValue approved))
                  else do
                    executed <- brokerExecutePublication (brokerActions config) approved
                    case executed of
                      Left code -> pure (failure code "publication execution failed")
                      Right () -> do
                        refreshed <- getPublication (brokerStore config) operationId
                        pure (either storeFailure (success . publicationValue) refreshed)
  OperatorRejectPublication operationId -> do
    now <- brokerNow (brokerActions config)
    result <- rejectPublication (brokerStore config) now operationId operatorUid
    pure $ either storeFailure (success . publicationValue) result
  OperatorListPublications tid -> do
    result <- listPublicationsForTask (brokerStore config) tid
    pure $ case result of
      Left err -> storeFailure err
      Right records -> success (object ["publications" .= map publicationValue records])
  OperatorIncludePublicationFiles operationId paths -> do
    now <- brokerNow (brokerActions config)
    if null paths || any (\path -> T.null path || T.any (\c -> c == '\NUL' || c == '\n' || c == '\r') path || T.isPrefixOf "/" path || ".." `elem` T.splitOn "/" path || ".git" `elem` map T.toLower (T.splitOn "/" path)) paths
      then pure (failure "invalid_request" "inclusion manifest paths are invalid")
      else do
        existing <- getPublication (brokerStore config) operationId
        case existing of
          Left err -> pure (storeFailure err)
          Right record
            | publicationState record `elem` [PublicationSnapshotPending, PublicationCommitPending] ->
                pure (failure "publication_preparing" "publication preparation is in progress")
            | publicationState record /= PublicationSnapshotReady ->
                pure (storeFailure (BrokerInvalidState record PublicationSnapshotReady))
            | otherwise -> do
                reset <- resetPublicationSnapshot (brokerStore config) now operationId paths
                case reset of
                  Left err -> pure (storeFailure err)
                  Right resetRecord -> do
                    prepared <-
                      brokerPreparePublication (brokerActions config) resetRecord
                        `onException` failPreparation config resetRecord "capture_interrupted"
                    case prepared of
                      Left code -> do
                        failPreparation config resetRecord code
                        pure (failure (preparationFailureCode code) "publication snapshot preparation failed")
                      Right () -> do
                        refreshed <- getPublication (brokerStore config) operationId
                        pure (either storeFailure (success . publicationValue) refreshed)

bindingFromResolutionWithPullRequest ::
  TaskId ->
  RepositoryUrl ->
  RepositoryResolution ->
  TaskPullRequestBinding ->
  Either (Text, Text) RepositoryBinding
bindingFromResolutionWithPullRequest tid parsed resolution pullRequest =
  case bindingFromResolution tid parsed readOnlyResolution of
    Left err -> Left err
    Right binding -> Right binding {bindingPullRequest = Just pullRequest}
  where
    readOnlyResolution =
      resolution
        { resolvedRepositoryCapability = RepositoryReadOnly
        , resolvedRepositoryInstallationId = Nothing
        }

bindingMatchesResolution :: RepositoryBinding -> RepositoryResolution -> Bool
bindingMatchesResolution binding resolution =
  resolvedRepositoryId resolution == bindingRepositoryId binding
    && resolvedRepositoryOwnerId resolution == bindingOwnerId binding
    && resolvedRepositoryOwnerLogin resolution == bindingOwnerLogin binding
    && resolvedRepositoryName resolution == bindingRepositoryName binding
    && resolvedRepositoryDefaultBranch resolution == bindingDefaultBranch binding
    && capabilityMatches
  where
    capabilityMatches =
      case bindingPullRequest binding of
        Just _ ->
          bindingCapability binding == RepositoryReadOnly
            && resolvedCapabilityConsistent
        Nothing ->
          case bindingCapability binding of
            RepositoryEditable ->
              resolvedRepositoryCapability resolution == RepositoryEditable
                && resolvedRepositoryInstallationId resolution == bindingInstallationId binding
            RepositoryReadOnly -> resolvedCapabilityConsistent
    resolvedCapabilityConsistent =
      case resolvedRepositoryCapability resolution of
        RepositoryReadOnly -> isNothing (resolvedRepositoryInstallationId resolution)
        RepositoryEditable -> isJust (resolvedRepositoryInstallationId resolution)

bindingFromResolution ::
  TaskId ->
  RepositoryUrl ->
  RepositoryResolution ->
  Either (Text, Text) RepositoryBinding
bindingFromResolution tid parsed resolution
  | repositoryUrlKey parsed /= (T.toLower (resolvedRepositoryOwnerLogin resolution), T.toLower (resolvedRepositoryName resolution)) =
      Left ("repository_identity_mismatch", "resolved repository identity does not match the requested URL")
  | resolvedRepositoryId resolution <= 0 || resolvedRepositoryOwnerId resolution <= 0 =
      Left ("repository_identity_mismatch", "resolved repository identity is invalid")
  | capability == RepositoryEditable && not (isJust installation) =
      Left ("repository_identity_mismatch", "editable repository requires an installation")
  | capability == RepositoryReadOnly && not (isNothing installation) =
      Left ("repository_identity_mismatch", "read-only repository must not have an installation")
  | not (validBaseBranch (resolvedRepositoryDefaultBranch resolution)) =
      Left ("invalid_default_branch", "resolved default branch is invalid")
  | otherwise =
      Right
        RepositoryBinding
          { bindingTaskId = tid
          , bindingRepositoryUrl = repositoryUrlText parsed
          , bindingRepositoryId = resolvedRepositoryId resolution
          , bindingOwnerId = resolvedRepositoryOwnerId resolution
          , bindingOwnerLogin = resolvedRepositoryOwnerLogin resolution
          , bindingRepositoryName = resolvedRepositoryName resolution
          , bindingInstallationId = installation
          , bindingCapability = capability
          , bindingDefaultBranch = resolvedRepositoryDefaultBranch resolution
          , bindingPullRequest = Nothing
          , bindingCreatedAt = epochPlaceholder
          , bindingUpdatedAt = epochPlaceholder
          }
  where
    capability = resolvedRepositoryCapability resolution
    installation = resolvedRepositoryInstallationId resolution
    epochPlaceholder = UTCTime (fromGregorian 1970 1 1) 0

validBaseBranch :: Text -> Bool
validBaseBranch branch =
  not (T.null branch)
    && T.length branch <= 255
    && branch /= "."
    && branch /= ".."
    && not (T.isPrefixOf "-" branch)
    && not (".." `T.isInfixOf` branch)
    && not (T.any (\c -> isSpace c || isControl c) branch)

success :: Value -> BrokerResponse
success = BrokerSuccess

failure :: Text -> Text -> BrokerResponse
failure = BrokerFailure

storeFailure :: BrokerStoreError -> BrokerResponse
storeFailure err = case err of
  BrokerBindingMissing _ -> failure "binding_missing" (brokerStoreErrorText err)
  BrokerRepositoryNotEditable _ -> failure "repository_not_editable" (brokerStoreErrorText err)
  BrokerBindingInProgress _ -> failure "binding_in_progress" (brokerStoreErrorText err)
  BrokerPublicationNotFound _ -> failure "publication_not_found" (brokerStoreErrorText err)
  BrokerPublicationExists _ -> failure "publication_exists" (brokerStoreErrorText err)
  BrokerInvalidState _ _ -> failure "invalid_state" (brokerStoreErrorText err)
  BrokerApprovalExpired _ -> failure "approval_expired" (brokerStoreErrorText err)
  BrokerInvalidSnapshot _ -> failure "invalid_snapshot" (brokerStoreErrorText err)
  BrokerInvalidApproval _ -> failure "invalid_approval" (brokerStoreErrorText err)
  BrokerMergeNotFound _ -> failure "merge_not_found" (brokerStoreErrorText err)
  BrokerMergeInvalidState _ -> failure "merge_invalid_state" (brokerStoreErrorText err)
  BrokerMergeMethodConflict _ -> failure "merge_method_conflict" (brokerStoreErrorText err)
  BrokerUpdateNotFound _ -> failure "update_not_found" (brokerStoreErrorText err)
  BrokerUpdateInvalidState _ -> failure "update_invalid_state" (brokerStoreErrorText err)
  BrokerStoreOpenError _ -> failure "broker_unavailable" "broker database is unavailable"
  BrokerStoreQueryError _ -> failure "broker_unavailable" "broker database operation failed"
  BrokerStoreDecodeError _ -> failure "broker_unavailable" "broker metadata is invalid"

automaticPublicationAllowed :: BrokerConfig -> TaskId -> IO (Either Text ())
automaticPublicationAllowed config tid
  | brokerMode config /= GatewayPublicationMode = pure (Left "task_publication_unavailable")
  | otherwise = do
      bindingResult <- getBinding (brokerStore config) tid
      intentResult <- getPublicationIntent (brokerStore config) tid
      now <- brokerNow (brokerActions config)
      pure $ case (bindingResult, intentResult) of
        (Right (Just binding), Right (Just intent))
          | intentMode intent == "create_draft_pr"
              && now < intentExpiresAt intent
              && bindingRepositoryId binding == intentRepositoryId intent
              && bindingInstallationId binding == Just (intentInstallationId intent)
              && bindingCapability binding == RepositoryEditable
              && isNothing (bindingPullRequest binding) -> Right ()
        _ -> Left "task_publication_unavailable"

startAutomaticPublication :: BrokerConfig -> TaskId -> AttemptId -> IO BrokerResponse
startAutomaticPublication config tid aid = do
  allowed <- automaticPublicationAllowed config tid
  case allowed of
    Left code -> pure (failure code "automatic publication intent is not enabled for this task")
    Right () -> do
      existing <- getPublicationByTask (brokerStore config) tid
      case existing of
        Left err -> pure (storeFailure err)
        Right (Just record) -> pure (success (publicationValue record))
        Right Nothing -> do
          now <- brokerNow (brokerActions config)
          let branchFor taskIdValue revision = taskBranchName taskIdValue <> "/" <> T.pack (show revision)
          result <- requestAutomaticPublicationWithStatusBranch (brokerStore config) now tid aid branchFor
          case result of
            Left err -> pure (storeFailure err)
            Right (record, created)
              | publicationState record == PublicationSnapshotPending && created -> do
                  discovered <- brokerListNewWorkspaceFiles (brokerActions config) tid
                  case discovered of
                    Left code -> do
                      failPreparation config record code
                      pure (failure (preparationFailureCode code) "automatic publication inclusion discovery failed")
                    Right newFiles -> do
                      updated <- setPublicationInclusionManifestBeforePrepare (brokerStore config) (publicationOperationId record) newFiles
                      case updated of
                        Left err -> do
                          failPreparation config record "preparation_failed"
                          pure (storeFailure err)
                        Right manifestRecord -> do
                          prepared <-
                            brokerPreparePublication (brokerActions config) manifestRecord
                              `onException` failPreparation config manifestRecord "capture_interrupted"
                          case prepared of
                            Left code -> do
                              failPreparation config manifestRecord code
                              pure (failure (preparationFailureCode code) "publication snapshot preparation failed")
                            Right () -> do
                              refreshed <- getPublication (brokerStore config) (publicationOperationId manifestRecord)
                              pure (either storeFailure (success . publicationValue) refreshed)
              | otherwise -> pure (success (publicationValue record))

failPreparation :: BrokerConfig -> PublicationRecord -> Text -> IO ()
failPreparation config record code = do
  now <- brokerNow (brokerActions config)
  _ <-
    markPublicationPreparationFailed
      (brokerStore config)
      now
      (publicationOperationId record)
      (publicationPreparationGeneration record)
      (preparationFailureCode code)
  pure ()

workerBaseDelayMicros :: Int
workerBaseDelayMicros = 100000

workerMaxDelayMicros :: Int
workerMaxDelayMicros = 1000000

nextWorkerDelay :: Int -> Int
nextWorkerDelay delay = min workerMaxDelayMicros (max workerBaseDelayMicros (delay * 2))

publicationWorker :: BrokerConfig -> IO ()
publicationWorker config = loop workerBaseDelayMicros
  where
    loop delay = do
      result <- listAllPublications (brokerStore config)
      nextDelay <- case result of
        Left _ -> pure (nextWorkerDelay delay)
        Right records -> do
          let pending = [record | record <- records, publicationState record == PublicationApproved]
          outcomes <- mapM executeOne pending
          pure $ if null pending then nextWorkerDelay delay else if and outcomes then workerBaseDelayMicros else nextWorkerDelay delay
      threadDelay nextDelay
      loop nextDelay

    executeOne record = do
      now <- brokerNow (brokerActions config)
      case publicationExpiresAt record of
        Just expiresAt | now >= expiresAt -> do
          expired <- expireApprovedPublication (brokerStore config) now (publicationOperationId record)
          pure (either (const False) (const True) expired)
        _ -> do
          outcome <-
            try (brokerExecutePublication (brokerActions config) record) :: IO (Either SomeException (Either Text ()))
          case outcome of
            Left exception ->
              case fromException exception :: Maybe SomeAsyncException of
                Just _ -> throwIO exception
                Nothing -> do
                  failed <- markPublicationFailed (brokerStore config) now (publicationOperationId record) "execution_failed"
                  pure (either (const False) (const True) failed)
            Right (Right ()) -> pure True
            Right (Left code) -> do
              resolved <-
                if code == "approval_expired"
                  then expireApprovedPublication (brokerStore config) now (publicationOperationId record)
                  else markApprovedPublicationFailed (brokerStore config) now (publicationOperationId record) (publicationFailureReason code)
              pure (either (const False) (const True) resolved)

publicationFailureReason :: Text -> Text
publicationFailureReason code
  | T.null code = "execution_failed"
  | T.length code > 128 = "execution_failed"
  | T.any (\c -> c < ' ' || c == '\DEL') code = "execution_failed"
  | otherwise = code

mergeWorker :: BrokerConfig -> IO ()
mergeWorker config = loop workerBaseDelayMicros
  where
    loop delay = do
      result <- listAllMergeOperations (brokerStore config)
      let pending = case result of
            Right records -> [record | record <- records, mergeState record == MergeApproved]
            Left _ -> []
      mapM_ executeOne pending
      let nextDelay = case result of
            Right _ | not (null pending) -> workerBaseDelayMicros
            _ -> nextWorkerDelay delay
      threadDelay nextDelay
      loop nextDelay

    executeOne record = do
      now <- brokerNow (brokerActions config)
      begun <- beginMergeExecution (brokerStore config) now (mergeOperationId record)
      case begun of
        Left _ -> pure ()
        Right active -> do
          outcome <-
            try (brokerExecuteMerge (brokerActions config) active) :: IO (Either SomeException (Either Text MergeExecutionResult))
          case outcome of
            Left exception ->
              case fromException exception :: Maybe SomeAsyncException of
                Just _ -> throwIO exception
                Nothing -> do
                  now' <- brokerNow (brokerActions config)
                  _ <- markMergeOutcomeUnknown (brokerStore config) now' (mergeOperationId active)
                  pure ()
            Right (Right (MergeExecutionMerged mergeCommitShaValue)) -> do
              now' <- brokerNow (brokerActions config)
              _ <- completeMergeOperation (brokerStore config) now' (mergeOperationId active) mergeCommitShaValue
              pure ()
            Right (Right MergeExecutionOutcomeUnknown) -> do
              now' <- brokerNow (brokerActions config)
              _ <- markMergeOutcomeUnknown (brokerStore config) now' (mergeOperationId active)
              pure ()
            Right (Right (MergeExecutionDenied code)) -> do
              now' <- brokerNow (brokerActions config)
              _ <- markMergeFailed (brokerStore config) now' (mergeOperationId active) code
              pure ()
            Right (Left code) -> do
              now' <- brokerNow (brokerActions config)
              _ <- markMergeFailed (brokerStore config) now' (mergeOperationId active) code
              pure ()

updateWorker :: BrokerConfig -> IO ()
updateWorker config = loop workerBaseDelayMicros
  where
    loop delay = do
      result <- listAllPullRequestUpdates (brokerStore config)
      let pending = case result of
            Right records -> [record | record <- records, pruState record == UpdateApproved]
            Left _ -> []
      mapM_ executeOne pending
      let nextDelay = case result of
            Right _ | not (null pending) -> workerBaseDelayMicros
            _ -> nextWorkerDelay delay
      threadDelay nextDelay
      loop nextDelay

    executeOne record = do
      now <- brokerNow (brokerActions config)
      begun <- beginPullRequestUpdateExecution (brokerStore config) now (pruOperationId record)
      case begun of
        Left _ -> pure ()
        Right active -> do
          bindingResult <- getBinding (brokerStore config) (pruTaskId active)
          let failBinding code = do
                now' <- brokerNow (brokerActions config)
                _ <- markPullRequestUpdateFailed (brokerStore config) now' (pruOperationId active) code
                pure ()
          case bindingResult of
            Left _ -> failBinding "binding_unavailable"
            Right Nothing -> failBinding "pull_request_changed"
            Right (Just binding)
              | not (bindingMatchesUpdate active binding) -> failBinding "pull_request_changed"
              | otherwise -> executeActive active
    executeActive active = do
          outcome <-
            try (brokerExecutePullRequestUpdate (brokerActions config) active) :: IO (Either SomeException (Either Text PullRequestUpdateExecutionResult))
          case outcome of
            Left exception ->
              case fromException exception :: Maybe SomeAsyncException of
                Just _ -> throwIO exception
                Nothing -> do
                  now' <- brokerNow (brokerActions config)
                  _ <- markPullRequestUpdateOutcomeUnknown (brokerStore config) now' (pruOperationId active)
                  pure ()
            Right (Right (PullRequestUpdateCompleted sha)) -> do
              now' <- brokerNow (brokerActions config)
              _ <- completePullRequestUpdate (brokerStore config) now' (pruOperationId active) sha
              pure ()
            Right (Right PullRequestUpdateOutcomeUnknown) -> do
              now' <- brokerNow (brokerActions config)
              _ <- markPullRequestUpdateOutcomeUnknown (brokerStore config) now' (pruOperationId active)
              pure ()
            Right (Right (PullRequestUpdateDenied code)) -> do
              now' <- brokerNow (brokerActions config)
              _ <- markPullRequestUpdateFailed (brokerStore config) now' (pruOperationId active) code
              pure ()
            Right (Left code) -> do
              now' <- brokerNow (brokerActions config)
              _ <- markPullRequestUpdateFailed (brokerStore config) now' (pruOperationId active) code
              pure ()

updatePreparationWorker :: BrokerConfig -> IO ()
updatePreparationWorker config = loop workerBaseDelayMicros
  where
    loop delay = do
      result <- listAllPullRequestUpdates (brokerStore config)
      let pending = case result of
            Right records -> [record | record <- records, pruState record == UpdatePreparing]
            Left _ -> []
      mapM_ prepareOne pending
      let nextDelay = case result of
            Right _ | not (null pending) -> workerBaseDelayMicros
            _ -> nextWorkerDelay delay
      threadDelay nextDelay
      loop nextDelay

    prepareOne record = do
      bindingResult <- getBinding (brokerStore config) (pruTaskId record)
      timeoutMicros <- updatePreparationTimeoutMicros config
      outcome <-
        try
          ( timeout timeoutMicros
              ( case bindingResult of
                  Left err -> pure (Left (brokerStoreErrorText err))
                  Right Nothing -> pure (Left "binding_missing")
                  Right (Just binding)
                    | bindingMatchesUpdate record binding ->
                        brokerPreparePullRequestUpdate (brokerActions config) (pruTaskId record) record binding
                    | otherwise -> pure (Left "pull_request_changed")
              )
              :: IO (Maybe (Either Text (Text, Text, Text, Text)))
          )
          :: IO (Either SomeException (Maybe (Either Text (Text, Text, Text, Text))))
      case outcome of
        Left exception ->
          if isJust (fromException exception :: Maybe SomeAsyncException)
            || isJust (fromException exception :: Maybe AsyncException)
            then throwIO exception
            else do
              _ <- markPullRequestUpdatePreparationFailed (brokerStore config) (pruOperationId record) "preparation_failed"
              pure ()
        Right Nothing -> do
          _ <- markPullRequestUpdatePreparationFailed (brokerStore config) (pruOperationId record) "preparation_timeout"
          pure ()
        Right (Just (Left code)) -> do
          _ <- markPullRequestUpdatePreparationFailed (brokerStore config) (pruOperationId record) (boundedErrorCode code)
          pure ()
        Right (Just (Right (snapshotDigestValue, treeShaValue, deltaDigestValue, policyDigestValue))) -> do
          completionNow <- brokerNow (brokerActions config)
          completed <-
            completePullRequestUpdatePreparation
              (brokerStore config)
              completionNow
              (pruOperationId record)
              snapshotDigestValue
              treeShaValue
              deltaDigestValue
              policyDigestValue
          case completed of
            Left _ -> do
              _ <- markPullRequestUpdatePreparationFailed (brokerStore config) (pruOperationId record) "preparation_failed"
              pure ()
            Right _ -> pure ()

    boundedErrorCode code
      | T.null code = "preparation_failed"
      | T.length code > 128 = T.take 128 code
      | otherwise = code

updatePreparationTimeoutMicros :: BrokerConfig -> IO Int
updatePreparationTimeoutMicros config = do
  configured <-
    (evaluate (brokerUpdatePreparationTimeoutMicros config))
      `catch` (\(_ :: SomeException) -> pure (brokerRequestTimeoutMicros config))
  pure (max 1 (min configured (brokerRequestTimeoutMicros config)))

preparationWorker :: BrokerConfig -> IO ()
preparationWorker config = loop workerBaseDelayMicros
  where
    loop delay = do
      result <- listAllPublications (brokerStore config)
      let pending = case result of
            Right records -> [record | record <- records, publicationState record == PublicationCommitPending]
            Left _ -> []
      mapM_ prepareOne pending
      let nextDelay = case result of
            Right _ | not (null pending) -> workerBaseDelayMicros
            _ -> nextWorkerDelay delay
      threadDelay nextDelay
      loop nextDelay

    prepareOne record = do
      outcome <-
        try (brokerPrepareCommit (brokerActions config) record) :: IO (Either SomeException (Either Text ()))
      case outcome of
        Left exception ->
          case fromException exception :: Maybe SomeAsyncException of
            Just _ -> throwIO exception
            Nothing -> failPreparation config record "commit_failed"
        Right (Right ()) -> pure ()
        Right (Left code) -> failPreparation config record code

bindingValue :: RepositoryBinding -> Value
bindingValue binding =
  object
    [ "task_id" .= taskIdText (bindingTaskId binding)
    , "repository_url" .= bindingRepositoryUrl binding
    , "repository_id" .= bindingRepositoryId binding
    , "owner_id" .= bindingOwnerId binding
    , "owner_login" .= bindingOwnerLogin binding
    , "repository_name" .= bindingRepositoryName binding
    , "installation_id" .= bindingInstallationId binding
    , "capability" .= capabilityText (bindingCapability binding)
    , "default_branch" .= bindingDefaultBranch binding
    , "pull_request" .= bindingPullRequest binding
    , "created_at" .= formatTimeValue (bindingCreatedAt binding)
    , "updated_at" .= formatTimeValue (bindingUpdatedAt binding)
    ]

publicationValue :: PublicationRecord -> Value
publicationValue record =
  object
    [ "operation_id" .= publicationOperationId record
    , "task_id" .= taskIdText (publicationTaskId record)
    , "attempt_id" .= attemptIdText (publicationAttemptId record)
    , "repository_id" .= publicationRepositoryId record
    , "installation_id" .= publicationInstallationId record
    , "branch" .= publicationBranch record
    , "base_ref" .= publicationBaseRef record
    , "base_sha" .= publicationBaseSha record
    , "parent_sha" .= publicationParentSha record
    , "merge_base_sha" .= publicationMergeBaseSha record
    , "expected_old_sha" .= publicationExpectedOldSha record
    , "snapshot_digest" .= publicationSnapshotDigest record
    , "payload_digest" .= publicationPayloadDigest record
    , "approval_digest" .= publicationApprovalDigest record
    , "revision" .= publicationRevision record
    , "preparation_generation" .= publicationPreparationGeneration record
    , "inclusion_manifest" .= publicationInclusionManifest record
    , "state" .= publicationStateToText (publicationState record)
    , "pr_id" .= publicationPullRequestId record
    , "pr_number" .= publicationPullRequestNumber record
    , "commit_sha" .= publicationCommitSha record
    , "tree_sha" .= publicationTreeSha record
    , "operator_uid" .= publicationOperatorUid record
    , "requested_at" .= formatTimeValue (publicationRequestedAt record)
    , "snapshot_at" .= fmap formatTimeValue (publicationSnapshotAt record)
    , "approved_at" .= fmap formatTimeValue (publicationApprovedAt record)
    , "rejected_at" .= fmap formatTimeValue (publicationRejectedAt record)
    , "consumed_at" .= fmap formatTimeValue (publicationConsumedAt record)
    , "expires_at" .= fmap formatTimeValue (publicationExpiresAt record)
    , "error_code" .= publicationErrorCode record
    ]

mergeValue :: MergeOperationRecord -> Value
mergeValue record =
  object
    [ "operation_id" .= mergeOperationId record
    , "task_id" .= taskIdText (mergeTaskId record)
    , "attempt_id" .= attemptIdText (mergeAttemptId record)
    , "revision" .= mergeRevision record
    , "repository_id" .= mergeRepositoryId record
    , "pull_request_number" .= mergePullRequestNumber record
    , "pull_request_id" .= mergePullRequestId record
    , "head_repository_id" .= mergeHeadRepositoryId record
    , "head_sha" .= mergeHeadSha record
    , "base_ref" .= mergeBaseRef record
    , "base_sha" .= mergeBaseSha record
    , "merge_method" .= mergeMethod record
    , "policy_digest" .= mergePolicyDigest record
    , "payload_digest" .= mergePayloadDigest record
    , "state" .= mergeStateToText (mergeState record)
    , "merge_commit_sha" .= mergeCommitSha record
    , "operator_uid" .= mergeOperatorUid record
    , "requested_at" .= formatTimeValue (mergeRequestedAt record)
    , "approved_at" .= fmap formatTimeValue (mergeApprovedAt record)
    , "rejected_at" .= fmap formatTimeValue (mergeRejectedAt record)
    , "consumed_at" .= fmap formatTimeValue (mergeConsumedAt record)
    , "expires_at" .= fmap formatTimeValue (mergeExpiresAt record)
    , "error_code" .= mergeErrorCode record
    ]

updateValue :: PullRequestUpdateRecord -> Value
updateValue record =
  object
    [ "operation_id" .= pruOperationId record
    , "task_id" .= taskIdText (pruTaskId record)
    , "attempt_id" .= attemptIdText (pruAttemptId record)
    , "revision" .= pruRevision record
    , "repository_id" .= pruRepositoryId record
    , "installation_id" .= pruInstallationId record
    , "pull_request_number" .= pruPullRequestNumber record
    , "pull_request_id" .= pruPullRequestId record
    , "head_repository_id" .= pruHeadRepositoryId record
    , "head_ref" .= pruHeadRef record
    , "expected_head_sha" .= pruExpectedHeadSha record
    , "base_ref" .= pruBaseRef record
    , "base_sha" .= pruBaseSha record
    , "snapshot_digest" .= pruSnapshotDigest record
    , "tree_sha" .= pruTreeSha record
    , "delta_digest" .= pruDeltaDigest record
    , "payload_digest" .= pruPayloadDigest record
    , "policy_digest" .= pruPolicyDigest record
    , "state" .= updateStateToText (pruState record)
    , "new_commit_sha" .= pruNewCommitSha record
    , "operator_uid" .= pruOperatorUid record
    , "requested_at" .= formatTimeValue (pruRequestedAt record)
    , "approved_at" .= fmap formatTimeValue (pruApprovedAt record)
    , "rejected_at" .= fmap formatTimeValue (pruRejectedAt record)
    , "consumed_at" .= fmap formatTimeValue (pruConsumedAt record)
    , "expires_at" .= fmap formatTimeValue (pruExpiresAt record)
    , "error_code" .= pruErrorCode record
    ]

formatTimeValue :: UTCTime -> Text
formatTimeValue = T.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S%QZ"

capabilityText :: RepositoryCapability -> Text
capabilityText capability = case capability of
  RepositoryEditable -> "editable"
  RepositoryReadOnly -> "read_only"

data ListenerKind = RequestListener | OperatorListener
  deriving stock (Eq, Show)

data ListenerSpec = ListenerSpec
  { listenerPath :: FilePath
  , listenerAllowedUid :: CUInt
  , listenerOwner :: Maybe (CUid, CGid)
  , listenerKind :: ListenerKind
  }

prepareListeners :: BrokerConfig -> IO (Either String [(Socket, ListenerSpec)])
prepareListeners config = do
  if brokerHasOperatorSocket (brokerMode config) && brokerRequestSocketPath config == brokerOperatorSocketPath config
    then pure (Left "request and operator sockets must be distinct")
    else do
      let socketPaths =
            brokerRequestSocketPath config
              : [brokerOperatorSocketPath config | brokerHasOperatorSocket (brokerMode config)]
      if brokerRequireProtectedDirectory config
        then do
          checked <- mapM checkProtectedDirectory socketPaths
          case sequence checked of
            Left err -> pure (Left err)
            Right _ -> bindAll config
        else bindAll config
  where
    bindAll cfg = do
      let requestListener =
            ListenerSpec (brokerRequestSocketPath cfg) (brokerRequestAllowedUid cfg) (brokerRequestSocketOwner cfg) RequestListener
          operatorListener =
            ListenerSpec (brokerOperatorSocketPath cfg) (brokerOperatorAllowedUid cfg) (brokerOperatorSocketOwner cfg) OperatorListener
          specs =
            requestListener
              : [operatorListener | brokerHasOperatorSocket (brokerMode cfg)]
      let acquire acc [] = pure (Right (reverse acc))
          acquire acc (spec : rest) =
            bindListener spec >>= \case
              Left err -> do
                mapM_ releaseListener acc
                pure (Left err)
              Right listener -> acquire (listener : acc) rest
          releaseListener (listener, spec) = do
            _ <- try (close listener) :: IO (Either IOException ())
            removeSocketPath (listenerPath spec)
      acquire [] specs

bindListener :: ListenerSpec -> IO (Either String (Socket, ListenerSpec))
bindListener spec = do
  prepared <- prepareSocketPath spec
  case prepared of
    Left err -> pure (Left err)
    Right () -> do
      listener <- socket AF_UNIX Stream defaultProtocol
      bound <-
        try
          ( bracket
              (setFileCreationMask 0o077)
              (\previousMask -> void (setFileCreationMask previousMask))
              (\_ -> bind listener (SockAddrUnix (listenerPath spec)))
          ) :: IO (Either IOException ())
      case bound of
        Left err -> do
          close listener
          pure (Left ("cannot bind broker socket: " ++ show err))
        Right () -> do
          protected <-
            try
              (do
                case listenerOwner spec of
                  Nothing -> pure ()
                  Just (uid, gid) -> setOwnerAndGroup (listenerPath spec) uid gid
                setFileMode (listenerPath spec) 0o660
              ) :: IO (Either IOException ())
          case protected of
            Left err -> do
              close listener
              removeSocket spec
              pure (Left ("cannot protect broker socket: " ++ show err))
            Right () -> do
              listen listener (max 1 (1 + 16))
              pure (Right (listener, spec))

prepareSocketPath :: ListenerSpec -> IO (Either String ())
prepareSocketPath spec = do
  existing <- try (getSymbolicLinkStatus (listenerPath spec)) :: IO (Either IOException FileStatus)
  case existing of
    Left err
      | isDoesNotExistError err -> pure (Right ())
      | otherwise -> pure (Left ("cannot inspect broker socket: " ++ show err))
    Right status
      | isSymbolicLink status -> pure (Left "broker socket path is a symlink")
      | fileMode status .&. 0o170000 /= 0o140000 -> pure (Left "broker socket path is not a socket")
      | otherwise -> probeSocket (listenerPath spec) >> pure (Right ())

probeSocket :: FilePath -> IO ()
probeSocket path = go (20 :: Int)
  where
    go 0 = ioError (userError "broker socket is already in use")
    go remaining =
      bracket (socket AF_UNIX Stream defaultProtocol) close $ \probe -> do
        connected <- try (connect probe (SockAddrUnix path)) :: IO (Either IOException ())
        case connected of
          Right () -> threadDelay 50000 >> go (remaining - 1)
          Left _ -> removeStaleSocketPath path

removeStaleSocketPath :: FilePath -> IO ()
removeStaleSocketPath path = do
  status <- try (getSymbolicLinkStatus path) :: IO (Either IOException FileStatus)
  case status of
    Left err
      | isDoesNotExistError err -> pure ()
      | otherwise -> ioError err
    Right current
      | fileMode current .&. 0o170000 == 0o140000 && not (isSymbolicLink current) -> removeSocketPath path
      | otherwise -> ioError (userError "broker socket path changed while probing")

checkProtectedDirectory :: FilePath -> IO (Either String ())
checkProtectedDirectory socketPath = do
  statusResult <- try (getFileStatus (takeDirectory socketPath)) :: IO (Either IOException System.Posix.Files.FileStatus)
  effectiveUid <- (fromIntegral <$> getEffectiveUserID) :: IO CUid
  pure $ case statusResult of
    Left err -> Left ("cannot inspect broker socket directory: " ++ show err)
    Right status
      | fileOwner status /= 0 && fromIntegral (fileOwner status) /= effectiveUid ->
          Left "broker socket directory must be owned by root or the broker user"
      | fileMode status .&. 0o022 /= 0 ->
          Left "broker socket directory must not be group or world writable"
      | otherwise -> Right ()

removeSocket :: ListenerSpec -> IO ()
removeSocket spec = removeSocketPath (listenerPath spec)

removeSocketPath :: FilePath -> IO ()
removeSocketPath path =
  (removeFile path `catch` (\(_ :: IOException) -> pure ()))

recoverInterruptedPullRequestUpdates :: BrokerConfig -> IO ()
recoverInterruptedPullRequestUpdates config = do
  result <- listAllPullRequestUpdates (brokerStore config)
  case result of
    Left _ -> pure ()
    Right records ->
      mapM_
        (\record ->
          when (pruState record == UpdateExecuting) $ do
            now <- brokerNow (brokerActions config)
            _ <- markPullRequestUpdateOutcomeUnknown (brokerStore config) now (pruOperationId record)
            pure ())
        records

recoverInterruptedMerges :: BrokerConfig -> IO ()
recoverInterruptedMerges config = do
  result <- listAllMergeOperations (brokerStore config)
  case result of
    Left _ -> pure ()
    Right records ->
      mapM_
        (\record ->
          when (mergeState record == MergeExecuting) $ do
            now <- brokerNow (brokerActions config)
            _ <- markMergeOutcomeUnknown (brokerStore config) now (mergeOperationId record)
            pure ())
        records

startGitHubBroker :: BrokerConfig -> IO (Either String RunningBroker)
startGitHubBroker config = do
  recoverInterruptedMerges config
  recoverInterruptedPullRequestUpdates config
  listenersResult <- prepareListeners config
  case listenersResult of
    Left err -> pure (Left err)
    Right listeners -> do
      workers <- newTVarIO Map.empty
      slots <- newQSem (max 1 (brokerMaxConnections config))
      let startListener (listener, spec) = do
            threadId <-
              forkIO $
                serveListener config workers slots listener spec
                  `finally` close listener
            pure threadId
      threads <- mapM startListener listeners
      preparationWorkerHandle <-
        if brokerMode config /= PublicReadOnlyMode
          then do
            done <- newEmptyMVar
            threadId <- forkFinally (preparationWorker config) (\_ -> putMVar done ())
            pure (Just (threadId, done))
          else pure Nothing
      publicationWorkerHandle <-
        if brokerMode config == GatewayPublicationMode
          then do
            done <- newEmptyMVar
            threadId <- forkFinally (publicationWorker config) (\_ -> putMVar done ())
            pure (Just (threadId, done))
          else pure Nothing
      mergeWorkerHandle <-
        if brokerMode config == GatewayPublicationMode
          then do
            done <- newEmptyMVar
            threadId <- forkFinally (mergeWorker config) (\_ -> putMVar done ())
            pure (Just (threadId, done))
          else pure Nothing
      updateWorkerHandle <-
        if brokerMode config == GatewayPublicationMode
          then do
            done <- newEmptyMVar
            threadId <- forkFinally (updateWorker config) (\_ -> putMVar done ())
            pure (Just (threadId, done))
          else pure Nothing
      updatePreparationWorkerHandle <-
        if brokerMode config == GatewayPublicationMode
          then do
            done <- newEmptyMVar
            threadId <- forkFinally (updatePreparationWorker config) (\_ -> putMVar done ())
            pure (Just (threadId, done))
          else pure Nothing
      pure
        ( Right
            RunningBroker
              { brokerListenerThreads = threads
              , brokerWorkerThreads = workers
              , brokerSocketsToRemove = map (listenerPath . snd) listeners
              , brokerPreparationWorker = preparationWorkerHandle
              , brokerPublicationWorker = publicationWorkerHandle
              , brokerMergeWorker = mergeWorkerHandle
              , brokerUpdateWorker = updateWorkerHandle
              , brokerUpdatePreparationWorker = updatePreparationWorkerHandle
              , brokerStopAction = do
                  case preparationWorkerHandle of
                    Nothing -> pure ()
                    Just (threadId, done) -> killThread threadId >> takeMVar done
                  case publicationWorkerHandle of
                    Nothing -> pure ()
                    Just (threadId, done) -> killThread threadId >> takeMVar done
                  case mergeWorkerHandle of
                    Nothing -> pure ()
                    Just (threadId, done) -> killThread threadId >> takeMVar done
                  case updateWorkerHandle of
                    Nothing -> pure ()
                    Just (threadId, done) -> killThread threadId >> takeMVar done
                  case updatePreparationWorkerHandle of
                    Nothing -> pure ()
                    Just (threadId, done) -> killThread threadId >> takeMVar done
                  mapM_ killThread threads
                  current <- readTVarIO workers
                  mapM_ killThread (Map.keys current)
                  mapM_ removeSocketPath (map (listenerPath . snd) listeners)
              }
        )

stopGitHubBroker :: RunningBroker -> IO ()
stopGitHubBroker = brokerStopAction

serveListener :: BrokerConfig -> TVar (Map ThreadId ()) -> QSem -> Socket -> ListenerSpec -> IO ()
serveListener config workers slots listener spec = loop
  where
    loop = do
      waitQSem slots
      accepted <- try (accept listener) :: IO (Either IOException (Socket, SockAddr))
      case accepted of
        Left err
          | isResourceVanishedError err -> signalQSem slots >> threadDelay 10000 >> loop
          | otherwise -> signalQSem slots >> pure ()
        Right (connection, _) -> do
          threadIdRef <- newEmptyMVar
          startGate <- newEmptyMVar
          threadId <-
            forkFinally
              (takeMVar startGate >> (serveConnectionMux config spec connection `finally` close connection))
              (\_ -> do
                 workerId <- readMVar threadIdRef
                 signalQSem slots
                 atomically (modifyTVar' workers (Map.delete workerId)))
              `onException` (close connection >> signalQSem slots)
          mask_ $ do
            putMVar threadIdRef threadId
            atomically (modifyTVar' workers (Map.insert threadId ()))
            putMVar startGate ()
          loop

serveConnectionMux :: BrokerConfig -> ListenerSpec -> Socket -> IO ()
serveConnectionMux config spec connection = do
  peer <- getPeerCredential connection
  case peer of
    (_, Just uid, _) | uid == listenerAllowedUid spec -> do
      received <- timeout (brokerRequestTimeoutMicros config) (readBrokerLine (brokerMaxMessageBytes config) connection)
      case received of
        Nothing -> pure ()
        Just Nothing -> pure ()
        Just (Just bytes) ->
          case listenerKind spec of
            RequestListener -> serveRequestBytes config connection bytes
            OperatorListener -> serveOperatorBytes config (fromIntegral uid) connection bytes
    _ -> pure ()

serveRequestBytes :: BrokerConfig -> Socket -> BS.ByteString -> IO ()
serveRequestBytes config connection bytes =
  case eitherDecodeStrict' bytes of
    Left _ -> sendResponse connection (failure "invalid_request" "request is not valid JSON")
    Right request -> do
      let requestTimeoutMicros = case request of
            BrokerCheckoutRepository _ -> max (brokerRequestTimeoutMicros config) (130 * 1000000)
            _ -> brokerRequestTimeoutMicros config
      response <- timeout requestTimeoutMicros (handleBrokerRequest config request)
      sendResponse connection (maybe (failure "timeout" "broker request timed out") id response)

serveOperatorBytes :: BrokerConfig -> Integer -> Socket -> BS.ByteString -> IO ()
serveOperatorBytes config operatorUid connection bytes =
  case eitherDecodeStrict' bytes of
    Left _ -> sendResponse connection (failure "invalid_request" "request is not valid JSON")
    Right request -> do
      response <- timeout (brokerRequestTimeoutMicros config) (handleOperatorRequest config operatorUid request)
      sendResponse connection (maybe (failure "timeout" "operator request timed out") id response)

sendResponse :: Socket -> BrokerResponse -> IO ()
sendResponse connection response =
  void (timeout 1000000 (NSB.sendAll connection (BL.toStrict (encode response) <> "\n")))

readBrokerLine :: Int -> Socket -> IO (Maybe BS.ByteString)
readBrokerLine maxBytes connection = go BS.empty
  where
    go accumulated = do
      chunk <- NSB.recv connection 4096
      if BS.null chunk
        then pure Nothing
        else
          let combined = accumulated <> chunk
              (line, rest) = BS.break (== 10) combined
           in if BS.length line > maxBytes || BS.length combined > maxBytes + 1
                then pure Nothing
                else
                  if BS.null rest
                    then go combined
                    else pure (Just line)

sendBrokerRequest :: FilePath -> BrokerRequest -> IO (Either String BrokerResponse)
sendBrokerRequest path request =
  sendLineWithTimeout (brokerRequestClientTimeoutMicros request) path (encode request)

brokerRequestClientTimeoutMicros :: BrokerRequest -> Int
brokerRequestClientTimeoutMicros request = case request of
  BrokerCheckoutRepository _ -> 135 * 1000000
  _ -> 65 * 1000000

sendOperatorRequest :: FilePath -> BrokerOperatorRequest -> IO (Either String BrokerResponse)
sendOperatorRequest path request = sendLine path (encode request)

sendLine :: FilePath -> BL.ByteString -> IO (Either String BrokerResponse)
sendLine = sendLineWithTimeout (65 * 1000000)

sendLineWithTimeout :: Int -> FilePath -> BL.ByteString -> IO (Either String BrokerResponse)
sendLineWithTimeout timeoutMicros path body = do
  result <-
    try
      ( timeout timeoutMicros
          ( bracket (socket AF_UNIX Stream defaultProtocol) close $ \connection -> do
              connect connection (SockAddrUnix path)
              NSB.sendAll connection (BL.toStrict body <> "\n")
              readClientLine connection BS.empty
          )
      ) :: IO (Either IOException (Maybe BS.ByteString))
  pure $ case result of
    Left err -> Left (show err)
    Right Nothing -> Left "broker response timeout"
    Right (Just bytes) -> case eitherDecodeStrict' bytes of
      Left err -> Left ("invalid broker response: " ++ err)
      Right response -> Right response

readClientLine :: Socket -> BS.ByteString -> IO BS.ByteString
readClientLine connection accumulated
  | BS.length accumulated > 1024 * 1024 = ioError (userError "broker response too large")
  | otherwise = do
      chunk <- NSB.recv connection 4096
      if BS.null chunk
        then pure accumulated
        else
          let combined = accumulated <> chunk
           in case BS.elemIndex 10 combined of
                Just index -> pure (BS.take index combined)
                Nothing -> readClientLine connection combined
