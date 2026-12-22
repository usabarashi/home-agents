{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.GitHub.Broker.Types
  ( BrokerMode (..)
  , brokerHasOperatorSocket
  , BrokerActions (..)
  , BrokerConfig (..)
  , RunningBroker (..)
  , BrokerRequest (..)
  , BrokerOperatorRequest (..)
  , BrokerResponse (..)
  ) where

import Control.Concurrent (ThreadId)
import Control.Concurrent.MVar (MVar)
import Control.Concurrent.STM (TVar)
import Control.Monad (unless)
import Data.Aeson (FromJSON (..), ToJSON (..), Value, object, withObject, (.:), (.=))
import Data.Aeson.Types (Parser)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import Data.Map.Strict (Map)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime)
import HomeAgents.GitHub (RepositoryCapability (..), RepositoryResolution (..), RepositoryUrl)
import HomeAgents.GitHub.BrokerStore
import HomeAgents.Types (AttemptId, MergeExecutionResult (..), MergeReconciliationResult (..), PullRequestCiEvidence, PullRequestMergeTarget (..), PullRequestUpdateExecutionResult (..), PullRequestUpdateReconciliationResult, TaskId, TaskPullRequestBinding (..), attemptIdText, mkAttemptId, mkTaskId, taskIdText)
import Foreign.C.Types (CUInt)
import System.Posix.Types (CGid, CUid)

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

