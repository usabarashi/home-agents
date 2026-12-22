{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.GitHub.BrokerStore.Rows
  ( selectBinding
  , BindingRow (..)
  , decodeBinding
  , selectAllPublications
  , MergeRow (..)
  , decodeMergeOperationRow
  , selectMergeOperationById
  , selectLatestMergeByTask
  , selectMergesByTask
  , selectAllMergeOperations
  , UpdateRow (..)
  , decodeUpdateRow
  , selectUpdateById
  , selectLatestUpdateByTask
  , selectUpdatesByTask
  , selectAllUpdates
  , selectPublicationById
  , selectPublicationsByTask
  , PublicationRow (..)
  , decodePublicationRow
  , mkTaskIdOrDecode
  , mkAttemptIdOrDecode
  , decodeTime
  , encodeInclusionManifest
  , decodeInclusionManifest
  , capabilityText
  , lastMaybe
  ) where

import Control.Monad (unless)
import Data.Aeson (eitherDecodeStrict', encode)
import qualified Data.ByteString.Lazy as BL
import Data.List (foldl')
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (UTCTime, defaultTimeLocale, parseTimeM)
import HomeAgents.GitHub (RepositoryCapability (..))
import HomeAgents.GitHub.BrokerStore.Types
import HomeAgents.Types (AttemptId, TaskId, TaskPullRequestBinding (..), attemptIdText, mkAttemptId, mkTaskId, taskIdText)
import qualified Database.SQLite.Simple as SQLite
import Database.SQLite.Simple.FromRow (FromRow (..), field)

selectBinding :: SQLite.Query
selectBinding =
  "SELECT task_id, repository_url, repository_id, owner_id, owner_login, repository_name, \
  \installation_id, capability, default_branch, pull_request_json, created_at, updated_at \
  \FROM repository_bindings WHERE task_id = ?"

data BindingRow = BindingRow
  { rowBindingTaskId :: Text
  , rowBindingUrl :: Text
  , rowBindingRepositoryId :: Integer
  , rowBindingOwnerId :: Integer
  , rowBindingOwnerLogin :: Text
  , rowBindingName :: Text
  , rowBindingInstallationId :: Maybe Integer
  , rowBindingCapability :: Text
  , rowBindingDefaultBranch :: Text
  , rowBindingPullRequest :: Maybe Text
  , rowBindingCreatedAt :: Text
  , rowBindingUpdatedAt :: Text
  }

instance FromRow BindingRow where
  fromRow =
    BindingRow
      <$> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field

decodeBinding :: BindingRow -> Either BrokerStoreError RepositoryBinding
decodeBinding row = do
  tid <- either (Left . BrokerStoreDecodeError . show) Right (mkTaskId (rowBindingTaskId row))
  capability <- case rowBindingCapability row of
    "editable" -> Right RepositoryEditable
    "read_only" -> Right RepositoryReadOnly
    other -> Left (BrokerStoreDecodeError ("unknown repository capability: " <> T.unpack other))
  createdAt <- decodeTime "repository_bindings.created_at" (rowBindingCreatedAt row)
  updatedAt <- decodeTime "repository_bindings.updated_at" (rowBindingUpdatedAt row)
  pullRequest <- case rowBindingPullRequest row of
    Nothing -> pure Nothing
    Just raw ->
      case eitherDecodeStrict' (TE.encodeUtf8 raw) :: Either String TaskPullRequestBinding of
        Left err -> Left (BrokerStoreDecodeError ("invalid repository pull request binding: " <> err))
        Right value -> pure (Just value)
  pure
    RepositoryBinding
      { bindingTaskId = tid
      , bindingRepositoryUrl = rowBindingUrl row
      , bindingRepositoryId = rowBindingRepositoryId row
      , bindingOwnerId = rowBindingOwnerId row
      , bindingOwnerLogin = rowBindingOwnerLogin row
      , bindingRepositoryName = rowBindingName row
      , bindingInstallationId = rowBindingInstallationId row
      , bindingCapability = capability
      , bindingDefaultBranch = rowBindingDefaultBranch row
      , bindingPullRequest = pullRequest
      , bindingCreatedAt = createdAt
      , bindingUpdatedAt = updatedAt
      }

selectAllPublications :: SQLite.Query
selectAllPublications =
  "SELECT operation_id, task_id, attempt_id, repository_id, installation_id, branch, base_ref, \
  \base_sha, parent_sha, merge_base_sha, expected_old_sha, snapshot_digest, payload_digest, \
  \revision, preparation_generation, inclusion_manifest_json, state, pr_id, pr_number, commit_sha, tree_sha, operator_uid, requested_at, snapshot_at, approved_at, rejected_at, \
  \consumed_at, expires_at, error_code \
  \FROM publications ORDER BY task_id, revision"

data MergeRow = MergeRow
  { mrowOperationId :: Text
  , mrowTaskId :: Text
  , mrowAttemptId :: Text
  , mrowRevision :: Integer
  , mrowRepositoryId :: Integer
  , mrowPullRequestNumber :: Integer
  , mrowPullRequestId :: Integer
  , mrowHeadRepositoryId :: Integer
  , mrowHeadSha :: Text
  , mrowBaseRef :: Text
  , mrowBaseSha :: Text
  , mrowMethod :: Text
  , mrowPolicyDigest :: Text
  , mrowPayloadDigest :: Text
  , mrowState :: Text
  , mrowCommitSha :: Maybe Text
  , mrowOperatorUid :: Maybe Integer
  , mrowRequestedAt :: Text
  , mrowApprovedAt :: Maybe Text
  , mrowRejectedAt :: Maybe Text
  , mrowConsumedAt :: Maybe Text
  , mrowExpiresAt :: Maybe Text
  , mrowErrorCode :: Maybe Text
  }

instance SQLite.FromRow MergeRow where
  fromRow =
    MergeRow
      <$> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field

decodeMergeOperationRow :: MergeRow -> Either BrokerStoreError MergeOperationRecord
decodeMergeOperationRow row = do
  tid <- mkTaskIdOrDecode (mrowTaskId row)
  aid <- mkAttemptIdOrDecode (mrowAttemptId row)
  state <-
    maybe
      (Left (BrokerStoreDecodeError ("unknown merge state: " <> T.unpack (mrowState row))))
      Right
      (parseMergeState (mrowState row))
  requestedAt <- decodeTime "merge_operations.requested_at" (mrowRequestedAt row)
  approvedAt <- traverse (decodeTime "merge_operations.approved_at") (mrowApprovedAt row)
  rejectedAt <- traverse (decodeTime "merge_operations.rejected_at") (mrowRejectedAt row)
  consumedAt <- traverse (decodeTime "merge_operations.consumed_at") (mrowConsumedAt row)
  expiresAt <- traverse (decodeTime "merge_operations.expires_at") (mrowExpiresAt row)
  pure
    MergeOperationRecord
      { mergeOperationId = mrowOperationId row
      , mergeTaskId = tid
      , mergeAttemptId = aid
      , mergeRevision = mrowRevision row
      , mergeRepositoryId = mrowRepositoryId row
      , mergePullRequestNumber = mrowPullRequestNumber row
      , mergePullRequestId = mrowPullRequestId row
      , mergeHeadRepositoryId = mrowHeadRepositoryId row
      , mergeHeadSha = mrowHeadSha row
      , mergeBaseRef = mrowBaseRef row
      , mergeBaseSha = mrowBaseSha row
      , mergeMethod = mrowMethod row
      , mergePolicyDigest = mrowPolicyDigest row
      , mergePayloadDigest = mrowPayloadDigest row
      , mergeState = state
      , mergeCommitSha = mrowCommitSha row
      , mergeOperatorUid = mrowOperatorUid row
      , mergeRequestedAt = requestedAt
      , mergeApprovedAt = approvedAt
      , mergeRejectedAt = rejectedAt
      , mergeConsumedAt = consumedAt
      , mergeExpiresAt = expiresAt
      , mergeErrorCode = mrowErrorCode row
      }

selectMergeOperationById :: SQLite.Query
selectMergeOperationById =
  "SELECT operation_id, task_id, attempt_id, revision, repository_id, pull_request_number, pull_request_id, head_repository_id, head_sha, base_ref, base_sha, merge_method, policy_digest, payload_digest, state, merge_commit_sha, operator_uid, requested_at, approved_at, rejected_at, consumed_at, expires_at, error_code FROM merge_operations WHERE operation_id = ?"

selectLatestMergeByTask :: SQLite.Query
selectLatestMergeByTask =
  "SELECT operation_id, task_id, attempt_id, revision, repository_id, pull_request_number, pull_request_id, head_repository_id, head_sha, base_ref, base_sha, merge_method, policy_digest, payload_digest, state, merge_commit_sha, operator_uid, requested_at, approved_at, rejected_at, consumed_at, expires_at, error_code FROM merge_operations WHERE task_id = ? ORDER BY revision DESC LIMIT 1"

selectMergesByTask :: SQLite.Query
selectMergesByTask =
  "SELECT operation_id, task_id, attempt_id, revision, repository_id, pull_request_number, pull_request_id, head_repository_id, head_sha, base_ref, base_sha, merge_method, policy_digest, payload_digest, state, merge_commit_sha, operator_uid, requested_at, approved_at, rejected_at, consumed_at, expires_at, error_code FROM merge_operations WHERE task_id = ? ORDER BY revision"

selectAllMergeOperations :: SQLite.Query
selectAllMergeOperations =
  "SELECT operation_id, task_id, attempt_id, revision, repository_id, pull_request_number, pull_request_id, head_repository_id, head_sha, base_ref, base_sha, merge_method, policy_digest, payload_digest, state, merge_commit_sha, operator_uid, requested_at, approved_at, rejected_at, consumed_at, expires_at, error_code FROM merge_operations ORDER BY requested_at, operation_id"

data UpdateRow = UpdateRow
  { urowOperationId :: Text
  , urowTaskId :: Text
  , urowAttemptId :: Text
  , urowRevision :: Integer
  , urowRepositoryId :: Integer
  , urowInstallationId :: Integer
  , urowPullRequestNumber :: Integer
  , urowPullRequestId :: Integer
  , urowHeadRepositoryId :: Integer
  , urowHeadRef :: Text
  , urowExpectedHeadSha :: Text
  , urowBaseRef :: Text
  , urowBaseSha :: Text
  , urowSnapshotDigest :: Text
  , urowTreeSha :: Text
  , urowDeltaDigest :: Text
  , urowCommitMessage :: Text
  , urowPayloadDigest :: Text
  , urowPolicyDigest :: Text
  , urowState :: Text
  , urowNewCommitSha :: Maybe Text
  , urowOperatorUid :: Maybe Integer
  , urowRequestedAt :: Text
  , urowApprovedAt :: Maybe Text
  , urowRejectedAt :: Maybe Text
  , urowConsumedAt :: Maybe Text
  , urowExpiresAt :: Maybe Text
  , urowErrorCode :: Maybe Text
  }

instance SQLite.FromRow UpdateRow where
  fromRow =
    UpdateRow
      <$> field <*> field <*> field <*> field <*> field <*> field <*> field
      <*> field <*> field <*> field <*> field <*> field <*> field <*> field
      <*> field <*> field <*> field <*> field <*> field <*> field <*> field
      <*> field <*> field <*> field <*> field <*> field <*> field <*> field

decodeUpdateRow :: UpdateRow -> Either BrokerStoreError PullRequestUpdateRecord
decodeUpdateRow row = do
  tid <- mkTaskIdOrDecode (urowTaskId row)
  aid <- mkAttemptIdOrDecode (urowAttemptId row)
  state <-
    maybe
      (Left (BrokerStoreDecodeError ("unknown update state: " <> T.unpack (urowState row))))
      Right
      (parseUpdateState (urowState row))
  requestedAt <- decodeTime "pull_request_updates.requested_at" (urowRequestedAt row)
  approvedAt <- traverse (decodeTime "pull_request_updates.approved_at") (urowApprovedAt row)
  rejectedAt <- traverse (decodeTime "pull_request_updates.rejected_at") (urowRejectedAt row)
  consumedAt <- traverse (decodeTime "pull_request_updates.consumed_at") (urowConsumedAt row)
  expiresAt <- traverse (decodeTime "pull_request_updates.expires_at") (urowExpiresAt row)
  pure
    PullRequestUpdateRecord
      { pruOperationId = urowOperationId row
      , pruTaskId = tid
      , pruAttemptId = aid
      , pruRevision = urowRevision row
      , pruRepositoryId = urowRepositoryId row
      , pruInstallationId = urowInstallationId row
      , pruPullRequestNumber = urowPullRequestNumber row
      , pruPullRequestId = urowPullRequestId row
      , pruHeadRepositoryId = urowHeadRepositoryId row
      , pruHeadRef = urowHeadRef row
      , pruExpectedHeadSha = urowExpectedHeadSha row
      , pruBaseRef = urowBaseRef row
      , pruBaseSha = urowBaseSha row
      , pruSnapshotDigest = urowSnapshotDigest row
      , pruTreeSha = urowTreeSha row
      , pruDeltaDigest = urowDeltaDigest row
      , pruCommitMessage = urowCommitMessage row
      , pruPayloadDigest = urowPayloadDigest row
      , pruPolicyDigest = urowPolicyDigest row
      , pruState = state
      , pruNewCommitSha = urowNewCommitSha row
      , pruOperatorUid = urowOperatorUid row
      , pruRequestedAt = requestedAt
      , pruApprovedAt = approvedAt
      , pruRejectedAt = rejectedAt
      , pruConsumedAt = consumedAt
      , pruExpiresAt = expiresAt
      , pruErrorCode = urowErrorCode row
      }

selectUpdateById :: SQLite.Query
selectUpdateById =
  "SELECT operation_id, task_id, attempt_id, revision, repository_id, installation_id, pull_request_number, pull_request_id, head_repository_id, head_ref, expected_head_sha, base_ref, base_sha, snapshot_digest, tree_sha, delta_digest, commit_message, payload_digest, policy_digest, state, new_commit_sha, operator_uid, requested_at, approved_at, rejected_at, consumed_at, expires_at, error_code FROM pull_request_updates WHERE operation_id = ?"

selectLatestUpdateByTask :: SQLite.Query
selectLatestUpdateByTask =
  "SELECT operation_id, task_id, attempt_id, revision, repository_id, installation_id, pull_request_number, pull_request_id, head_repository_id, head_ref, expected_head_sha, base_ref, base_sha, snapshot_digest, tree_sha, delta_digest, commit_message, payload_digest, policy_digest, state, new_commit_sha, operator_uid, requested_at, approved_at, rejected_at, consumed_at, expires_at, error_code FROM pull_request_updates WHERE task_id = ? ORDER BY revision DESC LIMIT 1"

selectUpdatesByTask :: SQLite.Query
selectUpdatesByTask =
  "SELECT operation_id, task_id, attempt_id, revision, repository_id, installation_id, pull_request_number, pull_request_id, head_repository_id, head_ref, expected_head_sha, base_ref, base_sha, snapshot_digest, tree_sha, delta_digest, commit_message, payload_digest, policy_digest, state, new_commit_sha, operator_uid, requested_at, approved_at, rejected_at, consumed_at, expires_at, error_code FROM pull_request_updates WHERE task_id = ? ORDER BY revision"

selectAllUpdates :: SQLite.Query
selectAllUpdates =
  "SELECT operation_id, task_id, attempt_id, revision, repository_id, installation_id, pull_request_number, pull_request_id, head_repository_id, head_ref, expected_head_sha, base_ref, base_sha, snapshot_digest, tree_sha, delta_digest, commit_message, payload_digest, policy_digest, state, new_commit_sha, operator_uid, requested_at, approved_at, rejected_at, consumed_at, expires_at, error_code FROM pull_request_updates ORDER BY requested_at, operation_id"

selectPublicationById :: SQLite.Query
selectPublicationById =
  "SELECT operation_id, task_id, attempt_id, repository_id, installation_id, branch, base_ref, \
  \base_sha, parent_sha, merge_base_sha, expected_old_sha, snapshot_digest, payload_digest, \
  \revision, preparation_generation, inclusion_manifest_json, state, pr_id, pr_number, commit_sha, tree_sha, operator_uid, requested_at, snapshot_at, approved_at, rejected_at, \
  \consumed_at, expires_at, error_code \
  \FROM publications WHERE operation_id = ?"

selectPublicationsByTask :: SQLite.Query
selectPublicationsByTask =
  "SELECT operation_id, task_id, attempt_id, repository_id, installation_id, branch, base_ref, \
  \base_sha, parent_sha, merge_base_sha, expected_old_sha, snapshot_digest, payload_digest, \
  \revision, preparation_generation, inclusion_manifest_json, state, pr_id, pr_number, commit_sha, tree_sha, operator_uid, requested_at, snapshot_at, approved_at, rejected_at, \
  \consumed_at, expires_at, error_code \
  \FROM publications WHERE task_id = ? ORDER BY revision"

data PublicationRow = PublicationRow
  { rowOperationId :: Text
  , rowTaskId :: Text
  , rowAttemptId :: Text
  , rowRepositoryId :: Integer
  , rowInstallationId :: Integer
  , rowBranch :: Text
  , rowBaseRef :: Text
  , rowBaseSha :: Maybe Text
  , rowParentSha :: Maybe Text
  , rowMergeBaseSha :: Maybe Text
  , rowExpectedOldSha :: Maybe Text
  , rowSnapshotDigest :: Maybe Text
  , rowPayloadDigest :: Maybe Text
  , rowRevision :: Integer
  , rowPreparationGeneration :: Integer
  , rowInclusionManifest :: Text
  , rowState :: Text
  , rowPrId :: Maybe Integer
  , rowPrNumber :: Maybe Integer
  , rowCommitSha :: Maybe Text
  , rowTreeSha :: Maybe Text
  , rowOperatorUid :: Maybe Integer
  , rowRequestedAt :: Text
  , rowSnapshotAt :: Maybe Text
  , rowApprovedAt :: Maybe Text
  , rowRejectedAt :: Maybe Text
  , rowConsumedAt :: Maybe Text
  , rowExpiresAt :: Maybe Text
  , rowErrorCode :: Maybe Text
  }

instance FromRow PublicationRow where
  fromRow =
    PublicationRow
      <$> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
decodePublicationRow :: PublicationRow -> Either BrokerStoreError PublicationRecord
decodePublicationRow row = do
  tid <- mkTaskIdOrDecode (rowTaskId row)
  aid <- mkAttemptIdOrDecode (rowAttemptId row)
  state <-
    maybe
      (Left (BrokerStoreDecodeError ("unknown publication state: " <> T.unpack (rowState row))))
      Right
      (parsePublicationState (rowState row))
  requestedAt <- decodeTime "publications.requested_at" (rowRequestedAt row)
  snapshotAt <- traverse (decodeTime "publications.snapshot_at") (rowSnapshotAt row)
  approvedAt <- traverse (decodeTime "publications.approved_at") (rowApprovedAt row)
  rejectedAt <- traverse (decodeTime "publications.rejected_at") (rowRejectedAt row)
  consumedAt <- traverse (decodeTime "publications.consumed_at") (rowConsumedAt row)
  expiresAt <- traverse (decodeTime "publications.expires_at") (rowExpiresAt row)
  manifest <- decodeInclusionManifest (rowInclusionManifest row)
  unless (rowPreparationGeneration row > 0) (Left (BrokerStoreDecodeError "invalid publication preparation generation"))
  pure
    PublicationRecord
      { publicationOperationId = rowOperationId row
      , publicationTaskId = tid
      , publicationAttemptId = aid
      , publicationRepositoryId = rowRepositoryId row
      , publicationInstallationId = rowInstallationId row
      , publicationBranch = rowBranch row
      , publicationBaseRef = rowBaseRef row
      , publicationBaseSha = rowBaseSha row
      , publicationParentSha = rowParentSha row
      , publicationMergeBaseSha = rowMergeBaseSha row
      , publicationExpectedOldSha = rowExpectedOldSha row
      , publicationSnapshotDigest = rowSnapshotDigest row
      , publicationPayloadDigest = rowPayloadDigest row
      , publicationRevision = rowRevision row
      , publicationPreparationGeneration = rowPreparationGeneration row
      , publicationInclusionManifest = manifest
      , publicationState = state
      , publicationPullRequestId = rowPrId row
      , publicationPullRequestNumber = rowPrNumber row
      , publicationCommitSha = rowCommitSha row
      , publicationTreeSha = rowTreeSha row
      , publicationOperatorUid = rowOperatorUid row
      , publicationRequestedAt = requestedAt
      , publicationSnapshotAt = snapshotAt
      , publicationApprovedAt = approvedAt
      , publicationRejectedAt = rejectedAt
      , publicationConsumedAt = consumedAt
      , publicationExpiresAt = expiresAt
      , publicationErrorCode = rowErrorCode row
      }

mkTaskIdOrDecode :: Text -> Either BrokerStoreError TaskId
mkTaskIdOrDecode raw =
  case mkTaskId raw of
    Left err -> Left (BrokerStoreDecodeError (show err))
    Right tid -> Right tid

mkAttemptIdOrDecode :: Text -> Either BrokerStoreError AttemptId
mkAttemptIdOrDecode raw =
  case mkAttemptId raw of
    Left err -> Left (BrokerStoreDecodeError (show err))
    Right aid -> Right aid

capabilityText :: RepositoryCapability -> Text
capabilityText capability = case capability of
  RepositoryEditable -> "editable"
  RepositoryReadOnly -> "read_only"

encodeInclusionManifest :: [Text] -> Text
encodeInclusionManifest = TE.decodeUtf8 . BL.toStrict . encode

decodeInclusionManifest :: Text -> Either BrokerStoreError [Text]
decodeInclusionManifest value =
  case eitherDecodeStrict' (TE.encodeUtf8 value) :: Either String [Text] of
    Left _ -> Left (BrokerStoreDecodeError "invalid publication inclusion manifest")
    Right manifest -> Right manifest

decodeTime :: String -> Text -> Either BrokerStoreError UTCTime
decodeTime fieldName value =
  case parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M:%S%QZ" (T.unpack value) of
    Nothing -> Left (BrokerStoreDecodeError ("invalid timestamp " <> fieldName <> ": " <> T.unpack value))
    Just time -> Right time

lastMaybe :: [a] -> Maybe a
lastMaybe = foldl' (\_ value -> Just value) Nothing
