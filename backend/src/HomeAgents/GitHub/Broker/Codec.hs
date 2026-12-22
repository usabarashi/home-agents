{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.GitHub.Broker.Codec
  ( bindingValue
  , publicationValue
  , mergeValue
  , updateValue
  , formatTimeValue
  , capabilityText
  ) where

import Data.Aeson (Value, object, (.=))
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime, defaultTimeLocale, formatTime)
import HomeAgents.GitHub (RepositoryCapability (..))
import HomeAgents.GitHub.BrokerStore
import HomeAgents.Types (attemptIdText, taskIdText)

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

