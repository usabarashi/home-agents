{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.GitHub.BrokerStore.Types
  ( BrokerStoreError (..)
  , brokerStoreErrorText
  , RepositoryBinding (..)
  , PublicationState (..)
  , publicationStateToText
  , parsePublicationState
  , PublicationRecord (..)
  , publicationApprovalDigest
  , bindingMatchesUpdate
  , bindingMatchesPublication
  , PublicationIntent (..)
  , publicationIntentTtlSeconds
  , awaitingApprovalTtlSeconds
  , activeStates
  , isActiveState
  , retryableAutomaticStates
  , MergeState (..)
  , mergeStateToText
  , parseMergeState
  , MergeOperationRecord (..)
  , mergeRecordDigest
  , UpdateState (..)
  , updateStateToText
  , parseUpdateState
  , PullRequestUpdateRecord (..)
  , pullRequestUpdateDigest
  , pullRequestUpdateDeltaDigest
  , validDigest
  , validCommitValue
  ) where

import Data.List (sort, sortOn)
import Data.Maybe (isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (UTCTime)
import HomeAgents.GitHub (RepositoryCapability (..))
import HomeAgents.GitHub.Sha256 (sha256Hex)
import HomeAgents.Types (AttemptId, TaskId, TaskPullRequestBinding (..), attemptIdText, taskIdText)

data BrokerStoreError
  = BrokerStoreOpenError String
  | BrokerStoreQueryError String
  | BrokerStoreDecodeError String
  | BrokerBindingMissing TaskId
  | BrokerRepositoryNotEditable TaskId
  | BrokerBindingInProgress TaskId
  | BrokerPublicationNotFound Text
  | BrokerPublicationExists TaskId
  | BrokerInvalidState PublicationRecord PublicationState
  | BrokerApprovalExpired Text
  | BrokerInvalidSnapshot Text
  | BrokerInvalidApproval Text
  | BrokerMergeNotFound Text
  | BrokerMergeInvalidState MergeOperationRecord
  | BrokerMergeMethodConflict MergeOperationRecord
  | BrokerUpdateNotFound Text
  | BrokerUpdateInvalidState PullRequestUpdateRecord
  deriving stock (Eq, Show)

brokerStoreErrorText :: BrokerStoreError -> Text
brokerStoreErrorText err = case err of
  BrokerStoreOpenError message -> "cannot open broker database: " <> T.pack message
  BrokerStoreQueryError message -> "broker database error: " <> T.pack message
  BrokerStoreDecodeError message -> "invalid broker metadata: " <> T.pack message
  BrokerBindingMissing tid -> "repository binding is missing for task " <> taskIdText tid
  BrokerRepositoryNotEditable tid -> "task repository is not editable: " <> taskIdText tid
  BrokerBindingInProgress tid -> "repository binding is active for task " <> taskIdText tid
  BrokerPublicationNotFound operationId -> "publication not found: " <> operationId
  BrokerPublicationExists tid -> "publication already exists for task " <> taskIdText tid
  BrokerInvalidState record expected ->
    "publication " <> publicationOperationId record <> " is in state "
      <> publicationStateToText (publicationState record)
      <> ", expected " <> publicationStateToText expected
  BrokerApprovalExpired operationId -> "publication approval expired: " <> operationId
  BrokerInvalidSnapshot message -> "invalid publication snapshot: " <> message
  BrokerInvalidApproval message -> "invalid publication approval: " <> message
  BrokerMergeNotFound operationId -> "merge operation not found: " <> operationId
  BrokerMergeInvalidState record -> "merge operation " <> mergeOperationId record <> " is in state " <> mergeStateToText (mergeState record)
  BrokerMergeMethodConflict record -> "merge operation " <> mergeOperationId record <> " conflicts with the requested merge method"
  BrokerUpdateNotFound operationId -> "pull request update not found: " <> operationId
  BrokerUpdateInvalidState record -> "pull request update " <> pruOperationId record <> " is in state " <> updateStateToText (pruState record)

data RepositoryBinding = RepositoryBinding
  { bindingTaskId :: TaskId
  , bindingRepositoryUrl :: Text
  , bindingRepositoryId :: Integer
  , bindingOwnerId :: Integer
  , bindingOwnerLogin :: Text
  , bindingRepositoryName :: Text
  , bindingInstallationId :: Maybe Integer
  , bindingCapability :: RepositoryCapability
  , bindingDefaultBranch :: Text
  , bindingPullRequest :: Maybe TaskPullRequestBinding
  , bindingCreatedAt :: UTCTime
  , bindingUpdatedAt :: UTCTime
  }
  deriving stock (Eq, Show)

data PublicationState
  = PublicationSnapshotPending
  | PublicationCommitPending
  | PublicationSnapshotReady
  | PublicationPreparationFailed
  | PublicationApproved
  | PublicationRejected
  | PublicationExpired
  | PublicationConsumed
  | PublicationPushedPendingApproval
  | PublicationPostWriteVerificationPending
  | PublicationCompleted
  | PublicationConflict
  | PublicationFailed
  deriving stock (Eq, Show)

publicationStateToText :: PublicationState -> Text
publicationStateToText state = case state of
  PublicationSnapshotPending -> "snapshot_pending"
  PublicationCommitPending -> "commit_pending"
  PublicationSnapshotReady -> "snapshot_ready"
  PublicationPreparationFailed -> "preparation_failed"
  PublicationApproved -> "approved"
  PublicationRejected -> "rejected"
  PublicationExpired -> "expired"
  PublicationConsumed -> "consumed"
  PublicationPushedPendingApproval -> "pushed_pending_approval"
  PublicationPostWriteVerificationPending -> "post_write_verification_pending"
  PublicationCompleted -> "completed"
  PublicationConflict -> "publication_conflict"
  PublicationFailed -> "failed"

parsePublicationState :: Text -> Maybe PublicationState
parsePublicationState text = case text of
  "snapshot_pending" -> Just PublicationSnapshotPending
  "commit_pending" -> Just PublicationCommitPending
  "snapshot_ready" -> Just PublicationSnapshotReady
  "preparation_failed" -> Just PublicationPreparationFailed
  "approved" -> Just PublicationApproved
  "rejected" -> Just PublicationRejected
  "expired" -> Just PublicationExpired
  "consumed" -> Just PublicationConsumed
  "pushed_pending_approval" -> Just PublicationPushedPendingApproval
  "post_write_verification_pending" -> Just PublicationPostWriteVerificationPending
  "completed" -> Just PublicationCompleted
  "publication_conflict" -> Just PublicationConflict
  "failed" -> Just PublicationFailed
  _ -> Nothing

data PublicationRecord = PublicationRecord
  { publicationOperationId :: Text
  , publicationTaskId :: TaskId
  , publicationAttemptId :: AttemptId
  , publicationRepositoryId :: Integer
  , publicationInstallationId :: Integer
  , publicationBranch :: Text
  , publicationBaseRef :: Text
  , publicationBaseSha :: Maybe Text
  , publicationParentSha :: Maybe Text
  , publicationMergeBaseSha :: Maybe Text
  , publicationExpectedOldSha :: Maybe Text
  , publicationSnapshotDigest :: Maybe Text
  , publicationPayloadDigest :: Maybe Text
  , publicationRevision :: Integer
  , publicationPreparationGeneration :: Integer
  , publicationInclusionManifest :: [Text]
  , publicationState :: PublicationState
  , publicationPullRequestId :: Maybe Integer
  , publicationPullRequestNumber :: Maybe Integer
  , publicationCommitSha :: Maybe Text
  , publicationTreeSha :: Maybe Text
  , publicationOperatorUid :: Maybe Integer
  , publicationRequestedAt :: UTCTime
  , publicationSnapshotAt :: Maybe UTCTime
  , publicationApprovedAt :: Maybe UTCTime
  , publicationRejectedAt :: Maybe UTCTime
  , publicationConsumedAt :: Maybe UTCTime
  , publicationExpiresAt :: Maybe UTCTime
  , publicationErrorCode :: Maybe Text
  }
  deriving stock (Eq, Show)

publicationApprovalDigest :: PublicationRecord -> Text
publicationApprovalDigest record =
  encodeDigestFields
    [ ("operation_id", publicationOperationId record)
    , ("task_id", taskIdText (publicationTaskId record))
    , ("attempt_id", attemptIdText (publicationAttemptId record))
    , ("revision", T.pack (show (publicationRevision record)))
    , ("repository_id", T.pack (show (publicationRepositoryId record)))
    , ("installation_id", T.pack (show (publicationInstallationId record)))
    , ("branch", publicationBranch record)
    , ("base_ref", publicationBaseRef record)
    , ("base_sha", optionalDigestValue (publicationBaseSha record))
    , ("parent_sha", optionalDigestValue (publicationParentSha record))
    , ("merge_base_sha", optionalDigestValue (publicationMergeBaseSha record))
    , ("expected_old_sha", optionalDigestValue (publicationExpectedOldSha record))
    , ("snapshot_digest", optionalDigestValue (publicationSnapshotDigest record))
    , ("payload_digest", optionalDigestValue (publicationPayloadDigest record))
    , ("commit_sha", optionalDigestValue (publicationCommitSha record))
    , ("tree_sha", optionalDigestValue (publicationTreeSha record))
    , ("inclusion_manifest", T.intercalate "," (map lengthPrefixedValue (publicationInclusionManifest record)))
    ]
  where
    optionalDigestValue = maybe "<none>" lengthPrefixedValue

bindingMatchesUpdate :: PullRequestUpdateRecord -> RepositoryBinding -> Bool
bindingMatchesUpdate record binding =
  bindingTaskId binding == pruTaskId record
    && bindingRepositoryId binding == pruRepositoryId record
    && bindingCapability binding == RepositoryReadOnly
    && isNothing (bindingInstallationId binding)
    && case bindingPullRequest binding of
      Just pullRequest ->
        taskPullRequestNumber pullRequest == pruPullRequestNumber record
          && taskPullRequestId pullRequest == pruPullRequestId record
          && taskPullRequestHeadRepositoryId pullRequest == pruHeadRepositoryId record
          && taskPullRequestHeadRef pullRequest == pruHeadRef record
          && taskPullRequestHeadSha pullRequest == pruExpectedHeadSha record
          && taskPullRequestBaseRef pullRequest == pruBaseRef record
          && taskPullRequestBaseSha pullRequest == pruBaseSha record
      Nothing -> False

bindingMatchesPublication :: RepositoryBinding -> PublicationRecord -> Bool
bindingMatchesPublication binding record =
  bindingTaskId binding == publicationTaskId record
    && bindingRepositoryId binding == publicationRepositoryId record
    && bindingInstallationId binding == Just (publicationInstallationId record)
    && bindingCapability binding == RepositoryEditable
    && bindingDefaultBranch binding == publicationBaseRef record
    && isNothing (bindingPullRequest binding)

data PublicationIntent = PublicationIntent
  { intentTaskId :: TaskId
  , intentMode :: Text
  , intentRepositoryId :: Integer
  , intentInstallationId :: Integer
  , intentExpiresAt :: UTCTime
  , intentUpdatedAt :: UTCTime
  }
  deriving stock (Eq, Show)

encodeDigestFields :: [(Text, Text)] -> Text
encodeDigestFields fields =
  T.pack
    ( sha256Hex
        ( TE.encodeUtf8
            ( T.concat [lengthPrefixedValue key <> lengthPrefixedValue value | (key, value) <- fields]
            )
        )
    )

lengthPrefixedValue :: Text -> Text
lengthPrefixedValue value = T.pack (show (T.length value)) <> ":" <> value

publicationIntentTtlSeconds :: Integer
publicationIntentTtlSeconds = 7 * 24 * 3600

awaitingApprovalTtlSeconds :: Integer
awaitingApprovalTtlSeconds = 3600

activeStates :: [PublicationState]
activeStates =
  [ PublicationSnapshotPending
  , PublicationCommitPending
  , PublicationSnapshotReady
  , PublicationApproved
  , PublicationConsumed
  , PublicationPushedPendingApproval
  , PublicationPostWriteVerificationPending
  ]

isActiveState :: PublicationState -> Bool
isActiveState state = state `elem` activeStates

retryableAutomaticStates :: [PublicationState]
retryableAutomaticStates =
  [ PublicationPreparationFailed
  , PublicationRejected
  , PublicationExpired
  ]

data MergeState
  = MergeAwaitingApproval
  | MergeApproved
  | MergeExecuting
  | MergeMerged
  | MergeRejected
  | MergeFailed
  | MergeOutcomeUnknown
  deriving stock (Eq, Show)

mergeStateToText :: MergeState -> Text
mergeStateToText state = case state of
  MergeAwaitingApproval -> "awaiting_approval"
  MergeApproved -> "approved"
  MergeExecuting -> "executing"
  MergeMerged -> "merged"
  MergeRejected -> "rejected"
  MergeFailed -> "failed"
  MergeOutcomeUnknown -> "outcome_unknown"

parseMergeState :: Text -> Maybe MergeState
parseMergeState value = case value of
  "awaiting_approval" -> Just MergeAwaitingApproval
  "approved" -> Just MergeApproved
  "executing" -> Just MergeExecuting
  "merged" -> Just MergeMerged
  "rejected" -> Just MergeRejected
  "failed" -> Just MergeFailed
  "outcome_unknown" -> Just MergeOutcomeUnknown
  _ -> Nothing

data MergeOperationRecord = MergeOperationRecord
  { mergeOperationId :: Text
  , mergeTaskId :: TaskId
  , mergeAttemptId :: AttemptId
  , mergeRevision :: Integer
  , mergeRepositoryId :: Integer
  , mergePullRequestNumber :: Integer
  , mergePullRequestId :: Integer
  , mergeHeadRepositoryId :: Integer
  , mergeHeadSha :: Text
  , mergeBaseRef :: Text
  , mergeBaseSha :: Text
  , mergeMethod :: Text
  , mergePolicyDigest :: Text
  , mergePayloadDigest :: Text
  , mergeState :: MergeState
  , mergeCommitSha :: Maybe Text
  , mergeOperatorUid :: Maybe Integer
  , mergeRequestedAt :: UTCTime
  , mergeApprovedAt :: Maybe UTCTime
  , mergeRejectedAt :: Maybe UTCTime
  , mergeConsumedAt :: Maybe UTCTime
  , mergeExpiresAt :: Maybe UTCTime
  , mergeErrorCode :: Maybe Text
  }
  deriving stock (Eq, Show)

mergeRecordDigest :: MergeOperationRecord -> Text
mergeRecordDigest record =
  T.pack
    ( sha256Hex
        ( TE.encodeUtf8
            ( T.intercalate
                "\n"
                [ "operation_id=" <> mergeOperationId record
                , "task_id=" <> taskIdText (mergeTaskId record)
                , "attempt_id=" <> attemptIdText (mergeAttemptId record)
                , "revision=" <> T.pack (show (mergeRevision record))
                , "repository_id=" <> T.pack (show (mergeRepositoryId record))
                , "pull_request_number=" <> T.pack (show (mergePullRequestNumber record))
                , "pull_request_id=" <> T.pack (show (mergePullRequestId record))
                , "head_repository_id=" <> T.pack (show (mergeHeadRepositoryId record))
                , "head_sha=" <> mergeHeadSha record
                , "base_ref=" <> mergeBaseRef record
                , "base_sha=" <> mergeBaseSha record
                , "merge_method=" <> mergeMethod record
                , "policy_digest=" <> mergePolicyDigest record
                ]
            )
        )
    )

data UpdateState
  = UpdatePreparing
  | UpdatePreparationFailed
  | UpdateAwaitingApproval
  | UpdateApproved
  | UpdateExecuting
  | UpdateCompleted
  | UpdateRejected
  | UpdateFailed
  | UpdateOutcomeUnknown
  deriving stock (Eq, Show)

updateStateToText :: UpdateState -> Text
updateStateToText state = case state of
  UpdatePreparing -> "preparing"
  UpdatePreparationFailed -> "preparation_failed"
  UpdateAwaitingApproval -> "awaiting_approval"
  UpdateApproved -> "approved"
  UpdateExecuting -> "executing"
  UpdateCompleted -> "completed"
  UpdateRejected -> "rejected"
  UpdateFailed -> "failed"
  UpdateOutcomeUnknown -> "outcome_unknown"

parseUpdateState :: Text -> Maybe UpdateState
parseUpdateState value = case value of
  "preparing" -> Just UpdatePreparing
  "preparation_failed" -> Just UpdatePreparationFailed
  "awaiting_approval" -> Just UpdateAwaitingApproval
  "approved" -> Just UpdateApproved
  "executing" -> Just UpdateExecuting
  "completed" -> Just UpdateCompleted
  "rejected" -> Just UpdateRejected
  "failed" -> Just UpdateFailed
  "outcome_unknown" -> Just UpdateOutcomeUnknown
  _ -> Nothing

data PullRequestUpdateRecord = PullRequestUpdateRecord
  { pruOperationId :: Text
  , pruTaskId :: TaskId
  , pruAttemptId :: AttemptId
  , pruRevision :: Integer
  , pruRepositoryId :: Integer
  , pruInstallationId :: Integer
  , pruPullRequestNumber :: Integer
  , pruPullRequestId :: Integer
  , pruHeadRepositoryId :: Integer
  , pruHeadRef :: Text
  , pruExpectedHeadSha :: Text
  , pruBaseRef :: Text
  , pruBaseSha :: Text
  , pruSnapshotDigest :: Text
  , pruTreeSha :: Text
  , pruDeltaDigest :: Text
  , pruCommitMessage :: Text
  , pruPayloadDigest :: Text
  , pruPolicyDigest :: Text
  , pruState :: UpdateState
  , pruNewCommitSha :: Maybe Text
  , pruOperatorUid :: Maybe Integer
  , pruRequestedAt :: UTCTime
  , pruApprovedAt :: Maybe UTCTime
  , pruRejectedAt :: Maybe UTCTime
  , pruConsumedAt :: Maybe UTCTime
  , pruExpiresAt :: Maybe UTCTime
  , pruErrorCode :: Maybe Text
  }
  deriving stock (Eq, Show)

pullRequestUpdateDigest :: PullRequestUpdateRecord -> Text
pullRequestUpdateDigest record =
  encodeDigestFields
    [ ("operation_id", pruOperationId record)
    , ("task_id", taskIdText (pruTaskId record))
    , ("attempt_id", attemptIdText (pruAttemptId record))
    , ("revision", T.pack (show (pruRevision record)))
    , ("repository_id", T.pack (show (pruRepositoryId record)))
    , ("installation_id", T.pack (show (pruInstallationId record)))
    , ("pull_request_number", T.pack (show (pruPullRequestNumber record)))
    , ("pull_request_id", T.pack (show (pruPullRequestId record)))
    , ("head_repository_id", T.pack (show (pruHeadRepositoryId record)))
    , ("head_ref", pruHeadRef record)
    , ("expected_head_sha", pruExpectedHeadSha record)
    , ("base_ref", pruBaseRef record)
    , ("base_sha", pruBaseSha record)
    , ("snapshot_digest", pruSnapshotDigest record)
    , ("tree_sha", pruTreeSha record)
    , ("delta_digest", pruDeltaDigest record)
    , ("commit_message", pruCommitMessage record)
    , ("policy_digest", pruPolicyDigest record)
    ]

pullRequestUpdateDeltaDigest :: [(Text, Text, Text)] -> [Text] -> Text
pullRequestUpdateDeltaDigest additions deletions =
  let encodeField value = T.pack (show (T.length value)) <> ":" <> value
      encodeAddition (path, content, mode) = "A" <> encodeField path <> encodeField content <> encodeField mode
      encodeDeletion path = "D" <> encodeField path
      canonical =
        T.concat
          ( map encodeAddition (sortOn (\(path, content, mode) -> (path, content, mode)) additions)
              <> map encodeDeletion (sort deletions)
          )
   in T.pack (sha256Hex (TE.encodeUtf8 canonical))


validDigest :: Text -> Bool
validDigest value =
  not (T.null value)
    && T.length value <= 128
    && T.all (\c -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')) value

validCommitValue :: Text -> Bool
validCommitValue value = T.length value == 40 && T.all (\c -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')) value

