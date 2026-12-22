{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.GitHub.BrokerStore.Update where

import Control.Monad (when)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime, addUTCTime)
import HomeAgents.GitHub.BrokerStore.Core
import HomeAgents.GitHub.BrokerStore.Rows
import HomeAgents.GitHub.BrokerStore.Types
import HomeAgents.Persistence.Codec (encodeTime)
import HomeAgents.Types (PullRequestUpdateReconciliationResult (..), TaskId, attemptIdText, taskIdText)
import qualified Database.SQLite.Simple as SQLite
import Database.SQLite.Simple.ToField (ToField (..))

insertPullRequestUpdate :: BrokerStore -> UTCTime -> PullRequestUpdateRecord -> IO (Either BrokerStoreError (PullRequestUpdateRecord, Bool))
insertPullRequestUpdate store now candidate =
  withStore store $ do
    activeRows <-
      SQLite.query
        (brokerStoreConnection store)
        "SELECT operation_id, task_id, attempt_id, revision, repository_id, installation_id, pull_request_number, pull_request_id, head_repository_id, head_ref, expected_head_sha, base_ref, base_sha, snapshot_digest, tree_sha, delta_digest, commit_message, payload_digest, policy_digest, state, new_commit_sha, operator_uid, requested_at, approved_at, rejected_at, consumed_at, expires_at, error_code FROM pull_request_updates WHERE task_id = ? AND state IN ('preparing','awaiting_approval','approved','executing','outcome_unknown') ORDER BY revision DESC LIMIT 1"
        (SQLite.Only (taskIdText (pruTaskId candidate)))
    case activeRows of
      [row] -> case decodeUpdateRow row of
        Left err -> pure (Left err)
        Right existing -> pure (Right (existing, False))
      [] -> do
        let withTime =
              candidate
                { pruRequestedAt = now
                , pruExpiresAt =
                    case pruExpiresAt candidate of
                      Just existing -> Just existing
                      Nothing
                        | pruState candidate == UpdateAwaitingApproval ->
                            Just (addUTCTime (fromInteger awaitingApprovalTtlSeconds) now)
                        | otherwise -> Nothing
                }
        SQLite.execute
          (brokerStoreConnection store)
          "INSERT INTO pull_request_updates(operation_id, task_id, attempt_id, revision, repository_id, installation_id, pull_request_number, pull_request_id, head_repository_id, head_ref, expected_head_sha, base_ref, base_sha, snapshot_digest, tree_sha, delta_digest, commit_message, payload_digest, policy_digest, state, new_commit_sha, operator_uid, requested_at, approved_at, rejected_at, consumed_at, expires_at, error_code) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, NULL, NULL, ?, NULL, NULL, NULL, ?, NULL)"
          (UpdateInsertParameters withTime)
        pure (Right (withTime, True))
      _ -> pure (Left (BrokerStoreDecodeError "duplicate active pull request update"))

getPullRequestUpdate :: BrokerStore -> Text -> IO (Either BrokerStoreError (Maybe PullRequestUpdateRecord))
getPullRequestUpdate store operationId =
  withReadStore store $ do
    rows <- SQLite.query (brokerStoreConnection store) selectUpdateById (SQLite.Only operationId)
    pure $ case rows of
      [] -> Right Nothing
      [row] -> Just <$> decodeUpdateRow row
      _ -> Left (BrokerStoreDecodeError ("duplicate pull request update id: " <> T.unpack operationId))

getLatestPullRequestUpdate :: BrokerStore -> TaskId -> IO (Either BrokerStoreError (Maybe PullRequestUpdateRecord))
getLatestPullRequestUpdate store tid =
  withReadStore store $ do
    rows <- SQLite.query (brokerStoreConnection store) selectLatestUpdateByTask (SQLite.Only (taskIdText tid))
    pure $ case rows of
      [] -> Right Nothing
      [row] -> Just <$> decodeUpdateRow row
      _ -> Left (BrokerStoreDecodeError "duplicate latest pull request update")

listPullRequestUpdatesForTask :: BrokerStore -> TaskId -> IO (Either BrokerStoreError [PullRequestUpdateRecord])
listPullRequestUpdatesForTask store tid =
  withReadStore store $ do
    rows <- SQLite.query (brokerStoreConnection store) selectUpdatesByTask (SQLite.Only (taskIdText tid))
    pure (traverse decodeUpdateRow rows)

listAllPullRequestUpdates :: BrokerStore -> IO (Either BrokerStoreError [PullRequestUpdateRecord])
listAllPullRequestUpdates store =
  withReadStore store $ do
    rows <- SQLite.query_ (brokerStoreConnection store) selectAllUpdates
    pure (traverse decodeUpdateRow rows)

approvePullRequestUpdate :: BrokerStore -> UTCTime -> Text -> Integer -> Text -> IO (Either BrokerStoreError PullRequestUpdateRecord)
approvePullRequestUpdate store now operationId operatorUid expectedDigest =
  withLockedUpdate store operationId $ \connection record ->
    if pruState record /= UpdateAwaitingApproval
      then pure (Left (BrokerUpdateInvalidState record))
      else case pruExpiresAt record of
        Just expiresAt | now < expiresAt ->
          if expectedDigest /= pruPayloadDigest record || expectedDigest /= pullRequestUpdateDigest record
            then pure (Left (BrokerInvalidApproval "update approval digest does not match"))
            else do
              let updated =
                    record
                      { pruState = UpdateApproved
                      , pruOperatorUid = Just operatorUid
                      , pruApprovedAt = Just now
                      , pruExpiresAt = Just (addUTCTime 3600 now)
                      , pruErrorCode = Nothing
                      }
              writeUpdate connection updated
              pure (Right updated)
        _ -> do
          let expired = record {pruState = UpdateFailed, pruErrorCode = Just "approval_expired"}
          writeUpdate connection expired
          pure (Left (BrokerApprovalExpired operationId))

rejectPullRequestUpdate :: BrokerStore -> UTCTime -> Text -> Integer -> IO (Either BrokerStoreError PullRequestUpdateRecord)
rejectPullRequestUpdate store now operationId operatorUid =
  withLockedUpdate store operationId $ \connection record ->
    if pruState record `notElem` [UpdateAwaitingApproval, UpdateApproved]
      then pure (Left (BrokerUpdateInvalidState record))
      else do
        let updated = record {pruState = UpdateRejected, pruOperatorUid = Just operatorUid, pruRejectedAt = Just now}
        writeUpdate connection updated
        pure (Right updated)

beginPullRequestUpdateExecution :: BrokerStore -> UTCTime -> Text -> IO (Either BrokerStoreError PullRequestUpdateRecord)
beginPullRequestUpdateExecution store now operationId =
  withLockedUpdate store operationId $ \connection record ->
    if pruState record /= UpdateApproved
      then pure (Left (BrokerUpdateInvalidState record))
      else case pruExpiresAt record of
        Just expiresAt | now < expiresAt -> do
          let updated = record {pruState = UpdateExecuting, pruConsumedAt = Just now, pruErrorCode = Nothing}
          writeUpdate connection updated
          pure (Right updated)
        _ -> do
          let expired = record {pruState = UpdateFailed, pruErrorCode = Just "approval_expired"}
          writeUpdate connection expired
          pure (Left (BrokerApprovalExpired operationId))

completePullRequestUpdate :: BrokerStore -> UTCTime -> Text -> Text -> IO (Either BrokerStoreError PullRequestUpdateRecord)
completePullRequestUpdate store _now operationId newCommitSha
  | not (validCommitValue newCommitSha) = pure (Left (BrokerInvalidApproval "update commit SHA must be 40-character hex"))
  | otherwise =
      withLockedUpdate store operationId $ \connection record ->
        if pruState record /= UpdateExecuting
          then pure (Left (BrokerUpdateInvalidState record))
          else do
            let updated = record {pruState = UpdateCompleted, pruNewCommitSha = Just newCommitSha, pruErrorCode = Nothing}
            writeUpdate connection updated
            pure (Right updated)

markPullRequestUpdateFailed :: BrokerStore -> UTCTime -> Text -> Text -> IO (Either BrokerStoreError PullRequestUpdateRecord)
markPullRequestUpdateFailed store _now operationId errorCode =
  withLockedUpdate store operationId $ \connection record ->
    if pruState record /= UpdateApproved && pruState record /= UpdateExecuting
      then pure (Left (BrokerUpdateInvalidState record))
      else do
        let updated = record {pruState = UpdateFailed, pruErrorCode = Just errorCode}
        writeUpdate connection updated
        pure (Right updated)

markPullRequestUpdateOutcomeUnknown :: BrokerStore -> UTCTime -> Text -> IO (Either BrokerStoreError PullRequestUpdateRecord)
markPullRequestUpdateOutcomeUnknown store _now operationId =
  withLockedUpdate store operationId $ \connection record ->
    if pruState record /= UpdateExecuting
      then pure (Left (BrokerUpdateInvalidState record))
      else do
        let updated = record {pruState = UpdateOutcomeUnknown, pruErrorCode = Just "update_outcome_unknown"}
        writeUpdate connection updated
        pure (Right updated)

reconcilePullRequestUpdate :: BrokerStore -> UTCTime -> Text -> PullRequestUpdateReconciliationResult -> IO (Either BrokerStoreError PullRequestUpdateRecord)
reconcilePullRequestUpdate store _now operationId result =
  withLockedUpdate store operationId $ \connection record ->
    if pruState record /= UpdateOutcomeUnknown && pruState record /= UpdateExecuting
      then pure (Left (BrokerUpdateInvalidState record))
      else do
        let updated = case result of
              UpdateReconciledSucceeded sha ->
                record {pruState = UpdateCompleted, pruNewCommitSha = Just sha, pruErrorCode = Nothing}
              UpdateReconciledNotApplied ->
                record {pruState = UpdateFailed, pruErrorCode = Just "reconciled_not_applied"}
              UpdateReconciledConflict ->
                record {pruState = UpdateFailed, pruErrorCode = Just "reconciled_conflict"}
        writeUpdate connection updated
        pure (Right updated)

withLockedUpdate ::
  BrokerStore ->
  Text ->
  (SQLite.Connection -> PullRequestUpdateRecord -> IO (Either BrokerStoreError PullRequestUpdateRecord)) ->
  IO (Either BrokerStoreError PullRequestUpdateRecord)
withLockedUpdate store operationId action =
  withStore store $ do
    rows <- SQLite.query (brokerStoreConnection store) selectUpdateById (SQLite.Only operationId)
    case rows of
      [] -> pure (Left (BrokerUpdateNotFound operationId))
      [row] -> case decodeUpdateRow row of
        Left err -> pure (Left err)
        Right record -> action (brokerStoreConnection store) record
      _ -> pure (Left (BrokerStoreDecodeError ("duplicate pull request update id: " <> T.unpack operationId)))

newtype UpdateInsertParameters = UpdateInsertParameters PullRequestUpdateRecord

instance SQLite.ToRow UpdateInsertParameters where
  toRow (UpdateInsertParameters record) =
    [ toField (pruOperationId record)
    , toField (taskIdText (pruTaskId record))
    , toField (attemptIdText (pruAttemptId record))
    , toField (pruRevision record)
    , toField (pruRepositoryId record)
    , toField (pruInstallationId record)
    , toField (pruPullRequestNumber record)
    , toField (pruPullRequestId record)
    , toField (pruHeadRepositoryId record)
    , toField (pruHeadRef record)
    , toField (pruExpectedHeadSha record)
    , toField (pruBaseRef record)
    , toField (pruBaseSha record)
    , toField (pruSnapshotDigest record)
    , toField (pruTreeSha record)
    , toField (pruDeltaDigest record)
    , toField (pruCommitMessage record)
    , toField (pruPayloadDigest record)
    , toField (pruPolicyDigest record)
    , toField (updateStateToText (pruState record))
    , toField (encodeTime (pruRequestedAt record))
    , toField (fmap encodeTime (pruExpiresAt record))
    ]

newtype UpdateUpdateParameters = UpdateUpdateParameters PullRequestUpdateRecord

instance SQLite.ToRow UpdateUpdateParameters where
  toRow (UpdateUpdateParameters record) =
    [ toField (updateStateToText (pruState record))
    , toField (pruNewCommitSha record)
    , toField (pruOperatorUid record)
    , toField (fmap encodeTime (pruApprovedAt record))
    , toField (fmap encodeTime (pruRejectedAt record))
    , toField (fmap encodeTime (pruConsumedAt record))
    , toField (fmap encodeTime (pruExpiresAt record))
    , toField (pruErrorCode record)
    , toField (pruSnapshotDigest record)
    , toField (pruTreeSha record)
    , toField (pruDeltaDigest record)
    , toField (pruPayloadDigest record)
    , toField (pruPolicyDigest record)
    , toField (pruOperationId record)
    ]

writeUpdate :: SQLite.Connection -> PullRequestUpdateRecord -> IO ()
writeUpdate connection record =
  SQLite.execute
    connection
    "UPDATE pull_request_updates SET state = ?, new_commit_sha = ?, operator_uid = ?, approved_at = ?, rejected_at = ?, consumed_at = ?, expires_at = ?, error_code = ?, snapshot_digest = ?, tree_sha = ?, delta_digest = ?, payload_digest = ?, policy_digest = ? WHERE operation_id = ?"
    (UpdateUpdateParameters record)

requestPullRequestUpdateOperation :: BrokerStore -> UTCTime -> PullRequestUpdateRecord -> IO (Either BrokerStoreError (PullRequestUpdateRecord, Bool))
requestPullRequestUpdateOperation store now candidate =
  withStore store $ do
    activeRows <-
      SQLite.query
        (brokerStoreConnection store)
        "SELECT operation_id, task_id, attempt_id, revision, repository_id, installation_id, pull_request_number, pull_request_id, head_repository_id, head_ref, expected_head_sha, base_ref, base_sha, snapshot_digest, tree_sha, delta_digest, commit_message, payload_digest, policy_digest, state, new_commit_sha, operator_uid, requested_at, approved_at, rejected_at, consumed_at, expires_at, error_code FROM pull_request_updates WHERE task_id = ? AND state IN ('preparing','awaiting_approval','approved','executing','outcome_unknown') ORDER BY revision DESC LIMIT 1"
        (SQLite.Only (taskIdText (pruTaskId candidate)))
    case activeRows of
      [row] -> case decodeUpdateRow row of
        Left err -> pure (Left err)
        Right existing -> pure (Right (existing, False))
      [] -> do
        revisionRows <-
          SQLite.query
            (brokerStoreConnection store)
            "SELECT COALESCE(MAX(revision), 0) FROM pull_request_updates WHERE task_id = ?"
            (SQLite.Only (taskIdText (pruTaskId candidate)))
        let revision = case revisionRows of
              [SQLite.Only value] -> value + 1
              _ -> 1
            operationId = "update-" <> taskIdText (pruTaskId candidate) <> "-" <> T.pack (show revision)
            commitMessage =
              "home-agents: update pull request "
                <> T.pack (show (pruPullRequestNumber candidate))
                <> " from task "
                <> taskIdText (pruTaskId candidate)
                <> " revision "
                <> T.pack (show revision)
                <> "\n\nTask: "
                <> taskIdText (pruTaskId candidate)
                <> "\nOperation: "
                <> operationId
                <> "\n"
            record =
              candidate
                { pruOperationId = operationId
                , pruRevision = revision
                , pruSnapshotDigest = ""
                , pruTreeSha = ""
                , pruDeltaDigest = ""
                , pruCommitMessage = commitMessage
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
        SQLite.execute
          (brokerStoreConnection store)
          "INSERT INTO pull_request_updates(operation_id, task_id, attempt_id, revision, repository_id, installation_id, pull_request_number, pull_request_id, head_repository_id, head_ref, expected_head_sha, base_ref, base_sha, snapshot_digest, tree_sha, delta_digest, commit_message, payload_digest, policy_digest, state, new_commit_sha, operator_uid, requested_at, approved_at, rejected_at, consumed_at, expires_at, error_code) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, NULL, NULL, ?, NULL, NULL, NULL, ?, NULL)"
          (UpdateInsertParameters record)
        pure (Right (record, True))
      _ -> pure (Left (BrokerStoreDecodeError "duplicate active pull request update"))

completePullRequestUpdatePreparation :: BrokerStore -> UTCTime -> Text -> Text -> Text -> Text -> Text -> IO (Either BrokerStoreError PullRequestUpdateRecord)
completePullRequestUpdatePreparation store now operationId snapshotDigestValue treeShaValue deltaDigestValue policyDigestValue
  | T.null snapshotDigestValue || T.length snapshotDigestValue > 128 = pure (Left (BrokerInvalidSnapshot "update snapshot digest is invalid"))
  | not (validCommitValue treeShaValue) = pure (Left (BrokerInvalidSnapshot "update tree SHA must be 40-character hex"))
  | not (validDigest deltaDigestValue) || T.length deltaDigestValue /= 64 = pure (Left (BrokerInvalidApproval "update delta digest must be 64-character hex"))
  | not (validDigest policyDigestValue) || T.length policyDigestValue /= 64 = pure (Left (BrokerInvalidApproval "update policy digest must be 64-character hex"))
  | otherwise =
      withLockedUpdate store operationId $ \connection record ->
        if pruState record /= UpdatePreparing
          then pure (Left (BrokerUpdateInvalidState record))
          else do
            let withDigests =
                  record
                    { pruSnapshotDigest = snapshotDigestValue
                    , pruTreeSha = treeShaValue
                    , pruDeltaDigest = deltaDigestValue
                    , pruPolicyDigest = policyDigestValue
                    }
                updated =
                  withDigests
                    { pruPayloadDigest = pullRequestUpdateDigest withDigests
                    , pruState = UpdateAwaitingApproval
                    , pruExpiresAt = Just (addUTCTime (fromInteger awaitingApprovalTtlSeconds) now)
                    , pruErrorCode = Nothing
                    }
            writeUpdate connection updated
            pure (Right updated)

markPullRequestUpdatePreparationFailed :: BrokerStore -> Text -> Text -> IO (Either BrokerStoreError PullRequestUpdateRecord)
markPullRequestUpdatePreparationFailed store operationId errorCode =
  withLockedUpdate store operationId $ \connection record ->
    if pruState record /= UpdatePreparing
      then pure (Left (BrokerUpdateInvalidState record))
      else do
        let updated = record {pruState = UpdatePreparationFailed, pruErrorCode = Just errorCode}
        writeUpdate connection updated
        pure (Right updated)

