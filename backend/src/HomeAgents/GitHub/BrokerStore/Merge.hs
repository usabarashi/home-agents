{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.GitHub.BrokerStore.Merge where

import Control.Monad (when)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime, addUTCTime)
import HomeAgents.GitHub.BrokerStore.Core
import HomeAgents.GitHub.BrokerStore.Rows
import HomeAgents.GitHub.BrokerStore.Types
import HomeAgents.Persistence.Codec (encodeTime)
import HomeAgents.Types (MergeReconciliationResult (..), TaskId, attemptIdText, taskIdText)
import qualified Database.SQLite.Simple as SQLite
import Database.SQLite.Simple.ToField (ToField (..))

requestMergeOperation :: BrokerStore -> UTCTime -> MergeOperationRecord -> IO (Either BrokerStoreError (MergeOperationRecord, Bool))
requestMergeOperation store now candidate =
  withStore store $ do
    activeRows <-
      SQLite.query
        (brokerStoreConnection store)
        "SELECT operation_id, task_id, attempt_id, revision, repository_id, pull_request_number, pull_request_id, head_repository_id, head_sha, base_ref, base_sha, merge_method, policy_digest, payload_digest, state, merge_commit_sha, operator_uid, requested_at, approved_at, rejected_at, consumed_at, expires_at, error_code FROM merge_operations WHERE task_id = ? AND state IN ('awaiting_approval','approved','executing','outcome_unknown') ORDER BY revision DESC LIMIT 1"
        (SQLite.Only (taskIdText (mergeTaskId candidate)))
    case activeRows of
      [row] -> case decodeMergeOperationRow row of
        Left err -> pure (Left err)
        Right existing
          | mergeMethod existing == mergeMethod candidate -> pure (Right (existing, False))
          | otherwise -> pure (Left (BrokerMergeMethodConflict existing))
      [] -> do
        revisionRows <-
          SQLite.query
            (brokerStoreConnection store)
            "SELECT COALESCE(MAX(revision), 0) FROM merge_operations WHERE task_id = ?"
            (SQLite.Only (taskIdText (mergeTaskId candidate)))
        let revision = case revisionRows of
              [SQLite.Only value] -> value + 1
              _ -> 1
            operationId = "merge-" <> taskIdText (mergeTaskId candidate) <> "-" <> T.pack (show revision)
            withIdentity =
              candidate
                { mergeOperationId = operationId
                , mergeRevision = revision
                , mergeRequestedAt = now
                , mergeExpiresAt = Just (addUTCTime (fromInteger awaitingApprovalTtlSeconds) now)
                , mergeState = MergeAwaitingApproval
                , mergePayloadDigest = ""
                }
            record = withIdentity {mergePayloadDigest = mergeRecordDigest withIdentity}
        SQLite.execute
          (brokerStoreConnection store)
          "INSERT INTO merge_operations(operation_id, task_id, attempt_id, revision, repository_id, pull_request_number, pull_request_id, head_repository_id, head_sha, base_ref, base_sha, merge_method, policy_digest, payload_digest, state, merge_commit_sha, operator_uid, requested_at, approved_at, rejected_at, consumed_at, expires_at, error_code) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, NULL, NULL, ?, NULL, NULL, NULL, ?, NULL)"
          (MergeInsertParameters record)
        pure (Right (record, True))
      _ -> pure (Left (BrokerStoreDecodeError "duplicate active merge operation"))

getMergeOperation :: BrokerStore -> Text -> IO (Either BrokerStoreError (Maybe MergeOperationRecord))
getMergeOperation store operationId =
  withReadStore store $ do
    rows <- SQLite.query (brokerStoreConnection store) selectMergeOperationById (SQLite.Only operationId)
    pure $ case rows of
      [] -> Right Nothing
      [row] -> Just <$> decodeMergeOperationRow row
      _ -> Left (BrokerStoreDecodeError ("duplicate merge operation id: " <> T.unpack operationId))

getLatestMergeForTask :: BrokerStore -> TaskId -> IO (Either BrokerStoreError (Maybe MergeOperationRecord))
getLatestMergeForTask store tid =
  withReadStore store $ do
    rows <- SQLite.query (brokerStoreConnection store) selectLatestMergeByTask (SQLite.Only (taskIdText tid))
    pure $ case rows of
      [] -> Right Nothing
      [row] -> Just <$> decodeMergeOperationRow row
      _ -> Left (BrokerStoreDecodeError "duplicate latest merge operation")

listMergesForTask :: BrokerStore -> TaskId -> IO (Either BrokerStoreError [MergeOperationRecord])
listMergesForTask store tid =
  withReadStore store $ do
    rows <- SQLite.query (brokerStoreConnection store) selectMergesByTask (SQLite.Only (taskIdText tid))
    pure (traverse decodeMergeOperationRow rows)

listAllMergeOperations :: BrokerStore -> IO (Either BrokerStoreError [MergeOperationRecord])
listAllMergeOperations store =
  withReadStore store $ do
    rows <- SQLite.query_ (brokerStoreConnection store) selectAllMergeOperations
    pure (traverse decodeMergeOperationRow rows)

approveMergeOperation :: BrokerStore -> UTCTime -> Text -> Integer -> Text -> IO (Either BrokerStoreError MergeOperationRecord)
approveMergeOperation store now operationId operatorUid expectedDigest =
  withLockedMergeOperation store operationId $ \connection record ->
    if mergeState record /= MergeAwaitingApproval
      then pure (Left (BrokerMergeInvalidState record))
      else case mergeExpiresAt record of
        Just expiresAt | now < expiresAt ->
          if expectedDigest /= mergePayloadDigest record || expectedDigest /= mergeRecordDigest record
            then pure (Left (BrokerInvalidApproval "merge approval digest does not match"))
            else do
              let updated =
                    record
                      { mergeState = MergeApproved
                      , mergeOperatorUid = Just operatorUid
                      , mergeApprovedAt = Just now
                      , mergeExpiresAt = Just (addUTCTime 3600 now)
                      , mergeErrorCode = Nothing
                      }
              writeMergeOperation connection updated
              pure (Right updated)
        _ -> do
          let expired = record {mergeState = MergeFailed, mergeErrorCode = Just "approval_expired"}
          writeMergeOperation connection expired
          pure (Left (BrokerApprovalExpired operationId))

rejectMergeOperation :: BrokerStore -> UTCTime -> Text -> Integer -> IO (Either BrokerStoreError MergeOperationRecord)
rejectMergeOperation store now operationId operatorUid =
  withLockedMergeOperation store operationId $ \connection record ->
    if mergeState record `notElem` [MergeAwaitingApproval, MergeApproved]
      then pure (Left (BrokerMergeInvalidState record))
      else do
        let updated =
              record
                { mergeState = MergeRejected
                , mergeOperatorUid = Just operatorUid
                , mergeRejectedAt = Just now
                }
        writeMergeOperation connection updated
        pure (Right updated)

reconcileMergeOperation :: BrokerStore -> UTCTime -> Text -> MergeReconciliationResult -> IO (Either BrokerStoreError MergeOperationRecord)
reconcileMergeOperation store _now operationId result =
  withLockedMergeOperation store operationId $ \connection record ->
    if mergeState record /= MergeOutcomeUnknown && mergeState record /= MergeExecuting
      then pure (Left (BrokerMergeInvalidState record))
      else do
        let updated = case result of
              MergeReconciledMerged maybeSha ->
                record
                  { mergeState = MergeMerged
                  , mergeCommitSha = maybeSha
                  , mergeErrorCode = Nothing
                  }
              MergeReconciledOpen ->
                record {mergeState = MergeFailed, mergeErrorCode = Just "reconciled_open"}
              MergeReconciledClosed ->
                record {mergeState = MergeFailed, mergeErrorCode = Just "reconciled_closed"}
        writeMergeOperation connection updated
        pure (Right updated)

beginMergeExecution :: BrokerStore -> UTCTime -> Text -> IO (Either BrokerStoreError MergeOperationRecord)
beginMergeExecution store now operationId =
  withLockedMergeOperation store operationId $ \connection record ->
    if mergeState record /= MergeApproved
      then pure (Left (BrokerMergeInvalidState record))
      else case mergeExpiresAt record of
        Just expiresAt | now < expiresAt -> do
          let updated =
                record
                  { mergeState = MergeExecuting
                  , mergeConsumedAt = Just now
                  , mergeErrorCode = Nothing
                  }
          writeMergeOperation connection updated
          pure (Right updated)
        _ -> do
          let expired = record {mergeState = MergeFailed, mergeErrorCode = Just "approval_expired"}
          writeMergeOperation connection expired
          pure (Left (BrokerApprovalExpired operationId))

completeMergeOperation :: BrokerStore -> UTCTime -> Text -> Text -> IO (Either BrokerStoreError MergeOperationRecord)
completeMergeOperation store _now operationId mergeCommitShaValue
  | not (validCommitValue mergeCommitShaValue) = pure (Left (BrokerInvalidApproval "merge commit SHA must be 40-character hex"))
  | otherwise =
      withLockedMergeOperation store operationId $ \connection record ->
        if mergeState record /= MergeExecuting
          then pure (Left (BrokerMergeInvalidState record))
          else do
            let updated =
                  record
                    { mergeState = MergeMerged
                    , mergeCommitSha = Just mergeCommitShaValue
                    , mergeErrorCode = Nothing
                    }
            writeMergeOperation connection updated
            pure (Right updated)

markMergeFailed :: BrokerStore -> UTCTime -> Text -> Text -> IO (Either BrokerStoreError MergeOperationRecord)
markMergeFailed store _now operationId errorCode =
  withLockedMergeOperation store operationId $ \connection record ->
    if mergeState record /= MergeApproved && mergeState record /= MergeExecuting
      then pure (Left (BrokerMergeInvalidState record))
      else do
        let updated = record {mergeState = MergeFailed, mergeErrorCode = Just errorCode}
        writeMergeOperation connection updated
        pure (Right updated)

markMergeOutcomeUnknown :: BrokerStore -> UTCTime -> Text -> IO (Either BrokerStoreError MergeOperationRecord)
markMergeOutcomeUnknown store _now operationId =
  withLockedMergeOperation store operationId $ \connection record ->
    if mergeState record /= MergeExecuting
      then pure (Left (BrokerMergeInvalidState record))
      else do
        let updated = record {mergeState = MergeOutcomeUnknown, mergeErrorCode = Just "merge_outcome_unknown"}
        writeMergeOperation connection updated
        pure (Right updated)

withLockedMergeOperation ::
  BrokerStore ->
  Text ->
  (SQLite.Connection -> MergeOperationRecord -> IO (Either BrokerStoreError MergeOperationRecord)) ->
  IO (Either BrokerStoreError MergeOperationRecord)
withLockedMergeOperation store operationId action =
  withStore store $ do
    rows <- SQLite.query (brokerStoreConnection store) selectMergeOperationById (SQLite.Only operationId)
    case rows of
      [] -> pure (Left (BrokerMergeNotFound operationId))
      [row] -> case decodeMergeOperationRow row of
        Left err -> pure (Left err)
        Right record -> action (brokerStoreConnection store) record
      _ -> pure (Left (BrokerStoreDecodeError ("duplicate merge operation id: " <> T.unpack operationId)))

newtype MergeInsertParameters = MergeInsertParameters MergeOperationRecord

instance SQLite.ToRow MergeInsertParameters where
  toRow (MergeInsertParameters record) =
    [ toField (mergeOperationId record)
    , toField (taskIdText (mergeTaskId record))
    , toField (attemptIdText (mergeAttemptId record))
    , toField (mergeRevision record)
    , toField (mergeRepositoryId record)
    , toField (mergePullRequestNumber record)
    , toField (mergePullRequestId record)
    , toField (mergeHeadRepositoryId record)
    , toField (mergeHeadSha record)
    , toField (mergeBaseRef record)
    , toField (mergeBaseSha record)
    , toField (mergeMethod record)
    , toField (mergePolicyDigest record)
    , toField (mergePayloadDigest record)
    , toField (mergeStateToText (mergeState record))
    , toField (encodeTime (mergeRequestedAt record))
    , toField (fmap encodeTime (mergeExpiresAt record))
    ]

newtype MergeUpdateParameters = MergeUpdateParameters MergeOperationRecord

instance SQLite.ToRow MergeUpdateParameters where
  toRow (MergeUpdateParameters record) =
    [ toField (mergeStateToText (mergeState record))
    , toField (mergeCommitSha record)
    , toField (mergeOperatorUid record)
    , toField (fmap encodeTime (mergeApprovedAt record))
    , toField (fmap encodeTime (mergeRejectedAt record))
    , toField (fmap encodeTime (mergeConsumedAt record))
    , toField (fmap encodeTime (mergeExpiresAt record))
    , toField (mergeErrorCode record)
    , toField (mergeOperationId record)
    ]

writeMergeOperation :: SQLite.Connection -> MergeOperationRecord -> IO ()
writeMergeOperation connection record =
  SQLite.execute
    connection
    "UPDATE merge_operations SET state = ?, merge_commit_sha = ?, operator_uid = ?, approved_at = ?, rejected_at = ?, consumed_at = ?, expires_at = ?, error_code = ? WHERE operation_id = ?"
    (MergeUpdateParameters record)

