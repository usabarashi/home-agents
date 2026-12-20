{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module HomeAgents.GitHub.BrokerStore
  ( BrokerStore
  , BrokerStoreError (..)
  , brokerStoreErrorText
  , openBrokerStore
  , closeBrokerStore
  , RepositoryBinding (..)
  , PublicationState (..)
  , publicationStateToText
  , parsePublicationState
  , PublicationRecord (..)
  , publicationApprovalDigest
  , PublicationIntent (..)
  , bindingMatchesUpdate
  , bindingMatchesPublication
  , upsertBinding
  , getBinding
  , requestPublication
  , requestPublicationWithStatus
  , requestPublicationWithStatusBranch
  , requestAutomaticPublicationWithStatusBranch
  , getPublication
  , getPublicationByTask
  , listPublicationsForTask
  , recordPublicationSnapshot
  , approvePublication
  , rejectPublication
  , consumeApproval
  , beginPostWriteVerification
  , completePublication
  , markPublicationPushedPendingApproval
  , markPublicationConflict
  , markPublicationFailed
  , markApprovedPublicationFailed
  , expireApprovedPublication
  , markPublicationPreparationFailed
  , recordPublicationPullRequest
  , completePublicationCommit
  , resetPublicationSnapshot
  , listAllPublications
  , MergeState (..)
  , mergeStateToText
  , parseMergeState
  , MergeOperationRecord (..)
  , mergeRecordDigest
  , requestMergeOperation
  , getMergeOperation
  , getLatestMergeForTask
  , listMergesForTask
  , listAllMergeOperations
  , approveMergeOperation
  , rejectMergeOperation
  , beginMergeExecution
  , completeMergeOperation
  , markMergeFailed
  , markMergeOutcomeUnknown
  , reconcileMergeOperation
  , UpdateState (..)
  , updateStateToText
  , parseUpdateState
  , PullRequestUpdateRecord (..)
  , pullRequestUpdateDigest
  , pullRequestUpdateDeltaDigest
  , insertPullRequestUpdate
  , getPullRequestUpdate
  , getLatestPullRequestUpdate
  , listPullRequestUpdatesForTask
  , listAllPullRequestUpdates
  , approvePullRequestUpdate
  , rejectPullRequestUpdate
  , beginPullRequestUpdateExecution
  , completePullRequestUpdate
  , markPullRequestUpdateFailed
  , markPullRequestUpdateOutcomeUnknown
  , reconcilePullRequestUpdate
  , requestPullRequestUpdateOperation
  , completePullRequestUpdatePreparation
  , markPullRequestUpdatePreparationFailed
  , setPublicationInclusionManifestBeforePrepare
  , autoApprovePublication
  , setPublicationIntent
  , getPublicationIntent
  ) where

import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Exception (AsyncException, SomeAsyncException, SomeException, fromException, mask, onException, throwIO, try)
import Control.Monad (unless, when)
import Data.Aeson (eitherDecodeStrict', encode)
import Data.List (sort, sortOn)
import qualified Data.ByteString.Lazy as BL
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (UTCTime, addUTCTime, defaultTimeLocale, formatTime, parseTimeM)
import HomeAgents.GitHub
  ( RepositoryCapability (..)
  , taskBranchName
  )
import HomeAgents.GitHub.Sha256 (sha256Hex)
import HomeAgents.Types (AttemptId, MergeReconciliationResult (..), PullRequestUpdateReconciliationResult (..), TaskId, TaskPullRequestBinding (..), attemptIdText, mkAttemptId, mkTaskId, taskIdText)
import qualified Database.SQLite.Simple as SQLite
import Database.SQLite.Simple.FromRow (FromRow (..), field)
import Database.SQLite.Simple.ToField (ToField (..))
import System.Directory (createDirectoryIfMissing)

data BrokerStore = BrokerStore
  { brokerStoreConnection :: SQLite.Connection
  , brokerStoreLock :: MVar ()
  }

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
  BrokerUpdateNotFound operationId -> "pull request update not found: " <> operationId
  BrokerUpdateInvalidState record -> "pull request update " <> pruOperationId record <> " is in state " <> updateStateToText (pruState record)

openBrokerStore :: FilePath -> IO (Either BrokerStoreError BrokerStore)
openBrokerStore path = do
  result <- try $ do
    createDirectoryIfMissing True (parentDirectory path)
    connection <- SQLite.open path
    SQLite.execute_ connection "PRAGMA foreign_keys = ON"
    ensureBrokerSchema connection
    lock <- newMVar ()
    pure (BrokerStore connection lock)
  pure $ case result of
    Left exception -> Left (BrokerStoreOpenError (show (exception :: SomeException)))
    Right store -> Right store

closeBrokerStore :: BrokerStore -> IO ()
closeBrokerStore = SQLite.close . brokerStoreConnection

parentDirectory :: FilePath -> FilePath
parentDirectory path =
  case break (== '/') (reverse path) of
    (_, []) -> "."
    (_, _ : rest) -> reverse rest

ensureBrokerSchema :: SQLite.Connection -> IO ()
ensureBrokerSchema connection =
  withTransaction connection $ do
    SQLite.execute_
      connection
      "CREATE TABLE IF NOT EXISTS broker_meta (key TEXT PRIMARY KEY, value TEXT NOT NULL)"
    SQLite.execute_
      connection
      "CREATE TABLE IF NOT EXISTS repository_bindings (\
      \ task_id TEXT PRIMARY KEY,\
      \ repository_url TEXT NOT NULL,\
      \ repository_id INTEGER NOT NULL,\
      \ owner_id INTEGER NOT NULL,\
      \ owner_login TEXT NOT NULL,\
      \ repository_name TEXT NOT NULL,\
      \ installation_id INTEGER,\
      \ capability TEXT NOT NULL CHECK(capability IN ('editable','read_only')),\
      \ default_branch TEXT NOT NULL,\
      \ pull_request_json TEXT,\
      \ created_at TEXT NOT NULL,\
      \ updated_at TEXT NOT NULL\
      \)"
    SQLite.execute_
      connection
      "CREATE TABLE IF NOT EXISTS publications (\
      \ operation_id TEXT PRIMARY KEY,\
      \ task_id TEXT NOT NULL,\
      \ attempt_id TEXT NOT NULL,\
      \ repository_id INTEGER NOT NULL,\
      \ installation_id INTEGER NOT NULL,\
      \ branch TEXT NOT NULL,\
      \ base_ref TEXT NOT NULL,\
      \ base_sha TEXT,\
      \ parent_sha TEXT,\
      \ merge_base_sha TEXT,\
      \ expected_old_sha TEXT,\
      \ snapshot_digest TEXT,\
      \ payload_digest TEXT,\
      \ revision INTEGER NOT NULL CHECK(revision > 0),\
      \ state TEXT NOT NULL,\
      \ pr_id INTEGER,\
      \ pr_number INTEGER,\
      \ commit_sha TEXT,\
      \ tree_sha TEXT,\
      \ operator_uid INTEGER,\
      \ requested_at TEXT NOT NULL,\
      \ snapshot_at TEXT,\
      \ approved_at TEXT,\
      \ rejected_at TEXT,\
      \ consumed_at TEXT,\
      \ expires_at TEXT,\
      \ error_code TEXT,\
      \ preparation_generation INTEGER NOT NULL CHECK(preparation_generation > 0),\
      \ inclusion_manifest_json TEXT NOT NULL,\
      \ UNIQUE(task_id, revision)\
      \)"
    SQLite.execute_
      connection
      "CREATE INDEX IF NOT EXISTS publications_task_idx ON publications(task_id, revision)"
    SQLite.execute_
      connection
      "CREATE INDEX IF NOT EXISTS publications_state_idx ON publications(state)"
    SQLite.execute_
      connection
      "INSERT OR IGNORE INTO broker_meta(key, value) VALUES ('schema_version', '1')"
    versions <- SQLite.query_ connection "SELECT value FROM broker_meta WHERE key = 'schema_version'" :: IO [SQLite.Only Text]
    case versions of
      [SQLite.Only "1"] -> do
        columns <- SQLite.query_ connection "SELECT name FROM pragma_table_info('publications')" :: IO [SQLite.Only Text]
        let hasColumn name = not (null [() | SQLite.Only value <- columns, value == name])
        when (not (hasColumn "pr_id")) (SQLite.execute_ connection "ALTER TABLE publications ADD COLUMN pr_id INTEGER")
        when (not (hasColumn "pr_number")) (SQLite.execute_ connection "ALTER TABLE publications ADD COLUMN pr_number INTEGER")
        SQLite.execute_ connection "UPDATE broker_meta SET value = '2' WHERE key = 'schema_version'"
        migrateToThree connection
        migrateToFour connection
        migrateToFive connection
        migrateToSix connection
        migrateToSeven connection
        migrateToEight connection
        migrateToNine connection
        migrateToTen connection
        migrateToEleven connection
      [SQLite.Only "2"] -> migrateToThree connection >> migrateToFour connection >> migrateToFive connection >> migrateToSix connection >> migrateToSeven connection >> migrateToEight connection >> migrateToNine connection >> migrateToTen connection >> migrateToEleven connection
      [SQLite.Only "3"] -> migrateToFour connection >> migrateToFive connection >> migrateToSix connection >> migrateToSeven connection >> migrateToEight connection >> migrateToNine connection >> migrateToTen connection >> migrateToEleven connection
      [SQLite.Only "4"] -> migrateToFive connection >> migrateToSix connection >> migrateToSeven connection >> migrateToEight connection >> migrateToNine connection >> migrateToTen connection >> migrateToEleven connection
      [SQLite.Only "5"] -> migrateToSix connection >> migrateToSeven connection >> migrateToEight connection >> migrateToNine connection >> migrateToTen connection >> migrateToEleven connection
      [SQLite.Only "6"] -> migrateToSeven connection >> migrateToEight connection >> migrateToNine connection >> migrateToTen connection >> migrateToEleven connection
      [SQLite.Only "7"] -> migrateToEight connection >> migrateToNine connection >> migrateToTen connection >> migrateToEleven connection
      [SQLite.Only "8"] -> migrateToNine connection >> migrateToTen connection >> migrateToEleven connection
      [SQLite.Only "9"] -> migrateToTen connection >> migrateToEleven connection
      [SQLite.Only "10"] -> migrateToEleven connection
      [SQLite.Only "11"] -> pure ()
      _ -> fail "unsupported broker database schema version"

migrateToThree :: SQLite.Connection -> IO ()
migrateToThree connection = do
  columns <- SQLite.query_ connection "SELECT name FROM pragma_table_info('publications')" :: IO [SQLite.Only Text]
  let hasColumn name = not (null [() | SQLite.Only value <- columns, value == name])
  when (not (hasColumn "commit_sha")) (SQLite.execute_ connection "ALTER TABLE publications ADD COLUMN commit_sha TEXT")
  when (not (hasColumn "tree_sha")) (SQLite.execute_ connection "ALTER TABLE publications ADD COLUMN tree_sha TEXT")
  SQLite.execute_ connection "UPDATE broker_meta SET value = '3' WHERE key = 'schema_version'"

migrateToFour :: SQLite.Connection -> IO ()
migrateToFour connection = do
  columns <- SQLite.query_ connection "SELECT name FROM pragma_table_info('publications')" :: IO [SQLite.Only Text]
  let hasColumn name = not (null [() | SQLite.Only value <- columns, value == name])
  when (not (hasColumn "preparation_generation")) (SQLite.execute_ connection "ALTER TABLE publications ADD COLUMN preparation_generation INTEGER NOT NULL DEFAULT 1")
  when (not (hasColumn "inclusion_manifest_json")) (SQLite.execute_ connection "ALTER TABLE publications ADD COLUMN inclusion_manifest_json TEXT NOT NULL DEFAULT '[]'")
  SQLite.execute_ connection "UPDATE broker_meta SET value = '4' WHERE key = 'schema_version'"
  SQLite.execute_
    connection
    "CREATE UNIQUE INDEX IF NOT EXISTS publications_active_task_idx ON publications(task_id) WHERE state IN ('snapshot_pending','commit_pending','snapshot_ready','approved','consumed','pushed_pending_approval','post_write_verification_pending')"

migrateToFive :: SQLite.Connection -> IO ()
migrateToFive connection = do
  columns <- SQLite.query_ connection "SELECT name FROM pragma_table_info('repository_bindings')" :: IO [SQLite.Only Text]
  let hasColumn name = not (null [() | SQLite.Only value <- columns, value == name])
  when (not (hasColumn "pull_request_json")) (SQLite.execute_ connection "ALTER TABLE repository_bindings ADD COLUMN pull_request_json TEXT")
  SQLite.execute_ connection "UPDATE broker_meta SET value = '5' WHERE key = 'schema_version'"

migrateToSix :: SQLite.Connection -> IO ()
migrateToSix connection = do
  SQLite.execute_
    connection
    "CREATE TABLE IF NOT EXISTS merge_operations (\
    \ operation_id TEXT PRIMARY KEY,\
    \ task_id TEXT NOT NULL,\
    \ attempt_id TEXT NOT NULL,\
    \ revision INTEGER NOT NULL CHECK(revision > 0),\
    \ repository_id INTEGER NOT NULL,\
    \ pull_request_number INTEGER NOT NULL,\
    \ pull_request_id INTEGER NOT NULL,\
    \ head_repository_id INTEGER NOT NULL,\
    \ head_sha TEXT NOT NULL,\
    \ base_ref TEXT NOT NULL,\
    \ base_sha TEXT NOT NULL,\
    \ merge_method TEXT NOT NULL,\
    \ policy_digest TEXT NOT NULL,\
    \ payload_digest TEXT NOT NULL,\
    \ state TEXT NOT NULL,\
    \ merge_commit_sha TEXT,\
    \ operator_uid INTEGER,\
    \ requested_at TEXT NOT NULL,\
    \ approved_at TEXT,\
    \ rejected_at TEXT,\
    \ consumed_at TEXT,\
    \ expires_at TEXT,\
    \ error_code TEXT,\
    \ UNIQUE(task_id, revision)\
    \)"
  SQLite.execute_ connection "CREATE INDEX IF NOT EXISTS merge_operations_task_idx ON merge_operations(task_id, revision)"
  SQLite.execute_ connection "CREATE INDEX IF NOT EXISTS merge_operations_state_idx ON merge_operations(state)"
  SQLite.execute_ connection "CREATE UNIQUE INDEX IF NOT EXISTS merge_operations_active_task_idx ON merge_operations(task_id) WHERE state IN ('awaiting_approval','approved','executing','outcome_unknown')"
  SQLite.execute_ connection "UPDATE broker_meta SET value = '6' WHERE key = 'schema_version'"

migrateToSeven :: SQLite.Connection -> IO ()
migrateToSeven connection = do
  SQLite.execute_
    connection
    "CREATE TABLE IF NOT EXISTS pull_request_updates (\
    \ operation_id TEXT PRIMARY KEY,\
    \ task_id TEXT NOT NULL,\
    \ attempt_id TEXT NOT NULL,\
    \ revision INTEGER NOT NULL CHECK(revision > 0),\
    \ repository_id INTEGER NOT NULL,\
    \ installation_id INTEGER NOT NULL,\
    \ pull_request_number INTEGER NOT NULL,\
    \ pull_request_id INTEGER NOT NULL,\
    \ head_repository_id INTEGER NOT NULL,\
    \ head_ref TEXT NOT NULL,\
    \ expected_head_sha TEXT NOT NULL,\
    \ base_ref TEXT NOT NULL,\
    \ base_sha TEXT NOT NULL,\
    \ snapshot_digest TEXT NOT NULL,\
    \ tree_sha TEXT NOT NULL,\
    \ commit_message TEXT NOT NULL,\
    \ payload_digest TEXT NOT NULL,\
    \ policy_digest TEXT NOT NULL,\
    \ state TEXT NOT NULL,\
    \ new_commit_sha TEXT,\
    \ operator_uid INTEGER,\
    \ requested_at TEXT NOT NULL,\
    \ approved_at TEXT,\
    \ rejected_at TEXT,\
    \ consumed_at TEXT,\
    \ expires_at TEXT,\
    \ error_code TEXT,\
    \ UNIQUE(task_id, revision)\
    \)"
  SQLite.execute_ connection "CREATE INDEX IF NOT EXISTS pull_request_updates_task_idx ON pull_request_updates(task_id, revision)"
  SQLite.execute_ connection "CREATE INDEX IF NOT EXISTS pull_request_updates_state_idx ON pull_request_updates(state)"
  SQLite.execute_ connection "CREATE UNIQUE INDEX IF NOT EXISTS pull_request_updates_active_task_idx ON pull_request_updates(task_id) WHERE state IN ('awaiting_approval','approved','executing','outcome_unknown')"
  SQLite.execute_ connection "UPDATE broker_meta SET value = '7' WHERE key = 'schema_version'"

migrateToEight :: SQLite.Connection -> IO ()
migrateToEight connection = do
  SQLite.execute_ connection "DROP INDEX IF EXISTS pull_request_updates_active_task_idx"
  SQLite.execute_ connection "CREATE UNIQUE INDEX IF NOT EXISTS pull_request_updates_active_task_idx ON pull_request_updates(task_id) WHERE state IN ('preparing','awaiting_approval','approved','executing','outcome_unknown')"
  SQLite.execute_ connection "UPDATE broker_meta SET value = '8' WHERE key = 'schema_version'"

migrateToNine :: SQLite.Connection -> IO ()
migrateToNine connection = do
  columns <- SQLite.query_ connection "SELECT name FROM pragma_table_info('pull_request_updates')" :: IO [SQLite.Only Text]
  let hasColumn name = not (null [() | SQLite.Only value <- columns, value == name])
  when (not (hasColumn "delta_digest")) (SQLite.execute_ connection "ALTER TABLE pull_request_updates ADD COLUMN delta_digest TEXT NOT NULL DEFAULT ''")
  SQLite.execute_ connection "UPDATE pull_request_updates SET state = 'preparation_failed', error_code = 'legacy_delta_unavailable' WHERE delta_digest = '' AND state IN ('awaiting_approval','approved')"
  SQLite.execute_ connection "UPDATE broker_meta SET value = '9' WHERE key = 'schema_version'"

migrateToTen :: SQLite.Connection -> IO ()
migrateToTen connection = do
  SQLite.execute_ connection "CREATE TABLE IF NOT EXISTS publication_intents (task_id TEXT PRIMARY KEY, mode TEXT NOT NULL, updated_at TEXT NOT NULL)"
  SQLite.execute_ connection "CREATE TABLE IF NOT EXISTS automatic_publications (operation_id TEXT PRIMARY KEY, task_id TEXT NOT NULL UNIQUE, created_at TEXT NOT NULL)"
  SQLite.execute_ connection "UPDATE broker_meta SET value = '10' WHERE key = 'schema_version'"

migrateToEleven :: SQLite.Connection -> IO ()
migrateToEleven connection = do
  SQLite.execute_
    connection
    "CREATE TABLE IF NOT EXISTS publication_intents_v11 (\
    \ task_id TEXT PRIMARY KEY,\
    \ mode TEXT NOT NULL,\
    \ repository_id INTEGER NOT NULL,\
    \ installation_id INTEGER NOT NULL,\
    \ expires_at TEXT NOT NULL,\
    \ updated_at TEXT NOT NULL\
    \)"
  SQLite.execute_ connection "DROP TABLE IF EXISTS publication_intents"
  SQLite.execute_ connection "ALTER TABLE publication_intents_v11 RENAME TO publication_intents"
  SQLite.execute_
    connection
    "CREATE TABLE IF NOT EXISTS automatic_publications_v11 (\
    \ operation_id TEXT PRIMARY KEY,\
    \ task_id TEXT NOT NULL,\
    \ created_at TEXT NOT NULL\
    \)"
  SQLite.execute_ connection "INSERT OR IGNORE INTO automatic_publications_v11(operation_id, task_id, created_at) SELECT operation_id, task_id, created_at FROM automatic_publications"
  SQLite.execute_ connection "DROP TABLE automatic_publications"
  SQLite.execute_ connection "ALTER TABLE automatic_publications_v11 RENAME TO automatic_publications"
  SQLite.execute_ connection "CREATE INDEX IF NOT EXISTS automatic_publications_task_idx ON automatic_publications(task_id, created_at)"
  SQLite.execute_ connection "CREATE INDEX IF NOT EXISTS publication_intents_repository_idx ON publication_intents(task_id, repository_id, installation_id)"
  SQLite.execute_ connection "UPDATE pull_request_updates SET state = 'preparation_failed', error_code = 'legacy_digest_unavailable' WHERE state IN ('awaiting_approval','approved')"
  SQLite.execute_ connection "UPDATE publications SET state = 'failed', error_code = 'legacy_approval_digest' WHERE state = 'approved'"
  SQLite.execute_ connection "UPDATE broker_meta SET value = '11' WHERE key = 'schema_version'"

withTransaction :: SQLite.Connection -> IO a -> IO a
withTransaction connection action =
  mask $ \restore -> do
    SQLite.execute_ connection "BEGIN IMMEDIATE"
    result <- restore action `onException` voidRollback connection
    committed <- try (SQLite.execute_ connection "COMMIT") :: IO (Either SomeException ())
    case committed of
      Right () -> pure result
      Left exception -> do
        voidRollback connection
        case fromException exception of
          Just async -> throwIO (async :: SomeAsyncException)
          Nothing -> throwIO exception
  where
    voidRollback conn = do
      _ <- try (SQLite.execute_ conn "ROLLBACK") :: IO (Either SomeException ())
      pure ()

withStore :: forall a. BrokerStore -> IO (Either BrokerStoreError a) -> IO (Either BrokerStoreError a)
withStore store action =
  withLockedStore withTransaction store action

withReadStore :: forall a. BrokerStore -> IO (Either BrokerStoreError a) -> IO (Either BrokerStoreError a)
withReadStore store action =
  withLockedStore withReadTransaction store action

withLockedStore :: forall a. (SQLite.Connection -> IO (Either BrokerStoreError a) -> IO (Either BrokerStoreError a)) -> BrokerStore -> IO (Either BrokerStoreError a) -> IO (Either BrokerStoreError a)
withLockedStore transaction store action =
  withMVar (brokerStoreLock store) $ \_ -> do
    result <- try (transaction (brokerStoreConnection store) action) :: IO (Either SomeException (Either BrokerStoreError a))
    case result of
      Left exception
        | isAsyncException exception -> throwIO exception
        | otherwise -> pure (Left (BrokerStoreQueryError (show exception)))
      Right value -> pure value
  where
    isAsyncException exception =
      case (fromException exception :: Maybe SomeAsyncException, fromException exception :: Maybe AsyncException) of
        (Just _, _) -> True
        (_, Just _) -> True
        _ -> False

withReadTransaction :: SQLite.Connection -> IO a -> IO a
withReadTransaction connection action =
  mask $ \restore -> do
    SQLite.execute_ connection "BEGIN DEFERRED"
    result <- restore action `onException` voidRollback connection
    committed <- try (SQLite.execute_ connection "COMMIT") :: IO (Either SomeException ())
    case committed of
      Right () -> pure result
      Left exception -> do
        voidRollback connection
        case fromException exception of
          Just async -> throwIO (async :: SomeAsyncException)
          Nothing -> throwIO exception
  where
    voidRollback conn = do
      _ <- try (SQLite.execute_ conn "ROLLBACK") :: IO (Either SomeException ())
      pure ()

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

newtype BindingWriteParameters = BindingWriteParameters RepositoryBinding

instance SQLite.ToRow BindingWriteParameters where
  toRow (BindingWriteParameters binding) =
    [ toField (taskIdText (bindingTaskId binding))
    , toField (bindingRepositoryUrl binding)
    , toField (bindingRepositoryId binding)
    , toField (bindingOwnerId binding)
    , toField (bindingOwnerLogin binding)
    , toField (bindingRepositoryName binding)
    , toField (bindingInstallationId binding)
    , toField (capabilityText (bindingCapability binding))
    , toField (bindingDefaultBranch binding)
    , toField (fmap (TE.decodeUtf8 . BL.toStrict . encode) (bindingPullRequest binding))
    , toField (encodeTime (bindingCreatedAt binding))
    , toField (encodeTime (bindingUpdatedAt binding))
    ]

upsertBinding :: BrokerStore -> RepositoryBinding -> IO (Either BrokerStoreError ())
upsertBinding store binding =
  withStore store $ do
    existingRows <- SQLite.query (brokerStoreConnection store) selectBinding (SQLite.Only (taskIdText (bindingTaskId binding)))
    existing <- case existingRows of
      [] -> pure (Right Nothing)
      [row] -> fmap Just <$> pure (decodeBinding row)
      _ -> pure (Left (BrokerStoreDecodeError ("duplicate repository binding for task " <> T.unpack (taskIdText (bindingTaskId binding)))))
    case existing of
      Left err -> pure (Left err)
      Right Nothing -> writeBinding binding >> pure (Right ())
      Right (Just old)
        | bindingUnchanged old binding -> writeBinding binding >> pure (Right ())
        | otherwise -> do
            active <- taskHasActiveOperations (brokerStoreConnection store) (bindingTaskId binding)
            if active
              then pure (Left (BrokerBindingInProgress (bindingTaskId binding)))
              else do
                writeBinding binding
                SQLite.execute
                  (brokerStoreConnection store)
                  "DELETE FROM publication_intents WHERE task_id = ?"
                  (SQLite.Only (taskIdText (bindingTaskId binding)))
                when (repositoryOrInstallationChanged old binding) $ do
                  SQLite.execute
                    (brokerStoreConnection store)
                    "DELETE FROM automatic_publications WHERE task_id = ?"
                    (SQLite.Only (taskIdText (bindingTaskId binding)))
                pure (Right ())
  where
    writeBinding value =
      SQLite.execute
        (brokerStoreConnection store)
        "INSERT INTO repository_bindings(\
        \task_id, repository_url, repository_id, owner_id, owner_login, repository_name, \
        \installation_id, capability, default_branch, pull_request_json, created_at, updated_at) \
        \VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?) \
        \ON CONFLICT(task_id) DO UPDATE SET \
        \repository_url = excluded.repository_url, repository_id = excluded.repository_id, \
        \owner_id = excluded.owner_id, owner_login = excluded.owner_login, \
        \repository_name = excluded.repository_name, installation_id = excluded.installation_id, \
        \capability = excluded.capability, default_branch = excluded.default_branch, \
        \pull_request_json = excluded.pull_request_json, updated_at = excluded.updated_at"
        (BindingWriteParameters value)

bindingUnchanged :: RepositoryBinding -> RepositoryBinding -> Bool
bindingUnchanged old new =
  bindingTaskId old == bindingTaskId new
    && bindingRepositoryUrl old == bindingRepositoryUrl new
    && bindingRepositoryId old == bindingRepositoryId new
    && bindingOwnerId old == bindingOwnerId new
    && bindingOwnerLogin old == bindingOwnerLogin new
    && bindingRepositoryName old == bindingRepositoryName new
    && bindingInstallationId old == bindingInstallationId new
    && bindingCapability old == bindingCapability new
    && bindingDefaultBranch old == bindingDefaultBranch new
    && bindingPullRequest old == bindingPullRequest new

repositoryOrInstallationChanged :: RepositoryBinding -> RepositoryBinding -> Bool
repositoryOrInstallationChanged old new =
  bindingRepositoryId old /= bindingRepositoryId new
    || bindingInstallationId old /= bindingInstallationId new

taskHasActiveOperations :: SQLite.Connection -> TaskId -> IO Bool
taskHasActiveOperations connection tid = do
  publications <- SQLite.query connection "SELECT 1 FROM publications WHERE task_id = ? AND state IN ('snapshot_pending','commit_pending','snapshot_ready','approved','consumed','pushed_pending_approval','post_write_verification_pending') LIMIT 1" (SQLite.Only (taskIdText tid)) :: IO [SQLite.Only Int]
  if not (null publications)
    then pure True
    else do
      merges <- SQLite.query connection "SELECT 1 FROM merge_operations WHERE task_id = ? AND state IN ('awaiting_approval','approved','executing','outcome_unknown') LIMIT 1" (SQLite.Only (taskIdText tid)) :: IO [SQLite.Only Int]
      if not (null merges)
        then pure True
        else do
          updates <- SQLite.query connection "SELECT 1 FROM pull_request_updates WHERE task_id = ? AND state IN ('preparing','awaiting_approval','approved','executing','outcome_unknown') LIMIT 1" (SQLite.Only (taskIdText tid)) :: IO [SQLite.Only Int]
          pure (not (null updates))

getBinding :: BrokerStore -> TaskId -> IO (Either BrokerStoreError (Maybe RepositoryBinding))
getBinding store tid =
  withReadStore store $ do
    rows <- SQLite.query (brokerStoreConnection store) selectBinding (SQLite.Only (taskIdText tid))
    case rows of
      [] -> pure (Right Nothing)
      [row] -> case decodeBinding row of
        Left err -> pure (Left err)
        Right binding -> pure (Right (Just binding))
      _ -> pure (Left (BrokerStoreDecodeError ("duplicate repository binding for task " <> T.unpack (taskIdText tid))))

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

loadAutomaticPublication :: SQLite.Connection -> Text -> IO (Either BrokerStoreError PublicationRecord)
loadAutomaticPublication connection operationId = do
  existing <- SQLite.query connection selectPublicationById (SQLite.Only operationId)
  pure $ case existing of
    [row] -> decodePublicationRow row
    [] -> Left (BrokerPublicationNotFound operationId)
    _ -> Left (BrokerStoreDecodeError ("duplicate publication id: " <> T.unpack operationId))

requestPublication :: BrokerStore -> UTCTime -> TaskId -> AttemptId -> IO (Either BrokerStoreError PublicationRecord)
requestPublication store now tid aid = fmap fst <$> requestPublicationWithStatus store now tid aid

requestPublicationWithStatus :: BrokerStore -> UTCTime -> TaskId -> AttemptId -> IO (Either BrokerStoreError (PublicationRecord, Bool))
requestPublicationWithStatus store now tid aid =
  requestPublicationWithStatusBranch store now tid aid (\_ _ -> taskBranchName tid)

requestPublicationWithStatusBranch :: BrokerStore -> UTCTime -> TaskId -> AttemptId -> (TaskId -> Integer -> Text) -> IO (Either BrokerStoreError (PublicationRecord, Bool))
requestPublicationWithStatusBranch store now tid aid branchFor =
  withStore store $ requestPublicationUnlocked store (brokerStoreConnection store) now tid aid branchFor False

requestAutomaticPublicationWithStatusBranch :: BrokerStore -> UTCTime -> TaskId -> AttemptId -> (TaskId -> Integer -> Text) -> IO (Either BrokerStoreError (PublicationRecord, Bool))
requestAutomaticPublicationWithStatusBranch store now tid aid branchFor =
  withStore store $ requestPublicationUnlocked store (brokerStoreConnection store) now tid aid branchFor True

requestPublicationUnlocked :: BrokerStore -> SQLite.Connection -> UTCTime -> TaskId -> AttemptId -> (TaskId -> Integer -> Text) -> Bool -> IO (Either BrokerStoreError (PublicationRecord, Bool))
requestPublicationUnlocked _store connection now tid aid branchFor automatic = do
  automaticExisting <-
    if automatic
      then do
        automaticRows <- SQLite.query connection "SELECT operation_id FROM automatic_publications WHERE task_id = ? ORDER BY created_at, operation_id" (SQLite.Only (taskIdText tid)) :: IO [SQLite.Only Text]
        sequence <$> traverse (\(SQLite.Only operationId) -> loadAutomaticPublication connection operationId) automaticRows
      else pure (Right [])
  case automaticExisting of
    Left err -> pure (Left err)
    Right automaticRecords ->
      case reverse [record | record <- automaticRecords, publicationState record `notElem` retryableAutomaticStates] of
        existing : _ -> pure (Right (existing, False))
        [] -> do
          rows <- SQLite.query connection selectBinding (SQLite.Only (taskIdText tid))
          binding <- case rows of
            [] -> pure (Left (BrokerBindingMissing tid))
            [row] -> pure (mapLeftLeft (decodeBinding row))
            _ -> pure (Left (BrokerStoreDecodeError ("duplicate repository binding for task " <> T.unpack (taskIdText tid))))
          case binding of
            Left err -> pure (Left err)
            Right value -> do
              if bindingCapability value /= RepositoryEditable
                then pure (Left (BrokerRepositoryNotEditable tid))
                else case bindingInstallationId value of
                  Nothing -> pure (Left (BrokerRepositoryNotEditable tid))
                  Just installation -> do
                    existing <- SQLite.query connection selectPublicationsByTask (SQLite.Only (taskIdText tid))
                    decoded <- pure (traverse decodePublicationRow existing)
                    case decoded of
                      Left err -> pure (Left err)
                      Right records ->
                        case filter (isActiveState . publicationState) records of
                          active : _ -> pure (Right (active, False))
                          [] -> do
                            let nextRevision = maximum (0 : map publicationRevision records) + 1
                                operationId = "publication-" <> taskIdText tid <> "-" <> T.pack (show nextRevision)
                                branchName = branchFor tid nextRevision
                                record =
                                  PublicationRecord
                                    { publicationOperationId = operationId
                                    , publicationTaskId = tid
                                    , publicationAttemptId = aid
                                    , publicationRepositoryId = bindingRepositoryId value
                                    , publicationInstallationId = installation
                                    , publicationBranch = branchName
                                    , publicationBaseRef = bindingDefaultBranch value
                                    , publicationBaseSha = Nothing
                                    , publicationParentSha = Nothing
                                    , publicationMergeBaseSha = Nothing
                                    , publicationExpectedOldSha = Nothing
                                    , publicationSnapshotDigest = Nothing
                                    , publicationPayloadDigest = Nothing
                                    , publicationRevision = nextRevision
                                    , publicationPreparationGeneration = 1
                                    , publicationInclusionManifest = []
                                    , publicationState = PublicationSnapshotPending
                                    , publicationPullRequestId = Nothing
                                    , publicationPullRequestNumber = Nothing
                                    , publicationCommitSha = Nothing
                                    , publicationTreeSha = Nothing
                                    , publicationOperatorUid = Nothing
                                    , publicationRequestedAt = now
                                    , publicationSnapshotAt = Nothing
                                    , publicationApprovedAt = Nothing
                                    , publicationRejectedAt = Nothing
                                    , publicationConsumedAt = Nothing
                                    , publicationExpiresAt = Nothing
                                    , publicationErrorCode = Nothing
                                    }
                            insertPublication connection record
                            when automatic $
                              SQLite.execute
                                connection
                                "INSERT INTO automatic_publications(operation_id, task_id, created_at) VALUES (?, ?, ?)"
                                (operationId, taskIdText tid, encodeTime now)
                            pure (Right (record, True))

getPublication :: BrokerStore -> Text -> IO (Either BrokerStoreError PublicationRecord)
getPublication store operationId =
  withReadStore store $ do
    rows <- SQLite.query (brokerStoreConnection store) selectPublicationById (SQLite.Only operationId)
    case rows of
      [] -> pure (Left (BrokerPublicationNotFound operationId))
      [row] -> pure (decodePublicationRow row)
      _ -> pure (Left (BrokerStoreDecodeError ("duplicate publication id: " <> T.unpack operationId)))

listAllPublications :: BrokerStore -> IO (Either BrokerStoreError [PublicationRecord])
listAllPublications store =
  withReadStore store $ do
    rows <- SQLite.query_ (brokerStoreConnection store) selectAllPublications
    pure (traverse decodePublicationRow rows)

selectAllPublications :: SQLite.Query
selectAllPublications =
  "SELECT operation_id, task_id, attempt_id, repository_id, installation_id, branch, base_ref, \
  \base_sha, parent_sha, merge_base_sha, expected_old_sha, snapshot_digest, payload_digest, \
  \revision, preparation_generation, inclusion_manifest_json, state, pr_id, pr_number, commit_sha, tree_sha, operator_uid, requested_at, snapshot_at, approved_at, rejected_at, \
  \consumed_at, expires_at, error_code \
  \FROM publications ORDER BY task_id, revision"

getPublicationByTask :: BrokerStore -> TaskId -> IO (Either BrokerStoreError (Maybe PublicationRecord))
getPublicationByTask store tid =
  withReadStore store $ do
    rows <- SQLite.query (brokerStoreConnection store) selectPublicationsByTask (SQLite.Only (taskIdText tid))
    decoded <- pure (traverse decodePublicationRow rows)
    case decoded of
      Left err -> pure (Left err)
      Right records ->
        pure (Right (lastMaybe records))

listPublicationsForTask :: BrokerStore -> TaskId -> IO (Either BrokerStoreError [PublicationRecord])
listPublicationsForTask store tid =
  withReadStore store $ do
    rows <- SQLite.query (brokerStoreConnection store) selectPublicationsByTask (SQLite.Only (taskIdText tid))
    pure (traverse decodePublicationRow rows)

recordPublicationSnapshot ::
  BrokerStore ->
  UTCTime ->
  Text ->
  Text ->
  Text ->
  Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  UTCTime ->
  IO (Either BrokerStoreError PublicationRecord)
recordPublicationSnapshot store now operationId snapshotDigest payloadDigest baseSha parentSha mergeBaseSha expectedOldSha expiresAt =
  withLockedPublication store operationId $ \connection record -> do
    if publicationState record /= PublicationSnapshotPending
      then pure (Left (BrokerInvalidState record PublicationSnapshotPending))
      else
        if not (validDigest snapshotDigest) || not (validDigest payloadDigest)
          then pure (Left (BrokerInvalidSnapshot "snapshot and payload digests must be non-empty bounded hex strings"))
          else do
            let updated =
                  record
                    { publicationBaseSha = Just baseSha
                    , publicationParentSha = parentSha
                    , publicationMergeBaseSha = mergeBaseSha
                    , publicationExpectedOldSha = expectedOldSha
                    , publicationSnapshotDigest = Just snapshotDigest
                    , publicationPayloadDigest = Just payloadDigest
                    , publicationState = PublicationCommitPending
                    , publicationSnapshotAt = Just now
                    , publicationExpiresAt = Just expiresAt
                    , publicationErrorCode = Nothing
                    }
            writePublication connection updated
            pure (Right updated)

setPublicationInclusionManifestBeforePrepare :: BrokerStore -> Text -> [Text] -> IO (Either BrokerStoreError PublicationRecord)
setPublicationInclusionManifestBeforePrepare store operationId inclusionManifest =
  withLockedPublication store operationId $ \connection record ->
    if publicationState record /= PublicationSnapshotPending
      then pure (Left (BrokerInvalidState record PublicationSnapshotPending))
      else do
        let updated = record {publicationInclusionManifest = inclusionManifest}
        writePublication connection updated
        pure (Right updated)

setPublicationIntent :: BrokerStore -> UTCTime -> TaskId -> Text -> IO (Either BrokerStoreError ())
setPublicationIntent store now tid mode =
  withStore store $ do
    rows <- SQLite.query (brokerStoreConnection store) selectBinding (SQLite.Only (taskIdText tid))
    case rows of
      [] -> pure (Left (BrokerBindingMissing tid))
      [row] -> case decodeBinding row of
        Left err -> pure (Left err)
        Right binding
          | bindingCapability binding /= RepositoryEditable || isJust (bindingPullRequest binding) ->
              pure (Left (BrokerRepositoryNotEditable tid))
          | otherwise -> case bindingInstallationId binding of
              Nothing -> pure (Left (BrokerRepositoryNotEditable tid))
              Just installation -> do
                let expiresAt = addUTCTime (fromInteger publicationIntentTtlSeconds) now
                SQLite.execute
                  (brokerStoreConnection store)
                  "INSERT INTO publication_intents(task_id, mode, repository_id, installation_id, expires_at, updated_at) VALUES (?, ?, ?, ?, ?, ?) ON CONFLICT(task_id) DO UPDATE SET mode = excluded.mode, repository_id = excluded.repository_id, installation_id = excluded.installation_id, expires_at = excluded.expires_at, updated_at = excluded.updated_at"
                  (taskIdText tid, mode, bindingRepositoryId binding, installation, encodeTime expiresAt, encodeTime now)
                pure (Right ())
      _ -> pure (Left (BrokerStoreDecodeError ("duplicate repository binding for task " <> T.unpack (taskIdText tid))))

getPublicationIntent :: BrokerStore -> TaskId -> IO (Either BrokerStoreError (Maybe PublicationIntent))
getPublicationIntent store tid =
  withReadStore store $ do
    rows <- SQLite.query (brokerStoreConnection store) "SELECT task_id, mode, repository_id, installation_id, expires_at, updated_at FROM publication_intents WHERE task_id = ?" (SQLite.Only (taskIdText tid))
    case rows of
      [] -> pure (Right Nothing)
      [row] -> pure (Just <$> decodePublicationIntentRow row)
      _ -> pure (Left (BrokerStoreDecodeError "duplicate publication intent"))

decodePublicationIntentRow :: (Text, Text, Integer, Integer, Text, Text) -> Either BrokerStoreError PublicationIntent
decodePublicationIntentRow (rawTaskId, mode, repositoryId, installationId, expiresText, updatedText) = do
  tid <- mkTaskIdOrDecode rawTaskId
  expiresAt <- decodeTime "publication_intents.expires_at" expiresText
  updatedAt <- decodeTime "publication_intents.updated_at" updatedText
  pure
    PublicationIntent
      { intentTaskId = tid
      , intentMode = mode
      , intentRepositoryId = repositoryId
      , intentInstallationId = installationId
      , intentExpiresAt = expiresAt
      , intentUpdatedAt = updatedAt
      }

automaticIntentMatches :: SQLite.Connection -> UTCTime -> PublicationRecord -> IO Bool
automaticIntentMatches connection now record = do
  intentRows <- SQLite.query connection "SELECT task_id, mode, repository_id, installation_id, expires_at, updated_at FROM publication_intents WHERE task_id = ?" (SQLite.Only (taskIdText (publicationTaskId record)))
  bindingRows <- SQLite.query connection selectBinding (SQLite.Only (taskIdText (publicationTaskId record)))
  pure $ case (intentRows, bindingRows) of
    ([intentRow], [bindingRow]) ->
      case (decodePublicationIntentRow intentRow, decodeBinding bindingRow) of
        (Right intent, Right binding) ->
          intentMode intent == "create_draft_pr"
            && now < intentExpiresAt intent
            && intentRepositoryId intent == publicationRepositoryId record
            && intentInstallationId intent == publicationInstallationId record
            && bindingMatchesPublication binding record
        _ -> False
    _ -> False

autoApprovePublication :: BrokerStore -> UTCTime -> Text -> AttemptId -> IO (Either BrokerStoreError PublicationRecord)
autoApprovePublication store now operationId expectedAttempt =
  withLockedPublication store operationId $ \connection record -> do
    automaticRows <- SQLite.query connection "SELECT 1 FROM automatic_publications WHERE operation_id = ? AND task_id = ?" (operationId, taskIdText (publicationTaskId record)) :: IO [SQLite.Only Int]
    intentValid <- automaticIntentMatches connection now record
    if null automaticRows
      then pure (Left (BrokerInvalidApproval "automatic approval requires an automatic publication"))
      else if not intentValid
      then pure (Left (BrokerInvalidApproval "automatic publication intent is not active"))
      else if publicationAttemptId record /= expectedAttempt
      then pure (Left (BrokerInvalidApproval "automatic approval attempt mismatch"))
      else if publicationState record /= PublicationSnapshotReady
      then pure (Left (BrokerInvalidState record PublicationSnapshotReady))
      else if not (isJust (publicationCommitSha record)) || not (isJust (publicationTreeSha record)) || not (isJust (publicationSnapshotDigest record))
        then pure (Left (BrokerInvalidApproval "automatic approval requires a ready snapshot and commit"))
      else if not (isValidApproval record now)
        then do
          let expired = record {publicationState = PublicationExpired, publicationErrorCode = Just "approval_expired"}
          writePublication connection expired
          pure (Left (BrokerApprovalExpired operationId))
        else do
          let updated =
                record
                  { publicationState = PublicationApproved
                  , publicationApprovedAt = Just now
                  , publicationOperatorUid = Nothing
                  , publicationErrorCode = Nothing
                  }
          writePublication connection updated
          pure (Right updated)

approvePublication :: BrokerStore -> UTCTime -> Text -> Integer -> Text -> IO (Either BrokerStoreError PublicationRecord)
approvePublication store now operationId operatorUid expectedDigest =
  withLockedPublication store operationId $ \connection record -> do
    if publicationState record /= PublicationSnapshotReady
      then pure (Left (BrokerInvalidState record PublicationSnapshotReady))
      else if not (isJust (publicationSnapshotDigest record)) || not (isJust (publicationCommitSha record)) || not (isJust (publicationTreeSha record))
        then pure (Left (BrokerInvalidApproval "approval requires a ready snapshot and commit"))
      else if not (isValidApproval record now)
        then do
          let expired = record {publicationState = PublicationExpired, publicationErrorCode = Just "approval_expired"}
          writePublication connection expired
          pure (Left (BrokerApprovalExpired operationId))
      else if publicationApprovalDigest record /= expectedDigest
        then pure (Left (BrokerInvalidApproval "approval digest mismatch"))
        else do
          let updated =
                record
                  { publicationState = PublicationApproved
                  , publicationOperatorUid = Just operatorUid
                  , publicationApprovedAt = Just now
                  }
          writePublication connection updated
          pure (Right updated)

rejectPublication :: BrokerStore -> UTCTime -> Text -> Integer -> IO (Either BrokerStoreError PublicationRecord)
rejectPublication store now operationId operatorUid =
  withLockedPublication store operationId $ \connection record -> do
    if publicationState record `notElem` [PublicationSnapshotPending, PublicationCommitPending, PublicationSnapshotReady, PublicationApproved]
      then pure (Left (BrokerInvalidState record PublicationSnapshotReady))
      else do
        let updated =
              record
                { publicationState = PublicationRejected
                , publicationOperatorUid = Just operatorUid
                , publicationRejectedAt = Just now
                }
        writePublication connection updated
        pure (Right updated)

consumeApproval :: BrokerStore -> UTCTime -> Text -> IO (Either BrokerStoreError PublicationRecord)
consumeApproval store now operationId =
  withLockedPublication store operationId $ \connection record -> do
    if publicationState record /= PublicationApproved
      then pure (Left (BrokerInvalidState record PublicationApproved))
      else
        if not (isValidApproval record now)
          then do
            let expired = record {publicationState = PublicationExpired, publicationErrorCode = Just "approval_expired"}
            writePublication connection expired
            pure (Left (BrokerApprovalExpired operationId))
          else do
            let consumed =
                  record
                    { publicationState = PublicationConsumed
                    , publicationConsumedAt = Just now
                    }
            writePublication connection consumed
            pure (Right consumed)

resetPublicationSnapshot :: BrokerStore -> UTCTime -> Text -> [Text] -> IO (Either BrokerStoreError PublicationRecord)
resetPublicationSnapshot store _now operationId inclusionManifest =
  withLockedPublication store operationId $ \connection record ->
    if publicationState record /= PublicationSnapshotReady
      then pure (Left (BrokerInvalidState record PublicationSnapshotReady))
      else do
        let updated =
              record
                { publicationBaseSha = Nothing
                , publicationParentSha = Nothing
                , publicationMergeBaseSha = Nothing
                , publicationExpectedOldSha = Nothing
                , publicationSnapshotDigest = Nothing
                , publicationPayloadDigest = Nothing
                , publicationCommitSha = Nothing
                , publicationTreeSha = Nothing
                , publicationPreparationGeneration = publicationPreparationGeneration record + 1
                , publicationInclusionManifest = inclusionManifest
                , publicationSnapshotAt = Nothing
                , publicationExpiresAt = Nothing
                , publicationState = PublicationSnapshotPending
                , publicationErrorCode = Nothing
                }
        writePublication connection updated
        pure (Right updated)

completePublicationCommit :: BrokerStore -> UTCTime -> Text -> Integer -> Text -> Text -> IO (Either BrokerStoreError PublicationRecord)
completePublicationCommit store now operationId expectedGeneration commitShaValue treeShaValue
  | not (validCommitValue commitShaValue) || not (validCommitValue treeShaValue) = pure (Left (BrokerInvalidSnapshot "commit and tree SHA must be 40-character hex"))
  | otherwise =
      withLockedPublication store operationId $ \connection record ->
        if publicationState record /= PublicationCommitPending
          then pure (Left (BrokerInvalidState record PublicationCommitPending))
          else if publicationPreparationGeneration record /= expectedGeneration
            then pure (Left (BrokerInvalidState record PublicationCommitPending))
            else if not (isValidApproval record now)
              then do
                let expired = record {publicationState = PublicationExpired, publicationErrorCode = Just "preparation_expired"}
                writePublication connection expired
                pure (Left (BrokerApprovalExpired operationId))
              else do
                let updated =
                      record
                        { publicationCommitSha = Just commitShaValue
                        , publicationTreeSha = Just treeShaValue
                        , publicationState = PublicationSnapshotReady
                        , publicationErrorCode = Nothing
                        }
                writePublication connection updated
                pure (Right updated)
  where
    validCommitValue value = T.length value == 40 && T.all (\c -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')) value

markPublicationPreparationFailed :: BrokerStore -> UTCTime -> Text -> Integer -> Text -> IO (Either BrokerStoreError PublicationRecord)
markPublicationPreparationFailed store _now operationId expectedGeneration reason =
  withLockedPublication store operationId $ \connection record ->
    if publicationState record /= PublicationSnapshotPending && publicationState record /= PublicationCommitPending
      then pure (Left (BrokerInvalidState record PublicationPreparationFailed))
      else if publicationPreparationGeneration record /= expectedGeneration
        then pure (Left (BrokerInvalidState record PublicationPreparationFailed))
        else do
          let updated =
                record
                  { publicationState = PublicationPreparationFailed
                  , publicationErrorCode = Just reason
                  }
          writePublication connection updated
          pure (Right updated)

beginPostWriteVerification :: BrokerStore -> UTCTime -> Text -> IO (Either BrokerStoreError PublicationRecord)
beginPostWriteVerification store _now operationId =
  withLockedPublication store operationId $ \connection record ->
    if publicationState record /= PublicationConsumed
      then pure (Left (BrokerInvalidState record PublicationConsumed))
      else do
        let updated = record {publicationState = PublicationPostWriteVerificationPending}
        writePublication connection updated
        pure (Right updated)

completePublication :: BrokerStore -> UTCTime -> Text -> IO (Either BrokerStoreError PublicationRecord)
completePublication store _now operationId =
  withLockedPublication store operationId $ \connection record ->
    if publicationState record /= PublicationPostWriteVerificationPending
      then pure (Left (BrokerInvalidState record PublicationPostWriteVerificationPending))
      else do
        let updated = record {publicationState = PublicationCompleted}
        writePublication connection updated
        pure (Right updated)

markPublicationPushedPendingApproval :: BrokerStore -> UTCTime -> Text -> Text -> IO (Either BrokerStoreError PublicationRecord)
markPublicationPushedPendingApproval store _now operationId reason =
  withLockedPublication store operationId $ \connection record ->
    if publicationState record /= PublicationConsumed && publicationState record /= PublicationPostWriteVerificationPending
      then pure (Left (BrokerInvalidState record PublicationConsumed))
      else do
        let updated = record {publicationState = PublicationPushedPendingApproval, publicationErrorCode = Just reason}
        writePublication connection updated
        pure (Right updated)

markPublicationConflict :: BrokerStore -> UTCTime -> Text -> Text -> IO (Either BrokerStoreError PublicationRecord)
markPublicationConflict store _now operationId reason =
  withLockedPublication store operationId $ \connection record ->
    if publicationState record == PublicationCompleted || publicationState record == PublicationRejected || publicationState record == PublicationExpired || publicationState record == PublicationConflict
      then pure (Left (BrokerInvalidState record PublicationConflict))
      else do
        let updated = record {publicationState = PublicationConflict, publicationErrorCode = Just reason}
        writePublication connection updated
        pure (Right updated)

markPublicationFailed :: BrokerStore -> UTCTime -> Text -> Text -> IO (Either BrokerStoreError PublicationRecord)
markPublicationFailed store _now operationId reason =
  withLockedPublication store operationId $ \connection record ->
    if publicationState record == PublicationCompleted || publicationState record == PublicationConflict
      then pure (Left (BrokerInvalidState record PublicationFailed))
      else do
        let updated = record {publicationState = PublicationFailed, publicationErrorCode = Just reason}
        writePublication connection updated
        pure (Right updated)

markApprovedPublicationFailed :: BrokerStore -> UTCTime -> Text -> Text -> IO (Either BrokerStoreError PublicationRecord)
markApprovedPublicationFailed store _now operationId reason =
  withLockedPublication store operationId $ \connection record ->
    if publicationState record /= PublicationApproved
      then pure (Right record)
      else do
        let updated = record {publicationState = PublicationFailed, publicationErrorCode = Just reason}
        writePublication connection updated
        pure (Right updated)

expireApprovedPublication :: BrokerStore -> UTCTime -> Text -> IO (Either BrokerStoreError PublicationRecord)
expireApprovedPublication store now operationId =
  withLockedPublication store operationId $ \connection record ->
    if publicationState record /= PublicationApproved
      then pure (Right record)
      else case publicationExpiresAt record of
        Just expiresAt | now >= expiresAt -> do
          let updated = record {publicationState = PublicationExpired, publicationErrorCode = Just "approval_expired"}
          writePublication connection updated
          pure (Right updated)
        Nothing -> do
          let updated = record {publicationState = PublicationExpired, publicationErrorCode = Just "approval_expired"}
          writePublication connection updated
          pure (Right updated)
        _ -> pure (Right record)

recordPublicationPullRequest :: BrokerStore -> UTCTime -> Text -> Integer -> Integer -> IO (Either BrokerStoreError PublicationRecord)
recordPublicationPullRequest store _now operationId prIdentifier prNumber
  | prIdentifier <= 0 || prNumber <= 0 = pure (Left (BrokerInvalidApproval "PR identity must be positive"))
  | otherwise =
      withLockedPublication store operationId $ \connection record ->
        if publicationState record /= PublicationPostWriteVerificationPending && publicationState record /= PublicationConsumed
          then pure (Left (BrokerInvalidState record PublicationPostWriteVerificationPending))
          else do
            let updated =
                  record
                    { publicationPullRequestId = Just prIdentifier
                    , publicationPullRequestNumber = Just prNumber
                    }
            writePublication connection updated
            pure (Right updated)

withLockedPublication ::
  BrokerStore ->
  Text ->
  (SQLite.Connection -> PublicationRecord -> IO (Either BrokerStoreError PublicationRecord)) ->
  IO (Either BrokerStoreError PublicationRecord)
withLockedPublication store operationId action =
  withStore store $ do
    rows <- SQLite.query (brokerStoreConnection store) selectPublicationById (SQLite.Only operationId)
    case rows of
      [] -> pure (Left (BrokerPublicationNotFound operationId))
      [row] -> case decodePublicationRow row of
        Left err -> pure (Left err)
        Right record -> action (brokerStoreConnection store) record
      _ -> pure (Left (BrokerStoreDecodeError ("duplicate publication id: " <> T.unpack operationId)))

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

validCommitValue :: Text -> Bool
validCommitValue value = T.length value == 40 && T.all (\c -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')) value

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

isValidApproval :: PublicationRecord -> UTCTime -> Bool
isValidApproval record now =
  case publicationExpiresAt record of
    Just expiresAt -> now < expiresAt
    Nothing -> False

validDigest :: Text -> Bool
validDigest value =
  not (T.null value)
    && T.length value <= 128
    && T.all (\c -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')) value

newtype PublicationInsertParameters = PublicationInsertParameters PublicationRecord

instance SQLite.ToRow PublicationInsertParameters where
  toRow (PublicationInsertParameters record) =
    [ toField (publicationOperationId record)
    , toField (taskIdText (publicationTaskId record))
    , toField (attemptIdText (publicationAttemptId record))
    , toField (publicationRepositoryId record)
    , toField (publicationInstallationId record)
    , toField (publicationBranch record)
    , toField (publicationBaseRef record)
    , toField (publicationBaseSha record)
    , toField (publicationParentSha record)
    , toField (publicationMergeBaseSha record)
    , toField (publicationExpectedOldSha record)
    , toField (publicationSnapshotDigest record)
    , toField (publicationPayloadDigest record)
    , toField (publicationRevision record)
    , toField (publicationPreparationGeneration record)
    , toField (encodeInclusionManifest (publicationInclusionManifest record))
    , toField (publicationStateToText (publicationState record))
    , toField (publicationPullRequestId record)
    , toField (publicationPullRequestNumber record)
    , toField (publicationCommitSha record)
    , toField (publicationTreeSha record)
    , toField (publicationOperatorUid record)
    , toField (encodeTime (publicationRequestedAt record))
    , toField (fmap encodeTime (publicationSnapshotAt record))
    , toField (fmap encodeTime (publicationApprovedAt record))
    , toField (fmap encodeTime (publicationRejectedAt record))
    , toField (fmap encodeTime (publicationConsumedAt record))
    , toField (fmap encodeTime (publicationExpiresAt record))
    , toField (publicationErrorCode record)
    ]

newtype PublicationUpdateParameters = PublicationUpdateParameters PublicationRecord

instance SQLite.ToRow PublicationUpdateParameters where
  toRow (PublicationUpdateParameters record) =
    [ toField (publicationBaseSha record)
    , toField (publicationParentSha record)
    , toField (publicationMergeBaseSha record)
    , toField (publicationExpectedOldSha record)
    , toField (publicationSnapshotDigest record)
    , toField (publicationPayloadDigest record)
    , toField (publicationPreparationGeneration record)
    , toField (encodeInclusionManifest (publicationInclusionManifest record))
    , toField (publicationStateToText (publicationState record))
    , toField (publicationPullRequestId record)
    , toField (publicationPullRequestNumber record)
    , toField (publicationCommitSha record)
    , toField (publicationTreeSha record)
    , toField (publicationOperatorUid record)
    , toField (fmap encodeTime (publicationSnapshotAt record))
    , toField (fmap encodeTime (publicationApprovedAt record))
    , toField (fmap encodeTime (publicationRejectedAt record))
    , toField (fmap encodeTime (publicationConsumedAt record))
    , toField (fmap encodeTime (publicationExpiresAt record))
    , toField (publicationErrorCode record)
    , toField (publicationOperationId record)
    ]

insertPublication :: SQLite.Connection -> PublicationRecord -> IO ()
insertPublication connection record =
  SQLite.execute
    connection
    "INSERT INTO publications(\
    \operation_id, task_id, attempt_id, repository_id, installation_id, branch, base_ref, \
    \base_sha, parent_sha, merge_base_sha, expected_old_sha, snapshot_digest, payload_digest, \
    \revision, preparation_generation, inclusion_manifest_json, state, pr_id, pr_number, commit_sha, tree_sha, operator_uid, requested_at, snapshot_at, approved_at, rejected_at, \
    \consumed_at, expires_at, error_code) \
    \VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
    (PublicationInsertParameters record)

writePublication :: SQLite.Connection -> PublicationRecord -> IO ()
writePublication connection record =
  SQLite.execute
    connection
    "UPDATE publications SET \
    \base_sha = ?, parent_sha = ?, merge_base_sha = ?, expected_old_sha = ?, \
    \snapshot_digest = ?, payload_digest = ?, preparation_generation = ?, inclusion_manifest_json = ?, state = ?, pr_id = ?, pr_number = ?, commit_sha = ?, tree_sha = ?, operator_uid = ?, \
    \snapshot_at = ?, approved_at = ?, rejected_at = ?, consumed_at = ?, expires_at = ?, error_code = ? \
    \WHERE operation_id = ?"
    (PublicationUpdateParameters record)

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

encodeTime :: UTCTime -> Text
encodeTime = T.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S%QZ"

decodeTime :: String -> Text -> Either BrokerStoreError UTCTime
decodeTime fieldName value =
  case parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M:%S%QZ" (T.unpack value) of
    Nothing -> Left (BrokerStoreDecodeError ("invalid timestamp " <> fieldName <> ": " <> T.unpack value))
    Just time -> Right time

mapLeftLeft :: Either BrokerStoreError a -> Either BrokerStoreError a
mapLeftLeft = id

lastMaybe :: [a] -> Maybe a
lastMaybe [] = Nothing
lastMaybe values = Just (last values)
