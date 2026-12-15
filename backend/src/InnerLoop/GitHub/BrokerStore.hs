{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module InnerLoop.GitHub.BrokerStore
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
  , upsertBinding
  , getBinding
  , requestPublication
  , requestPublicationWithStatus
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
  , markPublicationPreparationFailed
  , recordPublicationPullRequest
  , completePublicationCommit
  , resetPublicationSnapshot
  , listAllPublications
  ) where

import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Exception (IOException, SomeException, mask, onException, try)
import Control.Monad (unless, when)
import Data.Aeson (eitherDecodeStrict', encode)
import qualified Data.ByteString.Lazy as BL
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (UTCTime, defaultTimeLocale, formatTime, parseTimeM)
import InnerLoop.GitHub
  ( RepositoryCapability (..)
  , taskBranchName
  )
import InnerLoop.Types (AttemptId, TaskId, attemptIdText, mkAttemptId, mkTaskId, taskIdText)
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
  | BrokerPublicationNotFound Text
  | BrokerPublicationExists TaskId
  | BrokerInvalidState PublicationRecord PublicationState
  | BrokerApprovalExpired Text
  | BrokerInvalidSnapshot Text
  | BrokerInvalidApproval Text
  deriving stock (Eq, Show)

brokerStoreErrorText :: BrokerStoreError -> Text
brokerStoreErrorText err = case err of
  BrokerStoreOpenError message -> "cannot open broker database: " <> T.pack message
  BrokerStoreQueryError message -> "broker database error: " <> T.pack message
  BrokerStoreDecodeError message -> "invalid broker metadata: " <> T.pack message
  BrokerBindingMissing tid -> "repository binding is missing for task " <> taskIdText tid
  BrokerRepositoryNotEditable tid -> "task repository is not editable: " <> taskIdText tid
  BrokerPublicationNotFound operationId -> "publication not found: " <> operationId
  BrokerPublicationExists tid -> "publication already exists for task " <> taskIdText tid
  BrokerInvalidState record expected ->
    "publication " <> publicationOperationId record <> " is in state "
      <> publicationStateToText (publicationState record)
      <> ", expected " <> publicationStateToText expected
  BrokerApprovalExpired operationId -> "publication approval expired: " <> operationId
  BrokerInvalidSnapshot message -> "invalid publication snapshot: " <> message
  BrokerInvalidApproval message -> "invalid publication approval: " <> message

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
      [SQLite.Only "2"] -> migrateToThree connection >> migrateToFour connection
      [SQLite.Only "3"] -> migrateToFour connection
      [SQLite.Only "4"] -> pure ()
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

withTransaction :: SQLite.Connection -> IO a -> IO a
withTransaction connection action =
  mask $ \restore -> do
    SQLite.execute_ connection "BEGIN IMMEDIATE"
    result <- restore action `onException` voidRollback connection
    case result of
      _ -> do
        committed <- try (SQLite.execute_ connection "COMMIT") :: IO (Either IOException ())
        case committed of
          Left exception -> do
            voidRollback connection
            ioError exception
          Right () -> pure result
  where
    voidRollback conn = do
      _ <- try (SQLite.execute_ conn "ROLLBACK") :: IO (Either IOException ())
      pure ()

withStore :: forall a. BrokerStore -> IO (Either BrokerStoreError a) -> IO (Either BrokerStoreError a)
withStore store action =
  withMVar (brokerStoreLock store) $ \_ -> do
    result <- try (withTransaction (brokerStoreConnection store) action) :: IO (Either SomeException (Either BrokerStoreError a))
    pure $ case result of
      Left exception -> Left (BrokerStoreQueryError (show exception))
      Right value -> value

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
    , toField (encodeTime (bindingCreatedAt binding))
    , toField (encodeTime (bindingUpdatedAt binding))
    ]

upsertBinding :: BrokerStore -> RepositoryBinding -> IO (Either BrokerStoreError ())
upsertBinding store binding =
  withStore store $ do
    SQLite.execute
      (brokerStoreConnection store)
      "INSERT INTO repository_bindings(\
      \task_id, repository_url, repository_id, owner_id, owner_login, repository_name, \
      \installation_id, capability, default_branch, created_at, updated_at) \
      \VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?) \
      \ON CONFLICT(task_id) DO UPDATE SET \
      \repository_url = excluded.repository_url, repository_id = excluded.repository_id, \
      \owner_id = excluded.owner_id, owner_login = excluded.owner_login, \
      \repository_name = excluded.repository_name, installation_id = excluded.installation_id, \
      \capability = excluded.capability, default_branch = excluded.default_branch, \
      \updated_at = excluded.updated_at"
      (BindingWriteParameters binding)
    pure (Right ())

getBinding :: BrokerStore -> TaskId -> IO (Either BrokerStoreError (Maybe RepositoryBinding))
getBinding store tid =
  withStore store $ do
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
  \installation_id, capability, default_branch, created_at, updated_at \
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

decodeBinding :: BindingRow -> Either BrokerStoreError RepositoryBinding
decodeBinding row = do
  tid <- either (Left . BrokerStoreDecodeError . show) Right (mkTaskId (rowBindingTaskId row))
  capability <- case rowBindingCapability row of
    "editable" -> Right RepositoryEditable
    "read_only" -> Right RepositoryReadOnly
    other -> Left (BrokerStoreDecodeError ("unknown repository capability: " <> T.unpack other))
  createdAt <- decodeTime "repository_bindings.created_at" (rowBindingCreatedAt row)
  updatedAt <- decodeTime "repository_bindings.updated_at" (rowBindingUpdatedAt row)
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

requestPublication :: BrokerStore -> UTCTime -> TaskId -> AttemptId -> IO (Either BrokerStoreError PublicationRecord)
requestPublication store now tid aid = fmap fst <$> requestPublicationWithStatus store now tid aid

requestPublicationWithStatus :: BrokerStore -> UTCTime -> TaskId -> AttemptId -> IO (Either BrokerStoreError (PublicationRecord, Bool))
requestPublicationWithStatus store now tid aid =
  withStore store $ do
    connection <- pure (brokerStoreConnection store)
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
                          record =
                            PublicationRecord
                              { publicationOperationId = operationId
                              , publicationTaskId = tid
                              , publicationAttemptId = aid
                              , publicationRepositoryId = bindingRepositoryId value
                              , publicationInstallationId = installation
                              , publicationBranch = taskBranchName tid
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
                      pure (Right (record, True))

getPublication :: BrokerStore -> Text -> IO (Either BrokerStoreError PublicationRecord)
getPublication store operationId =
  withStore store $ do
    rows <- SQLite.query (brokerStoreConnection store) selectPublicationById (SQLite.Only operationId)
    case rows of
      [] -> pure (Left (BrokerPublicationNotFound operationId))
      [row] -> pure (decodePublicationRow row)
      _ -> pure (Left (BrokerStoreDecodeError ("duplicate publication id: " <> T.unpack operationId)))

listAllPublications :: BrokerStore -> IO (Either BrokerStoreError [PublicationRecord])
listAllPublications store =
  withStore store $ do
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
  withStore store $ do
    rows <- SQLite.query (brokerStoreConnection store) selectPublicationsByTask (SQLite.Only (taskIdText tid))
    decoded <- pure (traverse decodePublicationRow rows)
    case decoded of
      Left err -> pure (Left err)
      Right records ->
        pure (Right (lastMaybe records))

listPublicationsForTask :: BrokerStore -> TaskId -> IO (Either BrokerStoreError [PublicationRecord])
listPublicationsForTask store tid =
  withStore store $ do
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

approvePublication :: BrokerStore -> UTCTime -> Text -> Integer -> IO (Either BrokerStoreError PublicationRecord)
approvePublication store now operationId operatorUid =
  withLockedPublication store operationId $ \connection record -> do
    if publicationState record /= PublicationSnapshotReady
      then pure (Left (BrokerInvalidState record PublicationSnapshotReady))
      else if not (isJust (publicationSnapshotDigest record)) || not (isJust (publicationCommitSha record)) || not (isJust (publicationTreeSha record)) || not (isValidApproval record now)
        then pure (Left (BrokerInvalidApproval "approval requires a ready snapshot and commit before its expiration"))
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
