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
import Control.Exception (AsyncException, SomeAsyncException, SomeException, fromException, throwIO, try)
import Control.Monad (unless, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Except (ExceptT (..), runExceptT, throwError)
import Data.Aeson (eitherDecodeStrict', encode)
import Data.List (foldl', sort, sortOn)
import qualified Data.ByteString.Lazy as BL
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (UTCTime, addUTCTime, defaultTimeLocale, parseTimeM)
import HomeAgents.GitHub
  ( RepositoryCapability (..)
  , taskBranchName
  )
import HomeAgents.GitHub.Sha256 (sha256Hex)
import HomeAgents.Persistence.Codec (encodeTime)
import HomeAgents.GitHub.BrokerStore.Core
import HomeAgents.GitHub.BrokerStore.Merge
import HomeAgents.GitHub.BrokerStore.Schema (ensureBrokerSchema)
import HomeAgents.GitHub.BrokerStore.Rows
import HomeAgents.GitHub.BrokerStore.Types
import HomeAgents.GitHub.BrokerStore.Update
import HomeAgents.Persistence.Schema (withReadTransactionSafe, withTransactionSafe)
import HomeAgents.Types (AttemptId, MergeReconciliationResult (..), PullRequestUpdateReconciliationResult (..), TaskId, TaskPullRequestBinding (..), attemptIdText, mkAttemptId, mkTaskId, taskIdText)
import qualified Database.SQLite.Simple as SQLite
import Database.SQLite.Simple.FromRow (FromRow (..), field)
import Database.SQLite.Simple.ToField (ToField (..))
import System.Directory (createDirectoryIfMissing)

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
requestPublicationUnlocked _store connection now tid aid branchFor automatic =
  runExceptT $ do
    automaticRecords <- ExceptT (loadAutomaticExisting connection tid automatic)
    case reverse [record | record <- automaticRecords, publicationState record `notElem` retryableAutomaticStates] of
      existing : _ -> pure (existing, False)
      [] -> do
        binding <- ExceptT (loadPublicationBinding connection tid)
        when (bindingCapability binding /= RepositoryEditable) $
          throwError (BrokerRepositoryNotEditable tid)
        installation <-
          maybe (throwError (BrokerRepositoryNotEditable tid)) pure (bindingInstallationId binding)
        records <- ExceptT (loadTaskPublications connection tid)
        case filter (isActiveState . publicationState) records of
          active : _ -> pure (active, False)
          [] -> do
            let record = newPublicationRecord now tid aid branchFor binding installation records
            liftIO (insertPublication connection record)
            when automatic $
              liftIO $
                SQLite.execute
                  connection
                  "INSERT INTO automatic_publications(operation_id, task_id, created_at) VALUES (?, ?, ?)"
                  (publicationOperationId record, taskIdText tid, encodeTime now)
            pure (record, True)

loadAutomaticExisting :: SQLite.Connection -> TaskId -> Bool -> IO (Either BrokerStoreError [PublicationRecord])
loadAutomaticExisting connection tid automatic
  | not automatic = pure (Right [])
  | otherwise = do
      automaticRows <-
        SQLite.query
          connection
          "SELECT operation_id FROM automatic_publications WHERE task_id = ? ORDER BY created_at, operation_id"
          (SQLite.Only (taskIdText tid)) :: IO [SQLite.Only Text]
      sequence <$> traverse (\(SQLite.Only operationId) -> loadAutomaticPublication connection operationId) automaticRows

loadPublicationBinding :: SQLite.Connection -> TaskId -> IO (Either BrokerStoreError RepositoryBinding)
loadPublicationBinding connection tid = do
  rows <- SQLite.query connection selectBinding (SQLite.Only (taskIdText tid))
  pure $ case rows of
    [] -> Left (BrokerBindingMissing tid)
    [row] -> decodeBinding row
    _ -> Left (BrokerStoreDecodeError ("duplicate repository binding for task " <> T.unpack (taskIdText tid)))

loadTaskPublications :: SQLite.Connection -> TaskId -> IO (Either BrokerStoreError [PublicationRecord])
loadTaskPublications connection tid = do
  existing <- SQLite.query connection selectPublicationsByTask (SQLite.Only (taskIdText tid))
  pure (traverse decodePublicationRow existing)

newPublicationRecord :: UTCTime -> TaskId -> AttemptId -> (TaskId -> Integer -> Text) -> RepositoryBinding -> Integer -> [PublicationRecord] -> PublicationRecord
newPublicationRecord now tid aid branchFor binding installation records =
  let nextRevision = maximum (0 : map publicationRevision records) + 1
   in PublicationRecord
        { publicationOperationId = "publication-" <> taskIdText tid <> "-" <> T.pack (show nextRevision)
        , publicationTaskId = tid
        , publicationAttemptId = aid
        , publicationRepositoryId = bindingRepositoryId binding
        , publicationInstallationId = installation
        , publicationBranch = branchFor tid nextRevision
        , publicationBaseRef = bindingDefaultBranch binding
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

isValidApproval :: PublicationRecord -> UTCTime -> Bool
isValidApproval record now =
  case publicationExpiresAt record of
    Just expiresAt -> now < expiresAt
    Nothing -> False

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

