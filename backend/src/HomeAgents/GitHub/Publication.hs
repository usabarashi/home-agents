{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.GitHub.Publication
  ( SnapshotPreparation (..)
  , PublicationOps (..)
  , preparePublicationSnapshot
  , preparationFailureCode
  , recoverInterruptedCaptures
  , executeApprovedPublication
  , RecoveryResult (..)
  , RecoveryOps (..)
  , recoverBrokerPublications
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime)
import Data.Time.Clock (getCurrentTime)
import HomeAgents.GitHub.Audit (BrokerAuditEvent (..))
import HomeAgents.GitHub.BrokerStore
import HomeAgents.Types (attemptIdText, taskIdText)

data RecoveryResult
  = RecoveryCompleted
  | RecoveryConflict Text
  | RecoveryPending Text
  deriving stock (Eq, Show)

data RecoveryOps = RecoveryOps
  { recoveryNow :: IO UTCTime
  , recoveryCheck :: RepositoryBinding -> PublicationRecord -> IO (Either Text RecoveryResult)
  , recoveryAudit :: BrokerAuditEvent -> IO (Either Text ())
  }

preparationFailureCode :: Text -> Text
preparationFailureCode code
  | "snapshot_storage_failed" `T.isPrefixOf` code = "snapshot_storage_failed"
  | "snapshot_failed" `T.isPrefixOf` code = "snapshot_failed"
  | T.null code = "preparation_failed"
  | T.length code <= 128 && T.all safeChar code = code
  | otherwise = "preparation_failed"
  where
    safeChar c = (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c == '_' || c == '-' || c == ':' || c == '.'

recoverInterruptedCaptures :: BrokerStore -> UTCTime -> IO (Either Text ())
recoverInterruptedCaptures store now = do
  loaded <- listAllPublications store
  case loaded of
    Left err -> pure (Left (brokerStoreErrorText err))
    Right records -> go records
  where
    go [] = pure (Right ())
    go (record : rest)
      | publicationState record /= PublicationSnapshotPending = go rest
      | otherwise = do
          result <-
            markPublicationPreparationFailed
              store
              now
              (publicationOperationId record)
              (publicationPreparationGeneration record)
              "capture_interrupted"
          case result of
            Left err -> pure (Left (brokerStoreErrorText err))
            Right _ -> go rest

recoverBrokerPublications :: BrokerStore -> RecoveryOps -> IO (Either Text ())
recoverBrokerPublications store ops = do
  loaded <- listAllPublications store
  case loaded of
    Left err -> pure (Left (brokerStoreErrorText err))
    Right records -> go records
  where
    go [] = pure (Right ())
    go (record : rest)
      | publicationState record `notElem` [PublicationConsumed, PublicationPostWriteVerificationPending, PublicationPushedPendingApproval] = go rest
      | otherwise = do
          bindingResult <- getBinding store (publicationTaskId record)
          case bindingResult of
            Left err -> pure (Left (brokerStoreErrorText err))
            Right Nothing -> go rest
            Right (Just binding) -> do
              now <- recoveryNow ops
              if not (bindingMatchesPublication binding record)
                then do
                  _ <- markPublicationConflict store now (publicationOperationId record) "repository_identity_mismatch"
                  auditRecovery ops now "recovery.check" "conflict" record (Just "repository_identity_mismatch")
                  go rest
                else do
                  checked <- recoveryCheck ops binding record
                  case checked of
                    Left code -> auditRecovery ops now "recovery.check" "unknown" record (Just code) >> go rest
                    Right result -> case result of
                      RecoveryPending code -> auditRecovery ops now "recovery.check" "pending" record (Just code) >> go rest
                      RecoveryConflict code -> do
                        _ <- markPublicationConflict store now (publicationOperationId record) code
                        auditRecovery ops now "recovery.check" "conflict" record (Just code)
                        go rest
                      RecoveryCompleted -> do
                        prepared <-
                          if publicationState record == PublicationConsumed
                            then beginPostWriteVerification store now (publicationOperationId record)
                            else pure (Right record)
                        case prepared of
                          Left err -> pure (Left (brokerStoreErrorText err))
                          Right current -> do
                            finished <- completePublication store now (publicationOperationId current)
                            case finished of
                              Left err -> pure (Left (brokerStoreErrorText err))
                              Right _ -> do
                                auditRecovery ops now "recovery.check" "completed" current Nothing
                                go rest

auditRecovery :: RecoveryOps -> UTCTime -> Text -> Text -> PublicationRecord -> Maybe Text -> IO ()
auditRecovery ops now operation result record detail = do
  _ <-
    recoveryAudit ops
      BrokerAuditEvent
        { auditEventId = publicationOperationId record <> ":" <> operation <> ":" <> result
        , auditTime = now
        , auditOperation = operation
        , auditResult = result
        , auditTaskId = Just (taskIdText (publicationTaskId record))
        , auditPublicationId = Just (publicationOperationId record)
        , auditRepositoryId = Just (publicationRepositoryId record)
        , auditInstallationId = Just (publicationInstallationId record)
        , auditRequesterId = Nothing
        , auditOperatorUid = publicationOperatorUid record
        , auditSnapshotDigest = publicationSnapshotDigest record
        , auditDetail = detail
        }
  pure ()

data SnapshotPreparation = SnapshotPreparation
  { prepareBaseSha :: Text
  , prepareParentSha :: Maybe Text
  , prepareMergeBaseSha :: Maybe Text
  , prepareExpectedOldSha :: Maybe Text
  , prepareSnapshotDigest :: Text
  , preparePayloadDigest :: Text
  , prepareExpiresAt :: UTCTime
  }

data PublicationOps = PublicationOps
  { opsStore :: BrokerStore
  , opsNow :: IO UTCTime
  , opsVerifyPolicy :: RepositoryBinding -> PublicationRecord -> IO (Either Text ())
  , opsPush :: RepositoryBinding -> PublicationRecord -> IO (Either Text ())
  , opsVerifyPush :: RepositoryBinding -> PublicationRecord -> IO (Either Text ())
  , opsCreatePullRequest :: RepositoryBinding -> PublicationRecord -> IO (Either Text (Integer, Integer))
  , opsVerifyPullRequest :: RepositoryBinding -> PublicationRecord -> IO (Either Text ())
  , opsAudit :: BrokerAuditEvent -> IO (Either Text ())
  }

preparePublicationSnapshot ::
  BrokerStore ->
  (PublicationRecord -> RepositoryBinding -> IO (Either Text SnapshotPreparation)) ->
  Text ->
  IO (Either Text PublicationRecord)
preparePublicationSnapshot store prepare operationId = do
  loaded <- getPublication store operationId
  case loaded of
    Left err -> pure (Left (brokerStoreErrorText err))
    Right record ->
      case publicationState record of
        PublicationSnapshotPending -> do
          now <- getCurrentTime
          let failCapture code = do
                _ <-
                  markPublicationPreparationFailed
                    store
                    now
                    operationId
                    (publicationPreparationGeneration record)
                    (preparationFailureCode code)
                pure (Left code)
          bindingResult <- getBinding store (publicationTaskId record)
          case bindingResult of
            Left err -> pure (Left (brokerStoreErrorText err))
            Right Nothing -> failCapture "binding_missing"
            Right (Just binding)
              | not (bindingMatchesPublication binding record) ->
                  failCapture "repository_identity_mismatch"
              | otherwise -> do
                  prepared <- prepare record binding
                  case prepared of
                    Left code -> failCapture code
                    Right snapshotValue -> do
                      stored <-
                        recordPublicationSnapshot
                          store
                          now
                          operationId
                          (prepareSnapshotDigest snapshotValue)
                          (preparePayloadDigest snapshotValue)
                          (prepareBaseSha snapshotValue)
                          (prepareParentSha snapshotValue)
                          (prepareMergeBaseSha snapshotValue)
                          (prepareExpectedOldSha snapshotValue)
                          (prepareExpiresAt snapshotValue)
                      case stored of
                        Left err -> pure (Left (brokerStoreErrorText err))
                        Right ready -> pure (Right ready)
        _ -> pure (Right record)

executeApprovedPublication ::
  BrokerStore ->
  PublicationOps ->
  Text ->
  IO (Either Text PublicationRecord)
executeApprovedPublication store ops operationId = do
  loaded <- getPublication store operationId
  case loaded of
    Left err -> pure (Left (brokerStoreErrorText err))
    Right record -> do
      bindingResult <- getBinding store (publicationTaskId record)
      case bindingResult of
        Left err -> pure (Left (brokerStoreErrorText err))
        Right Nothing -> pure (Left "binding_missing")
        Right (Just binding) ->
          if publicationState record /= PublicationApproved
            then pure (Left ("invalid_state:" <> publicationStateToText (publicationState record)))
            else if not (bindingMatchesPublication binding record)
              then do
                now <- opsNow ops
                _ <- audit ops now "binding.recheck" "failed" record (Just "repository_identity_mismatch")
                _ <- markPublicationFailedStore ops record "repository_identity_mismatch"
                pure (Left "repository_identity_mismatch")
              else do
                now <- opsNow ops
                consumed <- consumeApproval store now operationId
                case consumed of
                  Left (BrokerApprovalExpired _) -> do
                    _ <- audit ops now "approval.expired" "expired" record (Just "approval_expired")
                    pure (Left "approval_expired")
                  Left err -> pure (Left (brokerStoreErrorText err))
                  Right consumedRecord -> do
                    auditResult <- audit ops now "approval.consumed" "completed" consumedRecord Nothing
                    case auditResult of
                      Left code -> pure (Left code)
                      Right () -> runGated ops now binding consumedRecord

runGated :: PublicationOps -> UTCTime -> RepositoryBinding -> PublicationRecord -> IO (Either Text PublicationRecord)
runGated ops now _binding record = do
  allowed <- checkApprovalDeadline record now
  if not allowed
    then do
      _ <- audit ops now "approval.expired" "failed" record (Just "approval_expired")
      failed <- markPublicationFailedStore ops record "approval_expired"
      pure (Left (either (const "approval_expired") (const "approval_expired") failed))
    else do
      fresh <- refreshBinding ops record
      case fresh of
        Left code -> failPublicationBinding ops now record code
        Right binding -> do
          policy <- opsVerifyPolicy ops binding record
          case policy of
            Left code -> do
              _ <- audit ops now "policy.verify" "failed" record (Just code)
              failed <- markPublicationFailedStore ops record "policy_failed"
              pure (Left (either (const "policy_failed") (const "policy_failed") failed))
            Right () -> do
              audit ops now "policy.verify" "completed" record Nothing >>= either (pure . Left) (const (pushPhase ops now binding record))

pushPhase :: PublicationOps -> UTCTime -> RepositoryBinding -> PublicationRecord -> IO (Either Text PublicationRecord)
pushPhase ops _now _binding record = do
  now <- opsNow ops
  allowed <- checkApprovalDeadline record now
  if not allowed
    then do
      _ <- audit ops now "approval.expired" "failed" record (Just "approval_expired")
      failed <- markPublicationFailedStore ops record "approval_expired"
      pure (Left (either (const "approval_expired") (const "approval_expired") failed))
    else do
      fresh <- refreshBinding ops record
      case fresh of
        Left code -> failPublicationBinding ops now record code
        Right binding -> do
          pushed <- opsPush ops binding record
          case pushed of
            Left code
              | code `elem` conflictCodes -> do
                  _ <- audit ops now "branch.push" "conflict" record (Just code)
                  _ <- markPublicationConflict (brokerStoreOf ops) now (publicationOperationId record) code
                  pure (Left "publication_conflict")
              | otherwise -> do
                  _ <- audit ops now "branch.push" "failed" record (Just code)
                  failed <- markPublicationFailedStore ops record "push_failed"
                  pure (Left (either (const "push_failed") (const "push_failed") failed))
            Right () -> do
              audit ops now "branch.push" "completed" record Nothing >>= either (pure . Left) (const (continueAfterPush ops now binding record))

continueAfterPush :: PublicationOps -> UTCTime -> RepositoryBinding -> PublicationRecord -> IO (Either Text PublicationRecord)
continueAfterPush ops now _binding record = do
  verifying <- beginPostWriteVerificationStore ops record
  case verifying of
    Left code -> pure (Left code)
    Right pending -> do
      fresh <- refreshBinding ops pending
      case fresh of
        Left code -> failPublicationBinding ops now pending code
        Right binding -> do
          verified <- opsVerifyPush ops binding pending
          case verified of
            Left code
              | code `elem` conflictCodes -> do
                  _ <- audit ops now "branch.verify" "conflict" pending (Just code)
                  _ <- markPublicationConflict (brokerStoreOf ops) now (publicationOperationId pending) code
                  pure (Left "publication_conflict")
              | otherwise -> do
                  _ <- audit ops now "branch.verify" "unknown" pending (Just code)
                  pure (Left code)
            Right () -> do
              audit ops now "branch.verify" "completed" pending Nothing >>= either (pure . Left) (const (pullRequestPhase ops now binding pending))

pullRequestPhase :: PublicationOps -> UTCTime -> RepositoryBinding -> PublicationRecord -> IO (Either Text PublicationRecord)
pullRequestPhase ops _now _binding record = do
  now <- opsNow ops
  allowed <- checkApprovalDeadline record now
  if not allowed
    then do
      pushedPending <- markPublicationPushedPendingApproval (brokerStoreOf ops) now (publicationOperationId record) "pr_approval_required"
      case pushedPending of
        Left err -> pure (Left (brokerStoreErrorText err))
        Right pending -> do
          _ <- audit ops now "pr.approval" "required" pending (Just "pr_approval_required")
          pure (Right pending)
    else do
      fresh <- refreshBinding ops record
      case fresh of
        Left code -> failPublicationBinding ops now record code
        Right binding -> do
          created <- opsCreatePullRequest ops binding record
          case created of
            Left code
              | code `elem` conflictCodes -> do
                  _ <- audit ops now "pr.create" "conflict" record (Just code)
                  _ <- markPublicationConflict (brokerStoreOf ops) now (publicationOperationId record) code
                  pure (Left "publication_conflict")
              | otherwise -> do
                  _ <- audit ops now "pr.create" "unknown" record (Just code)
                  pure (Left code)
            Right (prId, prNumber) -> do
              recorded <- recordPublicationPullRequest (brokerStoreOf ops) now (publicationOperationId record) prId prNumber
              case recorded of
                Left err -> pure (Left (brokerStoreErrorText err))
                Right withPr -> do
                  freshPr <- refreshBinding ops withPr
                  case freshPr of
                    Left code -> failPublicationBinding ops now withPr code
                    Right prBinding -> do
                      verified <- opsVerifyPullRequest ops prBinding withPr
                      case verified of
                        Left code
                          | code `elem` conflictCodes -> do
                              _ <- audit ops now "pr.verify" "conflict" withPr (Just code)
                              _ <- markPublicationConflict (brokerStoreOf ops) now (publicationOperationId record) code
                              pure (Left "publication_conflict")
                          | otherwise -> do
                              _ <- audit ops now "pr.verify" "unknown" withPr (Just code)
                              pure (Left code)
                        Right () -> do
                          audit ops now "pr.verify" "completed" withPr Nothing >>= either (pure . Left) (const (complete ops now withPr))

complete :: PublicationOps -> UTCTime -> PublicationRecord -> IO (Either Text PublicationRecord)
complete ops now record = do
  completed <- completePublication (brokerStoreOf ops) now (publicationOperationId record)
  case completed of
    Left err -> pure (Left (brokerStoreErrorText err))
    Right value -> do
      _ <- audit ops now "publication.complete" "completed" value Nothing
      pure (Right value)

conflictCodes :: [Text]
conflictCodes =
  [ "branch_conflict"
  , "parent_mismatch"
  , "remote_sha_mismatch"
  , "base_changed"
  , "base_missing"
  , "pull_request_missing"
  , "pull_request_mismatch"
  , "pull_request_head_mismatch"
  , "publication_conflict"
  ]

markPublicationFailedStore :: PublicationOps -> PublicationRecord -> Text -> IO (Either BrokerStoreError PublicationRecord)
markPublicationFailedStore ops record reason = do
  now <- opsNow ops
  markPublicationFailed (brokerStoreOf ops) now (publicationOperationId record) reason

beginPostWriteVerificationStore :: PublicationOps -> PublicationRecord -> IO (Either Text PublicationRecord)
beginPostWriteVerificationStore ops record = do
  now <- opsNow ops
  result <- beginPostWriteVerification (brokerStoreOf ops) now (publicationOperationId record)
  pure (either (Left . brokerStoreErrorText) Right result)

refreshBinding :: PublicationOps -> PublicationRecord -> IO (Either Text RepositoryBinding)
refreshBinding ops record = do
  bindingResult <- getBinding (brokerStoreOf ops) (publicationTaskId record)
  pure $ case bindingResult of
    Left err -> Left (brokerStoreErrorText err)
    Right Nothing -> Left "binding_missing"
    Right (Just binding)
      | bindingMatchesPublication binding record -> Right binding
      | otherwise -> Left "repository_identity_mismatch"

failPublicationBinding :: PublicationOps -> UTCTime -> PublicationRecord -> Text -> IO (Either Text PublicationRecord)
failPublicationBinding ops now record code = do
  _ <- audit ops now "binding.recheck" "failed" record (Just code)
  failed <- markPublicationFailedStore ops record code
  pure (Left (either (const code) (const code) failed))

checkApprovalDeadline :: PublicationRecord -> UTCTime -> IO Bool
checkApprovalDeadline record now = pure $ case publicationExpiresAt record of
  Just expiresAt -> now < expiresAt
  Nothing -> False

audit :: PublicationOps -> UTCTime -> Text -> Text -> PublicationRecord -> Maybe Text -> IO (Either Text ())
audit ops now operation result record detail =
  opsAudit ops
    BrokerAuditEvent
      { auditEventId = publicationOperationId record <> ":" <> operation <> ":" <> result
      , auditTime = now
      , auditOperation = operation
      , auditResult = result
      , auditTaskId = Just (taskIdText (publicationTaskId record))
      , auditPublicationId = Just (publicationOperationId record)
      , auditRepositoryId = Just (publicationRepositoryId record)
      , auditInstallationId = Just (publicationInstallationId record)
      , auditRequesterId = Nothing
      , auditOperatorUid = publicationOperatorUid record
      , auditSnapshotDigest = publicationSnapshotDigest record
      , auditDetail = detail
      }

brokerStoreOf :: PublicationOps -> BrokerStore
brokerStoreOf = opsStore
