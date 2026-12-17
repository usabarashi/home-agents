{-# LANGUAGE OverloadedStrings #-}

module PublicationSpec (spec) where

import Control.Monad (forM_)
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef)
import qualified Data.Text as T
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import HomeAgents.GitHub.Audit (BrokerAuditEvent (..))
import HomeAgents.GitHub.BrokerStore
import HomeAgents.GitHub.Publication
import HomeAgents.GitHub (RepositoryCapability (..))
import HomeAgents.Types (AttemptId, TaskId, mkAttemptId, mkTaskId)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

spec :: Spec
spec = describe "publication orchestration" $ do
  it "prepares a snapshot once and records its digest and expiry" $ withOrchestrator $ \store _ -> do
    seedEditable store taskOne
    record <- rightOrFail (requestPublication store t0 taskOne attemptOne)
    preparations <- newIORef (0 :: Int)
    let prepare _ _ = do
          modifyIORef' preparations (+ 1)
          pure (Right (preparation t4))
    captured <- rightOrFail (preparePublicationSnapshot store prepare (publicationOperationId record))
    publicationState captured `shouldBe` PublicationCommitPending
    publicationBaseSha captured `shouldBe` Just "base-sha"
    publicationSnapshotDigest captured `shouldBe` Just "aa"
    publicationPayloadDigest captured `shouldBe` Just "bb"
    publicationExpiresAt captured `shouldBe` Just t4
    ready <- rightOrFail (completePublicationCommit store t1 (publicationOperationId record) (publicationPreparationGeneration captured) (T.replicate 40 "a") (T.replicate 40 "b"))
    publicationState ready `shouldBe` PublicationSnapshotReady
    publicationBaseSha ready `shouldBe` Just "base-sha"
    readIORef preparations `shouldReturn` 1
    rightOrFail (preparePublicationSnapshot store prepare (publicationOperationId record))
      `shouldReturn` ready
    readIORef preparations `shouldReturn` 1

  it "marks capture failures as preparation failed" $ withOrchestrator $ \store _ -> do
    seedEditable store taskOne
    record <- rightOrFail (requestPublication store t0 taskOne attemptOne)
    result <- preparePublicationSnapshot store (\_ _ -> pure (Left "snapshot_failed:unsafe snapshot path: ../bad")) (publicationOperationId record)
    result `shouldBe` Left "snapshot_failed:unsafe snapshot path: ../bad"
    loaded <- rightOrFail (getPublication store (publicationOperationId record))
    publicationState loaded `shouldBe` PublicationPreparationFailed
    publicationErrorCode loaded `shouldBe` Just "snapshot_failed"

  it "fails interrupted captures and leaves commit pending work for recovery" $ withOrchestrator $ \store _ -> do
    seedEditable store taskOne
    seedEditable store taskTwo
    interrupted <- rightOrFail (requestPublication store t0 taskOne attemptOne)
    pendingCommit <- rightOrFail (requestPublication store t0 taskTwo attemptOne)
    captured <- rightOrFail (preparePublicationSnapshot store (\_ _ -> pure (Right (preparation t4))) (publicationOperationId pendingCommit))
    publicationState captured `shouldBe` PublicationCommitPending
    rightOrFail (recoverInterruptedCaptures store t2) `shouldReturn` ()
    loadedInterrupted <- rightOrFail (getPublication store (publicationOperationId interrupted))
    publicationState loadedInterrupted `shouldBe` PublicationPreparationFailed
    publicationErrorCode loadedInterrupted `shouldBe` Just "capture_interrupted"
    loadedPending <- rightOrFail (getPublication store (publicationOperationId pendingCommit))
    publicationState loadedPending `shouldBe` PublicationCommitPending

  it "executes policy check, push verification, PR creation, and completion in order" $ withOrchestrator $ \store callbacksRef -> do
    record <- approvedRecord store t4
    let ops = fakeOps store callbacksRef t2 (pure (Right ())) (pure (Right ())) (pure (Right ())) (pure (Right (1234, 9))) (pure (Right ()))
    result <- executeApprovedPublication store ops (publicationOperationId record)
    case result of
      Left err -> expectationFailure (T.unpack err)
      Right completed -> do
        publicationState completed `shouldBe` PublicationCompleted
        publicationPullRequestId completed `shouldBe` Just 1234
        publicationPullRequestNumber completed `shouldBe` Just 9
    calls <- readIORef callbacksRef
    calls `shouldBe` ["policy", "push", "verify-push", "create-pr", "verify-pr"]

  it "does not write when approval is expired" $ withOrchestrator $ \store callbacksRef -> do
    record <- approvedRecord store t3
    let ops = fakeOps store callbacksRef t4 (pure (Right ())) (pure (Right ())) (pure (Right ())) (pure (Right (1234, 9))) (pure (Right ()))
    result <- executeApprovedPublication store ops (publicationOperationId record)
    result `shouldBe` Left "approval_expired"
    readIORef callbacksRef `shouldReturn` []
    loaded <- rightOrFail (getPublication store (publicationOperationId record))
    publicationState loaded `shouldBe` PublicationExpired

  it "stops before push when policy verification fails" $ withOrchestrator $ \store callbacksRef -> do
    record <- approvedRecord store t4
    let ops = fakeOps store callbacksRef t2 (pure (Left "policy_failed")) (pure (Right ())) (pure (Right ())) (pure (Right (1234, 9))) (pure (Right ()))
    result <- executeApprovedPublication store ops (publicationOperationId record)
    result `shouldBe` Left "policy_failed"
    readIORef callbacksRef `shouldReturn` ["policy"]
    loaded <- rightOrFail (getPublication store (publicationOperationId record))
    publicationState loaded `shouldBe` PublicationFailed

  it "stops after a push failure" $ withOrchestrator $ \store callbacksRef -> do
    record <- approvedRecord store t4
    let ops = fakeOps store callbacksRef t2 (pure (Right ())) (pure (Left "push_failed")) (pure (Right ())) (pure (Right (1234, 9))) (pure (Right ()))
    result <- executeApprovedPublication store ops (publicationOperationId record)
    result `shouldBe` Left "push_failed"
    readIORef callbacksRef `shouldReturn` ["policy", "push"]
    loaded <- rightOrFail (getPublication store (publicationOperationId record))
    publicationState loaded `shouldBe` PublicationFailed

  it "keeps post-write verification pending when remote verification is unknown" $ withOrchestrator $ \store callbacksRef -> do
    record <- approvedRecord store t4
    let ops = fakeOps store callbacksRef t2 (pure (Right ())) (pure (Right ())) (pure (Left "remote_unknown")) (pure (Right (1234, 9))) (pure (Right ()))
    result <- executeApprovedPublication store ops (publicationOperationId record)
    result `shouldBe` Left "remote_unknown"
    readIORef callbacksRef `shouldReturn` ["policy", "push", "verify-push"]
    loaded <- rightOrFail (getPublication store (publicationOperationId record))
    publicationState loaded `shouldBe` PublicationPostWriteVerificationPending

  it "requires fresh approval for the PR phase after push when approval expires" $ withOrchestrator $ \store callbacksRef -> do
    record <- approvedRecord store t3
    clockRef <- newIORef [t2, t2, t2, t4]
    let ops = fakeOpsWithClock store callbacksRef (clockFromRef clockRef) (pure (Right ())) (pure (Right ())) (pure (Right ())) (pure (Right (1234, 9))) (pure (Right ()))
    result <- executeApprovedPublication store ops (publicationOperationId record)
    case result of
      Left err -> expectationFailure (T.unpack err)
      Right pending -> publicationState pending `shouldBe` PublicationPushedPendingApproval
    readIORef callbacksRef `shouldReturn` ["policy", "push", "verify-push"]
    loaded <- rightOrFail (getPublication store (publicationOperationId record))
    publicationState loaded `shouldBe` PublicationPushedPendingApproval
    publicationErrorCode loaded `shouldBe` Just "pr_approval_required"

  it "leaves verification pending on an ambiguous PR creation outcome" $ withOrchestrator $ \store callbacksRef -> do
    record <- approvedRecord store t4
    clockRef <- newIORef [t2, t2, t2, t2]
    let ops = fakeOpsWithClock store callbacksRef (clockFromRef clockRef) (pure (Right ())) (pure (Right ())) (pure (Right ())) (pure (Left "pr_unknown")) (pure (Right ()))
    result <- executeApprovedPublication store ops (publicationOperationId record)
    result `shouldBe` Left "pr_unknown"
    readIORef callbacksRef `shouldReturn` ["policy", "push", "verify-push", "create-pr"]
    loaded <- rightOrFail (getPublication store (publicationOperationId record))
    publicationState loaded `shouldBe` PublicationPostWriteVerificationPending

  it "reconciles post-write records with read-only recovery results" $ withOrchestrator $ \store _ -> do
    record <- approvedRecord store t4
    _ <- rightOrFail (consumeApproval store t2 (publicationOperationId record))
    pending <- rightOrFail (beginPostWriteVerification store t2 (publicationOperationId record))
    auditRef <- newIORef []
    let ops = recoveryOps t2 (pure (Right RecoveryCompleted)) auditRef
    recovered <- recoverBrokerPublications store ops
    recovered `shouldBe` Right ()
    loaded <- rightOrFail (getPublication store (publicationOperationId pending))
    publicationState loaded `shouldBe` PublicationCompleted
    length <$> readIORef auditRef `shouldReturn` 1

  it "transitions mismatched recovery checks to conflict without completing" $ withOrchestrator $ \store _ -> do
    record <- approvedRecord store t4
    _ <- rightOrFail (consumeApproval store t2 (publicationOperationId record))
    pending <- rightOrFail (beginPostWriteVerification store t2 (publicationOperationId record))
    auditRef <- newIORef []
    let ops = recoveryOps t2 (pure (Right (RecoveryConflict "remote_sha_mismatch"))) auditRef
    result <- recoverBrokerPublications store ops
    result `shouldBe` Right ()
    loaded <- rightOrFail (getPublication store (publicationOperationId pending))
    publicationState loaded `shouldBe` PublicationConflict
    publicationErrorCode loaded `shouldBe` Just "remote_sha_mismatch"

  it "keeps uncertain recovery checks pending and preserves pushed_pending_approval" $ withOrchestrator $ \store _ -> do
    record <- approvedRecord store t4
    _ <- rightOrFail (consumeApproval store t2 (publicationOperationId record))
    pending <- rightOrFail (beginPostWriteVerification store t2 (publicationOperationId record))
    auditRef <- newIORef []
    _ <- recoverBrokerPublications store (recoveryOps t2 (pure (Right (RecoveryPending "github_unavailable"))) auditRef)
    loadedPending <- rightOrFail (getPublication store (publicationOperationId pending))
    publicationState loadedPending `shouldBe` PublicationPostWriteVerificationPending

    record2 <- approvedRecordFor store taskTwo t4
    _ <- rightOrFail (consumeApproval store t2 (publicationOperationId record2))
    pushed <- rightOrFail (markPublicationPushedPendingApproval store t2 (publicationOperationId record2) "pr_approval_required")
    _ <- recoverBrokerPublications store (recoveryOps t2 (pure (Right (RecoveryPending "pr_approval_required"))) auditRef)
    loadedPushed <- rightOrFail (getPublication store (publicationOperationId pushed))
    publicationState loadedPushed `shouldBe` PublicationPushedPendingApproval

  it "turns known push and PR conflicts into publication_conflict" $ withOrchestrator $ \store callbacksRef -> do
    record <- approvedRecord store t4
    let pushConflict = fakeOps store callbacksRef t2 (pure (Right ())) (pure (Left "branch_conflict")) (pure (Right ())) (pure (Right (1234, 9))) (pure (Right ()))
    result <- executeApprovedPublication store pushConflict (publicationOperationId record)
    result `shouldBe` Left "publication_conflict"
    loaded <- rightOrFail (getPublication store (publicationOperationId record))
    publicationState loaded `shouldBe` PublicationConflict
    publicationErrorCode loaded `shouldBe` Just "branch_conflict"
    readIORef callbacksRef `shouldReturn` ["policy", "push"]

    record2 <- approvedRecordFor store taskTwo t4
    clockRef <- newIORef [t2, t2, t2, t2]
    let prConflict = fakeOpsWithClock store callbacksRef (clockFromRef clockRef) (pure (Right ())) (pure (Right ())) (pure (Right ())) (pure (Left "pull_request_missing")) (pure (Right ()))
    result2 <- executeApprovedPublication store prConflict (publicationOperationId record2)
    result2 `shouldBe` Left "publication_conflict"
    loaded2 <- rightOrFail (getPublication store (publicationOperationId record2))
    publicationState loaded2 `shouldBe` PublicationConflict
    publicationErrorCode loaded2 `shouldBe` Just "pull_request_missing"

preparation :: UTCTime -> SnapshotPreparation
preparation expiry =
  SnapshotPreparation
    { prepareBaseSha = "base-sha"
    , prepareParentSha = Nothing
    , prepareMergeBaseSha = Nothing
    , prepareExpectedOldSha = Nothing
    , prepareSnapshotDigest = "aa"
    , preparePayloadDigest = "bb"
    , prepareExpiresAt = expiry
    }

recoveryOps :: UTCTime -> IO (Either T.Text RecoveryResult) -> IORef [T.Text] -> RecoveryOps
recoveryOps now check auditRef =
  RecoveryOps
    { recoveryNow = pure now
    , recoveryCheck = \_ _ -> check
    , recoveryAudit = \event -> modifyIORef' auditRef (++ [auditOperation event]) >> pure (Right ())
    }

approvedRecordFor :: BrokerStore -> TaskId -> UTCTime -> IO PublicationRecord
approvedRecordFor store tid expiry = do
  seedEditable store tid
  record <- rightOrFail (requestPublication store t0 tid attemptOne)
  let snapshot = preparation expiry
  _ <- rightOrFail $
    recordPublicationSnapshot
      store
      t1
      (publicationOperationId record)
      (prepareSnapshotDigest snapshot)
      (preparePayloadDigest snapshot)
      (prepareBaseSha snapshot)
      Nothing
      Nothing
      Nothing
      expiry
  captured <- rightOrFail (getPublication store (publicationOperationId record))
  _ <- rightOrFail (completePublicationCommit store t1 (publicationOperationId record) (publicationPreparationGeneration captured) (T.replicate 40 "a") (T.replicate 40 "b"))
  _ <- rightOrFail (approvePublication store t1 (publicationOperationId record) 501 "aa")
  pure record

clockFromRef :: IORef [UTCTime] -> IO UTCTime
clockFromRef ref =
  atomicModifyIORef' ref $ \values ->
    case values of
      value : rest -> (rest, value)
      [] -> ([], t4)

withOrchestrator :: (BrokerStore -> IORef [String] -> IO a) -> IO a
withOrchestrator action =
  withSystemTempDirectory "home-agents-publication" $ \directory -> do
    store <- openBrokerStore (directory </> "broker.db") >>= either (\err -> expectationFailure (show err) >> fail "unreachable") pure
    calls <- newIORef []
    result <- action store calls
    closeBrokerStore store
    pure result

seedEditable :: BrokerStore -> TaskId -> IO ()
seedEditable store tid =
  upsertBinding store binding >>= \result -> result `shouldBe` Right ()
  where
    binding =
      RepositoryBinding
        { bindingTaskId = tid
        , bindingRepositoryUrl = "https://github.com/example/project"
        , bindingRepositoryId = 9001
        , bindingOwnerId = 100
        , bindingOwnerLogin = "example"
        , bindingRepositoryName = "project"
        , bindingInstallationId = Just 70
        , bindingCapability = RepositoryEditable
        , bindingDefaultBranch = "main"
        , bindingPullRequest = Nothing
        , bindingCreatedAt = t0
        , bindingUpdatedAt = t0
        }

approvedRecord :: BrokerStore -> UTCTime -> IO PublicationRecord
approvedRecord store expiry = do
  seedEditable store taskOne
  record <- rightOrFail (requestPublication store t0 taskOne attemptOne)
  let snapshot = preparation expiry
  ready <-
    rightOrFail $
      recordPublicationSnapshot
        store
        t1
        (publicationOperationId record)
        (prepareSnapshotDigest snapshot)
        (preparePayloadDigest snapshot)
        (prepareBaseSha snapshot)
        Nothing
        Nothing
        Nothing
        expiry
  _ <- rightOrFail (completePublicationCommit store t1 (publicationOperationId record) (publicationPreparationGeneration ready) (T.replicate 40 "a") (T.replicate 40 "b"))
  _ <- rightOrFail (approvePublication store t1 (publicationOperationId record) 501 "aa")
  pure ready

fakeOps :: BrokerStore -> IORef [String] -> UTCTime -> IO (Either T.Text ()) -> IO (Either T.Text ()) -> IO (Either T.Text ()) -> IO (Either T.Text (Integer, Integer)) -> IO (Either T.Text ()) -> PublicationOps
fakeOps store callsRef now policy push verifyPush createPr verifyPr =
  fakeOpsWithClock store callsRef (pure now) policy push verifyPush createPr verifyPr

fakeOpsWithClock :: BrokerStore -> IORef [String] -> IO UTCTime -> IO (Either T.Text ()) -> IO (Either T.Text ()) -> IO (Either T.Text ()) -> IO (Either T.Text (Integer, Integer)) -> IO (Either T.Text ()) -> PublicationOps
fakeOpsWithClock store callsRef clock policy push verifyPush createPr verifyPr =
  PublicationOps
    { opsStore = store
    , opsNow = clock
    , opsVerifyPolicy = \_ _ -> modifyIORef' callsRef (++ ["policy"]) >> policy
    , opsPush = \_ _ -> modifyIORef' callsRef (++ ["push"]) >> push
    , opsVerifyPush = \_ _ -> modifyIORef' callsRef (++ ["verify-push"]) >> verifyPush
    , opsCreatePullRequest = \_ _ -> modifyIORef' callsRef (++ ["create-pr"]) >> createPr
    , opsVerifyPullRequest = \_ _ -> modifyIORef' callsRef (++ ["verify-pr"]) >> verifyPr
    , opsAudit = \_ -> pure (Right ())
    }

rightOrFail :: Show a => IO (Either a b) -> IO b
rightOrFail action = do
  result <- action
  case result of
    Left err -> expectationFailure (show err) >> fail "unreachable"
    Right value -> pure value

taskOne :: TaskId
taskOne = either (error . show) id (mkTaskId "task-1")

taskTwo :: TaskId
taskTwo = either (error . show) id (mkTaskId "task-2")

attemptOne :: AttemptId
attemptOne = either (error . show) id (mkAttemptId "attempt-1")

t0, t1, t2, t3, t4 :: UTCTime
t0 = UTCTime (fromGregorian 2026 12 15) 0
t1 = UTCTime (fromGregorian 2026 12 15) 10
t2 = UTCTime (fromGregorian 2026 12 15) 20
t3 = UTCTime (fromGregorian 2026 12 15) 30
t4 = UTCTime (fromGregorian 2026 12 15) 40
