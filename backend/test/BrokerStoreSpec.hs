{-# LANGUAGE OverloadedStrings #-}

module BrokerStoreSpec (spec) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Data.Either (isLeft, isRight)
import qualified Database.SQLite.Simple as SQLite
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Data.Time (addUTCTime)
import HomeAgents.GitHub (RepositoryCapability (..))
import HomeAgents.GitHub.BrokerStore
import HomeAgents.Types (AttemptId, PullRequestUpdateReconciliationResult (..), TaskId, TaskPullRequestBinding (..), mkAttemptId, mkTaskId)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

spec :: Spec
spec = describe "GitHub App broker store" $ do
  it "persists repository bindings and updates them in place" $ withBrokerStore $ \store -> do
    let binding = editableBinding taskOne attemptOne t0
    upsertBinding store binding `shouldReturn` Right ()
    getBinding store taskOne `shouldReturn` Right (Just binding)
    let updated = binding {bindingDefaultBranch = "trunk", bindingUpdatedAt = t1}
    upsertBinding store updated `shouldReturn` Right ()
    getBinding store taskOne `shouldReturn` Right (Just updated)
    getBinding store taskTwo `shouldReturn` Right Nothing

  it "persists pull request identity in read-only repository bindings" $ withBrokerStore $ \store -> do
    let pullRequest =
          TaskPullRequestBinding
            { taskPullRequestNumber = 7
            , taskPullRequestId = 700
            , taskPullRequestBaseRef = "main"
            , taskPullRequestBaseSha = T.replicate 40 "a"
            , taskPullRequestHeadRepositoryId = 9001
            , taskPullRequestHeadRef = "renovate/scala-deps"
            , taskPullRequestHeadSha = T.replicate 40 "b"
            }
        binding = (readOnlyBinding taskOne t0) {bindingPullRequest = Just pullRequest}
    upsertBinding store binding `shouldReturn` Right ()
    getBinding store taskOne `shouldReturn` Right (Just binding)
    requestPublication store t0 taskOne attemptOne `shouldReturn` Left (BrokerRepositoryNotEditable taskOne)

  it "creates one active request per task and increments revisions after terminal rejection" $ withBrokerStore $ \store -> do
    seedBinding store (editableBinding taskOne attemptOne t0)
    first <- requestPublication store t0 taskOne attemptOne
    case first of
      Left err -> expectationFailure (show err)
      Right record -> do
        publicationOperationId record `shouldBe` "publication-task-1-1"
        publicationRevision record `shouldBe` 1
        publicationBranch record `shouldBe` "home-agents/task-1"
        publicationBaseRef record `shouldBe` "main"
        publicationState record `shouldBe` PublicationSnapshotPending
        publicationRepositoryId record `shouldBe` 9001
        publicationInstallationId record `shouldBe` 70
        requestPublication store t1 taskOne attemptOne `shouldReturn` Right record
        rejectedRecord <- rightOrFail (rejectPublication store t2 (publicationOperationId record) 501)
        publicationState rejectedRecord `shouldBe` PublicationRejected
        second <- requestPublication store t3 taskOne attemptOne
        case second of
          Left err -> expectationFailure (show err)
          Right next -> do
            publicationOperationId next `shouldBe` "publication-task-1-2"
            publicationRevision next `shouldBe` 2
            listPublicationsForTask store taskOne `shouldReturn` Right [rejectedRecord, next]

  it "manages merge operations with payload-bound approvals, expiry, and outcome states" $ withBrokerStore $ \store -> do
    let policyDigest = T.replicate 64 "a"
        mergeSha = T.replicate 40 "c"
        base = MergeOperationRecord
          { mergeOperationId = ""
          , mergeTaskId = taskOne
          , mergeAttemptId = attemptOne
          , mergeRevision = 0
          , mergeRepositoryId = 9001
          , mergePullRequestNumber = 7
          , mergePullRequestId = 700
          , mergeHeadRepositoryId = 9001
          , mergeHeadSha = T.replicate 40 "b"
          , mergeBaseRef = "main"
          , mergeBaseSha = T.replicate 40 "a"
          , mergeMethod = "squash"
          , mergePolicyDigest = policyDigest
          , mergePayloadDigest = ""
          , mergeState = MergeAwaitingApproval
          , mergeCommitSha = Nothing
          , mergeOperatorUid = Nothing
          , mergeRequestedAt = t0
          , mergeApprovedAt = Nothing
          , mergeRejectedAt = Nothing
          , mergeConsumedAt = Nothing
          , mergeExpiresAt = Nothing
          , mergeErrorCode = Nothing
          }
    requested <- rightOrFail (requestMergeOperation store t0 base)
    let (record, created) = requested
    created `shouldBe` True
    mergeOperationId record `shouldBe` "merge-task-1-1"
    mergeRevision record `shouldBe` 1
    mergePayloadDigest record `shouldBe` mergeRecordDigest record
    (existing, createdAgain) <- rightOrFail (requestMergeOperation store t1 base)
    createdAgain `shouldBe` False
    mergeOperationId existing `shouldBe` mergeOperationId record
    approveMergeOperation store t1 (mergeOperationId record) 501 "wrong" `shouldReturn` Left (BrokerInvalidApproval "merge approval digest does not match")
    reloadedMerge <- rightOrFail (getMergeOperation store (mergeOperationId record)) >>= maybe (fail "missing merge operation") pure
    mergeExpiresAt reloadedMerge `shouldBe` Just (addUTCTime 3600 t0)
    approved <- rightOrFail (approveMergeOperation store t1 (mergeOperationId record) 501 (mergePayloadDigest record))
    mergeState approved `shouldBe` MergeApproved
    mergeApprovedAt approved `shouldBe` Just t1
    mergeExpiresAt approved `shouldBe` Just (addUTCTime 3600 t1)
    beginOne <- newEmptyMVar
    beginTwo <- newEmptyMVar
    _ <- forkIO (beginMergeExecution store t2 (mergeOperationId record) >>= putMVar beginOne)
    _ <- forkIO (beginMergeExecution store t2 (mergeOperationId record) >>= putMVar beginTwo)
    firstBegin <- takeMVar beginOne
    secondBegin <- takeMVar beginTwo
    length (filter isRight [firstBegin, secondBegin]) `shouldBe` 1
    length (filter isLeft [firstBegin, secondBegin]) `shouldBe` 1
    executing <- case filter isRight [firstBegin, secondBegin] of
      [Right value] -> pure value
      _ -> expectationFailure "expected one merge execution claim" >> fail "unreachable"
    mergeState executing `shouldBe` MergeExecuting
    mergeConsumedAt executing `shouldBe` Just t2
    completed <- rightOrFail (completeMergeOperation store t2 (mergeOperationId record) mergeSha)
    mergeState completed `shouldBe` MergeMerged
    mergeCommitSha completed `shouldBe` Just mergeSha
    second <- rightOrFail (requestMergeOperation store t1 base)
    mergeOperationId (fst second) `shouldBe` "merge-task-1-2"
    mergeRevision (fst second) `shouldBe` 2
    approvedSecond <- rightOrFail (approveMergeOperation store t1 (mergeOperationId (fst second)) 501 (mergePayloadDigest (fst second)))
    mergeExpiresAt approvedSecond `shouldBe` Just (addUTCTime 3600 t1)
    beginMergeExecution store (addUTCTime 4000 t1) (mergeOperationId (fst second)) `shouldReturn` Left (BrokerApprovalExpired (mergeOperationId (fst second)))
    latest <- rightOrFail (getLatestMergeForTask store taskOne)
    latest `shouldSatisfy` maybe False (\value -> mergeState value == MergeFailed && mergeErrorCode value == Just "approval_expired")
  it "manages pull request update operations with digest approval and single execution" $ withBrokerStore $ \store -> do
    let policyDigest = T.replicate 64 "a"
        treeSha = T.replicate 40 "c"
        newCommit = T.replicate 40 "d"
        base =
          PullRequestUpdateRecord
            { pruOperationId = "update-task-1-1"
            , pruTaskId = taskOne
            , pruAttemptId = attemptOne
            , pruRevision = 1
            , pruRepositoryId = 9001
            , pruInstallationId = 0
            , pruPullRequestNumber = 7
            , pruPullRequestId = 700
            , pruHeadRepositoryId = 9001
            , pruHeadRef = "renovate/scala-deps"
            , pruExpectedHeadSha = T.replicate 40 "b"
            , pruBaseRef = "main"
            , pruBaseSha = T.replicate 40 "a"
            , pruSnapshotDigest = "snap-1"
            , pruTreeSha = treeSha
            , pruDeltaDigest = T.replicate 64 "d"
            , pruCommitMessage = "home-agents: update pull request\n\nOperation: update-task-1-1\n"
            , pruPayloadDigest = ""
            , pruPolicyDigest = policyDigest
            , pruState = UpdateAwaitingApproval
            , pruNewCommitSha = Nothing
            , pruOperatorUid = Nothing
            , pruRequestedAt = t0
            , pruApprovedAt = Nothing
            , pruRejectedAt = Nothing
            , pruConsumedAt = Nothing
            , pruExpiresAt = Nothing
            , pruErrorCode = Nothing
            }
        record = base {pruPayloadDigest = pullRequestUpdateDigest base}
    (inserted, created) <- rightOrFail (insertPullRequestUpdate store t0 record)
    created `shouldBe` True
    pruPayloadDigest inserted `shouldBe` pullRequestUpdateDigest record
    reloadedInserted <- rightOrFail (getPullRequestUpdate store "update-task-1-1") >>= maybe (fail "missing update") pure
    pruExpiresAt reloadedInserted `shouldBe` Just (addUTCTime 3600 t0)
    pullRequestUpdateDigest (base {pruDeltaDigest = T.replicate 64 "e"})
      `shouldNotBe` pruPayloadDigest inserted
    (existing, createdAgain) <- rightOrFail (insertPullRequestUpdate store t1 record)
    createdAgain `shouldBe` False
    pruOperationId existing `shouldBe` "update-task-1-1"
    approvePullRequestUpdate store t1 "update-task-1-1" 501 "wrong" `shouldReturn` Left (BrokerInvalidApproval "update approval digest does not match")
    approved <- rightOrFail (approvePullRequestUpdate store t1 "update-task-1-1" 501 (pruPayloadDigest record))
    pruState approved `shouldBe` UpdateApproved
    pruExpiresAt approved `shouldBe` Just (addUTCTime 3600 t1)
    beginOne <- newEmptyMVar
    beginTwo <- newEmptyMVar
    _ <- forkIO (beginPullRequestUpdateExecution store t2 "update-task-1-1" >>= putMVar beginOne)
    _ <- forkIO (beginPullRequestUpdateExecution store t2 "update-task-1-1" >>= putMVar beginTwo)
    firstBegin <- takeMVar beginOne
    secondBegin <- takeMVar beginTwo
    length (filter isRight [firstBegin, secondBegin]) `shouldBe` 1
    length (filter isLeft [firstBegin, secondBegin]) `shouldBe` 1
    completed <- rightOrFail (completePullRequestUpdate store t2 "update-task-1-1" newCommit)
    pruState completed `shouldBe` UpdateCompleted
    pruNewCommitSha completed `shouldBe` Just newCommit
    latest <- rightOrFail (getLatestPullRequestUpdate store taskOne)
    latest `shouldSatisfy` maybe False (\value -> pruState value == UpdateCompleted)
    let reconciledBase =
          record
            { pruOperationId = "update-task-1-2"
            , pruRevision = 2
            , pruState = UpdateOutcomeUnknown
            }
    (reconciledRecord, _) <- rightOrFail (insertPullRequestUpdate store t1 reconciledBase)
    reconciled <- rightOrFail (reconcilePullRequestUpdate store t2 (pruOperationId reconciledRecord) (UpdateReconciledSucceeded newCommit))
    pruState reconciled `shouldBe` UpdateCompleted
    pruNewCommitSha reconciled `shouldBe` Just newCommit
  it "canonicalizes pull request update delta digests without delimiter ambiguity" $ do
    let additions = [("scala/build.sbt", "Zml4ZWQK", "100644"), ("README.md", "aGVsbG8=", "100644")]
        deletions = ["old.scala"]
    pullRequestUpdateDeltaDigest (reverse additions) deletions
      `shouldBe` pullRequestUpdateDeltaDigest additions deletions
    pullRequestUpdateDeltaDigest additions ["a\ndel=b"]
      `shouldNotBe` pullRequestUpdateDeltaDigest additions ["a", "b"]

  it "invalidates legacy v8 pending update approvals when delta digests are unavailable" $ withSystemTempDirectory "home-agents-broker" $ \directory -> do
    let path = directory </> "broker.db"
        tid value = either (error . show) id (mkTaskId value)
        record taskId operationId state =
          PullRequestUpdateRecord
            { pruOperationId = operationId
            , pruTaskId = taskId
            , pruAttemptId = attemptOne
            , pruRevision = 1
            , pruRepositoryId = 9001
            , pruInstallationId = 0
            , pruPullRequestNumber = 7
            , pruPullRequestId = 700
            , pruHeadRepositoryId = 9001
            , pruHeadRef = "renovate/scala-deps"
            , pruExpectedHeadSha = T.replicate 40 "b"
            , pruBaseRef = "main"
            , pruBaseSha = T.replicate 40 "a"
            , pruSnapshotDigest = "snap-legacy"
            , pruTreeSha = T.replicate 40 "c"
            , pruDeltaDigest = T.replicate 64 "d"
            , pruCommitMessage = "home-agents: update pull request\n\nOperation: " <> operationId
            , pruPayloadDigest = ""
            , pruPolicyDigest = ""
            , pruState = state
            , pruNewCommitSha = Nothing
            , pruOperatorUid = Nothing
            , pruRequestedAt = t0
            , pruApprovedAt = Nothing
            , pruRejectedAt = Nothing
            , pruConsumedAt = Nothing
            , pruExpiresAt = Nothing
            , pruErrorCode = Nothing
            }
        legacyAwaiting = record (tid "task-legacy-awaiting") "update-legacy-awaiting" UpdateAwaitingApproval
        legacyApproved = record (tid "task-legacy-approved") "update-legacy-approved" UpdateApproved
        legacyOutcome = record (tid "task-legacy-outcome") "update-legacy-outcome" UpdateOutcomeUnknown
    store <- rightOrFail (openBrokerStore path)
    _ <- rightOrFail (insertPullRequestUpdate store t0 legacyAwaiting)
    _ <- rightOrFail (insertPullRequestUpdate store t0 legacyApproved)
    _ <- rightOrFail (insertPullRequestUpdate store t0 legacyOutcome)
    closeBrokerStore store
    SQLite.withConnection path $ \connection -> do
      SQLite.execute_ connection "ALTER TABLE pull_request_updates DROP COLUMN delta_digest"
      SQLite.execute_ connection "DROP TABLE publication_intents"
      SQLite.execute_ connection "DROP TABLE automatic_publications"
      SQLite.execute_ connection "UPDATE broker_meta SET value = '8' WHERE key = 'schema_version'"
    reopened <- rightOrFail (openBrokerStore path)
    intentAfterMigration <- getPublicationIntent reopened (either (error . show) id (mkTaskId "task-legacy-awaiting"))
    intentAfterMigration `shouldBe` Right Nothing
    awaiting <- rightOrFail (getPullRequestUpdate reopened "update-legacy-awaiting") >>= maybe (fail "missing awaiting update") pure
    pruState awaiting `shouldBe` UpdatePreparationFailed
    pruErrorCode awaiting `shouldBe` Just "legacy_delta_unavailable"
    approved <- rightOrFail (getPullRequestUpdate reopened "update-legacy-approved") >>= maybe (fail "missing approved update") pure
    pruState approved `shouldBe` UpdatePreparationFailed
    pruErrorCode approved `shouldBe` Just "legacy_delta_unavailable"
    outcome <- rightOrFail (getPullRequestUpdate reopened "update-legacy-outcome") >>= maybe (fail "missing outcome update") pure
    pruState outcome `shouldBe` UpdateOutcomeUnknown
    closeBrokerStore reopened

  it "rejects publication requests for missing and read-only bindings" $ withBrokerStore $ \store -> do
    requestPublication store t0 taskOne attemptOne `shouldReturn` Left (BrokerBindingMissing taskOne)
    seedBinding store (readOnlyBinding taskOne t0)
    requestPublication store t0 taskOne attemptOne `shouldReturn` Left (BrokerRepositoryNotEditable taskOne)

  it "keeps a returned active request even when it is approved" $ withBrokerStore $ \store -> do
    seedBinding store (editableBinding taskOne attemptOne t0)
    record <- rightOrFail (requestPublication store t0 taskOne attemptOne)
    ready <- rightOrFail (recordPublicationSnapshot store t1 (publicationOperationId record) "aa" "bb" "base" Nothing Nothing Nothing t3)
    approved <- rightOrFail (approveWithCommit store t2 (publicationOperationId record) 501)
    publicationState approved `shouldBe` PublicationApproved
    publicationState ready `shouldBe` PublicationCommitPending
    getPublicationByTask store taskOne `shouldReturn` Right (Just approved)
    requestPublication store t2 taskOne attemptOne `shouldReturn` Right approved

  it "requires a valid snapshot before approval and forbids snapshot rebinding" $ withBrokerStore $ \store -> do
    seedBinding store (editableBinding taskOne attemptOne t0)
    record <- rightOrFail (requestPublication store t0 taskOne attemptOne)
    approveWithCommit store t1 (publicationOperationId record) 501
      `shouldReturn` Left (BrokerInvalidState record PublicationCommitPending)
    recordPublicationSnapshot store t1 (publicationOperationId record) "not hex!" "bb" "base" Nothing Nothing Nothing t3
      `shouldReturn` Left (BrokerInvalidSnapshot "snapshot and payload digests must be non-empty bounded hex strings")
    rightOrFail (recordPublicationSnapshot store t1 (publicationOperationId record) "aa" "bb" "base" Nothing Nothing Nothing t3)
    expectLeft (recordPublicationSnapshot store t1 (publicationOperationId record) "cc" "dd" "base" Nothing Nothing Nothing t3)

  it "consumes an approved operation once and rejects an expired approval" $ withBrokerStore $ \store -> do
    seedBinding store (editableBinding taskOne attemptOne t0)
    record <- rightOrFail (requestPublication store t0 taskOne attemptOne)
    _ <- rightOrFail (recordPublicationSnapshot store t1 (publicationOperationId record) "aa" "bb" "base" Nothing Nothing Nothing t2)
    _ <- rightOrFail (approveWithCommit store t1 (publicationOperationId record) 501)
    consumeApproval store t2 (publicationOperationId record) `shouldReturn` Left (BrokerApprovalExpired (publicationOperationId record))
    expired <- getPublication store (publicationOperationId record)
    case expired of
      Left err -> expectationFailure (show err)
      Right value -> publicationState value `shouldBe` PublicationExpired
    expectLeft (consumeApproval store t1 (publicationOperationId record))

  it "serializes concurrent consumption and never double-consumes" $ withBrokerStore $ \store -> do
    seedBinding store (editableBinding taskOne attemptOne t0)
    record <- rightOrFail (requestPublication store t0 taskOne attemptOne)
    _ <- rightOrFail (recordPublicationSnapshot store t1 (publicationOperationId record) "aa" "bb" "base" Nothing Nothing Nothing t3)
    _ <- rightOrFail (approveWithCommit store t1 (publicationOperationId record) 501)
    start <- newEmptyMVar
    results <- newEmptyMVar
    putMVar start ()
    let worker = do
          takeMVar start
          result <- consumeApproval store t2 (publicationOperationId record)
          putMVar results result
    _ <- forkIO worker
    _ <- forkIO worker
    putMVar start ()
    first <- takeMVar results
    second <- takeMVar results
    length (filter isRight [first, second]) `shouldBe` 1
    (first, second) `shouldSatisfy` (\(a, b) -> isLeft a || isLeft b)

  it "persists state across broker restarts" $ withSystemTempDirectory "home-agents-broker" $ \directory -> do
    let path = directory </> "broker.db"
    store <- rightOrFail (openBrokerStore path)
    seedBinding store (editableBinding taskOne attemptOne t0)
    record <- rightOrFail (requestPublication store t0 taskOne attemptOne)
    _ <- rightOrFail (recordPublicationSnapshot store t1 (publicationOperationId record) "aa" "bb" "base" Nothing Nothing Nothing t3)
    _ <- rightOrFail (approveWithCommit store t1 (publicationOperationId record) 501)
    consumed <- rightOrFail (consumeApproval store t2 (publicationOperationId record))
    publicationState consumed `shouldBe` PublicationConsumed
    closeBrokerStore store
    reopened <- rightOrFail (openBrokerStore path)
    getPublication reopened (publicationOperationId record) `shouldReturn` Right consumed
    expectLeft (consumeApproval reopened t2 (publicationOperationId record))
    expectRight (getBinding reopened taskOne)
    closeBrokerStore reopened

  it "records post-write verification, PR identity, completion, conflict, and pushed-pending states" $ withBrokerStore $ \store -> do
    seedBinding store (editableBinding taskOne attemptOne t0)
    record <- rightOrFail (requestPublication store t0 taskOne attemptOne)
    _ <- rightOrFail (recordPublicationSnapshot store t1 (publicationOperationId record) "aa" "bb" "base" Nothing Nothing Nothing t3)
    _ <- rightOrFail (approveWithCommit store t1 (publicationOperationId record) 501)
    consumed <- rightOrFail (consumeApproval store t2 (publicationOperationId record))
    publicationState consumed `shouldBe` PublicationConsumed
    verifying <- rightOrFail (beginPostWriteVerification store t2 (publicationOperationId record))
    publicationState verifying `shouldBe` PublicationPostWriteVerificationPending
    withPr <- rightOrFail (recordPublicationPullRequest store t2 (publicationOperationId record) 1234 9)
    publicationPullRequestId withPr `shouldBe` Just 1234
    publicationPullRequestNumber withPr `shouldBe` Just 9
    completed <- rightOrFail (completePublication store t2 (publicationOperationId record))
    publicationState completed `shouldBe` PublicationCompleted
    expectLeft (markPublicationConflict store t2 (publicationOperationId record) "late")
    recordPublicationPullRequest store t2 (publicationOperationId record) 0 9 `shouldReturn` Left (BrokerInvalidApproval "PR identity must be positive")

    seedBinding store (editableBinding taskTwo attemptOne t0)
    record2 <- rightOrFail (requestPublication store t0 taskTwo attemptOne)
    _ <- rightOrFail (recordPublicationSnapshot store t1 (publicationOperationId record2) "cc" "dd" "base" Nothing Nothing Nothing t3)
    _ <- rightOrFail (approveWithCommit store t1 (publicationOperationId record2) 501)
    _ <- rightOrFail (consumeApproval store t2 (publicationOperationId record2))
    pushed <- rightOrFail (markPublicationPushedPendingApproval store t2 (publicationOperationId record2) "pr_approval_required")
    publicationState pushed `shouldBe` PublicationPushedPendingApproval
    publicationErrorCode pushed `shouldBe` Just "pr_approval_required"
    conflicted <- rightOrFail (markPublicationConflict store t2 (publicationOperationId record2) "head_changed")
    publicationState conflicted `shouldBe` PublicationConflict

  it "requires a completed commit before approval" $ withBrokerStore $ \store -> do
    seedBinding store (editableBinding taskOne attemptOne t0)
    record <- rightOrFail (requestPublication store t0 taskOne attemptOne)
    captured <- rightOrFail (recordPublicationSnapshot store t1 (publicationOperationId record) "aa" "bb" "base" Nothing Nothing Nothing t3)
    approvePublication store t1 (publicationOperationId record) 501 "aa"
      `shouldReturn` Left (BrokerInvalidState captured PublicationSnapshotReady)

  it "increments preparation generation on inclusion reset and fences stale workers" $ withBrokerStore $ \store -> do
    seedBinding store (editableBinding taskOne attemptOne t0)
    record <- rightOrFail (requestPublication store t0 taskOne attemptOne)
    captured <- rightOrFail (recordPublicationSnapshot store t1 (publicationOperationId record) "aa" "bb" "base" Nothing Nothing Nothing t3)
    let generationOne = publicationPreparationGeneration captured
    ready <- rightOrFail (completePublicationCommit store t1 (publicationOperationId record) generationOne (T.replicate 40 "a") (T.replicate 40 "b"))
    publicationState ready `shouldBe` PublicationSnapshotReady
    reset <- rightOrFail (resetPublicationSnapshot store t2 (publicationOperationId record) ["src/new.txt"])
    publicationState reset `shouldBe` PublicationSnapshotPending
    publicationPreparationGeneration reset `shouldBe` generationOne + 1
    publicationInclusionManifest reset `shouldBe` ["src/new.txt"]
    publicationBaseSha reset `shouldBe` Nothing
    publicationCommitSha reset `shouldBe` Nothing
    expectLeft (completePublicationCommit store t2 (publicationOperationId record) generationOne (T.replicate 40 "a") (T.replicate 40 "b"))
    expectLeft (markPublicationPreparationFailed store t2 (publicationOperationId record) generationOne "stale")
    recaptured <- rightOrFail (recordPublicationSnapshot store t2 (publicationOperationId record) "cc" "dd" "base" Nothing Nothing Nothing t3)
    publicationState recaptured `shouldBe` PublicationCommitPending
    finalized <- rightOrFail (completePublicationCommit store t2 (publicationOperationId record) (publicationPreparationGeneration recaptured) (T.replicate 40 "c") (T.replicate 40 "d"))
    publicationState finalized `shouldBe` PublicationSnapshotReady

  it "records preparation failure only for the current generation" $ withBrokerStore $ \store -> do
    seedBinding store (editableBinding taskOne attemptOne t0)
    record <- rightOrFail (requestPublication store t0 taskOne attemptOne)
    captured <- rightOrFail (recordPublicationSnapshot store t1 (publicationOperationId record) "aa" "bb" "base" Nothing Nothing Nothing t3)
    failed <- rightOrFail (markPublicationPreparationFailed store t1 (publicationOperationId record) (publicationPreparationGeneration captured) "github_unavailable")
    publicationState failed `shouldBe` PublicationPreparationFailed
    publicationErrorCode failed `shouldBe` Just "github_unavailable"
    expectLeft (completePublicationCommit store t1 (publicationOperationId record) (publicationPreparationGeneration captured) (T.replicate 40 "a") (T.replicate 40 "b"))
    next <- rightOrFail (requestPublication store t2 taskOne attemptOne)
    publicationOperationId next `shouldBe` "publication-task-1-2"
    publicationRevision next `shouldBe` 2

  it "remembers snapshot bindings and operator identity" $ withBrokerStore $ \store -> do
    seedBinding store (editableBinding taskOne attemptOne t0)
    record <- rightOrFail (requestPublication store t0 taskOne attemptOne)
    ready <- rightOrFail (recordPublicationSnapshot store t1 (publicationOperationId record) "aa" "bb" "base-sha" (Just "parent") (Just "merge") (Just "old") t3)
    publicationBaseSha ready `shouldBe` Just "base-sha"
    publicationParentSha ready `shouldBe` Just "parent"
    publicationMergeBaseSha ready `shouldBe` Just "merge"
    publicationExpectedOldSha ready `shouldBe` Just "old"
    publicationExpiresAt ready `shouldBe` Just t3
    publicationSnapshotAt ready `shouldBe` Just t1
    approved <- rightOrFail (approveWithCommit store t2 (publicationOperationId record) 777)
    publicationOperatorUid approved `shouldBe` Just 777
    publicationApprovedAt approved `shouldBe` Just t2
    publicationSnapshotDigest approved `shouldBe` Just "aa"
    publicationPayloadDigest approved `shouldBe` Just "bb"


  it "blocks rebinding while a publication operation is active" $ withBrokerStore $ \store -> do
    seedBinding store (editableBinding taskOne attemptOne t0)
    setPublicationIntent store t0 taskOne "create_draft_pr" `shouldReturn` Right ()
    record <- rightOrFail (requestPublication store t0 taskOne attemptOne)
    let rebound = (editableBinding taskOne attemptOne t1) {bindingRepositoryId = 9002, bindingRepositoryName = "other"}
    upsertBinding store rebound `shouldReturn` Left (BrokerBindingInProgress taskOne)
    rejected <- rightOrFail (rejectPublication store t1 (publicationOperationId record) 501)
    publicationState rejected `shouldBe` PublicationRejected

  it "allows rebinding after a terminal publication and invalidates repository-bound intents" $ withBrokerStore $ \store -> do
    seedBinding store (editableBinding taskOne attemptOne t0)
    setPublicationIntent store t0 taskOne "create_draft_pr" `shouldReturn` Right ()
    record <- rightOrFail (requestPublication store t0 taskOne attemptOne)
    _ <- rightOrFail (rejectPublication store t1 (publicationOperationId record) 501)
    let rebound = (editableBinding taskOne attemptOne t1) {bindingRepositoryId = 9002, bindingRepositoryName = "other"}
    upsertBinding store rebound `shouldReturn` Right ()
    getPublicationIntent store taskOne `shouldReturn` Right Nothing

  it "blocks rebinding during active merge and update operations" $ withBrokerStore $ \store -> do
    seedBinding store (editableBinding taskOne attemptOne t0)
    let mergeBase =
          MergeOperationRecord
            { mergeOperationId = ""
            , mergeTaskId = taskOne
            , mergeAttemptId = attemptOne
            , mergeRevision = 0
            , mergeRepositoryId = 9001
            , mergePullRequestNumber = 7
            , mergePullRequestId = 700
            , mergeHeadRepositoryId = 9001
            , mergeHeadSha = T.replicate 40 "b"
            , mergeBaseRef = "main"
            , mergeBaseSha = T.replicate 40 "a"
            , mergeMethod = "squash"
            , mergePolicyDigest = T.replicate 64 "a"
            , mergePayloadDigest = ""
            , mergeState = MergeAwaitingApproval
            , mergeCommitSha = Nothing
            , mergeOperatorUid = Nothing
            , mergeRequestedAt = t0
            , mergeApprovedAt = Nothing
            , mergeRejectedAt = Nothing
            , mergeConsumedAt = Nothing
            , mergeExpiresAt = Nothing
            , mergeErrorCode = Nothing
            }
    _ <- rightOrFail (requestMergeOperation store t0 mergeBase)
    let reboundOne = (editableBinding taskOne attemptOne t1) {bindingRepositoryId = 9002, bindingRepositoryName = "other"}
    upsertBinding store reboundOne `shouldReturn` Left (BrokerBindingInProgress taskOne)
    seedBinding store (editableBinding taskTwo attemptOne t0)
    let updateBase =
          PullRequestUpdateRecord
            { pruOperationId = "update-task-2-1"
            , pruTaskId = taskTwo
            , pruAttemptId = attemptOne
            , pruRevision = 1
            , pruRepositoryId = 9001
            , pruInstallationId = 70
            , pruPullRequestNumber = 7
            , pruPullRequestId = 700
            , pruHeadRepositoryId = 9001
            , pruHeadRef = "feature"
            , pruExpectedHeadSha = T.replicate 40 "b"
            , pruBaseRef = "main"
            , pruBaseSha = T.replicate 40 "a"
            , pruSnapshotDigest = "snap-1"
            , pruTreeSha = T.replicate 40 "c"
            , pruDeltaDigest = T.replicate 64 "d"
            , pruCommitMessage = "update"
            , pruPayloadDigest = ""
            , pruPolicyDigest = T.replicate 64 "e"
            , pruState = UpdateAwaitingApproval
            , pruNewCommitSha = Nothing
            , pruOperatorUid = Nothing
            , pruRequestedAt = t0
            , pruApprovedAt = Nothing
            , pruRejectedAt = Nothing
            , pruConsumedAt = Nothing
            , pruExpiresAt = Nothing
            , pruErrorCode = Nothing
            }
        updateWithDigest = updateBase {pruPayloadDigest = pullRequestUpdateDigest updateBase}
    _ <- rightOrFail (insertPullRequestUpdate store t0 updateWithDigest)
    let reboundTwo = (editableBinding taskTwo attemptOne t1) {bindingRepositoryId = 9002, bindingRepositoryName = "other"}
    upsertBinding store reboundTwo `shouldReturn` Left (BrokerBindingInProgress taskTwo)

  it "binds publication intents to repository identity and expiry" $ withBrokerStore $ \store -> do
    seedBinding store (editableBinding taskOne attemptOne t0)
    setPublicationIntent store t0 taskOne "create_draft_pr" `shouldReturn` Right ()
    loaded <- rightOrFail (getPublicationIntent store taskOne)
    case loaded of
      Nothing -> expectationFailure "publication intent missing"
      Just intent -> do
        intentMode intent `shouldBe` "create_draft_pr"
        intentRepositoryId intent `shouldBe` 9001
        intentInstallationId intent `shouldBe` 70
        intentExpiresAt intent `shouldBe` addUTCTime (7 * 24 * 3600) t0
    let rebound = (editableBinding taskOne attemptOne t1) {bindingRepositoryId = 9002, bindingRepositoryName = "other"}
    upsertBinding store rebound `shouldReturn` Right ()
    getPublicationIntent store taskOne `shouldReturn` Right Nothing

  it "allows a fresh automatic publication after a retryable preparation failure" $ withBrokerStore $ \store -> do
    seedBinding store (editableBinding taskOne attemptOne t0)
    (first, createdFirst) <- rightOrFail (requestAutomaticPublicationWithStatusBranch store t0 taskOne attemptOne (\_ _ -> "branch"))
    createdFirst `shouldBe` True
    _ <- rightOrFail (markPublicationPreparationFailed store t1 (publicationOperationId first) (publicationPreparationGeneration first) "snapshot_failed")
    (second, createdSecond) <- rightOrFail (requestAutomaticPublicationWithStatusBranch store t1 taskOne attemptOne (\_ _ -> "branch"))
    createdSecond `shouldBe` True
    publicationOperationId second `shouldBe` "publication-task-1-2"
    (again, createdAgain) <- rightOrFail (requestAutomaticPublicationWithStatusBranch store t2 taskOne attemptOne (\_ _ -> "branch"))
    createdAgain `shouldBe` False
    publicationOperationId again `shouldBe` publicationOperationId second

  it "expires awaiting merge and update approvals and allows rejecting approved operations" $ withBrokerStore $ \store -> do
    seedBinding store (editableBinding taskOne attemptOne t0)
    let mergeBase =
          MergeOperationRecord
            { mergeOperationId = ""
            , mergeTaskId = taskOne
            , mergeAttemptId = attemptOne
            , mergeRevision = 0
            , mergeRepositoryId = 9001
            , mergePullRequestNumber = 7
            , mergePullRequestId = 700
            , mergeHeadRepositoryId = 9001
            , mergeHeadSha = T.replicate 40 "b"
            , mergeBaseRef = "main"
            , mergeBaseSha = T.replicate 40 "a"
            , mergeMethod = "squash"
            , mergePolicyDigest = T.replicate 64 "a"
            , mergePayloadDigest = ""
            , mergeState = MergeAwaitingApproval
            , mergeCommitSha = Nothing
            , mergeOperatorUid = Nothing
            , mergeRequestedAt = t0
            , mergeApprovedAt = Nothing
            , mergeRejectedAt = Nothing
            , mergeConsumedAt = Nothing
            , mergeExpiresAt = Nothing
            , mergeErrorCode = Nothing
            }
    (mergeRecord, _) <- rightOrFail (requestMergeOperation store t0 mergeBase)
    mergeExpiresAt mergeRecord `shouldBe` Just (addUTCTime 3600 t0)
    approveMergeOperation store (addUTCTime 3601 t0) (mergeOperationId mergeRecord) 501 (mergePayloadDigest mergeRecord)
      `shouldReturn` Left (BrokerApprovalExpired (mergeOperationId mergeRecord))
    expiredMerge <- rightOrFail (getMergeOperation store (mergeOperationId mergeRecord)) >>= maybe (fail "missing merge") pure
    mergeState expiredMerge `shouldBe` MergeFailed
    mergeErrorCode expiredMerge `shouldBe` Just "approval_expired"
    (secondMerge, _) <- rightOrFail (requestMergeOperation store t1 mergeBase)
    approvedMerge <- rightOrFail (approveMergeOperation store t1 (mergeOperationId secondMerge) 501 (mergePayloadDigest secondMerge))
    rejectedMerge <- rightOrFail (rejectMergeOperation store t2 (mergeOperationId approvedMerge) 501)
    mergeState rejectedMerge `shouldBe` MergeRejected

    seedBinding store (editableBinding taskTwo attemptOne t0)
    let updateBase =
          PullRequestUpdateRecord
            { pruOperationId = "update-task-2-1"
            , pruTaskId = taskTwo
            , pruAttemptId = attemptOne
            , pruRevision = 1
            , pruRepositoryId = 9001
            , pruInstallationId = 70
            , pruPullRequestNumber = 7
            , pruPullRequestId = 700
            , pruHeadRepositoryId = 9001
            , pruHeadRef = "feature"
            , pruExpectedHeadSha = T.replicate 40 "b"
            , pruBaseRef = "main"
            , pruBaseSha = T.replicate 40 "a"
            , pruSnapshotDigest = "snap-1"
            , pruTreeSha = T.replicate 40 "c"
            , pruDeltaDigest = T.replicate 64 "d"
            , pruCommitMessage = "update"
            , pruPayloadDigest = ""
            , pruPolicyDigest = T.replicate 64 "e"
            , pruState = UpdateAwaitingApproval
            , pruNewCommitSha = Nothing
            , pruOperatorUid = Nothing
            , pruRequestedAt = t0
            , pruApprovedAt = Nothing
            , pruRejectedAt = Nothing
            , pruConsumedAt = Nothing
            , pruExpiresAt = Nothing
            , pruErrorCode = Nothing
            }
        updateRecord = updateBase {pruPayloadDigest = pullRequestUpdateDigest updateBase}
    (inserted, _) <- rightOrFail (insertPullRequestUpdate store t0 updateRecord)
    pruExpiresAt inserted `shouldBe` Just (addUTCTime 3600 t0)
    reloadedInserted <- rightOrFail (getPullRequestUpdate store (pruOperationId inserted)) >>= maybe (fail "missing update") pure
    pruExpiresAt reloadedInserted `shouldBe` Just (addUTCTime 3600 t0)
    approvePullRequestUpdate store (addUTCTime 3601 t0) (pruOperationId inserted) 501 (pruPayloadDigest inserted)
      `shouldReturn` Left (BrokerApprovalExpired (pruOperationId inserted))
    expiredUpdate <- rightOrFail (getPullRequestUpdate store (pruOperationId inserted)) >>= maybe (fail "missing update") pure
    pruState expiredUpdate `shouldBe` UpdateFailed
    pruErrorCode expiredUpdate `shouldBe` Just "approval_expired"
    let secondUpdate =
          updateRecord
            { pruOperationId = "update-task-2-2"
            , pruRevision = 2
            }
        secondUpdatePrepared = secondUpdate {pruPayloadDigest = pullRequestUpdateDigest secondUpdate}
    (insertedSecond, _) <- rightOrFail (insertPullRequestUpdate store t1 secondUpdatePrepared)
    approvedUpdate <- rightOrFail (approvePullRequestUpdate store t1 (pruOperationId insertedSecond) 501 (pruPayloadDigest insertedSecond))
    rejectedUpdate <- rightOrFail (rejectPullRequestUpdate store t2 (pruOperationId approvedUpdate) 501)
    pruState rejectedUpdate `shouldBe` UpdateRejected

  it "stores policy digests during update preparation and binds them into approval digests" $ withBrokerStore $ \store -> do
    seedBinding store (editableBinding taskOne attemptOne t0)
    let policyDigest = T.replicate 64 "e"
        base =
          PullRequestUpdateRecord
            { pruOperationId = "update-task-1-1"
            , pruTaskId = taskOne
            , pruAttemptId = attemptOne
            , pruRevision = 1
            , pruRepositoryId = 9001
            , pruInstallationId = 70
            , pruPullRequestNumber = 7
            , pruPullRequestId = 700
            , pruHeadRepositoryId = 9001
            , pruHeadRef = "feature"
            , pruExpectedHeadSha = T.replicate 40 "b"
            , pruBaseRef = "main"
            , pruBaseSha = T.replicate 40 "a"
            , pruSnapshotDigest = ""
            , pruTreeSha = ""
            , pruDeltaDigest = ""
            , pruCommitMessage = "update"
            , pruPayloadDigest = ""
            , pruPolicyDigest = ""
            , pruState = UpdatePreparing
            , pruNewCommitSha = Nothing
            , pruOperatorUid = Nothing
            , pruRequestedAt = t0
            , pruApprovedAt = Nothing
            , pruRejectedAt = Nothing
            , pruConsumedAt = Nothing
            , pruExpiresAt = Nothing
            , pruErrorCode = Nothing
            }
    (insertedPreparing, _) <- rightOrFail (requestPullRequestUpdateOperation store t0 base)
    pruExpiresAt insertedPreparing `shouldBe` Nothing
    reloadedPreparing <- rightOrFail (getPullRequestUpdate store (pruOperationId insertedPreparing)) >>= maybe (fail "missing preparing update") pure
    pruExpiresAt reloadedPreparing `shouldBe` Nothing
    prepared <- rightOrFail (completePullRequestUpdatePreparation store t1 (pruOperationId insertedPreparing) "snap-1" (T.replicate 40 "c") (T.replicate 64 "d") policyDigest)
    pruExpiresAt prepared `shouldBe` Just (addUTCTime 3600 t1)
    pruPolicyDigest prepared `shouldBe` policyDigest
    pruPayloadDigest prepared `shouldBe` pullRequestUpdateDigest prepared
    pullRequestUpdateDigest (prepared {pruPolicyDigest = T.replicate 64 "f"}) `shouldNotBe` pullRequestUpdateDigest prepared
    pullRequestUpdateDigest (prepared {pruPullRequestId = 701}) `shouldNotBe` pullRequestUpdateDigest prepared
    pullRequestUpdateDigest (prepared {pruHeadRepositoryId = 9002}) `shouldNotBe` pullRequestUpdateDigest prepared
    pullRequestUpdateDigest (prepared {pruHeadRef = "other"}) `shouldNotBe` pullRequestUpdateDigest prepared
    pullRequestUpdateDigest (prepared {pruBaseRef = "release"}) `shouldNotBe` pullRequestUpdateDigest prepared
    pullRequestUpdateDigest (prepared {pruBaseSha = T.replicate 40 "9"}) `shouldNotBe` pullRequestUpdateDigest prepared
    loaded <- rightOrFail (getPullRequestUpdate store (pruOperationId base)) >>= maybe (fail "missing prepared update") pure
    pruPolicyDigest loaded `shouldBe` policyDigest
    pruExpiresAt loaded `shouldBe` Just (addUTCTime 3600 t1)

  it "binds publication approval digests to repository, branch, and base fields" $ withBrokerStore $ \store -> do
    seedBinding store (editableBinding taskOne attemptOne t0)
    record <- rightOrFail (requestPublication store t0 taskOne attemptOne)
    ready <- rightOrFail (recordPublicationSnapshot store t1 (publicationOperationId record) "aa" "bb" "base-sha" (Just "parent") (Just "merge") (Just "old") t3)
    committed <- rightOrFail (completePublicationCommit store t1 (publicationOperationId ready) (publicationPreparationGeneration ready) (T.replicate 40 "a") (T.replicate 40 "b"))
    let digest = publicationApprovalDigest committed
        withRepo = committed {publicationRepositoryId = 9002}
        withBranch = committed {publicationBranch = "other-branch"}
        withBase = committed {publicationBaseSha = Just "other-base"}
    publicationApprovalDigest withRepo `shouldNotBe` digest
    publicationApprovalDigest withBranch `shouldNotBe` digest
    publicationApprovalDigest withBase `shouldNotBe` digest
    approvePublication store t2 (publicationOperationId committed) 501 (maybe "" id (publicationSnapshotDigest committed))
      `shouldReturn` Left (BrokerInvalidApproval "approval digest mismatch")
    approved <- rightOrFail (approvePublication store t2 (publicationOperationId committed) 501 digest)
    publicationState approved `shouldBe` PublicationApproved


  it "requires every bound PR identity field and read-only capability for update binding matches" $ do
    let pullRequest =
          TaskPullRequestBinding
            { taskPullRequestNumber = 7
            , taskPullRequestId = 700
            , taskPullRequestBaseRef = "main"
            , taskPullRequestBaseSha = T.replicate 40 "a"
            , taskPullRequestHeadRepositoryId = 9001
            , taskPullRequestHeadRef = "feature"
            , taskPullRequestHeadSha = T.replicate 40 "b"
            }
        binding = (readOnlyBinding taskOne t0) {bindingPullRequest = Just pullRequest}
        record =
          PullRequestUpdateRecord
            { pruOperationId = "update-task-1-1"
            , pruTaskId = taskOne
            , pruAttemptId = attemptOne
            , pruRevision = 1
            , pruRepositoryId = 9001
            , pruInstallationId = 0
            , pruPullRequestNumber = 7
            , pruPullRequestId = 700
            , pruHeadRepositoryId = 9001
            , pruHeadRef = "feature"
            , pruExpectedHeadSha = T.replicate 40 "b"
            , pruBaseRef = "main"
            , pruBaseSha = T.replicate 40 "a"
            , pruSnapshotDigest = "snap"
            , pruTreeSha = T.replicate 40 "c"
            , pruDeltaDigest = T.replicate 64 "d"
            , pruCommitMessage = "message"
            , pruPayloadDigest = ""
            , pruPolicyDigest = T.replicate 64 "e"
            , pruState = UpdateAwaitingApproval
            , pruNewCommitSha = Nothing
            , pruOperatorUid = Nothing
            , pruRequestedAt = t0
            , pruApprovedAt = Nothing
            , pruRejectedAt = Nothing
            , pruConsumedAt = Nothing
            , pruExpiresAt = Nothing
            , pruErrorCode = Nothing
            }
    bindingMatchesUpdate record binding `shouldBe` True
    bindingMatchesUpdate record binding {bindingRepositoryId = 9002} `shouldBe` False
    bindingMatchesUpdate record binding {bindingCapability = RepositoryEditable} `shouldBe` False
    bindingMatchesUpdate record binding {bindingInstallationId = Just 70} `shouldBe` False
    bindingMatchesUpdate record binding {bindingPullRequest = Nothing} `shouldBe` False
    bindingMatchesUpdate record binding {bindingPullRequest = Just (pullRequest {taskPullRequestId = 701})} `shouldBe` False
    bindingMatchesUpdate record binding {bindingPullRequest = Just (pullRequest {taskPullRequestHeadRepositoryId = 9002})} `shouldBe` False
    bindingMatchesUpdate record binding {bindingPullRequest = Just (pullRequest {taskPullRequestHeadRef = "other"})} `shouldBe` False
    bindingMatchesUpdate record binding {bindingPullRequest = Just (pullRequest {taskPullRequestHeadSha = T.replicate 40 "9"})} `shouldBe` False
    bindingMatchesUpdate record binding {bindingPullRequest = Just (pullRequest {taskPullRequestBaseRef = "release"})} `shouldBe` False
    bindingMatchesUpdate record binding {bindingPullRequest = Just (pullRequest {taskPullRequestBaseSha = T.replicate 40 "9"})} `shouldBe` False

  it "uses deferred read transactions for reads while a writer holds the database" $ withSystemTempDirectory "home-agents-broker-read" $ \directory -> do
    let path = directory </> "broker.db"
    store <- rightOrFail (openBrokerStore path)
    writer <- SQLite.open path
    SQLite.execute_ writer "BEGIN IMMEDIATE"
    listAllPublications store `shouldReturn` Right []
    getBinding store taskOne `shouldReturn` Right Nothing
    SQLite.execute_ writer "ROLLBACK"
    SQLite.close writer
    closeBrokerStore store

  it "bounds worker transitions to approved publications without overwriting terminal states" $ withBrokerStore $ \store -> do
    seedBinding store (editableBinding taskOne attemptOne t0)
    record <- rightOrFail (requestPublication store t0 taskOne attemptOne)
    _ <- rightOrFail (recordPublicationSnapshot store t1 (publicationOperationId record) "aa" "bb" "base" Nothing Nothing Nothing t2)
    _ <- approveWithCommit store t1 (publicationOperationId record) 501
    expired <- rightOrFail (expireApprovedPublication store t3 (publicationOperationId record))
    publicationState expired `shouldBe` PublicationExpired
    publicationErrorCode expired `shouldBe` Just "approval_expired"
    again <- rightOrFail (markApprovedPublicationFailed store t3 (publicationOperationId record) "late")
    publicationState again `shouldBe` PublicationExpired

    seedBinding store (editableBinding taskTwo attemptOne t0)
    second <- rightOrFail (requestPublication store t0 taskTwo attemptOne)
    _ <- rightOrFail (recordPublicationSnapshot store t1 (publicationOperationId second) "cc" "dd" "base" Nothing Nothing Nothing t3)
    _ <- approveWithCommit store t2 (publicationOperationId second) 501
    failed <- rightOrFail (markApprovedPublicationFailed store t2 (publicationOperationId second) "policy_failed")
    publicationState failed `shouldBe` PublicationFailed
    publicationErrorCode failed `shouldBe` Just "policy_failed"

  it "fails closed on legacy approved publication approvals during schema migration" $ withSystemTempDirectory "home-agents-broker" $ \directory -> do
    let path = directory </> "broker.db"
    store <- rightOrFail (openBrokerStore path)
    seedBinding store (editableBinding taskOne attemptOne t0)
    record <- rightOrFail (requestPublication store t0 taskOne attemptOne)
    _ <- rightOrFail (recordPublicationSnapshot store t1 (publicationOperationId record) "aa" "bb" "base" Nothing Nothing Nothing t3)
    committed <- rightOrFail (completePublicationCommit store t1 (publicationOperationId record) (publicationPreparationGeneration record) (T.replicate 40 "a") (T.replicate 40 "b"))
    _ <- rightOrFail (approvePublication store t2 (publicationOperationId record) 501 (publicationApprovalDigest committed))
    closeBrokerStore store
    SQLite.withConnection path $ \connection -> do
      SQLite.execute_ connection "UPDATE broker_meta SET value = '10' WHERE key = 'schema_version'"
    reopened <- rightOrFail (openBrokerStore path)
    loaded <- rightOrFail (getPublication reopened (publicationOperationId record))
    publicationState loaded `shouldBe` PublicationFailed
    publicationErrorCode loaded `shouldBe` Just "legacy_approval_digest"
    closeBrokerStore reopened

withBrokerStore :: (BrokerStore -> IO a) -> IO a
withBrokerStore action =
  withSystemTempDirectory "home-agents-broker" $ \directory -> do
    store <- rightOrFail (openBrokerStore (directory </> "broker.db"))
    result <- action store
    closeBrokerStore store
    pure result

seedBinding :: BrokerStore -> RepositoryBinding -> IO ()
seedBinding store binding = upsertBinding store binding >>= (`shouldBe` Right ())

expectLeft :: (Show a, Show b) => IO (Either a b) -> Expectation
expectLeft action = action >>= \result -> result `shouldSatisfy` isLeft

expectRight :: (Show a, Show b) => IO (Either a b) -> Expectation
expectRight action = action >>= \result -> result `shouldSatisfy` isRight

approveWithCommit :: BrokerStore -> UTCTime -> Text -> Integer -> IO (Either BrokerStoreError PublicationRecord)
approveWithCommit store now operationId uid = do
  current <- getPublication store operationId
  case current of
    Left err -> pure (Left err)
    Right record -> do
      committed <-
        completePublicationCommit
          store
          now
          operationId
          (publicationPreparationGeneration record)
          (T.replicate 40 "a")
          (T.replicate 40 "b")
      case committed of
        Left err -> pure (Left err)
        Right readyCommit -> approvePublication store now operationId uid (publicationApprovalDigest readyCommit)

rightOrFail :: Show a => IO (Either a b) -> IO b
rightOrFail action = do
  value <- action
  case value of
    Left err -> expectationFailure (show err) >> fail "unreachable"
    Right result -> pure result

taskOne, taskTwo :: TaskId
taskOne = either (error . show) id (mkTaskId "task-1")
taskTwo = either (error . show) id (mkTaskId "task-2")

attemptOne :: AttemptId
attemptOne = either (error . show) id (mkAttemptId "attempt-1")

t0, t1, t2, t3 :: UTCTime
t0 = UTCTime (fromGregorian 2026 12 15) 0
t1 = UTCTime (fromGregorian 2026 12 15) 10
t2 = UTCTime (fromGregorian 2026 12 15) 20
t3 = UTCTime (fromGregorian 2026 12 15) 30

editableBinding :: TaskId -> AttemptId -> UTCTime -> RepositoryBinding
editableBinding tid _ now =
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
    , bindingCreatedAt = now
    , bindingUpdatedAt = now
    }

readOnlyBinding :: TaskId -> UTCTime -> RepositoryBinding
readOnlyBinding tid now =
  (editableBinding tid attemptOne now)
    { bindingInstallationId = Nothing
    , bindingCapability = RepositoryReadOnly
    }
