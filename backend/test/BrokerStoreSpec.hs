{-# LANGUAGE OverloadedStrings #-}

module BrokerStoreSpec (spec) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Data.Either (isLeft, isRight)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import InnerLoop.GitHub (RepositoryCapability (..))
import InnerLoop.GitHub.BrokerStore
import InnerLoop.Types (AttemptId, TaskId, mkAttemptId, mkTaskId)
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

  it "creates one active request per task and increments revisions after terminal rejection" $ withBrokerStore $ \store -> do
    seedBinding store (editableBinding taskOne attemptOne t0)
    first <- requestPublication store t0 taskOne attemptOne
    case first of
      Left err -> expectationFailure (show err)
      Right record -> do
        publicationOperationId record `shouldBe` "publication-task-1-1"
        publicationRevision record `shouldBe` 1
        publicationBranch record `shouldBe` "inner-loop/task-1"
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

  it "persists state across broker restarts" $ withSystemTempDirectory "inner-loop-broker" $ \directory -> do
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
    approvePublication store t1 (publicationOperationId record) 501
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

withBrokerStore :: (BrokerStore -> IO a) -> IO a
withBrokerStore action =
  withSystemTempDirectory "inner-loop-broker" $ \directory -> do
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
        Right readyCommit -> approvePublication store now operationId uid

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
    , bindingCreatedAt = now
    , bindingUpdatedAt = now
    }

readOnlyBinding :: TaskId -> UTCTime -> RepositoryBinding
readOnlyBinding tid now =
  (editableBinding tid attemptOne now)
    { bindingInstallationId = Nothing
    , bindingCapability = RepositoryReadOnly
    }
