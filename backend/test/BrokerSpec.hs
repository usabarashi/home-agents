{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module BrokerSpec (spec) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (bracket)
import Data.Maybe (isJust)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.Aeson (Value, eitherDecodeStrict')
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (fromJSON)
import Data.Bits ((.&.))
import Data.Either (isLeft, isRight)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (addUTCTime)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import HomeAgents.GitHub
import HomeAgents.GitHub.Broker
import HomeAgents.GitHub.BrokerStore
import HomeAgents.Types (AttemptId, MergeExecutionResult (..), PullRequestMergeTarget (..), PullRequestUpdateExecutionResult (..), TaskId, TaskPullRequestBinding (..), mkAttemptId, mkTaskId)
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (getFileStatus, fileMode)
import System.Posix.User (getEffectiveUserID)
import System.Timeout (timeout)
import Test.Hspec

spec :: Spec
spec = describe "GitHub broker sockets" $ do
  it "resolves repositories and records read-only and editable capability" $ withBroker defaultActions $ \config -> do
    withRunningBroker config $ \_ -> do
      resolvedPublic <- bindingFromSuccess =<< sendRequest config (BrokerResolveRepository taskOne "https://github.com/example/public")
      fieldText resolvedPublic "capability" `shouldBe` Just "read_only"
      fieldInteger resolvedPublic "repository_id" `shouldBe` Just 9002
      fieldMaybeInteger resolvedPublic "installation_id" `shouldBe` Nothing
      readOnlyFailure <- sendRequestOrFail config (BrokerRequestPublication taskOne attemptOne)
      failureCode readOnlyFailure `shouldBe` Just "repository_not_editable"

      resolvedPrivate <- bindingFromSuccess =<< sendRequest config (BrokerResolveRepository taskTwo "https://github.com/example/private")
      fieldText resolvedPrivate "capability" `shouldBe` Just "editable"
      fieldMaybeInteger resolvedPrivate "installation_id" `shouldBe` Just 70
      publication <- publicationFromSuccess =<< sendRequest config (BrokerRequestPublication taskTwo attemptOne)
      fieldText publication "state" `shouldBe` Just "snapshot_pending"
      fieldText publication "branch" `shouldBe` Just "home-agents/task-2/1"
      fieldText publication "base_ref" `shouldBe` Just "main"
      duplicate <- publicationFromSuccess =<< sendRequest config (BrokerRequestPublication taskTwo attemptOne)
      fieldText duplicate "operation_id" `shouldBe` fieldText publication "operation_id"
      latest <- publicationFieldFromLatest =<< sendRequest config (BrokerGetLatestPublication taskTwo)
      fieldText latest "operation_id" `shouldBe` fieldText publication "operation_id"
      missingFailure <- sendRequestOrFail config (BrokerGetPublication "publication-missing-1")
      failureCode missingFailure `shouldBe` Just "publication_not_found"

  it "preserves read-only bindings when the gateway resolution becomes editable" $ do
    let baseBinding =
          RepositoryBinding
            { bindingTaskId = taskOne
            , bindingRepositoryUrl = "https://github.com/example/private"
            , bindingRepositoryId = 9001
            , bindingOwnerId = 100
            , bindingOwnerLogin = "example"
            , bindingRepositoryName = "private"
            , bindingInstallationId = Nothing
            , bindingCapability = RepositoryReadOnly
            , bindingDefaultBranch = "main"
            , bindingPullRequest = Nothing
            , bindingCreatedAt = t0
            , bindingUpdatedAt = t0
            }
        editableResolution =
          RepositoryResolution
            { resolvedRepositoryId = 9001
            , resolvedRepositoryOwnerId = 100
            , resolvedRepositoryOwnerLogin = "example"
            , resolvedRepositoryName = "private"
            , resolvedRepositoryInstallationId = Just 70
            , resolvedRepositoryCapability = RepositoryEditable
            , resolvedRepositoryDefaultBranch = "main"
            }
        readOnlyResolution =
          editableResolution
            { resolvedRepositoryInstallationId = Nothing
            , resolvedRepositoryCapability = RepositoryReadOnly
            }
        editableBinding =
          baseBinding
            { bindingInstallationId = Just 70
            , bindingCapability = RepositoryEditable
            }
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
        pullRequestBinding = baseBinding {bindingPullRequest = Just pullRequest}
    bindingMatchesResolution baseBinding editableResolution `shouldBe` True
    bindingMatchesResolution baseBinding readOnlyResolution `shouldBe` True
    bindingMatchesResolution baseBinding editableResolution {resolvedRepositoryInstallationId = Nothing} `shouldBe` False
    bindingMatchesResolution editableBinding editableResolution `shouldBe` True
    bindingMatchesResolution editableBinding editableResolution {resolvedRepositoryInstallationId = Just 71} `shouldBe` False
    bindingMatchesResolution editableBinding readOnlyResolution `shouldBe` False
    bindingMatchesResolution baseBinding editableResolution {resolvedRepositoryId = 9002} `shouldBe` False
    bindingMatchesResolution pullRequestBinding readOnlyResolution `shouldBe` True
    bindingMatchesResolution pullRequestBinding editableResolution `shouldBe` True
    bindingMatchesResolution pullRequestBinding editableResolution {resolvedRepositoryInstallationId = Nothing} `shouldBe` False
    bindingMatchesResolution pullRequestBinding readOnlyResolution {resolvedRepositoryInstallationId = Just 70} `shouldBe` False

  it "resolves a pull request as a read-only binding and rejects publication" $ do
    let pullRequest =
          TaskPullRequestBinding
            { taskPullRequestNumber = 7
            , taskPullRequestId = 700
            , taskPullRequestBaseRef = "main"
            , taskPullRequestBaseSha = "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"
            , taskPullRequestHeadRepositoryId = 9001
            , taskPullRequestHeadRef = "renovate/scala-deps"
            , taskPullRequestHeadSha = "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb"
            }
        actions =
          defaultActions
            { brokerResolvePullRequest = \_ _ number ->
                if number == 7
                  then do
                    resolved <- brokerResolveRepository defaultActions taskOne (either (error . show) id (parseRepositoryUrl "https://github.com/example/private"))
                    pure ((, pullRequest) <$> resolved)
                  else pure (Left "pull_request_not_found")
            }
    withBroker actions $ \config -> withRunningBroker config $ \_ -> do
      binding <- bindingFromSuccess =<< sendRequest config (BrokerResolvePullRequest taskOne "https://github.com/example/private" 7)
      fieldText binding "capability" `shouldBe` Just "read_only"
      fieldMaybeInteger binding "installation_id" `shouldBe` Nothing
      case binding of
        Aeson.Object bindingObject -> case KM.lookup "pull_request" bindingObject of
          Nothing -> expectationFailure "missing pull_request binding"
          Just pullValue -> case fromJSON pullValue of
            Aeson.Error err -> expectationFailure err
            Aeson.Success value -> do
              fieldInteger value "pull_request_number" `shouldBe` Just 7
              fieldText value "head_ref" `shouldBe` Just "renovate/scala-deps"
              fieldText value "head_sha" `shouldBe` Just "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb"
        _ -> expectationFailure "invalid binding value"
      publicationFailure <- sendRequestOrFail config (BrokerRequestPublication taskOne attemptOne)
      failureCode publicationFailure `shouldBe` Just "repository_not_editable"
      storedResponse <- sendRequest config (BrokerGetBinding taskOne)
      case storedResponse of
        BrokerSuccess stored -> stored `shouldBe` binding
        other -> expectationFailure ("unexpected binding response: " ++ show other)
      missing <- sendRequestOrFail config (BrokerResolvePullRequest taskOne "https://github.com/example/private" 8)
      failureCode missing `shouldBe` Just "pull_request_not_found"

  it "requests, approves, and executes a gateway pull request merge asynchronously" $ do
    let mergeSha = "cccccccccccccccccccccccccccccccccccccccc"
        policyDigest = T.replicate 64 "a"
        pullRequest =
          TaskPullRequestBinding
            { taskPullRequestNumber = 7
            , taskPullRequestId = 700
            , taskPullRequestBaseRef = "main"
            , taskPullRequestBaseSha = "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"
            , taskPullRequestHeadRepositoryId = 9001
            , taskPullRequestHeadRef = "renovate/scala-deps"
            , taskPullRequestHeadSha = "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb"
            }
        binding =
          RepositoryBinding
            { bindingTaskId = taskOne
            , bindingRepositoryUrl = "https://github.com/example/private"
            , bindingRepositoryId = 9001
            , bindingOwnerId = 100
            , bindingOwnerLogin = "example"
            , bindingRepositoryName = "private"
            , bindingInstallationId = Nothing
            , bindingCapability = RepositoryReadOnly
            , bindingDefaultBranch = "main"
            , bindingPullRequest = Just pullRequest
            , bindingCreatedAt = t0
            , bindingUpdatedAt = t0
            }
        actions =
          defaultActions
            { brokerVerifyMerge = \target ->
                pure $
                  if mergeTargetRepositoryId target == 9001
                    && mergeTargetPullRequestNumber target == 7
                    && mergeTargetHeadSha target == taskPullRequestHeadSha pullRequest
                    && mergeTargetMethod target == "squash"
                    then Right policyDigest
                    else Left "merge_pr_mismatch"
            , brokerExecuteMerge = \record -> pure (Right (MergeExecutionMerged mergeSha))
            }
    withBrokerMode GatewayPublicationMode actions $ \config -> do
      upsertBinding (brokerStore config) binding `shouldReturn` Right ()
      withRunningBroker config $ \_ -> do
        missingTask <- sendRequest config (BrokerRequestMerge taskTwo attemptOne "squash")
        failureCode missingTask `shouldBe` Just "binding_missing"
        requested <- mergeFromSuccess =<< sendRequest config (BrokerRequestMerge taskOne attemptOne "squash")
        fieldText requested "state" `shouldBe` Just "awaiting_approval"
        fieldText requested "merge_method" `shouldBe` Just "squash"
        let operationId = maybe "" id (fieldText requested "operation_id")
            digest = maybe "" id (fieldText requested "payload_digest")
        operationId `shouldBe` "merge-task-1-1"
        replay <- mergeFromSuccess =<< sendRequest config (BrokerRequestMerge taskOne attemptOne "squash")
        fieldText replay "operation_id" `shouldBe` Just operationId
        wrongApproval <- sendOperator config (OperatorApproveMerge operationId "bbbb")
        failureCode wrongApproval `shouldBe` Just "invalid_approval"
        approved <- mergeFromSuccess =<< sendOperator config (OperatorApproveMerge operationId digest)
        fieldText approved "state" `shouldBe` Just "approved"
        merged <- waitForMergeState config operationId "merged"
        fieldText merged "merge_commit_sha" `shouldBe` Just mergeSha
        stored <- getMergeOperation (brokerStore config) operationId
        case stored of
          Left err -> expectationFailure (show err)
          Right (Just record) -> do
            mergeState record `shouldBe` MergeMerged
            mergeCommitSha record `shouldBe` Just mergeSha
          Right Nothing -> expectationFailure "merge operation missing"
        listResult <- sendOperator config (OperatorListMerges taskOne)
        case listResult of
          BrokerSuccess value -> case fieldValue value "merges" of
            Just (Aeson.Array values) -> length values `shouldBe` 1
            _ -> expectationFailure "missing merges list"
          other -> expectationFailure ("unexpected list response: " ++ show other)

  it "requests, approves, and executes a gateway pull request head update asynchronously" $ do
    let newCommit = "dddddddddddddddddddddddddddddddddddddddd"
        policyDigest = T.replicate 64 "a"
        headSha = "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb"
        baseSha = "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"
        pullRequest =
          TaskPullRequestBinding
            { taskPullRequestNumber = 7
            , taskPullRequestId = 700
            , taskPullRequestBaseRef = "main"
            , taskPullRequestBaseSha = baseSha
            , taskPullRequestHeadRepositoryId = 9001
            , taskPullRequestHeadRef = "renovate/scala-deps"
            , taskPullRequestHeadSha = headSha
            }
        binding =
          RepositoryBinding
            { bindingTaskId = taskOne
            , bindingRepositoryUrl = "https://github.com/example/private"
            , bindingRepositoryId = 9001
            , bindingOwnerId = 100
            , bindingOwnerLogin = "example"
            , bindingRepositoryName = "private"
            , bindingInstallationId = Nothing
            , bindingCapability = RepositoryReadOnly
            , bindingDefaultBranch = "main"
            , bindingPullRequest = Just pullRequest
            , bindingCreatedAt = t0
            , bindingUpdatedAt = t0
            }
        actions =
          defaultActions
            { brokerPreparePullRequestUpdate = \_ record _ -> do
                pure $
                  if pruExpectedHeadSha record == headSha && pruHeadRef record == "renovate/scala-deps"
                    then Right ("snap-update-1", T.replicate 40 "c", T.replicate 64 "d", T.replicate 64 "e")
                    else Left "pull_request_mismatch"
            , brokerExecutePullRequestUpdate = \record -> do
                pure $
                  if pruTreeSha record == T.replicate 40 "c"
                    then Right (PullRequestUpdateCompleted newCommit)
                    else Left "pull_request_changed"
            }
    withBrokerMode GatewayPublicationMode actions $ \config -> do
      upsertBinding (brokerStore config) binding `shouldReturn` Right ()
      withRunningBroker config $ \_ -> do
        requested <- mergeFromSuccess =<< sendRequest config (BrokerRequestPullRequestUpdate taskOne attemptOne)
        fieldText requested "state" `shouldBe` Just "preparing"
        fieldText requested "operation_id" `shouldBe` Just "update-task-1-1"
        fieldInteger requested "pull_request_number" `shouldBe` Just 7
        let operationId = maybe "" id (fieldText requested "operation_id")
        replay <- mergeFromSuccess =<< sendRequest config (BrokerRequestPullRequestUpdate taskOne attemptOne)
        fieldText replay "operation_id" `shouldBe` Just operationId
        awaiting <- waitForUpdateState config operationId "awaiting_approval"
        fieldText awaiting "snapshot_digest" `shouldBe` Just "snap-update-1"
        fieldText awaiting "policy_digest" `shouldBe` Just (T.replicate 64 "e")
        let digest = maybe "" id (fieldText awaiting "payload_digest")
        wrongApproval <- sendOperator config (OperatorApprovePullRequestUpdate operationId "bbbb")
        failureCode wrongApproval `shouldBe` Just "invalid_approval"
        approved <- mergeFromSuccess =<< sendOperator config (OperatorApprovePullRequestUpdate operationId digest)
        fieldText approved "state" `shouldBe` Just "approved"
        completed <- waitForUpdateState config operationId "completed"
        fieldText completed "new_commit_sha" `shouldBe` Just newCommit
        stored <- getPullRequestUpdate (brokerStore config) operationId
        case stored of
          Left err -> expectationFailure (show err)
          Right (Just record) -> do
            pruState record `shouldBe` UpdateCompleted
            pruNewCommitSha record `shouldBe` Just newCommit
          Right Nothing -> expectationFailure "update operation missing"

  it "accepts update request while preparation is pending and records preparation failure" $ do
    entered <- newEmptyMVar
    release <- newEmptyMVar
    let headSha = "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb"
        baseSha = "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"
        pullRequest =
          TaskPullRequestBinding
            { taskPullRequestNumber = 7
            , taskPullRequestId = 700
            , taskPullRequestBaseRef = "main"
            , taskPullRequestBaseSha = baseSha
            , taskPullRequestHeadRepositoryId = 9001
            , taskPullRequestHeadRef = "renovate/scala-deps"
            , taskPullRequestHeadSha = headSha
            }
        binding =
          RepositoryBinding
            { bindingTaskId = taskOne
            , bindingRepositoryUrl = "https://github.com/example/private"
            , bindingRepositoryId = 9001
            , bindingOwnerId = 100
            , bindingOwnerLogin = "example"
            , bindingRepositoryName = "private"
            , bindingInstallationId = Nothing
            , bindingCapability = RepositoryReadOnly
            , bindingDefaultBranch = "main"
            , bindingPullRequest = Just pullRequest
            , bindingCreatedAt = t0
            , bindingUpdatedAt = t0
            }
        actions =
          defaultActions
            { brokerPreparePullRequestUpdate = \_ _ _ -> do
                putMVar entered ()
                takeMVar release
                pure (Left "github_unavailable")
            }
    withBrokerMode GatewayPublicationMode actions $ \config -> do
      upsertBinding (brokerStore config) binding `shouldReturn` Right ()
      withRunningBroker config $ \_ -> do
        requested <- mergeFromSuccess =<< sendRequest config (BrokerRequestPullRequestUpdate taskOne attemptOne)
        let operationId = maybe "" id (fieldText requested "operation_id")
        fieldText requested "state" `shouldBe` Just "preparing"
        fieldText requested "operation_id" `shouldBe` Just "update-task-1-1"
        timeout 5000000 (takeMVar entered) `shouldReturn` Just ()
        replay <- mergeFromSuccess =<< sendRequest config (BrokerRequestPullRequestUpdate taskOne attemptOne)
        fieldText replay "operation_id" `shouldBe` Just operationId
        approveWhilePreparing <- sendOperator config (OperatorApprovePullRequestUpdate operationId "bbbb")
        failureCode approveWhilePreparing `shouldBe` Just "update_invalid_state"
        putMVar release ()
        failed <- waitForUpdateState config operationId "preparation_failed"
        fieldText failed "error_code" `shouldBe` Just "github_unavailable"
        retry <- mergeFromSuccess =<< sendRequest config (BrokerRequestPullRequestUpdate taskOne attemptOne)
        fieldText retry "operation_id" `shouldBe` Just "update-task-1-2"
        fieldText retry "state" `shouldBe` Just "preparing"
        putMVar release ()
        _ <- waitForUpdateState config "update-task-1-2" "preparation_failed"
        pure ()

  it "times out a stuck update preparation worker and records preparation failure" $ do
    neverDone <- newEmptyMVar
    let headSha = "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb"
        baseSha = "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"
        pullRequest =
          TaskPullRequestBinding
            { taskPullRequestNumber = 7
            , taskPullRequestId = 700
            , taskPullRequestBaseRef = "main"
            , taskPullRequestBaseSha = baseSha
            , taskPullRequestHeadRepositoryId = 9001
            , taskPullRequestHeadRef = "renovate/scala-deps"
            , taskPullRequestHeadSha = headSha
            }
        binding =
          RepositoryBinding
            { bindingTaskId = taskOne
            , bindingRepositoryUrl = "https://github.com/example/private"
            , bindingRepositoryId = 9001
            , bindingOwnerId = 100
            , bindingOwnerLogin = "example"
            , bindingRepositoryName = "private"
            , bindingInstallationId = Nothing
            , bindingCapability = RepositoryReadOnly
            , bindingDefaultBranch = "main"
            , bindingPullRequest = Just pullRequest
            , bindingCreatedAt = t0
            , bindingUpdatedAt = t0
            }
        actions =
          defaultActions
            { brokerPreparePullRequestUpdate = \_ _ _ -> takeMVar neverDone
            }
    withBrokerMode GatewayPublicationMode actions $ \baseConfig -> do
      let config = baseConfig {brokerUpdatePreparationTimeoutMicros = 200000}
      upsertBinding (brokerStore config) binding `shouldReturn` Right ()
      withRunningBroker config $ \_ -> do
        requested <- mergeFromSuccess =<< sendRequest config (BrokerRequestPullRequestUpdate taskOne attemptOne)
        let operationId = maybe "" id (fieldText requested "operation_id")
        failed <- waitForUpdateState config operationId "preparation_failed"
        fieldText failed "error_code" `shouldBe` Just "preparation_timeout"

  it "requests automatic publication with discovered new files and auto-approves it without operator uid" $ withBrokerMode GatewayPublicationMode defaultActions $ \baseConfig -> do
    seedEditable baseConfig taskOne
    let config =
          baseConfig
            { brokerActions =
                (brokerActions baseConfig)
                  { brokerListNewWorkspaceFiles = \_ -> pure (Right ["new-file.txt"])
                  , brokerPreparePublication = \record -> do
                      captured <-
                        recordPublicationSnapshot
                          (brokerStore baseConfig)
                          t1
                          (publicationOperationId record)
                          "aa"
                          "bb"
                          "base"
                          (Just "parent")
                          (Just "base")
                          (Just "old")
                          t3
                      case captured of
                        Left err -> pure (Left (brokerStoreErrorText err))
                        Right _ -> do
                          committed <-
                            completePublicationCommit
                              (brokerStore baseConfig)
                              t2
                              (publicationOperationId record)
                              1
                              (T.replicate 40 "c")
                              (T.replicate 40 "d")
                          pure (either (Left . brokerStoreErrorText) (const (Right ())) committed)
                  }
            }
    seedEditable config taskOne
    intent <- handleBrokerRequest config (BrokerSetPublicationIntent taskOne "create_draft_pr")
    case intent of
      BrokerSuccess _ -> pure ()
      other -> expectationFailure ("unexpected intent response: " ++ show other)
    requested <- publicationFromSuccess =<< handleBrokerRequest config (BrokerRequestAutomaticPublication taskOne attemptOne)
    fieldText requested "state" `shouldBe` Just "snapshot_ready"
    fieldText requested "branch" `shouldBe` Just "home-agents/task-1/1"
    case fieldValue requested "inclusion_manifest" of
      Just (Aeson.Array values) -> length values `shouldBe` 1
      _ -> expectationFailure "new files were not included automatically"
    let operationId = maybe "" id (fieldText requested "operation_id")
    approved <- publicationFromSuccess =<< handleBrokerRequest config (BrokerAutoApprovePublication taskOne attemptOne operationId)
    fieldText approved "state" `shouldBe` Just "approved"
    fieldMaybeInteger approved "operator_uid" `shouldBe` Nothing
    unauthorized <- handleBrokerRequest config (BrokerAutoApprovePublication taskTwo attemptOne operationId)
    failureCode unauthorized `shouldBe` Just "task_publication_unavailable"
    let nonGateway = config {brokerMode = PublicReadOnlyMode}
    rejected <- handleBrokerRequest nonGateway (BrokerRequestAutomaticPublication taskOne attemptOne)
    failureCode rejected `shouldBe` Just "task_publication_unavailable"

  it "requires a trusted automatic publication intent and never auto-approves manual publications" $ withBrokerMode GatewayPublicationMode defaultActions $ \config -> do
    seedEditable config taskOne
    withoutIntent <- handleBrokerRequest config (BrokerRequestAutomaticPublication taskOne attemptOne)
    failureCode withoutIntent `shouldBe` Just "task_publication_unavailable"
    advanceWithoutIntent <- handleBrokerRequest config (BrokerAdvanceAutomaticPublication taskOne attemptOne)
    failureCode advanceWithoutIntent `shouldBe` Just "task_publication_unavailable"
    manual <- publicationFromSuccess =<< handleBrokerRequest config (BrokerRequestPublication taskOne attemptOne)
    let operationId = maybe "" id (fieldText manual "operation_id")
    _ <- attachSnapshot config operationId "aa" t3
    _ <- handleBrokerRequest config (BrokerSetPublicationIntent taskOne "create_draft_pr") >>= \case
      BrokerSuccess _ -> pure ()
      other -> expectationFailure ("unexpected intent response: " ++ show other)
    autoApproved <- handleBrokerRequest config (BrokerAutoApprovePublication taskOne attemptOne operationId)
    failureCode autoApproved `shouldBe` Just "invalid_approval"
    stored <- getPublication (brokerStore config) operationId
    case stored of
      Left err -> expectationFailure (show err)
      Right record -> publicationState record `shouldBe` PublicationSnapshotReady

  it "does not auto-approve a ready snapshot from a different attempt" $ withBrokerMode GatewayPublicationMode defaultActions $ \baseConfig -> do
    let attemptTwo = either (error . show) id (mkAttemptId "attempt-2")
        config =
          baseConfig
            { brokerActions =
                (brokerActions baseConfig)
                  { brokerListNewWorkspaceFiles = \_ -> pure (Right [])
                  , brokerPreparePublication = \record -> do
                      captured <-
                        recordPublicationSnapshot
                          (brokerStore baseConfig)
                          t1
                          (publicationOperationId record)
                          "aa"
                          "bb"
                          "base"
                          (Just "parent")
                          (Just "base")
                          (Just "old")
                          t3
                      case captured of
                        Left err -> pure (Left (brokerStoreErrorText err))
                        Right _ -> do
                          committed <-
                            completePublicationCommit
                              (brokerStore baseConfig)
                              t2
                              (publicationOperationId record)
                              1
                              (T.replicate 40 "c")
                              (T.replicate 40 "d")
                          pure (either (Left . brokerStoreErrorText) (const (Right ())) committed)
                  }
            }
    seedEditable config taskOne
    _ <- handleBrokerRequest config (BrokerSetPublicationIntent taskOne "create_draft_pr") >>= \case
      BrokerSuccess _ -> pure ()
      other -> expectationFailure ("unexpected intent response: " ++ show other)
    ready <- publicationFromSuccess =<< handleBrokerRequest config (BrokerRequestAutomaticPublication taskOne attemptOne)
    let operationId = maybe "" id (fieldText ready "operation_id")
    mismatch <- handleBrokerRequest config (BrokerAdvanceAutomaticPublication taskOne attemptTwo)
    failureCode mismatch `shouldBe` Just "publication_attempt_mismatch"
    directMismatch <- handleBrokerRequest config (BrokerAutoApprovePublication taskOne attemptTwo operationId)
    failureCode directMismatch `shouldBe` Just "publication_attempt_mismatch"
    stored <- getPublication (brokerStore config) operationId
    case stored of
      Left err -> expectationFailure (show err)
      Right record -> publicationState record `shouldBe` PublicationSnapshotReady

  it "converges concurrent automatic publication starts for the same task to one operation" $ withBrokerMode GatewayPublicationMode defaultActions $ \config -> do
    seedEditable config taskOne
    _ <- handleBrokerRequest config (BrokerSetPublicationIntent taskOne "create_draft_pr") >>= \case
      BrokerSuccess _ -> pure ()
      other -> expectationFailure ("unexpected intent response: " ++ show other)
    first <- newEmptyMVar
    second <- newEmptyMVar
    _ <- forkIO (handleBrokerRequest config (BrokerRequestAutomaticPublication taskOne attemptOne) >>= putMVar first)
    _ <- forkIO (handleBrokerRequest config (BrokerRequestAutomaticPublication taskOne attemptOne) >>= putMVar second)
    firstResponse <- takeMVar first
    secondResponse <- takeMVar second
    let firstOp = case firstResponse of
          BrokerSuccess value -> fieldText value "operation_id"
          _ -> Nothing
        secondOp = case secondResponse of
          BrokerSuccess value -> fieldText value "operation_id"
          _ -> Nothing
    firstOp `shouldSatisfy` isJust
    firstOp `shouldBe` secondOp
    publications <- listPublicationsForTask (brokerStore config) taskOne
    case publications of
      Left err -> expectationFailure (show err)
      Right records -> length records `shouldBe` 1

  it "allows operator inspection, digest-bound approval, and rejection only on the operator socket" $ withBroker defaultActions $ \config -> do
    withRunningBroker config $ \_ -> do
      seedEditable config taskOne
      _ <- resolveTask config taskOne
      publication <- publicationFromSuccess =<< sendRequest config (BrokerRequestPublication taskOne attemptOne)
      let operationId = maybe "" id (fieldText publication "operation_id")
      pending <- inspect config operationId
      fieldText pending "state" `shouldBe` Just "snapshot_pending"
      wrongState <- sendOperatorOrFail config (OperatorApprovePublication operationId "aa")
      failureCode wrongState `shouldBe` Just "invalid_state"
      _ <- attachSnapshot config operationId "aa" t3
      wrongDigest <- sendOperatorOrFail config (OperatorApprovePublication operationId "bb")
      failureCode wrongDigest `shouldBe` Just "approval_snapshot_mismatch"
      wrongChannel <- sendOperatorRequest (brokerRequestSocketPath config) (OperatorApprovePublication operationId "aa")
      case wrongChannel of
        Right (BrokerSuccess _) -> expectationFailure "request socket accepted operator command"
        _ -> pure ()
      stillReady <- inspect config operationId
      fieldText stillReady "state" `shouldBe` Just "snapshot_ready"
      let approvalDigest = maybe "" id (fieldText stillReady "approval_digest")
      approvalDigest `shouldNotBe` ""
      wrongBoundDigest <- sendOperatorOrFail config (OperatorApprovePublication operationId "aa")
      failureCode wrongBoundDigest `shouldBe` Just "approval_snapshot_mismatch"
      approved <- publicationFromSuccess =<< sendOperator config (OperatorApprovePublication operationId approvalDigest)
      fieldText approved "state" `shouldBe` Just "approved"
      currentUid <- fromIntegral <$> getEffectiveUserID
      fieldMaybeInteger approved "operator_uid" `shouldBe` Just currentUid
      listed <- listPublications config taskOne
      length listed `shouldBe` 1

  it "rejects a peer with the wrong UID on both sockets" $ withBroker defaultActions $ \config -> do
    currentUid <- fromIntegral <$> getEffectiveUserID
    let rejected = config {brokerRequestAllowedUid = currentUid + 1, brokerOperatorAllowedUid = currentUid + 1}
    withRunningBroker rejected $ \_ -> do
      requestResult <- timeout 5000000 (sendBrokerRequest (brokerRequestSocketPath rejected) (BrokerGetBinding taskOne))
      case requestResult of
        Nothing -> expectationFailure "request socket did not close"
        Just (Left _) -> pure ()
        Just (Right response) -> expectationFailure ("unexpected response: " ++ show response)
      operatorResult <- timeout 5000000 (sendOperatorRequest (brokerOperatorSocketPath rejected) (OperatorInspectPublication "publication-task-1-1"))
      case operatorResult of
        Nothing -> expectationFailure "operator socket did not close"
        Just (Left _) -> pure ()
        Just (Right response) -> expectationFailure ("unexpected response: " ++ show response)

  it "propagates repository revalidation failures from the broker" $ do
    let rejecting = defaultActions {brokerRevalidateRepository = \_ -> pure (Left "github_policy_error")}
    withBroker rejecting $ \config -> withRunningBroker config $ \_ -> do
      seedEditable config taskOne
      invalid <- sendRequest config (BrokerRevalidateRepository taskOne)
      failureCode invalid `shouldBe` Just "github_policy_error"
      ok <- sendRequest config (BrokerRevalidateRepository taskTwo)
      failureCode ok `shouldBe` Just "binding_missing"

  it "revalidates the stored pull request identity and resolved capability" $ do
    prRef <- newIORef (Nothing :: Maybe TaskPullRequestBinding)
    let resolution =
          RepositoryResolution
            { resolvedRepositoryId = 9001
            , resolvedRepositoryOwnerId = 100
            , resolvedRepositoryOwnerLogin = "example"
            , resolvedRepositoryName = "private"
            , resolvedRepositoryInstallationId = Just 70
            , resolvedRepositoryCapability = RepositoryEditable
            , resolvedRepositoryDefaultBranch = "main"
            }
        pullRequest =
          TaskPullRequestBinding
            { taskPullRequestNumber = 7
            , taskPullRequestId = 700
            , taskPullRequestBaseRef = "main"
            , taskPullRequestBaseSha = T.replicate 40 "a"
            , taskPullRequestHeadRepositoryId = 9001
            , taskPullRequestHeadRef = "feature"
            , taskPullRequestHeadSha = T.replicate 40 "b"
            }
        binding =
          RepositoryBinding
            { bindingTaskId = taskOne
            , bindingRepositoryUrl = "https://github.com/example/private"
            , bindingRepositoryId = 9001
            , bindingOwnerId = 100
            , bindingOwnerLogin = "example"
            , bindingRepositoryName = "private"
            , bindingInstallationId = Nothing
            , bindingCapability = RepositoryReadOnly
            , bindingDefaultBranch = "main"
            , bindingPullRequest = Just pullRequest
            , bindingCreatedAt = t0
            , bindingUpdatedAt = t0
            }
        actions =
          defaultActions
            { brokerResolvePullRequest = \_ _ _ -> do
                current <- readIORef prRef
                pure (Right (resolution, maybe pullRequest id current))
            }
    writeIORef prRef (Just pullRequest)
    withBrokerMode GatewayPublicationMode actions $ \config -> do
      upsertBinding (brokerStore config) binding `shouldReturn` Right ()
      valid <- handleBrokerRequest config (BrokerRevalidateRepository taskOne)
      failureCode valid `shouldBe` Nothing
      writeIORef prRef (Just (pullRequest {taskPullRequestHeadSha = T.replicate 40 "9"}))
      changedHead <- handleBrokerRequest config (BrokerRevalidateRepository taskOne)
      failureCode changedHead `shouldBe` Nothing
      writeIORef prRef (Just (pullRequest {taskPullRequestBaseSha = T.replicate 40 "8"}))
      changedBase <- handleBrokerRequest config (BrokerRevalidateRepository taskOne)
      failureCode changedBase `shouldBe` Nothing
      writeIORef prRef (Just (pullRequest {taskPullRequestHeadRef = "other-ref"}))
      changed <- handleBrokerRequest config (BrokerRevalidateRepository taskOne)
      failureCode changed `shouldBe` Just "repository_identity_changed"

  it "validates and applies operator inclusion manifest paths" $ do
    manifestsRef <- newIORef []
    let actions =
          defaultActions
            { brokerPreparePublication = \record -> modifyIORef' manifestsRef (++ [publicationInclusionManifest record]) >> pure (Right ()) }
    withBroker actions $ \config -> withRunningBroker config $ \_ -> do
      seedEditable config taskOne
      _ <- resolveTask config taskOne
      publication <- publicationFromSuccess =<< sendRequest config (BrokerRequestPublication taskOne attemptOne)
      let operationId = maybe "" id (fieldText publication "operation_id")
      _ <- attachSnapshot config operationId "aa" t3
      invalid <- sendOperator config (OperatorIncludePublicationFiles operationId ["../secret"])
      failureCode invalid `shouldBe` Just "invalid_request"
      invalidGit <- sendOperator config (OperatorIncludePublicationFiles operationId ["nested/.git/config"])
      failureCode invalidGit `shouldBe` Just "invalid_request"
      updated <- publicationFromSuccess =<< sendOperator config (OperatorIncludePublicationFiles operationId ["src/new.txt"])
      fieldText updated "state" `shouldBe` Just "snapshot_pending"
      readIORef manifestsRef `shouldReturn` [[], ["src/new.txt"]]

  it "returns commit_pending while commit preparation runs asynchronously" $ do
    storeRef <- newIORef Nothing
    entered <- newEmptyMVar
    release <- newEmptyMVar
    let actions =
          defaultActions
            { brokerPreparePublication = \record -> do
                Just store <- readIORef storeRef
                _ <-
                  recordPublicationSnapshot
                    store
                    t1
                    (publicationOperationId record)
                    "aa"
                    "bb"
                    "base"
                    Nothing
                    Nothing
                    Nothing
                    t3
                pure (Right ())
            , brokerPrepareCommit = \record -> do
                Just store <- readIORef storeRef
                putMVar entered ()
                takeMVar release
                result <-
                  completePublicationCommit
                    store
                    t1
                    (publicationOperationId record)
                    (publicationPreparationGeneration record)
                    (T.replicate 40 "a")
                    (T.replicate 40 "b")
                pure (either (Left . brokerStoreErrorText) (const (Right ())) result)
            }
    withBroker actions $ \config -> do
      writeIORef storeRef (Just (brokerStore config))
      withRunningBroker config $ \_ -> do
        seedEditable config taskOne
        _ <- resolveTask config taskOne
        publication <- publicationFromSuccess =<< sendRequest config (BrokerRequestPublication taskOne attemptOne)
        let operationId = maybe "" id (fieldText publication "operation_id")
        fieldText publication "state" `shouldBe` Just "commit_pending"
        timeout 5000000 (takeMVar entered) `shouldReturn` Just ()
        pending <- inspect config operationId
        fieldText pending "state" `shouldBe` Just "commit_pending"
        putMVar release ()
        waitForPublicationState config operationId "snapshot_ready"

  it "marks asynchronous commit failures as preparation failed" $ do
    storeRef <- newIORef Nothing
    let actions =
          defaultActions
            { brokerPreparePublication = \record -> do
                Just store <- readIORef storeRef
                _ <-
                  recordPublicationSnapshot
                    store
                    t1
                    (publicationOperationId record)
                    "aa"
                    "bb"
                    "base"
                    Nothing
                    Nothing
                    Nothing
                    t3
                pure (Right ())
            , brokerPrepareCommit = \_ -> pure (Left "github_unavailable")
            }
    withBroker actions $ \config -> do
      writeIORef storeRef (Just (brokerStore config))
      withRunningBroker config $ \_ -> do
        seedEditable config taskOne
        _ <- resolveTask config taskOne
        publication <- publicationFromSuccess =<< sendRequest config (BrokerRequestPublication taskOne attemptOne)
        let operationId = maybe "" id (fieldText publication "operation_id")
        fieldText publication "state" `shouldSatisfy` (\value -> value == Just "commit_pending" || value == Just "preparation_failed")
        waitForPublicationState config operationId "preparation_failed"
        loaded <- inspect config operationId
        fieldText loaded "error_code" `shouldBe` Just "github_unavailable"

  it "disables publication and omits the operator socket in public read-only mode" $ withBrokerMode PublicReadOnlyMode defaultActions $ \config -> do
    seedEditable config taskOne
    withRunningBroker config $ \_ -> do
      doesFileExist (brokerOperatorSocketPath config) `shouldReturn` False
      doesFileExist (brokerRequestSocketPath config) `shouldReturn` True
      publication <- sendRequest config (BrokerRequestPublication taskOne attemptOne)
      failureCode publication `shouldBe` Just "repository_not_editable"
      getPublicationByTask (brokerStore config) taskOne `shouldReturn` Right Nothing
      checkout <- sendRequest config (BrokerCheckoutRepository taskOne)
      failureCode checkout `shouldBe` Just "repository_not_editable"
      revalidate <- sendRequest config (BrokerRevalidateRepository taskOne)
      failureCode revalidate `shouldBe` Just "repository_identity_changed"
      operatorResult <- handleOperatorRequest config 0 (OperatorIncludePublicationFiles "publication-task-1-1" ["src/new.txt"])
      failureCode operatorResult `shouldBe` Just "publication_unavailable"

  it "creates socket files with restricted permissions and removes them on stop" $ withBroker defaultActions $ \config -> do
    running <- startOrFail config
    requestStatus <- getFileStatus (brokerRequestSocketPath config)
    operatorStatus <- getFileStatus (brokerOperatorSocketPath config)
    (fileMode requestStatus .&. 0o777) `shouldBe` 0o660
    (fileMode operatorStatus .&. 0o777) `shouldBe` 0o660
    stopGitHubBroker running
    doesFileExist (brokerRequestSocketPath config) `shouldReturn` False
    doesFileExist (brokerOperatorSocketPath config) `shouldReturn` False

  it "rejects unknown fields and malformed protocol payloads" $ do
    let request = eitherDecodeStrict' "{\"op\":\"get_binding\",\"task_id\":\"task-1\",\"extra\":true}" :: Either String BrokerRequest
    request `shouldSatisfy` isLeft
    let operatorRequest = eitherDecodeStrict' "{\"op\":\"approve_publication\",\"operation_id\":\"x\",\"snapshot_digest\":\"aa\",\"extra\":true}" :: Either String BrokerOperatorRequest
    operatorRequest `shouldSatisfy` isLeft
    let validRequest = eitherDecodeStrict' "{\"op\":\"get_binding\",\"task_id\":\"task-1\"}" :: Either String BrokerRequest
    validRequest `shouldSatisfy` isRight

  it "invalidates automatic publication intents on expiry and repository rebinding" $ withBrokerMode GatewayPublicationMode defaultActions $ \config -> do
    seedEditable config taskOne
    _ <- handleBrokerRequest config (BrokerSetPublicationIntent taskOne "create_draft_pr") >>= \case
      BrokerSuccess _ -> pure ()
      other -> expectationFailure ("unexpected intent response: " ++ show other)
    let expiredConfig = config {brokerActions = (brokerActions config) {brokerNow = pure (addUTCTime (8 * 24 * 3600) t0)}}
    expired <- handleBrokerRequest expiredConfig (BrokerRequestAutomaticPublication taskOne attemptOne)
    failureCode expired `shouldBe` Just "task_publication_unavailable"
    seedEditable config taskTwo
    _ <- handleBrokerRequest config (BrokerSetPublicationIntent taskTwo "create_draft_pr") >>= \case
      BrokerSuccess _ -> pure ()
      other -> expectationFailure ("unexpected intent response: " ++ show other)
    let rebound =
          RepositoryBinding
            { bindingTaskId = taskTwo
            , bindingRepositoryUrl = "https://github.com/example/other"
            , bindingRepositoryId = 9002
            , bindingOwnerId = 100
            , bindingOwnerLogin = "example"
            , bindingRepositoryName = "other"
            , bindingInstallationId = Just 71
            , bindingCapability = RepositoryEditable
            , bindingDefaultBranch = "main"
            , bindingPullRequest = Nothing
            , bindingCreatedAt = t0
            , bindingUpdatedAt = t0
            }
    upsertBinding (brokerStore config) rebound `shouldReturn` Right ()
    reboundFailure <- handleBrokerRequest config (BrokerRequestAutomaticPublication taskTwo attemptOne)
    failureCode reboundFailure `shouldBe` Just "task_publication_unavailable"

  it "records a failed publication result instead of retrying forever" $ do
    calls <- newIORef (0 :: Int)
    let actions =
          defaultActions
            { brokerExecutePublication = \_ -> modifyIORef' calls (+ 1) >> pure (Left "policy_failed")
            }
    withBroker actions $ \config -> withRunningBroker config $ \_ -> do
      seedEditable config taskOne
      _ <- resolveTask config taskOne
      publication <- publicationFromSuccess =<< sendRequest config (BrokerRequestPublication taskOne attemptOne)
      let operationId = maybe "" id (fieldText publication "operation_id")
      _ <- attachSnapshot config operationId "aa" t3
      ready <- inspect config operationId
      let digest = maybe "" id (fieldText ready "approval_digest")
      approved <- publicationFromSuccess =<< sendOperator config (OperatorApprovePublication operationId digest)
      fieldText approved "state" `shouldBe` Just "approved"
      waitForPublicationState config operationId "failed"
      failed <- inspect config operationId
      fieldText failed "error_code" `shouldBe` Just "policy_failed"
      threadDelay 300000
      readIORef calls `shouldReturn` 1

  it "expires an approved publication whose deadline passed before execution" $ do
    calls <- newIORef (0 :: Int)
    let actions =
          defaultActions
            { brokerExecutePublication = \_ -> modifyIORef' calls (+ 1) >> pure (Right ())
            }
    withBroker actions $ \baseConfig -> do
      seedEditable baseConfig taskOne
      record <- storeRightOrFail (requestPublication (brokerStore baseConfig) t0 taskOne attemptOne)
      let operationId = publicationOperationId record
      _ <- attachSnapshot baseConfig operationId "aa" t2
      ready <- storeRightOrFail (getPublication (brokerStore baseConfig) operationId)
      _ <- storeRightOrFail (approvePublication (brokerStore baseConfig) t1 operationId 501 (publicationApprovalDigest ready))
      let expiredConfig = baseConfig {brokerActions = (brokerActions baseConfig) {brokerNow = pure t3}}
      withRunningBroker expiredConfig $ \_ -> do
        waitForPublicationState expiredConfig operationId "expired"
        expired <- inspect expiredConfig operationId
        fieldText expired "error_code" `shouldBe` Just "approval_expired"
        threadDelay 300000
        readIORef calls `shouldReturn` 0

  it "rejects an approval after expiry" $ withBroker defaultActions $ \config -> do
    withRunningBroker config $ \_ -> do
      seedEditable config taskOne
      _ <- resolveTask config taskOne
      publication <- publicationFromSuccess =<< sendRequest config (BrokerRequestPublication taskOne attemptOne)
      let operationId = maybe "" id (fieldText publication "operation_id")
      _ <- attachSnapshot config operationId "aa" t2
      operatorUid <- fromIntegral <$> getEffectiveUserID
      loaded <- getPublication (brokerStore config) operationId
      let digest = either (const "") publicationApprovalDigest loaded
      response <- handleOperatorRequest (config {brokerActions = (brokerActions config) {brokerNow = pure t2}}) operatorUid (OperatorApprovePublication operationId digest)
      failureCode response `shouldBe` Just "approval_expired"

t0, t1, t2, t3 :: UTCTime
t0 = UTCTime (fromGregorian 2026 12 15) 0
t1 = UTCTime (fromGregorian 2026 12 15) 10
t2 = UTCTime (fromGregorian 2026 12 15) 20
t3 = UTCTime (fromGregorian 2026 12 15) 30

taskOne, taskTwo :: TaskId
taskOne = either (error . show) id (mkTaskId "task-1")
taskTwo = either (error . show) id (mkTaskId "task-2")

attemptOne :: AttemptId
attemptOne = either (error . show) id (mkAttemptId "attempt-1")

defaultActions :: BrokerActions
defaultActions =
  BrokerActions
    { brokerResolveRepository = \_ url ->
        pure $ case repositoryUrlText url of
          "https://github.com/example/private" ->
            Right
              RepositoryResolution
                { resolvedRepositoryId = 9001
                , resolvedRepositoryOwnerId = 100
                , resolvedRepositoryOwnerLogin = "example"
                , resolvedRepositoryName = "private"
                , resolvedRepositoryInstallationId = Just 70
                , resolvedRepositoryCapability = RepositoryEditable
                , resolvedRepositoryDefaultBranch = "main"
                }
          "https://github.com/example/public" ->
            Right
              RepositoryResolution
                { resolvedRepositoryId = 9002
                , resolvedRepositoryOwnerId = 100
                , resolvedRepositoryOwnerLogin = "example"
                , resolvedRepositoryName = "public"
                , resolvedRepositoryInstallationId = Nothing
                , resolvedRepositoryCapability = RepositoryReadOnly
                , resolvedRepositoryDefaultBranch = "main"
                }
          _ -> Left "repository_not_authorized"
    , brokerResolvePullRequest = \_ _ _ -> pure (Left "pull_request_unavailable")
    , brokerPullRequestCi = \_ -> pure (Left "pull_request_unavailable")
    , brokerVerifyMerge = \_ -> pure (Left "pull_request_merge_unavailable")
    , brokerExecuteMerge = \_ -> pure (Left "pull_request_merge_unavailable")
    , brokerReconcileMerge = \_ -> pure (Left "pull_request_merge_unavailable")
    , brokerPreparePullRequestUpdate = \_ _ _ -> pure (Left "pull_request_update_unavailable")
    , brokerExecutePullRequestUpdate = \_ -> pure (Left "pull_request_update_unavailable")
    , brokerReconcilePullRequestUpdate = \_ -> pure (Left "pull_request_update_unavailable")
    , brokerCheckoutRepository = \_ binding -> pure (if bindingCapability binding == RepositoryEditable then Right () else Left "checkout_failed")
    , brokerListNewWorkspaceFiles = \_ -> pure (Right [])
    , brokerPreparePublication = \_ -> pure (Right ())
    , brokerPrepareCommit = \_ -> pure (Right ())
    , brokerRevalidateRepository = \_ -> pure (Right ())
    , brokerExecutePublication = \_ -> pure (Right ())
    , brokerNow = pure t0
    }

withBroker :: BrokerActions -> (BrokerConfig -> IO a) -> IO a
withBroker = withBrokerMode GatewayPublicationMode

withBrokerMode :: BrokerMode -> BrokerActions -> (BrokerConfig -> IO a) -> IO a
withBrokerMode mode actions action =
  withSystemTempDirectory "ha-broker" $ \directory -> do
    store <- openStoreOrFail (directory </> "broker.db")
    uid <- fromIntegral <$> getEffectiveUserID
    let config =
          BrokerConfig
            { brokerStore = store
            , brokerRequestSocketPath = directory </> "request.sock"
            , brokerOperatorSocketPath = directory </> "operator.sock"
            , brokerRequestAllowedUid = uid
            , brokerOperatorAllowedUid = uid
            , brokerRequestSocketOwner = Nothing
            , brokerOperatorSocketOwner = Nothing
            , brokerRequireProtectedDirectory = False
            , brokerMaxConnections = 8
            , brokerRequestTimeoutMicros = 5000000
            , brokerUpdatePreparationTimeoutMicros = 5000000
            , brokerMaxMessageBytes = 65536
            , brokerActions = actions
            , brokerMode = mode
            }
    bracket (pure store) closeBrokerStore $ \_ -> action config

withRunningBroker :: BrokerConfig -> (RunningBroker -> IO a) -> IO a
withRunningBroker config action =
  bracket (startOrFail config) stopGitHubBroker action

startOrFail :: BrokerConfig -> IO RunningBroker
startOrFail config =
  startGitHubBroker config >>= \result ->
    case result of
      Left err -> expectationFailure err >> fail "unreachable"
      Right running -> pure running

openStoreOrFail :: FilePath -> IO BrokerStore
openStoreOrFail path =
  openBrokerStore path >>= \result ->
    case result of
      Left err -> expectationFailure (show err) >> fail "unreachable"
      Right store -> pure store

seedEditable :: BrokerConfig -> TaskId -> IO ()
seedEditable config tid = do
  let binding =
        RepositoryBinding
          { bindingTaskId = tid
          , bindingRepositoryUrl = "https://github.com/example/private"
          , bindingRepositoryId = 9001
          , bindingOwnerId = 100
          , bindingOwnerLogin = "example"
          , bindingRepositoryName = "private"
          , bindingInstallationId = Just 70
          , bindingCapability = RepositoryEditable
          , bindingDefaultBranch = "main"
          , bindingPullRequest = Nothing
          , bindingCreatedAt = t0
          , bindingUpdatedAt = t0
          }
  upsertBinding (brokerStore config) binding >>= (`shouldBe` Right ())

resolveTask :: BrokerConfig -> TaskId -> IO Value
resolveTask config tid =
  bindingFromSuccess =<< sendRequest config (BrokerResolveRepository tid "https://github.com/example/private")

attachSnapshot :: BrokerConfig -> Text -> Text -> UTCTime -> IO PublicationRecord
attachSnapshot config operationId digest expiry = do
  captured <-
    recordPublicationSnapshot
      (brokerStore config)
      t1
      operationId
      digest
      "bb"
      "base-sha"
      Nothing
      Nothing
      Nothing
      expiry >>= \result ->
      case result of
        Left err -> expectationFailure (show err) >> fail "unreachable"
        Right record -> pure record
  committed <-
    completePublicationCommit
      (brokerStore config)
      t1
      operationId
      (publicationPreparationGeneration captured)
      (T.replicate 40 "a")
      (T.replicate 40 "b")
  case committed of
    Left err -> expectationFailure (show err) >> fail "unreachable"
    Right record -> pure record

sendRequest :: BrokerConfig -> BrokerRequest -> IO BrokerResponse
sendRequest config request = sendWithTimeout (sendBrokerRequest (brokerRequestSocketPath config) request)

sendRequestOrFail :: BrokerConfig -> BrokerRequest -> IO BrokerResponse
sendRequestOrFail config request = sendWithTimeout (sendBrokerRequest (brokerRequestSocketPath config) request)

sendOperator :: BrokerConfig -> BrokerOperatorRequest -> IO BrokerResponse
sendOperator config request = sendWithTimeout (sendOperatorRequest (brokerOperatorSocketPath config) request)

sendOperatorOrFail :: BrokerConfig -> BrokerOperatorRequest -> IO BrokerResponse
sendOperatorOrFail config request = sendWithTimeout (sendOperatorRequest (brokerOperatorSocketPath config) request)

storeRightOrFail :: Show e => IO (Either e a) -> IO a
storeRightOrFail action = do
  result <- action
  case result of
    Left err -> expectationFailure (show err) >> fail "unreachable"
    Right value -> pure value

sendWithTimeout :: IO (Either String BrokerResponse) -> IO BrokerResponse
sendWithTimeout action = do
  result <- timeout 5000000 action
  case result of
    Nothing -> expectationFailure "broker request timed out" >> fail "unreachable"
    Just (Left err) -> expectationFailure err >> fail "unreachable"
    Just (Right response) -> pure response

mergeFromSuccess :: BrokerResponse -> IO Value
mergeFromSuccess response = case response of
  BrokerSuccess value -> pure value
  BrokerFailure code message -> expectationFailure ("broker error " ++ T.unpack code ++ ": " ++ T.unpack message) >> fail "unreachable"

waitForMergeState :: BrokerConfig -> Text -> Text -> IO Value
waitForMergeState config operationId expected = go (100 :: Int)
  where
    go 0 = expectationFailure "merge state did not settle" >> fail "timeout"
    go remaining = do
      response <- sendRequest config (BrokerGetMerge operationId)
      case response of
        BrokerSuccess value
          | fieldText value "state" == Just expected -> pure value
          | fieldText value "state" `elem` map Just ["failed", "outcome_unknown", "rejected"] ->
              expectationFailure ("merge ended in unexpected state: " ++ show value) >> fail "unexpected"
          | otherwise -> threadDelay 50000 >> go (remaining - 1)
        BrokerFailure _ _ -> threadDelay 50000 >> go (remaining - 1)

fieldValue :: Value -> Text -> Maybe Value
fieldValue (Aeson.Object objectValue) key = KM.lookup (Key.fromText key) objectValue
fieldValue _ _ = Nothing

waitForUpdateState :: BrokerConfig -> Text -> Text -> IO Value
waitForUpdateState config operationId expected = go (100 :: Int)
  where
    go 0 = expectationFailure "update state did not settle" >> fail "timeout"
    go remaining = do
      response <- sendRequest config (BrokerGetPullRequestUpdate operationId)
      case response of
        BrokerSuccess value
          | fieldText value "state" == Just expected -> pure value
          | fieldText value "state" `elem` map Just ["failed", "outcome_unknown", "rejected"] ->
              expectationFailure ("update ended in unexpected state: " ++ show value) >> fail "unexpected"
          | otherwise -> threadDelay 50000 >> go (remaining - 1)
        BrokerFailure _ _ -> threadDelay 50000 >> go (remaining - 1)

bindingFromSuccess :: BrokerResponse -> IO Value
bindingFromSuccess response = case response of
  BrokerSuccess (Aeson.Object objectValue) ->
    case KM.lookup "binding" objectValue of
      Just value@(Aeson.Object _) -> pure value
      _ -> expectationFailure ("missing binding result: " ++ show response) >> fail "unreachable"
  BrokerFailure code message -> expectationFailure ("broker error " ++ T.unpack code ++ ": " ++ T.unpack message) >> fail "unreachable"
  BrokerSuccess value -> pure value

publicationFromSuccess :: BrokerResponse -> IO Value
publicationFromSuccess response = case response of
  BrokerSuccess value@(Aeson.Object _) -> pure value
  BrokerFailure code message -> expectationFailure ("broker error " ++ T.unpack code ++ ": " ++ T.unpack message) >> fail "unreachable"
  BrokerSuccess value -> pure value

publicationFieldFromLatest :: BrokerResponse -> IO Value
publicationFieldFromLatest response = case response of
  BrokerSuccess (Aeson.Object objectValue) ->
    case KM.lookup "publication" objectValue of
      Just value@(Aeson.Object _) -> pure value
      _ -> expectationFailure ("missing publication result: " ++ show response) >> fail "unreachable"
  BrokerFailure code message -> expectationFailure ("broker error " ++ T.unpack code ++ ": " ++ T.unpack message) >> fail "unreachable"
  BrokerSuccess value -> pure value

inspect :: BrokerConfig -> Text -> IO Value
inspect config operationId = publicationFromSuccess =<< sendOperator config (OperatorInspectPublication operationId)

waitForPublicationState :: BrokerConfig -> Text -> Text -> IO ()
waitForPublicationState config operationId expected = go (50 :: Int)
  where
    go 0 = expectationFailure ("timed out waiting for publication state " ++ T.unpack expected) >> fail "unreachable"
    go remaining = do
      current <- inspect config operationId
      if fieldText current "state" == Just expected
        then pure ()
        else threadDelay 100000 >> go (remaining - 1)

listPublications :: BrokerConfig -> TaskId -> IO [Value]
listPublications config tid = do
  response <- sendOperator config (OperatorListPublications tid)
  case response of
    BrokerSuccess (Aeson.Object objectValue) ->
      case KM.lookup "publications" objectValue of
        Just (Aeson.Array values) -> pure (foldr (:) [] values)
        _ -> expectationFailure ("missing publication list: " ++ show response) >> fail "unreachable"
    BrokerFailure code message -> expectationFailure ("broker error " ++ T.unpack code ++ ": " ++ T.unpack message) >> fail "unreachable"
    BrokerSuccess _ -> expectationFailure ("unexpected list response: " ++ show response) >> fail "unreachable"

failureCode :: BrokerResponse -> Maybe Text
failureCode response = case response of
  BrokerFailure code _ -> Just code
  BrokerSuccess _ -> Nothing

fieldText :: Value -> Text -> Maybe Text
fieldText (Aeson.Object objectValue) key = case KM.lookup (Key.fromText key) objectValue of
  Just (Aeson.String value) -> Just value
  _ -> Nothing
fieldText _ _ = Nothing

fieldInteger :: Value -> Text -> Maybe Integer
fieldInteger (Aeson.Object objectValue) key = case KM.lookup (Key.fromText key) objectValue of
  Just (Aeson.Number value) -> Just (round value)
  _ -> Nothing
fieldInteger _ _ = Nothing

fieldMaybeInteger :: Value -> Text -> Maybe Integer
fieldMaybeInteger = fieldInteger
