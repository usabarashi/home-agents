{-# LANGUAGE OverloadedStrings #-}

module GitHubGatewaySpec (spec) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (bracket)
import qualified Data.ByteString.Char8 as BS8
import Control.Monad (forM_, void)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import HomeAgents.GitHub
import HomeAgents.GitHub.BrokerStore (PullRequestUpdateRecord (..), RepositoryBinding (..), UpdateState (..), closeBrokerStore, openBrokerStore, upsertBinding)
import HomeAgents.GitHub.GatewayPullRequestUpdate (executePullRequestUpdate)
import HomeAgents.GitHub.Sha256 (sha256Hex)
import HomeAgents.GitHub.Snapshot (BaseFile (..), snapshotManifestDigest)
import HomeAgents.GitHub.WorkspaceState (BaseManifest (..), saveBaseManifest)
import HomeAgents.GitHub.Gateway
import HomeAgents.Types (MergeExecutionResult (..), MergeReconciliationResult (..), PullRequestCheckRun (..), PullRequestCiEvidence (..), PullRequestCommitStatus (..), PullRequestMergeTarget (..), PullRequestUpdateExecutionResult (..), PullRequestUpdateReconciliationResult (..), PullRequestUpdateTarget (..), TaskPullRequestBinding (..), mkAttemptId, mkTaskId, taskIdText)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, removePathForcibly)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (setFileCreationMask, setFileMode, setOwnerAndGroup)
import System.Posix.Types (FileMode)
import System.Posix.User (getEffectiveUserID)
import System.Timeout (timeout)
import Test.Hspec

spec :: Spec
spec = describe "external GitHub credential gateway consumer" $ do
  it "accepts an HTTPS gateway configuration and rejects unsafe or incomplete settings" $ withGatewayFixture $ \fixture -> do
    validateGitHubGatewayConfig (fixtureConfig fixture) `shouldReturn` Right ()
    let bad base = validateGitHubGatewayConfig ((fixtureConfig fixture) {gatewayBaseUrl = base})
    mapM_
      (\base -> bad base >>= (`shouldSatisfy` isLeftText))
      [ "http://127.0.0.1:18443"
      , "https://user@127.0.0.1:18443"
      , "https://127.0.0.1:18443/"
      , "https://127.0.0.1:18443/path"
      , "https://127.0.0.1:18443?query"
      , "https://127.0.0.1:18443#fragment"
      , "https://127.0.0.1:0"
      , "https://127.0.0.1:65536"
      ]
    validateGitHubGatewayConfig ((fixtureConfig fixture) {gatewayCaFile = "relative.pem"}) >>= (`shouldSatisfy` isLeftText)

  it "requires absolute gateway executable paths" $ withGatewayFixture $ \fixture -> do
    let config = fixtureConfig fixture
    validateGitHubGatewayConfig (config {gatewayCurlPath = "curl"}) >>= (`shouldSatisfy` isLeftText)
    validateGitHubGatewayConfig (config {gatewayGitPath = "bin/git"}) >>= (`shouldSatisfy` isLeftText)
    validateGitHubGatewayConfig (config {gatewayCurlPath = ""}) >>= (`shouldSatisfy` isLeftText)
    validateGitHubGatewayConfig (config {gatewayGitPath = "/bin/git\n"}) >>= (`shouldSatisfy` isLeftText)
    validateGitHubGatewayConfig (config {gatewayCurlPath = "/usr/bin/curl", gatewayGitPath = "/usr/bin/git"}) `shouldReturn` Right ()

  it "rejects missing, non-regular, or loosely permissioned gateway credential files" $ withGatewayFixture $ \fixture -> do
    let config = fixtureConfig fixture
        keyPath = gatewayClientKeyFile config
        certificatePath = gatewayClientCertificateFile config
        caPath = gatewayCaFile config
        keyConfig path = config {gatewayClientKeyFile = path}
    validateGitHubGatewayConfig config `shouldReturn` Right ()
    validateGitHubGatewayConfig (keyConfig (fixtureDirectory fixture </> "missing.key"))
      >>= (`shouldSatisfy` leftTextContains "gateway client key file does not exist")
    setFileMode keyPath 0o644
    validateGitHubGatewayConfig config
      >>= (`shouldSatisfy` leftTextContains "gateway client key file must not allow group or other access")
    setFileMode keyPath 0o640
    validateGitHubGatewayConfig config
      >>= (`shouldSatisfy` leftTextContains "gateway client key file must not allow group or other access")
    setFileMode keyPath 0o600
    validateGitHubGatewayConfig config `shouldReturn` Right ()
    validateGitHubGatewayConfig (keyConfig (fixtureDirectory fixture </> "fixtures"))
      >>= (`shouldSatisfy` leftTextContains "gateway client key file must be a regular file")
    validateGitHubGatewayConfig (config {gatewayClientCertificateFile = fixtureDirectory fixture </> "missing.crt"})
      >>= (`shouldSatisfy` leftTextContains "gateway client certificate file does not exist")
    validateGitHubGatewayConfig (config {gatewayCaFile = fixtureDirectory fixture </> "fixtures"})
      >>= (`shouldSatisfy` leftTextContains "gateway CA file must be a regular file")
    setFileMode certificatePath 0o666
    validateGitHubGatewayConfig config
      >>= (`shouldSatisfy` leftTextContains "gateway client certificate file must not be group or world writable")
    setFileMode certificatePath 0o644
    setFileMode caPath 0o664
    validateGitHubGatewayConfig config
      >>= (`shouldSatisfy` leftTextContains "gateway CA file must not be group or world writable")
    setFileMode caPath 0o644
    validateGitHubGatewayConfig config `shouldReturn` Right ()

  it "rejects a writable gateway key parent directory unless it is sticky" $ withGatewayFixture $ \fixture -> do
    let config = fixtureConfig fixture
        keyDirectory = fixtureDirectory fixture </> "key-directory"
        keyPath = keyDirectory </> "client.key"
    createDirectoryIfMissing True keyDirectory
    writeFile keyPath "dummy\n"
    setFileMode keyPath 0o600
    setFileMode keyDirectory 0o777
    validateGitHubGatewayConfig (config {gatewayClientKeyFile = keyPath})
      >>= (`shouldSatisfy` leftTextContains "parent directory must not be group or world writable")
    setFileMode keyDirectory 0o1777
    validateGitHubGatewayConfig (config {gatewayClientKeyFile = keyPath}) `shouldReturn` Right ()
    setFileMode keyDirectory 0o700

  it "validates gateway key file ownership against the effective uid and root" $ do
    validateKeyFileOwner 1000 1000 `shouldBe` Right ()
    validateKeyFileOwner 0 1000 `shouldBe` Right ()
    validateKeyFileOwner 12345 1000
      `shouldSatisfy` leftTextContains "gateway client key file must be owned by the effective user or root"

  it "rejects a gateway key owned by a different user when ownership can be changed" $ withGatewayFixture $ \fixture -> do
    effectiveUid <- getEffectiveUserID
    if effectiveUid /= 0
      then pendingWith "requires root to change key ownership"
      else do
        let config = fixtureConfig fixture
            keyPath = gatewayClientKeyFile config
        setOwnerAndGroup keyPath 12345 0
        validateGitHubGatewayConfig config
          >>= (`shouldSatisfy` leftTextContains "gateway client key file must be owned by the effective user or root")
        setOwnerAndGroup keyPath 0 0
        validateGitHubGatewayConfig config `shouldReturn` Right ()

  it "resolves a read-only repository through mTLS curl without redirects or client credentials" $ withGatewayFixture $ \fixture -> do
    writeResponse fixture 200 resolutionBody
    resolution <- resolveFixture fixture "https://github.com/ExampleOrg/Project"
    case resolution of
      Left err -> expectationFailure (T.unpack err)
      Right value -> do
        resolvedRepositoryId value `shouldBe` 9001
        resolvedRepositoryOwnerId value `shouldBe` 100
        resolvedRepositoryOwnerLogin value `shouldBe` "ExampleOrg"
        resolvedRepositoryName value `shouldBe` "Project"
        resolvedRepositoryInstallationId value `shouldBe` Nothing
        resolvedRepositoryCapability value `shouldBe` RepositoryReadOnly
        resolvedRepositoryDefaultBranch value `shouldBe` "main"
    args <- lines <$> readFile (fixtureDirectory fixture </> "curl-args.log")
    args `shouldContain` ["--proto", "=https"]
    args `shouldContain` ["--max-redirs", "0"]
    args `shouldContain` ["--cert", fixtureDirectory fixture </> "client.crt"]
    args `shouldContain` ["--key", fixtureDirectory fixture </> "client.key"]
    args `shouldContain` ["--cacert", fixtureDirectory fixture </> "ca.pem"]
    args `shouldContain` ["--url", "https://127.0.0.1:18443/v1/repositories/resolve"]
    args `shouldNotContain` ["--location"]
    args `shouldNotContain` ["-L"]
    body <- readFile (fixtureDirectory fixture </> "curl-stdin.log")
    body `shouldBe` "{\"repository_url\":\"https://github.com/ExampleOrg/Project\"}"
    body `shouldNotContain` "ghs_"

  it "trusts the gateway publication decision without a local repository allowlist" $ withGatewayFixture $ \fixture -> do
    let publicationBody =
          replaceFirst
            "\"actions\":[\"read\"]}"
            "\"actions\":[\"read\",\"create_draft_pr\"],\"publication\":{\"app_id\":7,\"installation_id\":9,\"policy_mode\":\"gateway-enforced-create-only\"}}"
            resolutionBody
    writeResponse fixture 200 publicationBody
    resolution <- gatewayResolveRepositoryWithPublication (fixtureConfig fixture) (requestedRepository "https://github.com/ExampleOrg/Project")
    case resolution of
      Left err -> expectationFailure (T.unpack err)
      Right value -> do
        resolvedRepositoryCapability value `shouldBe` RepositoryEditable
        resolvedRepositoryInstallationId value `shouldBe` Just 9
    writeResponse fixture 200 resolutionBody
    readOnly <- gatewayResolveRepositoryWithPublication (fixtureConfig fixture) (requestedRepository "https://github.com/ExampleOrg/Project")
    case readOnly of
      Left err -> expectationFailure (T.unpack err)
      Right value -> do
        resolvedRepositoryCapability value `shouldBe` RepositoryReadOnly
        resolvedRepositoryInstallationId value `shouldBe` Nothing
    let contradictoryBody =
          replaceFirst
            "\"actions\":[\"read\"]}"
            "\"actions\":[\"read\"],\"publication\":{\"app_id\":7,\"installation_id\":9,\"policy_mode\":\"gateway-enforced-create-only\"}}"
            resolutionBody
    writeResponse fixture 200 contradictoryBody
    gatewayResolveRepositoryWithPublication (fixtureConfig fixture) (requestedRepository "https://github.com/ExampleOrg/Project")
      `shouldReturn` Left "github_invalid_response"

  it "rejects gateway contract violations and does not expose extra response fields" $ withGatewayFixture $ \fixture -> do
    writeResponse fixture 200 resolutionBody
    resolution <- resolveFixture fixture "https://github.com/OtherOrg/Project"
    resolution `shouldBe` Left "github_repository_denied"
    writeResponse fixture 200 (replaceFirst "\"installation_id\":null" "\"installation_id\":42" resolutionBody)
    resolveFixture fixture "https://github.com/ExampleOrg/Project" `shouldReturn` Left "github_invalid_response"
    writeResponse fixture 200 (replaceFirst "\"capability\":\"read_only\"" "\"capability\":\"editable\"" resolutionBody)
    resolveFixture fixture "https://github.com/ExampleOrg/Project" `shouldReturn` Left "github_invalid_response"
    writeResponse fixture 200 (addJsonField "token" "ghs_secret" resolutionBody)
    leaked <- resolveFixture fixture "https://github.com/ExampleOrg/Project"
    case leaked of
      Left err -> expectationFailure (T.unpack err)
      Right value -> do
        resolvedRepositoryId value `shouldBe` 9001
        show value `shouldNotContain` "ghs_secret"

  it "fails closed on denial, upstream availability, transport failure, and invalid responses" $ withGatewayFixture $ \fixture -> do
    writeResponse fixture 403 "{\"token\":\"ghs_secret\"}"
    resolveFixture fixture "https://github.com/ExampleOrg/Project" `shouldReturn` Left "github_repository_denied"
    writeResponse fixture 404 "{}"
    resolveFixture fixture "https://github.com/ExampleOrg/Project" `shouldReturn` Left "github_repository_denied"
    writeResponse fixture 503 "{\"token\":\"ghs_secret\"}"
    resolveFixture fixture "https://github.com/ExampleOrg/Project" `shouldReturn` Left "github_unavailable"
    writeResponse fixture 200 "not-json"
    resolveFixture fixture "https://github.com/ExampleOrg/Project" `shouldReturn` Left "github_invalid_response"
    setFakeCurlFailure fixture
    resolveFixture fixture "https://github.com/ExampleOrg/Project" `shouldReturn` Left "github_unavailable"
    removePathForcibly (fixtureDirectory fixture </> "curl-args.log")
    invalidConfigResult <- gatewayResolveRepository ((fixtureConfig fixture) {gatewayBaseUrl = "http://127.0.0.1:18443"}) (requestedRepository "https://github.com/ExampleOrg/Project")
    invalidConfigResult `shouldBe` Left "github_unavailable"
    doesFileExist (fixtureDirectory fixture </> "curl-args.log") `shouldReturn` False

  it "inspects an allowlisted pull request through the gateway and rejects identity mismatches" $ withGatewayFixture $ \fixture -> do
    let baseSha = "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa" :: T.Text
        headSha = "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb" :: T.Text
        pullBody =
          "{\"repository_id\":9001,\"pull_request_number\":7,\"pull_request_id\":700,\"state\":\"open\",\"merged\":false,\"draft\":true,"
            <> "\"base_ref\":\"main\",\"base_sha\":\"" <> T.unpack baseSha <> "\",\"head_repository_id\":9001,"
            <> "\"head_ref\":\"renovate/scala-deps\",\"head_sha\":\"" <> T.unpack headSha <> "\",\"mergeable\":true,\"mergeable_state\":\"clean\"}"
    writeResponse fixture 200 pullBody
    inspected <- gatewayInspectPullRequest (fixtureConfig fixture) (requestedRepository "https://github.com/ExampleOrg/Project") 9001 7
    inspected
      `shouldBe` Right
        TaskPullRequestBinding
          { taskPullRequestNumber = 7
          , taskPullRequestId = 700
          , taskPullRequestBaseRef = "main"
          , taskPullRequestBaseSha = baseSha
          , taskPullRequestHeadRepositoryId = 9001
          , taskPullRequestHeadRef = "renovate/scala-deps"
          , taskPullRequestHeadSha = headSha
          }
    args <- lines <$> readFile (fixtureDirectory fixture </> "curl-args.log")
    args `shouldContain` ["--url", "https://127.0.0.1:18443/v1/pull-requests/inspect"]
    body <- readFile (fixtureDirectory fixture </> "curl-stdin.log")
    body `shouldBe` "{\"pull_request_number\":7,\"repository_url\":\"https://github.com/ExampleOrg/Project\"}"
    body `shouldNotContain` "ghs_"
    gatewayInspectPullRequest (fixtureConfig fixture) (requestedRepository "https://github.com/ExampleOrg/Project") 9002 7 `shouldReturn` Left "github_invalid_response"
    gatewayInspectPullRequest (fixtureConfig fixture) (requestedRepository "https://github.com/ExampleOrg/Project") 9001 8 `shouldReturn` Left "github_invalid_response"
    writeResponse fixture 200 (replaceFirst "\"head_repository_id\":9001" "\"head_repository_id\":9999" pullBody)
    gatewayInspectPullRequest (fixtureConfig fixture) (requestedRepository "https://github.com/ExampleOrg/Project") 9001 7 `shouldReturn` Left "github_invalid_response"
    writeResponse fixture 200 (replaceFirst (T.unpack headSha) "not-a-sha" pullBody)
    gatewayInspectPullRequest (fixtureConfig fixture) (requestedRepository "https://github.com/ExampleOrg/Project") 9001 7 `shouldReturn` Left "github_invalid_response"
    writeResponse fixture 200 (replaceFirst "\"state\":\"open\"" "\"state\":\"closed\"" pullBody)
    gatewayInspectPullRequest (fixtureConfig fixture) (requestedRepository "https://github.com/ExampleOrg/Project") 9001 7 `shouldReturn` Left "github_invalid_response"
    writeResponse fixture 200 (replaceFirst "\"merged\":false" "\"merged\":true" pullBody)
    gatewayInspectPullRequest (fixtureConfig fixture) (requestedRepository "https://github.com/ExampleOrg/Project") 9001 7 `shouldReturn` Left "github_invalid_response"
    forM_ [(404, "pull_request_not_found"), (403, "pull_request_denied"), (503, "github_unavailable")] $ \(status, expected) -> do
      writeResponse fixture status "{\"token\":\"ghs_secret\"}"
      gatewayInspectPullRequest (fixtureConfig fixture) (requestedRepository "https://github.com/ExampleOrg/Project") 9001 7 `shouldReturn` Left expected
    gatewayInspectPullRequest (fixtureConfig fixture) (requestedRepository "https://github.com/ExampleOrg/Project") 9001 0 `shouldReturn` Left "invalid_pull_request"

  it "clones a fixed pull request head through the gateway ref and cleans up on mismatch" $ withGatewayFixture $ \fixture -> do
    let checkoutRoot = fixtureDirectory fixture </> "pr-workspace"
        taskId = either (error . show) id (mkTaskId "task-pr-clone")
        taskTwo = either (error . show) id (mkTaskId "task-pr-middle")
        headSha = "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb" :: T.Text
    createDirectoryIfMissing True checkoutRoot
    writeFile (fixtureDirectory fixture </> "git-revparse-sha") (T.unpack headSha <> "\n")
    result <- gatewayClonePullRequest (fixtureConfig fixture) checkoutRoot taskId (requestedRepository "https://github.com/ExampleOrg/Project") 7 headSha
    result `shouldBe` Right ()
    calls <- lines <$> readFile (fixtureDirectory fixture </> "git-calls.log")
    any (" init --quiet " `isInfixOf`) calls `shouldBe` True
    any (" fetch --quiet --depth=1 --no-tags -- https://127.0.0.1:18443/git/ExampleOrg/Project.git refs/pull/7/head" `isInfixOf`) calls `shouldBe` True
    any ((" checkout --quiet --detach " <> T.unpack headSha) `isInfixOf`) calls `shouldBe` True
    doesDirectoryExist (checkoutRoot </> T.unpack (taskIdText taskId)) `shouldReturn` True
    writeFile (fixtureDirectory fixture </> "git-revparse-sha") ("cccccccccccccccccccccccccccccccccccccccc\n")
    mismatch <- gatewayClonePullRequest (fixtureConfig fixture) checkoutRoot taskTwo (requestedRepository "https://github.com/ExampleOrg/Project") 7 headSha
    mismatch `shouldBe` Left "pull_request_changed"
    doesDirectoryExist (checkoutRoot </> T.unpack (taskIdText taskTwo)) `shouldReturn` False
    invalid <- gatewayClonePullRequest (fixtureConfig fixture) checkoutRoot taskTwo (requestedRepository "https://github.com/ExampleOrg/Project") 0 headSha
    invalid `shouldBe` Left "invalid_pull_request"

  it "retrieves complete pull request CI evidence and fails closed on malformed evidence" $ withGatewayFixture $ \fixture -> do
    let headSha = "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb" :: T.Text
        baseSha = "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa" :: T.Text
        pullBody =
          "{\"repository_id\":9001,\"pull_request_number\":7,\"pull_request_id\":700,\"state\":\"open\",\"merged\":false,\"draft\":false,"
            <> "\"base_ref\":\"main\",\"base_sha\":\"" <> T.unpack baseSha <> "\",\"head_repository_id\":9001,"
            <> "\"head_ref\":\"renovate/scala-deps\",\"head_sha\":\"" <> T.unpack headSha <> "\",\"mergeable\":true,\"mergeable_state\":\"clean\"}"
        evidenceBody =
          "{\"repository_id\":9001,\"pull_request_number\":7,\"head_sha\":\"" <> T.unpack headSha <> "\",\"complete\":true,\"state\":\"success\",\"reason\":null,"
            <> "\"check_runs\":[{\"id\":11,\"name\":\"build\",\"status\":\"completed\",\"conclusion\":\"success\",\"head_sha\":\"" <> T.unpack headSha <> "\",\"app_id\":15368,\"app_slug\":\"github-actions\"}],"
            <> "\"statuses\":[{\"context\":\"legacy\",\"state\":\"success\",\"head_sha\":\"" <> T.unpack headSha <> "\",\"creator_id\":1,\"creator_login\":\"bot\"}]}"
    writeResponse fixture 200 evidenceBody
    retrieved <- gatewayPullRequestCi (fixtureConfig fixture) (requestedRepository "https://github.com/ExampleOrg/Project") 9001 7 headSha
    case retrieved of
      Left err -> expectationFailure (T.unpack err)
      Right evidence -> do
        ciComplete evidence `shouldBe` True
        ciState evidence `shouldBe` "success"
        length (ciCheckRuns evidence) `shouldBe` 1
        pullRequestCheckRunAppId (head (ciCheckRuns evidence)) `shouldBe` Just 15368
        pullRequestStatusContext (head (ciStatuses evidence)) `shouldBe` "legacy"
    args <- lines <$> readFile (fixtureDirectory fixture </> "curl-args.log")
    args `shouldContain` ["--url", "https://127.0.0.1:18443/v1/pull-requests/ci"]
    body <- readFile (fixtureDirectory fixture </> "curl-stdin.log")
    body `shouldContain` "\"head_sha\""
    writeResponse fixture 200 (replaceFirst (T.unpack headSha) (T.unpack baseSha) evidenceBody)
    gatewayPullRequestCi (fixtureConfig fixture) (requestedRepository "https://github.com/ExampleOrg/Project") 9001 7 headSha `shouldReturn` Left "github_invalid_response"
    writeResponse fixture 200 (replaceFirst "\"state\":\"success\"" "\"state\":\"bogus\"" evidenceBody)
    gatewayPullRequestCi (fixtureConfig fixture) (requestedRepository "https://github.com/ExampleOrg/Project") 9001 7 headSha `shouldReturn` Left "github_invalid_response"
    writeResponse fixture 200 (replaceFirst "\"complete\":true" "\"complete\":false" evidenceBody)
    gatewayPullRequestCi (fixtureConfig fixture) (requestedRepository "https://github.com/ExampleOrg/Project") 9001 7 headSha `shouldReturn` Left "github_invalid_response"
    writeResponse fixture 409 "{\"error\":{\"code\":\"pull_request_changed\"}}"
    gatewayPullRequestCi (fixtureConfig fixture) (requestedRepository "https://github.com/ExampleOrg/Project") 9001 7 headSha `shouldReturn` Left "pull_request_changed"
    writeResponse fixture 403 "{\"token\":\"ghs_secret\"}"
    gatewayPullRequestCi (fixtureConfig fixture) (requestedRepository "https://github.com/ExampleOrg/Project") 9001 7 headSha `shouldReturn` Left "pull_request_denied"

  it "verifies and executes pull request merges with fail-closed outcome classification" $ withGatewayFixture $ \fixture -> do
    let policyDigest = T.replicate 64 "a"
        mergeSha = T.replicate 40 "c"
        target =
          PullRequestMergeTarget
            { mergeTargetRepositoryId = 9001
            , mergeTargetPullRequestNumber = 7
            , mergeTargetPullRequestId = 700
            , mergeTargetHeadRepositoryId = 9001
            , mergeTargetHeadSha = T.replicate 40 "b"
            , mergeTargetBaseRef = "main"
            , mergeTargetBaseSha = T.replicate 40 "a"
            , mergeTargetMethod = "squash"
            }
    writeResponse fixture 200 ("{\"ok\":true,\"policy_digest\":\"" <> T.unpack policyDigest <> "\"}")
    verified <- gatewayVerifyPullRequestMerge (fixtureConfig fixture) target
    verified `shouldBe` Right policyDigest
    args <- lines <$> readFile (fixtureDirectory fixture </> "curl-args.log")
    args `shouldContain` ["--url", "https://127.0.0.1:18443/v1/pull-request-merges/verify"]
    body <- readFile (fixtureDirectory fixture </> "curl-stdin.log")
    body `shouldContain` "\"merge_method\":\"squash\""
    body `shouldContain` "\"pull_request_id\":700"

    writeResponse fixture 200 ("{\"ok\":true,\"merged\":true,\"merge_commit_sha\":\"" <> T.unpack mergeSha <> "\",\"state\":\"merged\"}")
    executed <- gatewayExecutePullRequestMerge (fixtureConfig fixture) "merge-task-1-1" policyDigest target
    executed `shouldBe` Right (MergeExecutionMerged mergeSha)
    args <- lines <$> readFile (fixtureDirectory fixture </> "curl-args.log")
    args `shouldContain` ["--url", "https://127.0.0.1:18443/v1/pull-request-merges/execute"]
    body <- readFile (fixtureDirectory fixture </> "curl-stdin.log")
    body `shouldContain` "\"operation_id\":\"merge-task-1-1\""
    body `shouldContain` "\"policy_digest\""
    body `shouldNotContain` "ghs_"

    writeResponse fixture 409 "{\"error\":{\"code\":\"merge_outcome_unknown\"}}"
    gatewayExecutePullRequestMerge (fixtureConfig fixture) "merge-task-1-1" policyDigest target `shouldReturn` Right MergeExecutionOutcomeUnknown
    writeResponse fixture 409 "{\"error\":{\"code\":\"merge_ci_failed\"}}"
    gatewayExecutePullRequestMerge (fixtureConfig fixture) "merge-task-1-1" policyDigest target `shouldReturn` Left "merge_ci_failed"
    writeResponse fixture 500 "{}"
    gatewayExecutePullRequestMerge (fixtureConfig fixture) "merge-task-1-1" policyDigest target `shouldReturn` Right MergeExecutionOutcomeUnknown
    setFakeCurlFailure fixture
    gatewayExecutePullRequestMerge (fixtureConfig fixture) "merge-task-1-1" policyDigest target `shouldReturn` Right MergeExecutionOutcomeUnknown
    gatewayVerifyPullRequestMerge (fixtureConfig fixture) target `shouldReturn` Left "github_unavailable"
    removePathForcibly (fixtureDirectory fixture </> "curl-fail")
    writeResponse fixture 409 "{\"error\":{\"code\":\"merge_ci_failed\"}}"
    gatewayVerifyPullRequestMerge (fixtureConfig fixture) target `shouldReturn` Left "merge_ci_failed"
    writeResponse fixture 200 "{\"ok\":true,\"policy_digest\":\"short\"}"
    gatewayVerifyPullRequestMerge (fixtureConfig fixture) target `shouldReturn` Left "github_invalid_response"

  it "rejects a prepared delta mismatch and manifest or binding rebinding before calling the gateway" $ withGatewayFixture $ \fixture -> do
    let stateRoot = fixtureDirectory fixture </> "update-state"
        taskId = either (error . show) id (mkTaskId "task-update-mismatch")
        attemptId = either (error . show) id (mkAttemptId "attempt-1")
        content = BS8.pack "fixed\n"
        fileDigest = T.pack (sha256Hex content)
        snapshotDigest = snapshotManifestDigest [("scala/build.sbt", False, fileDigest)] []
        snapshotDir = stateRoot </> "snapshots" </> T.unpack snapshotDigest
        baseFileDigest = T.pack (sha256Hex (BS8.pack "old\n"))
        pullRequest =
          TaskPullRequestBinding
            { taskPullRequestNumber = 7
            , taskPullRequestId = 700
            , taskPullRequestBaseRef = "main"
            , taskPullRequestBaseSha = T.replicate 40 "a"
            , taskPullRequestHeadRepositoryId = 9001
            , taskPullRequestHeadRef = "renovate/scala-deps"
            , taskPullRequestHeadSha = T.replicate 40 "b"
            }
        binding =
          RepositoryBinding
            { bindingTaskId = taskId
            , bindingRepositoryUrl = "https://github.com/example/private"
            , bindingRepositoryId = 9001
            , bindingOwnerId = 100
            , bindingOwnerLogin = "example"
            , bindingRepositoryName = "private"
            , bindingInstallationId = Nothing
            , bindingCapability = RepositoryReadOnly
            , bindingDefaultBranch = "main"
            , bindingPullRequest = Just pullRequest
            , bindingCreatedAt = UTCTime (fromGregorian 2026 12 15) 0
            , bindingUpdatedAt = UTCTime (fromGregorian 2026 12 15) 0
            }
        manifest repositoryId pr =
          BaseManifest
            { manifestTaskId = taskId
            , manifestRepositoryId = repositoryId
            , manifestBaseSha = T.replicate 40 "b"
            , manifestPullRequest = pr
            , manifestCapturedAt = UTCTime (fromGregorian 2026 12 15) 0
            , manifestFiles = Map.singleton "scala/build.sbt" (BaseFile False baseFileDigest)
            }
        record =
          PullRequestUpdateRecord
            { pruOperationId = "update-task-update-mismatch-1"
            , pruTaskId = taskId
            , pruAttemptId = attemptId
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
            , pruSnapshotDigest = snapshotDigest
            , pruTreeSha = T.replicate 40 "c"
            , pruDeltaDigest = T.replicate 64 "f"
            , pruCommitMessage = "home-agents: update pull request\n\nOperation: update-task-update-mismatch-1"
            , pruPayloadDigest = T.replicate 64 "e"
            , pruPolicyDigest = T.replicate 64 "a"
            , pruState = UpdateApproved
            , pruNewCommitSha = Nothing
            , pruOperatorUid = Just 501
            , pruRequestedAt = UTCTime (fromGregorian 2026 12 15) 0
            , pruApprovedAt = Just (UTCTime (fromGregorian 2026 12 15) 10)
            , pruRejectedAt = Nothing
            , pruConsumedAt = Nothing
            , pruExpiresAt = Nothing
            , pruErrorCode = Nothing
            }
    rightOrFailTest (saveBaseManifest stateRoot (manifest 9001 (Just pullRequest)))
    createDirectoryIfMissing True (snapshotDir </> "files" </> "scala")
    BS8.writeFile (snapshotDir </> "files" </> "scala" </> "build.sbt") content
    writeFile
      (snapshotDir </> "manifest.json")
      ( "{\"snapshot_digest\":\"" <> T.unpack snapshotDigest <> "\",\"files\":[{\"path\":\"scala/build.sbt\",\"digest\":\"" <> T.unpack fileDigest <> "\",\"executable\":false,\"size\":6}],\"deletions\":[]}" )
    store <- openBrokerStore (fixtureDirectory fixture </> "broker.db") >>= either (\err -> expectationFailure (show err) >> fail "unreachable") pure
    upsertBinding store binding `shouldReturn` Right ()
    upsertBinding store (binding {bindingRepositoryId = 9002}) `shouldReturn` Right ()
    executePullRequestUpdate store (fixtureConfig fixture) stateRoot stateRoot record
      `shouldReturn` Left "pull_request_changed"
    upsertBinding store binding `shouldReturn` Right ()
    upsertBinding store (binding {bindingPullRequest = Just (pullRequest {taskPullRequestHeadSha = T.replicate 40 "9"})}) `shouldReturn` Right ()
    executePullRequestUpdate store (fixtureConfig fixture) stateRoot stateRoot record
      `shouldReturn` Left "pull_request_changed"
    upsertBinding store binding `shouldReturn` Right ()
    rightOrFailTest (saveBaseManifest stateRoot (manifest 9002 (Just pullRequest)))
    executePullRequestUpdate store (fixtureConfig fixture) stateRoot stateRoot record
      `shouldReturn` Left "base_manifest_repository_mismatch"
    rightOrFailTest (saveBaseManifest stateRoot (manifest 9001 (Just (pullRequest {taskPullRequestId = 701}))))
    executePullRequestUpdate store (fixtureConfig fixture) stateRoot stateRoot record
      `shouldReturn` Left "base_manifest_pull_request_mismatch"
    rightOrFailTest (saveBaseManifest stateRoot (manifest 9001 (Just pullRequest)))
    result <- executePullRequestUpdate store (fixtureConfig fixture) stateRoot stateRoot record
    result `shouldBe` Left "update_delta_changed"
    closeBrokerStore store
    doesFileExist (fixtureDirectory fixture </> "curl-args.log") `shouldReturn` False

  it "reconciles an ambiguous merge outcome explicitly without auto-retrying" $ withGatewayFixture $ \fixture -> do
    writeResponse fixture 200 "{\"ok\":true,\"state\":\"reconciled_merged\",\"merged\":true,\"merge_commit_sha\":\"cccccccccccccccccccccccccccccccccccccccc\",\"attribution\":\"unknown\"}"
    reconciled <- gatewayReconcilePullRequestMerge (fixtureConfig fixture) "merge-task-1-1" 9001 7
    reconciled `shouldBe` Right (MergeReconciledMerged (Just "cccccccccccccccccccccccccccccccccccccccc"))
    args <- lines <$> readFile (fixtureDirectory fixture </> "curl-args.log")
    args `shouldContain` ["--url", "https://127.0.0.1:18443/v1/pull-request-merges/reconcile"]
    body <- readFile (fixtureDirectory fixture </> "curl-stdin.log")
    body `shouldContain` "\"operation_id\":\"merge-task-1-1\""
    writeResponse fixture 200 "{\"ok\":true,\"state\":\"reconciled_open\",\"merged\":false,\"attribution\":\"none\"}"
    gatewayReconcilePullRequestMerge (fixtureConfig fixture) "merge-task-1-1" 9001 7 `shouldReturn` Right MergeReconciledOpen
    writeResponse fixture 200 "{\"ok\":true,\"state\":\"reconciled_closed\",\"merged\":false,\"attribution\":\"none\"}"
    gatewayReconcilePullRequestMerge (fixtureConfig fixture) "merge-task-1-1" 9001 7 `shouldReturn` Right MergeReconciledClosed
    writeResponse fixture 409 "{\"error\":{\"code\":\"merge_reconciliation_required\"}}"
    gatewayReconcilePullRequestMerge (fixtureConfig fixture) "merge-task-1-1" 9001 7 `shouldReturn` Left "merge_reconciliation_required"
    writeResponse fixture 200 "{\"ok\":true,\"state\":\"reconciled_merged\",\"merged\":true,\"merge_commit_sha\":\"bad\"}"
    gatewayReconcilePullRequestMerge (fixtureConfig fixture) "merge-task-1-1" 9001 7 `shouldReturn` Left "github_invalid_response"
    setFakeCurlFailure fixture
    gatewayReconcilePullRequestMerge (fixtureConfig fixture) "merge-task-1-1" 9001 7 `shouldReturn` Left "github_unavailable"

  it "verifies, executes, and reconciles pull request head updates through typed gateway routes" $ withGatewayFixture $ \fixture -> do
    let policyDigest = T.replicate 64 "a"
        newCommit = T.replicate 40 "d"
        target =
          PullRequestUpdateTarget
            { updateOperationId = "update-task-1-1"
            , updateRepositoryId = 9001
            , updatePullRequestNumber = 7
            , updateExpectedHeadSha = T.replicate 40 "a"
            , updateTreeSha = T.replicate 40 "c"
            , updateCommitMessage = "home-agents: update pull request\n\nOperation: update-task-1-1"
            }
        additions = [("scala/build.sbt", "Zml4ZWQK", "100644")]
        deletions = ["scala/old.scala"]
    writeResponse fixture 200 ("{\"ok\":true,\"policy_digest\":\"" <> T.unpack policyDigest <> "\"}")
    verified <- gatewayVerifyPullRequestUpdate (fixtureConfig fixture) target additions deletions
    verified `shouldBe` Right policyDigest
    args <- lines <$> readFile (fixtureDirectory fixture </> "curl-args.log")
    args `shouldContain` ["--url", "https://127.0.0.1:18443/v1/pull-requests/update-head/verify"]
    body <- readFile (fixtureDirectory fixture </> "curl-stdin.log")
    body `shouldContain` "\"expected_head_sha\":\"aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa\""
    body `shouldContain` "\"deletions\":[\"scala/old.scala\"]"
    writeResponse fixture 200 ("{\"ok\":true,\"state\":\"completed\",\"new_commit_sha\":\"" <> T.unpack newCommit <> "\",\"tree_sha\":\"" <> T.unpack (T.replicate 40 "c") <> "\"}")
    executed <- gatewayExecutePullRequestUpdate (fixtureConfig fixture) target policyDigest additions deletions
    executed `shouldBe` Right (PullRequestUpdateCompleted newCommit)
    args <- lines <$> readFile (fixtureDirectory fixture </> "curl-args.log")
    args `shouldContain` ["--url", "https://127.0.0.1:18443/v1/pull-requests/update-head/execute"]
    body <- readFile (fixtureDirectory fixture </> "curl-stdin.log")
    body `shouldContain` "\"operation_id\":\"update-task-1-1\""
    body `shouldContain` "\"policy_digest\":\"aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa\""
    body `shouldNotContain` "ghs_"
    gatewayExecutePullRequestUpdate (fixtureConfig fixture) target "short" additions deletions `shouldReturn` Left "invalid_update_request"
    writeResponse fixture 409 "{\"error\":{\"code\":\"update_outcome_unknown\"}}"
    gatewayExecutePullRequestUpdate (fixtureConfig fixture) target policyDigest additions deletions `shouldReturn` Right PullRequestUpdateOutcomeUnknown
    writeResponse fixture 409 "{\"error\":{\"code\":\"update_policy_denied\"}}"
    gatewayExecutePullRequestUpdate (fixtureConfig fixture) target policyDigest additions deletions `shouldReturn` Left "update_policy_denied"
    writeResponse fixture 500 "{}"
    gatewayExecutePullRequestUpdate (fixtureConfig fixture) target policyDigest additions deletions `shouldReturn` Right PullRequestUpdateOutcomeUnknown
    setFakeCurlFailure fixture
    gatewayExecutePullRequestUpdate (fixtureConfig fixture) target policyDigest additions deletions `shouldReturn` Right PullRequestUpdateOutcomeUnknown
    gatewayVerifyPullRequestUpdate (fixtureConfig fixture) target additions deletions `shouldReturn` Left "github_unavailable"
    removePathForcibly (fixtureDirectory fixture </> "curl-fail")
    writeResponse fixture 200 ("{\"ok\":true,\"state\":\"reconciled_succeeded\",\"applied\":true,\"new_commit_sha\":\"" <> T.unpack newCommit <> "\"}")
    gatewayReconcilePullRequestUpdate (fixtureConfig fixture) "update-task-1-1" 9001 7 `shouldReturn` Right (UpdateReconciledSucceeded newCommit)
    writeResponse fixture 200 "{\"ok\":true,\"state\":\"reconciled_not_applied\",\"applied\":false}"
    gatewayReconcilePullRequestUpdate (fixtureConfig fixture) "update-task-1-1" 9001 7 `shouldReturn` Right UpdateReconciledNotApplied
    writeResponse fixture 200 "{\"ok\":true,\"state\":\"reconciled_conflict\",\"applied\":false}"
    gatewayReconcilePullRequestUpdate (fixtureConfig fixture) "update-task-1-1" 9001 7 `shouldReturn` Right UpdateReconciledConflict
    writeResponse fixture 409 "{\"error\":{\"code\":\"update_reconciliation_required\"}}"
    gatewayReconcilePullRequestUpdate (fixtureConfig fixture) "update-task-1-1" 9001 7 `shouldReturn` Left "update_reconciliation_required"

  it "clones through the configured gateway URL with isolated Git settings and no fallback credentials" $ withGatewayFixture $ \fixture -> do
    let checkoutRoot = fixtureDirectory fixture </> "workspace"
        taskId = either (error . show) id (mkTaskId "task-clone")
    createDirectoryIfMissing True checkoutRoot
    result <- gatewayCloneRepository (fixtureConfig fixture) checkoutRoot taskId (requestedRepository "https://github.com/ExampleOrg/Project")
    result `shouldBe` Right ()
    gitArgs <- readFile (fixtureDirectory fixture </> "git-args.log")
    gitArgs `shouldContain` "https://127.0.0.1:18443/git/ExampleOrg/Project.git"
    gitArgs `shouldContain` ("http.sslCAInfo=" <> fixtureDirectory fixture </> "ca.pem")
    gitArgs `shouldContain` ("http.sslCert=" <> fixtureDirectory fixture </> "client.crt")
    gitArgs `shouldContain` ("http.sslKey=" <> fixtureDirectory fixture </> "client.key")
    gitArgs `shouldContain` "credential.helper="
    gitArgs `shouldContain` "http.followRedirects=false"
    gitArgs `shouldContain` "--depth=1"
    gitArgs `shouldContain` "--no-recurse-submodules"
    gitArgs `shouldNotContain` "Authorization"
    gitArgs `shouldNotContain` "ghs_"
    gitEnv <- readFile (fixtureDirectory fixture </> "git-env.log")
    gitEnv `shouldContain` "GIT_CONFIG_GLOBAL=/dev/null"
    gitEnv `shouldContain` "GIT_CONFIG_NOSYSTEM=1"
    gitEnv `shouldContain` "GIT_ALLOW_PROTOCOL=https"
    gitEnv `shouldContain` "GIT_TERMINAL_PROMPT=0"
    gitEnv `shouldContain` ("HOME=" <> (checkoutRoot </> T.unpack (taskIdText taskId)))
    gitEnv `shouldNotContain` "https_proxy"
    gitEnv `shouldNotContain` "http_proxy"
    gitEnv `shouldNotContain` "SSL_CERT_FILE="
    gitEnv `shouldNotContain` "SSL_CERT_DIR="
    gitEnv `shouldNotContain` "NIX_SSL_CERT_FILE="
    gitEnv `shouldNotContain` "TMPDIR="
    gitEnv `shouldNotContain` "LANG="
    gitEnv `shouldNotContain` "GIT_CONFIG_COUNT="
    doesDirectoryExist (checkoutRoot </> T.unpack (taskIdText taskId)) `shouldReturn` True
    existing <- gatewayCloneRepository (fixtureConfig fixture) checkoutRoot taskId (requestedRepository "https://github.com/ExampleOrg/Project")
    existing `shouldBe` Left "workspace_exists"

  it "does not report workspace_exists for a target creation failure" $ withGatewayFixture $ \fixture -> do
    uid <- getEffectiveUserID
    if uid == 0
      then pendingWith "requires a non-root user to trigger a directory creation permission failure"
      else do
        let checkoutRoot = fixtureDirectory fixture </> "readonly-workspace"
            taskId = either (error . show) id (mkTaskId "task-readonly")
        createDirectoryIfMissing True checkoutRoot
        setFileMode checkoutRoot 0o500
        result <- gatewayCloneRepository (fixtureConfig fixture) checkoutRoot taskId (requestedRepository "https://github.com/ExampleOrg/Project")
        setFileMode checkoutRoot 0o700
        result `shouldBe` Left "github_checkout_failed"
        doesDirectoryExist (checkoutRoot </> "task-readonly") `shouldReturn` False

  it "cleans the target and fails closed when the gateway clone fails" $ withGatewayFixture $ \fixture -> do
    setFakeGitFailure fixture
    let checkoutRoot = fixtureDirectory fixture </> "failed-workspace"
        taskId = either (error . show) id (mkTaskId "task-failed")
    createDirectoryIfMissing True checkoutRoot
    result <- gatewayCloneRepository (fixtureConfig fixture) checkoutRoot taskId (requestedRepository "https://github.com/ExampleOrg/Project")
    result `shouldBe` Left "github_checkout_failed"
    doesDirectoryExist (checkoutRoot </> "task-failed") `shouldReturn` False

  it "allows only one concurrent clone for the same task id without deleting the winner's workspace" $ withGatewayFixture $ \fixture -> do
    let checkoutRoot = fixtureDirectory fixture </> "concurrent-workspace"
        taskId = either (error . show) id (mkTaskId "task-concurrent")
    createDirectoryIfMissing True checkoutRoot
    resultOne <- newEmptyMVar
    resultTwo <- newEmptyMVar
    _ <- forkIO (gatewayCloneRepository (fixtureConfig fixture) checkoutRoot taskId (requestedRepository "https://github.com/ExampleOrg/Project") >>= putMVar resultOne)
    _ <- forkIO (gatewayCloneRepository (fixtureConfig fixture) checkoutRoot taskId (requestedRepository "https://github.com/ExampleOrg/Project") >>= putMVar resultTwo)
    first <- takeMVar resultOne
    second <- takeMVar resultTwo
    length (filter (== Right ()) [first, second]) `shouldBe` 1
    length (filter (== Left "workspace_exists") [first, second]) `shouldBe` 1
    doesDirectoryExist (checkoutRoot </> T.unpack (taskIdText taskId)) `shouldReturn` True

  it "does not change the parent umask while cloning different tasks concurrently" $ withGatewayFixture $ \fixture -> do
    writeFile (fixtureDirectory fixture </> "git-gate") "1"
    let checkoutRoot = fixtureDirectory fixture </> "umask-workspace"
        gateDirectory = fixtureDirectory fixture </> "git-gates"
        taskOne = either (error . show) id (mkTaskId "task-umask-one")
        taskTwo = either (error . show) id (mkTaskId "task-umask-two")
        startedMarker taskId = gateDirectory </> ("started-" <> T.unpack (taskIdText taskId))
        release taskId = do
          createDirectoryIfMissing True gateDirectory
          writeFile (gateDirectory </> ("release-" <> T.unpack (taskIdText taskId))) "1"
        waitForMarker path = do
          let loop = do
                exists <- doesFileExist path
                if exists then pure () else threadDelay 10000 >> loop
          timeout 5000000 loop
    createDirectoryIfMissing True checkoutRoot
    bracket (setFileCreationMask 0o027) (\previous -> void (setFileCreationMask previous)) $ \_ -> do
      resultOne <- newEmptyMVar
      resultTwo <- newEmptyMVar
      _ <- forkIO (gatewayCloneRepository (fixtureConfig fixture) checkoutRoot taskOne (requestedRepository "https://github.com/ExampleOrg/Project") >>= putMVar resultOne)
      _ <- forkIO (gatewayCloneRepository (fixtureConfig fixture) checkoutRoot taskTwo (requestedRepository "https://github.com/ExampleOrg/Project") >>= putMVar resultTwo)
      startedOne <- waitForMarker (startedMarker taskOne)
      startedTwo <- waitForMarker (startedMarker taskTwo)
      during <- readUmask
      release taskOne
      release taskTwo
      first <- timeout 5000000 (takeMVar resultOne)
      second <- timeout 5000000 (takeMVar resultTwo)
      startedOne `shouldBe` Just ()
      startedTwo `shouldBe` Just ()
      during `shouldBe` 0o027
      first `shouldBe` Just (Right ())
      second `shouldBe` Just (Right ())
      afterMask <- readUmask
      afterMask `shouldBe` 0o027

readUmask :: IO FileMode
readUmask = do
  previous <- setFileCreationMask 0
  void (setFileCreationMask previous)
  pure previous

resolutionBody :: String
resolutionBody =
  "{\"repository_id\":9001,\"owner_id\":100,\"owner_login\":\"ExampleOrg\",\"repository_name\":\"Project\",\"installation_id\":null,\"capability\":\"read_only\",\"default_branch\":\"main\",\"actions\":[\"read\"]}"

replaceFirst :: String -> String -> String -> String
replaceFirst needle replacement haystack = go haystack
  where
    go [] = []
    go value@(char : rest)
      | take (length needle) value == needle = replacement <> drop (length needle) value
      | otherwise = char : go rest

addJsonField :: String -> String -> String -> String
addJsonField key value body =
  case reverse body of
    '}' : rest -> reverse rest <> ",\"" <> key <> "\":\"" <> value <> "\"}"
    _ -> body

rightOrFailTest :: Show a => IO (Either a b) -> IO b
rightOrFailTest action = do
  value <- action
  case value of
    Left err -> expectationFailure (show err) >> fail "unreachable"
    Right result -> pure result

leftTextContains :: String -> Either T.Text a -> Bool
leftTextContains needle value = case value of
  Left message -> needle `isInfixOf` T.unpack message
  Right _ -> False

isLeftText :: Either T.Text a -> Bool
isLeftText value = case value of
  Left _ -> True
  Right _ -> False

requestedRepository :: T.Text -> RepositoryUrl
requestedRepository raw = either (error . show) id (parseRepositoryUrl raw)

resolveFixture :: Fixture -> T.Text -> IO (Either T.Text RepositoryResolution)
resolveFixture fixture raw = gatewayResolveRepository (fixtureConfig fixture) (requestedRepository raw)

data Fixture = Fixture
  { fixtureDirectory :: FilePath
  , fixtureConfig :: GitHubGatewayConfig
  }

withGatewayFixture :: (Fixture -> IO a) -> IO a
withGatewayFixture action = withSystemTempDirectory "home-agents-gateway" $ \directory -> do
  let fixtures = directory </> "fixtures"
      curlPath = fixtures </> "fake-curl"
      gitPath = fixtures </> "fake-git"
  createDirectoryIfMissing True fixtures
  setFileMode directory 0o700
  mapM_ (\name -> writeFile (directory </> name) "dummy\n") ["ca.pem", "client.crt", "client.key"]
  mapM_ (\name -> setFileMode (directory </> name) 0o644) ["ca.pem", "client.crt"]
  setFileMode (directory </> "client.key") 0o600
  writeFile (directory </> "response.status") "200"
  writeFile (directory </> "response.body") resolutionBody
  writeFile
    curlPath
    ( unlines
        [ "#!/bin/sh"
        , "set -eu"
        , "printf '%s\\n' \"$@\" > " <> shellQuote (directory </> "curl-args.log")
        , "cat > " <> shellQuote (directory </> "curl-stdin.log")
        , "if [ -f " <> shellQuote (directory </> "curl-fail") <> " ]; then exit 22; fi"
        , "cat " <> shellQuote (directory </> "response.body")
        , "printf '\\n%s' \"$(cat " <> shellQuote (directory </> "response.status") <> ")\""
        ]
    )
  writeFile
    gitPath
    ( unlines
        [ "#!/bin/sh"
        , "set -eu"
        , "printf '%s\\n' \"$@\" > " <> shellQuote (directory </> "git-args.log")
        , "printf '%s\\n' \"$*\" >> " <> shellQuote (directory </> "git-calls.log")
        , "printenv | sort > " <> shellQuote (directory </> "git-env.log")
        , "if [ -f " <> shellQuote (directory </> "git-fail") <> " ]; then exit 1; fi"
        , "last=\"\""
        , "for arg in \"$@\"; do last=\"$arg\"; done"
        , "if [ -f " <> shellQuote (directory </> "git-gate") <> " ]; then"
        , "  mkdir -p " <> shellQuote (directory </> "git-gates")
        , "  gate_name=\"${last##*/}\""
        , "  touch " <> shellQuote (directory </> "git-gates") <> "/\"started-$gate_name\""
        , "  attempts=0"
        , "  while [ ! -f " <> shellQuote (directory </> "git-gates") <> "/\"release-$gate_name\" ] && [ \"$attempts\" -lt 500 ]; do sleep 0.01; attempts=$((attempts + 1)); done"
        , "  [ -f " <> shellQuote (directory </> "git-gates") <> "/\"release-$gate_name\" ] || exit 1"
        , "fi"
        , "case \" $* \" in"
        , "  *\" init \"*)"
        , "    mkdir -p \"$last/.git\""
        , "    exit 0"
        , "    ;;"
        , "  *\" fetch \"*)"
        , "    exit 0"
        , "    ;;"
        , "  *\" rev-parse FETCH_HEAD \"*)"
        , "    cat " <> shellQuote (directory </> "git-revparse-sha")
        , "    exit 0"
        , "    ;;"
        , "  *\" checkout \"*)"
        , "    exit 0"
        , "    ;;"
        , "esac"
        , "mkdir -p \"$last\""
        , "printf 'ok\\n' > \"$last/README\""
        ]
    )
  setFileMode curlPath 0o755
  setFileMode gitPath 0o755
  action
    Fixture
      { fixtureDirectory = directory
      , fixtureConfig =
          GitHubGatewayConfig
            { gatewayBaseUrl = "https://127.0.0.1:18443"
            , gatewayCaFile = directory </> "ca.pem"
            , gatewayClientCertificateFile = directory </> "client.crt"
            , gatewayClientKeyFile = directory </> "client.key"
            , gatewayCurlPath = curlPath
            , gatewayGitPath = gitPath
            }
      }

shellQuote :: FilePath -> String
shellQuote value = "'" <> concatMap (\c -> if c == '\'' then "'\\''" else [c]) value <> "'"

writeResponse :: Fixture -> Int -> String -> IO ()
writeResponse fixture status body = do
  writeFile (fixtureDirectory fixture </> "response.status") (show status)
  writeFile (fixtureDirectory fixture </> "response.body") body

setFakeCurlFailure :: Fixture -> IO ()
setFakeCurlFailure fixture = writeFile (fixtureDirectory fixture </> "curl-fail") "fail"

setFakeGitFailure :: Fixture -> IO ()
setFakeGitFailure fixture = writeFile (fixtureDirectory fixture </> "git-fail") "fail"
