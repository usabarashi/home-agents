{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Concurrent (ThreadId, forkIO, killThread, threadDelay)
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Control.Concurrent.MVar (MVar, modifyMVar, newEmptyMVar, putMVar, readMVar, takeMVar)
import Control.Monad (forM_, void, when)
import Control.Exception (IOException, bracket, finally, try)
import Control.Concurrent.STM (atomically, modifyTVar', newTVarIO, readTVar, readTVarIO)
import Data.Aeson (FromJSON (..), Value (Object, String), eitherDecode, encode, object, (.=))
import Data.Aeson.Key (fromText)
import Data.Aeson.Types (Result (..), fromJSON)
import qualified Data.Map.Strict as Map
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Either (isRight)
import Data.List (isInfixOf, isPrefixOf, sort)
import Data.Text (Text)
import qualified Data.List.NonEmpty as NE
import GHC.Clock (getMonotonicTime)
import System.IO.Error (isDoesNotExistError)
import System.Posix.Signals (nullSignal, signalProcess)
import System.Posix.Types (CPid)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import HomeAgents.API
import HomeAgents.Attachment (AttachmentConfig (..), AttachmentStore, defaultAttachmentQuotaBytes, defaultAttachmentTaskQuotaBytes, defaultAttachmentQuotaEntries, newAttachmentStore, reconcileAttachmentRoot, verifyTaskAttachments)
import HomeAgents.GitHub (RepositoryCapability (..), RepositoryResolution (..))
import HomeAgents.GitHub.Gateway (GitHubGatewayConfig (..))
import HomeAgents.Container.Resume (ClaimPhase (..))
import HomeAgents.Persistence (loadPersistedStore, openPersistence)
import HomeAgents.Repository (RepositoryPolicy (..))
import HomeAgents.Runner
import HomeAgents.StateMachine (TaskEvent (..))
import HomeAgents.Store (appendLogMessage, applyTaskEvent, emptyStore, getTask, getTasks, insertTask, logsFor, publishTask)
import HomeAgents.Types
import Network.HTTP.Types (accepted202, badRequest400, conflict409, hContentType, methodGet, methodPost, methodPut, notFound404, ok200, hHost, status403, status413, status415, status500, status501, status502, status503, statusMessage)
import Network.Wai (Request (..))
import Network.Wai.Test
import System.Directory (canonicalizePath, createDirectoryIfMissing, createDirectoryLink, doesDirectoryExist, doesFileExist, listDirectory, removeDirectory, removeDirectoryRecursive, removeFile)
import System.FilePath ((</>), takeDirectory)
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (createNamedPipe, setFileMode)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)
import Data.Time.Clock (addUTCTime, getCurrentTime)
import System.Timeout (timeout)
import Text.Read (readMaybe)
import Test.Hspec

main :: IO ()
testPort :: Int
testPort = 8080

testHost :: BS.ByteString
testHost = "127.0.0.1:8080"

main = hspec spec

spec :: Spec
spec = describe "HTTP API" $ do
  it "reports health" $ withApi $ \env -> do
    response <- getPath env "/healthz"
    simpleStatus response `shouldBe` ok200
    eitherDecode (simpleBody response) `shouldBe` Right (Health "ok")

  it "stores, passes, and serves task attachments" $ withAttachmentApi $ \env -> do
    response <- startTask env (object ["prompt" .= ("with image" :: Text), "attachments" .= [object ["name" .= ("shot.png" :: Text), "media_type" .= ("image/png" :: Text), "data" .= tinyPngBase64]]])
    simpleStatus response `shouldBe` accepted202
    StartTaskResponse tid <- decodeBody response
    state <- waitForTerminal env tid
    state `shouldBe` "succeeded"
    tasks <- getTasks <$> readTVarIO (envStore env)
    let task = head (filter ((== tid) . taskId) tasks)
        attachments = taskAttachments (taskSpec task)
    length attachments `shouldBe` 1
    let attachment = head attachments
    attachmentMediaType attachment `shouldBe` "image/png"
    attachmentSize attachment `shouldBe` BS.length tinyPngBytes
    served <- getPath env (TE.encodeUtf8 ("/v1/tasks/" <> taskIdText tid <> "/attachments/" <> attachmentId attachment))
    simpleStatus served `shouldBe` ok200
    BL.toStrict (simpleBody served) `shouldBe` tinyPngBytes
    lookup hContentType (simpleHeaders served) `shouldBe` Just "image/png"
    lookup "X-Content-Type-Options" (simpleHeaders served) `shouldBe` Just "nosniff"
    args <- readFile (envWorkspaceRoot env </> "pi-args.log")
    args `shouldContain` "@"
    args `shouldContain` T.unpack (attachmentId attachment)

  it "rejects attachments when the feature is disabled" $ withApi $ \env -> do
    response <- startTask env (object ["prompt" .= ("with image" :: Text), "attachments" .= [object ["name" .= ("shot.png" :: Text), "media_type" .= ("image/png" :: Text), "data" .= tinyPngBase64]]])
    simpleStatus response `shouldBe` conflict409
    body <- decodeBody response
    errorCode body `shouldBe` "attachments_unavailable"
    tasks <- getTasks <$> readTVarIO (envStore env)
    tasks `shouldBe` []

  it "removes old unreferenced attachment files during startup reconciliation" $
    withSystemTempDirectory "home-agents-attachment-gc" $ \directory -> do
      let root = directory </> "attachments"
          orphan = root </> "task-orphan" </> "attempt-orphan" </> "att_attempt-orphan_0.png"
      createDirectoryIfMissing True (takeDirectory orphan)
      BS.writeFile orphan "orphan"
      reconcileAttachmentRoot (AttachmentConfig True root defaultAttachmentQuotaBytes defaultAttachmentTaskQuotaBytes defaultAttachmentQuotaEntries ["*"] "test/model") [] 0
      doesFileExist orphan `shouldReturn` False
      doesDirectoryExist (root </> "task-orphan") `shouldReturn` False

  it "detects missing attachment files for a queued task" $
    withSystemTempDirectory "home-agents-attachment-verify" $ \directory -> do
      now <- getCurrentTime
      let root = directory </> "attachments"
          attachment = Attachment "att_attempt-missing-att_0" (Just "shot.png") "image/png" 4 "deadbeef"
          spec = TaskSpec "prompt" Nothing Nothing Nothing Nothing [attachment]
          task = newTask (rightOrFail (mkTaskId "task-missing-att")) (rightOrFail (mkAttemptId "attempt-missing-att")) (rightOrFail (mkClientLabel "test")) now spec
      store <- newAttachmentStore (AttachmentConfig True root defaultAttachmentQuotaBytes defaultAttachmentTaskQuotaBytes defaultAttachmentQuotaEntries ["*"] "test/model")
      result <- verifyTaskAttachments store task
      case result of
        Left message -> T.unpack message `shouldContain` "not found"
        Right () -> expectationFailure "missing attachment was not detected"

  it "keeps attachment root single-writer" $
    withSystemTempDirectory "home-agents-attachment-lock" $ \directory -> do
      let config = AttachmentConfig True (directory </> "attachments") defaultAttachmentQuotaBytes defaultAttachmentTaskQuotaBytes defaultAttachmentQuotaEntries ["*"] "test/model"
      _ <- newAttachmentStore config
      second <- try (newAttachmentStore config) :: IO (Either IOException AttachmentStore)
      case second of
        Left _ -> pure ()
        Right _ -> expectationFailure "second attachment store acquired the root lock"

  it "rejects unsupported attachment types" $ withAttachmentApi $ \env -> do
    response <- startTask env (object ["prompt" .= ("with image" :: Text), "attachments" .= [object ["name" .= ("shot.gif" :: Text), "media_type" .= ("image/gif" :: Text), "data" .= tinyPngBase64]]])
    simpleStatus response `shouldBe` status415
    body <- decodeBody response
    errorCode body `shouldBe` "unsupported_attachment_type"

  it "accepts a JPEG whose entropy-coded scan follows SOS" $ withAttachmentApi $ \env -> do
    response <- startTask env (object ["prompt" .= ("with jpeg" :: Text), "attachments" .= [object ["name" .= ("shot.jpg" :: Text), "media_type" .= ("image/jpeg" :: Text), "data" .= tinyJpegBase64]]])
    simpleStatus response `shouldBe` accepted202
    StartTaskResponse tid <- decodeBody response
    state <- waitForTerminal env tid
    state `shouldBe` "succeeded"

  it "rejects non-canonical Base64 padding" $ withAttachmentApi $ \env -> do
    response <- startTask env (object ["prompt" .= ("bad base64" :: Text), "attachments" .= [object ["name" .= ("bad.png" :: Text), "media_type" .= ("image/png" :: Text), "data" .= ("AA=A" :: Text)]]])
    simpleStatus response `shouldBe` badRequest400
    body <- decodeBody response
    errorCode body `shouldBe` "invalid_attachment"

  it "starts a read-only task through the GitHub gateway and disables edits" $ withGatewayApi $ \env -> do
    response <- startTask env (object ["prompt" .= ("hello" :: Text), "repository" .= ("https://github.com/ExampleOrg/Project" :: Text)])
    simpleStatus response `shouldBe` accepted202
    StartTaskResponse tid <- decodeBody response
    state <- waitForTerminal env tid
    state `shouldBe` "succeeded"
    tasks <- getTasks <$> readTVarIO (envStore env)
    let selected = filter ((== tid) . taskId) tasks
    length selected `shouldBe` 1
    case selected of
      [] -> expectationFailure "task not stored"
      task : _ -> case taskRepositoryBinding task of
        Nothing -> expectationFailure "gateway task has no repository binding"
        Just binding -> do
          taskBindingCapability binding `shouldBe` TaskRepositoryReadOnly
          taskBindingInstallationId binding `shouldBe` Nothing
          taskBindingRepositoryUrl binding `shouldBe` "https://github.com/ExampleOrg/Project"
    gitArgs <- readFile (gatewayDirectoryFor env </> "git-args.log")
    gitArgs `shouldContain` "https://127.0.0.1:18443/git/ExampleOrg/Project.git"
    editResponse <- putPath env ("/v1/tasks/" <> taskIdText tid <> "/file") (object ["path" .= ("README" :: Text), "content" .= ("changed" :: Text), "expected_content" .= ("ok\n" :: Text)])
    simpleStatus editResponse `shouldBe` conflict409
    editBody <- decodeBody editResponse
    errorCode editBody `shouldBe` "workspace_read_only"

  it "serves task status locally without revalidating legacy bindings against GitHub" $ withGatewayApi $ \env -> do
    now <- getCurrentTime
    let tid = either (error . show) id (mkTaskId "task-legacy")
        aid = either (error . show) id (mkAttemptId "attempt-legacy")
        binding =
          TaskRepositoryBinding
            { taskBindingRepositoryUrl = "https://github.com/ExampleOrg/Project"
            , taskBindingRepositoryId = 9001
            , taskBindingOwnerId = 100
            , taskBindingOwnerLogin = "ExampleOrg"
            , taskBindingRepositoryName = "Project"
            , taskBindingInstallationId = Just 70
            , taskBindingCapability = TaskRepositoryEditable
            , taskBindingDefaultBranch = "main"
            , taskBindingPullRequest = Nothing
            , taskBindingPublicationMode = Nothing
            }
        spec = TaskSpec "legacy" (Just "https://github.com/ExampleOrg/Project") Nothing Nothing Nothing []
        task = (newTask tid aid (either (error . show) id (mkClientLabel "test")) now spec) {taskRepositoryBinding = Just binding}
    atomically $ modifyTVar' (envStore env) $ \store -> either (error . show) id (insertTask task store)
    statusResponse <- getPath env ("/v1/tasks/" <> TE.encodeUtf8 (taskIdText tid))
    simpleStatus statusResponse `shouldBe` ok200
    BS.isInfixOf ("repository_binding" :: BS.ByteString) (BL.toStrict (simpleBody statusResponse)) `shouldBe` True

  it "fails closed without legacy fallback when the gateway is unavailable" $ withGatewayApi $ \env -> do
    writeFile (gatewayDirectoryFor env </> "response.status") "503"
    writeFile (gatewayDirectoryFor env </> "response.body") "{}"
    response <- startTask env (object ["prompt" .= ("hello" :: Text), "repository" .= ("https://github.com/ExampleOrg/Project" :: Text)])
    simpleStatus response `shouldBe` status503
    body <- decodeBody response
    errorCode body `shouldBe` "github_unavailable"
    tasks <- getTasks <$> readTVarIO (envStore env)
    tasks `shouldBe` []
    doesFileExist (gatewayDirectoryFor env </> "git-args.log") `shouldReturn` False

  it "starts a read-only task bound to an existing pull request through the gateway" $ withGatewayApi $ \env -> do
    let gatewayDirectory = gatewayDirectoryFor env
        headSha = "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb" :: Text
        baseSha = "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa" :: Text
    writeFile (gatewayDirectory </> "pull-response.status") "200"
    writeFile
      (gatewayDirectory </> "pull-response.body")
      ( "{\"repository_id\":9001,\"pull_request_number\":7,\"pull_request_id\":700,\"state\":\"open\",\"merged\":false,\"draft\":true,"
          <> "\"base_ref\":\"main\",\"base_sha\":\"" <> T.unpack baseSha <> "\",\"head_repository_id\":9001,"
          <> "\"head_ref\":\"renovate/scala-deps\",\"head_sha\":\"" <> T.unpack headSha <> "\",\"mergeable\":true,\"mergeable_state\":\"clean\"}"
      )
    writeFile (gatewayDirectory </> "git-revparse-sha") (T.unpack headSha <> "\n")
    response <-
      startTask env
        ( object
            [ "prompt" .= ("review pull request" :: Text)
            , "repository" .= ("https://github.com/ExampleOrg/Project" :: Text)
            , "pull_request" .= (7 :: Integer)
            ]
        )
    simpleStatus response `shouldBe` accepted202
    StartTaskResponse tid <- decodeBody response
    state <- waitForTerminal env tid
    state `shouldBe` "succeeded"
    statusValue <- getTaskStatus env tid
    case statusValue of
      Object objectValue -> case KM.lookup "repository_binding" objectValue of
        Nothing -> expectationFailure "missing repository binding"
        Just bindingValue -> do
          case fromJSON bindingValue of
            Error err -> expectationFailure err
            Success binding -> do
              taskBindingCapability binding `shouldBe` TaskRepositoryReadOnly
              taskBindingInstallationId binding `shouldBe` Nothing
              fmap taskPullRequestNumber (taskBindingPullRequest binding) `shouldBe` Just 7
              fmap taskPullRequestHeadSha (taskBindingPullRequest binding) `shouldBe` Just headSha
              fmap taskPullRequestBaseSha (taskBindingPullRequest binding) `shouldBe` Just baseSha
      _ -> expectationFailure "invalid task status"
    calls <- lines <$> readFile (gatewayDirectory </> "git-calls.log")
    any (isInfixOf " init --quiet ") calls `shouldBe` True
    any (isInfixOf " fetch --quiet --depth=1 --no-tags -- https://127.0.0.1:18443/git/ExampleOrg/Project.git refs/pull/7/head") calls `shouldBe` True
    any (isInfixOf (" checkout --quiet --detach " <> T.unpack headSha)) calls `shouldBe` True
    editResponse <- putPath env ("/v1/tasks/" <> taskIdText tid <> "/file") (object ["path" .= ("README" :: Text), "content" .= ("changed" :: Text), "expected_content" .= ("ok\n" :: Text)])
    simpleStatus editResponse `shouldBe` conflict409

  it "revalidates pull request bindings and checks resolved capability and pull request state" $ withGatewayApi $ \env -> do
    now <- getCurrentTime
    let gatewayDirectory = gatewayDirectoryFor env
        tid = either (error . show) id (mkTaskId "task-revalidate-pr")
        aid = either (error . show) id (mkAttemptId "attempt-revalidate")
        headSha = "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb" :: Text
        baseSha = "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa" :: Text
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
          TaskRepositoryBinding
            { taskBindingRepositoryUrl = "https://github.com/ExampleOrg/Project"
            , taskBindingRepositoryId = 9001
            , taskBindingOwnerId = 100
            , taskBindingOwnerLogin = "ExampleOrg"
            , taskBindingRepositoryName = "Project"
            , taskBindingInstallationId = Nothing
            , taskBindingCapability = TaskRepositoryReadOnly
            , taskBindingDefaultBranch = "main"
            , taskBindingPullRequest = Just pullRequest
            , taskBindingPublicationMode = Nothing
            }
        taskSpecValue = TaskSpec "pr" (Just "https://github.com/ExampleOrg/Project") Nothing Nothing Nothing []
        task = (newTask tid aid (either (error . show) id (mkClientLabel "test")) now taskSpecValue) {taskRepositoryBinding = Just binding}
        pullBody currentHead currentBaseSha stateValue mergedValue currentHeadRef currentBaseRef =
          "{\"repository_id\":9001,\"pull_request_number\":7,\"pull_request_id\":700,\"state\":\"" <> stateValue <> "\",\"merged\":" <> mergedValue <> ",\"draft\":false,"
            <> "\"base_ref\":\"" <> currentBaseRef <> "\",\"base_sha\":\"" <> T.unpack currentBaseSha <> "\",\"head_repository_id\":9001,"
            <> "\"head_ref\":\"" <> currentHeadRef <> "\",\"head_sha\":\"" <> T.unpack currentHead <> "\",\"mergeable\":true,\"mergeable_state\":\"clean\"}"
    writeFile (gatewayDirectory </> "pull-response.status") "200"
    writeFile (gatewayDirectory </> "pull-response.body") (pullBody headSha baseSha "open" "false" "renovate/scala-deps" "main")
    revalidateTaskRepository env task `shouldReturn` Right ()
    writeFile (gatewayDirectory </> "pull-response.body") (pullBody (T.replicate 40 "9") baseSha "open" "false" "renovate/scala-deps" "main")
    changedHead <- revalidateTaskRepository env task
    changedHead `shouldBe` Right ()
    writeFile (gatewayDirectory </> "pull-response.body") (pullBody headSha (T.replicate 40 "8") "open" "false" "renovate/scala-deps" "main")
    changedBase <- revalidateTaskRepository env task
    changedBase `shouldBe` Right ()
    writeFile (gatewayDirectory </> "pull-response.body") (pullBody headSha baseSha "open" "false" "other-ref" "main")
    changedHeadRef <- revalidateTaskRepository env task
    case changedHeadRef of
      Left _ -> pure ()
      Right () -> expectationFailure "changed pull request head ref was accepted"
    writeFile (gatewayDirectory </> "pull-response.body") (pullBody headSha baseSha "open" "false" "renovate/scala-deps" "release")
    changedBaseRef <- revalidateTaskRepository env task
    case changedBaseRef of
      Left _ -> pure ()
      Right () -> expectationFailure "changed pull request base ref was accepted"
    writeFile (gatewayDirectory </> "pull-response.body") (pullBody headSha baseSha "closed" "false" "renovate/scala-deps" "main")
    closed <- revalidateTaskRepository env task
    case closed of
      Left _ -> pure ()
      Right () -> expectationFailure "closed pull request was accepted"
    writeFile (gatewayDirectory </> "pull-response.body") (pullBody headSha baseSha "open" "true" "renovate/scala-deps" "main")
    merged <- revalidateTaskRepository env task
    case merged of
      Left _ -> pure ()
      Right () -> expectationFailure "merged pull request was accepted"
    let resolution capability installation =
          RepositoryResolution
            { resolvedRepositoryId = 9001
            , resolvedRepositoryOwnerId = 100
            , resolvedRepositoryOwnerLogin = "ExampleOrg"
            , resolvedRepositoryName = "Project"
            , resolvedRepositoryInstallationId = installation
            , resolvedRepositoryCapability = capability
            , resolvedRepositoryDefaultBranch = "main"
            }
    gatewayResolutionMatchesBinding binding (resolution RepositoryReadOnly Nothing) `shouldBe` True
    gatewayResolutionMatchesBinding binding (resolution RepositoryEditable (Just 70)) `shouldBe` True
    gatewayResolutionMatchesBinding binding (resolution RepositoryReadOnly (Just 70)) `shouldBe` False
    gatewayResolutionMatchesBinding binding (resolution RepositoryEditable Nothing) `shouldBe` False

  it "validates pull_request task input and fails closed on pull request mismatch" $ withGatewayApi $ \env -> do
    let gatewayDirectory = gatewayDirectoryFor env
    missingRepository <- startTask env (object ["prompt" .= ("hello" :: Text), "pull_request" .= (7 :: Integer)])
    simpleStatus missingRepository `shouldBe` badRequest400
    invalidNumber <- startTask env (object ["prompt" .= ("hello" :: Text), "repository" .= ("https://github.com/ExampleOrg/Project" :: Text), "pull_request" .= (0 :: Integer)])
    simpleStatus invalidNumber `shouldBe` badRequest400
    writeFile (gatewayDirectory </> "pull-response.status") "409"
    writeFile (gatewayDirectory </> "pull-response.body") "{\"error\":{\"code\":\"pull_request_changed\"}}"
    changed <- startTask env (object ["prompt" .= ("hello" :: Text), "repository" .= ("https://github.com/ExampleOrg/Project" :: Text), "pull_request" .= (7 :: Integer)])
    simpleStatus changed `shouldBe` conflict409
    changedBody <- decodeBody changed
    errorCode changedBody `shouldBe` "pull_request_changed"
    writeFile (gatewayDirectory </> "pull-response.status") "200"
    writeFile
      (gatewayDirectory </> "pull-response.body")
      ( "{\"repository_id\":9001,\"pull_request_number\":7,\"pull_request_id\":700,\"state\":\"open\",\"merged\":false,\"draft\":false,\"base_ref\":\"main\",\"base_sha\":\"aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa\","
          <> "\"head_repository_id\":9999,\"head_ref\":\"fork\",\"head_sha\":\"bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb\",\"mergeable\":true,\"mergeable_state\":\"clean\"}"
      )
    mismatch <- startTask env (object ["prompt" .= ("hello" :: Text), "repository" .= ("https://github.com/ExampleOrg/Project" :: Text), "pull_request" .= (7 :: Integer)])
    simpleStatus mismatch `shouldBe` status502
    mismatchBody <- decodeBody mismatch
    errorCode mismatchBody `shouldBe` "github_invalid_response"
    tasks <- getTasks <$> readTVarIO (envStore env)
    tasks `shouldBe` []

  it "rejects pull_request tasks when no gateway is configured" $ withApi $ \env -> do
    response <- startTask env (object ["prompt" .= ("hello" :: Text), "repository" .= ("https://github.com/ExampleOrg/Project" :: Text), "pull_request" .= (7 :: Integer)])
    simpleStatus response `shouldBe` conflict409
    body <- decodeBody response
    errorCode body `shouldBe` "pull_request_unavailable"

  it "does not expose removed GitHub operation routes" $ withApi $ \env -> do
    let tid = either (error . show) id (mkTaskId "task-removed-routes")
        taskPathText suffix = "/v1/tasks/" <> taskIdText tid <> suffix
        taskPathBytes suffix = "/v1/tasks/" <> TE.encodeUtf8 (taskIdText tid) <> suffix
    seedTerminalTask env tid Nothing
    publication <- postPath env (taskPathText "/publications") (object [])
    simpleStatus publication `shouldBe` notFound404
    publicationStatus <- getPath env (taskPathBytes "/publications/publication-task-1-1")
    simpleStatus publicationStatus `shouldBe` notFound404
    publicationsGet <- getPath env (taskPathBytes "/publications")
    simpleStatus publicationsGet `shouldBe` notFound404
    ci <- getPath env (taskPathBytes "/pull-request-ci")
    simpleStatus ci `shouldBe` notFound404
    mergeRequest <- postPath env (taskPathText "/pull-request-merges") (object [])
    simpleStatus mergeRequest `shouldBe` notFound404
    mergeStatus <- getPath env (taskPathBytes "/pull-request-merges/merge-task-1-1")
    simpleStatus mergeStatus `shouldBe` notFound404
    updateRequest <- postPath env (taskPathText "/pull-request-updates") (object [])
    simpleStatus updateRequest `shouldBe` notFound404
    updateStatus <- getPath env (taskPathBytes "/pull-request-updates/update-task-1-1")
    simpleStatus updateStatus `shouldBe` notFound404

  it "validates automatic task publication intent before starting a task" $ withApi $ \env -> do
    missingRepository <- startTask env (object ["prompt" .= ("hello" :: Text), "publication" .= object ["mode" .= ("create_draft_pr" :: Text)]])
    simpleStatus missingRepository `shouldBe` badRequest400
    missingRepositoryBody <- decodeBody missingRepository
    errorCode missingRepositoryBody `shouldBe` "invalid_request"
    invalidMode <- startTask env (object ["prompt" .= ("hello" :: Text), "repository" .= ("https://github.com/ExampleOrg/Project" :: Text), "publication" .= object ["mode" .= ("merge" :: Text)]])
    simpleStatus invalidMode `shouldBe` badRequest400
    withRepo <- startTask env (object ["prompt" .= ("hello" :: Text), "repository" .= ("https://github.com/ExampleOrg/Project" :: Text), "publication" .= object ["mode" .= ("create_draft_pr" :: Text)]])
    simpleStatus withRepo `shouldBe` badRequest400
    withRepoBody <- decodeBody withRepo
    errorCode withRepoBody `shouldBe` "repository_unavailable"

  it "rejects an empty prompt" $ withApi $ \env -> do
    response <- startTask env (object ["prompt" .= ("" :: Text)])
    simpleStatus response `shouldBe` badRequest400

  it "rejects an invalid model" $ withApi $ \env -> do
    response <- startTask env (object ["prompt" .= ("hello" :: Text), "model" .= ("-bad" :: Text)])
    simpleStatus response `shouldBe` badRequest400
    errorBody <- decodeBody response
    errorCode errorBody `shouldBe` "invalid_request"

  it "rejects both repository modes" $ withApi $ \env -> do
    response <-
      startTask env
        (object ["prompt" .= ("hello" :: Text), "repository" .= ("demo" :: Text), "research_repository" .= ("https://github.com/example/repo" :: Text)])
    simpleStatus response `shouldBe` badRequest400
    errorBody <- decodeBody response
    errorCode errorBody `shouldBe` "invalid_request"

  it "rejects read-only research on the local runner" $ withApi $ \env -> do
    response <-
      startTask env
        (object ["prompt" .= ("hello" :: Text), "research_repository" .= ("https://github.com/example/repo" :: Text)])
    simpleStatus response `shouldBe` badRequest400
    errorBody <- decodeBody response
    errorCode errorBody `shouldBe` "research_repository_unavailable"

  it "rejects repository checkout when disabled" $ withApi $ \env -> do
    response <- startTask env (object ["prompt" .= ("hello" :: Text), "repository" .= ("demo" :: Text)])
    simpleStatus response `shouldBe` badRequest400
    errorBody <- decodeBody response
    errorCode errorBody `shouldBe` "repository_unavailable"

  it "rejects a repository outside the allowlist" $ withRepositoryApi $ \env -> do
    response <- startTask env (object ["prompt" .= ("hello" :: Text), "repository" .= ("missing" :: Text)])
    simpleStatus response `shouldBe` badRequest400
    errorBody <- decodeBody response
    errorCode errorBody `shouldBe` "repository_not_allowed"

  it "checks out an allowed repository" $ withRepositoryApi $ \env -> do
    response <- startTask env (object ["prompt" .= ("hello" :: Text), "repository" .= ("demo" :: Text)])
    StartTaskResponse tid <- decodeBody response
    state <- waitForTerminal env tid
    state `shouldBe` "succeeded"
    exists <- doesDirectoryExist (envWorkspaceRoot env </> T.unpack (taskIdText tid) </> ".git")
    exists `shouldBe` True

  it "instructs publication tasks to write a descriptive pull request title and structured body" $ do
    forM_ [("create_pr", False), ("create_draft_pr", True)] $ \(mode, expectDraft) ->
      withRepositoryApi $ \env -> do
        response <-
          startTask env
            ( object
                [ "prompt" .= ("update docs" :: Text)
                , "repository" .= ("demo" :: Text)
                , "publication" .= object ["mode" .= (mode :: Text)]
                ]
            )
        simpleStatus response `shouldBe` accepted202
        StartTaskResponse tid <- decodeBody response
        waitForTerminal env tid `shouldReturn` "succeeded"
        stored <- readTVarIO (envStore env)
        case getTask tid stored of
          Left err -> expectationFailure (show err)
          Right task -> do
            let prompt = taskPrompt (taskSpec task)
                command =
                  "`create-pr --repo OWNER/REPO --head BRANCH --base BASE --title TITLE --body BODY"
                    <> (if expectDraft then " --draft" else "")
                    <> "`"
            prompt `shouldSatisfy` T.isPrefixOf "update docs"
            prompt `shouldSatisfy` T.isInfixOf command
            prompt `shouldSatisfy` T.isInfixOf "Do not use a generic boilerplate title such as `home-agents: task <task-id>`"
            prompt `shouldSatisfy` T.isInfixOf "## Why"
            prompt `shouldSatisfy` T.isInfixOf "## What"
            prompt `shouldSatisfy` T.isInfixOf "## References"
            prompt `shouldSatisfy` T.isInfixOf "Closes #<N>"
            prompt `shouldSatisfy` T.isInfixOf "N/A"
            prompt `shouldSatisfy` T.isInfixOf "verification and tests"
            prompt `shouldSatisfy` T.isInfixOf "--body \"$(cat /tmp/pr-body.md)\""
            T.isInfixOf " --body BODY --draft`" prompt `shouldBe` expectDraft

  it "fails closed and removes the checkout when clone times out" $ withSlowRepositoryApi 100000 $ \env _ -> do
    response <- startTask env (object ["prompt" .= ("hello" :: Text), "repository" .= ("slow" :: Text)])
    simpleStatus response `shouldBe` status500
    errorBody <- decodeBody response
    errorCode errorBody `shouldBe` "repository_clone_failed"
    entries <- listDirectory (envWorkspaceRoot env)
    entries `shouldBe` []

  it "stops a checkout when the request is cancelled" $ withSlowRepositoryApi 30000000 $ \env readyPath ->
    withWorker (void (startTask env (object ["prompt" .= ("hello" :: Text), "repository" .= ("slow" :: Text)]))) $ \worker done -> do
      pid <- waitForPid readyPath
      deadline <- (+ 20) <$> getMonotonicTime
      cancelWorker worker done
      now <- getMonotonicTime
      let remainingMicros = max 0 (round ((deadline - now) * 1000000))
      cleaned <- timeout remainingMicros (waitForCancelled (envWorkspaceRoot env) (fromIntegral pid) deadline)
      case cleaned of
        Nothing -> expectationFailure "cancellation cleanup did not complete before the deadline"
        Just () -> pure ()

  it "observes checkout serialization and slot release with a timing probe" $ withSlowRepositoryApi 30000000 $ \env readyPath ->
    withWorker (void (startTask env (object ["prompt" .= ("first" :: Text), "repository" .= ("slow" :: Text)]))) $ \first firstDone -> do
      _ <- waitForPid readyPath
      withWorker (void (startTask env (object ["prompt" .= ("second" :: Text), "repository" .= ("slow" :: Text)]))) $ \second secondDone -> do
        threadDelay 500000
        during <- lines <$> readFile readyPath
        length during `shouldBe` 1
        cancelWorker first firstDone
        waitForLines readyPath 2
        cancelWorker second secondDone

  it "removes the checkout when task log setup fails" $ withRepositoryApiBrokenLog $ \env -> do
    response <- startTask env (object ["prompt" .= ("hello" :: Text), "repository" .= ("demo" :: Text)])
    simpleStatus response `shouldBe` status500
    errorBody <- decodeBody response
    errorCode errorBody `shouldBe` "internal_error"
    entries <- listDirectory (envWorkspaceRoot env)
    entries `shouldBe` []
    tasks <- getTasks <$> readTVarIO (envStore env)
    length tasks `shouldBe` 1

  it "rolls back an inserted task when shutdown arrives before launch" $ do
    ready <- newEmptyMVar
    release <- newEmptyMVar
    withRepositoryApiHook (\tid -> putMVar ready tid >> takeMVar release) $ \env ->
      withWorker (void (startTask env (object ["prompt" .= ("hello" :: Text), "repository" .= ("demo" :: Text)]))) $ \_ _ -> do
        maybeTid <- timeout 5000000 (takeMVar ready)
        tid <- case maybeTid of
          Nothing -> expectationFailure "startup hook was not reached" >> fail "unreachable"
          Just value -> pure value
        stopped <- timeout 20000000 (shutdownApp env)
        case stopped of
          Nothing -> expectationFailure "shutdown did not complete within 20s"
          Just () -> pure ()
        status <- getTaskStatus env tid
        let taskState = case status of { Object objectValue -> textField "state" objectValue; _ -> Nothing }
        taskState `shouldBe` Just "failed"
        entries <- listDirectory (envWorkspaceRoot env)
        entries `shouldBe` []

  it "rejects a non-positive timeout" $ withApi $ \env -> do
    response <- startTask env (object ["prompt" .= ("hello" :: Text), "resources" .= object ["timeout_seconds" .= (-1 :: Int)]])
    simpleStatus response `shouldBe` badRequest400

  it "rejects unsupported cpu and memory resources" $ withApi $ \env -> do
    cpu <- startTask env (object ["prompt" .= ("hello" :: Text), "resources" .= object ["cpu" .= (1 :: Int)]])
    simpleStatus cpu `shouldBe` badRequest400
    memory <- startTask env (object ["prompt" .= ("hello" :: Text), "resources" .= object ["memory_mib" .= (128 :: Int)]])
    simpleStatus memory `shouldBe` badRequest400
    tasks <- getTasks <$> readTVarIO (envStore env)
    tasks `shouldBe` []

  it "rejects resume of a task with unsupported resources before side effects" $ withResumeApi $ \env _ _ _ -> do
    now <- getCurrentTime
    let tid = either (error . show) id (mkTaskId "task-unsupported")
        aid = either (error . show) id (mkAttemptId "attempt-unsupported")
        client = either (error . show) id (mkClientLabel "test")
        spec = TaskSpec "old task" Nothing Nothing (Just (Resources (Just 1) Nothing Nothing)) Nothing []
        task = newTask tid aid client now spec
    atomically $ modifyTVar' (envStore env) $ \store -> either (error . show) id (insertTask task store)
    before <- readTVarIO (envStore env)
    response <- postPath env ("/v1/tasks/" <> taskIdText tid <> "/resume") (object [])
    simpleStatus response `shouldBe` badRequest400
    after <- readTVarIO (envStore env)
    after `shouldBe` before

  it "accepts a timeout above the UI guardrail" $ withApi $ \env -> do
    response <- startTask env (object ["prompt" .= ("hello" :: Text), "resources" .= object ["timeout_seconds" .= (86401 :: Int)]])
    simpleStatus response `shouldBe` accepted202

  it "starts a task and returns terminal status" $ withApi $ \env -> do
    response <- startTask env (object ["prompt" .= ("hello" :: Text)])
    simpleStatus response `shouldBe` accepted202
    StartTaskResponse tid <- decodeBody response
    state <- waitForTerminal env tid
    state `shouldBe` "succeeded"

  it "persists completed task metadata for a later restart" $ withPersistedApi $ \env -> do
    response <- startTask env (object ["prompt" .= ("hello" :: Text)])
    StartTaskResponse tid <- decodeBody response
    state <- waitForTerminal env tid
    state `shouldBe` "succeeded"
    case envPersistence env of
      Nothing -> expectationFailure "persistence is not configured"
      Just persistence -> do
        loaded <- loadPersistedStore persistence
        case loaded of
          Left err -> expectationFailure (show err)
          Right store -> getTask tid store `shouldSatisfy` isRight

  it "returns 409 when cancelling a terminal task" $ withApi $ \env -> do
    response <- startTask env (object ["prompt" .= ("hello" :: Text)])
    StartTaskResponse tid <- decodeBody response
    _ <- waitForTerminal env tid
    cancelResponse <- postPath env ("/v1/tasks/" <> taskIdText tid <> "/cancel") (object [])
    simpleStatus cancelResponse `shouldBe` conflict409
    statusMessage (simpleStatus cancelResponse) `shouldBe` "Conflict"
    status <- getTaskStatus env tid
    let expectedAttempt = case status of { Object objectValue -> textField "attempt_id" objectValue; _ -> Nothing }
    expectedAttempt `shouldSatisfy` maybe False (const True)
    errorBody <- decodeBody cancelResponse
    errorCode errorBody `shouldBe` "task_not_cancellable"
    case errorDetails errorBody of
      Object details -> do
        textField "task_id" details `shouldBe` Just (taskIdText tid)
        textField "attempt_id" details `shouldBe` expectedAttempt
        textField "state" details `shouldBe` Just "succeeded"
      _ -> expectationFailure "missing conflict details"

  it "records the client label" $ withApi $ \env -> do
    response <- startTaskWithClient env "codex" (object ["prompt" .= ("hello" :: Text)])
    StartTaskResponse tid <- decodeBody response
    state <- waitForTerminal env tid
    state `shouldBe` "succeeded"
    status <- getTaskStatus env tid
    clientLabel status `shouldBe` Just "codex"
    logs <- getLogs env tid
    LogsResponse entries _ <- decodeBody logs
    map logMessage entries `shouldSatisfy` any (T.isInfixOf "client=codex")

  it "returns 404 for an unknown task" $ withApi $ \env -> do
    response <- getPath env "/v1/tasks/task-unknown"
    simpleStatus response `shouldBe` notFound404
    errorBody <- decodeBody response
    errorCode errorBody `shouldBe` "task_not_found"
    statusMessage (simpleStatus response) `shouldBe` "Not Found"

  it "resumes a local task with the same Pi session" $ withResumeApi $ \env sessionRoot argsPath releasePath -> do
    response <- startTask env (object ["prompt" .= ("fix" :: Text)])
    StartTaskResponse tid <- decodeBody response
    waitForTerminal env tid `shouldReturn` "succeeded"
    writeFile releasePath ""
    resumed <- postPath env ("/v1/tasks/" <> taskIdText tid <> "/resume") (object [])
    simpleStatus resumed `shouldBe` accepted202
    ResumeTaskResponse resumedTask _resumedAttempt state <- decodeBody resumed
    resumedTask `shouldBe` tid
    state `shouldBe` Queued
    waitForTerminal env tid `shouldReturn` "succeeded"
    stored <- readTVarIO (envStore env)
    case getTask tid stored of
      Left err -> expectationFailure (show err)
      Right task -> length (NE.toList (taskAttempts task)) `shouldBe` 2
    args <- lines <$> readFile argsPath
    length args `shouldSatisfy` (>= 2)
    let expectedSession = "--session " <> sessionRoot </> T.unpack (taskIdText tid) </> "session.jsonl"
        secondArgs = last args
    secondArgs `shouldSatisfy` isInfixOf expectedSession
    secondArgs `shouldSatisfy` isInfixOf "Continue the previous task from where it stopped."
    doesFileExist (sessionRoot </> T.unpack (taskIdText tid) </> "session.jsonl") `shouldReturn` True
    doesFileExist (envWorkspaceRoot env </> ".session-marker-seen") `shouldReturn` True

  it "accepts an additional instruction in the same Pi session" $ withResumeApi $ \env sessionRoot argsPath releasePath -> do
    response <- startTask env (object ["prompt" .= ("fix" :: Text)])
    StartTaskResponse tid <- decodeBody response
    waitForTerminal env tid `shouldReturn` "succeeded"
    writeFile releasePath ""
    sent <- postPath env ("/v1/tasks/" <> taskIdText tid <> "/messages") (object ["prompt" .= ("Improve the tests" :: Text)])
    simpleStatus sent `shouldBe` accepted202
    ResumeTaskResponse sentTask sentAttempt state <- decodeBody sent
    sentTask `shouldBe` tid
    state `shouldBe` Queued
    waitForTerminal env tid `shouldReturn` "succeeded"
    args <- lines <$> readFile argsPath
    let expectedSession = "--session " <> sessionRoot </> T.unpack (taskIdText tid) </> "session.jsonl"
        sentArgs = last args
    sentArgs `shouldSatisfy` isInfixOf expectedSession
    sentArgs `shouldSatisfy` isInfixOf "Improve the tests"
    stored <- readTVarIO (envStore env)
    case getTask tid stored of
      Left err -> expectationFailure (show err)
      Right task -> do
        attemptPrompt (currentAttempt task) `shouldBe` Just "Improve the tests"
        findAttempt sentAttempt task `shouldSatisfy` maybe False (\attempt -> attemptPrompt attempt == Just "Improve the tests")


  it "interrupts a running task with an additional instruction" $ withResumeApi $ \env _ _ _ -> do
    started <- startTask env (object ["prompt" .= ("Continue original" :: Text)])
    StartTaskResponse tid <- decodeBody started
    waitForFile (envWorkspaceRoot env </> ".resume-ready")
    sent <- postPath env ("/v1/tasks/" <> taskIdText tid <> "/messages") (object ["prompt" .= ("Interrupt now" :: Text)])
    simpleStatus sent `shouldBe` accepted202
    ResumeTaskResponse _ sentAttempt state <- decodeBody sent
    state `shouldBe` Queued
    waitForTerminal env tid `shouldReturn` "succeeded"
    stored <- readTVarIO (envStore env)
    case getTask tid stored of
      Left err -> expectationFailure (show err)
      Right task -> do
        let attempts = NE.toList (taskAttempts task)
        length attempts `shouldBe` 2
        attemptState (head attempts) `shouldBe` Cancelled
        attemptPrompt (currentAttempt task) `shouldBe` Just "Interrupt now"
        findAttempt sentAttempt task `shouldSatisfy` maybe False (\attempt -> attemptPrompt attempt == Just "Interrupt now")

  it "does not let a concurrent instruction cancel the newly started attempt" $ withResumeApi $ \env _ _ releasePath -> do
    started <- startTask env (object ["prompt" .= ("Continue original" :: Text)])
    StartTaskResponse tid <- decodeBody started
    waitForFile (envWorkspaceRoot env </> ".resume-ready")
    arrived <- newIORef (0 :: Int)
    gate <- newEmptyMVar
    let barrier _ = do
          count <- atomicModifyIORef' arrived (\value -> let next = value + 1 in (next, next))
          when (count == 2) (putMVar gate ())
          readMVar gate
        env' = env { envBeforeMessageLock = barrier }
    first <- newEmptyMVar
    second <- newEmptyMVar
    _ <- forkIO (postPath env' ("/v1/tasks/" <> taskIdText tid <> "/messages") (object ["prompt" .= ("Continue interrupt one" :: Text)]) >>= putMVar first)
    _ <- forkIO (postPath env' ("/v1/tasks/" <> taskIdText tid <> "/messages") (object ["prompt" .= ("Continue interrupt two" :: Text)]) >>= putMVar second)
    firstResponse <- timeout 5000000 (takeMVar first)
    secondResponse <- timeout 5000000 (takeMVar second)
    writeFile releasePath ""
    case (firstResponse, secondResponse) of
      (Just one, Just two) -> sort (map simpleStatus [one, two]) `shouldBe` [accepted202, conflict409]
      _ -> expectationFailure "the concurrent interrupts did not both complete"
    waitForTerminal env tid `shouldReturn` "succeeded"
    stored <- readTVarIO (envStore env)
    case getTask tid stored of
      Left err -> expectationFailure (show err)
      Right task -> length (NE.toList (taskAttempts task)) `shouldBe` 2

  it "uses the selected model for an additional instruction" $ withResumeApi $ \env _ argsPath releasePath -> do
    response <- startTask env (object ["prompt" .= ("fix" :: Text)])
    StartTaskResponse tid <- decodeBody response
    waitForTerminal env tid `shouldReturn` "succeeded"
    writeFile releasePath ""
    sent <- postPath env ("/v1/tasks/" <> taskIdText tid <> "/messages") (object ["prompt" .= ("Improve the tests" :: Text), "model" .= ("test/selected" :: Text)])
    simpleStatus sent `shouldBe` accepted202
    waitForTerminal env tid `shouldReturn` "succeeded"
    args <- lines <$> readFile argsPath
    last args `shouldSatisfy` isInfixOf "--model test/selected"

  it "rejects a model override for an nspawn resume" $ withNspawnResumeApi $ \env -> do
    response <- startTask env (object ["prompt" .= ("fix" :: Text)])
    StartTaskResponse tid <- decodeBody response
    waitForTerminal env tid `shouldReturn` "succeeded"
    sent <- postPath env ("/v1/tasks/" <> taskIdText tid <> "/messages") (object ["prompt" .= ("next" :: Text), "model" .= ("test/selected" :: Text)])
    simpleStatus sent `shouldBe` conflict409
    errorBody <- decodeBody sent
    errorCode errorBody `shouldBe` "model_override_unavailable"


  it "rejects an nspawn follow-up that exceeds the helper line limit before appending an attempt" $ withNspawnResumeApi $ \env -> do
    response <- startTask env (object ["prompt" .= ("fix" :: Text)])
    StartTaskResponse tid <- decodeBody response
    waitForTerminal env tid `shouldReturn` "succeeded"
    let tooLarge = T.replicate 70000 "x"
    sent <- postPath env ("/v1/tasks/" <> taskIdText tid <> "/messages") (object ["prompt" .= tooLarge])
    simpleStatus sent `shouldBe` badRequest400
    errorBody <- decodeBody sent
    errorCode errorBody `shouldBe` "prompt_too_large"
    stored <- readTVarIO (envStore env)
    case getTask tid stored of
      Left err -> expectationFailure (show err)
      Right task -> length (NE.toList (taskAttempts task)) `shouldBe` 1

  it "checks the actual nspawn generation before appending an oversized follow-up" $
    withNspawnResumeApiWithGeneration True (10 ^ 1000) $ \env -> do
      response <- startTask env (object ["prompt" .= ("fix" :: Text)])
      StartTaskResponse tid <- decodeBody response
      waitForTerminal env tid `shouldReturn` "succeeded"
      let nearLimit = T.replicate 65000 "x"
      sent <- postPath env ("/v1/tasks/" <> taskIdText tid <> "/messages") (object ["prompt" .= nearLimit])
      simpleStatus sent `shouldBe` badRequest400
      errorBody <- decodeBody sent
      errorCode errorBody `shouldBe` "prompt_too_large"
      stored <- readTVarIO (envStore env)
      case getTask tid stored of
        Left err -> expectationFailure (show err)
        Right task -> length (NE.toList (taskAttempts task)) `shouldBe` 1
      waitForTerminal env tid `shouldReturn` "succeeded"

  it "rejects nspawn resume when the stopped generation changes before the claim" $
    withNspawnResumeStatusSequenceApi True [Right (Just 1), Right (Just 2)] $ \env -> do
      response <- startTask env (object ["prompt" .= ("fix" :: Text)])
      StartTaskResponse tid <- decodeBody response
      waitForTerminal env tid `shouldReturn` "succeeded"
      sent <- postPath env ("/v1/tasks/" <> taskIdText tid <> "/resume") (object [])
      simpleStatus sent `shouldBe` conflict409
      errorBody <- decodeBody sent
      errorCode errorBody `shouldBe` "generation_mismatch"
      stored <- readTVarIO (envStore env)
      case getTask tid stored of
        Left err -> expectationFailure (show err)
        Right task -> do
          length (NE.toList (taskAttempts task)) `shouldBe` 2
          attemptState (currentAttempt task) `shouldBe` Failed

  it "does not append an attempt when nspawn preflight cannot confirm a stopped generation" $ do
    forM_
      [ (Left "resume_state_unreadable", "resume_state_unreadable")
      , (Right Nothing, "resume_not_stopped")
      ]
      $ \(statusResult, expectedCode) ->
        withNspawnResumeStatusApi True statusResult $ \env -> do
          response <- startTask env (object ["prompt" .= ("fix" :: Text)])
          StartTaskResponse tid <- decodeBody response
          waitForTerminal env tid `shouldReturn` "succeeded"
          sent <- postPath env ("/v1/tasks/" <> taskIdText tid <> "/resume") (object [])
          simpleStatus sent `shouldBe` conflict409
          errorBody <- decodeBody sent
          errorCode errorBody `shouldBe` expectedCode
          stored <- readTVarIO (envStore env)
          case getTask tid stored of
            Left err -> expectationFailure (show err)
            Right task -> do
              length (NE.toList (taskAttempts task)) `shouldBe` 1
              attemptPrompt (currentAttempt task) `shouldBe` Just "fix"
          waitForTerminal env tid `shouldReturn` "succeeded"

  it "rejects an empty additional instruction" $ withApi $ \env -> do
    response <- startTask env (object ["prompt" .= ("fix" :: Text)])
    StartTaskResponse tid <- decodeBody response
    waitForTerminal env tid `shouldReturn` "succeeded"
    sent <- postPath env ("/v1/tasks/" <> taskIdText tid <> "/messages") (object ["prompt" .= ("  " :: Text)])
    simpleStatus sent `shouldBe` badRequest400
    errorBody <- decodeBody sent
    errorCode errorBody `shouldBe` "invalid_request"

  it "resumes an nspawn task through helper hooks" $ withNspawnResumeApi $ \env -> do
    response <- startTask env (object ["prompt" .= ("fix" :: Text)])
    StartTaskResponse tid <- decodeBody response
    waitForTerminal env tid `shouldReturn` "succeeded"
    resumed <- postPath env ("/v1/tasks/" <> taskIdText tid <> "/resume") (object [])
    simpleStatus resumed `shouldBe` accepted202
    waitForTerminal env tid `shouldReturn` "succeeded"

  it "rejects an oversized nspawn interrupt before cancelling the running task" $ withNspawnMessageApi $ \env _ -> do
    now <- getCurrentTime
    let tid = either (error . show) id (mkTaskId "task-nspawn-large")
        aid = either (error . show) id (mkAttemptId "attempt-nspawn-large")
        client = either (error . show) id (mkClientLabel "test")
        spec = TaskSpec "fix" Nothing Nothing Nothing Nothing []
        task = newTask tid aid client now spec
    atomically $ modifyTVar' (envStore env) $ \store ->
      let inserted = either (error . show) id (insertTask task store)
          dispatched = either (error . show) id (applyTaskEvent now tid Dispatch inserted)
       in either (error . show) id (applyTaskEvent now tid AgentReady dispatched)
    let tooLarge = T.replicate 70000 "x"
    sent <- postPath env ("/v1/tasks/" <> taskIdText tid <> "/messages") (object ["prompt" .= tooLarge])
    simpleStatus sent `shouldBe` badRequest400
    errorBody <- decodeBody sent
    errorCode errorBody `shouldBe` "prompt_too_large"
    stored <- readTVarIO (envStore env)
    case getTask tid stored of
      Left err -> expectationFailure (show err)
      Right storedTask -> attemptState (currentAttempt storedTask) `shouldBe` Running

  it "passes an additional instruction to an nspawn resume" $ withNspawnMessageApi $ \env startedPrompt -> do
    response <- startTask env (object ["prompt" .= ("fix" :: Text)])
    StartTaskResponse tid <- decodeBody response
    waitForTerminal env tid `shouldReturn` "succeeded"
    sent <- postPath env ("/v1/tasks/" <> taskIdText tid <> "/messages") (object ["prompt" .= ("Improve nspawn tests" :: Text)])
    simpleStatus sent `shouldBe` accepted202
    waitForTerminal env tid `shouldReturn` "succeeded"
    readIORef startedPrompt `shouldReturn` Just "Improve nspawn tests"
    stored <- readTVarIO (envStore env)
    case getTask tid stored of
      Left err -> expectationFailure (show err)
      Right task -> attemptPrompt (currentAttempt task) `shouldBe` Just "Improve nspawn tests"

  it "allows only one of resume and an additional instruction to start an attempt" $ withResumeApi $ \env _ _ releasePath -> do
    response <- startTask env (object ["prompt" .= ("fix" :: Text)])
    StartTaskResponse tid <- decodeBody response
    waitForTerminal env tid `shouldReturn` "succeeded"
    first <- newEmptyMVar
    second <- newEmptyMVar
    _ <- forkIO (postPath env ("/v1/tasks/" <> taskIdText tid <> "/resume") (object []) >>= putMVar first)
    _ <- forkIO (postPath env ("/v1/tasks/" <> taskIdText tid <> "/messages") (object ["prompt" .= ("Continue next" :: Text)]) >>= putMVar second)
    firstResponse <- timeout 5000000 (takeMVar first)
    secondResponse <- timeout 5000000 (takeMVar second)
    writeFile releasePath ""
    case (firstResponse, secondResponse) of
      (Just one, Just two) -> sort (map simpleStatus [one, two]) `shouldBe` [accepted202, conflict409]
      _ -> expectationFailure "the concurrent requests did not both complete"
    waitForTerminal env tid `shouldReturn` "succeeded"
    stored <- readTVarIO (envStore env)
    case getTask tid stored of
      Left err -> expectationFailure (show err)
      Right task -> length (NE.toList (taskAttempts task)) `shouldBe` 2

  it "reserves a runner slot before starting an nspawn resume" $ withNspawnResumeSlotApi $ \env starts readyPath slotWait -> do
    first <- startTask env (object ["prompt" .= ("fix" :: Text)])
    StartTaskResponse firstId <- decodeBody first
    waitForTerminal env firstId `shouldReturn` "succeeded"
    second <- startTask env (object ["prompt" .= ("block" :: Text)])
    StartTaskResponse secondId <- decodeBody second
    waitForFile readyPath
    resumed <- newEmptyMVar
    _ <- forkIO (postPath env ("/v1/tasks/" <> taskIdText firstId <> "/resume") (object []) >>= putMVar resumed)
    waited <- timeout 3000000 (takeMVar slotWait)
    case waited of
      Nothing -> expectationFailure "resume did not reach slot acquisition"
      Just () -> readIORef starts `shouldReturn` 0
    _ <- postPath env ("/v1/tasks/" <> taskIdText secondId <> "/cancel") (object [])
    completed <- timeout 3000000 (takeMVar resumed)
    case completed of
      Nothing -> expectationFailure "resume did not complete after releasing the blocker"
      Just response -> simpleStatus response `shouldBe` accepted202
    readIORef starts `shouldReturn` 1
    waitForTerminal env firstId `shouldReturn` "succeeded"

  it "releases the runner slot after an unknown resume start" $ withNspawnResumeStartFailureApi $ \env -> do
    first <- startTask env (object ["prompt" .= ("fix" :: Text)])
    StartTaskResponse firstId <- decodeBody first
    waitForTerminal env firstId `shouldReturn` "succeeded"
    resumed <- postPath env ("/v1/tasks/" <> taskIdText firstId <> "/resume") (object [])
    simpleStatus resumed `shouldBe` conflict409
    errorBody <- decodeBody resumed
    errorCode errorBody `shouldBe` "resume_launch_unknown"
    second <- startTask env (object ["prompt" .= ("fix" :: Text)])
    StartTaskResponse secondId <- decodeBody second
    timeout 3000000 (waitForTerminal env secondId) `shouldReturn` Just "succeeded"

  it "preserves a pending attempt when the resume claim reply is lost" $ withNspawnResumeClaimFailureApi $ \env -> do
    first <- startTask env (object ["prompt" .= ("fix" :: Text)])
    StartTaskResponse firstId <- decodeBody first
    waitForTerminal env firstId `shouldReturn` "succeeded"
    resumed <- postPath env ("/v1/tasks/" <> taskIdText firstId <> "/resume") (object [])
    simpleStatus resumed `shouldBe` conflict409
    errorBody <- decodeBody resumed
    errorCode errorBody `shouldBe` "resume_claim_unknown"
    stored <- readTVarIO (envStore env)
    case getTask firstId stored of
      Left err -> expectationFailure (show err)
      Right task -> do
        length (NE.toList (taskAttempts task)) `shouldBe` 2
        attemptStep (currentAttempt task) `shouldBe` Just "resume_launch"

  it "preserves an in-flight nspawn resume through shutdown" $ withNspawnResumeShutdownApi $ \env started -> do
    first <- startTask env (object ["prompt" .= ("fix" :: Text)])
    StartTaskResponse firstId <- decodeBody first
    waitForTerminal env firstId `shouldReturn` "succeeded"
    resumed <- newEmptyMVar
    _ <- forkIO (void (try (postPath env ("/v1/tasks/" <> taskIdText firstId <> "/resume") (object [])) :: IO (Either IOException SResponse)) >> putMVar resumed ())
    takeMVar started
    shutdownApp env
    stored <- readTVarIO (envStore env)
    case getTask firstId stored of
      Left err -> expectationFailure (show err)
      Right task -> do
        length (NE.toList (taskAttempts task)) `shouldBe` 2
        attemptState (currentAttempt task) `shouldBe` Queued
        attemptStep (currentAttempt task) `shouldBe` Just "resume_launch"
    _ <- timeout 3000000 (takeMVar resumed)
    pure ()

  it "rejects resume on a runner that does not support it" $ withApi $ \env -> do
    response <- startTask env (object ["prompt" .= ("fix" :: Text)])
    StartTaskResponse tid <- decodeBody response
    waitForTerminal env tid `shouldReturn` "succeeded"
    resumed <- postPath env ("/v1/tasks/" <> taskIdText tid <> "/resume") (object [])
    simpleStatus resumed `shouldBe` status501
    errorBody <- decodeBody resumed
    errorCode errorBody `shouldBe` "resume_unavailable"

  it "rejects nspawn resume when runner support is disabled" $ withNspawnResumeApiWith False $ \env -> do
    response <- startTask env (object ["prompt" .= ("fix" :: Text)])
    StartTaskResponse tid <- decodeBody response
    waitForTerminal env tid `shouldReturn` "succeeded"
    resumed <- postPath env ("/v1/tasks/" <> taskIdText tid <> "/resume") (object [])
    simpleStatus resumed `shouldBe` status501
    errorBody <- decodeBody resumed
    errorCode errorBody `shouldBe` "resume_unavailable"

  it "rejects resume of an interrupted task without verified cleanup" $ withResumeApi $ \env _ _ releasePath -> do
    response <- startTask env (object ["prompt" .= ("fix" :: Text)])
    StartTaskResponse tid <- decodeBody response
    waitForTerminal env tid `shouldReturn` "succeeded"
    writeFile releasePath ""
    stored <- readTVarIO (envStore env)
    case getTask tid stored of
      Left err -> expectationFailure (show err)
      Right task -> do
        let interrupted = (currentAttempt task) { attemptState = Interrupted }
            updated = task { taskAttempts = NE.fromList [interrupted] }
        atomically $ modifyTVar' (envStore env) (publishTask updated)
    resumed <- postPath env ("/v1/tasks/" <> taskIdText tid <> "/resume") (object [])
    simpleStatus resumed `shouldBe` conflict409
    errorBody <- decodeBody resumed
    errorCode errorBody `shouldBe` "resume_interrupted_unverified"
    after <- readTVarIO (envStore env)
    case getTask tid after of
      Left err -> expectationFailure (show err)
      Right task -> length (NE.toList (taskAttempts task)) `shouldBe` 1

  it "rejects resume when only an unrelated Pi session exists" $ withResumeApi $ \env sessionRoot _ releasePath -> do
    response <- startTask env (object ["prompt" .= ("fix" :: Text)])
    StartTaskResponse tid <- decodeBody response
    waitForTerminal env tid `shouldReturn` "succeeded"
    writeFile releasePath ""
    let sessionDirectory = sessionRoot </> T.unpack (taskIdText tid)
    removeFile (sessionDirectory </> "session.jsonl")
    writeFile (sessionDirectory </> "unrelated.jsonl") "{\"type\":\"session\",\"version\":3,\"id\":\"task-other\",\"cwd\":\"/tmp\"}\n"
    resumed <- postPath env ("/v1/tasks/" <> taskIdText tid <> "/resume") (object [])
    simpleStatus resumed `shouldBe` conflict409
    errorBody <- decodeBody resumed
    errorCode errorBody `shouldBe` "resume_session_missing"
    after <- readTVarIO (envStore env)
    case getTask tid after of
      Left err -> expectationFailure (show err)
      Right task -> length (NE.toList (taskAttempts task)) `shouldBe` 1

  it "ignores non-regular and oversized session entries" $ withResumeApi $ \env sessionRoot _ releasePath -> do
    response <- startTask env (object ["prompt" .= ("fix" :: Text)])
    StartTaskResponse tid <- decodeBody response
    waitForTerminal env tid `shouldReturn` "succeeded"
    writeFile releasePath ""
    let sessionDirectory = sessionRoot </> T.unpack (taskIdText tid)
    createNamedPipe (sessionDirectory </> "000-fifo.jsonl") 0o600
    writeFile (sessionDirectory </> "001-large.jsonl") (replicate 8192 'x')
    resumed <- timeout 2000000 (postPath env ("/v1/tasks/" <> taskIdText tid <> "/resume") (object []))
    case resumed of
      Nothing -> expectationFailure "resume blocked on a non-regular or oversized session entry"
      Just responseValue -> do
        simpleStatus responseValue `shouldBe` accepted202
        waitForTerminal env tid `shouldReturn` "succeeded"

  it "accepts a matching session header with the newline at the 4096-byte cap" $ withResumeApi $ \env sessionRoot argsPath releasePath -> do
    response <- startTask env (object ["prompt" .= ("fix" :: Text)])
    StartTaskResponse tid <- decodeBody response
    waitForTerminal env tid `shouldReturn` "succeeded"
    writeFile releasePath ""
    let sessionDirectory = sessionRoot </> T.unpack (taskIdText tid)
    cwd <- canonicalizePath (envWorkspaceRoot env)
    removeFile (sessionDirectory </> "session.jsonl")
    let header = BL.toStrict (encode (object ["type" .= ("session" :: Text), "id" .= taskIdText tid, "cwd" .= cwd]))
    BS.writeFile (sessionDirectory </> "session.jsonl") (header <> BS.replicate (4095 - BS.length header) 32 <> "\n")
    resumed <- timeout 2000000 (postPath env ("/v1/tasks/" <> taskIdText tid <> "/resume") (object []))
    case resumed of
      Nothing -> expectationFailure "resume timed out at the header cap boundary"
      Just responseValue -> do
        simpleStatus responseValue `shouldBe` accepted202
        waitForTerminal env tid `shouldReturn` "succeeded"
    args <- lines <$> readFile argsPath
    length args `shouldBe` 2

  it "rejects a matching session header whose newline is beyond the 4096-byte cap" $ withResumeApi $ \env sessionRoot argsPath releasePath -> do
    response <- startTask env (object ["prompt" .= ("fix" :: Text)])
    StartTaskResponse tid <- decodeBody response
    waitForTerminal env tid `shouldReturn` "succeeded"
    writeFile releasePath ""
    let sessionDirectory = sessionRoot </> T.unpack (taskIdText tid)
    cwd <- canonicalizePath (envWorkspaceRoot env)
    removeFile (sessionDirectory </> "session.jsonl")
    let header = BL.toStrict (encode (object ["type" .= ("session" :: Text), "id" .= taskIdText tid, "cwd" .= cwd]))
    BS.writeFile (sessionDirectory </> "session.jsonl") (header <> BS.replicate (4096 - BS.length header) 32 <> "\n")
    resumed <- timeout 2000000 (postPath env ("/v1/tasks/" <> taskIdText tid <> "/resume") (object []))
    case resumed of
      Nothing -> expectationFailure "resume blocked on an oversized session header"
      Just responseValue -> do
        simpleStatus responseValue `shouldBe` conflict409
        errorBody <- decodeBody responseValue
        errorCode errorBody `shouldBe` "resume_session_missing"
    after <- readTVarIO (envStore env)
    case getTask tid after of
      Left err -> expectationFailure (show err)
      Right task -> length (NE.toList (taskAttempts task)) `shouldBe` 1
    args <- lines <$> readFile argsPath
    length args `shouldBe` 1


  it "rejects resume when the task workspace is missing" $ withResumeApi $ \env _ _ releasePath -> do
    response <- startTask env (object ["prompt" .= ("fix" :: Text)])
    StartTaskResponse tid <- decodeBody response
    waitForTerminal env tid `shouldReturn` "succeeded"
    writeFile releasePath ""
    removeDirectoryRecursive (envWorkspaceRoot env)
    resumed <- postPath env ("/v1/tasks/" <> taskIdText tid <> "/resume") (object [])
    simpleStatus resumed `shouldBe` conflict409
    errorBody <- decodeBody resumed
    errorCode errorBody `shouldBe` "resume_workspace_missing"

  it "rejects resume when the task session is missing" $ withResumeApi $ \env sessionRoot _ releasePath -> do
    response <- startTask env (object ["prompt" .= ("fix" :: Text)])
    StartTaskResponse tid <- decodeBody response
    waitForTerminal env tid `shouldReturn` "succeeded"
    writeFile releasePath ""
    removeDirectoryRecursive (sessionRoot </> T.unpack (taskIdText tid))
    resumed <- postPath env ("/v1/tasks/" <> taskIdText tid <> "/resume") (object [])
    simpleStatus resumed `shouldBe` conflict409
    errorBody <- decodeBody resumed
    errorCode errorBody `shouldBe` "resume_session_missing"

  it "allows only one concurrent resume" $ withResumeApi $ \env _ _ releasePath -> do
    response <- startTask env (object ["prompt" .= ("fix" :: Text)])
    StartTaskResponse tid <- decodeBody response
    waitForTerminal env tid `shouldReturn` "succeeded"
    let path = "/v1/tasks/" <> taskIdText tid <> "/resume"
    firstVar <- newEmptyMVar
    secondVar <- newEmptyMVar
    _ <- forkIO (postPath env path (object []) >>= putMVar firstVar)
    _ <- forkIO (postPath env path (object []) >>= putMVar secondVar)
    first <- takeMVar firstVar
    second <- takeMVar secondVar
    sort (map simpleStatus [first, second]) `shouldBe` [accepted202, conflict409]
    writeFile releasePath ""
    waitForTerminal env tid `shouldReturn` "succeeded"
    stored <- readTVarIO (envStore env)
    case getTask tid stored of
      Left err -> expectationFailure (show err)
      Right task -> length (NE.toList (taskAttempts task)) `shouldBe` 2

  it "fails the resumed attempt when the pre-launch hook throws" $ withResumeApi $ \env _ _ releasePath -> do
    calls <- newIORef (0 :: Int)
    let hook _ = do
          call <- atomicModifyIORef' calls (\value -> (value + 1, value + 1))
          when (call == 2) (ioError (userError "resume hook failed"))
    response <- startTask (env { envBeforeLaunch = hook }) (object ["prompt" .= ("fix" :: Text)])
    StartTaskResponse tid <- decodeBody response
    waitForTerminal env tid `shouldReturn` "succeeded"
    writeFile releasePath ""
    _ <- try (postPath (env { envBeforeLaunch = hook }) ("/v1/tasks/" <> taskIdText tid <> "/resume") (object [])) :: IO (Either IOException SResponse)
    waitForTerminal env tid `shouldReturn` "failed"
    stored <- readTVarIO (envStore env)
    case getTask tid stored of
      Left err -> expectationFailure (show err)
      Right task -> do
        length (NE.toList (taskAttempts task)) `shouldBe` 2
        attemptState (currentAttempt task) `shouldBe` Failed

  it "fails the resumed attempt when launch fails" $ withResumeLaunchFailureApi $ \env -> do
    response <- startTask env (object ["prompt" .= ("fix" :: Text)])
    StartTaskResponse tid <- decodeBody response
    waitForTerminal env tid `shouldReturn` "succeeded"
    resumed <- postPath env ("/v1/tasks/" <> taskIdText tid <> "/resume") (object [])
    simpleStatus resumed `shouldBe` accepted202
    waitForTerminal env tid `shouldReturn` "failed"
    stored <- readTVarIO (envStore env)
    case getTask tid stored of
      Left err -> expectationFailure (show err)
      Right task -> do
        length (NE.toList (taskAttempts task)) `shouldBe` 2
        let attempt = currentAttempt task
        attemptState attempt `shouldBe` Failed
        attemptReason attempt `shouldBe` Just StartupError

  it "returns 404 when cancelling an unknown task" $ withApi $ \env -> do
    response <- postPath env "/v1/tasks/task-unknown/cancel" (object [])
    simpleStatus response `shouldBe` notFound404
    errorBody <- decodeBody response
    errorCode errorBody `shouldBe` "task_not_found"

  it "returns 404 when reading logs for an unknown task" $ withApi $ \env -> do
    response <- getPath env "/v1/tasks/task-unknown/logs"
    simpleStatus response `shouldBe` notFound404
    errorBody <- decodeBody response
    errorCode errorBody `shouldBe` "task_not_found"

  it "rejects an invalid Host header" $ withApi $ \env -> do
    response <- getPathWithHost env "/healthz" "attacker.example:8080"
    simpleStatus response `shouldBe` badRequest400
    errorBody <- decodeBody response
    errorCode errorBody `shouldBe` "invalid_host"

  it "accepts the IPv6 loopback Host header" $ withApi $ \env -> do
    response <- getPathWithHost env "/healthz" "[::1]:8080"
    simpleStatus response `shouldBe` ok200

  it "rejects a Host header with invalid UTF-8" $ withApi $ \env -> do
    response <- getPathWithHost env "/healthz" (BS.pack [0xff, 0xfe])
    simpleStatus response `shouldBe` badRequest400
    errorBody <- decodeBody response
    errorCode errorBody `shouldBe` "invalid_host"

  it "rejects loopback Host headers when bound to a non-loopback address" $ withApiWithConfig "0.0.0.0" [] $ \env -> do
    forM_ ["127.0.0.1:8080", "localhost:8080", "[::1]:8080"] $ \host -> do
      response <- getPathWithHost env "/healthz" host
      simpleStatus response `shouldBe` badRequest400
      errorBody <- decodeBody response
      errorCode errorBody `shouldBe` "invalid_host"

  it "accepts explicitly configured loopback Host headers on a non-loopback bind" $ withApiWithConfig "0.0.0.0" ["127.0.0.1:8080"] $ \env -> do
    response <- getPathWithHost env "/healthz" "127.0.0.1:8080"
    simpleStatus response `shouldBe` ok200

  it "accepts configured non-loopback Host headers" $ withApiWithConfig "0.0.0.0" ["home-agents.test:8080"] $ \env -> do
    response <- getPathWithHost env "/healthz" "home-agents.test:8080"
    simpleStatus response `shouldBe` ok200

  it "returns 200 when cancelling a queued task" $ withApi $ \env -> do
    first <- startTask env (object ["prompt" .= ("slow" :: Text)])
    StartTaskResponse firstId <- decodeBody first
    waitForFile (envWorkspaceRoot env </> ".ready")
    second <- startTask env (object ["prompt" .= ("slow" :: Text)])
    StartTaskResponse secondId <- decodeBody second
    cancelResponse <- postPath env ("/v1/tasks/" <> taskIdText secondId <> "/cancel") (object [])
    simpleStatus cancelResponse `shouldBe` ok200
    state <- waitForTerminal env secondId
    state `shouldBe` "cancelled"
    writeFile (envWorkspaceRoot env </> ".release") ""
    _ <- postPath env ("/v1/tasks/" <> taskIdText firstId <> "/cancel") (object [])
    pure ()

  it "stops accepting tasks after shutdown" $ withApi $ \env -> do
    response <- startTask env (object ["prompt" .= ("slow" :: Text)])
    StartTaskResponse tid <- decodeBody response
    _ <- waitForState env tid "running"
    shutdownApp env
    rejected <- startTask env (object ["prompt" .= ("hello" :: Text)])
    simpleStatus rejected `shouldBe` status503
    errorBody <- decodeBody rejected
    errorCode errorBody `shouldBe` "unavailable"

  it "rejects an oversized request body" $ withApi $ \env -> do
    response <- postPath env "/v1/tasks/unknown/resume" (object ["prompt" .= T.replicate 300000 "x"])
    simpleStatus response `shouldBe` status413
    errorBody <- decodeBody response
    errorCode errorBody `shouldBe` "payload_too_large"

  it "rejects duplicate JSON keys and trailing JSON values" $ withApi $ \env -> do
    let rawPost body =
          runSession
            ( srequest
                ( SRequest
                    defaultRequest
                      { requestMethod = methodPost
                      , rawPathInfo = "/v1/tasks"
                      , pathInfo = ["v1", "tasks"]
                      , requestHeaders = [(hHost, testHost), (hContentType, "application/json")]
                      }
                    body
                )
            )
            (apiApp env)
    duplicate <- rawPost "{\"prompt\":\"a\",\"prompt\":\"b\"}"
    simpleStatus duplicate `shouldBe` badRequest400
    duplicateBody <- decodeBody duplicate
    errorCode duplicateBody `shouldBe` "invalid_json"
    trailing <- rawPost "{\"prompt\":\"a\"}{\"prompt\":\"b\"}"
    simpleStatus trailing `shouldBe` badRequest400
    trailingBody <- decodeBody trailing
    errorCode trailingBody `shouldBe` "invalid_json"
    spaced <- rawPost "{ \"prompt\" : \"a\" , \"model\" : null }"
    simpleStatus spaced `shouldBe` accepted202
    escapedData <- rawPost "{\"prompt\":\"a\",\"attachments\":[{\"media_type\":\"image/png\",\"data\":\"\\u0069VBORw0KGgo=\"}]}"
    simpleStatus escapedData `shouldBe` badRequest400
    escapedBody <- decodeBody escapedData
    errorCode escapedBody `shouldBe` "invalid_json"
    overheadBody <- rawPost (BL.fromStrict ("{\"prompt\":\"a\",\"attachments\":[{\"media_type\":\"image/png\",\"data\":\"" <> TE.encodeUtf8 tinyPngBase64 <> "\"}],\"pad\":\"" <> BS.replicate 270000 32 <> "\"}"))
    simpleStatus overheadBody `shouldBe` status413
    overheadResponse <- decodeBody overheadBody
    errorCode overheadResponse `shouldBe` "payload_too_large"

  it "returns recent logs" $ withApi $ \env -> do
    response <- startTask env (object ["prompt" .= ("hello" :: Text)])
    StartTaskResponse tid <- decodeBody response
    _ <- waitForTerminal env tid
    logs <- getLogs env tid
    simpleStatus logs `shouldBe` ok200

  it "lists and reads sessions" $ withApi $ \env -> do
    response <- startTask env (object ["prompt" .= ("session prompt" :: Text)])
    StartTaskResponse tid <- decodeBody response
    _ <- waitForTerminal env tid
    listResponse <- getSessionsPage env Nothing Nothing
    simpleStatus listResponse `shouldBe` ok200
    SessionsResponse items nextCursor unfinished <- decodeBody listResponse
    map summaryTaskId items `shouldBe` [tid]
    nextCursor `shouldBe` Nothing
    unfinished `shouldBe` 0
    detailResponse <- getPath env ("/v1/sessions/" <> TE.encodeUtf8 (taskIdText tid))
    simpleStatus detailResponse `shouldBe` ok200
    detail <- decodeBody detailResponse
    infoTaskId (detailSession detail) `shouldBe` tid
    length (detailAttempts detail) `shouldBe` 1
    detailLogCursor detail `shouldSatisfy` (/= "0")

  it "orders unfinished sessions first and paginates by updated time" $ withApi $ \env -> do
    let activeOldId = rightOrFail (mkTaskId "task-active-old")
        activeNewId = rightOrFail (mkTaskId "task-active-new")
        terminalNewId = rightOrFail (mkTaskId "task-terminal-new")
    seedTaskAt env activeOldId False (-20)
    seedTaskAt env terminalNewId True (-5)
    seedTaskAt env activeNewId False (-10)
    firstPage <- getSessionsPage env (Just 2) Nothing
    SessionsResponse firstItems firstCursor firstUnfinished <- decodeBody firstPage
    map summaryTaskId firstItems `shouldBe` [activeNewId, activeOldId]
    firstUnfinished `shouldBe` 2
    firstCursor `shouldSatisfy` maybe False (const True)
    let cursor = maybe "" id firstCursor
    secondPage <- getSessionsPage env (Just 2) (Just cursor)
    SessionsResponse secondItems secondCursor secondUnfinished <- decodeBody secondPage
    map summaryTaskId secondItems `shouldBe` [terminalNewId]
    secondUnfinished `shouldBe` 2
    secondCursor `shouldBe` Nothing

  it "rejects invalid session queries and unknown sessions" $ withApi $ \env -> do
    invalidLimit <- getSessionsPage env (Just 0) Nothing
    simpleStatus invalidLimit `shouldBe` badRequest400
    invalidCursor <- getSessionsPage env Nothing (Just "bad cursor")
    simpleStatus invalidCursor `shouldBe` badRequest400
    errorBody <- decodeBody invalidCursor
    errorCode errorBody `shouldBe` "invalid_cursor"
    unknownCursor <- getSessionsPage env Nothing (Just "task-missing")
    simpleStatus unknownCursor `shouldBe` badRequest400
    unknownSession <- getPath env "/v1/sessions/task-missing"
    simpleStatus unknownSession `shouldBe` notFound404
    unknownBody <- decodeBody unknownSession
    errorCode unknownBody `shouldBe` "session_not_found"


  it "lists, reads, and saves a repository workspace file" $ withApi $ \env -> do
    let tid = either (error . show) id (mkTaskId "task-files")
        taskPath = "/v1/tasks/task-files"
        workspace = envWorkspaceRoot env </> "task-files"
    seedTerminalTask env tid (Just "demo")
    createDirectoryIfMissing True (workspace </> "src")
    writeFile (workspace </> "src" </> "Main.hs") "hello workspace\n"
    listing <- getPathQuery env (taskPath <> "/files") []
    simpleStatus listing `shouldBe` ok200
    BL.toStrict (simpleBody listing) `shouldSatisfy` BS.isInfixOf "\"src\""
    file <- getPathQuery env (taskPath <> "/file") [("path", Just "src/Main.hs")]
    simpleStatus file `shouldBe` ok200
    BL.toStrict (simpleBody file) `shouldSatisfy` BS.isInfixOf "hello workspace"
    saved <- putPath env (taskPath <> "/file") (object ["path" .= ("src/Main.hs" :: Text), "content" .= ("hello changed\n" :: Text), "expected_content" .= ("hello workspace\n" :: Text)])
    simpleStatus saved `shouldBe` ok200
    readFile (workspace </> "src" </> "Main.hs") `shouldReturn` "hello changed\n"


  it "accepts a bounded file save whose JSON body exceeds 256 KiB" $ withApi $ \env -> do
    let tid = either (error . show) id (mkTaskId "task-large-edit")
        workspace = envWorkspaceRoot env </> "task-large-edit"
        original = T.replicate (90 * 1024) "\\"
        changed = T.replicate (90 * 1024 - 1) "\\" <> "x"
    seedTerminalTask env tid (Just "demo")
    createDirectoryIfMissing True workspace
    writeFile (workspace </> "large.txt") (T.unpack original)
    saved <- putPath env "/v1/tasks/task-large-edit/file" (object ["path" .= ("large.txt" :: Text), "content" .= changed, "expected_content" .= original])
    simpleStatus saved `shouldBe` ok200
    readFile (workspace </> "large.txt") `shouldReturn` T.unpack changed

  it "serializes concurrent saves and rejects the stale expected content" $ withApi $ \env -> do
    let tid = either (error . show) id (mkTaskId "task-concurrent-save")
        workspace = envWorkspaceRoot env </> "task-concurrent-save"
    seedTerminalTask env tid (Just "demo")
    createDirectoryIfMissing True workspace
    writeFile (workspace </> "race.txt") "original"
    first <- newEmptyMVar
    second <- newEmptyMVar
    _ <- forkIO (putPath env "/v1/tasks/task-concurrent-save/file" (object ["path" .= ("race.txt" :: Text), "content" .= ("first" :: Text), "expected_content" .= ("original" :: Text)]) >>= putMVar first)
    _ <- forkIO (putPath env "/v1/tasks/task-concurrent-save/file" (object ["path" .= ("race.txt" :: Text), "content" .= ("second" :: Text), "expected_content" .= ("original" :: Text)]) >>= putMVar second)
    one <- timeout 5000000 (takeMVar first)
    two <- timeout 5000000 (takeMVar second)
    case (one, two) of
      (Just firstResponse, Just secondResponse) -> sort (map simpleStatus [firstResponse, secondResponse]) `shouldBe` [ok200, conflict409]
      _ -> expectationFailure "the concurrent saves did not both complete"
    wrote <- try (readFile (workspace </> "race.txt")) :: IO (Either IOException String)
    case wrote of
      Left err -> expectationFailure (show err)
      Right content -> content `shouldSatisfy` (\value -> value == "first" || value == "second")
    entries <- listDirectory workspace
    filter (isPrefixOf ".home-agents-save-") entries `shouldBe` []

  it "keeps a human save in the workspace used by the next instruction" $ withResumeApi $ \env sessionRoot _ _ -> do
    let tid = either (error . show) id (mkTaskId "task-repo")
        workspace = envWorkspaceRoot env </> "task-repo"
    seedTerminalTask env tid (Just "demo")
    createDirectoryIfMissing True workspace
    writeFile (workspace </> "app.txt") "old\n"
    cwd <- canonicalizePath workspace
    createDirectoryIfMissing True (sessionRoot </> "task-repo")
    BL.writeFile
      (sessionRoot </> "task-repo" </> "session.jsonl")
      (encode (object ["type" .= ("session" :: Text), "id" .= ("task-repo" :: Text), "cwd" .= cwd]) <> "\n")
    saved <- putPath env "/v1/tasks/task-repo/file" (object ["path" .= ("app.txt" :: Text), "content" .= ("human edit\n" :: Text), "expected_content" .= ("old\n" :: Text)])
    simpleStatus saved `shouldBe` ok200
    sent <- postPath env "/v1/tasks/task-repo/messages" (object ["prompt" .= ("continue from the human edit" :: Text)])
    if simpleStatus sent /= accepted202 then do
      sentError <- decodeBody sent
      expectationFailure ("message rejected: " <> T.unpack (errorCode sentError) <> " / " <> T.unpack (errorMessage sentError))
    else pure ()
    waitForTerminal env tid `shouldReturn` "succeeded"
    readFile (workspace </> "app.txt") `shouldReturn` "human edit\n"
    stored <- readTVarIO (envStore env)
    case getTask tid stored of
      Left err -> expectationFailure (show err)
      Right task -> do
        attemptPrompt (currentAttempt task) `shouldBe` Just "continue from the human edit"
        length (NE.toList (taskAttempts task)) `shouldBe` 2


  it "rejects editing an interrupted task workspace" $ withApi $ \env -> do
    let tid = either (error . show) id (mkTaskId "task-interrupted")
    seedTerminalTask env tid (Just "demo")
    stored <- readTVarIO (envStore env)
    case getTask tid stored of
      Left err -> expectationFailure (show err)
      Right task -> do
        let interrupted = (currentAttempt task) { attemptState = Interrupted }
            updated = task { taskAttempts = NE.fromList [interrupted] }
        atomically $ modifyTVar' (envStore env) (publishTask updated)
    response <- getPathQuery env "/v1/tasks/task-interrupted/files" []
    simpleStatus response `shouldBe` conflict409
    errorBody <- decodeBody response
    errorCode errorBody `shouldBe` "task_not_editable"

  it "rejects a task workspace whose directory was replaced with a symlink" $ withApi $ \env -> do
    let tid = either (error . show) id (mkTaskId "task-symlink")
        workspace = envWorkspaceRoot env </> "task-symlink"
        target = envWorkspaceRoot env </> "other-workspace"
    seedTerminalTask env tid (Just "demo")
    createDirectoryIfMissing True target
    writeFile (target </> "note.txt") "outside"
    createDirectoryIfMissing True workspace
    removeDirectory workspace
    createDirectoryLink target workspace
    response <- getPathQuery env "/v1/tasks/task-symlink/files" []
    simpleStatus response `shouldBe` notFound404
    errorBody <- decodeBody response
    errorCode errorBody `shouldBe` "workspace_missing"

  it "rejects editing the shared workspace and a running task" $ withApi $ \env -> do
    let sharedId = either (error . show) id (mkTaskId "task-shared")
        runningId = either (error . show) id (mkTaskId "task-running")
    seedTerminalTask env sharedId Nothing
    shared <- getPathQuery env "/v1/tasks/task-shared/files" []
    simpleStatus shared `shouldBe` conflict409
    sharedBody <- decodeBody shared
    errorCode sharedBody `shouldBe` "workspace_not_editable"
    seedRunningTask env runningId
    running <- getPathQuery env "/v1/tasks/task-running/files" []
    simpleStatus running `shouldBe` conflict409
    runningBody <- decodeBody running
    errorCode runningBody `shouldBe` "task_not_editable"

  it "fails the task when the client log cannot be written" $ withApiAtLogRoot $ \env -> do
    response <- startTask env (object ["prompt" .= ("hello" :: Text)])
    simpleStatus response `shouldBe` status500
    tasks <- getTasks <$> readTVarIO (envStore env)
    case tasks of
      [task] -> attemptState (currentAttempt task) `shouldBe` Failed
      _ -> expectationFailure "expected exactly one task"

  it "keeps the newest recent_logs when the response cap trims" $ withApi $ \env -> do
    started <- startTask env (object ["prompt" .= ("hello" :: Text)])
    StartTaskResponse tid <- decodeBody started
    _ <- waitForTerminal env tid
    now <- getCurrentTime
    let message = T.replicate 30000 "x"
    atomically $ modifyTVar' (envStore env) $ \store ->
      case foldl
        (\current _ ->
           case appendLogMessage tid now RunnerStream InfoLevel message current of
             Right (_, updated) -> updated
             Left err -> error (show err))
        store
        [1 .. 50 :: Int] of
        updated -> updated
    status <- getTaskStatus env tid
    retained <- logsFor tid <$> readTVarIO (envStore env)
    let recentSeqs = recentLogSeqs status
    case retained of
      Left err -> expectationFailure (show err)
      Right entries -> do
        recentSeqs `shouldSatisfy` (not . null)
        length recentSeqs `shouldSatisfy` (< length entries)
        recentSeqs `shouldBe` map logSeq (drop (length entries - length recentSeqs) entries)
        last recentSeqs `shouldBe` logSeq (last entries)

  it "rejects a malformed log cursor" $ withApi $ \env -> do
    started <- startTask env (object ["prompt" .= ("hello" :: Text)])
    StartTaskResponse tid <- decodeBody started
    response <- getLogsPage env tid "not-a-cursor" 10
    simpleStatus response `shouldBe` badRequest400
    errorBody <- decodeBody response
    errorCode errorBody `shouldBe` "invalid_request"
    overflow <- getLogsPage env tid (T.pack (show (toInteger (maxBound :: Int) + 1))) 10
    simpleStatus overflow `shouldBe` badRequest400

  it "rejects an out-of-range log limit" $ withApi $ \env -> do
    started <- startTask env (object ["prompt" .= ("hello" :: Text)])
    StartTaskResponse tid <- decodeBody started
    response <- getLogsPage env tid "0" 0
    simpleStatus response `shouldBe` badRequest400

  it "accepts the oldest retained cursor and rejects older cursors" $ withApi $ \env -> do
    response <- startTask env (object ["prompt" .= ("hello" :: Text)])
    StartTaskResponse tid <- decodeBody response
    _ <- waitForTerminal env tid
    now <- getCurrentTime
    atomically $ modifyTVar' (envStore env) $ \store ->
      case foldl
        (\current _ ->
           case appendLogMessage tid now RunnerStream InfoLevel "entry" current of
             Right (_, updated) -> updated
             Left err -> error (show err))
        store
        [1 .. 10003 :: Int] of
        updated -> updated
    entries <- atomically $ logsFor tid <$> readTVar (envStore env)
    first <- case entries of
      Right (entry : _) -> pure (logSeq entry)
      _ -> expectationFailure "missing retained logs" >> pure 0
    atOldest <- getLogsPage env tid (T.pack (show (first - 1))) 10
    simpleStatus atOldest `shouldBe` ok200
    oldestPage <- decodeBody atOldest
    case logsEntries oldestPage of
      entry : _ -> logSeq entry `shouldBe` first
      [] -> expectationFailure "oldest retained cursor returned no entries"
    zeroPage <- getLogsPage env tid "0" 10
    simpleStatus zeroPage `shouldBe` ok200
    zeroBody <- decodeBody zeroPage
    case logsEntries zeroBody of
      entry : _ -> logSeq entry `shouldBe` first
      [] -> expectationFailure "since=0 returned no retained entries"
    tooOld <- getLogsPage env tid (T.pack (show (first - 2))) 10
    simpleStatus tooOld `shouldBe` badRequest400
    errorBody <- decodeBody tooOld
    errorCode errorBody `shouldBe` "log_cursor_too_old"

  it "paginates logs without gaps or duplicates" $ withApi $ \env -> do
    response <- startTask env (object ["prompt" .= ("hello" :: Text)])
    StartTaskResponse tid <- decodeBody response
    _ <- waitForTerminal env tid
    referencePage <- getLogsPage env tid "0" 1000
    reference <- decodeBody referencePage
    let expected = logsEntries reference
    length expected `shouldSatisfy` (>= 2)
    logsNextCursor reference `shouldBe` T.pack (show (logSeq (last expected)))
    paginated <- collectLogPages env tid "0" 1 []
    map logSeq paginated `shouldBe` map logSeq expected

  it "caps log response bytes and continues from the cursor" $ withApi $ \env -> do
    response <- startTask env (object ["prompt" .= ("hello" :: Text)])
    StartTaskResponse tid <- decodeBody response
    _ <- waitForTerminal env tid
    now <- getCurrentTime
    let message = T.replicate 2000 "x"
    atomically $ modifyTVar' (envStore env) $ \store ->
      case foldl
        (\current _ ->
           case appendLogMessage tid now RunnerStream InfoLevel message current of
             Right (_, updated) -> updated
             Left err -> error (show err))
        store
        [1 .. 1000 :: Int] of
        updated -> updated
    pageResponse <- getLogsPage env tid "0" 1000
    simpleStatus pageResponse `shouldBe` ok200
    BL.length (simpleBody pageResponse) `shouldSatisfy` (<= 1024 * 1024)
    page <- decodeBody pageResponse
    retained <- logsFor tid <$> readTVarIO (envStore env)
    let firstPage = logsEntries page
    firstPage `shouldSatisfy` (not . null)
    logsNextCursor page `shouldBe` T.pack (show (logSeq (last firstPage)))
    case retained of
      Left err -> expectationFailure (show err)
      Right entries ->
        case firstPage of
          [] -> expectationFailure "first log page is empty"
          _ ->
            let eligible = take 1000 (filter ((> 0) . logSeq) entries)
                expectedPrefix = take (length firstPage) (map logSeq eligible)
             in map logSeq firstPage `shouldBe` expectedPrefix
    nextResponse <- getLogsPage env tid (logsNextCursor page) 1000
    simpleStatus nextResponse `shouldBe` ok200
    next <- decodeBody nextResponse
    case logsEntries next of
      [] -> expectationFailure "byte-capped page was not followed by retained entries"
      entry : _ -> logSeq entry `shouldBe` logSeq (last firstPage) + 1

  it "cancels a running task" $ withApi $ \env -> do
    response <- startTask env (object ["prompt" .= ("slow" :: Text)])
    StartTaskResponse tid <- decodeBody response
    _ <- waitForState env tid "running"
    cancelResponse <- postPath env ("/v1/tasks/" <> taskIdText tid <> "/cancel") (object [])
    simpleStatus cancelResponse `shouldBe` accepted202
    state <- waitForTerminal env tid
    state `shouldBe` "cancelled"

withAttachmentApi :: (AppEnv -> IO a) -> IO a
withAttachmentApi action =
  withSystemTempDirectory "home-agents-attachment-api" $ \directory -> do
    let piPath = directory </> "pi"
        workspace = directory </> "workspace"
        attachmentRoot = directory </> "attachments"
    createDirectoryIfMissing True workspace
    writeFile piPath "#!/bin/sh\nprintf '%s\\n' \"$@\" > pi-args.log\nexit 0\n"
    setFileMode piPath 0o755
    store <- newTVarIO emptyStore
    let sessionRoot = directory </> "pi-sessions"
        runnerConfig =
          (defaultRunnerConfig piPath workspace)
            { runnerSpawn = localSpawnWithSessionAndAttachments piPath sessionRoot (Just attachmentRoot) (piArgumentsWithSession "test/model" sessionRoot)
            , runnerStop = localStop
            , runnerLogRoot = directory </> "logs"
            , runnerSessionRoot = Just sessionRoot
            , runnerMaxConcurrency = 1
            }
    runner <- newRunner runnerConfig store
    attachmentStore <- newAttachmentStore (AttachmentConfig True attachmentRoot defaultAttachmentQuotaBytes defaultAttachmentTaskQuotaBytes defaultAttachmentQuotaEntries ["*"] "test/model")
    env <- newAppEnv store runner workspace (ApiConfig testPort "127.0.0.1" [] (RepositoryPolicy False False 120000000 "git" [] Map.empty) GitHubAccessDisabled)
    action env {envAttachmentStore = attachmentStore}

tinyPngBase64 :: Text
tinyPngBase64 = "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mNk+A8AAQUBAScY42YAAAAASUVORK5CYII="

tinyJpegBase64 :: Text
tinyJpegBase64 = "/9j/wAALCAABAAEBAREA/9oACAEBAAA/ABI0/wBW/9k="

tinyPngBytes :: BS.ByteString
tinyPngBytes = BS.pack [0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a, 0x00, 0x00, 0x00, 0x0d, 0x49, 0x48, 0x44, 0x52, 0x00, 0x00, 0x00, 0x01, 0x00, 0x00, 0x00, 0x01, 0x08, 0x04, 0x00, 0x00, 0x00, 0xb5, 0x1c, 0x0c, 0x02, 0x00, 0x00, 0x00, 0x0b, 0x49, 0x44, 0x41, 0x54, 0x78, 0xda, 0x63, 0x64, 0xf8, 0x0f, 0x00, 0x01, 0x05, 0x01, 0x01, 0x27, 0x18, 0xe3, 0x66, 0x00, 0x00, 0x00, 0x00, 0x49, 0x45, 0x4e, 0x44, 0xae, 0x42, 0x60, 0x82]

withApi :: (AppEnv -> IO a) -> IO a
withApi = withApiWithHook (\_ -> pure ())

withApiWithHook :: (TaskId -> IO ()) -> (AppEnv -> IO a) -> IO a
withApiWithHook = withApiWithConfigHook "127.0.0.1" []

withApiWithConfig :: String -> [BS.ByteString] -> (AppEnv -> IO a) -> IO a
withApiWithConfig bindHost allowedHosts = withApiWithConfigHook bindHost allowedHosts (\_ -> pure ())

withApiWithConfigHook :: String -> [BS.ByteString] -> (TaskId -> IO ()) -> (AppEnv -> IO a) -> IO a
withApiWithConfigHook bindHost allowedHosts beforeLaunch action =
  withSystemTempDirectory "home-agents-api" $ \directory -> do
    let piPath = directory </> "pi"
        workspace = directory </> "workspace"
    createDirectoryIfMissing True workspace
    writeFile piPath $ unlines
      [ "#!/bin/sh"
      , "prompt=''"
      , "for arg in \"$@\"; do case \"$arg\" in @*) f=\"${arg#@}\"; [ -f \"$f\" ] && prompt=\"$(cat \"$f\")\";; esac; done"
      , "printf '%s\\n' '{\"type\":\"fake\",\"ok\":true}'"
      , "case \"$prompt\" in"
      , "  *slow*) touch .ready; while [ ! -f .release ]; do sleep 0.1; done ;;"
      , "  *) exit 0 ;;"
      , "esac"
      ]
    setFileMode piPath 0o755
    store <- newTVarIO emptyStore
    runner <- newRunner ((defaultRunnerConfig piPath workspace) {runnerLogRoot = directory </> "logs", runnerMaxConcurrency = 1}) store
    env <- newAppEnv store runner workspace (ApiConfig testPort bindHost allowedHosts (RepositoryPolicy False False 120000000 "git" [] Map.empty) GitHubAccessDisabled)
    action env { envBeforeLaunch = beforeLaunch }

withGatewayApi :: (AppEnv -> IO a) -> IO a
withGatewayApi action =
  withSystemTempDirectory "home-agents-api-gateway" $ \directory -> do
    let gatewayDirectory = directory </> "gateway"
        fixturesDirectory = gatewayDirectory </> "fixtures"
        piPath = directory </> "pi"
        workspace = directory </> "workspace"
        curlPath = fixturesDirectory </> "fake-curl"
        gitPath = fixturesDirectory </> "fake-git"
        responseBody =
          "{\"repository_id\":9001,\"owner_id\":100,\"owner_login\":\"ExampleOrg\",\"repository_name\":\"Project\",\"installation_id\":null,\"capability\":\"read_only\",\"default_branch\":\"main\",\"actions\":[\"read\"]}"
    createDirectoryIfMissing True workspace
    createDirectoryIfMissing True fixturesDirectory
    setFileMode gatewayDirectory 0o700
    mapM_ (\name -> writeFile (gatewayDirectory </> name) "dummy\n") ["ca.pem", "client.crt", "client.key"]
    mapM_ (\name -> setFileMode (gatewayDirectory </> name) 0o644) ["ca.pem", "client.crt"]
    setFileMode (gatewayDirectory </> "client.key") 0o600
    writeFile (gatewayDirectory </> "response.status") "200"
    writeFile (gatewayDirectory </> "response.body") responseBody
    writeFile piPath "#!/bin/sh\nexit 0\n"
    setFileMode piPath 0o755
    writeFile
      curlPath
      ( unlines
          [ "#!/bin/sh"
          , "set -eu"
          , "printf '%s\\n' \"$@\" > " <> shellQuote (gatewayDirectory </> "curl-args.log")
          , "cat > " <> shellQuote (gatewayDirectory </> "curl-stdin.log")
          , "url=\"\""
          , "previous=\"\""
          , "for argument in \"$@\"; do"
          , "  if [ \"$previous\" = \"--url\" ]; then url=\"$argument\"; fi"
          , "  previous=\"$argument\""
          , "done"
          , "case \"$url\" in"
          , "  */v1/pull-requests/inspect)"
          , "    if [ -f " <> shellQuote (gatewayDirectory </> "pull-response.body") <> " ]; then"
          , "      cat " <> shellQuote (gatewayDirectory </> "pull-response.body")
          , "      printf '\\n%s' \"$(cat " <> shellQuote (gatewayDirectory </> "pull-response.status") <> ")\""
          , "    else"
          , "      cat " <> shellQuote (gatewayDirectory </> "response.body")
          , "      printf '\\n%s' \"$(cat " <> shellQuote (gatewayDirectory </> "response.status") <> ")\""
          , "    fi"
          , "    ;;"
          , "  */v1/pull-requests/ci)"
          , "    if [ -f " <> shellQuote (gatewayDirectory </> "ci-response.body") <> " ]; then"
          , "      cat " <> shellQuote (gatewayDirectory </> "ci-response.body")
          , "      printf '\\n%s' \"$(cat " <> shellQuote (gatewayDirectory </> "ci-response.status") <> ")\""
          , "    else"
          , "      cat " <> shellQuote (gatewayDirectory </> "response.body")
          , "      printf '\\n%s' \"$(cat " <> shellQuote (gatewayDirectory </> "response.status") <> ")\""
          , "    fi"
          , "    ;;"
          , "  *)"
          , "    cat " <> shellQuote (gatewayDirectory </> "response.body")
          , "    printf '\\n%s' \"$(cat " <> shellQuote (gatewayDirectory </> "response.status") <> ")\""
          , "    ;;"
          , "esac"
          ]
      )
    writeFile
      gitPath
      ( unlines
          [ "#!/bin/sh"
          , "set -eu"
          , "printf '%s\\n' \"$@\" > " <> shellQuote (gatewayDirectory </> "git-args.log")
          , "printf '%s\\n' \"$*\" >> " <> shellQuote (gatewayDirectory </> "git-calls.log")
          , "last=\"\""
          , "for arg in \"$@\"; do last=\"$arg\"; done"
          , "case \" $* \" in"
          , "  *\" init \"*)"
          , "    mkdir -p \"$last/.git\""
          , "    exit 0"
          , "    ;;"
          , "  *\" fetch \"*)"
          , "    exit 0"
          , "    ;;"
          , "  *\" rev-parse FETCH_HEAD \"*)"
          , "    cat " <> shellQuote (gatewayDirectory </> "git-revparse-sha")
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
    store <- newTVarIO emptyStore
    runner <- newRunner ((defaultRunnerConfig piPath workspace) {runnerLogRoot = directory </> "logs", runnerMaxConcurrency = 1, runnerResumeSupported = True}) store
    let gatewayConfig =
          GitHubGatewayConfig
            { gatewayBaseUrl = "https://127.0.0.1:18443"
            , gatewayCaFile = gatewayDirectory </> "ca.pem"
            , gatewayClientCertificateFile = gatewayDirectory </> "client.crt"
            , gatewayClientKeyFile = gatewayDirectory </> "client.key"
            , gatewayCurlPath = curlPath
            , gatewayGitPath = gitPath
            }
        policy = RepositoryPolicy False False 120000000 "git" [] Map.empty
    env <- newAppEnv store runner workspace (ApiConfig testPort "127.0.0.1" [] policy (GitHubAccessGateway gatewayConfig))
    action env

gatewayDirectoryFor :: AppEnv -> FilePath
gatewayDirectoryFor env = case apiGitHubAccess (envApiConfig env) of
  GitHubAccessGateway config -> takeDirectory (gatewayCaFile config)
  _ -> error "not a gateway environment"

withPersistedApi :: (AppEnv -> IO a) -> IO a
withPersistedApi action =
  withSystemTempDirectory "home-agents-api-persisted" $ \directory -> do
    let piPath = directory </> "pi"
        workspace = directory </> "workspace"
    createDirectoryIfMissing True workspace
    writeFile piPath "#!/bin/sh\ncat >/dev/null\nexit 0\n"
    setFileMode piPath 0o755
    opened <- openPersistence (directory </> "state.db")
    persistence <- case opened of
      Left err -> expectationFailure (show err) >> fail "unreachable"
      Right value -> pure value
    store <- newTVarIO emptyStore
    runner <- newRunnerWithPersistence (Just persistence) ((defaultRunnerConfig piPath workspace) {runnerLogRoot = directory </> "logs", runnerMaxConcurrency = 1}) store
    env <- newAppEnvWithPersistence (Just persistence) store runner workspace (ApiConfig testPort "127.0.0.1" [] (RepositoryPolicy False False 120000000 "git" [] Map.empty) GitHubAccessDisabled)
    action env

withRepositoryApi :: (AppEnv -> IO a) -> IO a
withRepositoryApi = withRepositoryApiHook (\_ -> pure ())

withRepositoryApiHook :: (TaskId -> IO ()) -> (AppEnv -> IO a) -> IO a
withRepositoryApiHook beforeLaunch action =
  withSystemTempDirectory "home-agents-api-repository" $ \directory -> do
    let piPath = directory </> "pi"
        workspace = directory </> "workspace"
        source = directory </> "source"
    createDirectoryIfMissing True workspace
    createDirectoryIfMissing True source
    gitSetup ["init", "--bare", "--quiet", source]
    writeFile piPath "#!/bin/sh\nexit 0\n"
    setFileMode piPath 0o755
    store <- newTVarIO emptyStore
    runner <- newRunner ((defaultRunnerConfig piPath workspace) {runnerLogRoot = directory </> "logs", runnerMaxConcurrency = 1}) store
    let policy = RepositoryPolicy True True 120000000 "git" [] (Map.singleton "demo" (T.pack ("file://" <> source)))
    env <- newAppEnv store runner workspace (ApiConfig testPort "127.0.0.1" [] policy GitHubAccessDisabled)
    action env { envBeforeLaunch = beforeLaunch }

withRepositoryApiBrokenLog :: (AppEnv -> IO a) -> IO a
withRepositoryApiBrokenLog action =
  withSystemTempDirectory "home-agents-api-broken-repository-log" $ \directory -> do
    let workspace = directory </> "workspace"
        source = directory </> "source"
        blocker = directory </> "blocker"
        piPath = directory </> "pi"
    createDirectoryIfMissing True workspace
    createDirectoryIfMissing True source
    gitSetup ["init", "--bare", "--quiet", source]
    writeFile blocker "not a directory"
    writeFile piPath "#!/bin/sh\nexit 0\n"
    setFileMode piPath 0o755
    store <- newTVarIO emptyStore
    runner <- newRunner ((defaultRunnerConfig piPath workspace) {runnerLogRoot = blocker </> "logs", runnerMaxConcurrency = 1}) store
    let policy = RepositoryPolicy True True 120000000 "git" [] (Map.singleton "demo" (T.pack ("file://" <> source)))
    env <- newAppEnv store runner workspace (ApiConfig testPort "127.0.0.1" [] policy GitHubAccessDisabled)
    action env

withSlowRepositoryApi :: Int -> (AppEnv -> FilePath -> IO a) -> IO a
withSlowRepositoryApi timeoutMicros action =
  withSystemTempDirectory "home-agents-api-slow-repository" $ \directory -> do
    let workspace = directory </> "workspace"
        fakeBin = directory </> "bin"
        fakeGit = fakeBin </> "git"
        readyPath = directory </> "git-ready"
    createDirectoryIfMissing True workspace
    createDirectoryIfMissing True fakeBin
    writeFile fakeGit ("#!/bin/sh\ntrap '' TERM\necho $$ >> " <> shellQuote readyPath <> "\nsleep 30\n")
    setFileMode fakeGit 0o755
    store <- newTVarIO emptyStore
    let piPath = directory </> "pi"
    writeFile piPath "#!/bin/sh\nexit 0\n"
    setFileMode piPath 0o755
    runner <- newRunner ((defaultRunnerConfig piPath workspace) {runnerLogRoot = directory </> "logs", runnerMaxConcurrency = 1}) store
    let policy = RepositoryPolicy True True timeoutMicros "/bin/sh" [fakeGit] (Map.singleton "slow" "https://example.com/repo")
    env <- newAppEnv store runner workspace (ApiConfig testPort "127.0.0.1" [] policy GitHubAccessDisabled)
    action env readyPath

withApiAtLogRoot :: (AppEnv -> IO a) -> IO a
withApiAtLogRoot action =
  withSystemTempDirectory "home-agents-api-broken-log" $ \directory -> do
    let piPath = directory </> "pi"
        workspace = directory </> "workspace"
        blocker = directory </> "blocker"
    createDirectoryIfMissing True workspace
    writeFile blocker "not a directory"
    writeFile piPath "#!/bin/sh\ncat >/dev/null\nexit 0\n"
    setFileMode piPath 0o755
    store <- newTVarIO emptyStore
    runner <- newRunner ((defaultRunnerConfig piPath workspace) {runnerLogRoot = blocker </> "logs", runnerMaxConcurrency = 1}) store
    env <- newAppEnv store runner workspace (ApiConfig testPort "127.0.0.1" [] (RepositoryPolicy False False 120000000 "git" [] Map.empty) GitHubAccessDisabled)
    action env

withNspawnResumeSlotApi :: (AppEnv -> IORef Int -> FilePath -> MVar () -> IO a) -> IO a
withNspawnResumeSlotApi action =
  withSystemTempDirectory "home-agents-api-nspawn-slot" $ \directory -> do
    let piPath = directory </> "pi"
        workspace = directory </> "workspace"
        readyPath = directory </> "ready"
    createDirectoryIfMissing True workspace
    writeFile piPath $ unlines
      [ "#!/bin/sh"
      , "prompt=''"
      , "for arg in \"$@\"; do case \"$arg\" in @*) f=\"${arg#@}\"; [ -f \"$f\" ] && prompt=\"$(cat \"$f\")\";; esac; done"
      , "case \"$prompt\" in"
      , "  *block*) touch " <> readyPath <> "; while :; do sleep 1; done ;;"
      , "esac"
      , "exit 0"
      ]
    setFileMode piPath 0o755
    starts <- newIORef (0 :: Int)
    slotWait <- newEmptyMVar
    store <- newTVarIO emptyStore
    let target = RunnerTarget "container-1" (pure ExitSuccess) (ContainerProcess "container-1")
        config =
          (defaultRunnerConfig piPath workspace)
            { runnerLogRoot = directory </> "logs"
            , runnerMaxConcurrency = 1
            , runnerStop = \grace target -> case runnerTargetBackend target of
                ContainerProcess _ -> pure ()
                LocalProcess _ _ -> localStop grace target
            , runnerResumeSupported = True
            , runnerResumeStatus = Just (\_ -> pure (Right (Just 1)))
            , runnerResumeClaim = Just (\_ _ _ -> pure (Right Claimed))
            , runnerResumeStart = Just (\_ _ _ _ _ -> modifyIORef' starts (+ 1) >> pure (Right target))
            , runnerSlotWaitHook = Just (putMVar slotWait ())
            }
    runner <- newRunner config store
    env <- newAppEnv store runner workspace (ApiConfig testPort "127.0.0.1" [] (RepositoryPolicy False False 120000000 "git" [] Map.empty) GitHubAccessDisabled)
    action env starts readyPath slotWait

withNspawnResumeShutdownApi :: (AppEnv -> MVar () -> IO a) -> IO a
withNspawnResumeShutdownApi action =
  withSystemTempDirectory "home-agents-api-nspawn-shutdown" $ \directory -> do
    let piPath = directory </> "pi"
        workspace = directory </> "workspace"
    createDirectoryIfMissing True workspace
    writeFile piPath "#!/bin/sh\nexit 0\n"
    setFileMode piPath 0o755
    store <- newTVarIO emptyStore
    started <- newEmptyMVar
    release <- newEmptyMVar
    let target = RunnerTarget "container-1" (pure ExitSuccess) (ContainerProcess "container-1")
        config =
          (defaultRunnerConfig piPath workspace)
            { runnerLogRoot = directory </> "logs"
            , runnerMaxConcurrency = 1
            , runnerStop = \_ _ -> pure ()
            , runnerResumeSupported = True
            , runnerResumeStatus = Just (\_ -> pure (Right (Just 1)))
            , runnerResumeClaim = Just (\_ _ _ -> pure (Right Claimed))
            , runnerResumeStart = Just (\_ _ _ _ _ -> putMVar started () >> takeMVar release >> pure (Right target))
            }
    runner <- newRunner config store
    env <- newAppEnv store runner workspace (ApiConfig testPort "127.0.0.1" [] (RepositoryPolicy False False 120000000 "git" [] Map.empty) GitHubAccessDisabled)
    action env started

withNspawnResumeClaimFailureApi :: (AppEnv -> IO a) -> IO a
withNspawnResumeClaimFailureApi action =
  withSystemTempDirectory "home-agents-api-nspawn-claim-failure" $ \directory -> do
    let piPath = directory </> "pi"
        workspace = directory </> "workspace"
    createDirectoryIfMissing True workspace
    writeFile piPath "#!/bin/sh\nexit 0\n"
    setFileMode piPath 0o755
    store <- newTVarIO emptyStore
    let config =
          (defaultRunnerConfig piPath workspace)
            { runnerLogRoot = directory </> "logs"
            , runnerMaxConcurrency = 1
            , runnerResumeSupported = True
            , runnerResumeStatus = Just (\_ -> pure (Right (Just 1)))
            , runnerResumeClaim = Just (\_ _ _ -> pure (Left "transport closed"))
            , runnerResumeStart = Just (\_ _ _ _ _ -> pure (Left "unexpected start"))
            }
    runner <- newRunner config store
    env <- newAppEnv store runner workspace (ApiConfig testPort "127.0.0.1" [] (RepositoryPolicy False False 120000000 "git" [] Map.empty) GitHubAccessDisabled)
    action env

withNspawnResumeStartFailureApi :: (AppEnv -> IO a) -> IO a
withNspawnResumeStartFailureApi action =
  withSystemTempDirectory "home-agents-api-nspawn-start-failure" $ \directory -> do
    let piPath = directory </> "pi"
        workspace = directory </> "workspace"
    createDirectoryIfMissing True workspace
    writeFile piPath "#!/bin/sh\nexit 0\n"
    setFileMode piPath 0o755
    store <- newTVarIO emptyStore
    let config =
          (defaultRunnerConfig piPath workspace)
            { runnerLogRoot = directory </> "logs"
            , runnerMaxConcurrency = 1
            , runnerResumeSupported = True
            , runnerResumeStatus = Just (\_ -> pure (Right (Just 1)))
            , runnerResumeClaim = Just (\_ _ _ -> pure (Right Claimed))
            , runnerResumeStart = Just (\_ _ _ _ _ -> pure (Left "start_failed"))
            }
    runner <- newRunner config store
    env <- newAppEnv store runner workspace (ApiConfig testPort "127.0.0.1" [] (RepositoryPolicy False False 120000000 "git" [] Map.empty) GitHubAccessDisabled)
    action env

withNspawnResumeApi :: (AppEnv -> IO a) -> IO a
withNspawnResumeApi = withNspawnResumeApiWith True

withNspawnResumeApiWith :: Bool -> (AppEnv -> IO a) -> IO a
withNspawnResumeApiWith supported = withNspawnResumeApiWithGeneration supported 1

withNspawnResumeApiWithGeneration :: Bool -> Integer -> (AppEnv -> IO a) -> IO a
withNspawnResumeApiWithGeneration supported generation =
  withNspawnResumeStatusApi supported (Right (Just generation))

withNspawnResumeStatusApi :: Bool -> Either String (Maybe Integer) -> (AppEnv -> IO a) -> IO a
withNspawnResumeStatusApi supported statusResult =
  withNspawnResumeStatusSequenceApi supported [statusResult]

withNspawnResumeStatusSequenceApi :: Bool -> [Either String (Maybe Integer)] -> (AppEnv -> IO a) -> IO a
withNspawnResumeStatusSequenceApi supported statuses action =
  withSystemTempDirectory "home-agents-api-nspawn-resume" $ \directory -> do
    let piPath = directory </> "pi"
        workspace = directory </> "workspace"
    createDirectoryIfMissing True workspace
    writeFile piPath "#!/bin/sh\nexit 0\n"
    setFileMode piPath 0o755
    store <- newTVarIO emptyStore
    statusRef <- newIORef statuses
    let nextStatus = do
          current <- readIORef statusRef
          case current of
            (first : rest) -> do
              if null rest then pure () else writeIORef statusRef rest
              pure first
            [] -> ioError (userError "empty nspawn status sequence")
        target = RunnerTarget "container-1" (pure ExitSuccess) (ContainerProcess "container-1")
        config =
          (defaultRunnerConfig piPath workspace)
            { runnerLogRoot = directory </> "logs"
            , runnerMaxConcurrency = 1
            , runnerStop = \_ _ -> pure ()
            , runnerResumeSupported = supported
            , runnerResumeStatus = Just (\_ -> nextStatus)
            , runnerResumeClaim = Just (\_ _ _ -> pure (Right Claimed))
            , runnerResumeStart = Just (\_ _ _ _ _ -> pure (Right target))
            }
    runner <- newRunner config store
    env <- newAppEnv store runner workspace (ApiConfig testPort "127.0.0.1" [] (RepositoryPolicy False False 120000000 "git" [] Map.empty) GitHubAccessDisabled)
    action env

withNspawnMessageApi :: (AppEnv -> IORef (Maybe Text) -> IO a) -> IO a
withNspawnMessageApi action =
  withSystemTempDirectory "home-agents-api-nspawn-message" $ \directory -> do
    let piPath = directory </> "pi"
        workspace = directory </> "workspace"
    createDirectoryIfMissing True workspace
    writeFile piPath "#!/bin/sh\nexit 0\n"
    setFileMode piPath 0o755
    store <- newTVarIO emptyStore
    startedPrompt <- newIORef Nothing
    let target = RunnerTarget "container-1" (pure ExitSuccess) (ContainerProcess "container-1")
        config =
          (defaultRunnerConfig piPath workspace)
            { runnerLogRoot = directory </> "logs"
            , runnerMaxConcurrency = 1
            , runnerStop = \_ _ -> pure ()
            , runnerResumeSupported = True
            , runnerResumeStatus = Just (\_ -> pure (Right (Just 1)))
            , runnerResumeClaim = Just (\_ _ _ -> pure (Right Claimed))
            , runnerResumeStart = Just (\_ _ _ prompt _ -> writeIORef startedPrompt (Just prompt) >> pure (Right target))
            }
    runner <- newRunner config store
    env <- newAppEnv store runner workspace (ApiConfig testPort "127.0.0.1" [] (RepositoryPolicy False False 120000000 "git" [] Map.empty) GitHubAccessDisabled)
    action env startedPrompt

withResumeApi :: (AppEnv -> FilePath -> FilePath -> FilePath -> IO a) -> IO a
withResumeApi action =
  withSystemTempDirectory "home-agents-api-resume" $ \directory -> do
    let piPath = directory </> "pi"
        workspace = directory </> "workspace"
        sessionRoot = directory </> "sessions"
        argsPath = directory </> "args"
        releasePath = directory </> "release"
    createDirectoryIfMissing True workspace
    writeFile piPath $ unlines
      [ "#!/bin/sh"
      , "all_args=\"$*\""
      , "for arg in \"$@\"; do case \"$arg\" in @*) prompt_file=\"${arg#@}\";; esac; done"
      , "if [ -n \"${prompt_file:-}\" ] && [ -f \"$prompt_file\" ]; then all_args=\"$all_args $(cat \"$prompt_file\")\"; fi"
      , "printf '%s\\n' \"$all_args\" >> " <> argsPath
      , "session=''"
      , "session_file=''"
      , "session_id=''"
      , "while [ \"$#\" -gt 0 ]; do"
      , "  case \"$1\" in"
      , "    --session-dir) session=\"$2\"; shift 2 ;;"
      , "    --session) session_file=\"$2\"; shift 2 ;;"
      , "    --session-id) session_id=\"$2\"; shift 2 ;;"
      , "    *) shift ;;"
      , "  esac"
      , "done"
      , "if [ -n \"$session_file\" ]; then"
      , "  if [ -f \"$session_file\" ] && grep -q conversation-marker \"$session_file\"; then"
      , "    touch .session-marker-seen"
      , "  fi"
      , "elif [ -n \"$session\" ]; then"
      , "  mkdir -p \"$session\""
      , "  cwd=$(pwd -P)"
      , "  printf '{\"type\":\"session\",\"version\":3,\"id\":\"%s\",\"cwd\":\"%s\"}\\n' \"$session_id\" \"$cwd\" > \"$session/session.jsonl\""
      , "  printf '{\"type\":\"message\",\"content\":\"conversation-marker\"}\\n' >> \"$session/session.jsonl\""
      , "fi"
      , "case \"$all_args\" in"
      , "  *Continue*) touch .resume-ready; while [ ! -f " <> releasePath <> " ]; do sleep 0.05; done ;;"
      , "esac"
      , "exit 0"
      ]
    setFileMode piPath 0o755
    store <- newTVarIO emptyStore
    let config =
          (defaultRunnerConfig piPath workspace)
            { runnerLogRoot = directory </> "logs"
            , runnerMaxConcurrency = 1
            , runnerSpawn = localSpawnWithSession piPath sessionRoot (piArgumentsWithSession "test/model" sessionRoot)
            , runnerSessionRoot = Just sessionRoot
            , runnerResumeSupported = True
            }
    runner <- newRunner config store
    env <- newAppEnv store runner workspace (ApiConfig testPort "127.0.0.1" [] (RepositoryPolicy False False 120000000 "git" [] Map.empty) GitHubAccessDisabled)
    action env sessionRoot argsPath releasePath

withResumeLaunchFailureApi :: (AppEnv -> IO a) -> IO a
withResumeLaunchFailureApi action =
  withSystemTempDirectory "home-agents-api-resume-failure" $ \directory -> do
    let piPath = directory </> "pi"
        workspace = directory </> "workspace"
        sessionRoot = directory </> "sessions"
    createDirectoryIfMissing True workspace
    writeFile piPath $ unlines
      [ "#!/bin/sh"
      , "session=''"
      , "session_id=''"
      , "while [ \"$#\" -gt 0 ]; do"
      , "  case \"$1\" in"
      , "    --session-dir) session=\"$2\"; shift 2 ;;"
      , "    --session-id) session_id=\"$2\"; shift 2 ;;"
      , "    *) shift ;;"
      , "  esac"
      , "done"
      , "if [ -n \"$session\" ]; then"
      , "  mkdir -p \"$session\""
      , "  cwd=$(pwd -P)"
      , "  printf '{\"type\":\"session\",\"version\":3,\"id\":\"%s\",\"cwd\":\"%s\"}\\n' \"$session_id\" \"$cwd\" > \"$session/session.jsonl\""
      , "fi"
      , "exit 0"
      ]
    setFileMode piPath 0o755
    calls <- newIORef (0 :: Int)
    let spawn tid cwd specValue = do
          call <- atomicModifyIORef' calls (\value -> (value + 1, value + 1))
          if call == 1
            then localSpawnWithSession piPath sessionRoot (piArgumentsWithSession "test/model" sessionRoot) tid cwd specValue
            else pure (Left "resume spawn failed")
    store <- newTVarIO emptyStore
    let config =
          (defaultRunnerConfig piPath workspace)
            { runnerLogRoot = directory </> "logs"
            , runnerMaxConcurrency = 1
            , runnerSpawn = spawn
            , runnerSessionRoot = Just sessionRoot
            , runnerResumeSupported = True
            }
    runner <- newRunner config store
    env <- newAppEnv store runner workspace (ApiConfig testPort "127.0.0.1" [] (RepositoryPolicy False False 120000000 "git" [] Map.empty) GitHubAccessDisabled)
    action env

startTask :: AppEnv -> Value -> IO SResponse
startTask env = startTaskWithClient env "test"

startTaskWithClient :: AppEnv -> Text -> Value -> IO SResponse
startTaskWithClient env client body =
  runSession
    ( srequest
        ( SRequest
            defaultRequest
              { requestMethod = methodPost
              , rawPathInfo = "/v1/tasks"
              , pathInfo = ["v1", "tasks"]
              , requestHeaders = [(hHost, testHost), (hContentType, "application/json"), ("X-Home-Agents-Client", TE.encodeUtf8 client)]
              }
            (encode body)
        )
    )
    (apiApp env)

getSessionsPage :: AppEnv -> Maybe Int -> Maybe Text -> IO SResponse
getSessionsPage env limit cursor =
  runSession
    ( request
        defaultRequest
          { requestMethod = methodGet
          , rawPathInfo = "/v1/sessions"
          , pathInfo = ["v1", "sessions"]
          , requestHeaders = [(hHost, testHost)]
          , queryString =
              maybe [] (\value -> [("limit", Just (TE.encodeUtf8 (T.pack (show value))))]) limit
                <> maybe [] (\value -> [("cursor", Just (TE.encodeUtf8 value))]) cursor
          }
    )
    (apiApp env)

getPathWithHost :: AppEnv -> BS.ByteString -> BS.ByteString -> IO SResponse
getPathWithHost env path host =
  runSession
    ( request
        defaultRequest
          { requestMethod = methodGet
          , rawPathInfo = path
          , pathInfo = pathInfoOf path
          , requestHeaders = [(hHost, host)]
          }
    )
    (apiApp env)

getPath :: AppEnv -> BS.ByteString -> IO SResponse
getPath env path =
  runSession
    (request defaultRequest {requestMethod = methodGet, rawPathInfo = path, pathInfo = pathInfoOf path, requestHeaders = [(hHost, testHost)]})
    (apiApp env)

seedTaskAt :: AppEnv -> TaskId -> Bool -> Integer -> IO ()
seedTaskAt env tid terminal offsetSeconds = do
  now <- getCurrentTime
  let at = addUTCTime (fromInteger offsetSeconds) now
      aid = either (error . show) id (mkAttemptId ("attempt-" <> taskIdText tid))
      spec = TaskSpec "workspace test" Nothing Nothing Nothing Nothing []
      task = newTask tid aid (either (error . show) id (mkClientLabel "test")) at spec
      store0 = rightOrFail (insertTask task emptyStore)
      store1 = rightOrFail (applyTaskEvent at tid Dispatch store0)
      store2 = rightOrFail (applyTaskEvent at tid AgentReady store1)
      final = if terminal then rightOrFail (applyTaskEvent at tid Complete store2) else store2
  atomically $ modifyTVar' (envStore env) (publishTask (rightOrFail (getTask tid final)))


seedRunningTask :: AppEnv -> TaskId -> IO ()
seedRunningTask env tid = do
  now <- getCurrentTime
  let aid = either (error . show) id (mkAttemptId ("attempt-" <> taskIdText tid))
      spec = TaskSpec "workspace test" (Just "demo") Nothing Nothing Nothing []
      task = newTask tid aid (either (error . show) id (mkClientLabel "test")) now spec
      store0 = rightOrFail (insertTask task emptyStore)
      store1 = rightOrFail (applyTaskEvent now tid Dispatch store0)
      store2 = rightOrFail (applyTaskEvent now tid AgentReady store1)
  atomically $ modifyTVar' (envStore env) (publishTask (rightOrFail (getTask tid store2)))

seedTerminalTask :: AppEnv -> TaskId -> Maybe Text -> IO ()
seedTerminalTask env tid repository = do
  now <- getCurrentTime
  let aid = either (error . show) id (mkAttemptId ("attempt-" <> taskIdText tid))
      spec = TaskSpec "workspace test" repository Nothing Nothing Nothing []
      task = newTask tid aid (either (error . show) id (mkClientLabel "test")) now spec
      store0 = rightOrFail (insertTask task emptyStore)
      store1 = rightOrFail (applyTaskEvent now tid Dispatch store0)
      store2 = rightOrFail (applyTaskEvent now tid AgentReady store1)
      store3 = rightOrFail (applyTaskEvent now tid Complete store2)
  atomically $ modifyTVar' (envStore env) (publishTask (rightOrFail (getTask tid store3)))

getPathQuery :: AppEnv -> Text -> [(BS.ByteString, Maybe BS.ByteString)] -> IO SResponse
getPathQuery env path query =
  runSession
    ( request
        defaultRequest
          { requestMethod = methodGet
          , rawPathInfo = TE.encodeUtf8 path
          , pathInfo = pathInfoOf (TE.encodeUtf8 path)
          , queryString = query
          , requestHeaders = [(hHost, testHost)]
          }
    )
    (apiApp env)

putPath :: AppEnv -> Text -> Value -> IO SResponse
putPath env path body =
  runSession
    ( srequest
        ( SRequest
            defaultRequest
              { requestMethod = methodPut
              , rawPathInfo = TE.encodeUtf8 path
              , pathInfo = pathInfoOf (TE.encodeUtf8 path)
              , requestHeaders = [(hHost, testHost), (hContentType, "application/json")]
              }
            (encode body)
        )
    )
    (apiApp env)

postPath :: AppEnv -> Text -> Value -> IO SResponse
postPath env path body =
  runSession
    ( srequest
        ( SRequest
            defaultRequest
              { requestMethod = methodPost
              , rawPathInfo = TE.encodeUtf8 path
              , pathInfo = pathInfoOf (TE.encodeUtf8 path)
              , requestHeaders = [(hHost, testHost), (hContentType, "application/json")]
              }
            (encode body)
        )
    )
    (apiApp env)

rightOrFail :: Show a => Either a b -> b
rightOrFail = either (error . show) id

pathInfoOf :: BS.ByteString -> [Text]
pathInfoOf = T.splitOn "/" . TE.decodeUtf8 . BS.drop 1

decodeBody :: FromJSON a => SResponse -> IO a
decodeBody response =
  case eitherDecode (simpleBody response) of
    Left err -> expectationFailure err >> error "unreachable"
    Right value -> pure value

waitForState :: AppEnv -> TaskId -> Text -> IO Text
waitForState env tid expected = go (100 :: Int)
  where
    go 0 = expectationFailure ("timed out waiting for state " <> T.unpack expected) >> pure ""
    go attempts = do
      response <- getPath env ("/v1/tasks/" <> TE.encodeUtf8 (taskIdText tid))
      let state = stateOf (simpleBody response)
      if state == Just expected
        then pure expected
        else threadDelay 50000 >> go (attempts - 1)

waitForTerminal :: AppEnv -> TaskId -> IO Text
waitForTerminal env tid = go (100 :: Int)
  where
    go 0 = expectationFailure "timed out waiting for terminal state" >> pure ""
    go attempts = do
      response <- getPath env ("/v1/tasks/" <> TE.encodeUtf8 (taskIdText tid))
      let state = stateOf (simpleBody response)
      if state `elem` map Just ["succeeded", "failed", "cancelled", "interrupted"]
        then pure (maybe "" id state)
        else threadDelay 50000 >> go (attempts - 1)

getTaskStatus :: AppEnv -> TaskId -> IO Value
getTaskStatus env tid = do
  response <- getPath env ("/v1/tasks/" <> TE.encodeUtf8 (taskIdText tid))
  decodeBody response

getLogsPage :: AppEnv -> TaskId -> Text -> Int -> IO SResponse
getLogsPage env tid since limit =
  runSession
    ( request
        defaultRequest
          { requestMethod = methodGet
          , rawPathInfo = "/v1/tasks/" <> TE.encodeUtf8 (taskIdText tid) <> "/logs"
          , pathInfo = ["v1", "tasks", taskIdText tid, "logs"]
          , requestHeaders = [(hHost, testHost)]
          , queryString =
              [ ("since", Just (TE.encodeUtf8 since))
              , ("limit", Just (TE.encodeUtf8 (T.pack (show limit))))
              ]
          }
    )
    (apiApp env)

getLogs :: AppEnv -> TaskId -> IO SResponse
getLogs env tid = getPath env ("/v1/tasks/" <> TE.encodeUtf8 (taskIdText tid) <> "/logs")

collectLogPages :: AppEnv -> TaskId -> Text -> Int -> [LogEntry] -> IO [LogEntry]
collectLogPages env tid since limit accumulated = go (100 :: Int) since accumulated
  where
    go 0 _ _ = expectationFailure "log pagination did not terminate" >> pure []
    go attempts cursor entries = do
      response <- getLogsPage env tid cursor limit
      page <- decodeBody response
      case logsEntries page of
        [] -> pure entries
        [entry] -> go (attempts - 1) (logsNextCursor page) (entries <> [entry])
        _ -> expectationFailure "expected one log entry per page" >> pure entries

waitForCancelled :: FilePath -> CPid -> Double -> IO ()
waitForCancelled workspace pid deadline = do
  entries <- listDirectory workspace
  gone <- groupGone pid
  now <- getMonotonicTime
  if now >= deadline
    then expectationFailure ("cancel deadline elapsed: entries=" <> show entries <> " groupGone=" <> show gone)
    else
      if null entries && gone
        then pure ()
        else threadDelay 100000 >> waitForCancelled workspace pid deadline

groupGone :: CPid -> IO Bool
groupGone pid = do
  state <- try (signalProcess nullSignal (negate pid)) :: IO (Either IOException ())
  pure $ case state of
    Left err -> isDoesNotExistError err
    Right () -> False

shellQuote :: String -> String
shellQuote value = "'" <> concatMap (\c -> if c == '\'' then "'\\''" else [c]) value <> "'"

gitSetup :: [String] -> IO ()
gitSetup args = do
  environment <- filter (\(key, _) -> key `notElem` repositoryLocationVariables) <$> getEnvironment
  (exitCode, _, err) <- readCreateProcessWithExitCode (proc "git" args) { env = Just environment } ""
  case exitCode of
    ExitSuccess -> pure ()
    ExitFailure _ -> ioError (userError err)
  where
    repositoryLocationVariables =
      [ "GIT_DIR"
      , "GIT_WORK_TREE"
      , "GIT_INDEX_FILE"
      , "GIT_OBJECT_DIRECTORY"
      , "GIT_ALTERNATE_OBJECT_DIRECTORIES"
      ]

withWorker :: IO () -> (ThreadId -> MVar () -> IO a) -> IO a
withWorker action use = bracket acquire release (\(worker, done) -> use worker done)
  where
    acquire = do
      done <- newEmptyMVar
      worker <- forkIO (action `finally` putMVar done ())
      pure (worker, done)
    release (worker, _) = void (timeout 5000000 (killThread worker))

cancelWorker :: ThreadId -> MVar () -> IO ()
cancelWorker worker done = do
  result <- timeout 20000000 (killThread worker >> readMVar done)
  case result of
    Nothing -> expectationFailure "worker cancellation did not complete within 20s"
    Just () -> pure ()

waitForLines :: FilePath -> Int -> IO ()
waitForLines path expected = go (600 :: Int)
  where
    go 0 = expectationFailure ("expected " <> show expected <> " checkout starts")
    go attempts = do
      exists <- doesFileExist path
      count <- if exists then length . lines <$> readFile path else pure 0
      if count >= expected then pure () else threadDelay 100000 >> go (attempts - 1)

waitForPid :: FilePath -> IO Int
waitForPid path = go (600 :: Int)
  where
    go 0 = expectationFailure ("ready PID was not readable: " <> path) >> pure 0
    go attempts = do
      exists <- doesFileExist path
      value <- if exists then readMaybe <$> readFile path else pure Nothing
      case value of
        Just pid -> pure pid
        Nothing -> threadDelay 50000 >> go (attempts - 1)

waitForFile :: FilePath -> IO ()
waitForFile path = go (100 :: Int)
  where
    go 0 = expectationFailure ("timed out waiting for " <> path)
    go attempts = do
      exists <- doesFileExist path
      if exists then pure () else threadDelay 50000 >> go (attempts - 1)

recentLogSeqs :: Value -> [Int]
recentLogSeqs (Object objectValue) =
  case KM.lookup "recent_logs" objectValue of
    Just value ->
      case fromJSON value of
        Success entries -> map logSeq entries
        Error _ -> []
    Nothing -> []
recentLogSeqs _ = []

textField :: Text -> KM.KeyMap Value -> Maybe Text
textField name objectValue =
  case KM.lookup (fromText name) objectValue of
    Just (String value) -> Just value
    _ -> Nothing

stateOf :: BL.ByteString -> Maybe Text
stateOf body =
  case eitherDecode body :: Either String Value of
    Right (Object objectValue) ->
      case KM.lookup "state" objectValue of
        Just (String value) -> Just value
        _ -> Nothing
    _ -> Nothing

clientLabel :: Value -> Maybe Text
clientLabel (Object objectValue) =
  case KM.lookup "client" objectValue of
    Just (Object client) ->
      case KM.lookup "label" client of
        Just (String value) -> Just value
        _ -> Nothing
    _ -> Nothing
clientLabel _ = Nothing
