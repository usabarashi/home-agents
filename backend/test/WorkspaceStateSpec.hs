{-# LANGUAGE OverloadedStrings #-}

module WorkspaceStateSpec (spec) where

import qualified Data.Map.Strict as Map
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import HomeAgents.GitHub.Snapshot (BaseFile (..))
import HomeAgents.GitHub.WorkspaceState
import HomeAgents.Types (TaskId, TaskPullRequestBinding (..), mkTaskId)
import System.Directory (createDirectoryIfMissing, listDirectory, removeFile)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (createSymbolicLink, fileMode, getFileStatus, setFileMode)
import Data.Bits ((.&.))
import Data.Either (isLeft)
import Test.Hspec

spec :: Spec
spec = describe "GitHub broker base manifest" $ do
  it "saves and loads a base manifest with 0600 permissions" $ withSystemTempDirectory "home-agents-base" $ \root -> do
    let pullRequest =
          TaskPullRequestBinding
            { taskPullRequestNumber = 7
            , taskPullRequestId = 700
            , taskPullRequestBaseRef = "main"
            , taskPullRequestBaseSha = "base-sha"
            , taskPullRequestHeadRepositoryId = 9001
            , taskPullRequestHeadRef = "feature"
            , taskPullRequestHeadSha = "head-sha"
            }
        manifest =
          BaseManifest
            { manifestTaskId = taskOne
            , manifestRepositoryId = 9001
            , manifestBaseSha = "base-sha"
            , manifestPullRequest = Just pullRequest
            , manifestCapturedAt = t0
            , manifestFiles = Map.singleton "src/Main.hs" (BaseFile False "digest")
            }
    saveBaseManifest root manifest `shouldReturn` Right ()
    loadBaseManifest root taskOne `shouldReturn` Right manifest
    mode <- fileMode <$> getFileStatus (root </> "base" </> "task-1.json")
    (mode .&. 0o777) `shouldBe` 0o600

  it "fails closed for a missing or mismatched task id" $ withSystemTempDirectory "home-agents-base" $ \root -> do
    loadBaseManifest root taskOne `shouldReturn` Left "base_manifest_missing"
    let manifest =
          BaseManifest
            { manifestTaskId = taskOne
            , manifestRepositoryId = 9001
            , manifestBaseSha = "base-sha"
            , manifestPullRequest = Nothing
            , manifestCapturedAt = t0
            , manifestFiles = Map.empty
            }
    saveBaseManifest root manifest `shouldReturn` Right ()
    loadBaseManifest root taskTwo `shouldReturn` Left "base_manifest_missing"

  it "ignores a symlinked legacy temporary path and rejects symlinked targets" $ withSystemTempDirectory "home-agents-base-symlink" $ \root -> do
    let manifest =
          BaseManifest
            { manifestTaskId = taskOne
            , manifestRepositoryId = 9001
            , manifestBaseSha = "base-sha"
            , manifestPullRequest = Nothing
            , manifestCapturedAt = t0
            , manifestFiles = Map.empty
            }
        outside = root </> "outside"
        target = root </> "base" </> "task-1.json"
    writeFile outside "keep"
    setFileMode outside 0o600
    createDirectoryIfMissing True (root </> "base")
    createSymbolicLink outside (root </> "base" </> "task-1.json.tmp")
    saveBaseManifest root manifest `shouldReturn` Right ()
    readFile outside `shouldReturn` "keep"
    loadBaseManifest root taskOne `shouldReturn` Right manifest
    removeFile target
    createSymbolicLink outside target
    loadBaseManifest root taskOne >>= (`shouldSatisfy` isLeft)
    saveBaseManifest root manifest `shouldReturn` Right ()
    loadBaseManifest root taskOne `shouldReturn` Right manifest
    readFile outside `shouldReturn` "keep"

  it "fails closed for legacy manifests without a repository id" $ withSystemTempDirectory "home-agents-base" $ \root -> do
    createDirectoryIfMissing True (root </> "base")
    writeFile
      (root </> "base" </> "task-1.json")
      "{\"task_id\":\"task-1\",\"base_sha\":\"base-sha\",\"captured_at\":\"2026-12-15T00:00:00Z\",\"files\":{}}"
    loadBaseManifest root taskOne `shouldReturn` Left "base_manifest_invalid"

  it "removes temporary files when replacing a base manifest fails" $ withSystemTempDirectory "home-agents-base-failure" $ \root -> do
    let manifest =
          BaseManifest
            { manifestTaskId = taskOne
            , manifestRepositoryId = 9001
            , manifestBaseSha = "base-sha"
            , manifestPullRequest = Nothing
            , manifestCapturedAt = t0
            , manifestFiles = Map.empty
            }
    createDirectoryIfMissing True (root </> "base" </> "task-1.json")
    saveBaseManifest root manifest `shouldReturn` Left "base_manifest_write_failed"
    listDirectory (root </> "base") `shouldReturn` ["task-1.json"]

taskOne, taskTwo :: TaskId
taskOne = either (error . show) id (mkTaskId "task-1")
taskTwo = either (error . show) id (mkTaskId "task-2")

t0 :: UTCTime
t0 = UTCTime (fromGregorian 2026 12 15) 0
