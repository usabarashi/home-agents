{-# LANGUAGE OverloadedStrings #-}

module WorkspaceStateSpec (spec) where

import qualified Data.Map.Strict as Map
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import HomeAgents.GitHub.Snapshot (BaseFile (..))
import HomeAgents.GitHub.WorkspaceState
import HomeAgents.Types (TaskId, mkTaskId)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (fileMode, getFileStatus)
import Data.Bits ((.&.))
import Test.Hspec

spec :: Spec
spec = describe "GitHub broker base manifest" $ do
  it "saves and loads a base manifest with 0600 permissions" $ withSystemTempDirectory "home-agents-base" $ \root -> do
    let manifest =
          BaseManifest
            { manifestTaskId = taskOne
            , manifestBaseSha = "base-sha"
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
            , manifestBaseSha = "base-sha"
            , manifestCapturedAt = t0
            , manifestFiles = Map.empty
            }
    saveBaseManifest root manifest `shouldReturn` Right ()
    loadBaseManifest root taskTwo `shouldReturn` Left "base_manifest_missing"

taskOne, taskTwo :: TaskId
taskOne = either (error . show) id (mkTaskId "task-1")
taskTwo = either (error . show) id (mkTaskId "task-2")

t0 :: UTCTime
t0 = UTCTime (fromGregorian 2026 12 15) 0
