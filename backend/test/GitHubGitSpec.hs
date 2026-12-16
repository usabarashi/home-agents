{-# LANGUAGE OverloadedStrings #-}

module GitHubGitSpec (spec) where

import qualified Data.Text as T
import HomeAgents.GitHub.Git
import HomeAgents.GitHub.Snapshot
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (setFileMode)
import Test.Hspec

spec :: Spec
spec = describe "GitHub publication Git plumbing" $ do
  it "builds a commit from a snapshot on top of the trusted parent" $ withSystemTempDirectory "home-agents-git" $ \directory -> do
    let repo = directory </> "repo"
        logPath = directory </> "git.log"
        fakeGit = directory </> "fake-git"
        parent = T.replicate 40 "a"
        snapshot =
          Snapshot
            { snapshotFiles =
                [ SnapshotFile "src/a.txt" False "digest" "hello"
                , SnapshotFile "run.sh" True "digest2" "#!/bin/sh\n"
                ]
            , snapshotDeletions = []
            , snapshotChanges = []
            , snapshotDigestValue = "snapshot-digest"
            }
    createDirectoryIfMissing True repo
    writeFakeGit fakeGit logPath
    setFileMode fakeGit 0o755
    result <- buildSnapshotCommit fakeGit repo parent snapshot "home-agents: publish task task-1 revision 1"
    case result of
      Left err -> expectationFailure (T.unpack err)
      Right commit -> do
        commitTreeSha commit `shouldBe` "tree123"
        T.length (commitSha commit) `shouldBe` 9
    logContents <- readFile logPath
    let lines' = lines logContents
    lines' `shouldContain` ["cat-file -e " ++ T.unpack parent ++ "^{commit}"]
    lines' `shouldContain` ["hash-object -w --stdin"]
    lines' `shouldContain` ["write-tree"]
    lines' `shouldContain` ["commit-tree tree123 -p " ++ T.unpack parent ++ " -m home-agents: publish task task-1 revision 1"]
    lines' `shouldContain` ["rev-parse commit123^{tree}"]
    lines' `shouldSatisfy` any (("update-index --add --cacheinfo 100644,blob123,src/a.txt" ==) . takeWhile (/= '\n'))

  it "rejects invalid push targets before running git" $ withSystemTempDirectory "home-agents-git" $ \directory -> do
    pushCommit "git" directory "http://example.com/repo" "home-agents/task-1" (T.replicate 40 "a") Nothing
      `shouldReturn` Left "invalid_push_request"
    pushCommit "git" directory "https://github.com/example/repo" "../bad" (T.replicate 40 "a") Nothing
      `shouldReturn` Left "invalid_push_request"

writeFakeGit :: FilePath -> FilePath -> IO ()
writeFakeGit path logPath =
  writeFile path $ unlines
    [ "#!/bin/sh"
    , "echo \"$*\" >> " ++ logPath
    , "case \"$1\" in"
    , "  hash-object) cat >/dev/null; echo blob123 ;;"
    , "  update-index) exit 0 ;;"
    , "  write-tree) echo tree123 ;;"
    , "  commit-tree) echo commit123 ;;"
    , "  rev-parse) echo tree123 ;;"
    , "  cat-file) exit 0 ;;"
    , "  *) exit 1 ;;"
    , "esac"
    ]
