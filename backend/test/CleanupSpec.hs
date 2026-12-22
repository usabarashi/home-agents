{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Concurrent (forkFinally, killThread, threadDelay)
import Control.Exception (IOException, SomeException, bracket, finally, onException, throwIO, try)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, readMVar, takeMVar, tryPutMVar)
import Control.Monad (unless, void, when)
import Data.Aeson (eitherDecodeStrict', encode)
import Data.Bits ((.&.))
import Data.Char (toLower)
import Data.Either (isLeft)
import Data.List (isInfixOf, isPrefixOf)
import Data.Maybe (isNothing)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..), addUTCTime)
import qualified HomeAgents.Audit as Audit
import HomeAgents.Cleanup
import HomeAgents.Container.Resume (ClaimPhase (..), ResumeClaim (..), ResumeState (..), emptyResumeState, resumePath, withResumeTaskLock)
import HomeAgents.Container.State (LaunchPhase (..), LaunchRecord (..))
import HomeAgents.MountId (MountId (..), mountIdAt, parseMountId, sameMount)
import qualified HomeAgents.Retention as Retention
import qualified HomeAgents.SafeDelete as SafeDelete
import qualified HomeAgents.Container.State as State
import HomeAgents.Types (TaskId, mkTaskId, taskIdText)
import System.Directory (canonicalizePath, copyFile, createDirectory, createDirectoryIfMissing, createDirectoryLink, doesDirectoryExist, doesFileExist, getCurrentDirectory, getModificationTime, listDirectory, pathIsSymbolicLink, removeDirectoryRecursive, removeFile, renameDirectory, setModificationTime)
import System.FilePath (takeFileName, (</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Environment (getArgs, getEnvironment, getExecutablePath)
import System.Info (os)
import System.IO.Error (isDoesNotExistError)
import System.IO (SeekMode (AbsoluteSeek))
import System.Exit (ExitCode (..))
import System.Posix.Files (createLink, createNamedPipe, createSymbolicLink, fileMode, getFileStatus, setFileMode, setFileSize)
import System.Posix.IO (LockRequest (Unlock, WriteLock), OpenFileFlags (cloexec, nofollow), OpenMode (ReadOnly, ReadWrite), closeFd, defaultFileFlags, openFd, setLock)
import System.Posix.Types (Fd)
import System.Posix.User (getEffectiveUserID)
import System.Process (CreateProcess (env), ProcessHandle, createProcess, getProcessExitCode, proc, readCreateProcessWithExitCode, readProcessWithExitCode, terminateProcess, waitForProcess)
import System.Timeout (timeout)
import Test.Hspec

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["--hold-lock", root, task] -> holdLock root task
    _ -> runSpec

isPermissionFailure :: String -> Bool
isPermissionFailure err = any (\needle -> needle `isInfixOf` map toLower err) ["permission", "not permitted", "superuser"]

unmountTarget :: FilePath -> IO ()
unmountTarget target = do
  result <- try (readProcessWithExitCode "umount" [target] "") :: IO (Either IOException (ExitCode, String, String))
  case result of
    Right (ExitSuccess, _, _) -> pure ()
    Right (_, _, err) -> expectationFailure ("umount failed: " <> err)
    Left err -> expectationFailure ("umount failed: " <> show err)

runSpec :: IO ()
runSpec = hspec $ do
  describe "cleanup command" $ do
    it "rejects --apply without the delete subcommand" $ do
      (code, _, err) <- readProcessWithExitCode "home-agents-cleanup" ["--apply"] ""
      code `shouldBe` ExitFailure 2
      err `shouldContain` "requires the delete subcommand"

    it "prints a retention record without modifying it" $
      withStoppedTask $ \root task -> do
        let rawTask = T.unpack (taskIdText task)
            record = mkRetentionRecord (taskIdText task) 1 testNow Retention.RetentionDeleted testNow (Just testNow) "test-operator" Nothing (Just 42)
            path = Retention.retentionPath root task
        writeRetention root task record
        beforeBytes <- BS.readFile path
        (code, out, err) <- readProcessWithExitCode "home-agents-cleanup" ["retention", "--workspace-root", root, "--task", rawTask] ""
        code `shouldBe` ExitSuccess
        err `shouldBe` ""
        out `shouldContain` "phase=Deleted"
        out `shouldContain` "operator_uid=42"
        BS.readFile path `shouldReturn` beforeBytes

    it "reports a missing retention record" $
      withStoppedTask $ \root task -> do
        (code, out, _) <- readProcessWithExitCode "home-agents-cleanup" ["retention", "--workspace-root", root, "--task", T.unpack (taskIdText task)] ""
        code `shouldBe` ExitFailure 1
        out `shouldContain` "state=none"

    it "reports a legacy retention record without an operator uid" $
      withStoppedTask $ \root task -> do
        let rawTask = T.unpack (taskIdText task)
            json =
              "{\"retentionTaskId\":\"" <> rawTask <> "\",\"retentionGeneration\":1,"
                <> "\"retentionStoppedAt\":\"2026-12-13T00:00:00Z\",\"retentionPhase\":\"RetentionDeleting\","
                <> "\"retentionStartedAt\":\"2026-12-13T00:00:00Z\",\"retentionFinishedAt\":null,"
                <> "\"retentionOperator\":\"test\",\"retentionError\":null}"
        createDirectoryIfMissing True (root </> "state" </> "retention")
        writeFile (Retention.retentionPath root task) json
        (code, out, _) <- readProcessWithExitCode "home-agents-cleanup" ["retention", "--workspace-root", root, "--task", rawTask] ""
        code `shouldBe` ExitSuccess
        out `shouldContain` "operator_uid=unknown"

    it "reports a failed retention record" $
      withStoppedTask $ \root task -> do
        writeRetention root task
          (mkRetentionRecord (taskIdText task) 1 (addUTCTime (-31 * 86400) testNow) Retention.RetentionFailed testNow (Just testNow) "test-operator" (Just "delete_failed") (Just 42))
        (code, out, _) <- readProcessWithExitCode "home-agents-cleanup" ["retention", "--workspace-root", root, "--task", T.unpack (taskIdText task)] ""
        code `shouldBe` ExitSuccess
        out `shouldContain` "phase=Failed"
        out `shouldContain` "error=delete_failed"

    it "refuses a symlinked retention record" $
      withStoppedTask $ \root task -> do
        let rawTask = T.unpack (taskIdText task)
            target = root </> "retention-target"
            json =
              "{\"retentionTaskId\":\"" <> rawTask <> "\",\"retentionGeneration\":1,"
                <> "\"retentionStoppedAt\":\"2026-12-13T00:00:00Z\",\"retentionPhase\":\"RetentionDeleted\","
                <> "\"retentionStartedAt\":\"2026-12-13T00:00:00Z\",\"retentionFinishedAt\":\"2026-12-13T00:00:00Z\","
                <> "\"retentionOperator\":\"test\",\"retentionError\":null}"
        createDirectoryIfMissing True (root </> "state" </> "retention")
        writeFile target json
        createSymbolicLink target (Retention.retentionPath root task)
        (code, _, err) <- readProcessWithExitCode "home-agents-cleanup" ["retention", "--workspace-root", root, "--task", rawTask] ""
        code `shouldBe` ExitFailure 1
        err `shouldContain` "retention record failed"

    it "does not create retention state when it is missing" $
      withStoppedTask $ \root task -> do
        let retentionDir = root </> "state" </> "retention"
        doesDirectoryExist retentionDir `shouldReturn` False
        (code, _, _) <- readProcessWithExitCode "home-agents-cleanup" ["retention", "--workspace-root", root, "--task", T.unpack (taskIdText task)] ""
        code `shouldBe` ExitFailure 1
        doesDirectoryExist retentionDir `shouldReturn` False

    it "escapes control characters in the operator label" $
      withStoppedTask $ \root task -> do
        writeRetention root task
          (mkRetentionRecord (taskIdText task) 1 testNow Retention.RetentionDeleting testNow Nothing "bad\nlabel" Nothing (Just 42))
        (code, out, _) <- readProcessWithExitCode "home-agents-cleanup" ["retention", "--workspace-root", root, "--task", T.unpack (taskIdText task)] ""
        code `shouldBe` ExitSuccess
        out `shouldContain` "operator=\"bad\\nlabel\""

    it "refuses a record for another task" $
      withStoppedTask $ \root task -> do
        let rawTask = T.unpack (taskIdText task)
            json =
              "{\"retentionTaskId\":\"task-other\",\"retentionGeneration\":1,"
                <> "\"retentionStoppedAt\":\"2026-12-13T00:00:00Z\",\"retentionPhase\":\"RetentionDeleted\","
                <> "\"retentionStartedAt\":\"2026-12-13T00:00:00Z\",\"retentionFinishedAt\":\"2026-12-13T00:00:00Z\","
                <> "\"retentionOperator\":\"test\",\"retentionError\":null}"
        createDirectoryIfMissing True (root </> "state" </> "retention")
        writeFile (Retention.retentionPath root task) json
        (code, out, err) <- readProcessWithExitCode "home-agents-cleanup" ["retention", "--workspace-root", root, "--task", rawTask] ""
        code `shouldBe` ExitFailure 1
        err `shouldContain` "retention record failed"
        out `shouldNotContain` "task-other"

    it "reports an invalid retention record" $
      withStoppedTask $ \root task -> do
        createDirectoryIfMissing True (root </> "state" </> "retention")
        writeFile (Retention.retentionPath root task) "not json"
        (code, _, err) <- readProcessWithExitCode "home-agents-cleanup" ["retention", "--workspace-root", root, "--task", T.unpack (taskIdText task)] ""
        code `shouldBe` ExitFailure 1
        err `shouldContain` "retention record failed"

    it "reads a retention record after the workspace is removed" $
      withStoppedTask $ \root task -> do
        let rawTask = T.unpack (taskIdText task)
            record = mkRetentionRecord (taskIdText task) 1 testNow Retention.RetentionDeleted testNow (Just testNow) "test-operator" Nothing (Just 42)
        writeRetention root task record
        removeDirectoryRecursive (root </> rawTask)
        (code, out, _) <- readProcessWithExitCode "home-agents-cleanup" ["retention", "--workspace-root", root, "--task", rawTask] ""
        code `shouldBe` ExitSuccess
        out `shouldContain` "phase=Deleted"

    it "prints a ready preflight without deleting" $
      withStoppedTask $ \root task -> do
        let rawTask = T.unpack (taskIdText task)
        (code, out, _) <-
          readProcessWithExitCode
            "home-agents-cleanup"
            ["delete", "--workspace-root", root, "--task", rawTask, "--generation", "1"]
            ""
        code `shouldBe` ExitSuccess
        out `shouldContain` "state=ready"
        doesDirectoryExist (root </> rawTask) `shouldReturn` True

    it "rejects a preflight generation mismatch" $
      withStoppedTask $ \root task -> do
        let rawTask = T.unpack (taskIdText task)
        (code, out, _) <-
          readProcessWithExitCode
            "home-agents-cleanup"
            ["delete", "--workspace-root", root, "--task", rawTask, "--generation", "2"]
            ""
        code `shouldBe` ExitFailure 1
        out `shouldContain` "reason=generation_mismatch"

    it "deletes a task only after explicit confirmation" $
      withStoppedTask $ \root task -> do
        let rawTask = T.unpack (taskIdText task)
        (code, out, err) <-
          readProcessWithExitCode
            "home-agents-cleanup"
            ["delete", "--workspace-root", root, "--task", rawTask, "--generation", "1", "--apply", "--confirm", rawTask, "--operator", "test-operator"]
            ""
        code `shouldBe` ExitSuccess
        out `shouldContain` "deletion completed"
        err `shouldBe` ""
        doesDirectoryExist (root </> rawTask) `shouldReturn` False
        stored <- Retention.readRetentionRecord root task
        case stored of
          Right (Just record) -> do
            Retention.retentionPhase record `shouldBe` Retention.RetentionDeleted
            uid <- fromIntegral <$> getEffectiveUserID
            Retention.retentionOperator record `shouldBe` "test-operator"
            Retention.retentionOperatorUid record `shouldBe` Just uid
            Retention.retentionFinishedAt record `shouldSatisfy` maybe False (>= testNow)
          _ -> expectationFailure ("unexpected stored record: " <> show stored)

    it "deletes the API attachment directory when configured" $
      withStoppedTask $ \root task ->
        withSystemTempDirectory "home-agents-attachments" $ \attachmentRoot -> do
          let rawTask = T.unpack (taskIdText task)
              taskDir = attachmentRoot </> rawTask
          createDirectoryIfMissing True taskDir
          writeFile (taskDir </> "att-1.png") "image"
          let marker = attachmentRoot </> ".history" </> rawTask
          createDirectoryIfMissing True (attachmentRoot </> ".history")
          writeFile marker "1\n"
          baseEnv <- getEnvironment
          let childEnv = ("HOME_AGENTS_ATTACHMENT_ROOT", attachmentRoot) : filter ((/= "HOME_AGENTS_ATTACHMENT_ROOT") . fst) baseEnv
          (code, out, err) <-
            readCreateProcessWithExitCode
              (proc "home-agents-cleanup" ["delete", "--workspace-root", root, "--task", rawTask, "--generation", "1", "--apply", "--confirm", rawTask, "--operator", "test-operator"]) { env = Just childEnv }
              ""
          code `shouldBe` ExitSuccess
          out `shouldContain` "deletion completed"
          err `shouldBe` ""
          doesDirectoryExist taskDir `shouldReturn` False
          doesFileExist marker `shouldReturn` False

    it "keeps retention failed when attachment deletion fails" $
      withStoppedTask $ \root task ->
        withSystemTempDirectory "home-agents-attachments-fail" $ \attachmentRoot -> do
          let rawTask = T.unpack (taskIdText task)
              taskDir = attachmentRoot </> rawTask
          writeFile taskDir "not a directory"
          baseEnv <- getEnvironment
          let childEnv = ("HOME_AGENTS_ATTACHMENT_ROOT", attachmentRoot) : filter ((/= "HOME_AGENTS_ATTACHMENT_ROOT") . fst) baseEnv
          (code, _, _) <-
            readCreateProcessWithExitCode
              (proc "home-agents-cleanup" ["delete", "--workspace-root", root, "--task", rawTask, "--generation", "1", "--apply", "--confirm", rawTask, "--operator", "test-operator"]) { env = Just childEnv }
              ""
          code `shouldBe` ExitFailure 1
          (retentionCode, retentionOut, _) <-
            readProcessWithExitCode "home-agents-cleanup" ["retention", "--workspace-root", root, "--task", rawTask] ""
          retentionCode `shouldBe` ExitSuccess
          retentionOut `shouldContain` "phase=Failed"
          retentionOut `shouldContain` "error=delete_failed"
          doesFileExist taskDir `shouldReturn` True

    it "fails deletion when attachments are enabled but the root is unset" $
      withStoppedTask $ \root task -> do
        let rawTask = T.unpack (taskIdText task)
        baseEnv <- getEnvironment
        let childEnv =
              ("HOME_AGENTS_ATTACHMENTS_ENABLED", "1")
                : filter ((`notElem` ["HOME_AGENTS_ATTACHMENT_ROOT", "HOME_AGENTS_LOG_ROOT"]) . fst) baseEnv
        (code, _, _) <-
          readCreateProcessWithExitCode
            (proc "home-agents-cleanup" ["delete", "--workspace-root", root, "--task", rawTask, "--generation", "1", "--apply", "--confirm", rawTask, "--operator", "test-operator"]) { env = Just childEnv }
            ""
        code `shouldBe` ExitFailure 1
        (retentionCode, retentionOut, _) <-
          readProcessWithExitCode "home-agents-cleanup" ["retention", "--workspace-root", root, "--task", rawTask] ""
        retentionCode `shouldBe` ExitSuccess
        retentionOut `shouldContain` "phase=Failed"
        retentionOut `shouldContain` "error=delete_failed"

    it "rejects --apply without a confirmation" $
      withStoppedTask $ \root task -> do
        let rawTask = T.unpack (taskIdText task)
        (code, _, err) <-
          readProcessWithExitCode
            "home-agents-cleanup"
            ["delete", "--workspace-root", root, "--task", rawTask, "--generation", "1", "--apply", "--operator", "test-operator"]
            ""
        code `shouldBe` ExitFailure 2
        err `shouldContain` "--confirm is required"
        doesDirectoryExist (root </> rawTask) `shouldReturn` True

    it "does not consume --apply as the operator value" $
      withStoppedTask $ \root task -> do
        let rawTask = T.unpack (taskIdText task)
        (code, _, err) <-
          readProcessWithExitCode
            "home-agents-cleanup"
            ["delete", "--workspace-root", root, "--task", rawTask, "--generation", "1", "--operator", "--apply", "--apply", "--confirm", rawTask]
            ""
        code `shouldBe` ExitFailure 2
        err `shouldContain` "--operator requires a value"
        Retention.readRetentionRecord root task `shouldReturn` Right Nothing
        doesDirectoryExist (root </> rawTask) `shouldReturn` True

    it "does not consume --apply as the confirm value" $
      withStoppedTask $ \root task -> do
        let rawTask = T.unpack (taskIdText task)
        (code, _, err) <-
          readProcessWithExitCode
            "home-agents-cleanup"
            ["delete", "--workspace-root", root, "--task", rawTask, "--generation", "1", "--apply", "--operator", "test-operator", "--confirm", "--apply"]
            ""
        code `shouldBe` ExitFailure 2
        err `shouldContain` "--confirm requires a value"
        Retention.readRetentionRecord root task `shouldReturn` Right Nothing
        doesDirectoryExist (root </> rawTask) `shouldReturn` True

    it "rejects an empty operator label" $
      withStoppedTask $ \root task -> do
        let rawTask = T.unpack (taskIdText task)
        (code, _, err) <-
          readProcessWithExitCode
            "home-agents-cleanup"
            ["delete", "--workspace-root", root, "--task", rawTask, "--generation", "1", "--apply", "--confirm", rawTask, "--operator", "   "]
            ""
        code `shouldBe` ExitFailure 2
        err `shouldContain` "--operator must not be empty"
        doesDirectoryExist (root </> rawTask) `shouldReturn` True

    it "rejects duplicate workspace roots" $ do
      (code, _, err) <-
        readProcessWithExitCode
          "home-agents-cleanup"
          ["delete", "--workspace-root", "/tmp", "--workspace-root", "/var", "--task", "task-a", "--generation", "1"]
          ""
      code `shouldBe` ExitFailure 2
      err `shouldContain` "--workspace-root specified more than once"

    it "rejects duplicate ttl options" $ do
      (code, _, err) <-
        readProcessWithExitCode
          "home-agents-cleanup"
          ["delete", "--workspace-root", "/tmp", "--ttl-days", "30", "--ttl-days", "60", "--task", "task-a", "--generation", "1"]
          ""
      code `shouldBe` ExitFailure 2
      err `shouldContain` "--ttl-days specified more than once"

    it "rejects duplicate workspace roots in dry-run" $ do
      (code, _, err) <-
        readProcessWithExitCode
          "home-agents-cleanup"
          ["--workspace-root", "/tmp", "--workspace-root", "/var"]
          ""
      code `shouldBe` ExitFailure 2
      err `shouldContain` "--workspace-root specified more than once"

    it "rejects duplicate ttl options in dry-run" $ do
      (code, _, err) <-
        readProcessWithExitCode
          "home-agents-cleanup"
          ["--workspace-root", "/tmp", "--ttl-days", "30", "--ttl-days", "60"]
          ""
      code `shouldBe` ExitFailure 2
      err `shouldContain` "--ttl-days specified more than once"

    it "rejects duplicate task options" $ do
      (code, _, err) <-
        readProcessWithExitCode
          "home-agents-cleanup"
          ["delete", "--workspace-root", "/tmp", "--task", "task-a", "--task", "task-b", "--generation", "1"]
          ""
      code `shouldBe` ExitFailure 2
      err `shouldContain` "specified more than once"

    it "refuses apply when the generation does not match" $
      withStoppedTask $ \root task -> do
        let rawTask = T.unpack (taskIdText task)
            session = root </> "sessions" </> rawTask </> "session.jsonl"
        beforeBytes <- BS.readFile session
        (code, _, err) <-
          readProcessWithExitCode
            "home-agents-cleanup"
            ["delete", "--workspace-root", root, "--task", rawTask, "--generation", "2", "--apply", "--confirm", rawTask, "--operator", "test-operator"]
            ""
        code `shouldBe` ExitFailure 1
        err `shouldContain` "generation_mismatch"
        Retention.readRetentionRecord root task `shouldReturn` Right Nothing
        doesDirectoryExist (root </> rawTask) `shouldReturn` True
        BS.readFile session `shouldReturn` beforeBytes

    it "refuses an operator label too large for the final record" $
      withStoppedTask $ \root task -> do
        let rawTask = T.unpack (taskIdText task)
        (code, _, err) <-
          readProcessWithExitCode
            "home-agents-cleanup"
            ["delete", "--workspace-root", root, "--task", rawTask, "--generation", "1", "--apply", "--confirm", rawTask, "--operator", T.unpack (T.replicate 20000 "a")]
            ""
        code `shouldBe` ExitFailure 1
        err `shouldContain` "state_too_large"
        Retention.readRetentionRecord root task `shouldReturn` Right Nothing
        doesDirectoryExist (root </> rawTask) `shouldReturn` True

    it "refuses a task with a Failed retention record" $
      withStoppedTask $ \root task -> do
        let rawTask = T.unpack (taskIdText task)
        writeRetention root task
          (mkRetentionRecord (taskIdText task) 1 (addUTCTime (-31 * 86400) testNow) Retention.RetentionFailed testNow (Just testNow) "test" (Just "delete_failed") Nothing)
        (code, _, err) <-
          readProcessWithExitCode
            "home-agents-cleanup"
            ["delete", "--workspace-root", root, "--task", rawTask, "--generation", "1", "--apply", "--confirm", rawTask, "--operator", "test-operator"]
            ""
        code `shouldBe` ExitFailure 1
        err `shouldContain` "deletion_failed"
        doesDirectoryExist (root </> rawTask) `shouldReturn` True

    it "rejects a confirmation that differs from the task" $ do
      (code, _, err) <-
        readProcessWithExitCode
          "home-agents-cleanup"
          ["delete", "--workspace-root", "/tmp", "--task", "task-a", "--generation", "1", "--apply", "--confirm", "task-b", "--operator", "test-operator"]
          ""
      code `shouldBe` ExitFailure 2
      err `shouldContain` "must match"

    it "rejects an out-of-range ttl" $ do
      (code, _, err) <- readProcessWithExitCode "home-agents-cleanup" ["--workspace-root", "/tmp", "--ttl-days", "18446744073709551617"] ""
      code `shouldBe` ExitFailure 2
      err `shouldContain` "between 1 and 36500"

    it "rejects a relative workspace root" $ do
      (code, _, err) <- readProcessWithExitCode "home-agents-cleanup" ["--workspace-root", "relative"] ""
      code `shouldBe` ExitFailure 2
      err `shouldContain` "absolute"

  describe "cleanup dry-run scan" $ do
    it "requires the same generation and stop timestamp for revalidation" $ do
      let first = CleanupItem "task-1" (Just 1) (Just testNow) CleanupCandidate
      cleanupCandidateMatches first first `shouldBe` True
      cleanupCandidateMatches first first {cleanupGeneration = Just 2} `shouldBe` False
      cleanupCandidateMatches first first {cleanupStateModified = Just (addUTCTime 1 testNow)} `shouldBe` False

    it "detects a state-directory replacement before locking" $
      withStoppedTask $ \root task -> do
        let hook = do
              let oldState = root </> "state-old"
                  newState = root </> "state"
              renameDirectory (root </> "state") oldState
              createDirectory newState
              copyFile (oldState </> T.unpack (taskIdText task) <> ".json") (newState </> T.unpack (taskIdText task) <> ".json")
              copyFile (oldState </> T.unpack (taskIdText task) <> ".resume.json") (newState </> T.unpack (taskIdText task) <> ".resume.json")
        result <- scanCleanupAtWithHooks hook (pure ()) root 30 testNow
        case result of
          Left err -> expectationFailure err
          Right report -> do
            itemFor task report `shouldSatisfy` excludedBy "state_changed"
            cleanupHadErrors report `shouldBe` True

    it "detects a state-directory replacement under the lock" $
      withStoppedTask $ \root task -> do
        let hook = do
              let oldState = root </> "state-old"
                  newState = root </> "state"
              renameDirectory (root </> "state") oldState
              createDirectory newState
              copyFile (oldState </> T.unpack (taskIdText task) <> ".json") (newState </> T.unpack (taskIdText task) <> ".json")
              copyFile (oldState </> T.unpack (taskIdText task) <> ".resume.json") (newState </> T.unpack (taskIdText task) <> ".resume.json")
        result <- scanCleanupAtWithHooks (pure ()) hook root 30 testNow
        case result of
          Left err -> expectationFailure err
          Right report -> do
            itemFor task report `shouldSatisfy` excludedBy "state_changed"
            cleanupHadErrors report `shouldBe` True

    it "does not report a candidate that changes during revalidation" $
      withStoppedTask $ \root task -> do
        let hook = BL.writeFile (resumePath root (taskIdText task)) (encode emptyResumeState)
        result <- scanCleanupAtWithHooks (pure ()) hook root 30 testNow
        case result of
          Left err -> expectationFailure err
          Right report -> do
            itemFor task report `shouldSatisfy` excludedBy "state_changed"
            cleanupHadErrors report `shouldBe` True

    it "reports an old stopped task as a candidate" $
      withStoppedTask $ \root task -> do
        now <- pure testNow
        report <- scanOrFail root now
        itemFor task report `shouldSatisfy` isCandidate

    it "excludes a stopped task before the TTL" $
      withStoppedTaskAt (addUTCTime (-29 * 86400) testNow) $ \root task -> do
        report <- scanOrFail root testNow
        itemFor task report `shouldSatisfy` excludedBy "not_old_enough"

    it "excludes a pending stop" $
      withStoppedTask $ \root task -> do
        setResume root task (stoppedState task 1) {resumeStopPending = Just 1}
        report <- scanOrFail root testNow
        itemFor task report `shouldSatisfy` excludedBy "stop_pending"

    it "excludes a resume claim" $
      withStoppedTask $ \root task -> do
        let claim = ResumeClaim "resume-1" Claimed 1 2
        setResume root task (stoppedState task 1)
          { resumeCurrentGeneration = Just 2
          , resumeStoppedGeneration = Nothing
          , resumeStoppedAt = Nothing
          , resumeClaims = Map.singleton "resume-1" claim
          }
        report <- scanOrFail root testNow
        let item = itemFor task report
        item `shouldSatisfy` excludedBy "claim_present"
        cleanupStateModified item `shouldBe` Nothing

    it "excludes a fence" $
      withStoppedTask $ \root task -> do
        setResume root task (stoppedState task 1) {resumeFences = Set.singleton "resume-1"}
        report <- scanOrFail root testNow
        itemFor task report `shouldSatisfy` excludedBy "fence_present"

    it "excludes a task without a stopped generation" $
      withStoppedTask $ \root task -> do
        setResume root task emptyResumeState
        report <- scanOrFail root testNow
        itemFor task report `shouldSatisfy` excludedBy "not_stopped"

    it "deduplicates a task found in workspace, state, and sessions" $
      withStoppedTask $ \root task -> do
        report <- scanOrFail root testNow
        length (filter ((== taskIdText task) . cleanupTaskId) (cleanupItems report)) `shouldBe` 1

    it "discovers a resume-state-only orphan" $
      withSystemTempDirectory "home-agents-cleanup" $ \rawRoot -> do
        root <- canonicalizePath rawRoot
        task <- taskId "task-4"
        createDirectoryIfMissing True (root </> "state")
        BL.writeFile (resumePath root (taskIdText task)) (encode (stoppedState task 1))
        report <- scanOrFail root testNow
        itemFor task report `shouldSatisfy` excludedBy "workspace_missing"

    it "discovers a launch-marker-only orphan" $
      withSystemTempDirectory "home-agents-cleanup" $ \rawRoot -> do
        root <- canonicalizePath rawRoot
        task <- taskId "task-5"
        createDirectoryIfMissing True (root </> "state")
        writeFile (root </> "state" </> T.unpack (taskIdText task) <> ".resume-launch") ""
        report <- scanOrFail root testNow
        itemFor task report `shouldSatisfy` excludedBy "workspace_missing"

    it "reports a state-only orphan" $
      withSystemTempDirectory "home-agents-cleanup" $ \rawRoot -> do
        root <- canonicalizePath rawRoot
        task <- taskId "task-2"
        createDirectoryIfMissing True (root </> "state")
        State.writeLaunchRecord (State.statePath root (taskIdText task)) (launchRecord task 1)
        BL.writeFile (resumePath root (taskIdText task)) (encode (stoppedState task 1))
        report <- scanOrFail root testNow
        itemFor task report `shouldSatisfy` excludedBy "workspace_missing"

    it "reports a session-only orphan" $
      withSystemTempDirectory "home-agents-cleanup" $ \rawRoot -> do
        root <- canonicalizePath rawRoot
        task <- taskId "task-3"
        createDirectoryIfMissing True (root </> "sessions" </> T.unpack (taskIdText task))
        report <- scanOrFail root testNow
        itemFor task report `shouldSatisfy` excludedBy "workspace_missing"

    it "excludes a missing session directory" $
      withStoppedTask $ \root task -> do
        removeDirectoryIfPresent (root </> "sessions" </> T.unpack (taskIdText task))
        report <- scanOrFail root testNow
        itemFor task report `shouldSatisfy` excludedBy "session_missing"

    it "excludes a symlinked workspace" $
      withSystemTempDirectory "home-agents-cleanup" $ \rawRoot -> do
        root <- canonicalizePath rawRoot
        task <- taskId "task-1"
        createDirectoryIfMissing True (root </> "outside")
        createDirectoryLink (root </> "outside") (root </> T.unpack (taskIdText task))
        createDirectoryIfMissing True (root </> "state")
        State.writeLaunchRecord (State.statePath root (taskIdText task)) (launchRecord task 1)
        BL.writeFile (resumePath root (taskIdText task)) (encode (stoppedState task 1))
        report <- scanOrFail root testNow
        itemFor task report `shouldSatisfy` excludedBy "inspection_error"

    it "rejects an invalid resume state" $
      withStoppedTask $ \root task -> do
        writeFile (resumePath root (taskIdText task)) "{"
        report <- scanOrFail root testNow
        itemFor task report `shouldSatisfy` excludedBy "invalid_state"
        cleanupHadErrors report `shouldBe` True

    it "rejects a root with a symlink component" $
      withSystemTempDirectory "home-agents-cleanup" $ \base -> do
        createDirectoryIfMissing True (base </> "real")
        createDirectoryLink (base </> "real") (base </> "link")
        result <- scanCleanupAt (base </> "link") 30 testNow
        result `shouldSatisfy` isLeft

    it "excludes a Creating launch record" $
      withStoppedTask $ \root task -> do
        State.writeLaunchRecord (State.statePath root (taskIdText task)) (launchRecordWith Creating task 1)
        report <- scanOrFail root testNow
        itemFor task report `shouldSatisfy` excludedBy "inconsistent_state"

    it "accepts a valid state file exactly at the size limit" $
      withStoppedTask $ \root task -> do
        writePaddedState root task 65536
        report <- scanOrFail root testNow
        itemFor task report `shouldSatisfy` isCandidate

    it "rejects an oversized state file" $
      withStoppedTask $ \root task -> do
        writePaddedState root task 65537
        report <- scanOrFail root testNow
        itemFor task report `shouldSatisfy` excludedBy "state_too_large"
        cleanupHadErrors report `shouldBe` True

    it "excludes a launch generation mismatch" $
      withStoppedTask $ \root task -> do
        setResume root task (stoppedState task 2)
        report <- scanOrFail root testNow
        itemFor task report `shouldSatisfy` excludedBy "not_stopped"

    it "rejects a FIFO instead of blocking" $
      withStoppedTask $ \root task -> do
        removeFile (resumePath root (taskIdText task))
        createNamedPipe (resumePath root (taskIdText task)) 0o600
        result <- timeout 2000000 (scanCleanupAt root 30 testNow)
        result `shouldSatisfy` maybe False (either (const False) (const True))
        case result of
          Just (Right report) -> itemFor task report `shouldSatisfy` excludedBy "unsafe_file_type"
          _ -> expectationFailure ("scan did not finish safely: " <> show result)

    it "excludes a candidate while the task lock is held" $
      withStoppedTask $ \root task -> do
        withHeldTaskLock root task $ do
          report <- scanOrFail root testNow
          itemFor task report `shouldSatisfy` excludedBy "lock_busy"
          cleanupHadErrors report `shouldBe` True

    it "shares the in-process gate across symlinked and real roots" $
      withStoppedTask $ \root task -> do
        cwd <- getCurrentDirectory
        let linkRoot = cwd </> ("home-agents-cleanup-link-" <> takeFileName root)
        bracket
          (createDirectoryLink root linkRoot >> pure linkRoot)
          removeFile
          (\linkedRoot -> withHeldTaskLock linkedRoot task $ do
             report <- scanOrFail root testNow
             itemFor task report `shouldSatisfy` excludedBy "lock_busy")

    it "observes cross-process lock contention" $
      withStoppedTask $ \root task -> do
        exe <- getExecutablePath
        bracket
          (createProcess (proc exe ["--hold-lock", root, T.unpack (taskIdText task)]))
          cleanupChild
          (\(_, _, _, child) -> do
             ready <- timeout 5000000 (waitForFile (root </> "lock-ready"))
             ready `shouldBe` Just ()
             scanned <- timeout 5000000 (scanOrFail root testNow)
             case scanned of
               Nothing -> expectationFailure "cleanup scan blocked on the lock"
               Just report -> itemFor task report `shouldSatisfy` excludedBy "lock_busy"
             writeFile (root </> "lock-release") ""
             exitCode <- timeout 5000000 (waitForProcess child)
             exitCode `shouldBe` Just ExitSuccess)

    it "rejects a symlink lock as unsafe" $
      withStoppedTask $ \root task -> do
        let lockPath = resumePath root (taskIdText task) <> ".lock"
            target = resumePath root (taskIdText task)
        removeFile lockPath
        createSymbolicLink target lockPath
        report <- scanOrFail root testNow
        itemFor task report `shouldSatisfy` excludedBy "lock_unsafe"
        cleanupHadErrors report `shouldBe` True

    it "refuses a FIFO write lock" $
      withStoppedTask $ \root task -> do
        removeFile (resumePath root (taskIdText task) <> ".lock")
        createNamedPipe (resumePath root (taskIdText task) <> ".lock") 0o600
        result <- try (withResumeTaskLock root (taskIdText task) (pure ())) :: IO (Either IOException ())
        result `shouldSatisfy` isLeft

    it "rejects a FIFO lock without blocking" $
      withStoppedTask $ \root task -> do
        removeFile (resumePath root (taskIdText task) <> ".lock")
        createNamedPipe (resumePath root (taskIdText task) <> ".lock") 0o600
        result <- timeout 2000000 (scanCleanupAt root 30 testNow)
        case result of
          Just (Right report) -> do
            itemFor task report `shouldSatisfy` excludedBy "lock_unsafe"
            cleanupHadErrors report `shouldBe` True
          _ -> expectationFailure ("lock scan did not finish safely: " <> show result)

    it "excludes a candidate when the task lock is missing" $
      withStoppedTask $ \root task -> do
        removeFile (resumePath root (taskIdText task) <> ".lock")
        report <- scanOrFail root testNow
        itemFor task report `shouldSatisfy` excludedBy "lock_missing"
        cleanupHadErrors report `shouldBe` True
        doesFileExist (resumePath root (taskIdText task) <> ".lock") `shouldReturn` False

    it "reads a retention record" $
      withStoppedTask $ \root task -> do
        let record = Retention.RetentionRecord
              { Retention.retentionTaskId = taskIdText task
              , Retention.retentionGeneration = 1
              , Retention.retentionStoppedAt = testNow
              , Retention.retentionPhase = Retention.RetentionDeleting
              , Retention.retentionStartedAt = testNow
              , Retention.retentionFinishedAt = Nothing
              , Retention.retentionOperator = "test"
              , Retention.retentionError = Nothing
              , Retention.retentionOperatorUid = Nothing
              , Retention.retentionOriginalFailure = Nothing
              }
        writeRetention root task record
        stored <- Retention.readRetentionRecord root task
        stored `shouldBe` Right (Just record)

    it "reads a legacy record without an operator uid" $
      withStoppedTask $ \root task -> do
        let rawTask = T.unpack (taskIdText task)
            json =
              "{\"retentionTaskId\":\"" <> rawTask <> "\",\"retentionGeneration\":1,"
                <> "\"retentionStoppedAt\":\"2026-12-13T00:00:00Z\",\"retentionPhase\":\"RetentionDeleting\","
                <> "\"retentionStartedAt\":\"2026-12-13T00:00:00Z\",\"retentionFinishedAt\":null,"
                <> "\"retentionOperator\":\"test\",\"retentionError\":null}"
        createDirectoryIfMissing True (root </> "state" </> "retention")
        writeFile (Retention.retentionPath root task) json
        result <- Retention.readRetentionRecord root task
        case result of
          Right (Just record) -> do
            Retention.retentionOperator record `shouldBe` "test"
            Retention.retentionOperatorUid record `shouldBe` Nothing
          _ -> expectationFailure ("unexpected legacy record: " <> show result)

    it "writes and replaces a retention record atomically" $
      withStoppedTask $ \root task -> do
        let deleting = mkRetentionRecord (taskIdText task) 1 testNow Retention.RetentionDeleting testNow Nothing "test" Nothing Nothing
            deleted = deleting
              { Retention.retentionPhase = Retention.RetentionDeleted
              , Retention.retentionFinishedAt = Just testNow
              }
        Retention.writeRetentionRecord root task deleting `shouldReturn` Right ()
        Retention.readRetentionRecord root task `shouldReturn` Right (Just deleting)
        Retention.writeRetentionRecord root task deleted `shouldReturn` Right ()
        Retention.readRetentionRecord root task `shouldReturn` Right (Just deleted)
        listDirectory (root </> "state" </> "retention")
          `shouldReturn` [T.unpack (taskIdText task) <> ".json"]
        mode <- fileMode <$> getFileStatus (Retention.retentionPath root task)
        mode .&. 0o777 `shouldBe` 0o600

    it "rejects a mismatched or invalid retention record without replacing the stored record" $
      withStoppedTask $ \root task -> do
        let stored = mkRetentionRecord (taskIdText task) 1 testNow Retention.RetentionDeleting testNow Nothing "test" Nothing Nothing
            mismatched = stored {Retention.retentionTaskId = "task-other"}
            invalid = stored {Retention.retentionPhase = Retention.RetentionDeleted}
            negativeUid = stored {Retention.retentionOperatorUid = Just (-1)}
            badSnapshotUid = stored {Retention.retentionOriginalFailure = Just (Retention.RetentionFailure testNow "first" (Just (-1)) (Just "delete_failed"))}
            badSnapshotError = stored {Retention.retentionOriginalFailure = Just (Retention.RetentionFailure testNow "first" Nothing (Just "unknown"))}
        Retention.writeRetentionRecord root task stored `shouldReturn` Right ()
        Retention.writeRetentionRecord root task mismatched `shouldReturn` Left "inconsistent_state"
        Retention.writeRetentionRecord root task invalid `shouldReturn` Left "invalid_state"
        Retention.writeRetentionRecord root task negativeUid `shouldReturn` Left "invalid_state"
        Retention.writeRetentionRecord root task badSnapshotUid `shouldReturn` Left "invalid_state"
        Retention.writeRetentionRecord root task badSnapshotError `shouldReturn` Left "invalid_state"
        Retention.readRetentionRecord root task `shouldReturn` Right (Just stored)

    it "removes the temporary file when the final rename fails" $
      withStoppedTask $ \root task -> do
        let record = mkRetentionRecord (taskIdText task) 1 testNow Retention.RetentionDeleting testNow Nothing "test" Nothing Nothing
            target = Retention.retentionPath root task
        createDirectoryIfMissing True (root </> "state" </> "retention")
        createDirectory target
        Retention.writeRetentionRecord root task record `shouldReturn` Left "state_unwritable"
        listDirectory (root </> "state" </> "retention")
          `shouldReturn` [T.unpack (taskIdText task) <> ".json"]

    it "rejects an oversized retention record before writing" $
      withStoppedTask $ \root task -> do
        let oversized = mkRetentionRecord (taskIdText task) 1 testNow Retention.RetentionDeleting testNow Nothing (T.replicate 20000 "a") Nothing Nothing
        Retention.writeRetentionRecord root task oversized `shouldReturn` Left "state_too_large"
        doesFileExist (Retention.retentionPath root task) `shouldReturn` False

    it "refuses to write through a symlinked retention namespace" $
      withStoppedTask $ \root task -> do
        let target = root </> "state" </> "retention-target"
            record = mkRetentionRecord (taskIdText task) 1 testNow Retention.RetentionDeleting testNow Nothing "test" Nothing Nothing
        createDirectory target
        createDirectoryLink target (root </> "state" </> "retention")
        Retention.writeRetentionRecord root task record `shouldReturn` Left "state_unreadable"
        doesFileExist (target </> T.unpack (taskIdText task) <> ".json") `shouldReturn` False

    it "refuses a regular-file retention namespace" $
      withStoppedTask $ \root task -> do
        let record = mkRetentionRecord (taskIdText task) 1 testNow Retention.RetentionDeleting testNow Nothing "test" Nothing Nothing
        writeFile (root </> "state" </> "retention") "keep"
        Retention.writeRetentionRecord root task record `shouldReturn` Left "unsafe_file_type"
        readFile (root </> "state" </> "retention") `shouldReturn` "keep"

    it "replaces a symlinked retention record without following it" $
      withStoppedTask $ \root task -> do
        let target = root </> "retention-target"
            record = mkRetentionRecord (taskIdText task) 1 testNow Retention.RetentionDeleting testNow Nothing "test" Nothing Nothing
        createDirectoryIfMissing True (root </> "state" </> "retention")
        writeFile target "keep"
        createSymbolicLink target (Retention.retentionPath root task)
        Retention.writeRetentionRecord root task record `shouldReturn` Right ()
        Retention.readRetentionRecord root task `shouldReturn` Right (Just record)
        readFile target `shouldReturn` "keep"

    it "excludes a task with a deleting retention record" $
      withStoppedTask $ \root task -> do
        writeRetention root task
          (mkRetentionRecord (taskIdText task) 1 testNow Retention.RetentionDeleting testNow Nothing "test" Nothing Nothing)
        report <- scanOrFail root testNow
        itemFor task report `shouldSatisfy` excludedBy "deletion_in_progress"

    it "discovers a deleted task from its retention record after workspace removal" $
      withStoppedTask $ \root task -> do
        writeRetention root task
          (mkRetentionRecord (taskIdText task) 1 testNow Retention.RetentionDeleted testNow (Just testNow) "test" Nothing Nothing)
        removeDirectoryRecursive (root </> T.unpack (taskIdText task))
        report <- scanOrFail root testNow
        itemFor task report `shouldSatisfy` excludedBy "deletion_recorded"

    it "excludes a task with a failed retention record" $
      withStoppedTask $ \root task -> do
        writeRetention root task
          (mkRetentionRecord (taskIdText task) 1 (addUTCTime (-31 * 86400) testNow) Retention.RetentionFailed testNow (Just testNow) "test" (Just "delete_failed") Nothing)
        report <- scanOrFail root testNow
        itemFor task report `shouldSatisfy` excludedBy "deletion_failed"

    it "rejects a failed retention record with an unknown error code" $
      withStoppedTask $ \root task -> do
        writeRetention root task
          (mkRetentionRecord (taskIdText task) 1 (addUTCTime (-31 * 86400) testNow) Retention.RetentionFailed testNow (Just testNow) "test" (Just "prompt content") Nothing)
        report <- scanOrFail root testNow
        itemFor task report `shouldSatisfy` excludedBy "invalid_state"

    it "excludes a task whose retention record names another task" $
      withStoppedTask $ \root task -> do
        writeRetention root task
          (mkRetentionRecord "task-other" 1 testNow Retention.RetentionDeleting testNow Nothing "test" Nothing Nothing)
        report <- scanOrFail root testNow
        itemFor task report `shouldSatisfy` excludedBy "inconsistent_state"

    it "rejects a symlinked retention record" $
      withStoppedTask $ \root task -> do
        createDirectoryIfMissing True (root </> "state" </> "retention")
        createSymbolicLink (root </> "missing") (Retention.retentionPath root task)
        report <- scanOrFail root testNow
        itemFor task report `shouldSatisfy` excludedBy "state_unreadable"

    it "rejects a FIFO retention record without blocking" $
      withStoppedTask $ \root task -> do
        createDirectoryIfMissing True (root </> "state" </> "retention")
        createNamedPipe (Retention.retentionPath root task) 0o600
        result <- timeout 5000000 (scanOrFail root testNow)
        case result of
          Nothing -> expectationFailure "cleanup scan blocked on a FIFO"
          Just report -> itemFor task report `shouldSatisfy` excludedBy "unsafe_file_type"

    it "fails closed for a symlinked retention namespace" $
      withStoppedTask $ \root _ -> do
        createDirectoryLink (root </> "missing") (root </> "state" </> "retention")
        result <- scanCleanupAt root 30 testNow
        result `shouldSatisfy` isLeft

    it "fails closed when the retention namespace links to an existing directory" $
      withStoppedTask $ \root _ -> do
        createDirectory (root </> "state" </> "retention-target")
        createDirectoryLink (root </> "state" </> "retention-target") (root </> "state" </> "retention")
        result <- scanCleanupAt root 30 testNow
        result `shouldSatisfy` isLeft

    it "fails closed for a regular-file retention namespace" $
      withStoppedTask $ \root _ -> do
        writeFile (root </> "state" </> "retention") ""
        result <- scanCleanupAt root 30 testNow
        result `shouldSatisfy` isLeft

    it "rejects an oversized retention record" $
      withStoppedTask $ \root task -> do
        createDirectoryIfMissing True (root </> "state" </> "retention")
        BS.writeFile (Retention.retentionPath root task) (BS.replicate 20000 32)
        report <- scanOrFail root testNow
        itemFor task report `shouldSatisfy` excludedBy "state_too_large"

    it "does not report a candidate when a retention record appears before locking" $
      withStoppedTask $ \root task -> do
        let hook = writeRetention root task
              (mkRetentionRecord (taskIdText task) 1 testNow Retention.RetentionDeleting testNow Nothing "test" Nothing Nothing)
        result <- scanCleanupAtWithHooks hook (pure ()) root 30 testNow
        case result of
          Left err -> expectationFailure err
          Right report -> do
            itemFor task report `shouldSatisfy` excludedBy "deletion_in_progress"
            cleanupHadErrors report `shouldBe` False

    it "becomes state_changed when a malformed retention record appears before locking" $
      withStoppedTask $ \root task -> do
        let hook = do
              createDirectoryIfMissing True (root </> "state" </> "retention")
              BS.writeFile (Retention.retentionPath root task) "{"
        result <- scanCleanupAtWithHooks hook (pure ()) root 30 testNow
        case result of
          Left err -> expectationFailure err
          Right report -> do
            itemFor task report `shouldSatisfy` excludedBy "state_changed"
            cleanupHadErrors report `shouldBe` True

    it "reports deletion_recorded when a deleted record and workspace removal appear before locking" $
      withStoppedTask $ \root task -> do
        let hook = do
              writeRetention root task
                (mkRetentionRecord (taskIdText task) 1 testNow Retention.RetentionDeleted testNow (Just testNow) "test" Nothing Nothing)
              removeDirectoryRecursive (root </> T.unpack (taskIdText task))
        result <- scanCleanupAtWithHooks hook (pure ()) root 30 testNow
        case result of
          Left err -> expectationFailure err
          Right report -> do
            itemFor task report `shouldSatisfy` excludedBy "deletion_recorded"
            cleanupHadErrors report `shouldBe` False

    it "rejects a malformed retention record" $
      withStoppedTask $ \root task -> do
        createDirectoryIfMissing True (root </> "state" </> "retention")
        BS.writeFile (Retention.retentionPath root task) "{"
        report <- scanOrFail root testNow
        itemFor task report `shouldSatisfy` excludedBy "invalid_state"

    it "does not report a candidate when a launch marker appears before locking" $
      withStoppedTask $ \root task -> do
        let hook = writeFile (root </> "state" </> T.unpack (taskIdText task) <> ".resume-launch") ""
        result <- scanCleanupAtWithHooks hook (pure ()) root 30 testNow
        case result of
          Left err -> expectationFailure err
          Right report -> itemFor task report `shouldSatisfy` excludedBy "state_changed"

    it "excludes a candidate while a resume launch marker exists" $
      withStoppedTask $ \root task -> do
        writeFile (root </> "state" </> T.unpack (taskIdText task) <> ".resume-launch") ""
        report <- scanOrFail root testNow
        itemFor task report `shouldSatisfy` excludedBy "launch_marker_present"

    it "treats legacy state without a stopped-at key as missing evidence" $
      withStoppedTask $ \root task -> do
        writeFile (resumePath root (taskIdText task)) "{\"resumeCurrentGeneration\":1,\"resumeStoppedGeneration\":1,\"resumeClaims\":{},\"resumeFences\":[]}"
        setModificationTime (resumePath root (taskIdText task)) (addUTCTime (-31 * 86400) testNow)
        report <- scanOrFail root testNow
        itemFor task report `shouldSatisfy` excludedBy "missing_evidence"
        cleanupHadErrors report `shouldBe` True

    it "does not fall back to mtime when the stop timestamp is missing" $
      withStoppedTask $ \root task -> do
        setResume root task emptyResumeState {resumeCurrentGeneration = Just 1, resumeStoppedGeneration = Just 1}
        setModificationTime (resumePath root (taskIdText task)) (addUTCTime (-31 * 86400) testNow)
        report <- scanOrFail root testNow
        itemFor task report `shouldSatisfy` excludedBy "missing_evidence"
        cleanupHadErrors report `shouldBe` True

    it "uses the stop timestamp rather than file mtime" $
      withStoppedTaskAt testNow $ \root task -> do
        setModificationTime (resumePath root (taskIdText task)) (addUTCTime (-31 * 86400) testNow)
        report <- scanOrFail root testNow
        itemFor task report `shouldSatisfy` excludedBy "not_old_enough"

    it "rejects a future timestamp" $
      withStoppedTaskAt (addUTCTime 86400 testNow) $ \root task -> do
        report <- scanOrFail root testNow
        itemFor task report `shouldSatisfy` excludedBy "invalid_timestamp"

    it "does not modify task files" $
      withStoppedTask $ \root task -> do
        let path = resumePath root (taskIdText task)
        beforeBytes <- BS.readFile path
        beforeModified <- getModificationTime path
        _ <- scanOrFail root testNow
        afterBytes <- BS.readFile path
        afterModified <- getModificationTime path
        afterBytes `shouldBe` beforeBytes
        afterModified `shouldBe` beforeModified

    it "does not treat reserved names as tasks" $
      withStoppedTask $ \root _ -> do
        createDirectoryIfMissing True (root </> "sessions" </> "sessions")
        writeFile (root </> "state" </> "state.json") "{}"
        report <- scanOrFail root testNow
        cleanupItems report `shouldSatisfy` all ((\name -> name /= "state" && name /= "sessions") . cleanupTaskId)

    it "ignores invalid directory names" $
      withStoppedTask $ \root _ -> do
        createDirectoryIfMissing True (root </> "bad name")
        report <- scanOrFail root testNow
        cleanupItems report `shouldSatisfy` all ((/= T.pack "bad name") . cleanupTaskId)

  describe "audit events" $ do
    it "records deletion start and result without task content" $
      withStoppedTask $ \root task -> do
        let rawTask = T.unpack (taskIdText task)
        (code, _, err) <-
          readProcessWithExitCode
            "home-agents-cleanup"
            ["delete", "--workspace-root", root, "--task", rawTask, "--generation", "1", "--apply", "--confirm", rawTask, "--operator", "audit-operator"]
            ""
        code `shouldBe` ExitSuccess
        err `shouldBe` ""
        events <- readAuditEvents root
        map Audit.auditResult events `shouldBe` [Audit.AuditStarted, Audit.AuditCompleted]
        map Audit.auditOperation events `shouldBe` ["delete", "delete"]
        map Audit.auditTaskId events `shouldBe` [taskIdText task, taskIdText task]
        map Audit.auditGeneration events `shouldBe` [1, 1]
        map Audit.auditOperator events `shouldBe` ["audit-operator", "audit-operator"]
        map Audit.auditReason events `shouldBe` [Nothing, Nothing]
        bytes <- BS.readFile (Audit.auditLogPath root)
        BS8.isInfixOf "prompt" bytes `shouldBe` False
        BS8.isInfixOf "sessionHeader" bytes `shouldBe` False
        mode <- fileMode <$> getFileStatus (Audit.auditLogPath root)
        mode .&. 0o777 `shouldBe` 0o600

    it "refuses deletion when the audit path is unsafe" $
      withStoppedTask $ \root task -> do
        let target = root </> "outside-audit"
            marker = target </> "keep"
            sessions = root </> "sessions"
        createDirectory target
        writeFile marker "keep"
        createDirectoryLink target (root </> "state" </> "audit")
        (code, _, err) <-
          readProcessWithExitCode
            "home-agents-cleanup"
            ["delete", "--workspace-root", root, "--task", T.unpack (taskIdText task), "--generation", "1", "--apply", "--confirm", T.unpack (taskIdText task), "--operator", "audit-operator"]
            ""
        code `shouldBe` ExitFailure 1
        err `shouldContain` "audit unavailable"
        doesDirectoryExist (root </> T.unpack (taskIdText task)) `shouldReturn` True
        Retention.readRetentionRecord root task `shouldReturn` Right Nothing
        readFile marker `shouldReturn` "keep"
        doesDirectoryExist sessions `shouldReturn` True

    it "refuses an audit file with unsafe permissions" $
      withStoppedTask $ \root task -> do
        let rawTask = T.unpack (taskIdText task)
            auditDir = root </> "state" </> "audit"
            auditFile = Audit.auditLogPath root
        createDirectoryIfMissing True auditDir
        setFileMode auditDir 0o700
        writeFile auditFile "\n"
        setFileMode auditFile 0o644
        (code, _, err) <-
          readProcessWithExitCode
            "home-agents-cleanup"
            ["delete", "--workspace-root", root, "--task", rawTask, "--generation", "1", "--apply", "--confirm", rawTask, "--operator", "audit-operator"]
            ""
        code `shouldBe` ExitFailure 1
        err `shouldContain` "audit unavailable"
        doesDirectoryExist (root </> rawTask) `shouldReturn` True
        Retention.readRetentionRecord root task `shouldReturn` Right Nothing

    it "refuses a symlinked audit file" $
      withStoppedTask $ \root task -> do
        let rawTask = T.unpack (taskIdText task)
            target = root </> "audit-target"
            auditFile = Audit.auditLogPath root
        createDirectoryIfMissing True (root </> "state" </> "audit")
        setFileMode (root </> "state" </> "audit") 0o700
        writeFile target "\n"
        setFileMode target 0o600
        createSymbolicLink target auditFile
        (code, _, err) <-
          readProcessWithExitCode
            "home-agents-cleanup"
            ["delete", "--workspace-root", root, "--task", rawTask, "--generation", "1", "--apply", "--confirm", rawTask, "--operator", "audit-operator"]
            ""
        code `shouldBe` ExitFailure 1
        err `shouldContain` "audit unavailable"
        doesDirectoryExist (root </> rawTask) `shouldReturn` True
        readFile target `shouldReturn` "\n"

    it "refuses a hard-linked audit file" $
      withStoppedTask $ \root task -> do
        let rawTask = T.unpack (taskIdText task)
            target = root </> "audit-target"
            auditFile = Audit.auditLogPath root
        createDirectoryIfMissing True (root </> "state" </> "audit")
        setFileMode (root </> "state" </> "audit") 0o700
        writeFile target "\n"
        setFileMode target 0o600
        createLink target auditFile
        (code, _, err) <-
          readProcessWithExitCode
            "home-agents-cleanup"
            ["delete", "--workspace-root", root, "--task", rawTask, "--generation", "1", "--apply", "--confirm", rawTask, "--operator", "audit-operator"]
            ""
        code `shouldBe` ExitFailure 1
        err `shouldContain` "audit unavailable"
        doesDirectoryExist (root </> rawTask) `shouldReturn` True

    it "refuses deletion while the audit lock is held" $
      withStoppedTask $ \root task -> do
        let rawTask = T.unpack (taskIdText task)
            auditFile = Audit.auditLogPath root
        createDirectoryIfMissing True (root </> "state" </> "audit")
        setFileMode (root </> "state" </> "audit") 0o700
        writeFile auditFile "\n"
        setFileMode auditFile 0o600
        fd <- openFd auditFile ReadWrite defaultFileFlags {nofollow = True, cloexec = True}
        setLock fd (WriteLock, AbsoluteSeek, 0, 0)
        (code, _, err) <-
          readProcessWithExitCode
            "home-agents-cleanup"
            ["delete", "--workspace-root", root, "--task", rawTask, "--generation", "1", "--apply", "--confirm", rawTask, "--operator", "audit-operator"]
            ""
        setLock fd (Unlock, AbsoluteSeek, 0, 0)
        closeFd fd
        code `shouldBe` ExitFailure 1
        err `shouldContain` "audit_busy"
        doesDirectoryExist (root </> rawTask) `shouldReturn` True
        Retention.readRetentionRecord root task `shouldReturn` Right Nothing

    it "refuses an incomplete audit tail" $
      withStoppedTask $ \root task -> do
        let rawTask = T.unpack (taskIdText task)
            auditFile = Audit.auditLogPath root
        createDirectoryIfMissing True (root </> "state" </> "audit")
        setFileMode (root </> "state" </> "audit") 0o700
        writeFile auditFile "{\"event\":1}"
        setFileMode auditFile 0o600
        (code, _, err) <-
          readProcessWithExitCode
            "home-agents-cleanup"
            ["delete", "--workspace-root", root, "--task", rawTask, "--generation", "1", "--apply", "--confirm", rawTask, "--operator", "audit-operator"]
            ""
        code `shouldBe` ExitFailure 1
        err `shouldContain` "audit_corrupt"
        doesDirectoryExist (root </> rawTask) `shouldReturn` True
        Retention.readRetentionRecord root task `shouldReturn` Right Nothing

    it "records recovery audit events" $
      withStoppedTask $ \root task -> do
        let rawTask = T.unpack (taskIdText task)
        writeRetention root task
          (mkRetentionRecord (taskIdText task) 1 (addUTCTime (-31 * 86400) testNow) Retention.RetentionFailed testNow (Just testNow) "first" (Just "delete_failed") Nothing)
        (code, _, err) <-
          readProcessWithExitCode
            "home-agents-cleanup"
            ["recover", "--workspace-root", root, "--task", rawTask, "--generation", "1", "--apply", "--confirm", rawTask, "--operator", "recovery-operator"]
            ""
        code `shouldBe` ExitSuccess
        err `shouldBe` ""
        events <- readAuditEvents root
        map Audit.auditOperation events `shouldBe` ["recover", "recover"]
        map Audit.auditResult events `shouldBe` [Audit.AuditStarted, Audit.AuditCompleted]
        map Audit.auditOperator events `shouldBe` ["recovery-operator", "recovery-operator"]

    it "lists audit events without modifying the log" $
      withStoppedTask $ \root task -> do
        let rawTask = T.unpack (taskIdText task)
        (_, _, _) <-
          readProcessWithExitCode
            "home-agents-cleanup"
            ["delete", "--workspace-root", root, "--task", rawTask, "--generation", "1", "--apply", "--confirm", rawTask, "--operator", "audit-operator"]
            ""
        before <- BS.readFile (Audit.auditLogPath root)
        (code, out, err) <- readProcessWithExitCode "home-agents-cleanup" ["audit", "--workspace-root", root] ""
        code `shouldBe` ExitSuccess
        err `shouldBe` ""
        out `shouldContain` "operation=delete"
        out `shouldContain` "result=started"
        out `shouldContain` "result=completed"
        out `shouldContain` "audit events=2 shown=2"
        BS.readFile (Audit.auditLogPath root) `shouldReturn` before
        (_, limited, _) <- readProcessWithExitCode "home-agents-cleanup" ["audit", "--workspace-root", root, "--limit", "1"] ""
        limited `shouldContain` "result=completed"
        limited `shouldContain` "audit events=2 shown=1"
        (_, reordered, _) <- readProcessWithExitCode "home-agents-cleanup" ["audit", "--limit", "1", "--workspace-root", root] ""
        reordered `shouldContain` "audit events=2 shown=1"

    it "reports an empty audit log" $
      withStoppedTask $ \root _ -> do
        (code, out, _) <- readProcessWithExitCode "home-agents-cleanup" ["audit", "--workspace-root", root] ""
        code `shouldBe` ExitSuccess
        out `shouldContain` "audit events=0 shown=0"
        doesDirectoryExist (root </> "state" </> "audit") `shouldReturn` False

    it "refuses to append beyond the audit size cap and to corrupt logs" $
      withStoppedTask $ \root _ -> do
        let auditDir = root </> "state" </> "audit"
            auditFile = Audit.auditLogPath root
            event = Audit.AuditEvent "event-1" testNow "delete" Audit.AuditStarted "task-1" 1 "operator" (Just 1) Nothing
        createDirectoryIfMissing True auditDir
        setFileMode auditDir 0o700
        BS.writeFile auditFile "x"
        setFileMode auditFile 0o600
        setFileSize auditFile (fromIntegral (64 * 1024 * 1024 + 1))
        Audit.appendAuditEvent root event `shouldReturn` Left "state_too_large"
        writeFile auditFile "not json\n"
        setFileMode auditFile 0o600
        Audit.appendAuditEvent root event `shouldReturn` Left "audit_corrupt"

    it "rejects audit and retention roots through an ancestor symlink" $
      withSystemTempDirectory "home-agents-ancestor-symlink" $ \base -> do
        let realRoot = base </> "real"
            linkRoot = base </> "link"
            auditDir = realRoot </> "state" </> "audit"
            event = Audit.AuditEvent "event-1" testNow "delete" Audit.AuditStarted "task-1" 1 "operator" (Just 1) Nothing
        createDirectoryIfMissing True auditDir
        setFileMode auditDir 0o700
        createDirectoryLink realRoot linkRoot
        task <- taskId "task-1"
        Audit.appendAuditEvent linkRoot event `shouldReturn` Left "state_unreadable"
        Audit.readAuditEvents linkRoot `shouldReturn` Left "state_unreadable"
        Audit.pruneAuditEvents linkRoot testNow True `shouldReturn` Left "state_unreadable"
        doesFileExist (Audit.auditLogPath realRoot) `shouldReturn` False
        Retention.readRetentionRecord linkRoot task `shouldReturn` Left "state_unreadable"
        let record = mkRetentionRecord (taskIdText task) 1 testNow Retention.RetentionDeleting testNow Nothing "test" Nothing Nothing
        Retention.writeRetentionRecord linkRoot task record `shouldReturn` Left "state_unreadable"
        doesDirectoryExist (realRoot </> "state" </> "retention") `shouldReturn` False

    it "rejects an unterminated audit event" $
      withStoppedTask $ \root _ -> do
        let auditDir = root </> "state" </> "audit"
            event = Audit.AuditEvent "event-1" testNow "delete" Audit.AuditStarted "task-1" 1 "operator" (Just 1) Nothing
        createDirectoryIfMissing True auditDir
        setFileMode auditDir 0o700
        BS.writeFile (Audit.auditLogPath root) (BL.toStrict (encode event))
        setFileMode (Audit.auditLogPath root) 0o600
        (code, _, err) <- readProcessWithExitCode "home-agents-cleanup" ["audit", "--workspace-root", root] ""
        code `shouldBe` ExitFailure 1
        err `shouldContain` "audit_corrupt"

    it "rejects an invalid audit log" $
      withStoppedTask $ \root _ -> do
        let auditDir = root </> "state" </> "audit"
        createDirectoryIfMissing True auditDir
        setFileMode auditDir 0o700
        writeFile (Audit.auditLogPath root) "not json"
        setFileMode (Audit.auditLogPath root) 0o600
        (code, _, err) <- readProcessWithExitCode "home-agents-cleanup" ["audit", "--workspace-root", root] ""
        code `shouldBe` ExitFailure 1
        err `shouldContain` "audit read failed"

  describe "audit retention pruning" $ do
    it "prunes only events older than the cutoff" $
      withStoppedTask $ \root _ -> do
        let auditDir = root </> "state" </> "audit"
            cutoff = UTCTime (fromGregorian 2025 6 1) 0
            oldEvent name = Audit.AuditEvent (T.pack name) (UTCTime (fromGregorian 2024 1 1) 0) "delete" Audit.AuditCompleted "task-old" 1 "operator" (Just 1) Nothing
            boundaryEvent = Audit.AuditEvent "boundary" cutoff "delete" Audit.AuditCompleted "task-boundary" 1 "operator" (Just 1) Nothing
            newEvent = Audit.AuditEvent "new" testNow "delete" Audit.AuditCompleted "task-new" 1 "operator" (Just 1) Nothing
        createDirectoryIfMissing True auditDir
        setFileMode auditDir 0o700
        BS.writeFile (Audit.auditLogPath root) (BS.concat [BL.toStrict (encode event) <> "\n" | event <- [oldEvent "old-1", oldEvent "old-2", boundaryEvent, newEvent]])
        setFileMode (Audit.auditLogPath root) 0o600
        before <- BS.readFile (Audit.auditLogPath root)
        (code, out, err) <- readProcessWithExitCode "home-agents-cleanup" ["audit-prune", "--workspace-root", root, "--before", "2025-06-01T00:00:00Z"] ""
        code `shouldBe` ExitSuccess
        err `shouldBe` ""
        out `shouldContain` "mode=dry-run pruned=2 retained=2"
        let confirmToken = case [drop (length ("audit prune confirm=" :: String)) line | line <- lines out, "audit prune confirm=" `isPrefixOf` line] of
              token : _ -> token
              [] -> ""
        confirmToken `shouldSatisfy` (not . null)
        BS.readFile (Audit.auditLogPath root) `shouldReturn` before
        (applyCode, applyOut, applyErr) <- readProcessWithExitCode "home-agents-cleanup" ["audit-prune", "--workspace-root", root, "--before", "2025-06-01T00:00:00Z", "--apply", "--reason", "90-day retention", "--operator", "audit-operator", "--confirm", confirmToken] ""
        applyCode `shouldBe` ExitSuccess
        applyErr `shouldBe` ""
        applyOut `shouldContain` "mode=applied pruned=2 retained=3"
        eventsResult <- Audit.readAuditEvents root
        case eventsResult of
          Left message -> expectationFailure message
          Right events -> do
            map Audit.auditEventId (take 2 events) `shouldBe` ["boundary", "new"]
            length events `shouldBe` 4
            map Audit.auditOperation (drop 2 events) `shouldBe` ["audit_prune", "audit_prune"]
            map Audit.auditResult events `shouldBe` [Audit.AuditCompleted, Audit.AuditCompleted, Audit.AuditStarted, Audit.AuditCompleted]
            map Audit.auditReason (drop 2 events) `shouldBe` [Just "90-day retention", Nothing]
        doesFileExist (Audit.auditLogPath root <> ".pruned-backup") `shouldReturn` False

    it "refuses pruning when a recovery backup already exists" $
      withStoppedTask $ \root _ -> do
        let auditDir = root </> "state" </> "audit"
            oldEvent = Audit.AuditEvent "old" (UTCTime (fromGregorian 2024 1 1) 0) "delete" Audit.AuditCompleted "task-old" 1 "operator" (Just 1) Nothing
            backup = Audit.auditLogPath root <> ".pruned-backup"
        createDirectoryIfMissing True auditDir
        setFileMode auditDir 0o700
        BS.writeFile (Audit.auditLogPath root) (BL.toStrict (encode oldEvent) <> "\n")
        setFileMode (Audit.auditLogPath root) 0o600
        BS.writeFile backup (BL.toStrict (encode oldEvent) <> "\n")
        setFileMode backup 0o600
        auditBefore <- BS.readFile (Audit.auditLogPath root)
        backupBefore <- BS.readFile backup
        (_, dryOut, _) <- readProcessWithExitCode "home-agents-cleanup" ["audit-prune", "--workspace-root", root, "--before", "2025-06-01T00:00:00Z"] ""
        let confirmToken = case [drop (length ("audit prune confirm=" :: String)) line | line <- lines dryOut, "audit prune confirm=" `isPrefixOf` line] of
              token : _ -> token
              [] -> ""
        (code, _, err) <- readProcessWithExitCode "home-agents-cleanup" ["audit-prune", "--workspace-root", root, "--before", "2025-06-01T00:00:00Z", "--apply", "--operator", "audit-operator", "--confirm", confirmToken] ""
        code `shouldBe` ExitFailure 1
        err `shouldContain` "backup_exists"
        BS.readFile (Audit.auditLogPath root) `shouldReturn` auditBefore
        BS.readFile backup `shouldReturn` backupBefore

    it "lets --workspace-root override the environment default" $
      withStoppedTask $ \root _ -> do
        env <- getEnvironment
        let configured = ("HOME_AGENTS_HELPER_WORKSPACE_ROOT", root) : filter ((/= "HOME_AGENTS_HELPER_WORKSPACE_ROOT") . fst) env
            command = (proc "home-agents-cleanup" ["audit-prune", "--workspace-root", root, "--before", "2025-06-01T00:00:00Z"]) {env = Just configured}
        (code, out, err) <- readCreateProcessWithExitCode command ""
        code `shouldBe` ExitSuccess
        err `shouldBe` ""
        out `shouldContain` "pruned=0"

    it "rejects a cutoff in the future" $
      withStoppedTask $ \root _ -> do
        let auditDir = root </> "state" </> "audit"
            event = Audit.AuditEvent "old" (UTCTime (fromGregorian 2024 1 1) 0) "delete" Audit.AuditCompleted "task-old" 1 "operator" (Just 1) Nothing
        createDirectoryIfMissing True auditDir
        setFileMode auditDir 0o700
        BS.writeFile (Audit.auditLogPath root) (BL.toStrict (encode event) <> "\n")
        setFileMode (Audit.auditLogPath root) 0o600
        before <- BS.readFile (Audit.auditLogPath root)
        (code, _, err) <- readProcessWithExitCode "home-agents-cleanup" ["audit-prune", "--workspace-root", root, "--before", "2999-01-01T00:00:00Z"] ""
        code `shouldBe` ExitFailure 1
        err `shouldContain` "--before must not be in the future"
        BS.readFile (Audit.auditLogPath root) `shouldReturn` before

  describe "retention deletion execution" $ do
    it "records Deleted after removing the workspace and session" $
      withStoppedTask $ \root task -> do
        result <- deleteRetainedTaskAt root 30 Nothing testNow task "test-operator"
        case result of
          Left err -> expectationFailure err
          Right (DeletionFailed record) -> expectationFailure ("unexpected deletion failure: " <> show record)
          Right (DeletionCompleted record) -> do
            uid <- fromIntegral <$> getEffectiveUserID
            Retention.retentionPhase record `shouldBe` Retention.RetentionDeleted
            Retention.retentionTaskId record `shouldBe` taskIdText task
            Retention.retentionGeneration record `shouldBe` 1
            Retention.retentionStoppedAt record `shouldBe` addUTCTime (-31 * 86400) testNow
            Retention.retentionStartedAt record `shouldBe` testNow
            Retention.retentionFinishedAt record `shouldSatisfy` maybe False (>= testNow)
            Retention.retentionOperator record `shouldBe` "test-operator"
            Retention.retentionOperatorUid record `shouldBe` Just uid
            Retention.retentionError record `shouldBe` Nothing
            Retention.readRetentionRecord root task `shouldReturn` Right (Just record)
        doesDirectoryExist (root </> T.unpack (taskIdText task)) `shouldReturn` False
        doesDirectoryExist (root </> "sessions" </> T.unpack (taskIdText task)) `shouldReturn` False

    it "records Failed and leaves the session when the session cannot be removed" $
      withStoppedTask $ \root task -> do
        uid <- getEffectiveUserID
        if uid == 0
          then pendingWith "requires a non-root test user"
          else do
            let workspace = root </> T.unpack (taskIdText task)
                session = root </> "sessions" </> T.unpack (taskIdText task)
            setFileMode session 0o500
            result <- deleteRetainedTaskAt root 30 Nothing testNow task "test-operator" `finally` setFileMode session 0o700
            case result of
              Left err -> expectationFailure err
              Right (DeletionCompleted record) -> expectationFailure ("unexpected deletion success: " <> show record)
              Right (DeletionFailed record) -> do
                Retention.retentionPhase record `shouldBe` Retention.RetentionFailed
                Retention.retentionOperatorUid record `shouldBe` Just (fromIntegral uid)
                Retention.retentionError record `shouldBe` Just "delete_failed"
            stored <- Retention.readRetentionRecord root task
            case stored of
              Right (Just found) -> do
                Retention.retentionPhase found `shouldBe` Retention.RetentionFailed
                Retention.retentionOperatorUid found `shouldBe` Just (fromIntegral uid)
                Retention.retentionError found `shouldBe` Just "delete_failed"
              _ -> expectationFailure ("unexpected stored record: " <> show stored)
            doesDirectoryExist workspace `shouldReturn` False
            doesDirectoryExist session `shouldReturn` True

    it "records Failed and leaves both trees when the workspace cannot be removed" $
      withStoppedTask $ \root task -> do
        uid <- getEffectiveUserID
        if uid == 0
          then pendingWith "requires a non-root test user"
          else do
            let workspace = root </> T.unpack (taskIdText task)
                session = root </> "sessions" </> T.unpack (taskIdText task)
            writeFile (workspace </> "keep") "keep"
            setFileMode workspace 0o500
            result <- deleteRetainedTaskAt root 30 Nothing testNow task "test-operator" `finally` setFileMode workspace 0o700
            case result of
              Left err -> expectationFailure err
              Right (DeletionCompleted record) -> expectationFailure ("unexpected deletion success: " <> show record)
              Right (DeletionFailed record) -> do
                Retention.retentionPhase record `shouldBe` Retention.RetentionFailed
                Retention.retentionOperatorUid record `shouldBe` Just (fromIntegral uid)
                Retention.retentionError record `shouldBe` Just "delete_failed"
            stored <- Retention.readRetentionRecord root task
            case stored of
              Right (Just found) -> do
                Retention.retentionPhase found `shouldBe` Retention.RetentionFailed
                Retention.retentionOperatorUid found `shouldBe` Just (fromIntegral uid)
                Retention.retentionError found `shouldBe` Just "delete_failed"
              _ -> expectationFailure ("unexpected stored record: " <> show stored)
            doesDirectoryExist workspace `shouldReturn` True
            doesDirectoryExist session `shouldReturn` True

    it "does not delete while the task lock is held" $
      withStoppedTask $ \root task -> do
        entered <- newEmptyMVar
        release <- newEmptyMVar
        done <- newEmptyMVar
        _ <- forkFinally
          (withResumeTaskLock root (taskIdText task) (putMVar entered () >> takeMVar release))
          (\_ -> putMVar done ())
        let stop = do
              void (tryPutMVar release ())
              void (timeout 2000000 (takeMVar done))
        (do
            started <- timeout 2000000 (takeMVar entered)
            started `shouldBe` Just ()
            deleteRetainedTaskAt root 30 Nothing testNow task "test-operator" `shouldReturn` Left "lock_busy"
            doesFileExist (Retention.retentionPath root task) `shouldReturn` False
          ) `finally` stop

    it "does not delete when a retention record already exists" $
      withStoppedTask $ \root task -> do
        writeRetention root task
          (mkRetentionRecord (taskIdText task) 1 testNow Retention.RetentionDeleted testNow (Just testNow) "test" Nothing Nothing)
        deleteRetainedTaskAt root 30 Nothing testNow task "test-operator" `shouldReturn` Left "deletion_recorded"
        doesDirectoryExist (root </> T.unpack (taskIdText task)) `shouldReturn` True

    it "refuses a record too large for the final write" $
      withStoppedTask $ \root task -> do
        deleteRetainedTaskAt root 30 Nothing testNow task (T.replicate 20000 "a") `shouldReturn` Left "state_too_large"
        Retention.readRetentionRecord root task `shouldReturn` Right Nothing
        doesDirectoryExist (root </> T.unpack (taskIdText task)) `shouldReturn` True

    it "rejects a different generation before deleting" $
      withStoppedTask $ \root task -> do
        let session = root </> "sessions" </> T.unpack (taskIdText task) </> "session.jsonl"
        beforeBytes <- BS.readFile session
        deleteRetainedTaskAt root 30 (Just 2) testNow task "test-operator" `shouldReturn` Left "generation_mismatch"
        Retention.readRetentionRecord root task `shouldReturn` Right Nothing
        doesDirectoryExist (root </> T.unpack (taskIdText task)) `shouldReturn` True
        BS.readFile session `shouldReturn` beforeBytes

    it "rejects a generation change between inspections" $
      withStoppedTask $ \root task -> do
        let rawTask = T.unpack (taskIdText task)
            session = root </> "sessions" </> rawTask </> "session.jsonl"
        beforeBytes <- BS.readFile session
        result <-
          deleteRetainedTaskAtWithHook
            ( do
                BL.writeFile (resumePath root (taskIdText task)) (encode (stoppedStateAt (addUTCTime (-31 * 86400) testNow) task 2))
                State.writeLaunchRecord (State.statePath root (taskIdText task)) (launchRecord task 2)
            )
            root
            30
            (Just 1)
            testNow
            task
            "test-operator"
        result `shouldBe` Left "generation_mismatch"
        Retention.readRetentionRecord root task `shouldReturn` Right Nothing
        doesDirectoryExist (root </> rawTask) `shouldReturn` True
        BS.readFile session `shouldReturn` beforeBytes

  describe "retention recovery" $ do
    it "recovers a Failed record and keeps the original failure" $
      withStoppedTask $ \root task -> do
        let failed = mkRetentionRecord (taskIdText task) 1 (addUTCTime (-31 * 86400) testNow) Retention.RetentionFailed testNow (Just testNow) "first-operator" (Just "delete_failed") (Just 42)
            originalFailure = Retention.RetentionFailure testNow "first-operator" (Just 42) (Just "delete_failed")
        writeRetention root task failed
        uid <- fromIntegral <$> getEffectiveUserID
        result <- recoverRetainedTaskAt root 1 task "second-operator"
        case result of
          Left err -> expectationFailure err
          Right (DeletionFailed record) -> expectationFailure ("unexpected recovery failure: " <> show record)
          Right (DeletionCompleted record) -> do
            Retention.retentionPhase record `shouldBe` Retention.RetentionDeleted
            Retention.retentionOperator record `shouldBe` "second-operator"
            Retention.retentionOperatorUid record `shouldBe` Just uid
            Retention.retentionOriginalFailure record `shouldBe` Just originalFailure
            Retention.retentionFinishedAt record `shouldSatisfy` maybe False (>= testNow)
        doesDirectoryExist (root </> T.unpack (taskIdText task)) `shouldReturn` False
        doesDirectoryExist (root </> "sessions" </> T.unpack (taskIdText task)) `shouldReturn` False
        stored <- Retention.readRetentionRecord root task
        case stored of
          Right (Just record) -> Retention.retentionOriginalFailure record `shouldBe` Just originalFailure
          _ -> expectationFailure ("unexpected stored record: " <> show stored)

    it "recovers when only the session remains" $
      withStoppedTask $ \root task -> do
        let failed = mkRetentionRecord (taskIdText task) 1 (addUTCTime (-31 * 86400) testNow) Retention.RetentionFailed testNow (Just testNow) "first" (Just "delete_failed") Nothing
        writeRetention root task failed
        removeDirectoryRecursive (root </> T.unpack (taskIdText task))
        result <- recoverRetainedTaskAt root 1 task "second"
        case result of
          Left err -> expectationFailure err
          Right (DeletionFailed record) -> expectationFailure ("unexpected recovery failure: " <> show record)
          Right (DeletionCompleted _) -> pure ()
        doesDirectoryExist (root </> "sessions" </> T.unpack (taskIdText task)) `shouldReturn` False

    it "recovers when only the workspace remains" $
      withStoppedTask $ \root task -> do
        let failed = mkRetentionRecord (taskIdText task) 1 (addUTCTime (-31 * 86400) testNow) Retention.RetentionFailed testNow (Just testNow) "first" (Just "delete_failed") Nothing
        writeRetention root task failed
        removeDirectoryRecursive (root </> "sessions" </> T.unpack (taskIdText task))
        result <- recoverRetainedTaskAt root 1 task "second"
        case result of
          Left err -> expectationFailure err
          Right (DeletionFailed record) -> expectationFailure ("unexpected recovery failure: " <> show record)
          Right (DeletionCompleted _) -> pure ()
        doesDirectoryExist (root </> T.unpack (taskIdText task)) `shouldReturn` False

    it "recovers when both retained trees are already absent" $
      withStoppedTask $ \root task -> do
        let failed = mkRetentionRecord (taskIdText task) 1 (addUTCTime (-31 * 86400) testNow) Retention.RetentionFailed testNow (Just testNow) "first" (Just "delete_failed") Nothing
        writeRetention root task failed
        removeDirectoryRecursive (root </> T.unpack (taskIdText task))
        removeDirectoryRecursive (root </> "sessions")
        result <- recoverRetainedTaskAt root 1 task "second"
        case result of
          Left err -> expectationFailure err
          Right (DeletionFailed record) -> expectationFailure ("unexpected recovery failure: " <> show record)
          Right (DeletionCompleted record) -> Retention.retentionPhase record `shouldBe` Retention.RetentionDeleted

    it "keeps the first failure when recovery fails again" $
      withStoppedTask $ \root task -> do
        uid <- getEffectiveUserID
        if uid == 0
          then pendingWith "requires a non-root test user"
          else do
            let session = root </> "sessions" </> T.unpack (taskIdText task)
                originalFailure = Retention.RetentionFailure testNow "first-operator" (Just 42) (Just "delete_failed")
                failed = (mkRetentionRecord (taskIdText task) 1 (addUTCTime (-31 * 86400) testNow) Retention.RetentionFailed testNow (Just testNow) "first-operator" (Just "delete_failed") (Just 42)) {Retention.retentionOriginalFailure = Just originalFailure}
            writeRetention root task failed
            setFileMode session 0o500
            result <- recoverRetainedTaskAt root 1 task "second-operator" `finally` setFileMode session 0o700
            case result of
              Left err -> expectationFailure err
              Right (DeletionCompleted record) -> expectationFailure ("unexpected recovery success: " <> show record)
              Right (DeletionFailed record) -> do
                Retention.retentionPhase record `shouldBe` Retention.RetentionFailed
                Retention.retentionOperator record `shouldBe` "second-operator"
                Retention.retentionOriginalFailure record `shouldBe` Just originalFailure
            stored <- Retention.readRetentionRecord root task
            case stored of
              Right (Just record) -> Retention.retentionOriginalFailure record `shouldBe` Just originalFailure
              _ -> expectationFailure ("unexpected stored record: " <> show stored)
            result' <- recoverRetainedTaskAt root 1 task "third-operator"
            case result' of
              Left err -> expectationFailure err
              Right (DeletionFailed record) -> expectationFailure ("unexpected recovery failure: " <> show record)
              Right (DeletionCompleted record) -> Retention.retentionOriginalFailure record `shouldBe` Just originalFailure

    it "resumes a recovery interrupted after writing Deleting" $
      withStoppedTask $ \root task -> do
        let snapshot = Retention.RetentionFailure testNow "first-operator" (Just 42) (Just "delete_failed")
            interrupted = (mkRetentionRecord (taskIdText task) 1 (addUTCTime (-31 * 86400) testNow) Retention.RetentionDeleting testNow Nothing "second-operator" Nothing (Just 43)) {Retention.retentionOriginalFailure = Just snapshot}
        writeRetention root task interrupted
        result <- recoverRetainedTaskAt root 1 task "third-operator"
        case result of
          Left err -> expectationFailure err
          Right (DeletionFailed record) -> expectationFailure ("unexpected recovery failure: " <> show record)
          Right (DeletionCompleted record) -> do
            Retention.retentionPhase record `shouldBe` Retention.RetentionDeleted
            Retention.retentionOriginalFailure record `shouldBe` Just snapshot

    it "fails closed when the sessions directory is a symlink" $
      withStoppedTask $ \root task -> do
        let sessions = root </> "sessions"
            targetTask = root </> "outside-sessions" </> T.unpack (taskIdText task)
            marker = targetTask </> "keep"
            failed = mkRetentionRecord (taskIdText task) 1 (addUTCTime (-31 * 86400) testNow) Retention.RetentionFailed testNow (Just testNow) "first" (Just "delete_failed") Nothing
        createDirectoryIfMissing True targetTask
        writeFile marker "keep"
        removeDirectoryRecursive sessions
        createDirectoryLink (root </> "outside-sessions") sessions
        writeRetention root task failed
        result <- recoverRetainedTaskAt root 1 task "second"
        case result of
          Left err -> expectationFailure err
          Right (DeletionCompleted record) -> expectationFailure ("unexpected recovery success: " <> show record)
          Right (DeletionFailed record) -> do
            Retention.retentionPhase record `shouldBe` Retention.RetentionFailed
            Retention.retentionOriginalFailure record `shouldBe` Just (Retention.RetentionFailure testNow "first" Nothing (Just "delete_failed"))
        doesDirectoryExist targetTask `shouldReturn` True
        readFile marker `shouldReturn` "keep"
        pathIsSymbolicLink sessions `shouldReturn` True
        stored <- Retention.readRetentionRecord root task
        case stored of
          Right (Just record) -> do
            Retention.retentionPhase record `shouldBe` Retention.RetentionFailed
            Retention.retentionOperator record `shouldBe` "second"
            Retention.retentionOriginalFailure record `shouldBe` Just (Retention.RetentionFailure testNow "first" Nothing (Just "delete_failed"))
          _ -> expectationFailure ("unexpected stored record: " <> show stored)

    it "fails closed when the sessions path is a regular file" $
      withStoppedTask $ \root task -> do
        let sessions = root </> "sessions"
            failed = mkRetentionRecord (taskIdText task) 1 (addUTCTime (-31 * 86400) testNow) Retention.RetentionFailed testNow (Just testNow) "first" (Just "delete_failed") Nothing
        removeDirectoryRecursive sessions
        writeFile sessions "keep"
        writeRetention root task failed
        result <- recoverRetainedTaskAt root 1 task "second"
        case result of
          Left err -> expectationFailure err
          Right (DeletionCompleted record) -> expectationFailure ("unexpected recovery success: " <> show record)
          Right (DeletionFailed record) -> Retention.retentionPhase record `shouldBe` Retention.RetentionFailed
        readFile sessions `shouldReturn` "keep"

    it "refuses recovery when the current state belongs to another generation" $
      withStoppedTask $ \root task -> do
        let stoppedAt = addUTCTime (-31 * 86400) testNow
            failed = mkRetentionRecord (taskIdText task) 1 stoppedAt Retention.RetentionFailed testNow (Just testNow) "first" (Just "delete_failed") Nothing
        writeRetention root task failed
        State.writeLaunchRecord (State.statePath root (taskIdText task)) (launchRecord task 2)
        recoverRetainedTaskAt root 1 task "second" `shouldReturn` Left "identity_launch_generation"
        doesDirectoryExist (root </> T.unpack (taskIdText task)) `shouldReturn` True
        doesDirectoryExist (root </> "sessions" </> T.unpack (taskIdText task)) `shouldReturn` True
        Retention.readRetentionRecord root task `shouldReturn` Right (Just failed)

    it "refuses recovery when the state identity is missing" $
      withStoppedTask $ \root task -> do
        let stoppedAt = addUTCTime (-31 * 86400) testNow
            failed = mkRetentionRecord (taskIdText task) 1 stoppedAt Retention.RetentionFailed testNow (Just testNow) "first" (Just "delete_failed") Nothing
        writeRetention root task failed
        removeFile (State.statePath root (taskIdText task))
        recoverRetainedTaskAt root 1 task "second" `shouldReturn` Left "identity_unknown"
        doesDirectoryExist (root </> T.unpack (taskIdText task)) `shouldReturn` True
        doesDirectoryExist (root </> "sessions" </> T.unpack (taskIdText task)) `shouldReturn` True
        Retention.readRetentionRecord root task `shouldReturn` Right (Just failed)

    it "refuses recovery for mismatched or active resume state" $
      withStoppedTask $ \root task -> do
        let stoppedAt = addUTCTime (-31 * 86400) testNow
            failed = mkRetentionRecord (taskIdText task) 1 stoppedAt Retention.RetentionFailed testNow (Just testNow) "first" (Just "delete_failed") Nothing
        writeRetention root task failed
        setResume root task (stoppedStateAt (addUTCTime (-30 * 86400) testNow) task 1)
        recoverRetainedTaskAt root 1 task "second" `shouldReturn` Left "identity_stopped_at"
        setResume root task (emptyResumeState {resumeCurrentGeneration = Just 2, resumeClaims = Map.singleton "attempt-1" (ResumeClaim "attempt-1" Claimed 1 2)})
        recoverRetainedTaskAt root 1 task "second" `shouldReturn` Left "identity_current_generation"
        setResume root task ((stoppedStateAt stoppedAt task 1) {resumeStopPending = Just 1})
        recoverRetainedTaskAt root 1 task "second" `shouldReturn` Left "identity_busy"
        setResume root task ((stoppedStateAt stoppedAt task 1) {resumeFences = Set.singleton "attempt-1"})
        recoverRetainedTaskAt root 1 task "second" `shouldReturn` Left "identity_busy"
        doesDirectoryExist (root </> T.unpack (taskIdText task)) `shouldReturn` True
        doesDirectoryExist (root </> "sessions" </> T.unpack (taskIdText task)) `shouldReturn` True
        Retention.readRetentionRecord root task `shouldReturn` Right (Just failed)

    it "refuses recovery while a started resume claim exists" $
      withStoppedTask $ \root task -> do
        let stoppedAt = addUTCTime (-31 * 86400) testNow
            failed = mkRetentionRecord (taskIdText task) 2 stoppedAt Retention.RetentionFailed testNow (Just testNow) "first" (Just "delete_failed") Nothing
            claimed = (stoppedStateAt stoppedAt task 2) {resumeClaims = Map.singleton "attempt-1" (ResumeClaim "attempt-1" Started 1 2)}
        writeRetention root task failed
        State.writeLaunchRecord (State.statePath root (taskIdText task)) (launchRecord task 2)
        setResume root task claimed
        recoverRetainedTaskAt root 2 task "second" `shouldReturn` Left "identity_busy"
        doesDirectoryExist (root </> T.unpack (taskIdText task)) `shouldReturn` True
        doesDirectoryExist (root </> "sessions" </> T.unpack (taskIdText task)) `shouldReturn` True
        Retention.readRetentionRecord root task `shouldReturn` Right (Just failed)

    it "rejects a Deleted record" $
      withStoppedTask $ \root task -> do
        writeRetention root task
          (mkRetentionRecord (taskIdText task) 1 testNow Retention.RetentionDeleted testNow (Just testNow) "test" Nothing Nothing)
        recoverRetainedTaskAt root 1 task "test-operator" `shouldReturn` Left "deletion_recorded"

    it "rejects an in-progress record without a failure snapshot" $
      withStoppedTask $ \root task -> do
        writeRetention root task
          (mkRetentionRecord (taskIdText task) 1 testNow Retention.RetentionDeleting testNow Nothing "test" Nothing Nothing)
        recoverRetainedTaskAt root 1 task "test-operator" `shouldReturn` Left "deletion_in_progress"

    it "refuses recovery when the failure snapshot would exceed the size cap" $
      withStoppedTask $ \root task -> do
        let failed = mkRetentionRecord (taskIdText task) 1 (addUTCTime (-31 * 86400) testNow) Retention.RetentionFailed testNow (Just testNow) (T.replicate 16000 "a") (Just "delete_failed") Nothing
        writeRetention root task failed
        recoverRetainedTaskAt root 1 task "second" `shouldReturn` Left "state_too_large"
        doesDirectoryExist (root </> T.unpack (taskIdText task)) `shouldReturn` True
        Retention.readRetentionRecord root task `shouldReturn` Right (Just failed)

    it "rejects a missing record" $
      withStoppedTask $ \root task -> do
        recoverRetainedTaskAt root 1 task "test-operator" `shouldReturn` Left "retention_missing"

    it "rejects a different generation before deleting" $
      withStoppedTask $ \root task -> do
        let failed = mkRetentionRecord (taskIdText task) 1 (addUTCTime (-31 * 86400) testNow) Retention.RetentionFailed testNow (Just testNow) "first" (Just "delete_failed") Nothing
        writeRetention root task failed
        recoverRetainedTaskAt root 2 task "second" `shouldReturn` Left "generation_mismatch"
        doesDirectoryExist (root </> T.unpack (taskIdText task)) `shouldReturn` True
        Retention.readRetentionRecord root task `shouldReturn` Right (Just failed)

  describe "retention recovery command" $ do
    it "prints a ready preflight for a Failed record" $
      withStoppedTask $ \root task -> do
        writeRetention root task
          (mkRetentionRecord (taskIdText task) 1 (addUTCTime (-31 * 86400) testNow) Retention.RetentionFailed testNow (Just testNow) "first" (Just "delete_failed") Nothing)
        (code, out, _) <-
          readProcessWithExitCode
            "home-agents-cleanup"
            ["recover", "--workspace-root", root, "--task", T.unpack (taskIdText task), "--generation", "1"]
            ""
        code `shouldBe` ExitSuccess
        out `shouldContain` "state=ready"
        out `shouldContain` "phase=Failed"

    it "blocks a Deleted record" $
      withStoppedTask $ \root task -> do
        writeRetention root task
          (mkRetentionRecord (taskIdText task) 1 testNow Retention.RetentionDeleted testNow (Just testNow) "test" Nothing Nothing)
        (code, out, _) <-
          readProcessWithExitCode
            "home-agents-cleanup"
            ["recover", "--workspace-root", root, "--task", T.unpack (taskIdText task), "--generation", "1"]
            ""
        code `shouldBe` ExitFailure 1
        out `shouldContain` "reason=deletion_recorded"
        doesDirectoryExist (root </> T.unpack (taskIdText task)) `shouldReturn` True
        Retention.readRetentionRecord root task
          `shouldReturn` Right (Just (mkRetentionRecord (taskIdText task) 1 testNow Retention.RetentionDeleted testNow (Just testNow) "test" Nothing Nothing))

    it "requires an operator and confirmation to recover" $
      withStoppedTask $ \root task -> do
        let base = ["recover", "--workspace-root", root, "--task", T.unpack (taskIdText task), "--generation", "1"]
        (code, _, err) <- readProcessWithExitCode "home-agents-cleanup" (base <> ["--apply"]) ""
        code `shouldBe` ExitFailure 2
        err `shouldContain` "--operator is required"
        (code', _, err') <- readProcessWithExitCode "home-agents-cleanup" (base <> ["--apply", "--operator", "second"]) ""
        code' `shouldBe` ExitFailure 2
        err' `shouldContain` "--confirm is required"

    it "recovers only after explicit confirmation" $
      withStoppedTask $ \root task -> do
        let rawTask = T.unpack (taskIdText task)
        writeRetention root task
          (mkRetentionRecord (taskIdText task) 1 (addUTCTime (-31 * 86400) testNow) Retention.RetentionFailed testNow (Just testNow) "first" (Just "delete_failed") Nothing)
        (code, _, err) <-
          readProcessWithExitCode
            "home-agents-cleanup"
            ["recover", "--workspace-root", root, "--task", rawTask, "--generation", "1", "--apply", "--confirm", "wrong", "--operator", "second"]
            ""
        code `shouldBe` ExitFailure 2
        err `shouldContain` "--confirm must match --task"
        (code', out, err') <-
          readProcessWithExitCode
            "home-agents-cleanup"
            ["recover", "--workspace-root", root, "--task", rawTask, "--generation", "1", "--apply", "--confirm", rawTask, "--operator", "second"]
            ""
        code' `shouldBe` ExitSuccess
        err' `shouldBe` ""
        out `shouldContain` "recovery completed"
        doesDirectoryExist (root </> rawTask) `shouldReturn` False
        stored <- Retention.readRetentionRecord root task
        case stored of
          Right (Just record) -> do
            Retention.retentionPhase record `shouldBe` Retention.RetentionDeleted
            Retention.retentionOperator record `shouldBe` "second"
            Retention.retentionOriginalFailure record `shouldSatisfy` maybe False ((== "first") . Retention.retentionFailureOperator)
          _ -> expectationFailure ("unexpected stored record: " <> show stored)
        (_, inspected, _) <- readProcessWithExitCode "home-agents-cleanup" ["retention", "--workspace-root", root, "--task", rawTask] ""
        inspected `shouldContain` "original_failure_operator=\"first\""

  describe "retention recovery boundary" $ do
    it "leaves an interrupted recovery to the recover command" $
      withStoppedTask $ \root task -> do
        let snapshot = Retention.RetentionFailure testNow "first" (Just 42) (Just "delete_failed")
            interrupted = (mkRetentionRecord (taskIdText task) 1 testNow Retention.RetentionDeleting testNow Nothing "second" Nothing (Just 43)) {Retention.retentionOriginalFailure = Just snapshot}
        writeRetention root task interrupted
        deleteRetainedTaskAt root 30 (Just 1) testNow task "third" `shouldReturn` Left "deletion_in_progress"
        doesDirectoryExist (root </> T.unpack (taskIdText task)) `shouldReturn` True
        Retention.readRetentionRecord root task `shouldReturn` Right (Just interrupted)

  describe "mount id parsing" $ do
    it "reads the mount id from fdinfo" $
      parseMountId "pos:\t0\nmnt_id:\t42\nino:\t1\n" `shouldBe` Just (MountId "42")

    it "rejects fdinfo without a mount id" $
      parseMountId "pos:\t0\nino:\t1\n" `shouldBe` Nothing

    it "rejects a non-numeric mount id" $ do
      parseMountId "mnt_id:\tgarbage\n" `shouldBe` Nothing
      parseMountId "mnt_id:\n" `shouldBe` Nothing

    it "treats only equal known mount ids as the same mount" $ do
      sameMount (Just (MountId "42")) (Just (MountId "42")) `shouldBe` True
      sameMount (Just (MountId "42")) (Just (MountId "43")) `shouldBe` False
      sameMount Nothing Nothing `shouldBe` (os /= "linux")
      sameMount (Just (MountId "42")) Nothing `shouldBe` False

    it "reads a mount id from a live descriptor on Linux" $
      when (os == "linux") $
        withSystemTempDirectory "home-agents-mount-id" $ \rawRoot -> do
          root <- canonicalizePath rawRoot
          withRootFd root $ \fd -> do
            result <- mountIdAt fd
            case result of
              Right (Just _) -> pure ()
              _ -> expectationFailure ("expected a mount id, got " <> show result)

    it "rejects a same-device bind mount on Linux" $
      when (os == "linux") $
        withSystemTempDirectory "home-agents-bind-mount" $ \rawRoot -> do
          root <- canonicalizePath rawRoot
          let source = root </> "source"
              target = root </> "target"
          createDirectory source
          writeFile (source </> "keep") "keep"
          createDirectory target
          mounted <- try (readProcessWithExitCode "mount" ["--bind", source, target] "") :: IO (Either IOException (ExitCode, String, String))
          case mounted of
            Left err
              | isDoesNotExistError err -> pendingWith ("mount is unavailable: " <> show err)
              | otherwise -> expectationFailure ("mount failed: " <> show err)
            Right (ExitFailure _, _, err)
              | isPermissionFailure err -> pendingWith "bind mounts require privileges"
              | otherwise -> expectationFailure ("mount failed: " <> err)
            Right (ExitSuccess, _, _) -> do
              result <- withRootFd root (\fd -> SafeDelete.deleteTreeAt fd "target")
                `finally` unmountTarget target
              result `shouldBe` Left "mount_boundary"
              readFile (source </> "keep") `shouldReturn` "keep"

  describe "safe deletion" $ do
    it "removes a directory tree without following symlinks" $
      withSystemTempDirectory "home-agents-safe-delete" $ \rawRoot -> do
        root <- canonicalizePath rawRoot
        createDirectoryIfMissing True (root </> "task" </> "nested")
        writeFile (root </> "task" </> "file") "data"
        writeFile (root </> "task" </> "nested" </> "file") "data"
        createDirectory (root </> "outside")
        writeFile (root </> "outside" </> "keep") "keep"
        createSymbolicLink (root </> "outside") (root </> "task" </> "link")
        withRootFd root $ \fd ->
          SafeDelete.deleteTreeAt fd "task" `shouldReturn` Right ()
        doesDirectoryExist (root </> "task") `shouldReturn` False
        readFile (root </> "outside" </> "keep") `shouldReturn` "keep"

    it "refuses a symlinked target" $
      withSystemTempDirectory "home-agents-safe-delete" $ \rawRoot -> do
        root <- canonicalizePath rawRoot
        createDirectory (root </> "outside")
        writeFile (root </> "outside" </> "keep") "keep"
        createSymbolicLink (root </> "outside") (root </> "link")
        withRootFd root $ \fd ->
          SafeDelete.deleteTreeAt fd "link" `shouldReturn` Left "delete_failed"
        readFile (root </> "outside" </> "keep") `shouldReturn` "keep"

    it "deletes a FIFO inside the tree without blocking" $
      withSystemTempDirectory "home-agents-safe-delete" $ \rawRoot -> do
        root <- canonicalizePath rawRoot
        createDirectory (root </> "task")
        createNamedPipe (root </> "task" </> "fifo") 0o600
        result <- withRootFd root $ \fd -> timeout 2000000 (SafeDelete.deleteTreeAt fd "task")
        result `shouldBe` Just (Right ())
        doesDirectoryExist (root </> "task") `shouldReturn` False

    it "refuses a non-directory target" $
      withSystemTempDirectory "home-agents-safe-delete" $ \rawRoot -> do
        root <- canonicalizePath rawRoot
        writeFile (root </> "file") "keep"
        withRootFd root $ \fd ->
          SafeDelete.deleteTreeAt fd "file" `shouldReturn` Left "unsafe_file_type"
        readFile (root </> "file") `shouldReturn` "keep"

    it "rejects a name that is not a single directory entry" $
      withSystemTempDirectory "home-agents-safe-delete" $ \rawRoot -> do
        root <- canonicalizePath rawRoot
        let sandbox = root </> "sandbox"
        createDirectory sandbox
        withRootFd sandbox $ \fd -> do
          SafeDelete.deleteTreeAt fd ".." `shouldReturn` Left "unsafe_path"
          SafeDelete.deleteTreeAt fd "a/b" `shouldReturn` Left "unsafe_path"
          SafeDelete.deleteTreeAt fd "a\0b" `shouldReturn` Left "unsafe_path"
          SafeDelete.deleteTreeAt fd (BS8.pack "\x12e") `shouldReturn` Left "unsafe_path"
          SafeDelete.deleteTreeAt fd (BS8.pack "\x12f") `shouldReturn` Left "unsafe_path"

    it "treats a missing target as already deleted" $
      withSystemTempDirectory "home-agents-safe-delete" $ \rawRoot -> do
        root <- canonicalizePath rawRoot
        withRootFd root $ \fd ->
          SafeDelete.deleteTreeAt fd "missing" `shouldReturn` Right ()

  describe "cleanup deletion preflight" $ do
    it "returns a non-destructive plan for a candidate" $
      withStoppedTask $ \root task -> do
        let resume = resumePath root (taskIdText task)
            launch = State.statePath root (taskIdText task)
        beforeResume <- BS.readFile resume
        beforeLaunch <- BS.readFile launch
        result <- preflightDeletionAt root 30 testNow task
        case result of
          Left err -> expectationFailure err
          Right (DeletionBlocked item _) -> expectationFailure ("unexpected exclusion: " <> show item)
          Right (DeletionReady plan) -> do
            deletionTaskId plan `shouldBe` taskIdText task
            deletionGeneration plan `shouldBe` 1
            deletionStoppedAt plan `shouldBe` addUTCTime (-31 * 86400) testNow
            deletionWorkspace plan `shouldBe` root </> T.unpack (taskIdText task)
            deletionSession plan `shouldBe` root </> "sessions" </> T.unpack (taskIdText task)
        BS.readFile resume `shouldReturn` beforeResume
        BS.readFile launch `shouldReturn` beforeLaunch
        doesDirectoryExist (root </> T.unpack (taskIdText task)) `shouldReturn` True
        doesDirectoryExist (root </> "sessions" </> T.unpack (taskIdText task)) `shouldReturn` True
        doesFileExist (Retention.retentionPath root task) `shouldReturn` False

    it "rejects reserved task IDs" $
      withStoppedTask $ \root _ -> do
        stateTask <- taskId "state"
        sessionsTask <- taskId "sessions"
        upperState <- taskId "STATE"
        mixedSessions <- taskId "Sessions"
        preflightDeletionAt root 30 testNow stateTask `shouldReturn` Left "reserved task id"
        preflightDeletionAt root 30 testNow sessionsTask `shouldReturn` Left "reserved task id"
        preflightDeletionAt root 30 testNow upperState `shouldReturn` Left "reserved task id"
        preflightDeletionAt root 30 testNow mixedSessions `shouldReturn` Left "reserved task id"

    it "rejects a non-positive ttl" $
      withStoppedTask $ \root task -> do
        preflightDeletionAt root 0 testNow task `shouldReturn` Left "ttl must be positive"

    it "returns an inspection error as a blocked preflight" $
      withStoppedTask $ \root task -> do
        writeFile (resumePath root (taskIdText task)) "{"
        result <- preflightDeletionAt root 30 testNow task
        case result of
          Right (DeletionBlocked item hadError) -> do
            cleanupStatus item `shouldBe` CleanupExcluded "invalid_state"
            hadError `shouldBe` True
          _ -> expectationFailure ("unexpected result: " <> show result)

    it "blocks a task with a retention record" $
      withStoppedTask $ \root task -> do
        writeRetention root task
          (mkRetentionRecord (taskIdText task) 1 testNow Retention.RetentionDeleted testNow (Just testNow) "test" Nothing Nothing)
        result <- preflightDeletionAt root 30 testNow task
        case result of
          Right (DeletionBlocked item hadError) -> do
            cleanupStatus item `shouldBe` CleanupExcluded "deletion_recorded"
            hadError `shouldBe` False
          _ -> expectationFailure ("unexpected result: " <> show result)

    it "blocks a task with a resume claim" $
      withStoppedTask $ \root task -> do
        let claim = ResumeClaim "resume-1" Claimed 1 2
        setResume root task (stoppedState task 1)
          { resumeCurrentGeneration = Just 2
          , resumeStoppedGeneration = Nothing
          , resumeStoppedAt = Nothing
          , resumeClaims = Map.singleton "resume-1" claim
          }
        result <- preflightDeletionAt root 30 testNow task
        case result of
          Right (DeletionBlocked item hadError) -> do
            cleanupStatus item `shouldBe` CleanupExcluded "claim_present"
            hadError `shouldBe` False
          _ -> expectationFailure ("unexpected result: " <> show result)

    it "blocks a task whose workspace is missing" $
      withStoppedTask $ \root task -> do
        removeDirectoryRecursive (root </> T.unpack (taskIdText task))
        result <- preflightDeletionAt root 30 testNow task
        case result of
          Right (DeletionBlocked item hadError) -> do
            cleanupStatus item `shouldBe` CleanupExcluded "workspace_missing"
            hadError `shouldBe` False
          _ -> expectationFailure ("unexpected result: " <> show result)

withRootFd :: FilePath -> (Fd -> IO a) -> IO a
withRootFd path action =
  bracket
    (openFd path ReadOnly defaultFileFlags)
    closeFd
    action

holdLock :: FilePath -> FilePath -> IO ()
holdLock root task = withResumeTaskLock root (T.pack task) $ do
  writeFile (root </> "lock-ready") ""
  waitForFile (root </> "lock-release")

cleanupChild :: (a, b, c, ProcessHandle) -> IO ()
cleanupChild (_, _, _, child) = do
  code <- getProcessExitCode child
  when (isNothing code) (terminateProcess child >> void (waitForProcess child))

withHeldTaskLock :: FilePath -> TaskId -> IO a -> IO a
withHeldTaskLock root task action =
  bracket acquire release (const action)
  where
    acquire = do
      entered <- newEmptyMVar :: IO (MVar (Either SomeException ()))
      releaseVar <- newEmptyMVar
      done <- newEmptyMVar :: IO (MVar (Either SomeException ()))
      worker <- forkFinally
        (withResumeTaskLock root (taskIdText task) (putMVar entered (Right ()) >> takeMVar releaseVar))
        (\result -> do
           putMVar done result
           case result of
             Left err -> void (tryPutMVar entered (Left err))
             Right () -> pure ())
      let cleanupWorker = do
            killThread worker
            putMVar releaseVar ()
            void (timeout 5000000 (readMVar done))
      ready <- timeout 5000000 (takeMVar entered) `onException` cleanupWorker
      case ready of
        Nothing -> do
          cleanupWorker
          expectationFailure "lock holder did not start"
          error "unreachable"
        Just (Left err) -> cleanupWorker >> throwIO err
        Just (Right ()) -> pure (releaseVar, done, worker)
    release (releaseVar, done, worker) = do
      putMVar releaseVar ()
      finished <- timeout 5000000 (readMVar done)
      case finished of
        Just (Right ()) -> pure ()
        Just (Left err) -> throwIO err
        Nothing -> do
          killThread worker
          _ <- timeout 5000000 (readMVar done)
          expectationFailure "lock holder did not finish"
          error "unreachable"

writeRetention :: FilePath -> TaskId -> Retention.RetentionRecord -> IO ()
writeRetention root task record = do
  createDirectoryIfMissing True (root </> "state" </> "retention")
  BS.writeFile (Retention.retentionPath root task) (BL.toStrict (encode record))

waitForFile :: FilePath -> IO ()
waitForFile path = do
  exists <- doesFileExist path
  unless exists (threadDelay 10000 >> waitForFile path)

mkRetentionRecord :: Text -> Integer -> UTCTime -> Retention.RetentionPhase -> UTCTime -> Maybe UTCTime -> Text -> Maybe Text -> Maybe Integer -> Retention.RetentionRecord
mkRetentionRecord task generation stopped phase started finished operatorName err uid =
  Retention.RetentionRecord task generation stopped phase started finished operatorName err uid Nothing

readAuditEvents :: FilePath -> IO [Audit.AuditEvent]
readAuditEvents root = do
  bytes <- BS.readFile (Audit.auditLogPath root)
  case traverse eitherDecodeStrict' (BS8.lines bytes) of
    Left err -> expectationFailure err >> error "unreachable"
    Right events -> pure events

testNow :: UTCTime
testNow = UTCTime (fromGregorian 2026 12 13) 0

withStoppedTask :: (FilePath -> TaskId -> IO a) -> IO a
withStoppedTask = withStoppedTaskAt (addUTCTime (-31 * 86400) testNow)

withStoppedTaskAt :: UTCTime -> (FilePath -> TaskId -> IO a) -> IO a
withStoppedTaskAt modified action =
  withSystemTempDirectory "home-agents-cleanup" $ \rawRoot -> do
    root <- canonicalizePath rawRoot
    task <- taskId "task-1"
    createDirectoryIfMissing True (root </> T.unpack (taskIdText task))
    createDirectoryIfMissing True (root </> "sessions" </> T.unpack (taskIdText task))
    writeFile (root </> "sessions" </> T.unpack (taskIdText task) </> "session.jsonl") sessionHeader
    createDirectoryIfMissing True (root </> "state")
    State.writeLaunchRecord (State.statePath root (taskIdText task)) (launchRecord task 1)
    BL.writeFile (resumePath root (taskIdText task)) (encode (stoppedStateAt modified task 1))
    writeFile (resumePath root (taskIdText task) <> ".lock") ""
    action root task

launchRecord :: TaskId -> Integer -> LaunchRecord
launchRecord task generation =
  launchRecordWith Running task generation

launchRecordWith :: LaunchPhase -> TaskId -> Integer -> LaunchRecord
launchRecordWith phase task generation =
  LaunchRecord (taskIdText task) (taskIdText task) generation phase "home-agents-task-1-1" Nothing Nothing

stoppedState :: TaskId -> Integer -> ResumeState
stoppedState task generation =
  stoppedStateAt (addUTCTime (-31 * 86400) testNow) task generation

stoppedStateAt :: UTCTime -> TaskId -> Integer -> ResumeState
stoppedStateAt stoppedAt _ generation =
  emptyResumeState
    { resumeCurrentGeneration = Just generation
    , resumeStoppedGeneration = Just generation
    , resumeStoppedAt = Just stoppedAt
    }

writePaddedState :: FilePath -> TaskId -> Int -> IO ()
writePaddedState root task size = do
  let encoded = BL.toStrict (encode (stoppedState task 1))
  BS.writeFile (resumePath root (taskIdText task)) (encoded <> BS.replicate (size - BS.length encoded) 32)
  setModificationTime (resumePath root (taskIdText task)) (addUTCTime (-31 * 86400) testNow)

setResume :: FilePath -> TaskId -> ResumeState -> IO ()
setResume root task state = do
  BL.writeFile (resumePath root (taskIdText task)) (encode state)
  setModificationTime (resumePath root (taskIdText task)) (addUTCTime (-31 * 86400) testNow)

scanOrFail :: FilePath -> UTCTime -> IO CleanupReport
scanOrFail root now = do
  result <- scanCleanupAt root 30 now
  case result of
    Left err -> expectationFailure err >> error "unreachable"
    Right report -> pure report

itemFor :: TaskId -> CleanupReport -> CleanupItem
itemFor task report =
  case filter ((== taskIdText task) . cleanupTaskId) (cleanupItems report) of
    [item] -> item
    _ -> error ("missing cleanup item for " <> T.unpack (taskIdText task))

isCandidate :: CleanupItem -> Bool
isCandidate item = cleanupStatus item == CleanupCandidate

excludedBy :: Text -> CleanupItem -> Bool
excludedBy reason item = cleanupStatus item == CleanupExcluded reason

taskId :: Text -> IO TaskId
taskId value =
  case mkTaskId value of
    Left err -> expectationFailure (show err) >> error "unreachable"
    Right tid -> pure tid

sessionHeader :: String
sessionHeader = "{\"type\":\"session\",\"id\":\"task-1\",\"cwd\":\"/workspace\"}\n"

removeDirectoryIfPresent :: FilePath -> IO ()
removeDirectoryIfPresent path = do
  exists <- doesDirectoryExist path
  if exists then removeDirectoryRecursive path else pure ()
