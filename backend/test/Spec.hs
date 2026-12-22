{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Concurrent (ThreadId, forkFinally, forkIO, forkIOWithUnmask, killThread, threadDelay)
import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newEmptyMVar, newMVar, putMVar, readMVar, takeMVar, tryPutMVar, tryReadMVar)
import Control.Exception (AsyncException (ThreadKilled), IOException, Exception, SomeException, bracket, bracketOnError, bracket_, catch, finally, fromException, mask, throwIO, throwTo, try)
import Control.Concurrent.STM (TVar, atomically, newTVarIO, readTVar, readTVarIO, writeTVar)
import Control.Monad (forM_, unless, void, when)
import Data.Aeson (Value, eitherDecode, eitherDecodeStrict', encode, object, (.=))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Lazy.Char8 as BL8
import Data.Bits ((.&.))
import Data.Either (isLeft, isRight)
import Data.Int (Int32)
import Data.Map.Strict qualified as Map
import Data.Word (Word8, Word64)
import DBus (toVariant)
import Data.List (intercalate, isInfixOf, isPrefixOf)
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.Maybe (fromMaybe, isJust, isNothing)
import qualified Data.Text as T
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import GHC.Conc (BlockReason (..), ThreadStatus (..), threadStatus)
import HomeAgents.API.Middleware (withAdmissionSlot)
import HomeAgents.Base64 (base64Encode)
import HomeAgents.Config
import HomeAgents.Container
import HomeAgents.Container.Helper
import HomeAgents.Container.Nspawn
import HomeAgents.GitHub.Sha256 (sha256Hex)
import HomeAgents.Container.Runner (nspawnFenceResume)
import HomeAgents.Container.Resume
import qualified HomeAgents.Container.State as State
import HomeAgents.Container.Unit
import qualified HomeAgents.Retention as Retention
import HomeAgents.Reconcile (reconcilePreflight)
import HomeAgents.Persistence (PendingResumeDisposition (..), closePersistence, loadPersistedStore, openPersistence, persistTask, reconcilePendingResumesWith, reconcileStartup, setJournalSyncFailure, withMetadata)
import HomeAgents.Runner
import HomeAgents.StateMachine
import HomeAgents.Store
import HomeAgents.Store.Log
import HomeAgents.Types
import HomeAgents.Workspace
import qualified BrokerSpec
import qualified BrokerStoreSpec
import qualified GitHubClientSpec
import qualified GitHubAuditSpec
import qualified GitHubGitSpec
import qualified PublicationSpec
import qualified WorkspaceStateSpec
import qualified GitHubProcessSpec
import qualified GitHubGatewaySpec
import qualified GitHubSnapshotSpec
import qualified GitHubSpec
import qualified PersistenceSpec
import System.Directory (canonicalizePath, createDirectory, createDirectoryIfMissing, createDirectoryLink, doesDirectoryExist, doesFileExist, removeDirectory, removeDirectoryRecursive, removeFile)
import System.Environment (getArgs, getExecutablePath, lookupEnv, setEnv, unsetEnv)
import System.Exit (ExitCode (..), exitWith)
import qualified System.Posix.Env as Posix
import System.FilePath ((</>), takeDirectory)
import System.IO (hClose, hGetLine, hIsClosed)
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.IO (OpenFileFlags (..), OpenMode (ReadOnly), closeFd, createPipe, defaultFileFlags, fdToHandle, openFd)
import System.IO.Error (ioeGetErrorString, isDoesNotExistError, isResourceVanishedError, isUserError)
import System.Posix.Files (createLink, createNamedPipe, createSymbolicLink, fileGroup, fileMode, fileOwner, getFileStatus, getSymbolicLinkStatus, isSymbolicLink, setFileMode)
import System.Posix.Process (getProcessGroupIDOf)
import System.Posix.Signals (nullSignal, sigKILL, signalProcess)
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.User (getEffectiveGroupID, getEffectiveUserID, getGroups)
import System.Process (ProcessHandle, StdStream (NoStream), callProcess, createProcess, getPid, getProcessExitCode, proc, std_err, std_out, terminateProcess, waitForProcess)
import System.Timeout (timeout)
import Text.Read (readMaybe)
import Network.Socket (Family (AF_UNIX), SockAddr (SockAddrUnix), Socket, SocketType (Stream), accept, bind, close, connect, defaultProtocol, listen, socket)
import qualified Network.Socket.ByteString as NSB
import Test.Hspec

testClaimGate :: MVar ()
testClaimGate = unsafePerformIO (newMVar ())

writePiSession :: FilePath -> String -> IO ()
writePiSession workspace task = do
  let directory = workspace </> "sessions" </> task
  createDirectoryIfMissing True directory
  writeFile (directory </> "session.jsonl") ("{\"type\":\"session\",\"id\":\"" <> task <> "\",\"cwd\":\"/workspace\"}\n")

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["--hold-resume-lock", directory] -> holdResumeLock directory
    ["--wait-resume-lock", directory] -> waitResumeLock directory
    _ -> runTests

holdResumeLock :: FilePath -> IO ()
holdResumeLock directory =
  withResumeTaskLock directory "task-1" $ do
    writeFile (directory </> "ready") ""
    let wait = do
          released <- doesFileExist (directory </> "release")
          unless released (threadDelay 10000 >> wait)
    wait
    let updated = emptyResumeState {resumeCurrentGeneration = Just 2, resumeStoppedGeneration = Just 2}
    BL.writeFile (resumePath directory "task-1") (encode updated)

waitResumeLock :: FilePath -> IO ()
waitResumeLock directory = do
  outcome <-
    try
      ( transitionResumeStateWith
          directory
          "task-1"
          (writeFile (directory </> "contended") "")
          (\state -> (if resumeCurrentGeneration state == Just 2 then "ok" else "wrong", state))
      )
      :: IO (Either SomeException (Either String String))
  case outcome of
    Right (Right "ok") -> writeFile (directory </> "transition-result") "ok"
    Right (Right other) -> writeFile (directory </> "transition-result") other >> exitWith (ExitFailure 1)
    Right (Left err) -> writeFile (directory </> "transition-result") ("error:" <> err) >> exitWith (ExitFailure 1)
    Left err -> writeFile (directory </> "transition-result") ("exception:" <> show err) >> exitWith (ExitFailure 1)

runTests :: IO ()
runTests = hspec $ do
  PersistenceSpec.spec
  GitHubSpec.spec
  GitHubClientSpec.spec
  GitHubProcessSpec.spec
  GitHubGatewaySpec.spec
  GitHubSnapshotSpec.spec
  GitHubAuditSpec.spec
  GitHubGitSpec.spec
  PublicationSpec.spec
  WorkspaceStateSpec.spec
  BrokerStoreSpec.spec
  BrokerSpec.spec

  describe "workspace editing" $ do
    it "lists directories and reads UTF-8 text without changing line endings" $
      withSystemTempDirectory "home-agents-workspace" $ \root -> do
        createDirectoryIfMissing True (root </> "src")
        writeFile (root </> "src" </> "Main.hs") "line one\r\nline two"
        listing <- listWorkspace root ""
        case listing of
          Left err -> expectationFailure (show err)
          Right entries -> do
            map workspaceEntryName entries `shouldContain` ["src"]
            workspaceEntryKind (head (filter ((== "src") . workspaceEntryName) entries)) `shouldBe` WorkspaceDirectoryEntry
        content <- readWorkspaceFile root "src/Main.hs"
        case content of
          Left err -> expectationFailure (show err)
          Right file -> workspaceFileContent file `shouldBe` "line one\r\nline two"

    it "saves with optimistic concurrency and preserves the executable bit" $
      withSystemTempDirectory "home-agents-workspace" $ \root -> do
        let path = root </> "run.sh"
        writeFile path "#!/bin/sh\n"
        setFileMode path 0o755
        loaded <- readWorkspaceFile root "run.sh"
        case loaded of
          Left err -> expectationFailure (show err)
          Right file -> do
            saved <- saveWorkspaceFile root "run.sh" (workspaceFileContent file) "#!/bin/sh\necho ok\n"
            case saved of
              Left err -> expectationFailure (show err)
              Right _ -> pure ()
        readFile path `shouldReturn` "#!/bin/sh\necho ok\n"
        status <- getFileStatus path
        (fileMode status .&. 0o111) `shouldSatisfy` (/= 0)

    it "rejects a save after an external change" $
      withSystemTempDirectory "home-agents-workspace" $ \root -> do
        let path = root </> "note.txt"
        writeFile path "original"
        writeFile path "external"
        saveWorkspaceFile root "note.txt" "original" "replacement" `shouldReturn` Left WorkspaceConflict
        readFile path `shouldReturn` "external"

    it "rejects traversal, absolute paths, .git, symlinks, FIFOs, and hardlinks" $
      withSystemTempDirectory "home-agents-workspace" $ \root -> do
        writeFile (root </> "file.txt") "text"
        createDirectoryIfMissing True (root </> ".git")
        writeFile (root </> ".git" </> "config") "secret"
        createSymbolicLink (root </> "file.txt") (root </> "link")
        createNamedPipe (root </> "pipe") 0o600
        createLink (root </> "file.txt") (root </> "hard")
        readWorkspaceFile root "../file.txt" `shouldReturn` Left WorkspaceInvalidPath
        readWorkspaceFile root (T.pack (root </> "file.txt")) `shouldReturn` Left WorkspaceInvalidPath
        readWorkspaceFile root ".git/config" `shouldReturn` Left WorkspaceInvalidPath
        readWorkspaceFile root ".GIT/config" `shouldReturn` Left WorkspaceInvalidPath
        readWorkspaceFile root (T.pack ("bad\NULname")) `shouldReturn` Left WorkspaceInvalidPath
        readWorkspaceFile root "link" `shouldReturn` Left WorkspaceMissing
        readWorkspaceFile root "pipe" `shouldReturn` Left WorkspaceNotRegular
        readWorkspaceFile root "hard" `shouldReturn` Left WorkspaceNotRegular

    it "can list through the same root descriptor more than once" $
      withSystemTempDirectory "home-agents-workspace" $ \root -> do
        writeFile (root </> "one.txt") "one"
        writeFile (root </> "two.txt") "two"
        rootFd <- openFd root ReadOnly defaultFileFlags {directory = True}
        first <- listWorkspaceFd rootFd ""
        second <- listWorkspaceFd rootFd ""
        closeFd rootFd
        (fmap (map workspaceEntryName) first, fmap (map workspaceEntryName) second)
          `shouldBe` (Right ["one.txt", "two.txt"], Right ["one.txt", "two.txt"])

    it "rejects a symlinked workspace root" $
      withSystemTempDirectory "home-agents-workspace" $ \root -> do
        createDirectoryIfMissing True (root </> "real")
        writeFile (root </> "real" </> "note.txt") "text"
        createDirectoryLink (root </> "real") (root </> "link")
        listWorkspace (root </> "link") "" `shouldReturn` Left WorkspaceMissing

    it "rejects paths that exceed the component or byte limits" $
      withSystemTempDirectory "home-agents-workspace" $ \root -> do
        readWorkspaceFile root (T.intercalate "/" (replicate (maxWorkspacePathComponents + 1) "x")) `shouldReturn` Left WorkspaceInvalidPath
        readWorkspaceFile root (T.replicate (maxWorkspacePathBytes + 1) "x") `shouldReturn` Left WorkspaceInvalidPath
        readWorkspaceFile root (T.replicate 86 "あ") `shouldReturn` Left WorkspaceInvalidPath

    it "rejects a listing over the entry limit" $
      withSystemTempDirectory "home-agents-workspace" $ \root -> do
        mapM_ (\index -> BS.writeFile (root </> show index) BS.empty) [1 .. 501 :: Int]
        listWorkspace root "" `shouldReturn` Left WorkspaceListingTooLarge

    it "rejects non-UTF-8 and oversized files" $
      withSystemTempDirectory "home-agents-workspace" $ \root -> do
        BS.writeFile (root </> "binary") (BS.pack [0xff, 0xfe])
        readWorkspaceFile root "binary" `shouldReturn` Left WorkspaceNotText
        BS.writeFile (root </> "large") (BS.replicate (maxWorkspaceFileBytes + 1) 97)
        readWorkspaceFile root "large" `shouldReturn` Left WorkspaceTooLarge

  describe "config validation" $ do
    it "accepts a bounded positive integer" $
      parsePositiveIntBounded "VALUE" 64 "7" `shouldBe` Right 7

    it "rejects ports outside 1-65535" $ do
      parsePort "65535" `shouldBe` Right 65535
      parsePort "0" `shouldSatisfy` isLeft
      parsePort "65536" `shouldSatisfy` isLeft

    it "recognizes IPv6 loopback literals" $ do
      isLoopbackHost "::1" `shouldBe` True
      isLoopbackHost "[::1]" `shouldBe` True

    it "rejects zero, non-numeric, and oversized integers" $ do
      parsePositiveIntBounded "VALUE" 64 "0" `shouldSatisfy` isLeft
      parsePositiveIntBounded "VALUE" 64 "nope" `shouldSatisfy` isLeft
      parsePositiveIntBounded "VALUE" 64 "65" `shouldSatisfy` isLeft

    it "recognizes only loopback hosts" $ do
      isLoopbackHost "127.0.0.1" `shouldBe` True
      isLoopbackHost "localhost" `shouldBe` True
      isLoopbackHost "::1" `shouldBe` True
      isLoopbackHost "[::1]" `shouldBe` True
      isLoopbackHost "0.0.0.0" `shouldBe` False
      isLoopbackHost "example.com" `shouldBe` False

    it "parses the write repository allowlist" $ do
      parseWriteRepositories (Just "{\"demo\":\"https://github.com/example/repo\"}")
        `shouldBe` Right (Map.singleton "demo" "https://github.com/example/repo")
      parseWriteRepositories (Just "{\"demo\":\"file:///tmp/repo\"}") `shouldSatisfy` isLeft
      parseWriteRepositories (Just "{\"bad id\":\"https://github.com/example/repo\"}") `shouldSatisfy` isLeft
      parseWriteRepositories (Just "{\"demo\":\"https://user@github.com/example/repo\"}") `shouldSatisfy` isLeft
      parseWriteRepositories (Just "{\"demo\":\"https://:443/repo\"}") `shouldSatisfy` isLeft
      parseWriteRepositories (Just "{\"demo\":\"https://github.com:bad/repo\"}") `shouldSatisfy` isLeft
      parseWriteRepositories (Just "{\"demo\":\"https://github.com:443/repo\"}") `shouldSatisfy` isRight
      parseWriteRepositories (Just "{\"demo\":\"https://github.com:0/repo\"}") `shouldSatisfy` isLeft
      parseWriteRepositories (Just "{\"demo\":\"https://github.com:65535/repo\"}") `shouldSatisfy` isRight
      parseWriteRepositories (Just "{\"demo\":\"https://github.com:65536/repo\"}") `shouldSatisfy` isLeft
      parseWriteRepositories (Just "{\"demo\":\"https://github.com:999999999999999999999999/repo\"}") `shouldSatisfy` isLeft

    it "accepts only coherent indexed Git config environments" $ do
      let env2 = [("GIT_CONFIG_COUNT", "2"), ("GIT_CONFIG_KEY_0", "a.b"), ("GIT_CONFIG_VALUE_0", "x"), ("GIT_CONFIG_KEY_1", "c.d"), ("GIT_CONFIG_VALUE_1", "y")]
          env3 = env2 ++ [("GIT_CONFIG_KEY_2", "e.f"), ("GIT_CONFIG_VALUE_2", "z")]
          env4 = env3 ++ [("GIT_CONFIG_KEY_3", "g.h"), ("GIT_CONFIG_VALUE_3", "w")]
      filterGitConfigEnvironment env2 `shouldBe` env2
      filterGitConfigEnvironment [("GIT_CONFIG_COUNT", "3"), ("GIT_CONFIG_KEY_0", "a.b")] `shouldBe` []
      filterGitConfigEnvironment [("GIT_CONFIG_COUNT", "3")] `shouldBe` []
      filterGitConfigEnvironment (("GIT_CONFIG_COUNT", "3") : tail env3) `shouldBe` (("GIT_CONFIG_COUNT", "3") : tail env3)
      filterGitConfigEnvironment (("GIT_CONFIG_COUNT", "4") : tail env4) `shouldBe` []
      filterGitConfigEnvironment (("GIT_CONFIG_COUNT", "0") : tail env2) `shouldBe` [("GIT_CONFIG_COUNT", "0")]
      filterGitConfigEnvironment (("GIT_CONFIG_COUNT", "999999999999999999999999999999") : tail env2) `shouldBe` []
      filterGitConfigEnvironment [("GIT_CONFIG_COUNT", "-1")] `shouldBe` []

    it "accepts missing or non-empty models and rejects empty ones" $ do
      parseModel "default" Nothing `shouldBe` Right "default"
      parseModel "default" (Just "test/model") `shouldBe` Right "test/model"
      parseModel "default" (Just "") `shouldSatisfy` isLeft

  describe "manual reconciliation" $ do
    it "accepts a queued attempt at the resume launch step" $ do
      let task = newTask sampleTaskId sampleAttemptId sampleClient t0 sampleSpec
          store = rightOrFail (insertTask task emptyStore)
          pending = rightOrFail (setAttemptStep t0 sampleTaskId (Just resumeLaunchStep) store)
      reconcilePreflight sampleTaskId sampleAttemptId pending `shouldBe` Right ()

    it "rejects a non-current attempt" $ do
      let task = newTask sampleTaskId sampleAttemptId sampleClient t0 sampleSpec
          store = rightOrFail (insertTask task emptyStore)
          pending = rightOrFail (setAttemptStep t0 sampleTaskId (Just resumeLaunchStep) store)
      reconcilePreflight sampleTaskId (rightOrFail (mkAttemptId "attempt-other")) pending
        `shouldBe` Left (StoreAttemptNotCurrent sampleTaskId (rightOrFail (mkAttemptId "attempt-other")))

    it "rejects an attempt without the resume launch step" $ do
      let task = newTask sampleTaskId sampleAttemptId sampleClient t0 sampleSpec
          store = rightOrFail (insertTask task emptyStore)
      reconcilePreflight sampleTaskId sampleAttemptId store
        `shouldBe` Left (StoreReconcileNotPending sampleTaskId sampleAttemptId)

  describe "state machine" $ do
    it "starts queued" $
      initialState `shouldBe` Queued

    forM_ validTransitions $ \(from, event, to) ->
      it (show from <> " + " <> show event <> " -> " <> show to) $
        transition from event `shouldBe` Right to

    forM_ terminalStates $ \state ->
      it ("rejects events from terminal " <> show state) $
        transition state Dispatch `shouldBe` Left (TerminalState state)

    forM_ invalidTransitions $ \(from, event) ->
      it (show from <> " + " <> show event <> " is invalid") $
        transition from event `shouldBe` Left (InvalidTransition from event)

    it "round-trips every state through JSON" $
      forM_ ([minBound .. maxBound] :: [TaskState]) $ \state ->
        eitherDecode (encode state) `shouldBe` Right state

    it "rejects an unknown persisted state" $
      (eitherDecode "\"unknown\"" :: Either String TaskState) `shouldSatisfy` isLeft

  describe "types" $ do
    it "rejects unsafe task IDs" $
      mkTaskId "../escape" `shouldSatisfy` isLeft

    it "rejects dot and dot-dot IDs for tasks and attempts" $ do
      mkTaskId "." `shouldSatisfy` isLeft
      mkTaskId ".." `shouldSatisfy` isLeft
      mkAttemptId "." `shouldSatisfy` isLeft
      mkAttemptId ".." `shouldSatisfy` isLeft
      (eitherDecode "\".\"" :: Either String TaskId) `shouldSatisfy` isLeft
      (eitherDecode "\"..\"" :: Either String TaskId) `shouldSatisfy` isLeft
      (eitherDecode "\".\"" :: Either String AttemptId) `shouldSatisfy` isLeft
      (eitherDecode "\"..\"" :: Either String AttemptId) `shouldSatisfy` isLeft

    it "rejects empty client labels" $
      mkClientLabel "" `shouldSatisfy` isLeft

    it "rejects non-ASCII IDs" $ do
      mkTaskId "タスク" `shouldSatisfy` isLeft
      mkAttemptId "試行" `shouldSatisfy` isLeft

    it "rejects IDs with a leading hyphen or dot" $ do
      mkTaskId "-task" `shouldSatisfy` isLeft
      mkTaskId ".task" `shouldSatisfy` isLeft
      mkAttemptId "-attempt" `shouldSatisfy` isLeft
      mkAttemptId ".attempt" `shouldSatisfy` isLeft

  describe "admission slots" $ do
    it "releases a slot after normal completion and exceptions" $ do
      slots <- newMVar (0 :: Int)
      withAdmissionSlot slots 1 (pure ()) (pure ()) `shouldReturn` ()
      (withAdmissionSlot slots 1 (pure ()) (ioError (userError "boom")) :: IO ()) `shouldThrow` (\(_ :: SomeException) -> True)
      withAdmissionSlot slots 1 (pure ()) (pure ()) `shouldReturn` ()
      taken <- modifyMVar slots (\count -> pure (count, count))
      taken `shouldBe` 0

    it "runs the rejection action without consuming a slot" $ do
      slots <- newMVar (1 :: Int)
      withAdmissionSlot slots 1 (pure "rejected") (pure "accepted") `shouldReturn` "rejected"
      taken <- modifyMVar slots (\count -> pure (count, count))
      taken `shouldBe` 1

  describe "base64 encoding" $ do
    it "encodes known vectors and padding" $ do
      base64Encode "" `shouldBe` ""
      base64Encode "f" `shouldBe` "Zg=="
      base64Encode "fo" `shouldBe` "Zm8="
      base64Encode "foo" `shouldBe` "Zm9v"
      base64Encode "foobar" `shouldBe` "Zm9vYmFy"
      base64Encode (BS.pack [0, 255]) `shouldBe` "AP8="

  describe "store" $ do
    it "inserts and reads a task" $
      case insertTask sampleTask emptyStore of
        Left err -> expectationFailure (show err)
        Right store -> getTask sampleTaskId store `shouldBe` Right sampleTask

    it "rejects duplicate task IDs" $
      case insertTask sampleTask emptyStore of
        Left err -> expectationFailure (show err)
        Right store -> insertTask sampleTask store `shouldBe` Left (StoreTaskAlreadyExists sampleTaskId)

    it "appends logs in sequence and filters by cursor" $
      case appendTwoLogs of
        Left err -> expectationFailure (show err)
        Right (first, second, store) -> do
          logSeq first `shouldBe` 1
          logSeq second `shouldBe` 2
          logsSince sampleTaskId Nothing store `shouldBe` Right [first, second]
          logsSince sampleTaskId (Just 1) store `shouldBe` Right [second]

    it "updates the current attempt state and timestamps" $
      case updateToSucceeded of
        Left err -> expectationFailure (show err)
        Right store -> do
          let task = rightOrFail (getTask sampleTaskId store)
              attempt = currentAttempt task
          attemptState attempt `shouldBe` Succeeded
          attemptStartedAt attempt `shouldBe` Just t0
          attemptFinishedAt attempt `shouldBe` Just t2

    it "rejects a transition from a terminal state" $
      case updateToSucceeded of
        Left err -> expectationFailure (show err)
        Right store ->
          applyTaskEvent t2 sampleTaskId Dispatch store
            `shouldBe` Left (StoreTransitionError (TerminalState Succeeded))

    it "resumes a terminal task with a new queued attempt" $
      case updateToSucceeded >>= resumeTask t2 sampleTaskId sampleAttemptId2 of
        Left err -> expectationFailure (show err)
        Right store -> do
          let task = rightOrFail (getTask sampleTaskId store)
              attempt = currentAttempt task
          attemptId attempt `shouldBe` sampleAttemptId2
          attemptState attempt `shouldBe` Queued
          attemptStartedAt attempt `shouldBe` Nothing
          attemptFinishedAt attempt `shouldBe` Nothing
          case findAttempt sampleAttemptId task of
            Nothing -> expectationFailure "old attempt missing after resume"
            Just oldAttempt -> attemptState oldAttempt `shouldBe` Succeeded

    it "records the instruction for a new attempt" $
      case updateToSucceeded >>= resumeTaskWithPrompt t2 sampleTaskId "next change" sampleAttemptId2 of
        Left err -> expectationFailure (show err)
        Right store ->
          let task = rightOrFail (getTask sampleTaskId store)
           in attemptPrompt (currentAttempt task) `shouldBe` Just "next change"

    it "rejects a resume whose expected predecessor is no longer current" $
      case updateToSucceeded >>= resumeTask t2 sampleTaskId sampleAttemptId2 of
        Left err -> expectationFailure (show err)
        Right store ->
          resumeTaskExpected t2 sampleTaskId sampleAttemptId (rightOrFail (mkAttemptId "attempt-3")) store
            `shouldBe` Left (StoreResumeNotCurrent sampleTaskId sampleAttemptId)

    it "rejects a late event for an attempt that is no longer current" $
      case updateToSucceeded >>= resumeTask t2 sampleTaskId sampleAttemptId2 of
        Left err -> expectationFailure (show err)
        Right store ->
          applyTaskEventForAttempt t2 sampleTaskId sampleAttemptId Dispatch store
            `shouldBe` Left (StoreAttemptNotCurrent sampleTaskId sampleAttemptId)

    it "rejects resume from a non-terminal attempt" $
      case
        insertTask sampleTask emptyStore
          >>= applyTaskEvent t0 sampleTaskId Dispatch
          >>= resumeTask t1 sampleTaskId sampleAttemptId2
      of
        Left (StoreResumeNotTerminal Starting) -> pure ()
        other -> expectationFailure (show other)

    it "rejects metadata updates on a terminal attempt" $
      case updateToSucceeded of
        Left err -> expectationFailure (show err)
        Right store -> do
          setAttemptStep t2 sampleTaskId (Just "late") store
            `shouldBe` Left (StoreTerminalAttempt Succeeded)
          setAttemptExitCode t2 sampleTaskId (Just 1) store
            `shouldBe` Left (StoreTerminalAttempt Succeeded)
          setChangedFiles t2 sampleTaskId ["late"] store
            `shouldBe` Left (StoreTerminalAttempt Succeeded)

    it "returns an error for an unknown task" $
      getTask sampleTaskId emptyStore `shouldBe` Left (StoreTaskNotFound sampleTaskId)

    it "projects a session summary from the current attempt" $ do
      let spec = sampleSpec {taskPrompt = T.replicate 250 "x"}
          task = newTask sampleTaskId sampleAttemptId sampleClient t0 spec
          summary = taskSessionSummary task
      summaryTaskId summary `shouldBe` sampleTaskId
      summaryState summary `shouldBe` Queued
      summaryPromptExcerpt summary `shouldBe` T.replicate 200 "x"
      summaryClient summary `shouldBe` sampleClient

    it "projects a session detail with attempts and the log cursor" $ do
      let logs = [LogEntry 3 t0 AgentStream InfoLevel "first", LogEntry 7 t1 RunnerStream InfoLevel "second"]
          detail = taskSessionDetail sampleTask logs
      detailLogCursor detail `shouldBe` "7"
      detailChangedFiles detail `shouldBe` []
      detailAttempts detail `shouldBe` [SessionAttempt sampleAttemptId Queued (Just "fix the tests") Nothing Nothing []]
      infoTaskId (detailSession detail) `shouldBe` sampleTaskId

    it "paginates sessions newest first" $ do
      let thirdId = rightOrFail (mkTaskId "task-3")
          thirdAttemptId = rightOrFail (mkAttemptId "attempt-3")
          third = newTask thirdId thirdAttemptId sampleClient t2 sampleSpec
          store = do
            first <- insertTask sampleTask emptyStore
            second <- insertTask runnerTask first
            insertTask third second
      case store of
        Left err -> expectationFailure (show err)
        Right value -> do
          fst <$> listSessionsPage 2 Nothing value `shouldBe` Right [third, runnerTask]
          let runnerCursor = SessionCursor True t1 runnerTaskId
              sampleCursor = SessionCursor True t0 sampleTaskId
          listSessionsPage 2 Nothing value `shouldBe` Right ([third, runnerTask], Just runnerCursor)
          listSessionsPage 2 (Just runnerCursor) value `shouldBe` Right ([sampleTask], Nothing)
          listSessionsPage 2 (Just sampleCursor) value `shouldBe` Right ([], Nothing)

    it "orders unfinished tasks before newer terminal tasks and counts unfinished tasks" $ do
      let thirdId = rightOrFail (mkTaskId "task-3")
          thirdAttemptId = rightOrFail (mkAttemptId "attempt-3")
          third = newTask thirdId thirdAttemptId sampleClient t2 sampleSpec
          terminal = do
            inserted <- insertTask third emptyStore
            dispatched <- applyTaskEvent t2 thirdId Dispatch inserted
            ready <- applyTaskEvent t2 thirdId AgentReady dispatched
            applyTaskEvent t2 thirdId Complete ready
          store = do
            withTerminal <- terminal
            withRunner <- insertTask runnerTask withTerminal
            insertTask sampleTask withRunner
      case store of
        Left err -> expectationFailure (show err)
        Right value -> do
          terminalTask <- pure (rightOrFail (getTask thirdId value))
          listSessionsPage 10 Nothing value `shouldBe` Right ([runnerTask, sampleTask, terminalTask], Nothing)
          unfinishedTaskCount value `shouldBe` 2

    it "paginates identical timestamps without skipping a task" $ do
      let second = newTask runnerTaskId runnerAttemptId sampleClient t0 sampleSpec
          store = do
            first <- insertTask sampleTask emptyStore
            insertTask second first
      case store of
        Left err -> expectationFailure (show err)
        Right value -> do
          let secondCursor = SessionCursor True t0 runnerTaskId
          listSessionsPage 1 Nothing value `shouldBe` Right ([second], Just secondCursor)
          listSessionsPage 1 (Just secondCursor) value `shouldBe` Right ([sampleTask], Nothing)

    it "does not skip remaining sessions when the cursor task moves to a terminal state" $ do
      let thirdId = rightOrFail (mkTaskId "task-3")
          thirdAttemptId = rightOrFail (mkAttemptId "attempt-3")
          third = newTask thirdId thirdAttemptId sampleClient t2 sampleSpec
          initial = do
            withSample <- insertTask sampleTask emptyStore
            withRunner <- insertTask runnerTask withSample
            withThird <- insertTask third withRunner
            dispatched <- applyTaskEvent t2 thirdId Dispatch withThird
            ready <- applyTaskEvent t2 thirdId AgentReady dispatched
            applyTaskEvent t2 thirdId Complete ready
      case initial of
        Left err -> expectationFailure (show err)
        Right store -> do
          (firstPage, cursor) <- pure (rightOrFail (listSessionsPage 1 Nothing store))
          map taskId firstPage `shouldBe` [runnerTaskId]
          cursor `shouldSatisfy` maybe False (const True)
          moved <- pure (applyTaskEvent t2 runnerTaskId Dispatch store >>= applyTaskEvent t2 runnerTaskId AgentReady >>= applyTaskEvent t2 runnerTaskId Complete)
          case moved of
            Left err -> expectationFailure (show err)
            Right updatedStore -> do
              let (nextPage, _) = rightOrFail (listSessionsPage 10 cursor updatedStore)
              map taskId nextPage `shouldSatisfy` elem sampleTaskId
              map taskId nextPage `shouldSatisfy` elem thirdId

    it "continues log sequence after loading persisted logs" $
      withSystemTempDirectory "home-agents" $ \directory -> do
        let path = taskLogPath directory sampleTaskId
            first = LogEntry 1 t0 AgentStream InfoLevel "first"
            second = LogEntry 2 t1 RunnerStream InfoLevel "second"
        mapM_ (appendTestLog path) [first, second]
        appendFile path "{\"seq\":3"
        case insertTask sampleTask emptyStore of
          Left err -> expectationFailure (show err)
          Right store -> do
            loaded <- loadTaskLogs directory sampleTaskId store
            case loaded of
              Left err -> expectationFailure (show err)
              Right loadedStore ->
                case appendLogMessage sampleTaskId t2 AgentStream InfoLevel "third" loadedStore of
                  Left err -> expectationFailure (show err)
                  Right (third, finalStore) -> do
                    logSeq third `shouldBe` 3
                    logsSince sampleTaskId (Just 2) finalStore `shouldBe` Right [third]
                    appendTestLog path third
                    readLogEntries path `shouldReturn` Right [first, second, third]

    it "retains only the newest 10,000 entries when loading a long log" $
      withSystemTempDirectory "home-agents" $ \directory -> do
        let path = taskLogPath directory sampleTaskId
            generated =
              [ LogEntry number t0 AgentStream InfoLevel (T.pack ("line-" ++ show number))
              | number <- [1 .. 10001]
              ]
        createDirectoryIfMissing True (takeDirectory path)
        BL.writeFile path (BL8.unlines (map encode generated))
        fileBefore <- BS.readFile path
        case insertTask sampleTask emptyStore of
          Left err -> expectationFailure (show err)
          Right store -> do
            loaded <- loadTaskLogs directory sampleTaskId store
            case loaded of
              Left err -> expectationFailure (show err)
              Right loadedStore -> do
                fileAfter <- BS.readFile path
                fileAfter `shouldBe` fileBefore
                case logsFor sampleTaskId loadedStore of
                  Left err -> expectationFailure (show err)
                  Right loadedLogs ->
                    case (loadedLogs, reverse loadedLogs) of
                      (firstEntry : _, lastEntry : _) -> do
                        length loadedLogs `shouldBe` 10000
                        logSeq firstEntry `shouldBe` 2
                        logSeq lastEntry `shouldBe` 10001
                        case appendLogMessage sampleTaskId t2 AgentStream InfoLevel "next" loadedStore of
                          Left err -> expectationFailure (show err)
                          Right (nextEntry, _) -> logSeq nextEntry `shouldBe` 10002
                      _ -> expectationFailure "loaded log is empty"

    it "caps in-memory logs on persisted append" $
      withSystemTempDirectory "home-agents" $ \directory -> do
        let path = taskLogPath directory sampleTaskId
        store <- newTaskStore
        writer <- newLogWriter
        let loop number
              | number > 10001 = pure ()
              | otherwise = do
                  result <- appendLogMessageToFile writer path sampleTaskId t0 AgentStream InfoLevel (T.pack (show number)) store
                  case result of
                    Left err -> expectationFailure (show err)
                    Right _ -> loop (number + 1)
        loop (1 :: Int)
        stored <- readTVarIO store
        case logsFor sampleTaskId stored of
          Left err -> expectationFailure (show err)
          Right logs ->
            case (logs, reverse logs) of
              (firstEntry : _, lastEntry : _) -> do
                length logs `shouldBe` 10000
                logSeq firstEntry `shouldBe` 2
                logSeq lastEntry `shouldBe` 10001
              _ -> expectationFailure "log cap test produced no entries"
        persisted <- readLogEntries path
        case persisted of
          Left err -> expectationFailure (show err)
          Right entries -> length entries `shouldBe` 10001

    it "does not leave a partial entry after an interrupted append" $
      withSystemTempDirectory "home-agents" $ \directory -> do
        let path = taskLogPath directory sampleTaskId
        store <- newTaskStore
        writer <- newLogWriter
        done <- newEmptyMVar
        threadId <- forkFinally
          (void $ appendLogMessageToFile writer path sampleTaskId t0 AgentStream InfoLevel (T.replicate 5000000 "x") store)
          (\_ -> putMVar done ())
        threadDelay 1000
        killThread threadId
        joined <- timeout 2000000 (takeMVar done)
        joined `shouldBe` Just ()
        exists <- doesFileExist path
        rawBefore <- if exists then BS.readFile path else pure BS.empty
        entriesBefore <- readLogEntries path
        case entriesBefore of
          Left err -> expectationFailure (show err)
          Right parsedBefore -> do
            if BS.null rawBefore
              then length parsedBefore `shouldBe` 0
              else do
                BS.isSuffixOf "\n" rawBefore `shouldBe` True
                case parsedBefore of
                  [entryBefore] -> rawBefore `shouldBe` BL.toStrict (encode entryBefore <> "\n")
                  _ -> expectationFailure "interrupted append left an unexpected number of entries"
            result <- appendLogMessageToFile writer path sampleTaskId t0 AgentStream InfoLevel "next" store
            case result of
              Left err -> expectationFailure (show err)
              Right nextEntry -> do
                let expected = parsedBefore ++ [nextEntry]
                logSeq nextEntry `shouldBe` length parsedBefore + 1
                entriesAfter <- readLogEntries path
                stored <- readTVarIO store
                case (entriesAfter, logsFor sampleTaskId stored) of
                  (Right afterEntries, Right storedLogs) -> do
                    afterEntries `shouldBe` expected
                    storedLogs `shouldBe` expected
                  (Left err, _) -> expectationFailure (show err)
                  (_, Left err) -> expectationFailure (show err)

    it "round-trips JSONL log entries" $
      withSystemTempDirectory "home-agents" $ \directory -> do
        let path = taskLogPath directory sampleTaskId
            entries =
              [ LogEntry 1 t0 AgentStream InfoLevel "first"
              , LogEntry 2 t1 RunnerStream ErrorLevel "second"
              ]
        mapM_ (appendTestLog path) entries
        readLogEntries path `shouldReturn` Right entries

    it "ignores a truncated final JSONL record" $
      withSystemTempDirectory "home-agents" $ \directory -> do
        let path = taskLogPath directory sampleTaskId
            entries =
              [ LogEntry 1 t0 AgentStream InfoLevel "first"
              , LogEntry 2 t1 RunnerStream InfoLevel "second"
              ]
        mapM_ (appendTestLog path) entries
        appendFile path "{\"seq\":3"
        readLogEntries path `shouldReturn` Right entries

    it "rejects malformed JSONL" $
      withSystemTempDirectory "home-agents" $ \directory -> do
        let path = taskLogPath directory sampleTaskId
        appendTestLog path (LogEntry 1 t0 AgentStream InfoLevel "valid")
        appendFile path "{not json}\n"
        entries <- readLogEntries path
        entries `shouldSatisfy` isLeft

  describe "container helper protocol" $ do
    let requests =
          [ StartContainer sampleTaskId "test-prompt" []
          , WaitContainer sampleTaskId
          , StopContainer sampleTaskId
          , DestroyContainer sampleTaskId
          , ClaimResume sampleTaskId sampleAttemptId 2
          , StartResume sampleTaskId sampleAttemptId 2 "test-prompt" []
          , ResumeStatus sampleTaskId
          , FenceResume sampleTaskId sampleAttemptId
          ]
        responses =
          [ ContainerStarted "container-1"
          , ContainerExited 0 Nothing
          , ContainerExited 143 (Just 15)
          , ContainerStopped
          , ContainerDestroyed
          , ContainerResumeClaimed
          , ContainerResumeStarted
          , ContainerResumeStatus (Just 2)
          , ContainerResumeStatus Nothing
          , ContainerFenced
          , ContainerFailed "failed"
          ]
    it "round-trips fixed requests" $
      map (\request -> encodeContainerRequest request >>= decodeContainerRequest) requests `shouldBe` map Right requests
    it "round-trips fixed responses" $
      map (either Left decodeContainerResponse . encodeContainerResponse) responses `shouldBe` map Right responses
    it "rejects invalid resume fields" $ do
      let attempt = rightOrFail (mkAttemptId "attempt-1")
      decodeContainerRequest (object ["op" .= ("claim_resume" :: T.Text), "task_id" .= sampleTaskId, "attempt_id" .= attempt, "expected_generation" .= (0 :: Integer)]) `shouldSatisfy` isLeft
      decodeContainerRequest (object ["op" .= ("claim_resume" :: T.Text), "task_id" .= sampleTaskId, "attempt_id" .= attempt, "expected_generation" .= (1 :: Integer), "path" .= ("/tmp" :: T.Text)]) `shouldSatisfy` isLeft
      decodeContainerRequest (object ["op" .= ("start_resume" :: T.Text), "task_id" .= sampleTaskId, "attempt_id" .= attempt, "expected_generation" .= (0 :: Integer)]) `shouldSatisfy` isLeft
      decodeContainerRequest (object ["op" .= ("fence_resume" :: T.Text), "task_id" .= sampleTaskId]) `shouldSatisfy` isLeft
      encodeContainerRequest (ClaimResume sampleTaskId attempt 0) `shouldSatisfy` isLeft
      encodeContainerRequest (StartResume sampleTaskId attempt 0 "test-prompt" []) `shouldSatisfy` isLeft
      decodeContainerResponse (object ["op" .= ("resume_status" :: T.Text), "stopped_generation" .= (0 :: Integer)]) `shouldSatisfy` isLeft
      encodeContainerResponse (ContainerResumeStatus (Just 0)) `shouldSatisfy` isLeft
    it "rejects unknown operations" $
      decodeContainerRequest (object ["op" .= ("exec" :: T.Text), "task_id" .= sampleTaskId]) `shouldSatisfy` isLeft
    it "rejects extra request fields" $
      decodeContainerRequest (object ["op" .= ("start" :: T.Text), "task_id" .= sampleTaskId, "path" .= ("/tmp" :: T.Text)]) `shouldSatisfy` isLeft
    it "rejects invalid task IDs" $ do
      decodeContainerRequest (object ["op" .= ("start" :: T.Text), "task_id" .= ("" :: T.Text)]) `shouldSatisfy` isLeft
      decodeContainerRequest (object ["op" .= ("start" :: T.Text), "task_id" .= ("../escape" :: T.Text)]) `shouldSatisfy` isLeft
      decodeContainerRequest (object ["op" .= ("start" :: T.Text), "task_id" .= T.replicate 129 "a"]) `shouldSatisfy` isLeft
    it "rejects missing required fields" $ do
      decodeContainerRequest (object ["op" .= ("start" :: T.Text)]) `shouldSatisfy` isLeft
      decodeContainerResponse (object ["op" .= ("started" :: T.Text)]) `shouldSatisfy` isLeft
    it "rejects extra response fields" $
      decodeContainerResponse (object ["op" .= ("started" :: T.Text), "container_id" .= ("c" :: T.Text), "path" .= ("/tmp" :: T.Text)]) `shouldSatisfy` isLeft
    it "rejects paths in opaque response fields" $ do
      decodeContainerResponse (object ["op" .= ("started" :: T.Text), "container_id" .= ("/tmp/container" :: T.Text)]) `shouldSatisfy` isLeft
      decodeContainerResponse (object ["op" .= ("failed" :: T.Text), "message" .= ("/tmp/secret" :: T.Text)]) `shouldSatisfy` isLeft
    it "enforces the failure-code contract" $ do
      let accepted = T.replicate 64 "a"
          rejected = T.replicate 65 "a"
      decodeContainerResponse (object ["op" .= ("failed" :: T.Text), "message" .= accepted]) `shouldSatisfy` isRight
      decodeContainerResponse (object ["op" .= ("failed" :: T.Text), "message" .= rejected]) `shouldSatisfy` isLeft
      decodeContainerResponse (object ["op" .= ("failed" :: T.Text), "message" .= ("launch failed" :: T.Text)]) `shouldSatisfy` isLeft
      encodeContainerResponse (ContainerFailed (T.unpack accepted)) `shouldSatisfy` isRight
      encodeContainerResponse (ContainerFailed (T.unpack rejected)) `shouldSatisfy` isLeft
      encodeContainerResponse (ContainerFailed "launch failed") `shouldSatisfy` isLeft
    it "reports unknown response operations" $ do
      let result = decodeContainerResponse (object ["op" .= ("other" :: T.Text), "extra" .= ("value" :: T.Text)])
      either (\message -> message `shouldContain` "unknown container response") (const (expectationFailure "unknown response operation accepted")) result
    it "rejects a non-numeric exit signal" $
      decodeContainerResponse (object ["op" .= ("exited" :: T.Text), "exit_code" .= (143 :: Int), "exit_signal" .= ("/tmp/secret" :: T.Text)]) `shouldSatisfy` isLeft
    it "rejects out-of-range exit signals" $ do
      mapM_ (\(signal :: Int) -> decodeContainerResponse (object ["op" .= ("exited" :: T.Text), "exit_code" .= (143 :: Int), "exit_signal" .= signal]) `shouldSatisfy` isLeft) [0, -1, 65]
      encodeContainerResponse (ContainerExited 143 (Just 0)) `shouldSatisfy` isLeft
      encodeContainerResponse (ContainerExited 143 (Just (-1))) `shouldSatisfy` isLeft
      encodeContainerResponse (ContainerExited 143 (Just 65)) `shouldSatisfy` isLeft

  describe "container helper actions" $ do
    let actions =
          HelperActions
            { helperStart = \_ _ _ -> pure (Right "container-1")
            , helperWait = \_ -> pure (Right (0, Nothing))
            , helperStop = \_ -> pure (Right ())
            , helperDestroy = \_ -> pure (Right ())
              , helperClaimResume = \_ _ _ -> pure (Left "not_stopped")
              , helperStartResume = \_ _ _ _ _ -> pure (Left "not_ready")
              , helperResumeStatus = \_ -> pure (Right Nothing)
              , helperClaimGate = testClaimGate
              , helperClaimStatus = \_ _ -> pure (Right Nothing)
              , helperFenceResume = \_ _ -> pure (Right Nothing)
            }
        failedStart =
          actions
            { helperStart = \_ _ _ -> pure (Left "failed")
            }
        retainedStart =
          actions
            { helperStart = \_ _ _ -> pure (Left "task_id_retained")
            }
        unreadableStart =
          actions
            { helperStart = \_ _ _ -> pure (Left "resume_state_unreadable")
            }
    it "tracks start and destroy by task ID" $ do
      containers <- newMVar Map.empty
      handleContainerRequest containers actions (StartContainer sampleTaskId "test-prompt" [])
        `shouldReturn` ContainerStarted "container-1"
      handleContainerRequest containers actions (DestroyContainer sampleTaskId)
        `shouldReturn` ContainerDestroyed
      handleContainerRequest containers actions (WaitContainer sampleTaskId)
        `shouldReturn` ContainerFailed "not_found"
    it "reports duplicate starts and action failures" $ do
      containers <- newMVar Map.empty
      _ <- handleContainerRequest containers actions (StartContainer sampleTaskId "test-prompt" [])
      handleContainerRequest containers actions (StartContainer sampleTaskId "test-prompt" [])
        `shouldReturn` ContainerFailed "already_started"
      handleContainerRequest containers failedStart (StartContainer sampleTaskId "test-prompt" [])
        `shouldReturn` ContainerFailed "already_started"
      handleContainerRequest containers failedStart (StartContainer (rightOrFail (mkTaskId "task-3")) "test-prompt" [])
        `shouldReturn` ContainerFailed "start_failed"
      handleContainerRequest containers retainedStart (StartContainer (rightOrFail (mkTaskId "task-4")) "test-prompt" [])
        `shouldReturn` ContainerFailed "task_id_retained"
      handleContainerRequest containers unreadableStart (StartContainer (rightOrFail (mkTaskId "task-5")) "test-prompt" [])
        `shouldReturn` ContainerFailed "resume_state_unreadable"
    it "returns wait and stop action results" $ do
      containers <- newMVar Map.empty
      _ <- handleContainerRequest containers actions (StartContainer sampleTaskId "test-prompt" [])
      handleContainerRequest containers actions (WaitContainer sampleTaskId)
        `shouldReturn` ContainerExited 0 Nothing
      handleContainerRequest containers actions (StopContainer sampleTaskId)
        `shouldReturn` ContainerStopped

    it "reserves a task before starting a container" $ do
      containers <- newMVar Map.empty
      entered <- newEmptyMVar
      release <- newEmptyMVar
      result <- newEmptyMVar
      calls <- newIORef (0 :: Int)
      let slowStart =
            actions
              { helperStart = \_ _ _ -> do
                  modifyIORef' calls (+ 1)
                  putMVar entered ()
                  takeMVar release
                  pure (Right "container-1")
              }
      threadId <- forkIO (handleContainerRequest containers slowStart (StartContainer sampleTaskId "test-prompt" []) >>= putMVar result)
      takeMVar entered
      handleContainerRequest containers slowStart (StartContainer sampleTaskId "test-prompt" [])
        `shouldReturn` ContainerFailed "not_ready"
      putMVar release ()
      takeMVar result `shouldReturn` ContainerStarted "container-1"
      readIORef calls `shouldReturn` 1
      void (killThread threadId)

    it "serializes concurrent stop and destroy actions" $ do
      containers <- newMVar Map.empty
      stopEntered <- newEmptyMVar
      stopRelease <- newEmptyMVar
      destroyEntered <- newEmptyMVar
      destroyRelease <- newEmptyMVar
      stopCalls <- newIORef (0 :: Int)
      destroyCalls <- newIORef (0 :: Int)
      let serialized =
            actions
              { helperStop = \_ -> do
                  modifyIORef' stopCalls (+ 1)
                  putMVar stopEntered ()
                  takeMVar stopRelease
                  pure (Right ())
              , helperDestroy = \_ -> do
                  modifyIORef' destroyCalls (+ 1)
                  putMVar destroyEntered ()
                  takeMVar destroyRelease
                  pure (Right ())
              , helperClaimResume = \_ _ _ -> pure (Left "not_stopped")
              , helperStartResume = \_ _ _ _ _ -> pure (Left "not_ready")
              , helperResumeStatus = \_ -> pure (Right Nothing)
              , helperClaimGate = testClaimGate
              , helperClaimStatus = \_ _ -> pure (Right Nothing)
              , helperFenceResume = \_ _ -> pure (Right Nothing)
              }
      _ <- handleContainerRequest containers serialized (StartContainer sampleTaskId "test-prompt" [])
      stopResult <- newEmptyMVar
      stopWorker <- forkIO (handleContainerRequest containers serialized (StopContainer sampleTaskId) >>= putMVar stopResult)
      takeMVar stopEntered
      handleContainerRequest containers serialized (StopContainer sampleTaskId)
        `shouldReturn` ContainerFailed "not_ready"
      putMVar stopRelease ()
      takeMVar stopResult `shouldReturn` ContainerStopped
      readIORef stopCalls `shouldReturn` 1
      destroyResult <- newEmptyMVar
      destroyWorker <- forkIO (handleContainerRequest containers serialized (DestroyContainer sampleTaskId) >>= putMVar destroyResult)
      takeMVar destroyEntered
      handleContainerRequest containers serialized (DestroyContainer sampleTaskId)
        `shouldReturn` ContainerFailed "not_ready"
      putMVar destroyRelease ()
      takeMVar destroyResult `shouldReturn` ContainerDestroyed
      readIORef destroyCalls `shouldReturn` 1
      void (killThread stopWorker)
      void (killThread destroyWorker)
    it "maps wait, stop, and destroy exceptions to fixed failures" $ do
      containers <- newMVar Map.empty
      stopCalls <- newIORef (0 :: Int)
      destroyCalls <- newIORef (0 :: Int)
      let throwingWait = actions { helperWait = \_ -> ioError (userError "wait failed") }
          throwingStop = actions { helperStop = \_ -> modifyIORef' stopCalls (+ 1) >> ioError (userError "stop failed") }
          throwingDestroy = actions { helperDestroy = \_ -> modifyIORef' destroyCalls (+ 1) >> ioError (userError "destroy failed") }
      _ <- handleContainerRequest containers actions (StartContainer sampleTaskId "test-prompt" [])
      handleContainerRequest containers throwingWait (WaitContainer sampleTaskId)
        `shouldReturn` ContainerFailed "wait_failed"
      handleContainerRequest containers throwingStop (StopContainer sampleTaskId)
        `shouldReturn` ContainerFailed "stop_failed"
      handleContainerRequest containers actions (WaitContainer sampleTaskId)
        `shouldReturn` ContainerExited 0 Nothing
      handleContainerRequest containers throwingStop (StopContainer sampleTaskId)
        `shouldReturn` ContainerFailed "not_ready"
      readIORef stopCalls `shouldReturn` 1
      let otherId = rightOrFail (mkTaskId "task-4")
      _ <- handleContainerRequest containers actions (StartContainer otherId "test-prompt" [])
      handleContainerRequest containers throwingDestroy (DestroyContainer otherId)
        `shouldReturn` ContainerFailed "destroy_failed"
      handleContainerRequest containers actions (WaitContainer otherId)
        `shouldReturn` ContainerFailed "not_ready"
      handleContainerRequest containers throwingDestroy (DestroyContainer otherId)
        `shouldReturn` ContainerFailed "not_ready"
      readIORef destroyCalls `shouldReturn` 1

    it "keeps the reservation when start returns an invalid ID" $ do
      containers <- newMVar Map.empty
      calls <- newIORef (0 :: Int)
      destroys <- newIORef (0 :: Int)
      let invalidFirst =
            actions
              { helperStart = \_ _ _ -> do
                  modifyIORef' calls (+ 1)
                  n <- readIORef calls
                  pure (Right (if n == 1 then "/invalid" else "container-1"))
              , helperDestroy = \_ -> modifyIORef' destroys (+ 1) >> pure (Right ())
              , helperClaimResume = \_ _ _ -> pure (Left "not_stopped")
              , helperStartResume = \_ _ _ _ _ -> pure (Left "not_ready")
              , helperResumeStatus = \_ -> pure (Right Nothing)
              , helperClaimGate = testClaimGate
              , helperClaimStatus = \_ _ -> pure (Right Nothing)
              , helperFenceResume = \_ _ -> pure (Right Nothing)
              }
      handleContainerRequest containers invalidFirst (StartContainer sampleTaskId "test-prompt" [])
        `shouldReturn` ContainerFailed "start_failed"
      readIORef destroys `shouldReturn` 0
      handleContainerRequest containers invalidFirst (StartContainer sampleTaskId "test-prompt" [])
        `shouldReturn` ContainerFailed "not_ready"

    it "returns wait_failed for an out-of-range exit signal" $ do
      containers <- newMVar Map.empty
      let badWait = actions { helperWait = \_ -> pure (Right (0, Just 999)) }
      _ <- handleContainerRequest containers actions (StartContainer sampleTaskId "test-prompt" [])
      handleContainerRequest containers badWait (WaitContainer sampleTaskId)
        `shouldReturn` ContainerFailed "wait_failed"
      handleContainerRequest containers actions (WaitContainer sampleTaskId)
        `shouldReturn` ContainerExited 0 Nothing

    it "keeps an ambiguous reservation when the start action throws" $ do
      containers <- newMVar Map.empty
      let throwing =
            actions
              { helperStart = \_ _ _ -> ioError (userError "launch failed")
              }
      handleContainerRequest containers throwing (StartContainer sampleTaskId "test-prompt" [])
        `shouldThrow` (\(_ :: SomeException) -> True)
      handleContainerRequest containers actions (StartContainer sampleTaskId "test-prompt" [])
        `shouldReturn` ContainerFailed "not_ready"
    it "keeps an ambiguous reservation when the start action is cancelled" $ do
      containers <- newMVar Map.empty
      entered <- newEmptyMVar
      done <- newEmptyMVar
      calls <- newIORef (0 :: Int)
      let blocking =
            actions
              { helperStart = \_ _ _ -> do
                  modifyIORef' calls (+ 1)
                  putMVar entered ()
                  threadDelay 10000000
                  pure (Right "container-1")
              }
      worker <- forkFinally
        (handleContainerRequest containers blocking (StartContainer sampleTaskId "test-prompt" []))
        (putMVar done)
      takeMVar entered
      killThread worker
      outcome <- takeMVar done
      outcome `shouldSatisfy` isLeft
      handleContainerRequest containers actions (StartContainer sampleTaskId "test-prompt" [])
        `shouldReturn` ContainerFailed "not_ready"
      readIORef calls `shouldReturn` 1

    it "waits for the exit code after a successful stop" $ do
      containers <- newMVar Map.empty
      let stoppedWait = actions { helperWait = \_ -> pure (Right (143, Just 15)) }
      _ <- handleContainerRequest containers actions (StartContainer sampleTaskId "test-prompt" [])
      handleContainerRequest containers actions (StopContainer sampleTaskId)
        `shouldReturn` ContainerStopped
      handleContainerRequest containers stoppedWait (WaitContainer sampleTaskId)
        `shouldReturn` ContainerExited 143 (Just 15)
      handleContainerRequest containers stoppedWait (WaitContainer sampleTaskId)
        `shouldReturn` ContainerExited 143 (Just 15)

    it "keeps the task mapping after wait, stop, and destroy failures" $ do
      let failingWait = actions { helperWait = \_ -> pure (Left "failed") }
          failingStop = actions { helperStop = \_ -> pure (Left "failed") }
          failingDestroy = actions { helperDestroy = \_ -> pure (Left "failed") }
      containers <- newMVar Map.empty
      _ <- handleContainerRequest containers actions (StartContainer sampleTaskId "test-prompt" [])
      handleContainerRequest containers failingWait (WaitContainer sampleTaskId)
        `shouldReturn` ContainerFailed "wait_failed"
      handleContainerRequest containers failingStop (StopContainer sampleTaskId)
        `shouldReturn` ContainerFailed "stop_failed"
      handleContainerRequest containers failingDestroy (DestroyContainer sampleTaskId)
        `shouldReturn` ContainerFailed "destroy_failed"
      handleContainerRequest containers actions (WaitContainer sampleTaskId)
        `shouldReturn` ContainerExited 0 Nothing
    it "serializes an unknown destroy against a same-ID start" $ do
      containers <- newMVar Map.empty
      entered <- newEmptyMVar
      release <- newEmptyMVar
      done <- newEmptyMVar :: IO (MVar (Either SomeException ContainerResponse))
      let serialized = actions
            { helperDestroy = \_ -> putMVar entered () >> takeMVar release >> pure (Right ())
            , helperStart = \_ _ _ -> ioError (userError "start ran during destroy")
            }
      worker <- forkFinally (handleContainerRequest containers serialized (DestroyContainer sampleTaskId)) (putMVar done)
      takeMVar entered
      handleContainerRequest containers serialized (StartContainer sampleTaskId "test-prompt" [])
        `shouldReturn` ContainerFailed "already_started"
      putMVar release ()
      result <- takeMVar done
      case result of
        Right ContainerDestroyed -> pure ()
        _ -> expectationFailure ("unexpected destroy result: " <> show (either (const "exception") show result))
      void (killThread worker)

    it "releases an unknown destroy reservation when cancelled" $ do
      containers <- newMVar Map.empty
      entered <- newEmptyMVar
      done <- newEmptyMVar
      let blocking = actions
            { helperDestroy = \_ -> putMVar entered () >> threadDelay 10000000 >> pure (Right ())
            , helperStart = \_ _ _ -> pure (Right "container-2")
            }
      worker <- forkFinally (handleContainerRequest containers blocking (DestroyContainer sampleTaskId)) (putMVar done)
      takeMVar entered
      killThread worker
      void (takeMVar done)
      handleContainerRequest containers blocking (StartContainer sampleTaskId "test-prompt" [])
        `shouldReturn` ContainerStarted "container-2"

    it "does not call wait or stop for unknown tasks" $ do
      containers <- newMVar Map.empty
      let inert = actions
            { helperWait = \_ -> ioError (userError "wait was called")
            , helperStop = \_ -> ioError (userError "stop was called")
            }
      handleContainerRequest containers inert (WaitContainer sampleTaskId)
        `shouldReturn` ContainerFailed "not_found"
      handleContainerRequest containers inert (StopContainer sampleTaskId)
        `shouldReturn` ContainerFailed "not_found"

    it "reports not_found for wait and stop" $ do
      containers <- newMVar Map.empty
      handleContainerRequest containers actions (WaitContainer sampleTaskId)
        `shouldReturn` ContainerFailed "not_found"
      handleContainerRequest containers actions (StopContainer sampleTaskId)
        `shouldReturn` ContainerFailed "not_found"

    it "admits one resume claim after a stopped container" $ do
      containers <- newMVar Map.empty
      let resumable = actions
            { helperClaimResume = \_ aid expected -> pure (if expected == 1 && aid == sampleAttemptId then Right Claimed else Left "already_claimed")
            , helperFenceResume = \_ _ -> pure (Right (Just Claimed))
            }
      _ <- handleContainerRequest containers resumable (StartContainer sampleTaskId "test-prompt" [])
      handleContainerRequest containers resumable (StopContainer sampleTaskId)
        `shouldReturn` ContainerStopped
      handleContainerRequest containers resumable (ClaimResume sampleTaskId sampleAttemptId 1)
        `shouldReturn` ContainerResumeClaimed
      handleContainerRequest containers resumable (ClaimResume sampleTaskId sampleAttemptId 1)
        `shouldReturn` ContainerResumeClaimed
      handleContainerRequest containers resumable (ClaimResume sampleTaskId sampleAttemptId2 1)
        `shouldReturn` ContainerFailed "already_claimed"
      handleContainerRequest containers resumable (StartContainer sampleTaskId "test-prompt" [])
        `shouldReturn` ContainerFailed "already_started"
      handleContainerRequest containers resumable (DestroyContainer sampleTaskId)
        `shouldReturn` ContainerFailed "not_ready"
      handleContainerRequest containers resumable (FenceResume sampleTaskId sampleAttemptId)
        `shouldReturn` ContainerResumeClaimed
    it "starts a claimed resume and exposes the running container" $ do
      containers <- newMVar Map.empty
      let resumable = actions
            { helperClaimResume = \_ _ _ -> pure (Right Claimed)
            , helperStartResume = \_ aid expected _ _ -> pure (if expected == 1 && aid == sampleAttemptId then Right "container-1" else Left "not_claimed")
            , helperResumeStatus = \_ -> pure (Right Nothing)
            }
      _ <- handleContainerRequest containers resumable (StartContainer sampleTaskId "test-prompt" [])
      handleContainerRequest containers resumable (StopContainer sampleTaskId)
        `shouldReturn` ContainerStopped
      handleContainerRequest containers resumable (ClaimResume sampleTaskId sampleAttemptId 1)
        `shouldReturn` ContainerResumeClaimed
      handleContainerRequest containers resumable (StartResume sampleTaskId sampleAttemptId2 1 "test-prompt" [])
        `shouldReturn` ContainerFailed "not_claimed"
      handleContainerRequest containers resumable (StartResume sampleTaskId sampleAttemptId 1 "test-prompt" [])
        `shouldReturn` ContainerResumeStarted
      handleContainerRequest containers resumable (WaitContainer sampleTaskId)
        `shouldReturn` ContainerExited 0 Nothing
      handleContainerRequest containers resumable (StartResume sampleTaskId sampleAttemptId2 1 "test-prompt" [])
        `shouldReturn` ContainerFailed "not_ready"

    it "keeps a claimed resume retryable after a pre-launch not_ready" $ do
      containers <- newMVar Map.empty
      calls <- newIORef (0 :: Int)
      let flaky = actions
            { helperClaimResume = \_ _ _ -> pure (Right Claimed)
            , helperStartResume = \_ _ _ _ _ -> do
                n <- atomicModifyIORef' calls (\value -> (value + 1, value + 1))
                pure (if n == 1 then Left "not_ready" else Right "container-1")
            , helperResumeStatus = \_ -> pure (Right Nothing)
            }
      _ <- handleContainerRequest containers flaky (StartContainer sampleTaskId "test-prompt" [])
      handleContainerRequest containers flaky (StopContainer sampleTaskId)
        `shouldReturn` ContainerStopped
      handleContainerRequest containers flaky (ClaimResume sampleTaskId sampleAttemptId 1)
        `shouldReturn` ContainerResumeClaimed
      handleContainerRequest containers flaky (StartResume sampleTaskId sampleAttemptId 1 "test-prompt" [])
        `shouldReturn` ContainerFailed "not_ready"
      handleContainerRequest containers flaky (StartResume sampleTaskId sampleAttemptId 1 "test-prompt" [])
        `shouldReturn` ContainerResumeStarted
      handleContainerRequest containers flaky (WaitContainer sampleTaskId)
        `shouldReturn` ContainerExited 0 Nothing

    it "keeps a claimed resume retryable after a retention rejection" $ do
      containers <- newMVar Map.empty
      calls <- newIORef (0 :: Int)
      let retained = actions
            { helperClaimResume = \_ _ _ -> pure (Right Claimed)
            , helperStartResume = \_ _ _ _ _ -> do
                n <- atomicModifyIORef' calls (\value -> (value + 1, value + 1))
                pure (if n == 1 then Left "resume_deleted" else Right "container-1")
            , helperResumeStatus = \_ -> pure (Right Nothing)
            }
      _ <- handleContainerRequest containers retained (StartContainer sampleTaskId "test-prompt" [])
      handleContainerRequest containers retained (StopContainer sampleTaskId)
        `shouldReturn` ContainerStopped
      handleContainerRequest containers retained (ClaimResume sampleTaskId sampleAttemptId 1)
        `shouldReturn` ContainerResumeClaimed
      handleContainerRequest containers retained (StartResume sampleTaskId sampleAttemptId 1 "test-prompt" [])
        `shouldReturn` ContainerFailed "resume_deleted"
      handleContainerRequest containers retained (StartResume sampleTaskId sampleAttemptId 1 "test-prompt" [])
        `shouldReturn` ContainerResumeStarted
      handleContainerRequest containers retained (WaitContainer sampleTaskId)
        `shouldReturn` ContainerExited 0 Nothing

    it "serializes competing resume starts" $ do
      containers <- newMVar Map.empty
      entered <- newEmptyMVar
      release <- newEmptyMVar
      let starts = actions
            { helperClaimResume = \_ _ _ -> pure (Right Claimed)
            , helperStartResume = \_ _ _ _ _ -> putMVar entered ( "test-prompt") >> takeMVar release >> pure (Right "container-1")
            , helperResumeStatus = \_ -> pure (Right Nothing)
            }
      _ <- handleContainerRequest containers starts (StartContainer sampleTaskId "test-prompt" [])
      handleContainerRequest containers starts (StopContainer sampleTaskId)
        `shouldReturn` ContainerStopped
      handleContainerRequest containers starts (ClaimResume sampleTaskId sampleAttemptId 1)
        `shouldReturn` ContainerResumeClaimed
      firstDone <- newEmptyMVar
      secondDone <- newEmptyMVar
      _ <- forkIO (handleContainerRequest containers starts (StartResume sampleTaskId sampleAttemptId 1 "test-prompt" []) >>= putMVar firstDone)
      takeMVar entered
      _ <- forkIO (handleContainerRequest containers starts (StartResume sampleTaskId sampleAttemptId2 1 "test-prompt" []) >>= putMVar secondDone)
      blocked <- timeout 200000 (takeMVar secondDone)
      blocked `shouldBe` Nothing
      putMVar release ()
      takeMVar firstDone `shouldReturn` ContainerResumeStarted
      takeMVar secondDone `shouldReturn` ContainerFailed "not_ready"
      handleContainerRequest containers starts (WaitContainer sampleTaskId)
        `shouldReturn` ContainerExited 0 Nothing

    it "reconciles a thrown claim against the durable phase" $ do
      containers <- newMVar Map.empty
      let claimed = actions
            { helperClaimResume = \_ _ _ -> ioError (userError "claim failed")
            , helperClaimStatus = \_ _ -> pure (Right (Just Claimed))
            }
          unclaimed = actions
            { helperClaimResume = \_ _ _ -> ioError (userError "claim failed")
            , helperClaimStatus = \_ _ -> pure (Right Nothing)
            }
      _ <- handleContainerRequest containers claimed (StartContainer sampleTaskId "test-prompt" [])
      handleContainerRequest containers claimed (StopContainer sampleTaskId)
        `shouldReturn` ContainerStopped
      handleContainerRequest containers claimed (ClaimResume sampleTaskId sampleAttemptId 1)
        `shouldReturn` ContainerResumeClaimed
      handleContainerRequest containers claimed (DestroyContainer sampleTaskId)
        `shouldReturn` ContainerFailed "not_ready"
      other <- newMVar Map.empty
      _ <- handleContainerRequest other unclaimed (StartContainer sampleTaskId "test-prompt" [])
      handleContainerRequest other unclaimed (StopContainer sampleTaskId)
        `shouldReturn` ContainerStopped
      handleContainerRequest other unclaimed (ClaimResume sampleTaskId sampleAttemptId 1)
        `shouldReturn` ContainerFailed "claim_failed"
      handleContainerRequest other unclaimed (DestroyContainer sampleTaskId)
        `shouldReturn` ContainerDestroyed

    it "keeps a running task when stop preflight fails" $ do
      containers <- newMVar Map.empty
      let failing = actions { helperStop = \_ -> pure (Left "stop_preflight_failed") }
      _ <- handleContainerRequest containers failing (StartContainer sampleTaskId "test-prompt" [])
      handleContainerRequest containers failing (StopContainer sampleTaskId)
        `shouldReturn` ContainerFailed "stop_failed"
      handleContainerRequest containers failing (WaitContainer sampleTaskId)
        `shouldReturn` ContainerExited 0 Nothing
      handleContainerRequest containers failing (DestroyContainer sampleTaskId)
        `shouldReturn` ContainerDestroyed

    it "keeps a stopped task unknown when state recording fails" $ do
      containers <- newMVar Map.empty
      let failing = actions { helperStop = \_ -> pure (Left "stop_state_failed") }
      _ <- handleContainerRequest containers failing (StartContainer sampleTaskId "test-prompt" [])
      handleContainerRequest containers failing (StopContainer sampleTaskId)
        `shouldReturn` ContainerFailed "stop_state_failed"
      handleContainerRequest containers failing (StartContainer sampleTaskId "test-prompt" [])
        `shouldReturn` ContainerFailed "already_started"
      handleContainerRequest containers failing (DestroyContainer sampleTaskId)
        `shouldReturn` ContainerFailed "not_ready"
      handleContainerRequest containers failing (WaitContainer sampleTaskId)
        `shouldReturn` ContainerExited 0 Nothing

    it "serializes competing claims and preserves the winner" $ do
      containers <- newMVar Map.empty
      entered <- newEmptyMVar
      release <- newEmptyMVar
      let claims = actions
            { helperClaimResume = \_ aid _ ->
                if aid == sampleAttemptId
                  then putMVar entered () >> takeMVar release >> pure (Left "already_claimed")
                  else pure (Right Claimed)
            }
      _ <- handleContainerRequest containers claims (StartContainer sampleTaskId "test-prompt" [])
      handleContainerRequest containers claims (StopContainer sampleTaskId)
        `shouldReturn` ContainerStopped
      firstDone <- newEmptyMVar
      secondDone <- newEmptyMVar
      _ <- forkIO (handleContainerRequest containers claims (ClaimResume sampleTaskId sampleAttemptId 1) >>= putMVar firstDone)
      takeMVar entered
      _ <- forkIO (handleContainerRequest containers claims (ClaimResume sampleTaskId sampleAttemptId2 1) >>= putMVar secondDone)
      blocked <- timeout 200000 (takeMVar secondDone)
      blocked `shouldBe` Nothing
      putMVar release ()
      takeMVar firstDone `shouldReturn` ContainerFailed "already_claimed"
      takeMVar secondDone `shouldReturn` ContainerResumeClaimed
      handleContainerRequest containers claims (DestroyContainer sampleTaskId)
        `shouldReturn` ContainerFailed "not_ready"

    it "reverts a rejected resume claim to stopped" $ do
      containers <- newMVar Map.empty
      let rejected = actions { helperClaimResume = \_ _ _ -> pure (Left "generation_mismatch") }
      _ <- handleContainerRequest containers rejected (StartContainer sampleTaskId "test-prompt" [])
      handleContainerRequest containers rejected (StopContainer sampleTaskId)
        `shouldReturn` ContainerStopped
      handleContainerRequest containers rejected (ClaimResume sampleTaskId sampleAttemptId 1)
        `shouldReturn` ContainerFailed "generation_mismatch"
      handleContainerRequest containers rejected (DestroyContainer sampleTaskId)
        `shouldReturn` ContainerDestroyed
    it "returns fence observations and installs an unclaimed fence" $ do
      containers <- newMVar Map.empty
      let observed = actions { helperFenceResume = \_ _ -> pure (Right (Just Claimed)) }
          installed = actions { helperFenceResume = \_ _ -> pure (Right Nothing) }
      handleContainerRequest containers observed (FenceResume sampleTaskId sampleAttemptId)
        `shouldReturn` ContainerResumeClaimed
      handleContainerRequest containers installed (FenceResume sampleTaskId sampleAttemptId2)
        `shouldReturn` ContainerFenced
      handleContainerRequest containers installed (FenceResume sampleTaskId sampleAttemptId2)
        `shouldReturn` ContainerFenced

  describe "nspawn actions" $ do
    it "uses a fixed minimal environment" $
      minimalEnvironment `shouldReturn` [("PATH", "/run/current-system/sw/bin:/usr/bin:/bin")]

    it "passes only PATH into systemd-nspawn and no host secrets" $
      withSystemTempDirectory "home-agents-nspawn-env" $ \directory -> do
        let workspace = directory </> "workspace"
            script = directory </> "systemd-nspawn"
            envFile = directory </> "env"
        createDirectoryIfMissing True workspace
        writeFile script $ unlines
          [ "#!/bin/sh"
          , "env > " <> shellQuote envFile
          , "trap '' TERM"
          , "touch .ready"
          , "while :; do sleep 1; done"
          ]
        callProcess "chmod" ["755", script]
        actions <- nspawnActions NspawnConfig
          { nspawnExecutable = script
          , nspawnRootfs = directory </> "rootfs"
          , nspawnWorkspaceRoot = workspace
          , nspawnPiPath = "/sw/bin/fake-pi"
          , nspawnModel = "test/model"
          , nspawnPiSettings = Nothing
          , nspawnAgentsMd = Nothing
          , nspawnStore = "/nix/store"
          , nspawnCpuCores = 2
          , nspawnMemoryMiB = 4096
          , nspawnHooks = defaultNspawnHooks
          }
        previousToken <- lookupEnv "GITHUB_TOKEN"
        previousHome <- lookupEnv "HOME"
        previousRef <- lookupEnv "AGENT_GH_OP_REF"
        let restoreEnv = do
              maybe (Posix.unsetEnv "GITHUB_TOKEN") (\value -> Posix.setEnv "GITHUB_TOKEN" value True) previousToken
              maybe (Posix.unsetEnv "HOME") (\value -> Posix.setEnv "HOME" value True) previousHome
              maybe (Posix.unsetEnv "AGENT_GH_OP_REF") (\value -> Posix.setEnv "AGENT_GH_OP_REF" value True) previousRef
            shellAdded line = any (\prefix -> prefix `isPrefixOf` line) ["PWD=", "OLDPWD=", "SHLVL=", "_="]
            isRightUnit (Right (Right ())) = True
            isRightUnit _ = False
            cleanup containerId = do
              stopped <- try (helperStop actions containerId) :: IO (Either SomeException (Either String ()))
              destroyed <- try (helperDestroy actions containerId) :: IO (Either SomeException (Either String ()))
              stopped `shouldSatisfy` isRightUnit
              destroyed `shouldSatisfy` isRightUnit
        (do
            Posix.setEnv "GITHUB_TOKEN" "host-token" True
            Posix.setEnv "HOME" "/host-home" True
            Posix.setEnv "AGENT_GH_OP_REF" "op://host/credential" True
            mask $ \restore -> do
              started <- helperStart actions runnerTaskId "test-prompt" []
              case started of
                Left err -> expectationFailure ("unexpected start failure: " <> err)
                Right containerId ->
                  (do
                      containerId `shouldBe` "task-2"
                      restore $ do
                        waitForFile (workspace </> "task-2" </> ".ready")
                        envLines <- lines <$> readFile envFile
                        filter (not . shellAdded) envLines
                          `shouldBe` ["PATH=/run/current-system/sw/bin:/usr/bin:/bin"]
                    )
                    `finally` cleanup containerId
          )
          `finally` restoreEnv

    it "starts, waits, stops, and destroys with fixed arguments" $
      withSystemTempDirectory "home-agents-nspawn" $ \directory -> do
        let workspace = directory </> "workspace"
            taskDirectory = workspace </> "task-2"
            otherDirectory = workspace </> "task-3"
            argsFile = directory </> "args"
            script = directory </> "systemd-nspawn"
        createDirectoryIfMissing True workspace
        writeFile script ("#!/bin/sh\nprintf '%s\\n' \"$@\" > " <> argsFile <> "\ntrap '' TERM\ntouch .ready\nwhile :; do sleep 1; done\n")
        callProcess "chmod" ["755", script]
        actions <- nspawnActions NspawnConfig
          { nspawnExecutable = script
          , nspawnRootfs = directory </> "rootfs"
          , nspawnWorkspaceRoot = workspace
          , nspawnPiPath = "/sw/bin/fake-pi"
          , nspawnModel = "test/model"
          , nspawnPiSettings = Nothing
          , nspawnAgentsMd = Nothing
          , nspawnStore = "/nix/store"
          , nspawnCpuCores = 2
          , nspawnMemoryMiB = 4096
          , nspawnHooks = defaultNspawnHooks
          }
        started <- helperStart actions runnerTaskId "test-prompt" []
        started `shouldBe` Right "task-2"
        let sessionTaskDirectory = workspace </> "sessions" </> "task-2"
        doesDirectoryExist sessionTaskDirectory `shouldReturn` True
        sessionStatus <- getFileStatus sessionTaskDirectory
        fileMode sessionStatus .&. 0o777 `shouldBe` 0o700
        waitForFile (taskDirectory </> ".ready")
        waitForFile argsFile
        canonicalTask <- canonicalizePath taskDirectory
        canonicalSession <- canonicalizePath sessionTaskDirectory
        lines <$> readFile argsFile `shouldReturn`
          [ "--quiet"
          , "--settings=no"
          , "--directory"
          , directory </> "rootfs"
          , "--volatile=overlay"
          , "--as-pid2"
          , "--private-network"
          , "--private-users=589824"
          , "--private-users-ownership=off"
          , "--drop-capability=CAP_AUDIT_CONTROL,CAP_AUDIT_WRITE,CAP_FSETID,CAP_IPC_OWNER,CAP_LEASE,CAP_LINUX_IMMUTABLE,CAP_NET_BIND_SERVICE,CAP_NET_BROADCAST,CAP_NET_RAW,CAP_SETFCAP,CAP_SYS_BOOT,CAP_SYS_NICE,CAP_SYS_PTRACE,CAP_SYS_RESOURCE,CAP_SYS_TTY_CONFIG"
          , "--tmpfs"
          , "/tmp:mode=1777"
          , "--bind-ro"
          , "/nix/store:/nix/store"
          , "--bind"
          , canonicalTask <> ":/workspace"
          , "--bind"
          , canonicalSession <> ":/sessions"
          , "--chdir"
          , "/workspace"
          , "--"
          , "/bin/setpriv"
          , "--reuid=1000"
          , "--regid=1000"
          , "--clear-groups"
          , "--inh-caps=-all"
          , "--bounding-set=-all"
          , "--no-new-privs"
          , "/sw/bin/fake-pi"
          , "--mode"
          , "json"
          , "--session-dir"
          , "/sessions"
          , "--session-id"
          , "task-2"
          , "--model"
          , "test/model"
          , "--"
          , "@/sessions/.prompt-1.md"
          ]
        helperStop actions "task-2" `shouldReturn` Right ()
        stopped <- timeout 3000000 (helperWait actions "task-2")
        stopped `shouldSatisfy` maybe False (either (const False) (const True))
        repeated <- helperWait actions "task-2"
        repeated `shouldBe` maybe (Left "timeout") id stopped
        doesDirectoryExist sessionTaskDirectory `shouldReturn` True
        helperDestroy actions "task-2" `shouldReturn` Right ()
        doesDirectoryExist sessionTaskDirectory `shouldReturn` False
        helperWait actions "task-2" `shouldReturn` Left "not_found"
        helperStart actions runnerTaskId "test-prompt" [] `shouldReturn` Right "task-2"
        helperDestroy actions "task-2" `shouldReturn` Right ()
        _ <- helperStart actions (rightOrFail (mkTaskId "task-3")) "test-prompt" []
        waitForFile (otherDirectory </> ".ready")
        helperDestroy actions "task-3" `shouldReturn` Right ()
        helperWait actions "task-3" `shouldReturn` Left "not_found"

    it "passes Pi settings through a writable agent directory" $
      withSystemTempDirectory "home-agents-nspawn-settings" $ \directory -> do
        let workspace = directory </> "workspace"
            argsFile = directory </> "args"
            script = directory </> "systemd-nspawn"
            settingsPath = "/nix/store/home-agents-pi-settings.json"
            wrapper = "/bin/mkdir -p /tmp/pi-agent && /bin/chmod 700 /tmp/pi-agent && /bin/cp \"$1\" /tmp/pi-agent/settings.json && /bin/chmod 600 /tmp/pi-agent/settings.json && export PI_CODING_AGENT_DIR=/tmp/pi-agent && shift && exec \"$@\""
        createDirectoryIfMissing True workspace
        writeFile script ("#!/bin/sh\nprintf '%s\\n' \"$@\" > " <> argsFile <> "\ntrap '' TERM\ntouch .ready\nwhile :; do sleep 1; done\n")
        callProcess "chmod" ["755", script]
        actions <- nspawnActions NspawnConfig
          { nspawnExecutable = script
          , nspawnRootfs = directory </> "rootfs"
          , nspawnWorkspaceRoot = workspace
          , nspawnPiPath = "/sw/bin/fake-pi"
          , nspawnModel = "test/model"
          , nspawnStore = "/nix/store"
          , nspawnCpuCores = 2
          , nspawnMemoryMiB = 4096
          , nspawnPiSettings = Just settingsPath
          , nspawnAgentsMd = Nothing
          , nspawnHooks = defaultNspawnHooks
          }
        helperStart actions runnerTaskId "test-prompt" [] `shouldReturn` Right "task-2"
        waitForFile (workspace </> "task-2" </> ".ready")
        waitForFile argsFile
        args <- lines <$> readFile argsFile
        args `shouldSatisfy` isInfixOf
          [ "/bin/setpriv"
          , "--reuid=1000"
          , "--regid=1000"
          , "--clear-groups"
          , "--inh-caps=-all"
          , "--bounding-set=-all"
          , "--no-new-privs"
          , "/bin/sh"
          , "-c"
          , wrapper
          , "home-agents-pi"
          , settingsPath
          , "/sw/bin/fake-pi"
          , "--mode"
          , "json"
          , "--session-dir"
          , "/sessions"
          , "--session-id"
          , "task-2"
          , "--model"
          , "test/model"
          , "--"
          , "@/sessions/.prompt-1.md"
          ]
        helperStop actions "task-2" `shouldReturn` Right ()
        helperDestroy actions "task-2" `shouldReturn` Right ()

    it "passes Pi instructions without replacing the default agent directory" $
      withSystemTempDirectory "home-agents-nspawn-agents-md" $ \directory -> do
        let workspace = directory </> "workspace"
            argsFile = directory </> "args"
            script = directory </> "systemd-nspawn"
            agentsMdPath = "/nix/store/home-agents-AGENTS.md"
        createDirectoryIfMissing True workspace
        writeFile script ("#!/bin/sh\nprintf '%s\\n' \"$@\" > " <> shellQuote argsFile <> "\ntrap '' TERM\ntouch .ready\nwhile :; do sleep 1; done\n")
        callProcess "chmod" ["755", script]
        actions <- nspawnActions NspawnConfig
          { nspawnExecutable = script
          , nspawnRootfs = directory </> "rootfs"
          , nspawnWorkspaceRoot = workspace
          , nspawnPiPath = "/sw/bin/fake-pi"
          , nspawnModel = "test/model"
          , nspawnStore = "/nix/store"
          , nspawnCpuCores = 2
          , nspawnMemoryMiB = 4096
          , nspawnPiSettings = Nothing
          , nspawnAgentsMd = Just agentsMdPath
          , nspawnHooks = defaultNspawnHooks
          }
        helperStart actions runnerTaskId "test-prompt" [] `shouldReturn` Right "task-2"
        waitForFile (workspace </> "task-2" </> ".ready")
        waitForFile argsFile
        args <- lines <$> readFile argsFile
        args `shouldSatisfy` isInfixOf
          [ "/bin/setpriv"
          , "--reuid=1000"
          , "--regid=1000"
          , "--clear-groups"
          , "--inh-caps=-all"
          , "--bounding-set=-all"
          , "--no-new-privs"
          , "/sw/bin/fake-pi"
          , "--append-system-prompt"
          , agentsMdPath
          , "--mode"
          , "json"
          , "--session-dir"
          , "/sessions"
          , "--session-id"
          , "task-2"
          , "--model"
          , "test/model"
          , "--"
          , "@/sessions/.prompt-1.md"
          ]
        "/bin/sh" `notElem` args `shouldBe` True
        any (isInfixOf "PI_CODING_AGENT_DIR") args `shouldBe` False
        helperStop actions "task-2" `shouldReturn` Right ()
        helperDestroy actions "task-2" `shouldReturn` Right ()

    it "passes Pi settings and instructions together through a writable agent directory" $
      withSystemTempDirectory "home-agents-nspawn-pi-config" $ \directory -> do
        let workspace = directory </> "workspace"
            argsFile = directory </> "args"
            script = directory </> "systemd-nspawn"
            settingsPath = "/nix/store/home-agents-pi-settings.json"
            agentsMdPath = "/nix/store/home-agents-AGENTS.md"
            wrapper = "/bin/mkdir -p /tmp/pi-agent && /bin/chmod 700 /tmp/pi-agent && /bin/cp \"$1\" /tmp/pi-agent/settings.json && /bin/chmod 600 /tmp/pi-agent/settings.json && /bin/cp \"$2\" /tmp/pi-agent/AGENTS.md && /bin/chmod 600 /tmp/pi-agent/AGENTS.md && export PI_CODING_AGENT_DIR=/tmp/pi-agent && shift 2 && exec \"$@\""
        createDirectoryIfMissing True workspace
        writeFile script ("#!/bin/sh\nprintf '%s\\n' \"$@\" > " <> shellQuote argsFile <> "\ntrap '' TERM\ntouch .ready\nwhile :; do sleep 1; done\n")
        callProcess "chmod" ["755", script]
        actions <- nspawnActions NspawnConfig
          { nspawnExecutable = script
          , nspawnRootfs = directory </> "rootfs"
          , nspawnWorkspaceRoot = workspace
          , nspawnPiPath = "/sw/bin/fake-pi"
          , nspawnModel = "test/model"
          , nspawnStore = "/nix/store"
          , nspawnCpuCores = 2
          , nspawnMemoryMiB = 4096
          , nspawnPiSettings = Just settingsPath
          , nspawnAgentsMd = Just agentsMdPath
          , nspawnHooks = defaultNspawnHooks
          }
        helperStart actions runnerTaskId "test-prompt" [] `shouldReturn` Right "task-2"
        waitForFile (workspace </> "task-2" </> ".ready")
        waitForFile argsFile
        args <- lines <$> readFile argsFile
        args `shouldSatisfy` isInfixOf
          [ "/bin/setpriv"
          , "--reuid=1000"
          , "--regid=1000"
          , "--clear-groups"
          , "--inh-caps=-all"
          , "--bounding-set=-all"
          , "--no-new-privs"
          , "/bin/sh"
          , "-c"
          , wrapper
          , "home-agents-pi"
          , settingsPath
          , agentsMdPath
          , "/sw/bin/fake-pi"
          , "--mode"
          , "json"
          , "--session-dir"
          , "/sessions"
          , "--session-id"
          , "task-2"
          , "--model"
          , "test/model"
          , "--"
          , "@/sessions/.prompt-1.md"
          ]
        helperStop actions "task-2" `shouldReturn` Right ()
        helperDestroy actions "task-2" `shouldReturn` Right ()

  describe "nspawn waiter cleanup" $ do
    it "terminates the waiter after a successful state update" $ do
      exitVar <- newEmptyMVar
      worker <- forkIO (readMVar exitVar)
      waitForBlocked worker
      _ <- cleanupWaiterOnSuccess worker (pure (Right ()))
      waitForDead worker

    it "keeps the waiter after a failed state update" $ do
      exitVar <- newEmptyMVar
      worker <- forkIO (readMVar exitVar)
      waitForBlocked worker
      cleanupWaiterOnSuccess worker (pure (Left "failed")) `shouldReturn` Left "failed"
      threadStatus worker `shouldReturn` ThreadBlocked BlockedOnMVar
      killThread worker

  describe "nspawn stop completion" $ do
    it "waits for the exit notification when the unit is absent" $ do
      exitVar <- newEmptyMVar
      result <- newEmptyMVar
      worker <- forkIO (completeStop UnitStopAbsent exitVar >>= putMVar result)
      waitForBlocked worker
      putMVar exitVar (ExitObserved ExitSuccess)
      takeMVar result `shouldReturn` True

    it "fails when the exit observation never arrives" $ do
      exitVar <- newEmptyMVar
      completeStopWith 100000 UnitStopAbsent exitVar `shouldReturn` False

    it "accepts an observed abnormal exit for an absent unit" $ do
      exitVar <- newEmptyMVar
      putMVar exitVar (ExitObserved (ExitFailure 7))
      completeStop UnitStopAbsent exitVar `shouldReturn` True

    it "does not accept a failed exit observation" $ do
      exitVar <- newEmptyMVar
      putMVar exitVar ExitObservationFailed
      completeStop UnitStopAbsent exitVar `shouldReturn` False

    it "does not accept a stop error even if the exit notification exists" $ do
      exitVar <- newEmptyMVar
      putMVar exitVar (ExitObserved ExitSuccess)
      completeStop (UnitStopError "dbus failed") exitVar `shouldReturn` False

    it "accepts a confirmed unit stop" $ do
      exitVar <- newEmptyMVar
      completeStop UnitStopped exitVar `shouldReturn` True

  describe "nspawn resume state" $ do
    it "blocks resume when a retention record exists" $
      withSystemTempDirectory "home-agents-nspawn-retention" $ \directory -> do
        let workspace = directory </> "workspace"
            attempt = rightOrFail (mkAttemptId "resume-1")
            now = UTCTime (fromGregorian 2026 12 13) 0
        createDirectoryIfMissing True workspace
        actions <- nspawnActions NspawnConfig
          { nspawnExecutable = directory </> "systemd-nspawn"
          , nspawnRootfs = directory </> "rootfs"
          , nspawnWorkspaceRoot = workspace
          , nspawnPiPath = "/sw/bin/fake-pi"
          , nspawnModel = "test/model"
          , nspawnPiSettings = Nothing
          , nspawnAgentsMd = Nothing
          , nspawnStore = "/nix/store"
          , nspawnCpuCores = 2
          , nspawnMemoryMiB = 4096
          , nspawnHooks = defaultNspawnHooks
          }
        let writeRecord phase finished err = do
              createDirectoryIfMissing True (workspace </> "state" </> "retention")
              BS.writeFile (Retention.retentionPath workspace (rightOrFail (mkTaskId "task-2")))
                (BL.toStrict (encode (mkRetentionRecord "task-2" 1 now phase now finished "test" err Nothing)))
            blocks = do
              helperResumeStatus actions runnerTaskId `shouldReturn` Left "resume_deleted"
              helperClaimResume actions runnerTaskId attempt 1 `shouldReturn` Left "resume_deleted"
              helperFenceResume actions runnerTaskId attempt `shouldReturn` Left "resume_deleted"
        writeRecord Retention.RetentionDeleting Nothing Nothing
        blocks
        writeRecord Retention.RetentionDeleted (Just now) Nothing
        blocks
        writeRecord Retention.RetentionFailed (Just now) (Just "delete_failed")
        blocks
        removeFile (Retention.retentionPath workspace (rightOrFail (mkTaskId "task-2")))
        createSymbolicLink (directory </> "missing") (Retention.retentionPath workspace (rightOrFail (mkTaskId "task-2")))
        helperResumeStatus actions runnerTaskId `shouldReturn` Left "resume_state_unreadable"
        helperClaimResume actions runnerTaskId attempt 1 `shouldReturn` Left "resume_state_unreadable"
        helperFenceResume actions runnerTaskId attempt `shouldReturn` Left "resume_state_unreadable"

    it "keeps retention records outside the launch-record namespace" $
      withSystemTempDirectory "home-agents-nspawn-retention-name" $ \directory -> do
        let workspace = directory </> "workspace"
            script = directory </> "systemd-nspawn"
            task = rightOrFail (mkTaskId "task-2")
            other = "task-2.retention" :: T.Text
            now = UTCTime (fromGregorian 2026 12 13) 0
            record = mkRetentionRecord (taskIdText task) 1 now Retention.RetentionDeleting now Nothing "test" Nothing Nothing
        createDirectoryIfMissing True (workspace </> "state" </> "retention")
        writeFile script "#!/bin/sh\ntrap '' TERM\ntouch .ready\nwhile :; do sleep 1; done\n"
        callProcess "chmod" ["755", script]
        BS.writeFile (Retention.retentionPath workspace task) (BL.toStrict (encode record))
        actions <- nspawnActions NspawnConfig
          { nspawnExecutable = script
          , nspawnRootfs = directory </> "rootfs"
          , nspawnWorkspaceRoot = workspace
          , nspawnPiPath = "/sw/bin/fake-pi"
          , nspawnModel = "test/model"
          , nspawnPiSettings = Nothing
          , nspawnAgentsMd = Nothing
          , nspawnStore = "/nix/store"
          , nspawnCpuCores = 2
          , nspawnMemoryMiB = 4096
          , nspawnHooks = defaultNspawnHooks
          }
        helperStart actions (rightOrFail (mkTaskId other)) "test-prompt" [] `shouldReturn` Right (T.unpack other)
        waitForFile (workspace </> T.unpack other </> ".ready")
        helperStop actions (T.unpack other) `shouldReturn` Right ()
        helperDestroy actions (T.unpack other) `shouldReturn` Right ()
        BS.readFile (Retention.retentionPath workspace task) `shouldReturn` BL.toStrict (encode record)

    it "does not transition resume state when the retention guard blocks" $
      withSystemTempDirectory "home-agents-nspawn-retention-guard" $ \directory -> do
        let workspace = directory </> "workspace"
            task = rightOrFail (mkTaskId "task-1")
            guard = pure (Left "resume_state_unreadable")
        result <- transitionResumeStateIOGuarded workspace (taskIdText task) guard $ \state -> do
          expectationFailure "transition executed despite blocked retention guard"
          pure (Right ((), state))
        result `shouldBe` Left "resume_state_unreadable"
        state <- readResumeState workspace (taskIdText task)
        state `shouldBe` Right emptyResumeState

    it "records a stopped generation, admits one claim, and removes state on destroy" $
      withSystemTempDirectory "home-agents-nspawn" $ \directory -> do
        let workspace = directory </> "workspace"
            taskDirectory = workspace </> "task-2"
            script = directory </> "systemd-nspawn"
            attempt = rightOrFail (mkAttemptId "resume-1")
            fencedAttempt = rightOrFail (mkAttemptId "resume-2")
        createDirectoryIfMissing True workspace
        writeFile script "#!/bin/sh\ntrap '' TERM\ntouch .ready\nwhile :; do sleep 1; done\n"
        callProcess "chmod" ["755", script]
        actions <- nspawnActions NspawnConfig
          { nspawnExecutable = script
          , nspawnRootfs = directory </> "rootfs"
          , nspawnWorkspaceRoot = workspace
          , nspawnPiPath = "/sw/bin/fake-pi"
          , nspawnModel = "test/model"
          , nspawnPiSettings = Nothing
          , nspawnAgentsMd = Nothing
          , nspawnStore = "/nix/store"
          , nspawnCpuCores = 2
          , nspawnMemoryMiB = 4096
          , nspawnHooks = defaultNspawnHooks
          }
        helperStart actions runnerTaskId "test-prompt" [] `shouldReturn` Right "task-2"
        waitForFile (taskDirectory </> ".ready")
        helperStop actions "task-2" `shouldReturn` Right ()
        writePiSession workspace "task-2"
        state <- readResumeState workspace "task-2"
        resumeStoppedGeneration (rightOrFail state) `shouldBe` Just 1
        helperClaimResume actions runnerTaskId attempt 1 `shouldReturn` Right Claimed
        helperClaimResume actions runnerTaskId attempt 1 `shouldReturn` Right Claimed
        helperFenceResume actions runnerTaskId attempt `shouldReturn` Right (Just Claimed)
        helperClaimResume actions runnerTaskId fencedAttempt 1 `shouldReturn` Left "already_claimed"
        helperFenceResume actions runnerTaskId fencedAttempt `shouldReturn` Right Nothing
        helperClaimResume actions runnerTaskId fencedAttempt 1 `shouldReturn` Left "fenced"
        helperDestroy actions "task-2" `shouldReturn` Left "not_ready"
        doesDirectoryExist taskDirectory `shouldReturn` True
        helperStart actions (rightOrFail (mkTaskId "task-3")) "test-prompt" [] `shouldReturn` Right "task-3"
        waitForFile (workspace </> "task-3" </> ".ready")
        helperStop actions "task-3" `shouldReturn` Right ()
        helperDestroy actions "task-3" `shouldReturn` Right ()
        afterDestroy <- readResumeState workspace "task-3"
        afterDestroy `shouldBe` Right emptyResumeState
        doesFileExist (resumePath workspace "task-3" <> ".lock") `shouldReturn` True
        helperClaimResume actions (rightOrFail (mkTaskId "task-3")) attempt 1 `shouldReturn` Left "workspace_missing"

    it "refuses a fresh start for a retained task id" $
      withSystemTempDirectory "home-agents-nspawn-retained-start" $ \directory -> do
        let workspace = directory </> "workspace"
            script = directory </> "systemd-nspawn"
            task = rightOrFail (mkTaskId "task-2")
            now = UTCTime (fromGregorian 2026 12 13) 0
            config = NspawnConfig
              { nspawnExecutable = script
              , nspawnRootfs = directory </> "rootfs"
              , nspawnWorkspaceRoot = workspace
              , nspawnPiPath = "/sw/bin/fake-pi"
              , nspawnModel = "test/model"
              , nspawnPiSettings = Nothing
              , nspawnAgentsMd = Nothing
              , nspawnStore = "/nix/store"
              , nspawnCpuCores = 2
              , nspawnMemoryMiB = 4096
              , nspawnHooks = defaultNspawnHooks
              }
        createDirectoryIfMissing True workspace
        writeFile script "#!/bin/sh\nexit 0\n"
        callProcess "chmod" ["755", script]
        actions <- nspawnActions config
        createDirectoryIfMissing True (workspace </> "state" </> "retention")
        BS.writeFile (Retention.retentionPath workspace task)
          (BL.toStrict (encode (mkRetentionRecord "task-2" 1 now Retention.RetentionDeleting now Nothing "test" Nothing Nothing)))
        helperStart actions task "test-prompt" [] `shouldReturn` Left "task_id_retained"
        doesDirectoryExist (workspace </> "task-2") `shouldReturn` False
        removeFile (Retention.retentionPath workspace task)
        helperStart actions task "test-prompt" [] `shouldReturn` Right "task-2"

    it "fails closed on an unreadable retention record during a fresh start" $
      withSystemTempDirectory "home-agents-nspawn-unreadable-retention" $ \directory -> do
        let workspace = directory </> "workspace"
            script = directory </> "systemd-nspawn"
            task = rightOrFail (mkTaskId "task-2")
            config = NspawnConfig
              { nspawnExecutable = script
              , nspawnRootfs = directory </> "rootfs"
              , nspawnWorkspaceRoot = workspace
              , nspawnPiPath = "/sw/bin/fake-pi"
              , nspawnModel = "test/model"
              , nspawnPiSettings = Nothing
              , nspawnAgentsMd = Nothing
              , nspawnStore = "/nix/store"
              , nspawnCpuCores = 2
              , nspawnMemoryMiB = 4096
              , nspawnHooks = defaultNspawnHooks
              }
            record = Retention.retentionPath workspace task
        createDirectoryIfMissing True workspace
        writeFile script "#!/bin/sh\nexit 0\n"
        callProcess "chmod" ["755", script]
        actions <- nspawnActions config
        createDirectoryIfMissing True (workspace </> "state" </> "retention")
        writeFile record "not json"
        helperStart actions task "test-prompt" [] `shouldReturn` Left "resume_state_unreadable"
        doesDirectoryExist (workspace </> "task-2") `shouldReturn` False
        readFile record `shouldReturn` "not json"
        removeFile record
        helperStart actions task "test-prompt" [] `shouldReturn` Right "task-2"

    it "rejects a fresh start when the workspace root is a symlink" $
      withSystemTempDirectory "home-agents-nspawn-symlink-root" $ \directory -> do
        let workspace = directory </> "workspace"
            target = directory </> "target"
            script = directory </> "systemd-nspawn"
            task = rightOrFail (mkTaskId "task-2")
            config = NspawnConfig
              { nspawnExecutable = script
              , nspawnRootfs = directory </> "rootfs"
              , nspawnWorkspaceRoot = workspace
              , nspawnPiPath = "/sw/bin/fake-pi"
              , nspawnModel = "test/model"
              , nspawnPiSettings = Nothing
              , nspawnAgentsMd = Nothing
              , nspawnStore = "/nix/store"
              , nspawnCpuCores = 2
              , nspawnMemoryMiB = 4096
              , nspawnHooks = defaultNspawnHooks
              }
        createDirectoryIfMissing True target
        createSymbolicLink target workspace
        writeFile script "#!/bin/sh\nexit 0\n"
        callProcess "chmod" ["755", script]
        actions <- nspawnActions config
        helperStart actions task "test-prompt" [] `shouldReturn` Left "workspace_ownership_failed"
        doesDirectoryExist (target </> "task-2") `shouldReturn` False

    it "keeps a resume start retryable after a retention rejection" $
      withSystemTempDirectory "home-agents-nspawn-retention-start" $ \directory -> do
        let workspace = directory </> "workspace"
            script = directory </> "systemd-nspawn"
            attempt = rightOrFail (mkAttemptId "resume-1")
            task = rightOrFail (mkTaskId "task-2")
            now = UTCTime (fromGregorian 2026 12 13) 0
            config = NspawnConfig
              { nspawnExecutable = script
              , nspawnRootfs = directory </> "rootfs"
              , nspawnWorkspaceRoot = workspace
              , nspawnPiPath = "/sw/bin/fake-pi"
              , nspawnModel = "test/model"
              , nspawnPiSettings = Nothing
              , nspawnAgentsMd = Nothing
              , nspawnStore = "/nix/store"
              , nspawnCpuCores = 2
              , nspawnMemoryMiB = 4096
              , nspawnHooks = defaultNspawnHooks
              }
        createDirectoryIfMissing True workspace
        writeFile script "#!/bin/sh\ntrap '' TERM\ntouch .ready\nexit 0\n"
        callProcess "chmod" ["755", script]
        actions <- nspawnActions config
        helperStart actions task "test-prompt" [] `shouldReturn` Right "task-2"
        waitForFile (workspace </> "task-2" </> ".ready")
        helperStop actions "task-2" `shouldReturn` Right ()
        writePiSession workspace "task-2"
        helperClaimResume actions task attempt 1 `shouldReturn` Right Claimed
        createDirectoryIfMissing True (workspace </> "state" </> "retention")
        BS.writeFile (Retention.retentionPath workspace task)
          (BL.toStrict (encode (mkRetentionRecord "task-2" 1 now Retention.RetentionDeleting now Nothing "test" Nothing Nothing)))
        helperStartResume actions task attempt 1 "resume prompt" [] `shouldReturn` Left "resume_deleted"
        removeFile (Retention.retentionPath workspace task)
        helperStartResume actions task attempt 1 "resume prompt" [] `shouldReturn` Right "task-2"

    it "starts a resumed generation after a claim" $
      withSystemTempDirectory "home-agents-nspawn-resume-start" $ \directory -> do
        let workspace = directory </> "workspace"
            taskDirectory = workspace </> "task-2"
            script = directory </> "systemd-nspawn"
            argsFile = directory </> "resume-args"
            attempt = rightOrFail (mkAttemptId "resume-1")
            config = NspawnConfig
              { nspawnExecutable = script
              , nspawnRootfs = directory </> "rootfs"
              , nspawnWorkspaceRoot = workspace
              , nspawnPiPath = "/sw/bin/fake-pi"
              , nspawnModel = "test/model"
              , nspawnPiSettings = Nothing
              , nspawnAgentsMd = Nothing
              , nspawnStore = "/nix/store"
              , nspawnCpuCores = 2
              , nspawnMemoryMiB = 4096
              , nspawnHooks = defaultNspawnHooks
              }
        createDirectoryIfMissing True workspace
        writeFile script ("#!/bin/sh\nprintf '%s\\n' \"$*\" >> " <> argsFile <> "\ntrap '' TERM\ntouch .ready\nexit 0\n")
        callProcess "chmod" ["755", script]
        actions <- nspawnActions config
        helperStart actions runnerTaskId "test-prompt" [] `shouldReturn` Right "task-2"
        waitForFile (taskDirectory </> ".ready")
        helperResumeStatus actions runnerTaskId `shouldReturn` Right Nothing
        doesFileExist (resumePath workspace "task-2" <> ".lock") `shouldReturn` False
        helperStop actions "task-2" `shouldReturn` Right ()
        helperResumeStatus actions runnerTaskId `shouldReturn` Right (Just 1)
        writePiSession workspace "task-2"
        helperClaimResume actions runnerTaskId attempt 1 `shouldReturn` Right Claimed
        restarted <- nspawnActions config
        helperStartResume restarted runnerTaskId attempt 1 "resume prompt" [] `shouldReturn` Right "task-2"
        let waitForExit = do
              result <- helperWait restarted "task-2"
              case result of
                Right (0, Nothing) -> pure ()
                Left "not_ready" -> threadDelay 100000 >> waitForExit
                _ -> expectationFailure ("unexpected wait result: " <> show result)
        timeout 3000000 waitForExit `shouldReturn` Just ()
        state <- expectRight =<< readResumeState workspace "task-2"
        resumeCurrentGeneration state `shouldBe` Just 2
        fmap claimPhase (Map.lookup "resume-1" (resumeClaims state)) `shouldBe` Just Started
        invocations <- lines <$> readFile argsFile
        length invocations `shouldBe` 2
        case invocations of
          [_first, second] -> do
            second `shouldSatisfy` isInfixOf ("--session-dir /sessions")
            second `shouldSatisfy` isInfixOf "--session-id task-2"
            second `shouldSatisfy` isInfixOf ("sessions" </> "task-2" <> ":/sessions")
            second `shouldSatisfy` isInfixOf "@/sessions/.prompt-2.md"
          _ -> expectationFailure (show invocations)

    it "starts a claimed resume from a recovered DestroyFailed slot" $
      withSystemTempDirectory "home-agents-nspawn-recovered-resume" $ \directory -> do
        let workspace = directory </> "workspace"
            taskDirectory = workspace </> "task-2"
            script = directory </> "systemd-nspawn"
            attempt = rightOrFail (mkAttemptId "resume-1")
            config = NspawnConfig
              { nspawnExecutable = script
              , nspawnRootfs = directory </> "rootfs"
              , nspawnWorkspaceRoot = workspace
              , nspawnPiPath = "/sw/bin/fake-pi"
              , nspawnModel = "test/model"
              , nspawnPiSettings = Nothing
              , nspawnAgentsMd = Nothing
              , nspawnStore = "/nix/store"
              , nspawnCpuCores = 2
              , nspawnMemoryMiB = 4096
              , nspawnHooks = defaultNspawnHooks { hookUnitPresence = Just (\_ -> pure UnitAbsent) }
              }
        createDirectoryIfMissing True (workspace </> "state")
        createDirectoryIfMissing True taskDirectory
        writePiSession workspace "task-2"
        State.writeLaunchRecord (State.statePath workspace "task-2") (State.LaunchRecord "task-2" "task-2" 1 State.Creating "home-agents-task-2-1" Nothing Nothing)
        State.writeAcceptedRecord (State.acceptedPath workspace "task-2-1")
        stopped <- expectRight (stopVerifiedAt t0 1 emptyResumeState)
        seeded <- transitionResumeState workspace "task-2" (const ((), stopped))
        seeded `shouldBe` Right ()
        writeFile script "#!/bin/sh\ntouch .ready\nexit 0\n"
        callProcess "chmod" ["755", script]
        actions <- nspawnActions config
        helperClaimResume actions runnerTaskId attempt 1 `shouldReturn` Right Claimed
        helperStartResume actions runnerTaskId attempt 1 "resume prompt" [] `shouldReturn` Right "task-2"
        let waitForExit = do
              result <- helperWait actions "task-2"
              case result of
                Right (0, Nothing) -> pure ()
                Left "not_ready" -> threadDelay 100000 >> waitForExit
                _ -> expectationFailure ("unexpected wait result: " <> show result)
        timeout 3000000 waitForExit `shouldReturn` Just ()
        state <- expectRight =<< readResumeState workspace "task-2"
        fmap claimPhase (Map.lookup "resume-1" (resumeClaims state)) `shouldBe` Just Started

    it "serializes destroy behind a claim transition" $
      withSystemTempDirectory "home-agents-nspawn-claim-destroy" $ \directory -> do
        let workspace = directory </> "workspace"
            taskDirectory = workspace </> "task-2"
            script = directory </> "systemd-nspawn"
            attempt = rightOrFail (mkAttemptId "resume-1")
        createDirectoryIfMissing True workspace
        writeFile script "#!/bin/sh\ntrap '' TERM\ntouch .ready\nwhile :; do sleep 1; done\n"
        callProcess "chmod" ["755", script]
        actions <- nspawnActions NspawnConfig
          { nspawnExecutable = script
          , nspawnRootfs = directory </> "rootfs"
          , nspawnWorkspaceRoot = workspace
          , nspawnPiPath = "/sw/bin/fake-pi"
          , nspawnModel = "test/model"
          , nspawnPiSettings = Nothing
          , nspawnAgentsMd = Nothing
          , nspawnStore = "/nix/store"
          , nspawnCpuCores = 2
          , nspawnMemoryMiB = 4096
          , nspawnHooks = defaultNspawnHooks
          }
        helperStart actions runnerTaskId "test-prompt" [] `shouldReturn` Right "task-2"
        waitForFile (taskDirectory </> ".ready")
        helperStop actions "task-2" `shouldReturn` Right ()
        entered <- newEmptyMVar
        release <- newEmptyMVar
        claimDone <- newEmptyMVar
        destroyDone <- newEmptyMVar
        _ <- forkIO $ do
          result <- transitionResumeStateIO workspace "task-2" $ \state -> do
            putMVar entered ()
            takeMVar release
            pure $ case claimResume (attemptIdText attempt) 1 state of
              Left err -> Left (show err)
              Right next -> Right ((), next)
          putMVar claimDone result
        takeMVar entered
        _ <- forkIO (helperDestroy actions "task-2" >>= putMVar destroyDone)
        blocked <- timeout 200000 (takeMVar destroyDone)
        blocked `shouldBe` Nothing
        putMVar release ()
        takeMVar claimDone `shouldReturn` Right ()
        takeMVar destroyDone `shouldReturn` Left "not_ready"
        doesDirectoryExist taskDirectory `shouldReturn` True
        doesFileExist (resumePath workspace "task-2" <> ".lock") `shouldReturn` True

    it "reserves the state directory name" $
      withSystemTempDirectory "home-agents-nspawn-state-name" $ \directory -> do
        let workspace = directory </> "workspace"
            attempt = rightOrFail (mkAttemptId "resume-1")
        createDirectoryIfMissing True workspace
        actions <- nspawnActions NspawnConfig
          { nspawnExecutable = directory </> "systemd-nspawn"
          , nspawnRootfs = directory </> "rootfs"
          , nspawnWorkspaceRoot = workspace
          , nspawnPiPath = "/sw/bin/fake-pi"
          , nspawnModel = "test/model"
          , nspawnPiSettings = Nothing
          , nspawnAgentsMd = Nothing
          , nspawnStore = "/nix/store"
          , nspawnCpuCores = 2
          , nspawnMemoryMiB = 4096
          , nspawnHooks = defaultNspawnHooks
          }
        helperStart actions (rightOrFail (mkTaskId "state")) "test-prompt" [] `shouldReturn` Left "invalid_task_id"
        helperClaimResume actions (rightOrFail (mkTaskId "state")) attempt 1 `shouldReturn` Left "invalid_task_id"
        helperFenceResume actions (rightOrFail (mkTaskId "state")) attempt `shouldReturn` Left "invalid_task_id"
        helperDestroy actions "state" `shouldReturn` Left "not_ready"

    it "cleans residual resume state after launch artifacts are gone" $
      withSystemTempDirectory "home-agents-nspawn-orphan-cleanup" $ \directory -> do
        let workspace = directory </> "workspace"
            taskDirectory = workspace </> "task-2"
        createDirectoryIfMissing True (workspace </> "state")
        createDirectoryIfMissing True taskDirectory
        stopped <- expectRight (stopVerifiedAt t0 1 emptyResumeState)
        seeded <- transitionResumeState workspace "task-2" (const ((), stopped))
        seeded `shouldBe` Right ()
        actions <- nspawnActions NspawnConfig
          { nspawnExecutable = directory </> "systemd-nspawn"
          , nspawnRootfs = directory </> "rootfs"
          , nspawnWorkspaceRoot = workspace
          , nspawnPiPath = "/sw/bin/fake-pi"
          , nspawnModel = "test/model"
          , nspawnPiSettings = Nothing
          , nspawnAgentsMd = Nothing
          , nspawnStore = "/nix/store"
          , nspawnCpuCores = 2
          , nspawnMemoryMiB = 4096
          , nspawnHooks = defaultNspawnHooks
          }
        helperDestroy actions "task-2" `shouldReturn` Right ()
        doesDirectoryExist taskDirectory `shouldReturn` False
        readResumeState workspace "task-2" `shouldReturn` Right emptyResumeState
        doesFileExist (resumePath workspace "task-2" <> ".lock") `shouldReturn` True

  describe "nspawn resume session preflight" $ do
    it "requires exactly one matching retained session" $
      withSystemTempDirectory "home-agents-nspawn-session-preflight" $ \directory -> do
        let workspace = directory </> "workspace"
            attempt = rightOrFail (mkAttemptId "resume-1")
            config = NspawnConfig
              { nspawnExecutable = directory </> "systemd-nspawn"
              , nspawnRootfs = directory </> "rootfs"
              , nspawnWorkspaceRoot = workspace
              , nspawnPiPath = "/bin/fake-pi"
              , nspawnModel = "test/model"
              , nspawnPiSettings = Nothing
              , nspawnAgentsMd = Nothing
              , nspawnStore = "/nix/store"
              , nspawnCpuCores = 2
              , nspawnMemoryMiB = 4096
              , nspawnHooks = defaultNspawnHooks
              }
            seed task = do
              let taskId = rightOrFail (mkTaskId (T.pack task))
                  taskDirectory = workspace </> task
              createDirectoryIfMissing True taskDirectory
              stopped <- expectRight (stopVerifiedAt t0 1 emptyResumeState)
              seeded <- transitionResumeState workspace (taskIdText taskId) (const ((), stopped))
              seeded `shouldBe` Right ()
              pure taskId
        createDirectoryIfMissing True workspace
        actions <- nspawnActions config
        missing <- seed "task-2"
        helperClaimResume actions missing attempt 1 `shouldReturn` Left "session_missing"
        ambiguous <- seed "task-3"
        writePiSession workspace "task-3"
        writeFile (workspace </> "sessions" </> "task-3" </> "other.jsonl") "{\"type\":\"session\",\"id\":\"task-3\",\"cwd\":\"/workspace\"}\n"
        helperClaimResume actions ambiguous attempt 1 `shouldReturn` Left "session_ambiguous"
        invalid <- seed "task-4"
        createDirectoryIfMissing True (workspace </> "sessions" </> "task-4")
        writeFile (workspace </> "sessions" </> "task-4" </> "session.jsonl") "not json\n"
        helperClaimResume actions invalid attempt 1 `shouldReturn` Left "session_invalid"
        mismatched <- seed "task-5"
        createDirectoryIfMissing True (workspace </> "sessions" </> "task-5")
        writeFile (workspace </> "sessions" </> "task-5" </> "session.jsonl") "{\"type\":\"session\",\"id\":\"task-5\",\"cwd\":\"/host\"}\n"
        helperClaimResume actions mismatched attempt 1 `shouldReturn` Left "session_invalid"
        valid <- seed "task-6"
        writePiSession workspace "task-6"
        helperClaimResume actions valid attempt 1 `shouldReturn` Right Claimed

    it "rejects a symlinked session root before recording a claim" $
      withSystemTempDirectory "home-agents-nspawn-session-root-link" $ \directory -> do
        let workspace = directory </> "workspace"
            taskDirectory = workspace </> "task-2"
            target = directory </> "target"
            attempt = rightOrFail (mkAttemptId "resume-1")
        createDirectoryIfMissing True taskDirectory
        createDirectoryIfMissing True (target </> "task-2")
        writeFile (target </> "task-2" </> "session.jsonl") "{\"type\":\"session\",\"id\":\"task-2\",\"cwd\":\"/workspace\"}\n"
        createDirectoryLink target (workspace </> "sessions")
        stopped <- expectRight (stopVerifiedAt t0 1 emptyResumeState)
        seeded <- transitionResumeState workspace "task-2" (const ((), stopped))
        seeded `shouldBe` Right ()
        actions <- nspawnActions NspawnConfig
          { nspawnExecutable = directory </> "systemd-nspawn"
          , nspawnRootfs = directory </> "rootfs"
          , nspawnWorkspaceRoot = workspace
          , nspawnPiPath = "/bin/fake-pi"
          , nspawnModel = "test/model"
          , nspawnPiSettings = Nothing
          , nspawnAgentsMd = Nothing
          , nspawnStore = "/nix/store"
          , nspawnCpuCores = 2
          , nspawnMemoryMiB = 4096
          , nspawnHooks = defaultNspawnHooks
          }
        helperClaimResume actions runnerTaskId attempt 1 `shouldReturn` Left "session_invalid"
        state <- expectRight =<< readResumeState workspace "task-2"
        resumeClaims state `shouldBe` Map.empty

  describe "nspawn resume restart admission" $ do
    it "refuses destroy and replays the durable claim phase" $
      withSystemTempDirectory "home-agents-nspawn-restart-claim" $ \directory -> do
        let workspace = directory </> "workspace"
            attempt = rightOrFail (mkAttemptId "resume-1")
            config = NspawnConfig
              { nspawnExecutable = directory </> "systemd-nspawn"
              , nspawnRootfs = directory </> "rootfs"
              , nspawnWorkspaceRoot = workspace
              , nspawnPiPath = "/sw/bin/fake-pi"
              , nspawnModel = "test/model"
              , nspawnPiSettings = Nothing
              , nspawnAgentsMd = Nothing
              , nspawnStore = "/nix/store"
              , nspawnCpuCores = 2
              , nspawnMemoryMiB = 4096
              , nspawnHooks = defaultNspawnHooks
              }
        createDirectoryIfMissing True workspace
        forM_ [("task-2", Claimed), ("task-3", Started)] $ \(task, phase) -> do
          let taskId = rightOrFail (mkTaskId (T.pack task))
              taskDirectory = workspace </> task
          createDirectoryIfMissing True taskDirectory
          stopped <- expectRight (stopVerifiedAt t0 1 emptyResumeState)
          claimed <- expectRight (claimResume (attemptIdText attempt) 1 stopped)
          let state = if phase == Started then rightOrFail (markStarted (attemptIdText attempt) 2 claimed) else claimed
          seeded <- transitionResumeState workspace (taskIdText taskId) (const ((), state))
          seeded `shouldBe` Right ()
          actions <- nspawnActions config
          containers <- newMVar Map.empty
          handleContainerRequest containers actions (DestroyContainer taskId)
            `shouldReturn` ContainerFailed "destroy_failed"
          doesDirectoryExist taskDirectory `shouldReturn` True
          expected <- pure (if phase == Started then ContainerResumeStarted else ContainerResumeClaimed)
          handleContainerRequest containers actions (ClaimResume taskId attempt 1)
            `shouldReturn` expected

    it "never combines an admitted claim with a destroyed workspace" $
      withSystemTempDirectory "home-agents-nspawn-claim-destroy-race" $ \directory -> do
        let workspace = directory </> "workspace"
            attempt = rightOrFail (mkAttemptId "resume-1")
            config = NspawnConfig
              { nspawnExecutable = directory </> "systemd-nspawn"
              , nspawnRootfs = directory </> "rootfs"
              , nspawnWorkspaceRoot = workspace
              , nspawnPiPath = "/sw/bin/fake-pi"
              , nspawnModel = "test/model"
              , nspawnPiSettings = Nothing
              , nspawnAgentsMd = Nothing
              , nspawnStore = "/nix/store"
              , nspawnCpuCores = 2
              , nspawnMemoryMiB = 4096
              , nspawnHooks = defaultNspawnHooks
              }
        createDirectoryIfMissing True workspace
        forM_ [1 .. 20 :: Int] $ \index -> do
          let task = "task-" <> show index
              taskId = rightOrFail (mkTaskId (T.pack task))
              taskDirectory = workspace </> task
          createDirectoryIfMissing True taskDirectory
          stopped <- expectRight (stopVerifiedAt t0 1 emptyResumeState)
          seeded <- transitionResumeState workspace (taskIdText taskId) (const ((), stopped))
          seeded `shouldBe` Right ()
          writePiSession workspace task
          actions <- nspawnActions config
          claimDone <- newEmptyMVar
          destroyDone <- newEmptyMVar
          _ <- forkIO (helperClaimResume actions taskId attempt 1 >>= putMVar claimDone)
          _ <- forkIO (helperDestroy actions task >>= putMVar destroyDone)
          claim <- takeMVar claimDone
          destroy <- takeMVar destroyDone
          case (claim, destroy) of
            (Right Claimed, Right ()) -> expectationFailure "claim and destroy both succeeded"
            (Left _, Left _) -> expectationFailure "claim and destroy both failed"
            _ -> pure ()
          claimed <- pure (case claim of Right Claimed -> True; _ -> False)
          present <- doesDirectoryExist taskDirectory
          when claimed (present `shouldBe` True)

    it "rejects a claim after destroy wins" $
      withSystemTempDirectory "home-agents-nspawn-destroy-first" $ \directory -> do
        let workspace = directory </> "workspace"
            task = "task-2"
            taskId = rightOrFail (mkTaskId (T.pack task))
            taskDirectory = workspace </> task
            attempt = rightOrFail (mkAttemptId "resume-1")
            config = NspawnConfig
              { nspawnExecutable = directory </> "systemd-nspawn"
              , nspawnRootfs = directory </> "rootfs"
              , nspawnWorkspaceRoot = workspace
              , nspawnPiPath = "/sw/bin/fake-pi"
              , nspawnModel = "test/model"
              , nspawnPiSettings = Nothing
              , nspawnAgentsMd = Nothing
              , nspawnStore = "/nix/store"
              , nspawnCpuCores = 2
              , nspawnMemoryMiB = 4096
              , nspawnHooks = defaultNspawnHooks
              }
        createDirectoryIfMissing True taskDirectory
        stopped <- expectRight (stopVerifiedAt t0 1 emptyResumeState)
        seeded <- transitionResumeState workspace (taskIdText taskId) (const ((), stopped))
        seeded `shouldBe` Right ()
        actions <- nspawnActions config
        containers <- newMVar Map.empty
        handleContainerRequest containers actions (DestroyContainer taskId)
          `shouldReturn` ContainerDestroyed
        doesDirectoryExist taskDirectory `shouldReturn` False
        handleContainerRequest containers actions (ClaimResume taskId attempt 1)
          `shouldReturn` ContainerFailed "workspace_missing"

    it "does not reuse a generation after destroy" $
      withSystemTempDirectory "home-agents-nspawn-generation" $ \directory -> do
        let workspace = directory </> "workspace"
            taskDirectory = workspace </> "task-2"
            script = directory </> "systemd-nspawn"
        createDirectoryIfMissing True workspace
        writeFile script "#!/bin/sh\ntrap '' TERM\ntouch .ready\nwhile :; do sleep 1; done\n"
        callProcess "chmod" ["755", script]
        actions <- nspawnActions NspawnConfig
          { nspawnExecutable = script
          , nspawnRootfs = directory </> "rootfs"
          , nspawnWorkspaceRoot = workspace
          , nspawnPiPath = "/sw/bin/fake-pi"
          , nspawnModel = "test/model"
          , nspawnPiSettings = Nothing
          , nspawnAgentsMd = Nothing
          , nspawnStore = "/nix/store"
          , nspawnCpuCores = 2
          , nspawnMemoryMiB = 4096
          , nspawnHooks = defaultNspawnHooks
          }
        helperStart actions runnerTaskId "test-prompt" [] `shouldReturn` Right "task-2"
        waitForFile (taskDirectory </> ".ready")
        helperStop actions "task-2" `shouldReturn` Right ()
        helperDestroy actions "task-2" `shouldReturn` Right ()
        helperStart actions runnerTaskId "test-prompt" [] `shouldReturn` Right "task-2"
        State.readGenerationRecord (State.globalGenerationPath workspace) `shouldReturn` Right (Just 2)
        helperStop actions "task-2" `shouldReturn` Right ()
        writePiSession workspace "task-2"
        helperClaimResume actions runnerTaskId (rightOrFail (mkAttemptId "stale-1")) 1 `shouldReturn` Left "generation_mismatch"
        helperClaimResume actions runnerTaskId (rightOrFail (mkAttemptId "current-2")) 2 `shouldReturn` Right Claimed

    it "migrates ownership without following symlinks" $
      withSystemTempDirectory "home-agents-nspawn-migrate" $ \directory -> do
        let root = directory </> "workspace"
            outside = directory </> "outside"
            link = root </> "link"
            badRoot = directory </> "bad-root"
        createDirectory root
        createDirectory outside
        writeFile (outside </> "marker") "outside"
        createDirectoryLink outside link
        createSymbolicLink outside badRoot
        uid <- getEffectiveUserID
        gid <- getEffectiveGroupID
        migrateOwnership root uid gid
        status <- getSymbolicLinkStatus link
        isSymbolicLink status `shouldBe` True
        readFile (outside </> "marker") `shouldReturn` "outside"
        rejected <- try (migrateOwnership badRoot uid gid) :: IO (Either SomeException ())
        rejected `shouldSatisfy` isLeft

    it "does not chown outside target when a directory is replaced during migration" $
      withSystemTempDirectory "home-agents-nspawn-migrate-replace" $ \directory -> do
        let root = directory </> "workspace"
            target = root </> "target"
            outside = directory </> "outside"
        createDirectory root
        createDirectory target
        createDirectory outside
        writeFile (outside </> "marker") "outside"
        uid <- getEffectiveUserID
        gid <- getEffectiveGroupID
        groups <- getGroups
        let targetGid = case filter (/= gid) groups of
              group : _ -> group
              [] -> gid
        swapped <- newIORef False
        let hook name = when (name == "target") $ do
              already <- atomicModifyIORef' swapped (\value -> (True, value))
              when (not already) $ do
                removeDirectory target
                createDirectoryLink outside target
        rejected <- try (migrateOwnershipWith (Just hook) root uid targetGid) :: IO (Either SomeException ())
        rejected `shouldSatisfy` isLeft
        status <- getFileStatus (outside </> "marker")
        fileOwner status `shouldBe` uid
        fileGroup status `shouldBe` gid

    it "reuses free UID ranges after the generation counter exceeds the range count" $
      withSystemTempDirectory "home-agents-nspawn-uid-range-wrap" $ \directory -> do
        let workspace = directory </> "workspace"
            taskDirectory = workspace </> "task-2"
            argsFile = directory </> "args"
            script = directory </> "systemd-nspawn"
        createDirectoryIfMissing True (workspace </> "state")
        State.writeGenerationRecord (State.globalGenerationPath workspace) 28664
        writeFile script ("#!/bin/sh\nprintf '%s\\n' \"$@\" > " <> argsFile <> "\ntrap '' TERM\ntouch .ready\nwhile :; do sleep 1; done\n")
        callProcess "chmod" ["755", script]
        actions <- nspawnActions NspawnConfig
          { nspawnExecutable = script
          , nspawnRootfs = directory </> "rootfs"
          , nspawnWorkspaceRoot = workspace
          , nspawnPiPath = "/sw/bin/fake-pi"
          , nspawnModel = "test/model"
          , nspawnPiSettings = Nothing
          , nspawnAgentsMd = Nothing
          , nspawnStore = "/nix/store"
          , nspawnCpuCores = 2
          , nspawnMemoryMiB = 4096
          , nspawnHooks = defaultNspawnHooks
          }
        helperStart actions runnerTaskId "test-prompt" [] `shouldReturn` Right "task-2"
        waitForFile (taskDirectory </> ".ready")
        waitForFile argsFile
        args <- lines <$> readFile argsFile
        args `shouldSatisfy` isInfixOf ["--private-users=589824"]
        State.readGenerationRecord (State.globalGenerationPath workspace) `shouldReturn` Right (Just 28665)
        helperStop actions "task-2" `shouldReturn` Right ()
        helperDestroy actions "task-2" `shouldReturn` Right ()

    it "keeps generation high-water under concurrent starts" $
      withSystemTempDirectory "home-agents-nspawn-generation-race" $ \directory -> do
        let workspace = directory </> "workspace"
            script = directory </> "systemd-nspawn"
        createDirectoryIfMissing True workspace
        writeFile script "#!/bin/sh\nexit 0\n"
        callProcess "chmod" ["755", script]
        actions <- nspawnActions NspawnConfig
          { nspawnExecutable = script
          , nspawnRootfs = directory </> "rootfs"
          , nspawnWorkspaceRoot = workspace
          , nspawnPiPath = "/sw/bin/fake-pi"
          , nspawnModel = "test/model"
          , nspawnPiSettings = Nothing
          , nspawnAgentsMd = Nothing
          , nspawnStore = "/nix/store"
          , nspawnCpuCores = 2
          , nspawnMemoryMiB = 4096
          , nspawnHooks = defaultNspawnHooks
          }
        first <- newEmptyMVar
        second <- newEmptyMVar
        _ <- forkIO (helperStart actions runnerTaskId "test-prompt" [] >>= putMVar first)
        _ <- forkIO (helperStart actions (rightOrFail (mkTaskId "task-3")) "test-prompt" [] >>= putMVar second)
        takeMVar first `shouldReturn` Right "task-2"
        takeMVar second `shouldReturn` Right "task-3"
        State.readGenerationRecord (State.globalGenerationPath workspace) `shouldReturn` Right (Just 2)
        restarted <- nspawnActions NspawnConfig
          { nspawnExecutable = script
          , nspawnRootfs = directory </> "rootfs"
          , nspawnWorkspaceRoot = workspace
          , nspawnPiPath = "/sw/bin/fake-pi"
          , nspawnModel = "test/model"
          , nspawnPiSettings = Nothing
          , nspawnAgentsMd = Nothing
          , nspawnStore = "/nix/store"
          , nspawnCpuCores = 2
          , nspawnMemoryMiB = 4096
          , nspawnHooks = defaultNspawnHooks
          }
        helperStart restarted (rightOrFail (mkTaskId "task-4")) "test-prompt" [] `shouldReturn` Right "task-4"
        State.readGenerationRecord (State.globalGenerationPath workspace) `shouldReturn` Right (Just 3)
        helperDestroy restarted "task-4" `shouldReturn` Right ()
        helperDestroy actions "task-2" `shouldReturn` Right ()
        helperDestroy actions "task-3" `shouldReturn` Right ()

  describe "nspawn resume state failure" $ do
    it "retries stop after a pending-state write failure" $
      withSystemTempDirectory "home-agents-nspawn-stop-retry" $ \directory -> do
        let workspace = directory </> "workspace"
            taskDirectory = workspace </> "task-2"
            script = directory </> "systemd-nspawn"
        createDirectoryIfMissing True workspace
        writeFile script "#!/bin/sh\ntrap '' TERM\ntouch .ready\nwhile :; do sleep 1; done\n"
        callProcess "chmod" ["755", script]
        actions <- nspawnActions NspawnConfig
          { nspawnExecutable = script
          , nspawnRootfs = directory </> "rootfs"
          , nspawnWorkspaceRoot = workspace
          , nspawnPiPath = "/sw/bin/fake-pi"
          , nspawnModel = "test/model"
          , nspawnPiSettings = Nothing
          , nspawnAgentsMd = Nothing
          , nspawnStore = "/nix/store"
          , nspawnCpuCores = 2
          , nspawnMemoryMiB = 4096
          , nspawnHooks = defaultNspawnHooks
          }
        helperStart actions runnerTaskId "test-prompt" [] `shouldReturn` Right "task-2"
        waitForFile (taskDirectory </> ".ready")
        createDirectory (resumePath workspace "task-2" <> ".tmp")
        helperStop actions "task-2" `shouldReturn` Left "stop_preflight_failed"
        removeDirectoryRecursive (resumePath workspace "task-2" <> ".tmp")
        helperStop actions "task-2" `shouldReturn` Right ()
        helperDestroy actions "task-2" `shouldReturn` Right ()

    it "reports a failed state write after stopping the container" $
      withSystemTempDirectory "home-agents-nspawn-state-failure" $ \directory -> do
        let workspace = directory </> "workspace"
            taskDirectory = workspace </> "task-2"
            script = directory </> "systemd-nspawn"
            attempt = rightOrFail (mkAttemptId "resume-1")
            sabotage = createDirectory (resumePath workspace "task-2" <> ".tmp")
            config = NspawnConfig
              { nspawnExecutable = script
              , nspawnRootfs = directory </> "rootfs"
              , nspawnWorkspaceRoot = workspace
              , nspawnPiPath = "/sw/bin/fake-pi"
              , nspawnModel = "test/model"
              , nspawnPiSettings = Nothing
              , nspawnAgentsMd = Nothing
              , nspawnStore = "/nix/store"
              , nspawnCpuCores = 2
              , nspawnMemoryMiB = 4096
              , nspawnHooks = defaultNspawnHooks
                  { hookAfterStop = Just sabotage
                  , hookUnitPresence = Just (\_ -> pure UnitAbsent)
                  }
              }
        createDirectoryIfMissing True workspace
        writeFile script "#!/bin/sh\ntrap '' TERM\ntouch .ready\nwhile :; do sleep 1; done\n"
        callProcess "chmod" ["755", script]
        actions <- nspawnActions config
        helperStart actions runnerTaskId "test-prompt" [] `shouldReturn` Right "task-2"
        waitForFile (taskDirectory </> ".ready")
        helperStop actions "task-2" `shouldReturn` Left "stop_state_failed"
        helperStart actions runnerTaskId "test-prompt" [] `shouldReturn` Left "already_started"
        helperDestroy actions "task-2" `shouldReturn` Left "not_ready"
        createDirectoryIfMissing True (workspace </> "state")
        State.writeLaunchRecord (State.statePath workspace "task-2") (State.LaunchRecord "task-2" "task-2" 1 State.Creating "home-agents-task-2-1" Nothing Nothing)
        State.writeAcceptedRecord (State.acceptedPath workspace "task-2-1")
        restarted <- nspawnActions config
        doesDirectoryExist taskDirectory `shouldReturn` True
        helperClaimResume restarted runnerTaskId attempt 1 `shouldReturn` Left "stop_pending"

  describe "nspawn resume launch failure" $ do
    it "stops and reaps a launched container when Started cannot be recorded" $
      withSystemTempDirectory "home-agents-nspawn-resume-mark" $ \directory -> do
        let workspace = directory </> "workspace"
            taskDirectory = workspace </> "task-2"
            pidFile = directory </> "pids"
            script = directory </> "systemd-nspawn"
            attempt = rightOrFail (mkAttemptId "resume-1")
        createDirectoryIfMissing True workspace
        writeFile script ("#!/bin/sh\necho $$ >> " <> pidFile <> "\ntouch .ready\nwhile :; do sleep 1; done\n")
        callProcess "chmod" ["755", script]
        spawnCount <- newIORef (0 :: Int)
        let waitForPids expected = go (100 :: Int)
              where
                go 0 = do
                  exists <- doesFileExist pidFile
                  pids <- if exists then lines <$> readFile pidFile else pure []
                  ioError (userError ("timeout waiting for " <> show expected <> " launch pid records: " <> show pids))
                go remaining = do
                  exists <- doesFileExist pidFile
                  if not exists
                    then threadDelay 50000 >> go (remaining - 1)
                    else do
                      pids <- lines <$> readFile pidFile
                      if length pids >= expected
                        then pure ()
                        else threadDelay 50000 >> go (remaining - 1)
            recordSpawn _ = do
              n <- atomicModifyIORef' spawnCount (\value -> (value + 1, value + 1))
              waitForPids n
            config = NspawnConfig
              { nspawnExecutable = script
              , nspawnRootfs = directory </> "rootfs"
              , nspawnWorkspaceRoot = workspace
              , nspawnPiPath = "/sw/bin/fake-pi"
              , nspawnModel = "test/model"
              , nspawnPiSettings = Nothing
              , nspawnAgentsMd = Nothing
              , nspawnStore = "/nix/store"
              , nspawnCpuCores = 2
              , nspawnMemoryMiB = 4096
              , nspawnHooks = defaultNspawnHooks { hookAfterSpawn = Just recordSpawn }
              }
        actions <- nspawnActions config
        initial <- try (helperStart actions runnerTaskId "test-prompt" []) :: IO (Either SomeException (Either String String))
        case initial of
          Left err -> expectationFailure ("initial launch threw: " <> show err)
          Right (Left code) -> expectationFailure ("initial launch returned: " <> code)
          Right (Right value) -> value `shouldBe` "task-2"
        waitForFile (taskDirectory </> ".ready")
        stopped <- try (helperStop actions "task-2") :: IO (Either SomeException (Either String ()))
        case stopped of
          Left err -> expectationFailure ("initial stop threw: " <> show err)
          Right (Left code) -> expectationFailure ("initial stop returned: " <> code)
          Right (Right ()) -> pure ()
        writePiSession workspace "task-2"
        helperClaimResume actions runnerTaskId attempt 1 `shouldReturn` Right Claimed
        createDirectory (resumePath workspace "task-2" <> ".tmp")
        resumed <- try (helperStartResume actions runnerTaskId attempt 1 "test-prompt" []) :: IO (Either SomeException (Either String String))
        case resumed of
          Left err -> expectationFailure ("resume launch threw: " <> show err)
          Right (Right value) -> expectationFailure ("resume launch unexpectedly succeeded: " <> value)
          Right (Left code) -> code `shouldBe` "claim_failed"
        pids <- lines <$> readFile pidFile
        case pids of
          [firstPid, resumedPid] -> do
            case (reads firstPid, reads resumedPid) of
              ([(first, "")], [(secondPid, "")]) -> do
                processAlive first `shouldReturn` False
                processAlive secondPid `shouldReturn` False
              _ -> expectationFailure ("invalid recorded pids: " <> show pids)
          _ -> expectationFailure ("expected two launch pids: " <> show pids)
        doesFileExist (launchMarkerPath workspace "task-2") `shouldReturn` True
        restarted <- nspawnActions config
        helperStartResume restarted runnerTaskId attempt 1 "test-prompt" [] `shouldReturn` Left "launch_unknown"
        pidsAfterRestart <- lines <$> readFile pidFile
        length pidsAfterRestart `shouldBe` 2

  describe "nspawn resume unreadable state" $ do
    it "fails closed when resume state is unreadable after restart" $
      withSystemTempDirectory "home-agents-nspawn-unreadable" $ \directory -> do
        let workspace = directory </> "workspace"
            taskDirectory = workspace </> "task-2"
            attempt = rightOrFail (mkAttemptId "resume-1")
            config = NspawnConfig
              { nspawnExecutable = directory </> "systemd-nspawn"
              , nspawnRootfs = directory </> "rootfs"
              , nspawnWorkspaceRoot = workspace
              , nspawnPiPath = "/sw/bin/fake-pi"
              , nspawnModel = "test/model"
              , nspawnPiSettings = Nothing
              , nspawnAgentsMd = Nothing
              , nspawnStore = "/nix/store"
              , nspawnCpuCores = 2
              , nspawnMemoryMiB = 4096
              , nspawnHooks = defaultNspawnHooks { hookUnitPresence = Just (\_ -> pure UnitAbsent) }
              }
        createDirectoryIfMissing True (workspace </> "state")
        createDirectoryIfMissing True taskDirectory
        createDirectory (resumePath workspace "task-2")
        State.writeLaunchRecord (State.statePath workspace "task-2") (State.LaunchRecord "task-2" "task-2" 1 State.Creating "home-agents-task-2-1" Nothing Nothing)
        State.writeAcceptedRecord (State.acceptedPath workspace "task-2-1")
        actions <- nspawnActions config
        doesDirectoryExist taskDirectory `shouldReturn` True
        helperResumeStatus actions runnerTaskId `shouldReturn` Left "resume_state_unreadable"
        helperClaimResume actions runnerTaskId attempt 1 `shouldReturn` Left "resume_state_unreadable"

  describe "nspawn resume recovery" $ do
    it "preserves a pending stop and refuses resume after restart" $
      withSystemTempDirectory "home-agents-nspawn-pending-recovery" $ \directory -> do
        let workspace = directory </> "workspace"
            taskDirectory = workspace </> "task-2"
            attempt = rightOrFail (mkAttemptId "resume-1")
            config = NspawnConfig
              { nspawnExecutable = directory </> "systemd-nspawn"
              , nspawnRootfs = directory </> "rootfs"
              , nspawnWorkspaceRoot = workspace
              , nspawnPiPath = "/sw/bin/fake-pi"
              , nspawnModel = "test/model"
              , nspawnPiSettings = Nothing
              , nspawnAgentsMd = Nothing
              , nspawnStore = "/nix/store"
              , nspawnCpuCores = 2
              , nspawnMemoryMiB = 4096
              , nspawnHooks = defaultNspawnHooks { hookUnitPresence = Just (\_ -> pure UnitAbsent) }
              }
        createDirectoryIfMissing True (workspace </> "state")
        createDirectoryIfMissing True taskDirectory
        State.writeLaunchRecord (State.statePath workspace "task-2") (State.LaunchRecord "task-2" "task-2" 1 State.Creating "home-agents-task-2-1" Nothing Nothing)
        State.writeAcceptedRecord (State.acceptedPath workspace "task-2-1")
        pendingState <- expectRight (beginStop 1 emptyResumeState)
        seeded <- transitionResumeState workspace "task-2" (const ((), pendingState))
        seeded `shouldBe` Right ()
        actions <- nspawnActions config
        doesDirectoryExist taskDirectory `shouldReturn` True
        helperClaimResume actions runnerTaskId attempt 1 `shouldReturn` Left "stop_pending"

    it "cleans a retained stopped workspace after restart when the unit is absent" $
      withSystemTempDirectory "home-agents-nspawn-retained-destroy" $ \directory -> do
        let workspace = directory </> "workspace"
            taskDirectory = workspace </> "task-2"
            config = NspawnConfig
              { nspawnExecutable = directory </> "systemd-nspawn"
              , nspawnRootfs = directory </> "rootfs"
              , nspawnWorkspaceRoot = workspace
              , nspawnPiPath = "/sw/bin/fake-pi"
              , nspawnModel = "test/model"
              , nspawnPiSettings = Nothing
              , nspawnAgentsMd = Nothing
              , nspawnStore = "/nix/store"
              , nspawnCpuCores = 2
              , nspawnMemoryMiB = 4096
              , nspawnHooks = defaultNspawnHooks { hookUnitPresence = Just (\_ -> pure UnitAbsent) }
              }
        createDirectoryIfMissing True (workspace </> "state")
        createDirectoryIfMissing True taskDirectory
        State.writeLaunchRecord (State.statePath workspace "task-2") (State.LaunchRecord "task-2" "task-2" 1 State.Creating "home-agents-task-2-1" Nothing Nothing)
        State.writeAcceptedRecord (State.acceptedPath workspace "task-2-1")
        stopped <- expectRight (stopVerifiedAt t0 1 emptyResumeState)
        seeded <- transitionResumeState workspace "task-2" (const ((), stopped))
        seeded `shouldBe` Right ()
        actions <- nspawnActions config
        helperDestroy actions "task-2" `shouldReturn` Right ()
        doesDirectoryExist taskDirectory `shouldReturn` False
        readResumeState workspace "task-2" `shouldReturn` Right emptyResumeState

    it "preserves stopped and claimed workspaces across helper restarts" $
      withSystemTempDirectory "home-agents-nspawn-recovery" $ \directory -> do
        let workspace = directory </> "workspace"
            taskDirectory = workspace </> "task-2"
            recordPath = State.statePath workspace "task-2"
            accepted = State.acceptedPath workspace "task-2-1"
            attempt = rightOrFail (mkAttemptId "resume-1")
            otherAttempt = rightOrFail (mkAttemptId "resume-2")
            config = NspawnConfig
              { nspawnExecutable = directory </> "systemd-nspawn"
              , nspawnRootfs = directory </> "rootfs"
              , nspawnWorkspaceRoot = workspace
              , nspawnPiPath = "/sw/bin/fake-pi"
              , nspawnModel = "test/model"
              , nspawnPiSettings = Nothing
              , nspawnAgentsMd = Nothing
              , nspawnStore = "/nix/store"
              , nspawnCpuCores = 2
              , nspawnMemoryMiB = 4096
              , nspawnHooks = defaultNspawnHooks { hookUnitPresence = Just (\_ -> pure UnitAbsent) }
              }
        createDirectoryIfMissing True (workspace </> "state")
        createDirectoryIfMissing True taskDirectory
        writePiSession workspace "task-2"
        State.writeLaunchRecord recordPath (State.LaunchRecord "task-2" "task-2" 1 State.Creating "home-agents-task-2-1" Nothing Nothing)
        State.writeAcceptedRecord accepted
        stopped <- expectRight (stopVerifiedAt t0 1 emptyResumeState)
        seeded <- transitionResumeState workspace "task-2" (const ((), stopped))
        seeded `shouldBe` Right ()
        actions <- nspawnActions config
        doesDirectoryExist taskDirectory `shouldReturn` True
        helperStart actions runnerTaskId "test-prompt" [] `shouldReturn` Left "not_ready"
        helperClaimResume actions runnerTaskId attempt 1 `shouldReturn` Right Claimed
        restarted <- nspawnActions config
        doesDirectoryExist taskDirectory `shouldReturn` True
        helperClaimResume restarted runnerTaskId otherAttempt 1 `shouldReturn` Left "already_claimed"

  describe "nspawn start reservation" $ do
    it "starts a task at most once under concurrent starts" $
      withSystemTempDirectory "home-agents-nspawn" $ \directory -> do
        let workspace = directory </> "workspace"
            counter = directory </> "count"
            script = directory </> "systemd-nspawn"
        createDirectoryIfMissing True workspace
        writeFile script ("#!/bin/sh\necho started >> " <> counter <> "\nexit 0\n")
        callProcess "chmod" ["755", script]
        actions <- nspawnActions NspawnConfig
          { nspawnExecutable = script
          , nspawnRootfs = directory </> "rootfs"
          , nspawnWorkspaceRoot = workspace
          , nspawnPiPath = "/sw/bin/fake-pi"
          , nspawnModel = "test/model"
          , nspawnPiSettings = Nothing
          , nspawnAgentsMd = Nothing
          , nspawnStore = "/nix/store"
          , nspawnCpuCores = 2
          , nspawnMemoryMiB = 4096
          , nspawnHooks = defaultNspawnHooks
          }
        first <- newEmptyMVar
        second <- newEmptyMVar
        _ <- forkIO (helperStart actions runnerTaskId "test-prompt" [] >>= putMVar first)
        _ <- forkIO (helperStart actions runnerTaskId "test-prompt" [] >>= putMVar second)
        a <- takeMVar first
        b <- takeMVar second
        [a, b] `shouldSatisfy` \results -> length (filter isRight results) == 1
        waitForFile counter
        length . lines <$> readFile counter `shouldReturn` 1
        helperDestroy actions "task-2" `shouldReturn` Right ()

  describe "nspawn start cancellation" $ do
    it "releases a reservation cancelled before spawn" $
      withSystemTempDirectory "home-agents-nspawn" $ \directory -> do
        let workspace = directory </> "workspace"
            script = directory </> "systemd-nspawn"
        createDirectoryIfMissing True workspace
        writeFile script "#!/bin/sh\nexit 0\n"
        callProcess "chmod" ["755", script]
        entered <- newEmptyMVar
        done <- newEmptyMVar
        calls <- newIORef (0 :: Int)
        let hook = do
              n <- atomicModifyIORef' calls (\value -> (value + 1, value + 1))
              if n == 1 then putMVar entered () >> threadDelay 10000000 else pure ()
        actions <- nspawnActions NspawnConfig
          { nspawnExecutable = script
          , nspawnRootfs = directory </> "rootfs"
          , nspawnWorkspaceRoot = workspace
          , nspawnPiPath = "/sw/bin/fake-pi"
          , nspawnModel = "test/model"
          , nspawnPiSettings = Nothing
          , nspawnAgentsMd = Nothing
          , nspawnStore = "/nix/store"
          , nspawnCpuCores = 2
          , nspawnMemoryMiB = 4096
          , nspawnHooks = defaultNspawnHooks
            { hookBeforeSpawn = Just hook
            }
          }
        worker <- forkFinally (helperStart actions runnerTaskId "test-prompt" []) (putMVar done)
        takeMVar entered
        killThread worker
        outcome <- takeMVar done
        outcome `shouldSatisfy` isLeft
        helperStart actions runnerTaskId "test-prompt" [] `shouldReturn` Right "task-2"
        helperDestroy actions "task-2" `shouldReturn` Right ()

  describe "nspawn production reaping" $ do
    it "reaps the child with the default terminator" $
      withSystemTempDirectory "home-agents-nspawn" $ \directory -> do
        let workspace = directory </> "workspace"
            taskDirectory = workspace </> "task-2"
            pidFile = directory </> "pid"
            script = directory </> "systemd-nspawn"
        createDirectoryIfMissing True workspace
        writeFile script ("#!/bin/sh\necho $$ > " <> pidFile <> "\ntrap '' TERM\ntouch .ready\nwhile :; do sleep 1; done\n")
        callProcess "chmod" ["755", script]
        entered <- newEmptyMVar
        release <- newEmptyMVar
        done <- newEmptyMVar
        hooks <- newIORef (0 :: Int)
        let hook _handle = do
              n <- atomicModifyIORef' hooks (\value -> (value + 1, value + 1))
              if n == 1 then putMVar entered () >> takeMVar release else pure ()
        actions <- nspawnActions NspawnConfig
          { nspawnExecutable = script
          , nspawnRootfs = directory </> "rootfs"
          , nspawnWorkspaceRoot = workspace
          , nspawnPiPath = "/sw/bin/fake-pi"
          , nspawnModel = "test/model"
          , nspawnPiSettings = Nothing
          , nspawnAgentsMd = Nothing
          , nspawnStore = "/nix/store"
          , nspawnCpuCores = 2
          , nspawnMemoryMiB = 4096
          , nspawnHooks = defaultNspawnHooks
            { hookAfterSpawn = Just hook
            }
          }
        worker <- forkFinally (helperStart actions runnerTaskId "test-prompt" []) (putMVar done)
        takeMVar entered
        waitForFile (taskDirectory </> ".ready")
        throwTo worker ThreadKilled
        outcome <- takeMVar done
        case outcome of
          Left err | Just ThreadKilled <- fromException err -> pure ()
          Left err -> expectationFailure ("unexpected exception " <> show err)
          Right _ -> expectationFailure "start unexpectedly succeeded"
        pid <- read <$> readFile pidFile
        processAlive pid `shouldReturn` False
        helperStart actions runnerTaskId "test-prompt" [] `shouldReturn` Right "task-2"
        helperDestroy actions "task-2" `shouldReturn` Right ()

    it "kills a child when the leader exited before stop" $
      withSystemTempDirectory "home-agents-nspawn-orphan-group" $ \directory -> do
        let workspace = directory </> "workspace"
            taskDirectory = workspace </> "task-2"
            childFile = directory </> "child.pid"
            script = directory </> "systemd-nspawn"
        createDirectoryIfMissing True workspace
        writeFile script ("#!/bin/sh\n( trap '' TERM; while :; do sleep 1; done ) &\necho $! > " <> childFile <> "\ntouch .ready\nexit 0\n")
        callProcess "chmod" ["755", script]
        actions <- nspawnActions NspawnConfig
          { nspawnExecutable = script
          , nspawnRootfs = directory </> "rootfs"
          , nspawnWorkspaceRoot = workspace
          , nspawnPiPath = "/sw/bin/fake-pi"
          , nspawnModel = "test/model"
          , nspawnPiSettings = Nothing
          , nspawnAgentsMd = Nothing
          , nspawnStore = "/nix/store"
          , nspawnCpuCores = 2
          , nspawnMemoryMiB = 4096
          , nspawnHooks = defaultNspawnHooks
          }
        helperStart actions runnerTaskId "test-prompt" [] `shouldReturn` Right "task-2"
        waitForFile (taskDirectory </> ".ready")
        waitForFile childFile
        childPid <- read <$> readFile childFile
        let waitForExit = do
              result <- helperWait actions "task-2"
              case result of
                Right (0, Nothing) -> pure ()
                Left "not_ready" -> threadDelay 100000 >> waitForExit
                _ -> expectationFailure ("unexpected wait result: " <> show result)
        exited <- timeout 3000000 waitForExit
        exited `shouldBe` Just ()
        processAlive childPid `shouldReturn` True
        helperStop actions "task-2" `shouldReturn` Right ()
        processAlive childPid `shouldReturn` False
        helperDestroy actions "task-2" `shouldReturn` Right ()

  describe "nspawn post-spawn cancellation" $ do
    it "reaps the child and releases the reservation" $
      withSystemTempDirectory "home-agents-nspawn" $ \directory -> do
        let workspace = directory </> "workspace"
            taskDirectory = workspace </> "task-2"
            pidFile = directory </> "pid"
            script = directory </> "systemd-nspawn"
        createDirectoryIfMissing True workspace
        writeFile script ("#!/bin/sh\necho $$ > " <> pidFile <> "\ntrap '' TERM\ntouch .ready\nwhile :; do sleep 1; done\n")
        callProcess "chmod" ["755", script]
        entered <- newEmptyMVar
        cancellationRelease <- newEmptyMVar
        done <- newEmptyMVar
        calls <- newIORef (0 :: Int)
        reapAllowed <- newIORef False
        terminateCalls <- newIORef (0 :: Int)
        terminateEntered <- newEmptyMVar
        terminateRelease <- newEmptyMVar
        blockNext <- newIORef False
        let hook _handle = do
              n <- atomicModifyIORef' calls (\value -> (value + 1, value + 1))
              if n == 1
                then putMVar entered () >> takeMVar cancellationRelease
                else pure ()
        actions <- nspawnActions NspawnConfig
          { nspawnExecutable = script
          , nspawnRootfs = directory </> "rootfs"
          , nspawnWorkspaceRoot = workspace
          , nspawnPiPath = "/sw/bin/fake-pi"
          , nspawnModel = "test/model"
          , nspawnPiSettings = Nothing
          , nspawnAgentsMd = Nothing
          , nspawnStore = "/nix/store"
          , nspawnCpuCores = 2
          , nspawnMemoryMiB = 4096
          , nspawnHooks = defaultNspawnHooks
            { hookAfterSpawn = Just hook
            , hookTerminate = Just $ \handle -> do
              modifyIORef' terminateCalls (+ 1)
              allowed <- readIORef reapAllowed
              if not allowed
                then pure False
                else do
                  shouldBlock <- atomicModifyIORef' blockNext (\value -> (False, value))
                  if shouldBlock
                    then putMVar terminateEntered () >> takeMVar terminateRelease
                    else pure ()
                  pid <- getPid handle
                  case pid of
                    Just value -> signalProcess sigKILL (negate value)
                    Nothing -> pure ()
                  _ <- waitForProcess handle
                  pure True
            }
          }
        worker <- forkFinally (helperStart actions runnerTaskId "test-prompt" []) (putMVar done)
        takeMVar entered
        waitForFile (taskDirectory </> ".ready")
        throwTo worker ThreadKilled
        outcome <- takeMVar done
        case outcome of
          Left err | Just ThreadKilled <- fromException err -> pure ()
          Left err -> expectationFailure ("unexpected exception " <> show err)
          Right _ -> expectationFailure "start unexpectedly succeeded"
        waitForFile pidFile
        pendingResult <- helperStart actions runnerTaskId "test-prompt" []
        pendingResult `shouldBe` Left "cleanup_pending"
        writeIORef reapAllowed True
        writeIORef blockNext True
        retryDone <- newEmptyMVar
        retryThread <- forkFinally (helperStart actions runnerTaskId "test-prompt" []) (putMVar retryDone)
        (do
           enteredResult <- timeout 2000000 (takeMVar terminateEntered)
           enteredResult `shouldSatisfy` isJust
           callsBefore <- readIORef terminateCalls
           secondStart <- timeout 2000000 (helperStart actions runnerTaskId "test-prompt" [])
           secondStart `shouldBe` Just (Left "already_started")
           readIORef terminateCalls `shouldReturn` callsBefore
           void (tryPutMVar terminateRelease ())
           retryResult <- timeout 2000000 (readMVar retryDone)
           case retryResult of
             Nothing -> expectationFailure "retry did not finish"
             Just (Left err) -> expectationFailure ("retry failed with " <> show err)
             Just (Right value) -> value `shouldBe` Right "task-2"
           readIORef terminateCalls `shouldReturn` 3
          )
          `finally` do
            void (tryPutMVar terminateRelease ())
            joined <- timeout 2000000 (readMVar retryDone)
            case joined of
              Just _ -> pure ()
              Nothing -> killThread retryThread >> void (timeout 2000000 (readMVar retryDone))
            helperDestroy actions "task-2" `catch` \(_ :: SomeException) -> pure (Left "destroy_failed")

  describe "container helper trace replay" $ do
    it "replays the start-stop-wait-destroy contract" $ do
      trace <- lines <$> readFile "../specs/ContainerHelper.trace"
      containers <- newMVar Map.empty
      let actions =
            HelperActions
              { helperStart = \_ _ _ -> pure (Right "container-1")
              , helperWait = \_ -> pure (Right (143, Just 15))
              , helperStop = \_ -> pure (Right ())
              , helperDestroy = \_ -> pure (Right ())
              , helperClaimResume = \_ _ _ -> pure (Left "not_stopped")
              , helperStartResume = \_ _ _ _ _ -> pure (Left "not_ready")
              , helperResumeStatus = \_ -> pure (Right Nothing)
              , helperClaimGate = testClaimGate
              , helperClaimStatus = \_ _ -> pure (Right Nothing)
              , helperFenceResume = \_ _ -> pure (Right Nothing)
              }
          step action = case action of
            "start" -> handleContainerRequest containers actions (StartContainer sampleTaskId "test-prompt" [])
            "stop" -> handleContainerRequest containers actions (StopContainer sampleTaskId)
            "wait" -> handleContainerRequest containers actions (WaitContainer sampleTaskId)
            "destroy" -> handleContainerRequest containers actions (DestroyContainer sampleTaskId)
            _ -> pure (ContainerFailed "unknown_trace_action")
      responses :: [ContainerResponse] <- mapM step trace
      responses `shouldBe`
        [ ContainerStarted "container-1"
        , ContainerStopped
        , ContainerExited 143 (Just 15)
        , ContainerDestroyed
        ]

  describe "container helper UID parsing" $ do
    it "accepts only bounded unsigned decimal UIDs" $ do
      parseId "0" `shouldBe` Right 0
      parseId "1000" `shouldBe` Right 1000
      parseId "-1" `shouldSatisfy` isLeft
      parseId "" `shouldSatisfy` isLeft
      parseId "12x" `shouldSatisfy` isLeft
      parseId "4294967294" `shouldBe` Right 4294967294
      parseId "4294967295" `shouldSatisfy` isLeft
      parseId "4294967296" `shouldSatisfy` isLeft
    it "accepts only absolute non-empty paths" $ do
      parsePath "/var/lib/home-agents" `shouldBe` Right "/var/lib/home-agents"
      parsePath "relative/path" `shouldSatisfy` isLeft
      parsePath "" `shouldSatisfy` isLeft
      parsePath "/var/lib/../etc" `shouldSatisfy` isLeft
      parseHelperModel "" `shouldSatisfy` isLeft
      parseHelperModel "test/model" `shouldBe` Right "test/model"
    it "parses only bounded timeout values" $ do
      parseTimeout "1" `shouldBe` Right 1
      parseTimeout (show maxTimeoutSeconds) `shouldBe` Right maxTimeoutSeconds
      parseTimeout "0" `shouldSatisfy` isLeft
      parseTimeout (show (maxTimeoutSeconds + 1)) `shouldSatisfy` isLeft
      parseTimeout "" `shouldSatisfy` isLeft
      parseTimeout "18446744073709551617" `shouldSatisfy` isLeft

  describe "nspawn session retention safety" $ do
    it "rejects a pre-existing session directory without modifying it" $
      withSystemTempDirectory "home-agents-nspawn-session" $ \directory -> do
        let workspace = directory </> "workspace"
            taskDirectory = workspace </> "task-2"
            sessionTaskDirectory = workspace </> "sessions" </> "task-2"
            script = directory </> "systemd-nspawn"
        createDirectoryIfMissing True sessionTaskDirectory
        writeFile (sessionTaskDirectory </> "existing") "keep"
        setFileMode sessionTaskDirectory 0o755
        writeFile script "#!/bin/sh\nexit 0\n"
        callProcess "chmod" ["755", script]
        actions <- nspawnActions NspawnConfig
          { nspawnExecutable = script
          , nspawnRootfs = directory </> "rootfs"
          , nspawnWorkspaceRoot = workspace
          , nspawnPiPath = "/bin/fake-pi"
          , nspawnModel = "test/model"
          , nspawnPiSettings = Nothing
          , nspawnAgentsMd = Nothing
          , nspawnStore = "/nix/store"
          , nspawnCpuCores = 2
          , nspawnMemoryMiB = 4096
          , nspawnHooks = defaultNspawnHooks
          }
        helperStart actions runnerTaskId "test-prompt" [] `shouldReturn` Left "workspace_create_failed"
        doesDirectoryExist taskDirectory `shouldReturn` False
        doesFileExist (sessionTaskDirectory </> "existing") `shouldReturn` True
        status <- getFileStatus sessionTaskDirectory
        fileMode status .&. 0o777 `shouldBe` 0o755

    it "rejects a symlinked session directory without modifying its target" $
      withSystemTempDirectory "home-agents-nspawn-session-link" $ \directory -> do
        let workspace = directory </> "workspace"
            taskDirectory = workspace </> "task-2"
            sessionRoot = workspace </> "sessions"
            target = directory </> "target"
            script = directory </> "systemd-nspawn"
        createDirectoryIfMissing True sessionRoot
        createDirectory target
        setFileMode target 0o755
        createDirectoryLink target (sessionRoot </> "task-2")
        writeFile script "#!/bin/sh\nexit 0\n"
        callProcess "chmod" ["755", script]
        actions <- nspawnActions NspawnConfig
          { nspawnExecutable = script
          , nspawnRootfs = directory </> "rootfs"
          , nspawnWorkspaceRoot = workspace
          , nspawnPiPath = "/bin/fake-pi"
          , nspawnModel = "test/model"
          , nspawnPiSettings = Nothing
          , nspawnAgentsMd = Nothing
          , nspawnStore = "/nix/store"
          , nspawnCpuCores = 2
          , nspawnMemoryMiB = 4096
          , nspawnHooks = defaultNspawnHooks
          }
        helperStart actions runnerTaskId "test-prompt" [] `shouldReturn` Left "workspace_create_failed"
        doesDirectoryExist taskDirectory `shouldReturn` False
        status <- getFileStatus target
        fileMode status .&. 0o777 `shouldBe` 0o755

  describe "nspawn session cleanup safety" $ do
    it "removes a retained session when the workspace is already absent" $
      withSystemTempDirectory "home-agents-nspawn-session-cleanup" $ \directory -> do
        let workspace = directory </> "workspace"
            sessionRoot = workspace </> "sessions"
            sessionTaskDirectory = sessionRoot </> "task-2"
            script = directory </> "systemd-nspawn"
        createDirectoryIfMissing True sessionTaskDirectory
        setFileMode sessionRoot 0o700
        setFileMode sessionTaskDirectory 0o700
        stopped <- expectRight (stopVerifiedAt t0 1 emptyResumeState)
        seeded <- transitionResumeState workspace "task-2" (const ((), stopped))
        seeded `shouldBe` Right ()
        writeFile script "#!/bin/sh\nexit 0\n"
        callProcess "chmod" ["755", script]
        actions <- nspawnActions NspawnConfig
          { nspawnExecutable = script
          , nspawnRootfs = directory </> "rootfs"
          , nspawnWorkspaceRoot = workspace
          , nspawnPiPath = "/bin/fake-pi"
          , nspawnModel = "test/model"
          , nspawnPiSettings = Nothing
          , nspawnAgentsMd = Nothing
          , nspawnStore = "/nix/store"
          , nspawnCpuCores = 2
          , nspawnMemoryMiB = 4096
          , nspawnHooks = defaultNspawnHooks
          }
        helperDestroy actions "task-2" `shouldReturn` Right ()
        doesDirectoryExist sessionTaskDirectory `shouldReturn` False

    it "rejects a symlinked session root during cleanup" $
      withSystemTempDirectory "home-agents-nspawn-session-link-cleanup" $ \directory -> do
        let workspace = directory </> "workspace"
            sessionRoot = workspace </> "sessions"
            target = directory </> "target"
            script = directory </> "systemd-nspawn"
        createDirectoryIfMissing True workspace
        createDirectoryIfMissing True (target </> "task-2")
        writeFile (target </> "task-2" </> "keep") "keep"
        setFileMode target 0o755
        createDirectoryLink target sessionRoot
        stopped <- expectRight (stopVerifiedAt t0 1 emptyResumeState)
        seeded <- transitionResumeState workspace "task-2" (const ((), stopped))
        seeded `shouldBe` Right ()
        writeFile script "#!/bin/sh\nexit 0\n"
        callProcess "chmod" ["755", script]
        actions <- nspawnActions NspawnConfig
          { nspawnExecutable = script
          , nspawnRootfs = directory </> "rootfs"
          , nspawnWorkspaceRoot = workspace
          , nspawnPiPath = "/bin/fake-pi"
          , nspawnModel = "test/model"
          , nspawnPiSettings = Nothing
          , nspawnAgentsMd = Nothing
          , nspawnStore = "/nix/store"
          , nspawnCpuCores = 2
          , nspawnMemoryMiB = 4096
          , nspawnHooks = defaultNspawnHooks
          }
        helperDestroy actions "task-2" `shouldReturn` Left "destroy_failed"
        doesFileExist (target </> "task-2" </> "keep") `shouldReturn` True

    it "retains recovery cleanup eligibility when session removal fails" $
      withSystemTempDirectory "home-agents-nspawn-recovery-cleanup" $ \directory -> do
        let workspace = directory </> "workspace"
            sessionRoot = workspace </> "sessions"
            sessionTaskDirectory = sessionRoot </> "task-2"
            taskDirectory = workspace </> "task-2"
            recordPath = State.statePath workspace "task-2"
            accepted = State.acceptedPath workspace "task-2-1"
            config = NspawnConfig
              { nspawnExecutable = directory </> "systemd-nspawn"
              , nspawnRootfs = directory </> "rootfs"
              , nspawnWorkspaceRoot = workspace
              , nspawnPiPath = "/bin/fake-pi"
              , nspawnModel = "test/model"
              , nspawnPiSettings = Nothing
              , nspawnAgentsMd = Nothing
              , nspawnStore = "/nix/store"
              , nspawnCpuCores = 2
              , nspawnMemoryMiB = 4096
              , nspawnHooks = defaultNspawnHooks { hookUnitPresence = Just (\_ -> pure UnitAbsent) }
              }
        createDirectoryIfMissing True (workspace </> "state")
        createDirectoryIfMissing True taskDirectory
        createDirectoryIfMissing True sessionTaskDirectory
        setFileMode sessionRoot 0o777
        State.writeLaunchRecord recordPath (State.LaunchRecord "task-2" "task-2" 1 State.Creating "home-agents-task-2-1" Nothing Nothing)
        State.writeAcceptedRecord accepted
        actions <- nspawnActions config
        doesFileExist recordPath `shouldReturn` True
        doesDirectoryExist sessionTaskDirectory `shouldReturn` True
        setFileMode sessionRoot 0o700
        helperDestroy actions "task-2" `shouldReturn` Right ()
        doesDirectoryExist sessionTaskDirectory `shouldReturn` False
        doesFileExist recordPath `shouldReturn` False

    it "retains launch records when spawn cleanup fails" $
      withSystemTempDirectory "home-agents-nspawn-spawn-cleanup" $ \directory -> do
        let workspace = directory </> "workspace"
            sessionRoot = workspace </> "sessions"
            sessionTaskDirectory = sessionRoot </> "task-2"
            recordPath = State.statePath workspace "task-2"
            config = NspawnConfig
              { nspawnExecutable = directory </> "systemd-nspawn"
              , nspawnRootfs = directory </> "rootfs"
              , nspawnWorkspaceRoot = workspace
              , nspawnPiPath = "/bin/fake-pi"
              , nspawnModel = "test/model"
              , nspawnPiSettings = Nothing
              , nspawnAgentsMd = Nothing
              , nspawnStore = "/nix/store"
              , nspawnCpuCores = 2
              , nspawnMemoryMiB = 4096
              , nspawnHooks = defaultNspawnHooks
                  { hookSystemd = True
                  , hookBeforeSpawn = Just (setFileMode sessionRoot 0o777)
                  , hookStartUnit = Just (\_ -> pure (Left "start failed"))
                  , hookUnitPresence = Just (\_ -> pure UnitAbsent)
                  }
              }
        createDirectoryIfMissing True workspace
        actions <- nspawnActions config
        helperStart actions runnerTaskId "test-prompt" [] `shouldReturn` Left "start failed"
        doesFileExist recordPath `shouldReturn` True
        doesDirectoryExist sessionTaskDirectory `shouldReturn` True
        setFileMode sessionRoot 0o700
        helperDestroy actions "task-2" `shouldReturn` Right ()
        doesDirectoryExist sessionTaskDirectory `shouldReturn` False
        doesFileExist recordPath `shouldReturn` False

    it "preserves a legacy launch record whose task id is now reserved" $
      withSystemTempDirectory "home-agents-nspawn-session-legacy" $ \directory -> do
        let workspace = directory </> "workspace"
            recordPath = State.statePath workspace "sessions"
            accepted = State.acceptedPath workspace "sessions-1"
            sessionFile = workspace </> "sessions" </> "task-2" </> "session.jsonl"
        createDirectoryIfMissing True (workspace </> "state")
        createDirectoryIfMissing True (takeDirectory sessionFile)
        writeFile sessionFile "{}"
        State.writeLaunchRecord recordPath (State.LaunchRecord "sessions" "sessions" 1 State.Creating "home-agents-sessions-1" Nothing Nothing)
        State.writeAcceptedRecord accepted
        _ <- nspawnActions NspawnConfig
          { nspawnExecutable = directory </> "systemd-nspawn"
          , nspawnRootfs = directory </> "rootfs"
          , nspawnWorkspaceRoot = workspace
          , nspawnPiPath = "/bin/fake-pi"
          , nspawnModel = "test/model"
          , nspawnPiSettings = Nothing
          , nspawnAgentsMd = Nothing
          , nspawnStore = "/nix/store"
          , nspawnCpuCores = 2
          , nspawnMemoryMiB = 4096
          , nspawnHooks = defaultNspawnHooks { hookUnitPresence = Just (\_ -> pure UnitAbsent) }
          }
        doesFileExist sessionFile `shouldReturn` True
        doesFileExist accepted `shouldReturn` True
        State.readLaunchRecord recordPath `shouldReturn` Right (State.LaunchRecord "sessions" "sessions" 1 State.Creating "home-agents-sessions-1" Nothing Nothing)

  describe "nspawn workspace creation failure" $ do
    it "returns a fixed failure when the workspace parent is not a directory" $
      withSystemTempDirectory "home-agents-nspawn" $ \directory -> do
        let workspace = directory </> "workspace"
            script = directory </> "systemd-nspawn"
        writeFile workspace "not a directory"
        writeFile script "#!/bin/sh\nexit 0\n"
        callProcess "chmod" ["755", script]
        actions <- nspawnActions NspawnConfig
          { nspawnExecutable = script
          , nspawnRootfs = directory </> "rootfs"
          , nspawnWorkspaceRoot = workspace
          , nspawnPiPath = "/bin/fake-pi"
          , nspawnModel = "test/model"
          , nspawnPiSettings = Nothing
          , nspawnAgentsMd = Nothing
          , nspawnStore = "/nix/store"
          , nspawnCpuCores = 2
          , nspawnMemoryMiB = 4096
          , nspawnHooks = defaultNspawnHooks
          }
        helperStart actions runnerTaskId "test-prompt" [] `shouldReturn` Left "workspace_create_failed"

  describe "nspawn workspace ownership failure" $ do
    it "rolls back the workspace and allows a retry" $
      withSystemTempDirectory "home-agents-nspawn" $ \directory -> do
        let workspace = directory </> "workspace"
            taskDirectory = workspace </> "task-2"
            script = directory </> "systemd-nspawn"
        createDirectoryIfMissing True workspace
        writeFile script "#!/bin/sh\nexit 0\n"
        callProcess "chmod" ["755", script]
        let config hook =
              NspawnConfig
                { nspawnExecutable = script
                , nspawnRootfs = directory </> "rootfs"
                , nspawnWorkspaceRoot = workspace
                , nspawnPiPath = "/bin/fake-pi"
                , nspawnModel = "test/model"
                , nspawnPiSettings = Nothing
                , nspawnAgentsMd = Nothing
                , nspawnStore = "/nix/store"
                , nspawnCpuCores = 2
                , nspawnMemoryMiB = 4096
                , nspawnHooks = defaultNspawnHooks
                  { hookSetOwner = hook
                  }
                }
        failing <- nspawnActions (config (Just (\_ -> ioError (userError "chown failed"))))
        helperStart failing runnerTaskId "test-prompt" [] `shouldReturn` Left "workspace_ownership_failed"
        doesDirectoryExist taskDirectory `shouldReturn` False
        actions <- nspawnActions (config Nothing)
        helperStart actions runnerTaskId "test-prompt" [] `shouldReturn` Right "task-2"
        helperDestroy actions "task-2" `shouldReturn` Right ()

  describe "nspawn destroy cancellation" $ do
    it "restores the task after a cancelled destroy" $
      withSystemTempDirectory "home-agents-nspawn" $ \directory -> do
        let workspace = directory </> "workspace"
            taskDirectory = workspace </> "task-2"
            script = directory </> "systemd-nspawn"
        createDirectoryIfMissing True workspace
        writeFile script "#!/bin/sh\ntrap '' TERM\ntouch .ready\nwhile :; do sleep 1; done\n"
        callProcess "chmod" ["755", script]
        gate <- newMVar True
        entered <- newEmptyMVar
        release <- newEmptyMVar
        terminateCalls <- newIORef (0 :: Int)
        handleRef <- newEmptyMVar
        cleanupErrors <- newIORef ([] :: [String])
        let addCleanupError message = modifyIORef' cleanupErrors (message :)
        let cleanup = do
              seen <- tryReadMVar handleRef
              case seen of
                Just (Just (handle, pid)) -> do
                  case pid of
                    Just value -> do
                      killed <- try (signalProcess sigKILL (negate value)) :: IO (Either IOException ())
                      case killed of
                        Left err | isDoesNotExistError err -> pure ()
                        Left err -> addCleanupError ("cleanup could not kill process group: " <> show err)
                        Right () -> pure ()
                    Nothing -> addCleanupError "could not verify process-group identity"
                  exitCode <- getProcessExitCode handle
                  case exitCode of
                    Just _ -> pure ()
                    Nothing -> do
                      reaped <- timeout 2000000 (try (waitForProcess handle) :: IO (Either IOException ExitCode))
                      case reaped of
                        Just (Right _) -> pure ()
                        Just (Left err) -> addCleanupError ("cleanup could not reap fake nspawn: " <> show err)
                        Nothing -> addCleanupError "cleanup could not reap fake nspawn: timeout"
                _ -> pure ()
        actions <- nspawnActions NspawnConfig
          { nspawnExecutable = script
          , nspawnRootfs = directory </> "rootfs"
          , nspawnWorkspaceRoot = workspace
          , nspawnPiPath = "/bin/fake-pi"
          , nspawnModel = "test/model"
          , nspawnPiSettings = Nothing
          , nspawnAgentsMd = Nothing
          , nspawnStore = "/nix/store"
          , nspawnCpuCores = 2
          , nspawnMemoryMiB = 4096
          , nspawnHooks = defaultNspawnHooks
            { hookAfterSpawn = Just $ \handle -> do
              putMVar handleRef (Just (handle, Nothing))
              pid <- getPid handle
              case pid of
                Just value -> do
                  group <- getProcessGroupIDOf (fromIntegral value)
                  modifyMVar_ handleRef (\_ -> pure (Just (handle, if fromIntegral group == value then Just value else Nothing)))
                Nothing -> pure ()
            , hookTerminate = Just $ \handle -> do
              modifyIORef' terminateCalls (+ 1)
              first <- modifyMVar gate (\value -> pure (False, value))
              if first then putMVar entered () >> takeMVar release else pure ()
              pid <- getPid handle
              case pid of
                Just value -> signalProcess sigKILL (negate value)
                Nothing -> pure ()
              pure True
            }
          }
        (do
          helperStart actions runnerTaskId "test-prompt" [] `shouldReturn` Right "task-2"
          waitForFile (taskDirectory </> ".ready")
          done <- newEmptyMVar
          let stop worker = do
                void (tryPutMVar release ())
                finished <- tryReadMVar done
                when (isNothing finished) (void (timeout 2000000 (killThread worker)))
                joined <- timeout 2000000 (readMVar done)
                when (isNothing joined) (addCleanupError "destroy worker did not finish")
          (bracket
            (forkFinally (helperDestroy actions "task-2") (putMVar done))
            stop
            (\worker -> do
               timeout 2000000 (readMVar entered) >>= \value -> value `shouldSatisfy` isJust
               void (timeout 2000000 (killThread worker))
               cancelled <- timeout 2000000 (readMVar done)
               case cancelled of
                 Just (Left err) | Just ThreadKilled <- fromException err -> pure ()
                 _ -> expectationFailure ("first destroy did not end with ThreadKilled: " <> show cancelled)
               result <- timeout 3000000 (helperDestroy actions "task-2")
               case result of
                 Just (Right ()) -> pure ()
                 _ -> expectationFailure ("retry destroy returned " <> show result)
               readIORef terminateCalls `shouldReturn` 2
               doesDirectoryExist taskDirectory `shouldReturn` False)))
            `finally` do
            cleanup
            errors <- readIORef cleanupErrors
            unless (null errors) (expectationFailure (intercalate "; " (reverse errors)))
          `finally` void (tryPutMVar release ())

  describe "nspawn destroy failure injection" $ do
    it "cleans up the fake nspawn process after an injected failure" $
      withSystemTempDirectory "home-agents-nspawn" $ \directory -> do
        let workspace = directory </> "workspace"
            taskDirectory = workspace </> "task-2"
            script = directory </> "systemd-nspawn"
        createDirectoryIfMissing True workspace
        writeFile script "#!/bin/sh\ntrap '' TERM\nsleep 60 &\necho $! > .child-pid\ntouch .ready\nwhile :; do sleep 1; done\n"
        callProcess "chmod" ["755", script]
        handleRef <- newEmptyMVar
        entered <- newEmptyMVar
        release <- newEmptyMVar
        gate <- newMVar True
        workerRef <- newIORef Nothing
        cleanupErrors <- newIORef ([] :: [String])
        let addCleanupError message = modifyIORef' cleanupErrors (message :)
        let cleanup = do
              seen <- tryReadMVar handleRef
              case seen of
                Just (Just (handle, pid)) -> do
                  case pid of
                    Just value -> do
                      killed <- try (signalProcess sigKILL (negate value)) :: IO (Either IOException ())
                      case killed of
                        Left err | isDoesNotExistError err -> pure ()
                        Left err -> addCleanupError ("cleanup could not kill process group: " <> show err)
                        Right () -> pure ()
                    Nothing -> addCleanupError "could not verify process-group identity"
                  exitCode <- getProcessExitCode handle
                  case exitCode of
                    Just _ -> pure ()
                    Nothing -> do
                      reaped <- timeout 2000000 (try (waitForProcess handle) :: IO (Either IOException ExitCode))
                      case reaped of
                        Just (Right _) -> pure ()
                        Just (Left err) -> addCleanupError ("cleanup could not reap fake nspawn: " <> show err)
                        Nothing -> addCleanupError "cleanup could not reap fake nspawn: timeout"
                _ -> pure ()
        actions <- nspawnActions NspawnConfig
          { nspawnExecutable = script
          , nspawnRootfs = directory </> "rootfs"
          , nspawnWorkspaceRoot = workspace
          , nspawnPiPath = "/bin/fake-pi"
          , nspawnModel = "test/model"
          , nspawnPiSettings = Nothing
          , nspawnAgentsMd = Nothing
          , nspawnStore = "/nix/store"
          , nspawnCpuCores = 2
          , nspawnMemoryMiB = 4096
          , nspawnHooks = defaultNspawnHooks
            { hookAfterSpawn = Just $ \handle -> do
              putMVar handleRef (Just (handle, Nothing))
              pid <- getPid handle
              case pid of
                Just value -> do
                  group <- getProcessGroupIDOf (fromIntegral value)
                  modifyMVar_ handleRef (\_ -> pure (Just (handle, if fromIntegral group == value then Just value else Nothing)))
                Nothing -> pure ()
            , hookTerminate = Just $ \handle -> do
              first <- modifyMVar gate (\value -> pure (False, value))
              if first then putMVar entered () >> takeMVar release else pure ()
              pid <- getPid handle
              case pid of
                Just value -> signalProcess sigKILL (negate value)
                Nothing -> pure ()
              pure True
            }
          }
        result <- try $
          (do
            helperStart actions runnerTaskId "test-prompt" [] `shouldReturn` Right "task-2"
            waitForFile (taskDirectory </> ".ready")
            done <- newEmptyMVar
            worker <- forkFinally (helperDestroy actions "task-2") (putMVar done)
            writeIORef workerRef (Just worker)
            timeout 2000000 (readMVar entered) >>= \value -> value `shouldSatisfy` isJust
            void (timeout 2000000 (killThread worker))
            void (timeout 2000000 (readMVar done))
            throwIO InjectedFailure)
          `finally` do
            void (tryPutMVar release ())
            worker <- readIORef workerRef
            case worker of
              Just thread -> void (timeout 2000000 (killThread thread))
              Nothing -> pure ()
            cleanup
        case result of
          Left err | Just InjectedFailure <- fromException err -> pure ()
          Left err -> expectationFailure ("unexpected failure: " <> show err)
          Right () -> expectationFailure "injected failure did not propagate"
        errors <- readIORef cleanupErrors
        unless (null errors) (expectationFailure (intercalate "; " (reverse errors)))
        childPid <- readFile (taskDirectory </> ".child-pid") >>= readIO
        waitForProcessGone childPid
        seen <- readMVar handleRef
        case seen of
          Just (handle, Just _) -> do
            exitCode <- getProcessExitCode handle
            exitCode `shouldSatisfy` isJust
          _ -> expectationFailure "fake nspawn was not tracked"

  describe "nspawn destroy failure state" $ do
    it "blocks start until a failed destroy is retried" $
      withSystemTempDirectory "home-agents-nspawn" $ \directory -> do
        let workspace = directory </> "workspace"
            taskDirectory = workspace </> "task-2"
            script = directory </> "systemd-nspawn"
        createDirectoryIfMissing True workspace
        writeFile script "#!/bin/sh\ntrap '' TERM\ntouch .ready\nwhile :; do sleep 1; done\n"
        callProcess "chmod" ["755", script]
        allow <- newIORef False
        actions <- nspawnActions NspawnConfig
          { nspawnExecutable = script
          , nspawnRootfs = directory </> "rootfs"
          , nspawnWorkspaceRoot = workspace
          , nspawnPiPath = "/bin/fake-pi"
          , nspawnModel = "test/model"
          , nspawnPiSettings = Nothing
          , nspawnAgentsMd = Nothing
          , nspawnStore = "/nix/store"
          , nspawnCpuCores = 2
          , nspawnMemoryMiB = 4096
          , nspawnHooks = defaultNspawnHooks
            { hookTerminate = Just $ \handle -> do
              permitted <- readIORef allow
              if not permitted then pure False else do
                pid <- getPid handle
                case pid of
                  Just value -> signalProcess sigKILL (negate value)
                  Nothing -> pure ()
                pure True
            }
          }
        helperStart actions runnerTaskId "test-prompt" [] `shouldReturn` Right "task-2"
        waitForFile (taskDirectory </> ".ready")
        helperDestroy actions "task-2" `shouldReturn` Left "destroy_failed"
        helperStart actions runnerTaskId "test-prompt" [] `shouldReturn` Left "not_ready"
        writeIORef allow True
        result <- timeout 3000000 (helperDestroy actions "task-2")
        result `shouldBe` Just (Right ())
        doesDirectoryExist taskDirectory `shouldReturn` False
        helperStart actions runnerTaskId "test-prompt" [] `shouldReturn` Right "task-2"
        helperDestroy actions "task-2" `shouldReturn` Right ()

    it "keeps the reservation when workspace removal fails" $
      withSystemTempDirectory "home-agents-nspawn" $ \directory -> do
        let workspace = directory </> "workspace"
            taskDirectory = workspace </> "task-2"
            script = directory </> "systemd-nspawn"
        createDirectoryIfMissing True workspace
        writeFile script "#!/bin/sh\ntrap '' TERM\ntouch .ready\nwhile :; do sleep 1; done\n"
        callProcess "chmod" ["755", script]
        removeCalls <- newIORef (0 :: Int)
        actions <- nspawnActions NspawnConfig
          { nspawnExecutable = script
          , nspawnRootfs = directory </> "rootfs"
          , nspawnWorkspaceRoot = workspace
          , nspawnPiPath = "/bin/fake-pi"
          , nspawnModel = "test/model"
          , nspawnPiSettings = Nothing
          , nspawnAgentsMd = Nothing
          , nspawnStore = "/nix/store"
          , nspawnCpuCores = 2
          , nspawnMemoryMiB = 4096
          , nspawnHooks = defaultNspawnHooks
            { hookRemoveWorkspace = Just $ \path -> do
              attempt <- atomicModifyIORef' removeCalls (\value -> (value + 1, value))
              if attempt == 0 then ioError (userError "remove failed") else removeDirectoryRecursive path
            , hookTerminate = Just $ \handle -> do
              pid <- getPid handle
              case pid of
                Just value -> signalProcess sigKILL (negate value)
                Nothing -> pure ()
              pure True
            }
          }
        helperStart actions runnerTaskId "test-prompt" [] `shouldReturn` Right "task-2"
        waitForFile (taskDirectory </> ".ready")
        helperDestroy actions "task-2" `shouldReturn` Left "destroy_failed"
        helperStart actions runnerTaskId "test-prompt" [] `shouldReturn` Left "not_ready"
        helperDestroy actions "task-2" `shouldReturn` Right ()
        helperStart actions runnerTaskId "test-prompt" [] `shouldReturn` Right "task-2"
        helperDestroy actions "task-2" `shouldReturn` Right ()

    it "keeps automatic cleanup retryable when workspace removal fails" $
      withSystemTempDirectory "home-agents-nspawn" $ \directory -> do
        let workspace = directory </> "workspace"
            script = directory </> "systemd-nspawn"
        createDirectoryIfMissing True workspace
        writeFile script "#!/bin/sh\ntouch .ready\nwhile :; do sleep 1; done\n"
        callProcess "chmod" ["755", script]
        entered <- newEmptyMVar
        release <- newEmptyMVar
        done <- newEmptyMVar
        afterCalls <- newIORef (0 :: Int)
        removeCalls <- newIORef (0 :: Int)
        actions <- nspawnActions NspawnConfig
          { nspawnExecutable = script
          , nspawnRootfs = directory </> "rootfs"
          , nspawnWorkspaceRoot = workspace
          , nspawnPiPath = "/bin/fake-pi"
          , nspawnModel = "test/model"
          , nspawnPiSettings = Nothing
          , nspawnAgentsMd = Nothing
          , nspawnStore = "/nix/store"
          , nspawnCpuCores = 2
          , nspawnMemoryMiB = 4096
          , nspawnHooks = defaultNspawnHooks
            { hookAfterSpawn = Just $ \_ -> do
                n <- atomicModifyIORef' afterCalls (\value -> (value + 1, value))
                if n == 0 then putMVar entered () >> takeMVar release else pure ()
            , hookRemoveWorkspace = Just $ \path -> do
                attempt <- atomicModifyIORef' removeCalls (\value -> (value + 1, value))
                if attempt == 0 then ioError (userError "remove failed") else removeDirectoryRecursive path
            }
          }
        worker <- forkFinally (helperStart actions runnerTaskId "test-prompt" []) (putMVar done)
        timeout 2000000 (takeMVar entered) >>= \value -> value `shouldSatisfy` isJust
        finished <- timeout 5000000 (killThread worker >> takeMVar done)
        case finished of
          Just (Left err) | Just ThreadKilled <- fromException err -> pure ()
          other -> expectationFailure ("start did not end with ThreadKilled: " <> show other)
        readIORef removeCalls `shouldReturn` 1
        doesDirectoryExist (workspace </> "task-2") `shouldReturn` True
        helperStart actions runnerTaskId "test-prompt" [] `shouldReturn` Left "not_ready"
        helperDestroy actions "task-2" `shouldReturn` Right ()
        readIORef removeCalls `shouldReturn` 2
        doesDirectoryExist (workspace </> "task-2") `shouldReturn` False
        helperStart actions runnerTaskId "test-prompt" [] `shouldReturn` Right "task-2"
        helperDestroy actions "task-2" `shouldReturn` Right ()

  describe "D-Bus unit snapshot" $ do
    it "decodes byte InvocationID and signed ExecMainStatus" $ do
      let unitValues = Map.fromList
            [ ("ActiveState", toVariant ("active" :: String))
            , ("InvocationID", toVariant ([0x0a, 0xff] :: [Word8]))
            ]
          serviceValues = Map.fromList
            [ ("Environment", toVariant (["HOME_AGENTS_GENERATION=7"] :: [String]))
            , ("ExecMainStatus", toVariant (7 :: Int32))
            ]
      buildSnapshot unitValues serviceValues
        `shouldBe` Right (State.UnitSnapshot 7 "0aff" True (Just 7))

  describe "systemd unit launch" $ do
    it "maps resource limits to unit properties" $
      unitResourceProperties (UnitLimits 2 4096 512 86460)
        `shouldBe` [ ("CPUQuotaPerSecUSec", 2000000 :: Word64)
                   , ("MemoryMax", 4294967296 :: Word64)
                   , ("TasksMax", 512 :: Word64)
                   , ("RuntimeMaxUSec", 86460000000 :: Word64)
                   ]

    it "parses unit state" $
      parseUnitShow "InvocationID=abc\nActiveState=active\nEnvironment=HOME_AGENTS_GENERATION=7\n"
        `shouldBe` Right (State.UnitSnapshot 7 "abc" True Nothing)

    it "rejects incomplete unit state" $
      parseUnitShow "InvocationID=abc\n" `shouldSatisfy` isLeft

  describe "launch state" $ do
    it "round trips a launch record" $
      withSystemTempDirectory "home-agents-state" $ \directory -> do
        createDirectoryIfMissing True (directory </> "state")
        let path = State.statePath directory "task-1"
            record = State.LaunchRecord "task-1" "task-1" 7 State.Creating "home-agents-task-1-7" Nothing Nothing
        State.writeLaunchRecord path record
        State.readLaunchRecord path `shouldReturn` Right record

    it "builds a bounded unit name" $ do
      State.launchUnitName "task-1" 7 `shouldBe` Just "home-agents-task-1-7"
      State.launchUnitName "Task-1" 7 `shouldBe` Nothing
      State.launchUnitName "task-1" 0 `shouldBe` Nothing

    it "creates a private state directory" $
      withSystemTempDirectory "home-agents-state" $ \directory -> do
        State.ensureStateDirectory directory
        status <- getFileStatus (directory </> "state")
        fileMode status .&. 0o777 `shouldBe` 0o700

    it "lists only state files" $
      withSystemTempDirectory "home-agents-state" $ \directory -> do
        createDirectoryIfMissing True (directory </> "state")
        let first = State.LaunchRecord "task-1" "task-1" 1 State.Creating "home-agents-task-1-1" Nothing Nothing
        State.writeLaunchRecord (State.statePath directory "task-1") first
        writeFile (directory </> "state" </> "ignored.txt") "x"
        records <- State.listLaunchRecords directory
        map (either (const Nothing) (Just . T.unpack . State.launchTaskId) . snd) records `shouldBe` [Just "task-1"]

    it "reports corrupt state instead of inventing a launch" $
      withSystemTempDirectory "home-agents-state" $ \directory -> do
        createDirectoryIfMissing True (directory </> "state")
        let path = State.statePath directory "task-1"
        writeFile path "{not json"
        result <- State.readLaunchRecord path
        result `shouldSatisfy` isLeft
        State.removeLaunchRecord path
        doesFileExist path `shouldReturn` False

    it "reconciles creating launches by generation" $ do
      let record = State.LaunchRecord "task-1" "task-1" 7 State.Creating "home-agents-task-1-7" Nothing Nothing
          matching = State.UnitSnapshot 7 "abc" True Nothing
          mismatched = State.UnitSnapshot 8 "abc" True Nothing
      State.reconcileLaunch record (Just matching) `shouldBe` State.RecoverLaunch
      State.reconcileLaunch record (Just mismatched) `shouldBe` State.PreserveLaunch
      State.reconcileLaunch record Nothing `shouldBe` State.PreserveLaunch

    it "requires invocation match for running launches" $ do
      let record = State.LaunchRecord "task-1" "task-1" 7 State.Running "home-agents-task-1-7" (Just "abc") Nothing
      State.reconcileLaunch record (Just (State.UnitSnapshot 7 "abc" True Nothing)) `shouldBe` State.RecoverLaunch
      State.reconcileLaunch record (Just (State.UnitSnapshot 7 "other" True Nothing)) `shouldBe` State.PreserveLaunch
      State.reconcileLaunch record (Just (State.UnitSnapshot 7 "abc" False Nothing)) `shouldBe` State.RemoveFinishedLaunch

    it "replaces a record atomically" $
      withSystemTempDirectory "home-agents-state" $ \directory -> do
        createDirectoryIfMissing True (directory </> "state")
        let path = State.statePath directory "task-1"
            first = State.LaunchRecord "task-1" "task-1" 7 State.Creating "home-agents-task-1-7" Nothing Nothing
            second = first { State.launchPhase = State.Running, State.launchInvocation = Just "abc" }
        State.writeLaunchRecord path first
        State.writeLaunchRecord path second
        State.readLaunchRecord path `shouldReturn` Right second

  describe "nspawn spawn cleanup synchronization" $ do
    it "keeps the reservation until failed-spawn cleanup finishes" $
      withSystemTempDirectory "home-agents-nspawn" $ \directory -> do
        let workspace = directory </> "workspace"
            taskDirectory = workspace </> "task-2"
            script = directory </> "systemd-nspawn"
        createDirectoryIfMissing True workspace
        writeFile script "#!/bin/sh\nexit 0\n"
        callProcess "chmod" ["755", script]
        entered <- newEmptyMVar
        release <- newEmptyMVar
        beforeCalls <- newIORef (0 :: Int)
        removeCalls <- newIORef (0 :: Int)
        actions <- nspawnActions NspawnConfig
          { nspawnExecutable = script
          , nspawnRootfs = directory </> "rootfs"
          , nspawnWorkspaceRoot = workspace
          , nspawnPiPath = "/bin/fake-pi"
          , nspawnModel = "test/model"
          , nspawnPiSettings = Nothing
          , nspawnAgentsMd = Nothing
          , nspawnStore = "/nix/store"
          , nspawnCpuCores = 2
          , nspawnMemoryMiB = 4096
          , nspawnHooks = defaultNspawnHooks
            { hookBeforeSpawn = Just $ do
                attempt <- atomicModifyIORef' beforeCalls (\value -> (value + 1, value))
                if attempt == 0 then ioError (userError "before spawn") else pure ()
            , hookRemoveWorkspace = Just $ \path -> do
                attempt <- atomicModifyIORef' removeCalls (\value -> (value + 1, value))
                if attempt == 0
                  then putMVar entered () >> takeMVar release >> removeDirectoryRecursive path
                  else removeDirectoryRecursive path
            }
          }
        done <- newEmptyMVar :: IO (MVar (Either SomeException (Either String String)))
        worker <- forkFinally (helperStart actions runnerTaskId "test-prompt" []) (putMVar done)
        timeout 2000000 (takeMVar entered) >>= \value -> value `shouldSatisfy` isJust
        helperStart actions runnerTaskId "test-prompt" [] `shouldReturn` Left "already_started"
        putMVar release ()
        outcome <- timeout 5000000 (takeMVar done)
        outcome `shouldSatisfy` isJust
        void (killThread worker)
        helperStart actions runnerTaskId "test-prompt" [] `shouldReturn` Right "task-2"
        helperDestroy actions "task-2" `shouldReturn` Right ()
        doesDirectoryExist taskDirectory `shouldReturn` False

  describe "nspawn start-unit failure" $ do
    it "preserves the reservation and workspace when acceptance is unknown" $
      withSystemTempDirectory "home-agents-nspawn" $ \directory -> do
        let workspace = directory </> "workspace"
            taskDirectory = workspace </> "task-2"
            script = directory </> "systemd-nspawn"
        createDirectoryIfMissing True workspace
        writeFile script "#!/bin/sh\nexit 0\n"
        callProcess "chmod" ["755", script]
        actions <- nspawnActions NspawnConfig
          { nspawnExecutable = script
          , nspawnRootfs = directory </> "rootfs"
          , nspawnWorkspaceRoot = workspace
          , nspawnPiPath = "/bin/fake-pi"
          , nspawnModel = "test/model"
          , nspawnPiSettings = Nothing
          , nspawnAgentsMd = Nothing
          , nspawnStore = "/nix/store"
          , nspawnCpuCores = 2
          , nspawnMemoryMiB = 4096
          , nspawnHooks = defaultNspawnHooks
            { hookSystemd = True
            , hookStartUnit = Just (\_ -> pure (Left "lost response"))
            , hookUnitPresence = Just (\_ -> pure UnitUnknown)
            }
          }
        helperStart actions runnerTaskId "test-prompt" [] `shouldReturn` Left "lost response"
        doesDirectoryExist taskDirectory `shouldReturn` True
        doesFileExist (State.statePath workspace "task-2") `shouldReturn` True
        helperStart actions runnerTaskId "test-prompt" [] `shouldReturn` Left "already_started"
        helperDestroy actions "task-2" `shouldReturn` Left "not_ready"

  describe "nspawn workspace preparation" $ do
    it "rejects an existing workspace without deleting it" $
      withSystemTempDirectory "home-agents-nspawn" $ \directory -> do
        let workspace = directory </> "workspace"
            taskDirectory = workspace </> "task-2"
            sentinel = taskDirectory </> "sentinel"
            script = directory </> "systemd-nspawn"
        createDirectoryIfMissing True taskDirectory
        writeFile sentinel "keep"
        writeFile script "#!/bin/sh\nexit 0\n"
        callProcess "chmod" ["755", script]
        actions <- nspawnActions NspawnConfig
          { nspawnExecutable = script
          , nspawnRootfs = directory </> "rootfs"
          , nspawnWorkspaceRoot = workspace
          , nspawnPiPath = "/bin/fake-pi"
          , nspawnModel = "test/model"
          , nspawnPiSettings = Nothing
          , nspawnAgentsMd = Nothing
          , nspawnStore = "/nix/store"
          , nspawnCpuCores = 2
          , nspawnMemoryMiB = 4096
          , nspawnHooks = defaultNspawnHooks
          }
        helperStart actions runnerTaskId "test-prompt" [] `shouldReturn` Left "workspace_exists"
        readFile sentinel `shouldReturn` "keep"
        removeDirectoryRecursive taskDirectory
        helperStart actions runnerTaskId "test-prompt" [] `shouldReturn` Right "task-2"
        helperDestroy actions "task-2" `shouldReturn` Right ()

  describe "cancellation during a probe" $ do
    it "releases the connection and propagates ThreadKilled" $
      withSystemTempDirectory "home-agents-probe" $ \_ -> do
        probeReady <- newEmptyMVar :: IO (MVar ())
        gate <- newEmptyMVar :: IO (MVar ())
        released <- newIORef False
        done <- newEmptyMVar
        let acquire = pure ()
            release () = writeIORef released True
            probe () _ = putMVar probeReady () >> takeMVar gate >> pure ProbeMissing
        worker <- forkFinally (unitPresenceSafeWith acquire release probe "task-1") (putMVar done)
        finished <- timeout 2000000 $ do
          takeMVar probeReady
          throwTo worker ThreadKilled
          takeMVar done
        case finished of
          Just (Left err) | Just ThreadKilled <- fromException err -> pure ()
          other -> expectationFailure ("probe did not end with ThreadKilled: " <> show other)
        readIORef released `shouldReturn` True

    it "turns an injected synchronous acquisition failure into Left" $
      (unitPresenceSafeWith (ioError (userError "bus")) (const (pure ())) (\() _ -> pure ProbeMissing) "task-1")
        `shouldReturn` Left "user error (bus)"

  describe "synchronous probe errors" $ do
    it "propagates asynchronous exceptions" $
      runSync (throwIO ThreadKilled) `shouldThrow` (== ThreadKilled)
    it "converts synchronous failures to Left" $
      (runSync (ioError (userError "probe")) :: IO (Either String ())) `shouldReturn` Left "user error (probe)"

  describe "launch recovery trace replay" $ do
    it "covers every accepted/presence pair exactly once" $ do
      trace <- lines <$> readFile "../specs/LaunchRecovery.trace"
      let record = State.LaunchRecord "task-5" "task-5" 7 State.Creating "home-agents-task-5-7" Nothing Nothing
          parsePresence value = case value of
            "Absent" -> Just UnitAbsent
            "Present" -> Just UnitPresent
            "Unknown" -> Just UnitUnknown
            _ -> Nothing
          parseDecision value = case value of
            "RemoveFinishedLaunch" -> Just State.RemoveFinishedLaunch
            "PreserveLaunch" -> Just State.PreserveLaunch
            _ -> Nothing
          expectedPairs =
            [ (True, UnitAbsent), (False, UnitAbsent)
            , (True, UnitPresent), (False, UnitPresent)
            , (True, UnitUnknown), (False, UnitUnknown)
            ]
          step line = case words line of
            [acceptedText, presenceText, expectedText] -> do
              confirmed <- case acceptedText of
                "True" -> Right True
                "False" -> Right False
                _ -> Left ("invalid accepted value: " <> acceptedText)
              presence <- maybe (Left ("invalid presence: " <> presenceText)) Right (parsePresence presenceText)
              expected <- maybe (Left ("invalid decision: " <> expectedText)) Right (parseDecision expectedText)
              Right (confirmed, presence, expected)
            _ -> Left ("invalid trace line: " <> line)
      case traverse step trace of
        Left err -> expectationFailure err
        Right decisions -> do
          mapM_ (\(confirmed, presence, expected) -> recoveryDecision record (Left "unit unavailable") confirmed presence `shouldBe` expected) decisions
          map (\(confirmed, presence, _) -> (confirmed, presence)) decisions `shouldMatchList` expectedPairs

  describe "unit presence probes" $ do
    it "treats a successful probe after an error as present" $
      presenceFromProbes [ProbeError, ProbeFound] `shouldBe` UnitPresent
    it "treats an error followed by missing as unknown" $
      presenceFromProbes [ProbeError, ProbeMissing] `shouldBe` UnitUnknown
    it "treats all missing probes as absent" $
      presenceFromProbes [ProbeMissing, ProbeMissing] `shouldBe` UnitAbsent

  describe "nspawn recovery decision" $ do
    let record = State.LaunchRecord "task-5" "task-5" 77 State.Creating "home-agents-task-5-77" Nothing Nothing
    it "removes an accepted Creating workspace when the unit is absent" $
      recoveryDecision record (Left "gone") True UnitAbsent `shouldBe` State.RemoveFinishedLaunch
    it "preserves a confirmed Creating workspace when the unit is present" $
      recoveryDecision record (Left "unreadable") True UnitPresent `shouldBe` State.PreserveLaunch
    it "preserves a confirmed Creating workspace when presence is unknown" $
      recoveryDecision record (Left "unreadable") True UnitUnknown `shouldBe` State.PreserveLaunch
    it "preserves an unconfirmed Creating workspace when the unit is absent" $
      recoveryDecision record (Left "gone") False UnitAbsent `shouldBe` State.PreserveLaunch

  describe "container helper server" $ do
    it "serves requests over a peer-checked Unix socket" $
      withSystemTempDirectory "ha-helper" $ \directory -> do
        path <- pure (directory </> "helper.sock")
        uid <- fromIntegral <$> getEffectiveUserID
        let actions =
              HelperActions
                { helperStart = \_ _ _ -> pure (Right "container-1")
                , helperWait = \_ -> pure (Right (0, Nothing))
                , helperStop = \_ -> pure (Right ())
                , helperDestroy = \_ -> pure (Right ())
              , helperClaimResume = \_ _ _ -> pure (Left "not_stopped")
              , helperStartResume = \_ _ _ _ _ -> pure (Left "not_ready")
              , helperResumeStatus = \_ -> pure (Right Nothing)
              , helperClaimGate = testClaimGate
              , helperClaimStatus = \_ _ -> pure (Right Nothing)
              , helperFenceResume = \_ _ -> pure (Right Nothing)
                }
            config =
                HelperConfig
                  { helperSocketPath = path
                  , helperAllowedUid = uid
                  , helperSocketOwner = Nothing
                  , helperRequireProtectedDirectory = False
                  , helperMaxConnections = 16
                  , helperRequestTimeoutMicros = 2000000
                  , helperListeningFd = Nothing
                  , helperActions = actions
                  }
        serverThread <- forkIO (serveContainerHelper config)
        waitForFile path
        status <- getFileStatus path
        fileMode status .&. 0o777 `shouldBe` 0o660
        (do
           connection <- socket AF_UNIX Stream defaultProtocol
           connect connection (SockAddrUnix path)
           NSB.sendAll connection (BL.toStrict (encode (rightOrFail (encodeContainerRequest (StartContainer sampleTaskId "test-prompt" [])))) <> "\n")
           response <- recvLine connection
           case encodeContainerResponse (ContainerStarted "container-1") of
             Left err -> expectationFailure err
             Right expected -> response `shouldBe` Just expected
           close connection
          )
          `finally` killThread serverThread

    it "rejects a peer with an unapproved UID" $
      withSystemTempDirectory "ha-helper" $ \directory -> do
        path <- pure (directory </> "helper.sock")
        uid <- fromIntegral <$> getEffectiveUserID
        calls <- newIORef (0 :: Int)
        let actions =
              HelperActions
                { helperStart = \_ _ _ -> modifyIORef' calls (+ 1) >> pure (Right "container-1")
                , helperWait = \_ -> pure (Right (0, Nothing))
                , helperStop = \_ -> pure (Right ())
                , helperDestroy = \_ -> pure (Right ())
              , helperClaimResume = \_ _ _ -> pure (Left "not_stopped")
              , helperStartResume = \_ _ _ _ _ -> pure (Left "not_ready")
              , helperResumeStatus = \_ -> pure (Right Nothing)
              , helperClaimGate = testClaimGate
              , helperClaimStatus = \_ _ -> pure (Right Nothing)
              , helperFenceResume = \_ _ -> pure (Right Nothing)
                }
            config =
                HelperConfig
                  { helperSocketPath = path
                  , helperAllowedUid = uid + 1
                  , helperSocketOwner = Nothing
                  , helperRequireProtectedDirectory = False
                  , helperMaxConnections = 16
                  , helperRequestTimeoutMicros = 2000000
                  , helperListeningFd = Nothing
                  , helperActions = actions
                  }
        serverThread <- forkIO (serveContainerHelper config)
        waitForFile path
        (do
           connection <- socket AF_UNIX Stream defaultProtocol
           connect connection (SockAddrUnix path)
           received <- timeout 2000000 (try (NSB.sendAll connection (BL.toStrict (encode (rightOrFail (encodeContainerRequest (StartContainer sampleTaskId "test-prompt" [])))) <> "\n") >> NSB.recv connection 4096))
           case received of
             Just (Right bytes) -> bytes `shouldBe` BS.empty
             Just (Left err) | isResourceVanishedError err -> pure ()
             Just (Left err) -> expectationFailure (show err)
             Nothing -> expectationFailure "unauthorized peer was not rejected"
           readIORef calls `shouldReturn` 0
           close connection
          )
          `finally` killThread serverThread

  describe "startup resume reconciliation" $ do
    it "fails a pending resume through the helper fence socket" $
      withSystemTempDirectory "home-agents-startup-fence" $ \directory -> do
        let socketPath = directory </> "h"
            databasePath = directory </> "state.db"
        uid <- fromIntegral <$> getEffectiveUserID
        let actions =
              HelperActions
                { helperStart = \_ _ _ -> pure (Right "container-1")
                , helperWait = \_ -> pure (Right (0, Nothing))
                , helperStop = \_ -> pure (Right ())
                , helperDestroy = \_ -> pure (Right ())
                , helperClaimResume = \_ _ _ -> pure (Left "not_stopped")
                , helperStartResume = \_ _ _ _ _ -> pure (Left "not_ready")
                , helperResumeStatus = \_ -> pure (Right Nothing)
                , helperClaimGate = testClaimGate
                , helperClaimStatus = \_ _ -> pure (Right Nothing)
                , helperFenceResume = \_ _ -> pure (Right Nothing)
                }
            config =
              HelperConfig
                { helperSocketPath = socketPath
                , helperAllowedUid = uid
                , helperSocketOwner = Nothing
                , helperRequireProtectedDirectory = False
                , helperMaxConnections = 16
                , helperRequestTimeoutMicros = 2000000
                , helperListeningFd = Nothing
                , helperActions = actions
                }
        serverThread <- forkIO (serveContainerHelper config)
        waitForFile socketPath
        opened <- openPersistence databasePath
        persistence <- either (\err -> expectationFailure (show err) >> fail "unreachable") pure opened
        let base = rightOrFail (insertTask sampleTask emptyStore)
            dispatched = rightOrFail (applyTaskEvent t1 sampleTaskId Dispatch base)
            ready = rightOrFail (applyTaskEvent t1 sampleTaskId AgentReady dispatched)
            terminal = rightOrFail (applyTaskEvent t2 sampleTaskId Complete ready)
        store <- newTVarIO terminal
        let oldAttempt = attemptId (currentAttempt sampleTask)
            resumedAttempt = rightOrFail (mkAttemptId "attempt-resume")
        appended <-
          withMetadata persistence store $ \current ->
            (, sampleTaskId) <$> resumeTaskExpectedPending t2 sampleTaskId oldAttempt resumedAttempt current
        appended `shouldBe` Right ()
        outcomes <- reconcilePendingResumesWith persistence store (Just (nspawnFenceResume socketPath))
        outcomes `shouldBe` Right [(sampleTaskId, PendingResumeFailed)]
        after <- readTVarIO store
        case getTask sampleTaskId after of
          Left err -> expectationFailure (show err)
          Right task -> do
            attemptState (currentAttempt task) `shouldBe` Failed
            attemptStep (currentAttempt task) `shouldBe` Nothing
        closePersistence persistence
        killThread serverThread

    it "times out a fence when the helper accepts but does not respond" $
      withSystemTempDirectory "home-agents-startup-timeout" $ \directory -> do
        let socketPath = directory </> "h"
        listener <- socket AF_UNIX Stream defaultProtocol
        bind listener (SockAddrUnix socketPath)
        listen listener 1
        serverThread <- forkIO $ do
          (connection, _) <- accept listener
          threadDelay 10000000
          close connection
        result <- nspawnFenceResume socketPath sampleTaskId sampleAttemptId
        result `shouldBe` Left "fence_timeout"
        killThread serverThread
        close listener

    it "retains a pending resume when the helper socket is unreachable" $
      withSystemTempDirectory "home-agents-startup-resume" $ \directory -> do
        let databasePath = directory </> "state.db"
        opened <- openPersistence databasePath
        persistence <- either (\err -> expectationFailure (show err) >> fail "unreachable") pure opened
        let base = rightOrFail (insertTask sampleTask emptyStore)
            dispatched = rightOrFail (applyTaskEvent t1 sampleTaskId Dispatch base)
            ready = rightOrFail (applyTaskEvent t1 sampleTaskId AgentReady dispatched)
            terminal = rightOrFail (applyTaskEvent t2 sampleTaskId Complete ready)
        store <- newTVarIO terminal
        let oldAttempt = attemptId (currentAttempt sampleTask)
            resumedAttempt = rightOrFail (mkAttemptId "attempt-resume")
        appended <-
          withMetadata persistence store $ \current ->
            (, sampleTaskId) <$> resumeTaskExpectedPending t2 sampleTaskId oldAttempt resumedAttempt current
        appended `shouldBe` Right ()
        outcomes <- reconcilePendingResumesWith persistence store (Just (nspawnFenceResume (directory </> "s")))
        case outcomes of
          Left err -> expectationFailure (show err)
          Right values -> case values of
            [(tid, PendingResumeUnconfirmed _)] -> tid `shouldBe` sampleTaskId
            _ -> expectationFailure ("unexpected outcomes: " <> show values)
        after <- readTVarIO store
        case getTask sampleTaskId after of
          Left err -> expectationFailure (show err)
          Right task -> do
            attemptState (currentAttempt task) `shouldBe` Queued
            attemptStep (currentAttempt task) `shouldBe` Just resumeLaunchStep
        closePersistence persistence

  describe "container helper socket protection" $ do
    it "refuses to replace a live helper socket" $
      withSystemTempDirectory "ha-helper" $ \directory -> do
        path <- pure (directory </> "helper.sock")
        uid <- fromIntegral <$> getEffectiveUserID
        let actions =
              HelperActions
                { helperStart = \_ _ _ -> pure (Right "container-1")
                , helperWait = \_ -> pure (Right (0, Nothing))
                , helperStop = \_ -> pure (Right ())
                , helperDestroy = \_ -> pure (Right ())
              , helperClaimResume = \_ _ _ -> pure (Left "not_stopped")
              , helperStartResume = \_ _ _ _ _ -> pure (Left "not_ready")
              , helperResumeStatus = \_ -> pure (Right Nothing)
              , helperClaimGate = testClaimGate
              , helperClaimStatus = \_ _ -> pure (Right Nothing)
              , helperFenceResume = \_ _ -> pure (Right Nothing)
                }
            config =
              HelperConfig
                { helperSocketPath = path
                , helperAllowedUid = uid
                , helperSocketOwner = Nothing
                , helperRequireProtectedDirectory = False
                , helperMaxConnections = 16
                , helperRequestTimeoutMicros = 2000000
                , helperListeningFd = Nothing
                , helperActions = actions
                }
        serverThread <- forkIO (serveContainerHelper config)
        waitForFile path
        let sendRequest request = do
              connection <- socket AF_UNIX Stream defaultProtocol
              connectRetry connection
              NSB.sendAll connection (BL.toStrict (encode (rightOrFail (encodeContainerRequest request))) <> "\n")
              response <- recvLine connection
              close connection
              pure response
            connectRetry connection = go (100 :: Int)
              where
                go 0 = connect connection (SockAddrUnix path)
                go remaining =
                  connect connection (SockAddrUnix path)
                    `catch` \(_ :: IOException) -> threadDelay 10000 >> go (remaining - 1)
        (do
           started <- sendRequest (StartContainer sampleTaskId "test-prompt" [])
           case encodeContainerResponse (ContainerStarted "container-1") of
             Left err -> expectationFailure err
             Right expected -> started `shouldBe` Just expected
           serveContainerHelper config `shouldThrow` (\(_ :: IOException) -> True)
           waited <- sendRequest (WaitContainer sampleTaskId)
           case encodeContainerResponse (ContainerExited 0 Nothing) of
             Left err -> expectationFailure err
             Right expected -> waited `shouldBe` Just expected
          )
          `finally` killThread serverThread

    it "refuses an unprotected socket directory" $
      withSystemTempDirectory "ha-helper" $ \directory -> do
        uid <- fromIntegral <$> getEffectiveUserID
        let config =
              HelperConfig
                { helperSocketPath = directory </> "helper.sock"
                , helperAllowedUid = uid
                , helperSocketOwner = Nothing
                , helperRequireProtectedDirectory = True
                , helperMaxConnections = 16
                , helperRequestTimeoutMicros = 2000000
                , helperListeningFd = Nothing
                , helperActions = HelperActions (\_ _ _ -> pure (Right "c")) (\_ -> pure (Right (0, Nothing))) (\_ -> pure (Right ())) (\_ -> pure (Right ())) (\_ _ _ -> pure (Left "not_stopped")) (\_ _ _ _ _ -> pure (Left "not_ready")) (\_ -> pure (Right Nothing)) (\_ _ -> pure (Right Nothing)) testClaimGate (\_ _ -> pure (Right Nothing))
                }
        serveContainerHelper config `shouldThrow` (\(_ :: IOException) -> True)
        doesFileExist (directory </> "helper.sock") `shouldReturn` False

  describe "container helper socket limits" $ do
    let actions =
          HelperActions
            { helperStart = \_ _ _ -> pure (Right "container-1")
            , helperWait = \_ -> pure (Right (0, Nothing))
            , helperStop = \_ -> pure (Right ())
            , helperDestroy = \_ -> pure (Right ())
              , helperClaimResume = \_ _ _ -> pure (Left "not_stopped")
              , helperStartResume = \_ _ _ _ _ -> pure (Left "not_ready")
              , helperResumeStatus = \_ -> pure (Right Nothing)
              , helperClaimGate = testClaimGate
              , helperClaimStatus = \_ _ -> pure (Right Nothing)
              , helperFenceResume = \_ _ -> pure (Right Nothing)
            }
    it "returns invalid_request for malformed JSON" $
      withSystemTempDirectory "ha-helper" $ \directory -> do
        path <- pure (directory </> "helper.sock")
        uid <- fromIntegral <$> getEffectiveUserID
        let config =
              HelperConfig
                { helperSocketPath = path
                , helperAllowedUid = uid
                , helperSocketOwner = Nothing
                , helperRequireProtectedDirectory = False
                , helperMaxConnections = 16
                , helperRequestTimeoutMicros = 2000000
                , helperListeningFd = Nothing
                , helperActions = actions
                }
        serverThread <- forkIO (serveContainerHelper config)
        waitForFile path
        (do
           connection <- socket AF_UNIX Stream defaultProtocol
           connect connection (SockAddrUnix path)
           NSB.sendAll connection "{bad}\n"
           response <- recvLine connection
           response `shouldBe` Just (either error id (encodeContainerResponse (ContainerFailed "invalid_request")))
           close connection
          )
          `finally` killThread serverThread
    it "closes a connection whose line exceeds the limit" $
      withSystemTempDirectory "ha-helper" $ \directory -> do
        path <- pure (directory </> "helper.sock")
        uid <- fromIntegral <$> getEffectiveUserID
        let config =
              HelperConfig
                { helperSocketPath = path
                , helperAllowedUid = uid
                , helperSocketOwner = Nothing
                , helperRequireProtectedDirectory = False
                , helperMaxConnections = 16
                , helperRequestTimeoutMicros = 2000000
                , helperListeningFd = Nothing
                , helperActions = actions
                }
        serverThread <- forkIO (serveContainerHelper config)
        waitForFile path
        (do
           connection <- socket AF_UNIX Stream defaultProtocol
           connect connection (SockAddrUnix path)
           NSB.sendAll connection (BS.replicate 65537 120 <> "\n")
           received <- timeout 2000000 (NSB.recv connection 4096)
           received `shouldBe` Just BS.empty
           close connection
          )
          `finally` killThread serverThread
    it "times out a connection that sends no request" $
      withSystemTempDirectory "ha-helper" $ \directory -> do
        path <- pure (directory </> "helper.sock")
        uid <- fromIntegral <$> getEffectiveUserID
        let config =
              HelperConfig
                { helperSocketPath = path
                , helperAllowedUid = uid
                , helperSocketOwner = Nothing
                , helperRequireProtectedDirectory = False
                , helperMaxConnections = 16
                , helperRequestTimeoutMicros = 100000
                , helperListeningFd = Nothing
                , helperActions = actions
                }
        serverThread <- forkIO (serveContainerHelper config)
        waitForFile path
        (do
           connection <- socket AF_UNIX Stream defaultProtocol
           connect connection (SockAddrUnix path)
           received <- timeout 2000000 (NSB.recv connection 4096)
           received `shouldBe` Just BS.empty
           close connection
          )
          `finally` killThread serverThread
    it "limits concurrent connections" $
      withSystemTempDirectory "ha-helper" $ \directory -> do
        path <- pure (directory </> "helper.sock")
        uid <- fromIntegral <$> getEffectiveUserID
        let config =
              HelperConfig
                { helperSocketPath = path
                , helperAllowedUid = uid
                , helperSocketOwner = Nothing
                , helperRequireProtectedDirectory = False
                , helperMaxConnections = 1
                , helperRequestTimeoutMicros = 2000000
                , helperListeningFd = Nothing
                , helperActions = actions
                }
        serverThread <- forkIO (serveContainerHelper config)
        waitForFile path
        threadDelay 100000
        let connectFresh = go (100 :: Int)
              where
                go 0 = ioError (userError "could not connect to helper")
                go remaining = do
                  connection <- socket AF_UNIX Stream defaultProtocol
                  (connect connection (SockAddrUnix path) >> pure connection)
                    `catch` \(_ :: IOException) -> close connection >> threadDelay 10000 >> go (remaining - 1)
        (do
           first <- connectFresh
           second <- connectFresh
           NSB.sendAll second (BL.toStrict (encode (rightOrFail (encodeContainerRequest (StartContainer sampleTaskId "test-prompt" [])))) <> "\n")
           blocked <- timeout 200000 (NSB.recv second 4096)
           blocked `shouldBe` Nothing
           close first
           response <- recvLine second
           case encodeContainerResponse (ContainerStarted "container-1") of
             Left err -> expectationFailure err
             Right expected -> response `shouldBe` Just expected
           close second
          )
          `finally` killThread serverThread
    it "times out a blocked wait and frees the slot" $
      withSystemTempDirectory "ha-helper" $ \directory -> do
        path <- pure (directory </> "helper.sock")
        uid <- fromIntegral <$> getEffectiveUserID
        let waiting = actions { helperWait = \_ -> threadDelay 10000000 >> pure (Right (0, Nothing)) }
            config =
              HelperConfig
                { helperSocketPath = path
                , helperAllowedUid = uid
                , helperSocketOwner = Nothing
                , helperRequireProtectedDirectory = False
                , helperMaxConnections = 1
                , helperRequestTimeoutMicros = 100000
                , helperListeningFd = Nothing
                , helperActions = waiting
                }
            requestOn request = do
              connection <- socket AF_UNIX Stream defaultProtocol
              connect connection (SockAddrUnix path)
              NSB.sendAll connection (BL.toStrict (encode (rightOrFail (encodeContainerRequest request))) <> "\n")
              response <- recvLine connection
              close connection
              pure response
        serverThread <- forkIO (serveContainerHelper config)
        waitForFile path
        (do
           _ <- requestOn (StartContainer sampleTaskId "test-prompt" [])
           timedOut <- requestOn (WaitContainer sampleTaskId)
           case encodeContainerResponse (ContainerFailed "timeout") of
             Left err -> expectationFailure err
             Right expected -> timedOut `shouldBe` Just expected
           destroyed <- requestOn (DestroyContainer sampleTaskId)
           case encodeContainerResponse ContainerDestroyed of
             Left err -> expectationFailure err
             Right expected -> destroyed `shouldBe` Just expected
          )
          `finally` killThread serverThread

    it "closes active clients when the helper stops" $
      withSystemTempDirectory "ha-helper" $ \directory -> do
        path <- pure (directory </> "helper.sock")
        uid <- fromIntegral <$> getEffectiveUserID
        started <- newEmptyMVar
        let slowStart =
              actions
                { helperStart = \_ _ _ -> putMVar started () >> threadDelay 10000000 >> pure (Right "container-1")
                }
            config =
              HelperConfig
                { helperSocketPath = path
                , helperAllowedUid = uid
                , helperSocketOwner = Nothing
                , helperRequireProtectedDirectory = False
                , helperMaxConnections = 1
                , helperRequestTimeoutMicros = 2000000
                , helperListeningFd = Nothing
                , helperActions = slowStart
                }
            withServer cfg action =
              bracket
                (do
                   done <- newEmptyMVar
                   threadId <- forkIOWithUnmask $ \unmask -> do
                     result <- try (unmask (serveContainerHelper cfg)) :: IO (Either SomeException ())
                     putMVar done result
                   pure (threadId, done))
                (\(threadId, done) -> do
                   stopped <- timeout 2000000 (killThread threadId >> readMVar done)
                   case stopped of
                     Nothing -> expectationFailure "server cleanup timed out"
                     Just _ -> pure ())
                (\(threadId, done) -> do
                   waitForFile path
                   action (threadId, done))
            withConnection action =
              bracket (connectLoop (100 :: Int)) close action
            connectLoop 0 =
              bracketOnError (socket AF_UNIX Stream defaultProtocol) close $ \connection -> do
                connect connection (SockAddrUnix path)
                pure connection
            connectLoop remaining = do
              attempt <- try (bracketOnError (socket AF_UNIX Stream defaultProtocol) close (\connection -> connect connection (SockAddrUnix path) >> pure connection)) :: IO (Either IOException Socket)
              case attempt of
                Right connection -> pure connection
                Left err
                  | isResourceVanishedError err || isDoesNotExistError err -> threadDelay 10000 >> connectLoop (remaining - 1)
                  | otherwise -> throwIO err
        withServer config $ \(serverThread, serverDone) ->
          withConnection $ \connection -> do
            NSB.sendAll connection (BL.toStrict (encode (rightOrFail (encodeContainerRequest (StartContainer sampleTaskId "test-prompt" [])))) <> "\n")
            timeout 2000000 (takeMVar started) >>= \entered -> entered `shouldSatisfy` isJust
            timedOut <- timeout 2000000 (killThread serverThread >> readMVar serverDone)
            case timedOut of
              Just (Left err) | Just ThreadKilled <- fromException err -> pure ()
              Just (Left err) -> expectationFailure ("server failed with " <> show err)
              Just (Right ()) -> expectationFailure "server exited without cancellation"
              Nothing -> expectationFailure "server did not stop"
            eof <- timeout 2000000 (NSB.recv connection 4096)
            eof `shouldBe` Just BS.empty
        withServer (config { helperActions = actions }) $ \_ ->
          withConnection $ \client -> do
            NSB.sendAll client (BL.toStrict (encode (rightOrFail (encodeContainerRequest (StartContainer sampleTaskId "test-prompt" [])))) <> "\n")
            response <- timeout 2000000 (recvLine client)
            case encodeContainerResponse (ContainerStarted "container-1") of
              Left err -> expectationFailure err
              Right expected -> response `shouldBe` Just (Just expected)

  describe "runner" $ do
    it "retries terminal publication until metadata is writable" $
      withSystemTempDirectory "home-agents-runner-terminal-retry" $ \directory -> do
        let databasePath = directory </> "state.db"
            readyPath = directory </> "ready"
            releasePath = directory </> "release"
        fake <- writeFakePi directory $ unlines
          [ "touch " <> shellQuote readyPath
          , "while [ ! -f " <> shellQuote releasePath <> " ]; do sleep 0.05; done"
          , "exit 0"
          ]
        opened <- openPersistence databasePath
        persistence <- either (\err -> expectationFailure (show err) >> fail "unreachable") pure opened
        store <- newTaskStore
        runner <- newRunnerWithPersistence (Just persistence) (testRunnerConfig directory fake 5) store
        launchTask runner sampleTaskId sampleAttemptId directory sampleSpec
          `shouldReturn` Right ()
        waitForFile readyPath
        setJournalSyncFailure persistence True
        writeFile releasePath ""
        waitForLogEntry store sampleTaskId "terminal state is not persisted yet"
        running <- currentAttemptIO store sampleTaskId
        attemptState running `shouldBe` Running
        setJournalSyncFailure persistence False
        waitForTerminal store sampleTaskId `shouldReturn` Succeeded
        waitForRunnerIdle runner sampleTaskId
        closePersistence persistence
        reopened <- openPersistence databasePath
        finalPersistence <- either (\err -> expectationFailure (show err) >> fail "unreachable") pure reopened
        loaded <- loadPersistedStore finalPersistence
        case loaded of
          Left err -> expectationFailure (show err)
          Right value -> do
            let reloadedAttempt = currentAttempt (rightOrFail (getTask sampleTaskId value))
            attemptId reloadedAttempt `shouldBe` sampleAttemptId
            attemptState reloadedAttempt `shouldBe` Succeeded
        closePersistence finalPersistence

    it "reconciles a running task to cancelled when no live runner exists after restart" $
      withSystemTempDirectory "home-agents-runner" $ \directory -> do
        fake <- writeFakePi directory "exit 0"
        store <- newTaskStore
        atomically $ do
          current <- readTVar store
          case applyTaskEvent t0 sampleTaskId Dispatch current of
            Left err -> error (show err)
            Right dispatched ->
              case applyTaskEvent t1 sampleTaskId AgentReady dispatched of
                Left err -> error (show err)
                Right running -> writeTVar store running
        runner <- newRunner (testRunnerConfig directory fake 5) store
        cancelTask runner sampleTaskId `shouldReturn` Right ()
        attempt <- currentAttemptIO store sampleTaskId
        attemptState attempt `shouldBe` Cancelled

    it "cancels a queued task loaded from a restarted database" $
      withSystemTempDirectory "home-agents-runner" $ \directory -> do
        fake <- writeFakePi directory "exit 0"
        let databasePath = directory </> "state.db"
        opened <- openPersistence databasePath
        persistence <- either (\err -> expectationFailure (show err) >> fail "unreachable") pure opened
        persistTask persistence sampleTask `shouldReturn` Right ()
        closePersistence persistence

        reopened <- openPersistence databasePath
        restarted <- either (\err -> expectationFailure (show err) >> fail "unreachable") pure reopened
        loaded <- loadPersistedStore restarted
        store <- newTVarIO (either (error . show) id loaded)
        reconcileStartup restarted store `shouldReturn` Right []
        runner <- newRunnerWithPersistence (Just restarted) (testRunnerConfig directory fake 5) store
        cancelTask runner sampleTaskId `shouldReturn` Right ()
        attempt <- currentAttemptIO store sampleTaskId
        attemptState attempt `shouldBe` Cancelled
        closePersistence restarted

        final <- openPersistence databasePath
        finalPersistence <- either (\err -> expectationFailure (show err) >> fail "unreachable") pure final
        finalLoaded <- loadPersistedStore finalPersistence
        attemptState (currentAttempt (rightOrFail (getTask sampleTaskId (rightOrFail finalLoaded)))) `shouldBe` Cancelled
        closePersistence finalPersistence

    it "refuses to stop a container target through the local stop seam" $ do
      let target = RunnerTarget "task-1" (pure (ExitFailure 1)) (ContainerProcess "container-1")
      localStop 0 target
        `shouldThrow` (\err -> isUserError err && ioeGetErrorString err == "localStop cannot stop a container target")

    it "does not wait the grace period when the process group is already gone" $
      withSystemTempDirectory "home-agents-runner" $ \directory -> do
        fake <- writeFakePi directory $ unlines ["sleep 0.05", "exit 0"]
        store <- newTaskStore
        let config = (testRunnerConfig directory fake 5) { runnerTermGraceSeconds = 2 }
        runner <- newRunner config store
        launchTask runner sampleTaskId sampleAttemptId directory sampleSpec
          `shouldReturn` Right ()
        result <- timeout 1500000 (waitForTerminal store sampleTaskId)
        result `shouldBe` Just Succeeded

    it "rejects a missing working directory without starting" $
      withSystemTempDirectory "home-agents-runner" $ \directory -> do
        fake <- writeFakePi directory "exit 0"
        store <- newTaskStore
        called <- newIORef False
        let spawn :: RunnerSpawn
            spawn _ _ _ = writeIORef called True >> pure (Left "spawn should not run")
            config = (testRunnerConfig directory fake 5) { runnerSpawn = spawn }
        runner <- newRunner config store
        let missing = directory </> "missing"
        result <- launchTask runner sampleTaskId sampleAttemptId missing sampleSpec
        case result of
          Left (RunnerInvalidWorkingDirectory path _) -> path `shouldBe` missing
          other -> expectationFailure (show other)
        readIORef called `shouldReturn` False
        attempt <- currentAttemptIO store sampleTaskId
        attemptState attempt `shouldBe` Queued

    it "rejects unsupported cpu and memory resources before spawning" $
      withSystemTempDirectory "home-agents-runner" $ \directory -> do
        fake <- writeFakePi directory "exit 0"
        store <- newTaskStore
        called <- newIORef False
        let spawn :: RunnerSpawn
            spawn _ _ _ = writeIORef called True >> pure (Left "spawn should not run")
            config = (testRunnerConfig directory fake 5) { runnerSpawn = spawn }
            unsupported = sampleSpec {taskResources = Just (Resources (Just 1) Nothing Nothing)}
        runner <- newRunner config store
        launchTask runner sampleTaskId sampleAttemptId directory unsupported
          `shouldReturn` Left (RunnerUnsupportedResources sampleTaskId "resources cpu and memory_mib are not supported")
        readIORef called `shouldReturn` False
        attempt <- currentAttemptIO store sampleTaskId
        attemptState attempt `shouldBe` Queued

    it "rejects a working directory that escapes through a symlink" $
      withSystemTempDirectory "home-agents-runner" $ \directory -> do
        let workspace = directory </> "workspace"
            outside = directory </> "outside"
            link = workspace </> "link"
        createDirectory workspace
        createDirectory outside
        createDirectoryLink outside link
        fake <- writeFakePi directory "exit 0"
        store <- newTaskStore
        called <- newIORef False
        let spawn :: RunnerSpawn
            spawn _ _ _ = writeIORef called True >> pure (Left "spawn should not run")
            config = (testRunnerConfig directory fake 5) { runnerSpawn = spawn, runnerWorkspaceRoot = workspace }
        runner <- newRunner config store
        result <- launchTask runner sampleTaskId sampleAttemptId link sampleSpec
        case result of
          Left (RunnerInvalidWorkingDirectory path _) -> path `shouldBe` link
          other -> expectationFailure (show other)
        readIORef called `shouldReturn` False

    it "passes the canonical working directory to spawn" $
      withSystemTempDirectory "home-agents-runner" $ \directory -> do
        let root = directory </> "workspace"
            real = root </> "real"
            link = root </> "link"
        createDirectoryIfMissing True real
        createDirectoryLink real link
        store <- newTaskStore
        seen <- newIORef Nothing
        let spawn :: RunnerSpawn
            spawn _ cwd _ = writeIORef seen (Just cwd) >> pure (Left "stop after recording")
            config = (testRunnerConfig directory "unused" 5) { runnerSpawn = spawn, runnerWorkspaceRoot = root }
        runner <- newRunner config store
        launchTask runner sampleTaskId sampleAttemptId link sampleSpec
          `shouldReturn` Right ()
        _ <- waitForTerminal store sampleTaskId
        canonical <- canonicalizePath real
        readIORef seen `shouldReturn` Just canonical

    it "logs a spawn failure reason" $
      withSystemTempDirectory "home-agents-runner" $ \directory -> do
        store <- newTaskStore
        let spawn :: RunnerSpawn
            spawn _ _ _ = pure (Left "spawn exploded")
            config = (testRunnerConfig directory "unused" 5) { runnerSpawn = spawn }
        runner <- newRunner config store
        launchTask runner sampleTaskId sampleAttemptId directory sampleSpec
          `shouldReturn` Right ()
        state <- waitForTerminal store sampleTaskId
        state `shouldBe` Failed
        stored <- readTVarIO store
        case logsFor sampleTaskId stored of
          Left err -> expectationFailure (show err)
          Right logs ->
            logs `shouldSatisfy` any (T.isInfixOf "spawn exploded" . logMessage)

    it "fails the task when the Pi executable cannot start" $
      withSystemTempDirectory "home-agents-runner" $ \directory -> do
        store <- newTaskStore
        let missingPi = directory </> "missing-pi"
        runner <- newRunner (testRunnerConfig directory missingPi 5) store
        launchTask runner sampleTaskId sampleAttemptId directory sampleSpec
          `shouldReturn` Right ()
        state <- waitForTerminal store sampleTaskId
        state `shouldBe` Failed
        stored <- readTVarIO store
        case logsFor sampleTaskId stored of
          Left err -> expectationFailure (show err)
          Right logs ->
            logs `shouldSatisfy` any (\entry -> "runner spawn failed:" `T.isInfixOf` logMessage entry && T.pack missingPi `T.isInfixOf` logMessage entry)

    it "does not pass host secrets to the fake Pi" $
      withSystemTempDirectory "home-agents-runner" $ \directory -> do
        let secret = "home-agents-secret-value"
        fake <- writeFakePi directory $ unlines
          [ "if [ -n \"$HOME_AGENTS_TEST_SECRET\" ]; then echo LEAK; else echo SAFE; fi"
          , "exit 0"
          ]
        store <- newTaskStore
        runner <- newRunner (testRunnerConfig directory fake 5) store
        setEnv "HOME_AGENTS_TEST_SECRET" secret
        (do
           launchTask runner sampleTaskId sampleAttemptId directory sampleSpec
             `shouldReturn` Right ()
           state <- waitForTerminal store sampleTaskId
           state `shouldBe` Succeeded
           stored <- readTVarIO store
           case logsFor sampleTaskId stored of
             Left err -> expectationFailure (show err)
             Right entries -> do
               entries `shouldSatisfy` (not . null)
               entries `shouldSatisfy` any (T.isInfixOf "SAFE" . logMessage)
               entries `shouldSatisfy` all (not . T.isInfixOf "LEAK" . logMessage)
          )
          `finally` unsetEnv "HOME_AGENTS_TEST_SECRET"

    it "passes the GitHub credential reference to the fake Pi" $
      withSystemTempDirectory "home-agents-runner" $ \directory -> do
        previous <- lookupEnv "AGENT_GH_OP_REF"
        fake <- writeFakePi directory $ unlines
          [ "printf '%s\\n' \"$AGENT_GH_OP_REF\""
          , "exit 0"
          ]
        store <- newTaskStore
        runner <- newRunner (testRunnerConfig directory fake 5) store
        setEnv "AGENT_GH_OP_REF" "op://test/agent"
        (do
           launchTask runner sampleTaskId sampleAttemptId directory sampleSpec
             `shouldReturn` Right ()
           state <- waitForTerminal store sampleTaskId
           state `shouldBe` Succeeded
           stored <- readTVarIO store
           case logsFor sampleTaskId stored of
             Left err -> expectationFailure (show err)
             Right entries -> entries `shouldSatisfy` any (T.isInfixOf "op://test/agent" . logMessage)
          )
          `finally` restoreAgentRef previous

    it "does not pass a raw GitHub credential value to the fake Pi" $
      withSystemTempDirectory "home-agents-runner" $ \directory -> do
        fake <- writeFakePi directory $ unlines
          [ "if [ \"${AGENT_GH_OP_REF+x}\" = x ]; then exit 1; fi"
          , "exit 0"
          ]
        bracket
          (do
             previous <- lookupEnv "AGENT_GH_OP_REF"
             setEnv "AGENT_GH_OP_REF" "ghp_raw_secret_value"
             pure previous
          )
          (\previous -> restoreAgentRef previous)
          (\_ -> do
             store <- newTaskStore
             runner <- newRunner (testRunnerConfig directory fake 5) store
             launchTask runner sampleTaskId sampleAttemptId directory sampleSpec
               `shouldReturn` Right ()
             waitForTerminal store sampleTaskId `shouldReturn` Succeeded
          )

    it "builds per-task Pi session arguments" $
      piArgumentsWithSession "default/model" "/sessions" sampleTaskId sampleSpec
        `shouldBe` [ "--mode"
                   , "json"
                   , "--session-dir"
                   , "/sessions/task-1"
                   , "--session-id"
                   , "task-1"
                   , "--model"
                   , "default/model"
                   ]

    it "reuses the task Pi session across a resumed attempt" $
      withSystemTempDirectory "home-agents-runner-session" $ \directory -> do
        let sessionRoot = directory </> "sessions"
            argsPath = directory </> "args"
        fake <- writeFakePi directory $ unlines
          [ "all_args=\"$*\""
          , "for arg in \"$@\"; do case \"$arg\" in @*) prompt_file=\"${arg#@}\";; esac; done"
          , "if [ -n \"${prompt_file:-}\" ] && [ -f \"$prompt_file\" ]; then all_args=\"$all_args $(cat \"$prompt_file\")\"; fi"
          , "printf '%s\\n' \"$all_args\" >> " <> shellQuote argsPath
          , "session=''"
          , "while [ \"$#\" -gt 0 ]; do"
          , "  case \"$1\" in"
          , "    --session-dir) session=\"$2\"; shift 2 ;;"
          , "    *) shift ;;"
          , "  esac"
          , "done"
          , "if [ -n \"$session\" ]; then"
          , "  mkdir -p \"$session\""
          , "  : > \"$session/session.jsonl\""
          , "fi"
          , "exit 0"
          ]
        store <- newTaskStore
        let config =
              (testRunnerConfig directory fake 5)
                { runnerSpawn = localSpawnWithSession fake sessionRoot (piArgumentsWithSession "test/model" sessionRoot)
                , runnerSessionRoot = Just sessionRoot
                , runnerResumeSupported = True
                }
        runner <- newRunner config store
        launchTask runner sampleTaskId sampleAttemptId directory sampleSpec
          `shouldReturn` Right ()
        waitForTerminal store sampleTaskId `shouldReturn` Succeeded
        waitForRunnerIdle runner sampleTaskId
        atomically $ do
          current <- readTVar store
          case resumeTask t2 sampleTaskId sampleAttemptId2 current of
            Left err -> error (show err)
            Right updated -> writeTVar store updated
        launchTask runner sampleTaskId sampleAttemptId2 directory (sampleSpec { taskPrompt = "Continue the previous task from where it stopped." })
          `shouldReturn` Right ()
        waitForTerminal store sampleTaskId `shouldReturn` Succeeded
        args <- lines <$> readFile argsPath
        length args `shouldBe` 2
        case args of
          [firstArgs, secondArgs] -> do
            firstArgs `shouldSatisfy` isInfixOf ("--session-dir " <> sessionRoot </> "task-1")
            firstArgs `shouldSatisfy` isInfixOf "--session-id task-1"
            secondArgs `shouldSatisfy` isInfixOf ("--session-dir " <> sessionRoot </> "task-1")
            secondArgs `shouldSatisfy` isInfixOf "--session-id task-1"
            secondArgs `shouldSatisfy` isInfixOf "Continue the previous task from where it stopped."
          _ -> expectationFailure (show args)
        doesFileExist (sessionRoot </> "task-1" </> "session.jsonl") `shouldReturn` True
        status <- getFileStatus (sessionRoot </> "task-1")
        fileMode status .&. 0o777 `shouldBe` 0o700

    it "adopts an already started container target" $
      withSystemTempDirectory "home-agents-runner-adopt" $ \directory -> do
        store <- newTaskStore
        let config = (testRunnerConfig directory "unused" 5) { runnerStop = \_ _ -> pure () }
            target = RunnerTarget "task-1" (pure ExitSuccess) (ContainerProcess "container-1")
        runner <- newRunner config store
        adoptTask runner sampleTaskId sampleAttemptId directory sampleSpec target `shouldReturn` Right ()
        waitForTerminal store sampleTaskId `shouldReturn` Succeeded

    it "rejects adoption with unsupported resources and releases no slot" $
      withSystemTempDirectory "home-agents-runner-adopt-resources" $ \directory -> do
        fake <- writeFakePi directory "exit 0"
        store <- newTaskStore
        stops <- newIORef (0 :: Int)
        let config =
              (testRunnerConfig directory fake 5)
                { runnerMaxConcurrency = 1
                , runnerStop = \_ _ -> modifyIORef' stops (+ 1)
                }
            target = RunnerTarget "task-1" (pure ExitSuccess) (ContainerProcess "container-1")
            unsupported = sampleSpec {taskResources = Just (Resources Nothing (Just 128) Nothing)}
        runner <- newRunner config store
        adoptTask runner sampleTaskId sampleAttemptId directory unsupported target
          `shouldReturn` Left (RunnerUnsupportedResources sampleTaskId "resources cpu and memory_mib are not supported")
        readIORef stops `shouldReturn` 1
        launchTask runner sampleTaskId sampleAttemptId directory sampleSpec `shouldReturn` Right ()
        waitForTerminal store sampleTaskId `shouldReturn` Succeeded

    it "does not release an unheld slot when adoption is rejected" $
      withSystemTempDirectory "home-agents-runner-adopt-slot" $ \directory -> do
        store <- newTaskStore
        stops <- newIORef (0 :: Int)
        slotWaits <- newIORef (0 :: Int)
        bWaiting <- newEmptyMVar
        acquired <- newEmptyMVar
        releaseWaiter <- newEmptyMVar
        finished <- newEmptyMVar
        let slotWait = do
              n <- atomicModifyIORef' slotWaits (\value -> (value + 1, value + 1))
              when (n == 2) (void (tryPutMVar bWaiting ()))
            config =
              (testRunnerConfig directory "unused" 5)
                { runnerMaxConcurrency = 1
                , runnerStop = \_ _ -> modifyIORef' stops (+ 1)
                , runnerSlotWaitHook = Just slotWait
                }
            target = RunnerTarget "task-1" (pure ExitSuccess) (ContainerProcess "container-1")
            unsupported = sampleSpec {taskResources = Just (Resources Nothing (Just 128) Nothing)}
        runner <- newRunner config store
        adoptTask runner sampleTaskId sampleAttemptId directory unsupported target
          `shouldReturn` Left (RunnerUnsupportedResources sampleTaskId "resources cpu and memory_mib are not supported")
        readIORef stops `shouldReturn` 1
        timeout 3000000 (acquireRunnerSlot runner) `shouldReturn` Just ()
        aHeld <- newIORef True
        waiter <-
          forkFinally
            ( bracket_
                (acquireRunnerSlot runner)
                (releaseRunnerSlot runner)
                (putMVar acquired () >> takeMVar releaseWaiter)
            )
            (\_ -> putMVar finished ())
        let releaseA = do
              held <- atomicModifyIORef' aHeld (\value -> (False, value))
              when held (releaseRunnerSlot runner)
            waitBlocked thread = do
              status <- threadStatus thread
              case status of
                ThreadBlocked BlockedOnMVar -> pure ()
                _ -> threadDelay 10000 >> waitBlocked thread
            cleanup = do
              void (try (killThread waiter) :: IO (Either SomeException ()))
              releaseA
        (do
            timeout 3000000 (takeMVar bWaiting) `shouldReturn` Just ()
            timeout 3000000 (waitBlocked waiter) `shouldReturn` Just ()
            tryReadMVar acquired `shouldReturn` Nothing
            releaseA
            timeout 3000000 (takeMVar acquired) `shouldReturn` Just ()
            putMVar releaseWaiter ()
            timeout 3000000 (takeMVar finished) `shouldReturn` Just ()
          )
          `finally` cleanup

    it "reports adoption stopped after a pre-worker exception" $
      withSystemTempDirectory "home-agents-runner-adopt-exception" $ \directory -> do
        let logFile = directory </> "logs" </> "tasks" </> "task-1" </> "events.jsonl"
            next = rightOrFail (mkAttemptId "attempt-next")
            base = rightOrFail (insertTask sampleTask emptyStore)
            dispatched = rightOrFail (applyTaskEvent t1 sampleTaskId Dispatch base)
            ready = rightOrFail (applyTaskEvent t1 sampleTaskId AgentReady dispatched)
            terminalStore = rightOrFail (applyTaskEvent t2 sampleTaskId Complete ready)
            storeValue = rightOrFail (resumeTaskExpectedPending t2 sampleTaskId sampleAttemptId next terminalStore)
        createDirectoryIfMissing True (takeDirectory logFile)
        writeFile logFile ""
        setFileMode logFile 0o000
        store <- newTVarIO storeValue
        stops <- newIORef (0 :: Int)
        let config =
              (testRunnerConfig directory "unused" 5)
                { runnerLogRoot = directory </> "logs"
                , runnerStop = \_ _ -> modifyIORef' stops (+ 1)
                }
            target = RunnerTarget "task-1" (pure ExitSuccess) (ContainerProcess "container-1")
        runner <- newRunner config store
        result <- adoptTaskReserved runner sampleTaskId next directory sampleSpec target
        result `shouldSatisfy` isLeft
        readIORef stops `shouldReturn` 1

    it "stops an adopted target when the runner rejects it" $
      withSystemTempDirectory "home-agents-runner-adopt-failure" $ \directory -> do
        store <- newTVarIO (rightOrFail updateToSucceeded)
        stops <- newIORef (0 :: Int)
        let config = (testRunnerConfig directory "unused" 5) { runnerStop = \_ _ -> modifyIORef' stops (+ 1) }
            target = RunnerTarget "task-1" (pure ExitSuccess) (ContainerProcess "container-1")
        runner <- newRunner config store
        adoptTask runner sampleTaskId sampleAttemptId directory sampleSpec target `shouldReturn` Left (RunnerTaskNotQueued Succeeded)
        readIORef stops `shouldReturn` 1

    it "stops an adopted target that leaves the queue before dispatch" $
      withSystemTempDirectory "home-agents-runner-adopt-queue" $ \directory -> do
        fake <- writeFakePi directory (unlines ["touch ready", "while :; do sleep 1; done"])
        store <- newTaskStore
        insertTaskIO store runnerTask
        stops <- newIORef (0 :: Int)
        let config =
              (testRunnerConfig directory fake 5)
                { runnerMaxConcurrency = 1
                , runnerStop = \grace target ->
                    if runnerTargetId target == "task-2"
                      then modifyIORef' stops (+ 1)
                      else localStop grace target
                }
            target = RunnerTarget "task-2" (pure ExitSuccess) (ContainerProcess "container-2")
        runner <- newRunner config store
        launchTask runner sampleTaskId sampleAttemptId directory sampleSpec `shouldReturn` Right ()
        waitForFile (directory </> "ready")
        adoptTask runner runnerTaskId runnerAttemptId directory sampleSpec target `shouldReturn` Right ()
        cancelTask runner runnerTaskId `shouldReturn` Right ()
        cancelTask runner sampleTaskId `shouldReturn` Right ()
        let waitForStop = do
              count <- readIORef stops
              if count >= 1 then pure () else threadDelay 10000 >> waitForStop
        timeout 3000000 waitForStop `shouldReturn` Just ()
        readIORef stops `shouldReturn` 1

    it "does not release an unacquired slot when a waiter is cancelled" $
      withSystemTempDirectory "home-agents-runner-slot" $ \directory -> do
        store <- newTaskStore
        calls <- newIORef (0 :: Int)
        entered <- newEmptyMVar
        nextEntered <- newEmptyMVar
        let hook = do
              n <- atomicModifyIORef' calls (\value -> (value + 1, value + 1))
              when (n == 2) (putMVar entered ())
              when (n == 3) (putMVar nextEntered ())
            config = (testRunnerConfig directory "unused" 5) { runnerMaxConcurrency = 1, runnerSlotWaitHook = Just hook }
        runner <- newRunner config store
        acquireRunnerSlot runner
        let waitBlocked thread = do
              status <- threadStatus thread
              case status of
                ThreadBlocked BlockedOnMVar -> pure ()
                _ -> threadDelay 10000 >> waitBlocked thread
        waiter <- newEmptyMVar
        waiterDone <- newEmptyMVar
        waiterThread <- forkFinally (acquireRunnerSlot runner >> putMVar waiter ()) (\_ -> putMVar waiterDone ())
        timeout 3000000 (takeMVar entered) `shouldReturn` Just ()
        timeout 3000000 (waitBlocked waiterThread) `shouldReturn` Just ()
        killThread waiterThread
        timeout 3000000 (takeMVar waiterDone) `shouldReturn` Just ()
        next <- newEmptyMVar
        nextThread <- forkIO (acquireRunnerSlot runner >> putMVar next ())
        timeout 3000000 (takeMVar nextEntered) `shouldReturn` Just ()
        timeout 3000000 (waitBlocked nextThread) `shouldReturn` Just ()
        tryReadMVar next `shouldReturn` Nothing
        releaseRunnerSlot runner
        timeout 3000000 (takeMVar next) `shouldReturn` Just ()
        releaseRunnerSlot runner

    it "preserves a pending resume attempt across shutdown" $
      withSystemTempDirectory "home-agents-runner-shutdown-resume" $ \directory -> do
        let storeValue = rightOrFail (setAttemptStep t0 sampleTaskId (Just resumeLaunchStep) (rightOrFail (insertTask sampleTask emptyStore)))
        store <- newTVarIO storeValue
        let config =
              (testRunnerConfig directory "unused" 5)
                { runnerResumeStatus = Just (\_ -> pure (Right (Just 1)))
                , runnerResumeClaim = Just (\_ _ _ -> pure (Right Claimed))
                , runnerResumeStart = Just (\_ _ _ _ _ -> pure (Left "not_used"))
                }
        runner <- newRunner config store
        cancelAllTasks runner
        current <- readTVarIO store
        case getTask sampleTaskId current of
          Left err -> expectationFailure (show err)
          Right task -> do
            attemptState (currentAttempt task) `shouldBe` Queued
            attemptStep (currentAttempt task) `shouldBe` Just resumeLaunchStep

    it "cancels a local pending resume when helper hooks are partial" $
      withSystemTempDirectory "home-agents-runner-shutdown-partial" $ \directory -> do
        let storeValue = rightOrFail (setAttemptStep t0 sampleTaskId (Just resumeLaunchStep) (rightOrFail (insertTask sampleTask emptyStore)))
            config = (testRunnerConfig directory "unused" 5) { runnerResumeStart = Just (\_ _ _ _ _ -> pure (Left "not_used")) }
        store <- newTVarIO storeValue
        runner <- newRunner config store
        cancelAllTasks runner
        current <- readTVarIO store
        case getTask sampleTaskId current of
          Left err -> expectationFailure (show err)
          Right task -> attemptState (currentAttempt task) `shouldBe` Cancelled

    it "rejects cancellation of an unresolved helper resume" $
      withSystemTempDirectory "home-agents-runner-cancel-helper-resume" $ \directory -> do
        let storeValue = rightOrFail (setAttemptStep t0 sampleTaskId (Just resumeLaunchStep) (rightOrFail (insertTask sampleTask emptyStore)))
            config =
              (testRunnerConfig directory "unused" 5)
                { runnerResumeStatus = Just (\_ -> pure (Right (Just 1)))
                , runnerResumeClaim = Just (\_ _ _ -> pure (Right Claimed))
                , runnerResumeStart = Just (\_ _ _ _ _ -> pure (Left "not_used"))
                }
        store <- newTVarIO storeValue
        runner <- newRunner config store
        cancelTask runner sampleTaskId `shouldReturn` Left (RunnerTaskNotCancellable sampleAttemptId Queued)
        current <- readTVarIO store
        case getTask sampleTaskId current of
          Left err -> expectationFailure (show err)
          Right task -> do
            attemptState (currentAttempt task) `shouldBe` Queued
            attemptStep (currentAttempt task) `shouldBe` Just resumeLaunchStep

    it "still cancels a local queued resume" $
      withSystemTempDirectory "home-agents-runner-cancel-local-resume" $ \directory -> do
        let storeValue = rightOrFail (setAttemptStep t0 sampleTaskId (Just resumeLaunchStep) (rightOrFail (insertTask sampleTask emptyStore)))
        store <- newTVarIO storeValue
        runner <- newRunner (testRunnerConfig directory "unused" 5) store
        cancelTask runner sampleTaskId `shouldReturn` Right ()
        current <- readTVarIO store
        case getTask sampleTaskId current of
          Left err -> expectationFailure (show err)
          Right task -> attemptState (currentAttempt task) `shouldBe` Cancelled

    it "runs a fake Pi process to success" $
      withSystemTempDirectory "home-agents-runner" $ \directory -> do
        fake <- writeFakePi directory $ unlines
          [ "printf '%s\\n' '{\"type\":\"message\"}'"
          , "exit 0"
          ]
        store <- newTaskStore
        runner <- newRunner (testRunnerConfig directory fake 5) store
        launchTask runner sampleTaskId sampleAttemptId directory sampleSpec
          `shouldReturn` Right ()
        state <- waitForTerminal store sampleTaskId
        state `shouldBe` Succeeded
        attempt <- currentAttemptIO store sampleTaskId
        attemptExitCode attempt `shouldBe` Just 0
        stored <- readTVarIO store
        case logsFor sampleTaskId stored of
          Left err -> expectationFailure (show err)
          Right entries -> entries `shouldSatisfy` (not . null)
        persisted <- readLogEntries (taskLogPath (directory </> "logs") sampleTaskId)
        case persisted of
          Left err -> expectationFailure (show err)
          Right entries -> entries `shouldSatisfy` (not . null)

    it "redacts image payloads from Pi event logs" $
      withSystemTempDirectory "home-agents-runner-redact" $ \directory -> do
        fake <- writeFakePi directory $ unlines
          [ "printf '%s\\n' '{\"type\":\"message_end\",\"message\":{\"role\":\"user\",\"content\":[{\"type\":\"image\",\"mimeType\":\"image/png\",\"data\":\"QUJDREVGRw==\"}]}}'"
          , "exit 0"
          ]
        store <- newTaskStore
        runner <- newRunner (testRunnerConfig directory fake 5) store
        launchTask runner sampleTaskId sampleAttemptId directory sampleSpec
          `shouldReturn` Right ()
        state <- waitForTerminal store sampleTaskId
        state `shouldBe` Succeeded
        stored <- readTVarIO store
        case logsFor sampleTaskId stored of
          Left err -> expectationFailure (show err)
          Right entries -> do
            let messages = map logMessage entries
            messages `shouldSatisfy` any (T.isInfixOf "image_payload")
            messages `shouldSatisfy` all (not . T.isInfixOf "QUJDREVGRw==")

    it "redacts prefixed and nested unicode-escaped image payloads" $
      withSystemTempDirectory "home-agents-runner-redact-nested" $ \directory -> do
        fake <- writeFakePi directory $ unlines
          [ "cat <<'EOF'"
          , "ERROR: {\"data\":\"UFJFRklY\",\"mimeType\":\"image/png\"}"
          , "EOF"
          , "cat <<'EOF'"
          , "{\"message\":\"ERROR: {\\\"d\\\\u0061ta\\\":\\\"TkVTVEVE\\\",\\\"mimeType\\\":\\\"image/png\\\"} request_id=123\"}"
          , "EOF"
          , "cat <<'EOF'"
          , "{\"prompt\":\"\\u3053\\u3093\"}"
          , "EOF"
          , "exit 0"
          ]
        store <- newTaskStore
        runner <- newRunner (testRunnerConfig directory fake 5) store
        launchTask runner sampleTaskId sampleAttemptId directory sampleSpec
          `shouldReturn` Right ()
        state <- waitForTerminal store sampleTaskId
        state `shouldBe` Succeeded
        stored <- readTVarIO store
        case logsFor sampleTaskId stored of
          Left err -> expectationFailure (show err)
          Right entries -> do
            let messages = map logMessage entries
            messages `shouldSatisfy` any (T.isInfixOf "image_payload")
            messages `shouldSatisfy` all (not . T.isInfixOf "UFJFRklY")
            messages `shouldSatisfy` all (not . T.isInfixOf "TkVTVEVE")
            messages `shouldSatisfy` any (T.isInfixOf "\\u3053")

    it "continues the persisted log sequence across a new runner" $
      withSystemTempDirectory "home-agents-runner" $ \directory -> do
        let logPath = taskLogPath (directory </> "logs") sampleTaskId
            first = LogEntry 1 t0 AgentStream InfoLevel "first"
            second = LogEntry 2 t1 RunnerStream InfoLevel "second"
        mapM_ (appendTestLog logPath) [first, second]
        fake <- writeFakePi directory $ unlines
          [ "printf '%s\\n' '{\"type\":\"message\"}'"
          , "exit 0"
          ]
        store <- newTaskStore
        runner <- newRunner (testRunnerConfig directory fake 5) store
        launchTask runner sampleTaskId sampleAttemptId directory sampleSpec
          `shouldReturn` Right ()
        state <- waitForTerminal store sampleTaskId
        state `shouldBe` Succeeded
        persisted <- readLogEntries logPath
        case persisted of
          Left err -> expectationFailure (show err)
          Right entries -> map logSeq entries `shouldBe` [1, 2, 3]

    it "accepts invalid UTF-8 in output" $
      withSystemTempDirectory "home-agents-runner" $ \directory -> do
        fake <- writeFakePi directory $ unlines
          [ "printf '\\377\\n'"
          , "exit 0"
          ]
        store <- newTaskStore
        runner <- newRunner (testRunnerConfig directory fake 5) store
        launchTask runner sampleTaskId sampleAttemptId directory sampleSpec
          `shouldReturn` Right ()
        state <- waitForTerminal store sampleTaskId
        state `shouldBe` Succeeded
        stored <- readTVarIO store
        case logsFor sampleTaskId stored of
          Left err -> expectationFailure (show err)
          Right logs ->
            logs `shouldSatisfy` any (T.any (== '\xFFFD') . logMessage)

    it "skips blank lines and keeps UTF-8 at the line limit" $
      withSystemTempDirectory "home-agents-runner" $ \directory -> do
        fake <- writeFakePi directory $ unlines
          [ "yes a | tr -d '\\n' | head -c 300000"
          , "echo"
          , "yes a | tr -d '\\n' | head -c 65535"
          , "printf 'あ\\n'"
          , "echo tail"
          , "exit 0"
          ]
        store <- newTaskStore
        runner <- newRunner (testRunnerConfig directory fake 5) store
        launchTask runner sampleTaskId sampleAttemptId directory sampleSpec
          `shouldReturn` Right ()
        state <- waitForTerminal store sampleTaskId
        state `shouldBe` Succeeded
        stored <- readTVarIO store
        case logsFor sampleTaskId stored of
          Left err -> expectationFailure (show err)
          Right logs -> do
            let messages = map logMessage logs
            ("tail" `elem` messages) `shouldBe` True
            (any (\message -> T.length message == 65536 && T.last message == 'あ') messages)
              `shouldBe` True
            (any T.null messages) `shouldBe` False

    it "completes after a delay" $
      withSystemTempDirectory "home-agents-runner" $ \directory -> do
        fake <- writeFakePi directory $ unlines
          [ "sleep 0.3"
          , "printf '%s\\n' '{\"type\":\"message\"}'"
          , "exit 0"
          ]
        store <- newTaskStore
        runner <- newRunner (testRunnerConfig directory fake 5) store
        launchTask runner sampleTaskId sampleAttemptId directory sampleSpec
          `shouldReturn` Right ()
        state <- waitForTerminal store sampleTaskId
        state `shouldBe` Succeeded

    it "records an abnormal exit" $
      withSystemTempDirectory "home-agents-runner" $ \directory -> do
        fake <- writeFakePi directory "exit 7"
        store <- newTaskStore
        runner <- newRunner (testRunnerConfig directory fake 5) store
        launchTask runner sampleTaskId sampleAttemptId directory sampleSpec
          `shouldReturn` Right ()
        state <- waitForTerminal store sampleTaskId
        state `shouldBe` Failed
        attempt <- currentAttemptIO store sampleTaskId
        attemptReason attempt `shouldBe` Just AgentError
        attemptExitCode attempt `shouldBe` Just 7

    it "cancels a running fake Pi and force-kills a child that ignores SIGTERM" $
      withSystemTempDirectory "home-agents-runner" $ \directory -> do
        let ready = directory </> "ready"
            pidFile = directory </> "child.pid"
        fake <- writeFakePi directory $ unlines
          [ "trap '' TERM"
          , "(trap '' TERM; touch ready; exec sleep 30) &"
          , "echo $! > child.pid.tmp"
          , "mv child.pid.tmp child.pid"
          , "wait"
          ]
        store <- newTaskStore
        runner <- newRunner (testRunnerConfig directory fake 5) store
        launchTask runner sampleTaskId sampleAttemptId directory sampleSpec
          `shouldReturn` Right ()
        _ <- waitForRunning store sampleTaskId
        waitForFile ready
        waitForFile pidFile
        pidText <- readFile pidFile
        let childPid = readMaybe (takeWhile (/= '\n') pidText) :: Maybe Int
        childPid `shouldSatisfy` maybe False (const True)
        cancelTask runner sampleTaskId `shouldReturn` Right ()
        state <- waitForTerminal store sampleTaskId
        state `shouldBe` Cancelled
        case childPid of
          Just pid -> waitForProcessGone pid
          Nothing -> pure ()

    it "times out and kills the process group" $
      withSystemTempDirectory "home-agents-runner" $ \directory -> do
        let marker = directory </> "timed-out"
        fake <- writeFakePi directory $ unlines
          [ "sleep 5"
          , "touch " ++ marker
          ]
        store <- newTaskStore
        runner <- newRunner (testRunnerConfig directory fake 1) store
        launchTask runner sampleTaskId sampleAttemptId directory sampleSpec
          `shouldReturn` Right ()
        state <- waitForTerminal store sampleTaskId
        state `shouldBe` Failed
        attempt <- currentAttemptIO store sampleTaskId
        attemptReason attempt `shouldBe` Just Timeout
        doesFileExist marker `shouldReturn` False

    it "stops an inherited-stdout child and reuses the slot" $
      withSystemTempDirectory "home-agents-runner" $ \directory -> do
        let ready = directory </> "ready"
            pidFile = directory </> "child.pid"
        fake <- writeFakePi directory $ unlines
          [ "if [ -f once ]; then exit 0; fi"
          , "touch once"
          , "(trap '' TERM; touch ready; exec sleep 30) &"
          , "echo $! > child.pid.tmp"
          , "mv child.pid.tmp child.pid"
          , "while [ ! -f ready ]; do sleep 0.01; done"
          , "exit 0"
          ]
        store <- newTaskStore
        runner <- newRunner ((testRunnerConfig directory fake 5) { runnerMaxConcurrency = 1 }) store
        launchTask runner sampleTaskId sampleAttemptId directory sampleSpec
          `shouldReturn` Right ()
        waitForFile pidFile
        waitForFile ready
        pidText <- readFile pidFile
        let childPid = readMaybe (takeWhile (/= '\n') pidText) :: Maybe Int
        childPid `shouldSatisfy` maybe False (const True)
        firstState <- waitForTerminal store sampleTaskId
        firstState `shouldBe` Succeeded
        case childPid of
          Just pid -> waitForProcessGone pid
          Nothing -> pure ()
        insertTaskIO store runnerTask
        launchTask runner runnerTaskId runnerAttemptId directory sampleSpec
          `shouldReturn` Right ()
        secondState <- waitForTerminal store runnerTaskId
        secondState `shouldBe` Succeeded

    it "keeps a completed stdout reader across a stderr timeout" $
      withSystemTempDirectory "home-agents-runner" $ \directory -> do
        fake <- writeFakePi directory $ unlines
          [ "(exec 1>/dev/null; touch ready; sleep 30) &"
          , "printf '%s\\n' '{\"type\":\"message\"}'"
          , "while [ ! -f ready ]; do sleep 0.01; done"
          , "exit 0"
          ]
        store <- newTaskStore
        runner <- newRunner (testRunnerConfig directory fake 5) store
        launchTask runner sampleTaskId sampleAttemptId directory sampleSpec
          `shouldReturn` Right ()
        state <- waitForTerminal store sampleTaskId
        state `shouldBe` Succeeded

    it "reaps a blocked reader before the writer closes" $ do
      (readFd, writeFd) <- createPipe
      readHandle <- fdToHandle readFd
      writeHandle <- fdToHandle writeFd
      done <- newEmptyMVar
      threadId <- forkFinally
        (hGetLine readHandle >> pure ())
        (\result -> void (tryPutMVar done (either (Left . show) (const (Right ())) result)))
      (do
         waitUntilBlocked threadId
         reaped <- timeout 2000000 (reapReader threadId readHandle done)
         reaped `shouldSatisfy` maybe False (const True)
         hIsClosed readHandle `shouldReturn` True
        )
        `finally` hClose writeHandle

    it "drains heavy output" $
      withSystemTempDirectory "home-agents-runner" $ \directory -> do
        fake <- writeFakePi directory $ unlines
          [ "i=0"
          , "while [ $i -lt 300 ]; do"
          , "  echo '{\"type\":\"line\"}'"
          , "  i=$((i+1))"
          , "done"
          , "exit 0"
          ]
        store <- newTaskStore
        runner <- newRunner (testRunnerConfig directory fake 5) store
        launchTask runner sampleTaskId sampleAttemptId directory sampleSpec
          `shouldReturn` Right ()
        state <- waitForTerminal store sampleTaskId
        state `shouldBe` Succeeded
        stored <- readTVarIO store
        case logsFor sampleTaskId stored of
          Left err -> expectationFailure (show err)
          Right entries -> length entries `shouldSatisfy` (>= 300)

  describe "nspawn resume admission" $ do
    it "records and clears the stop timestamp" $ do
      stopped <- expectRight (stopVerifiedAt t0 1 emptyResumeState)
      resumeStoppedAt stopped `shouldBe` Just t0
      stoppedAgain <- expectRight (stopVerifiedAt t1 1 stopped)
      resumeStoppedAt stoppedAgain `shouldBe` Just t0
      pending <- expectRight (beginStop 1 stopped)
      resumeStoppedAt pending `shouldBe` Just t0
      stoppedWhilePending <- expectRight (stopVerifiedAt t1 1 pending)
      resumeStoppedAt stoppedWhilePending `shouldBe` Just t0
      claimed <- expectRight (claimResume "attempt-a" 1 stopped)
      resumeStoppedAt claimed `shouldBe` Nothing
      started <- expectRight (markStarted "attempt-a" 2 claimed)
      stoppedNext <- expectRight (stopVerifiedAt t1 2 started)
      resumeStoppedAt stoppedNext `shouldBe` Just t1

    it "claims one successor for a stopped generation" $ do
      stopped <- expectRight (stopVerifiedAt t0 1 emptyResumeState)
      claimed <- expectRight (claimResume "attempt-a" 1 stopped)
      claimResume "attempt-b" 1 claimed `shouldBe` Left ResumeAlreadyClaimed
      claimResume "attempt-a" 1 claimed `shouldBe` Left ResumeAlreadyClaimed

    it "rejects a stale generation after a successor runs" $ do
      stopped <- expectRight (stopVerifiedAt t0 1 emptyResumeState)
      claimed <- expectRight (claimResume "attempt-a" 1 stopped)
      started <- expectRight (markStarted "attempt-a" 2 claimed)
      claimResume "attempt-b" 1 started `shouldBe` Left ResumeNotStopped
      stopVerifiedAt t0 1 started `shouldBe` Left ResumeStaleGeneration
      claimResume "attempt-a" 2 started `shouldBe` Left ResumeAlreadyStarted
      stoppedAgain <- expectRight (stopVerifiedAt t0 2 started)
      claimResume "attempt-b" 2 stoppedAgain `shouldSatisfy` isRight

    it "fences an attempt before a delayed claim arrives" $ do
      stopped <- expectRight (stopVerifiedAt t0 1 emptyResumeState)
      let (decision, fenced) = fenceResume "attempt-a" stopped
      decision `shouldBe` FenceInstalled
      claimResume "attempt-a" 1 fenced `shouldBe` Left ResumeFenced
      claimResume "attempt-b" 1 fenced `shouldSatisfy` isRight

    it "reports the recorded phase when a claim wins before the fence" $ do
      stopped <- expectRight (stopVerifiedAt t0 1 emptyResumeState)
      claimed <- expectRight (claimResume "attempt-a" 1 stopped)
      fenceResume "attempt-a" claimed `shouldBe` (FenceObserved Claimed, claimed)
      started <- expectRight (markStarted "attempt-a" 2 claimed)
      fenceResume "attempt-a" started `shouldBe` (FenceObserved Started, started)

    it "keeps an ambiguous stop pending and refuses resume" $ do
      pendingState <- expectRight (beginStop 1 emptyResumeState)
      resumeStopPending pendingState `shouldBe` Just 1
      claimResume "attempt-a" 1 pendingState `shouldBe` Left ResumeStopPending
      retainsGeneration 1 pendingState `shouldBe` True
      blocksDestroy pendingState `shouldBe` True
      beginStop 2 pendingState `shouldBe` Left ResumeStopPending
      stopVerifiedAt t0 2 pendingState `shouldBe` Left ResumeStopPending
      stopped <- expectRight (stopVerifiedAt t0 1 pendingState)
      resumeStopPending stopped `shouldBe` Nothing
      claimResume "attempt-a" 1 stopped `shouldSatisfy` isRight

    it "rejects a different generation while a stop is pending" $
      withSystemTempDirectory "home-agents-resume-pending-generation" $ \directory -> do
        pendingState <- expectRight (beginStop 1 emptyResumeState)
        seeded <- transitionResumeState directory "task-1" (const ((), pendingState))
        seeded `shouldBe` Right ()
        reloaded <- expectRight =<< readResumeState directory "task-1"
        beginStop 2 reloaded `shouldBe` Left ResumeStopPending
        stopVerifiedAt t0 2 reloaded `shouldBe` Left ResumeStopPending
        afterRejected <- expectRight =<< readResumeState directory "task-1"
        resumeStopPending afterRejected `shouldBe` Just 1
        stopVerifiedAt t0 1 reloaded `shouldSatisfy` isRight

    it "reads legacy resume state without a pending stop" $
      withSystemTempDirectory "home-agents-resume-legacy" $ \directory -> do
        createDirectoryIfMissing True (directory </> "state")
        BL.writeFile (resumePath directory "task-1") (BL8.pack "{\"resumeCurrentGeneration\":1,\"resumeStoppedGeneration\":1,\"resumeClaims\":{},\"resumeFences\":[]}")
        state <- readResumeState directory "task-1"
        resumeStopPending (rightOrFail state) `shouldBe` Nothing

    it "retains stopped, claimed, and fenced generations" $ do
      stopped <- expectRight (stopVerifiedAt t0 1 emptyResumeState)
      retainsGeneration 1 stopped `shouldBe` True
      retainsGeneration 2 stopped `shouldBe` False
      blocksDestroy stopped `shouldBe` False
      let (_, fenced) = fenceResume "attempt-a" stopped
      retainsGeneration 1 fenced `shouldBe` True
      blocksDestroy fenced `shouldBe` True
      claimed <- expectRight (claimResume "attempt-b" 1 stopped)
      retainsGeneration 1 claimed `shouldBe` True
      blocksDestroy claimed `shouldBe` True

    it "rejects a claim for the wrong stopped generation" $ do
      stopped <- expectRight (stopVerifiedAt t0 2 emptyResumeState)
      claimResume "attempt-a" 1 stopped `shouldBe` Left ResumeGenerationMismatch

    it "requires a claim before recording a started generation" $ do
      markStarted "attempt-a" 2 emptyResumeState `shouldBe` Left ResumeStartBeforeClaim
      stopped <- expectRight (stopVerifiedAt t0 1 emptyResumeState)
      claimed <- expectRight (claimResume "attempt-a" 1 stopped)
      markStarted "attempt-a" 3 claimed `shouldBe` Left ResumeStartGenerationMismatch

    it "refuses to stop a generation while a claim is active" $ do
      stopped <- expectRight (stopVerifiedAt t0 1 emptyResumeState)
      claimed <- expectRight (claimResume "attempt-a" 1 stopped)
      stopVerifiedAt t0 1 claimed `shouldBe` Left ResumeClaimActive

    it "persists a fence across a reload" $
      withSystemTempDirectory "home-agents-resume-state" $ \directory -> do
        stopped <- expectRight (stopVerifiedAt t0 1 emptyResumeState)
        let (_, fenced) = fenceResume "attempt-a" stopped
        seeded <- transitionResumeState directory "task-1" (const ((), fenced))
        seeded `shouldBe` Right ()
        reloaded <- expectRight =<< readResumeState directory "task-1"
        reloaded `shouldBe` fenced
        claimResume "attempt-a" 1 reloaded `shouldBe` Left ResumeFenced

    it "does not write when an IO preflight rejects" $
      withSystemTempDirectory "home-agents-resume-preflight" $ \directory -> do
        result <- transitionResumeStateIO directory "task-1" (\_ -> pure (Left "preflight")) :: IO (Either String ())
        result `shouldBe` Left "preflight"
        readResumeState directory "task-1" `shouldReturn` Right emptyResumeState

    it "removes persisted resume state" $
      withSystemTempDirectory "home-agents-resume-remove" $ \directory -> do
        stopped <- expectRight (stopVerifiedAt t0 1 emptyResumeState)
        seeded <- transitionResumeState directory "task-1" (const ((), stopped))
        seeded `shouldBe` Right ()
        removeResumeState directory "task-1"
        readResumeState directory "task-1" `shouldReturn` Right emptyResumeState

    it "does not treat an unreadable state path as a fresh task" $
      withSystemTempDirectory "home-agents-resume-state-dir" $ \directory -> do
        createDirectoryIfMissing True (directory </> "state")
        createDirectory (resumePath directory "task-1")
        result <- readResumeState directory "task-1"
        result `shouldSatisfy` isLeft

    it "rejects a persisted state whose stopped generation disagrees with current" $
      withSystemTempDirectory "home-agents-resume-invalid-state" $ \directory -> do
        let invalid = emptyResumeState {resumeCurrentGeneration = Just 8, resumeStoppedGeneration = Just 3}
        createDirectoryIfMissing True (directory </> "state")
        BL.writeFile (resumePath directory "task-1") (encode invalid)
        result <- readResumeState directory "task-1"
        result `shouldSatisfy` isLeft

    it "rejects a persisted claimed generation that is already stopped" $
      withSystemTempDirectory "home-agents-resume-claimed-stopped" $ \directory -> do
        let claim = ResumeClaim "attempt-a" Claimed 1 2
            invalid =
              emptyResumeState
                { resumeCurrentGeneration = Just 2
                , resumeStoppedGeneration = Just 2
                , resumeClaims = Map.fromList [("attempt-a", claim)]
                }
        createDirectoryIfMissing True (directory </> "state")
        BL.writeFile (resumePath directory "task-1") (encode invalid)
        result <- readResumeState directory "task-1"
        result `shouldSatisfy` isLeft

    it "rejects a current generation with no successor claim" $
      withSystemTempDirectory "home-agents-resume-orphan-current" $ \directory -> do
        let invalid = emptyResumeState {resumeCurrentGeneration = Just 2}
        createDirectoryIfMissing True (directory </> "state")
        BL.writeFile (resumePath directory "task-1") (encode invalid)
        result <- readResumeState directory "task-1"
        result `shouldSatisfy` isLeft

    it "rejects two persisted claims for the same stopped generation" $
      withSystemTempDirectory "home-agents-resume-duplicate-successor" $ \directory -> do
        let claim attempt = ResumeClaim attempt Started 1 2
            invalid =
              emptyResumeState
                { resumeCurrentGeneration = Just 2
                , resumeClaims = Map.fromList [("attempt-a", claim "attempt-a"), ("attempt-b", claim "attempt-b")]
                }
        createDirectoryIfMissing True (directory </> "state")
        BL.writeFile (resumePath directory "task-1") (encode invalid)
        result <- readResumeState directory "task-1"
        result `shouldSatisfy` isLeft

    it "serializes a claim and a fence against one task file" $
      withSystemTempDirectory "home-agents-resume-race" $ \directory -> do
        stopped <- expectRight (stopVerifiedAt t0 1 emptyResumeState)
        seeded <- transitionResumeState directory "task-1" (const ((), stopped))
        seeded `shouldBe` Right ()
        start <- newEmptyMVar
        fenceResult <- newEmptyMVar
        claimResult <- newEmptyMVar
        _ <- forkIO $ do
          readMVar start
          putMVar fenceResult =<< transitionResumeState directory "task-1" (fenceResume "attempt-a")
        _ <- forkIO $ do
          readMVar start
          putMVar claimResult =<< transitionResumeState directory "task-1" (\state ->
            case claimResume "attempt-a" 1 state of
              Left err -> (Left err, state)
              Right next -> (Right (), next))
        putMVar start ()
        fenced <- takeMVar fenceResult
        claimed <- takeMVar claimResult
        case (fenced, claimed) of
          (Right FenceInstalled, Right (Left ResumeFenced)) -> pure ()
          (Right (FenceObserved Claimed), Right (Right ())) -> pure ()
          _ -> expectationFailure ("unexpected race outcome: " <> show (fenced, claimed))

    it "observes cross-process lock contention and state visibility" $
      withSystemTempDirectory "home-agents-resume-process-race" $ \directory -> do
        stopped <- expectRight (stopVerifiedAt t0 1 emptyResumeState)
        seeded <- transitionResumeState directory "task-1" (const ((), stopped))
        seeded `shouldBe` Right ()
        exe <- getExecutablePath
        withChild exe directory "--hold-resume-lock" $ \holder -> do
          ready <- timeout 5000000 (waitForFile (directory </> "ready"))
          ready `shouldBe` Just ()
          withChild exe directory "--wait-resume-lock" $ \waiter -> do
            contended <- timeout 5000000 (waitForFile (directory </> "contended"))
            contended `shouldBe` Just ()
            writeFile (directory </> "release") ""
            holderExit <- timeout 5000000 (waitForProcess holder)
            holderExit `shouldBe` Just ExitSuccess
            waiterExit <- timeout 5000000 (waitForProcess waiter)
            waiterExit `shouldBe` Just ExitSuccess
            result <- readFile (directory </> "transition-result")
            result `shouldBe` "ok"

  describe "nspawn attachment storage safety" $ do
    it "rejects unsafe attachment roots and resume task directories" $
      withSystemTempDirectory "home-agents-helper-attach-safety" $ \directory -> do
        let sourceRoot = directory </> "source"
            workspaceRoot = directory </> "helper"
            taskId = rightOrFail (mkTaskId "task-attach")
            attemptId = rightOrFail (mkAttemptId "attempt-attach")
            sourceAttempt = sourceRoot </> "task-attach" </> "attempt-attach"
            attachment = Attachment "att_attempt-attach_0" (Just "a.png") "image/png" 3 (T.pack (sha256Hex "png"))
            config = NspawnConfig
              { nspawnExecutable = directory </> "nspawn"
              , nspawnRootfs = directory </> "rootfs"
              , nspawnWorkspaceRoot = workspaceRoot
              , nspawnPiPath = "/bin/pi"
              , nspawnModel = "test/model"
              , nspawnStore = "/nix/store"
              , nspawnPiSettings = Nothing
              , nspawnAgentsMd = Nothing
              , nspawnCpuCores = 1
              , nspawnMemoryMiB = 512
              , nspawnHooks = defaultNspawnHooks
              }
        createDirectoryIfMissing True sourceAttempt
        BS.writeFile (sourceAttempt </> "att_attempt-attach_0.png") "png"
        createDirectoryIfMissing True workspaceRoot
        previousSourceRoot <- lookupEnv "HOME_AGENTS_HELPER_ATTACHMENT_SOURCE_ROOT"
        setEnv "HOME_AGENTS_HELPER_ATTACHMENT_SOURCE_ROOT" sourceRoot
        let cleanup = maybe (unsetEnv "HOME_AGENTS_HELPER_ATTACHMENT_SOURCE_ROOT") (\value -> setEnv "HOME_AGENTS_HELPER_ATTACHMENT_SOURCE_ROOT" value) previousSourceRoot
        (do
            writeFile (workspaceRoot </> "attachments") "not a directory"
            rootRegular <- prepareAttachmentMount config taskId FreshLaunch [attachment]
            rootRegular `shouldBe` Left "attachment_copy_failed"
            removeFile (workspaceRoot </> "attachments")
            createDirectoryLink (directory </> "missing-target") (workspaceRoot </> "attachments")
            rootDangling <- prepareAttachmentMount config taskId FreshLaunch [attachment]
            rootDangling `shouldBe` Left "attachment_copy_failed"
            removeFile (workspaceRoot </> "attachments")
            createDirectoryIfMissing True (workspaceRoot </> "attachments")
            createDirectoryLink (directory </> "elsewhere") (workspaceRoot </> "attachments" </> "task-attach")
            taskSymlink <- prepareAttachmentMount config taskId (ResumeLaunch attemptId 1) [attachment]
            taskSymlink `shouldBe` Left "attachment_copy_failed"
            removeFile (workspaceRoot </> "attachments" </> "task-attach")
            createDirectoryIfMissing True (directory </> "existing-target")
            createDirectoryLink (directory </> "existing-target") (workspaceRoot </> "attachments" </> "task-attach")
            taskSymlinkExisting <- prepareAttachmentMount config taskId (ResumeLaunch attemptId 1) [attachment]
            taskSymlinkExisting `shouldBe` Left "attachment_copy_failed"
            removeFile (workspaceRoot </> "attachments" </> "task-attach")
            firstResume <- prepareAttachmentMount config taskId (ResumeLaunch attemptId 1) [attachment]
            case firstResume of
              Left reason -> expectationFailure ("first image resume failed: " <> reason)
              Right (Just _ , _) -> pure ()
              Right _ -> expectationFailure "first image resume did not create an attachment mount"
          )
          `finally` cleanup

recvLine :: Socket -> IO (Maybe Value)
recvLine connection = go BS.empty
  where
    go accumulated = do
      chunk <- NSB.recv connection 4096
      if BS.null chunk
        then pure Nothing
        else
          let (line, rest) = BS.break (== 10) (accumulated <> chunk)
           in if BS.null rest
                then go line
                else pure (either (const Nothing) Just (eitherDecodeStrict' line))

validTransitions :: [(TaskState, TaskEvent, TaskState)]
validTransitions =
  [ (Queued, Dispatch, Starting)
  , (Queued, RequestCancel, Cancelling)
  , (Queued, Fail AgentError, Failed)
  , (Starting, AgentReady, Running)
  , (Starting, RequestCancel, Cancelling)
  , (Starting, Fail AgentError, Failed)
  , (Starting, HostRestart, Interrupted)
  , (Running, Complete, Succeeded)
  , (Running, RequestCancel, Cancelling)
  , (Running, Fail AgentError, Failed)
  , (Cancelling, Fail TeardownError, Failed)
  , (Running, HostRestart, Interrupted)
  , (Cancelling, RequestCancel, Cancelling)
  , (Cancelling, TeardownComplete, Cancelled)
  , (Cancelling, HostRestart, Interrupted)
  ]

terminalStates :: [TaskState]
terminalStates = [Succeeded, Failed, Cancelled, Interrupted]

invalidTransitions :: [(TaskState, TaskEvent)]
invalidTransitions =
  [ (Queued, AgentReady)
  , (Queued, Complete)
  , (Queued, TeardownComplete)
  , (Queued, HostRestart)
  , (Starting, Dispatch)
  , (Starting, Complete)
  , (Starting, TeardownComplete)
  , (Running, Dispatch)
  , (Running, AgentReady)
  , (Running, TeardownComplete)
  , (Cancelling, Dispatch)
  , (Cancelling, AgentReady)
  , (Cancelling, Complete)
  ]

sampleTaskId :: TaskId
sampleTaskId = rightOrFail (mkTaskId "task-1")

sampleAttemptId :: AttemptId
sampleAttemptId = rightOrFail (mkAttemptId "attempt-1")

sampleAttemptId2 :: AttemptId
sampleAttemptId2 = rightOrFail (mkAttemptId "attempt-2")

sampleClient :: ClientLabel
sampleClient = rightOrFail (mkClientLabel "test")

runnerTaskId :: TaskId
runnerTaskId = rightOrFail (mkTaskId "task-2")

runnerAttemptId :: AttemptId
runnerAttemptId = rightOrFail (mkAttemptId "runner-2")

runnerTask :: Task
runnerTask = newTask runnerTaskId runnerAttemptId sampleClient t1 sampleSpec

insertTaskIO :: TVar Store -> Task -> IO ()
insertTaskIO store task =
  atomically $ do
    current <- readTVar store
    case insertTask task current of
      Left err -> error (show err)
      Right updated -> writeTVar store updated

sampleSpec :: TaskSpec
sampleSpec = TaskSpec "fix the tests" Nothing Nothing Nothing Nothing []

sampleTask :: Task
sampleTask = newTask sampleTaskId sampleAttemptId sampleClient t0 sampleSpec

testRunnerConfig :: FilePath -> FilePath -> Int -> RunnerConfig
testRunnerConfig directory executable timeoutSeconds =
  RunnerConfig
    { runnerSpawn = localSpawn executable (const [])
    , runnerStop = localStop
    , runnerMaxConcurrency = 2
    , runnerDefaultTimeoutSeconds = timeoutSeconds
    , runnerTermGraceSeconds = 0
    , runnerLogRoot = directory </> "logs"
    , runnerWorkspaceRoot = directory
    , runnerSessionRoot = Nothing
    , runnerResumeSupported = False
    , runnerResumeStatus = Nothing
    , runnerResumeClaim = Nothing
    , runnerResumeStart = Nothing
    , runnerSlotWaitHook = Nothing
    }

newTaskStore :: IO (TVar Store)
newTaskStore =
  case insertTask sampleTask emptyStore of
    Left err -> error (show err)
    Right store -> newTVarIO store

appendTestLog :: FilePath -> LogEntry -> IO ()
appendTestLog path entry = do
  createDirectoryIfMissing True (takeDirectory path)
  BL.appendFile path (encode entry <> "\n")

shellQuote :: String -> String
shellQuote value = "'" <> concatMap escape value <> "'"
  where
    escape '\'' = "'\\''"
    escape char = [char]

writeFakePi :: FilePath -> String -> IO FilePath
writeFakePi directory body = do
  let path = directory </> "fake-pi"
  writeFile path ("#!/bin/sh\n" ++ body)
  callProcess "chmod" ["755", path]
  pure path

waitForTerminal :: TVar Store -> TaskId -> IO TaskState
waitForTerminal store tid = waitForState store tid isTerminal

waitForLogEntry :: TVar Store -> TaskId -> T.Text -> IO ()
waitForLogEntry store tid needle = do
  scale <- testScale
  go (200 * scale)
  where
    go 0 = expectationFailure ("log entry not observed: " <> T.unpack needle) >> error "timeout"
    go remaining = do
      stored <- readTVarIO store
      let found = case logsFor tid stored of
            Right entries -> any (T.isInfixOf needle . logMessage) entries
            Left _ -> False
      if found then pure () else threadDelay 10000 >> go (remaining - 1)

waitForRunnerIdle :: Runner -> TaskId -> IO ()
waitForRunnerIdle runner tid = do
  scale <- testScale
  go (100 * scale)
  where
    go 0 = expectationFailure "runner did not become idle" >> error "timeout"
    go remaining = do
      live <- runnerHasLiveTask runner tid
      if live
        then threadDelay 10000 >> go (remaining - 1)
        else pure ()

waitForRunning :: TVar Store -> TaskId -> IO TaskState
waitForRunning store tid = waitForState store tid (== Running)

restoreAgentRef :: Maybe String -> IO ()
restoreAgentRef = maybe (unsetEnv "AGENT_GH_OP_REF") (\value -> Posix.setEnv "AGENT_GH_OP_REF" value True)

testScale :: IO Int
testScale = do
  value <- lookupEnv "HOME_AGENTS_TEST_TIMEOUT_SCALE"
  pure (maybe 1 (max 1 . fromMaybe 1 . readMaybe) value)

waitForState :: TVar Store -> TaskId -> (TaskState -> Bool) -> IO TaskState
waitForState store tid predicate = do
  scale <- testScale
  go (500 * scale)
  where
    go 0 = expectationFailure "timed out waiting for task state" >> error "timeout"
    go remaining = do
      attempt <- currentAttemptIO store tid
      if predicate (attemptState attempt)
        then pure (attemptState attempt)
        else threadDelay 10000 >> go (remaining - 1)

waitUntilBlocked :: ThreadId -> IO ()
waitUntilBlocked threadId = go (200 :: Int)
  where
    go 0 = expectationFailure "reader did not block" >> error "reader not blocked"
    go remaining = do
      status <- threadStatus threadId
      case status of
        ThreadBlocked _ -> pure ()
        ThreadRunning -> threadDelay 5000 >> go (remaining - 1)
        _ -> expectationFailure "reader ended before blocking" >> error "reader ended"

waitForProcessGone :: Int -> IO ()
waitForProcessGone pid = do
  scale <- testScale
  go (200 * scale)
  where
    go 0 = expectationFailure "child process did not exit" >> error "child did not exit"
    go remaining = do
      alive <- processAlive pid
      if alive
        then threadDelay 10000 >> go (remaining - 1)
        else pure ()

data InjectedFailure = InjectedFailure deriving (Show)

instance Exception InjectedFailure

processAlive :: Int -> IO Bool
processAlive pid =
  (signalProcess nullSignal (fromIntegral pid) >> pure True)
    `catch` \(err :: IOException) -> if isDoesNotExistError err then pure False else ioError err

withChild :: FilePath -> FilePath -> String -> (ProcessHandle -> IO a) -> IO a
withChild exe directory mode action =
  bracket spawn cleanup action
  where
    spawn = do
      (_, _, _, child) <- createProcess (proc exe [mode, directory]) {std_out = NoStream, std_err = NoStream}
      pure child
    cleanup child = do
      _ <- try (terminateProcess child) :: IO (Either IOException ())
      _ <- try (timeout 5000000 (waitForProcess child)) :: IO (Either IOException (Maybe ExitCode))
      pure ()

waitForFile :: FilePath -> IO ()
waitForFile path = do
  scale <- testScale
  go (200 * scale)
  where
    go 0 = expectationFailure "timed out waiting for file" >> error "timeout"
    go remaining = do
      exists <- doesFileExist path
      if exists
        then pure ()
        else threadDelay 10000 >> go (remaining - 1)

currentAttemptIO :: TVar Store -> TaskId -> IO Attempt
currentAttemptIO store tid = do
  stored <- readTVarIO store
  case getTask tid stored of
    Left err -> expectationFailure (show err) >> error "task missing"
    Right task -> pure (currentAttempt task)

appendTwoLogs :: Either StoreError (LogEntry, LogEntry, Store)
appendTwoLogs = do
  store1 <- insertTask sampleTask emptyStore
  (first, store2) <- appendLogMessage sampleTaskId t0 AgentStream InfoLevel "first" store1
  (second, store3) <- appendLogMessage sampleTaskId t1 RunnerStream WarnLevel "second" store2
  pure (first, second, store3)

updateToSucceeded :: Either StoreError Store
updateToSucceeded = do
  store1 <- insertTask sampleTask emptyStore
  store2 <- applyTaskEvent t0 sampleTaskId Dispatch store1
  store3 <- applyTaskEvent t1 sampleTaskId AgentReady store2
  applyTaskEvent t2 sampleTaskId Complete store3

t0 :: UTCTime
t0 = UTCTime (fromGregorian 2026 12 10) 0

t1 :: UTCTime
t1 = UTCTime (fromGregorian 2026 12 10) 1

t2 :: UTCTime
t2 = UTCTime (fromGregorian 2026 12 10) 2

mkRetentionRecord :: T.Text -> Integer -> UTCTime -> Retention.RetentionPhase -> UTCTime -> Maybe UTCTime -> T.Text -> Maybe T.Text -> Maybe Integer -> Retention.RetentionRecord
mkRetentionRecord task generation stopped phase started finished operatorName err uid =
  Retention.RetentionRecord task generation stopped phase started finished operatorName err uid Nothing

rightOrFail :: Show e => Either e a -> a
rightOrFail = either (error . show) id

expectRight :: Show e => Either e a -> IO a
expectRight = either (\err -> expectationFailure (show err) >> error "unexpected Left") pure

waitForBlocked :: ThreadId -> IO ()
waitForBlocked tid = go (1000 :: Int)
  where
    go 0 = expectationFailure "worker did not block on the exit notification"
    go remaining = do
      status <- threadStatus tid
      case status of
        ThreadBlocked BlockedOnMVar -> pure ()
        _ -> threadDelay 1000 >> go (remaining - 1)

waitForDead :: ThreadId -> IO ()
waitForDead tid = go (1000 :: Int)
  where
    go 0 = expectationFailure "waiter did not terminate"
    go remaining = do
      status <- threadStatus tid
      case status of
        ThreadFinished -> pure ()
        ThreadDied -> pure ()
        _ -> threadDelay 1000 >> go (remaining - 1)
