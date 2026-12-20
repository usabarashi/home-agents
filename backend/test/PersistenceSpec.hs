{-# LANGUAGE OverloadedStrings #-}

module PersistenceSpec (spec) where

import Control.Concurrent.STM (newTVarIO, readTVarIO)
import Control.Exception (IOException, bracket, try)
import Control.Monad (forM_)
import qualified Database.SQLite.Simple as SQLite
import Data.Bits ((.&.))
import qualified Data.ByteString as BS
import Data.Either (isLeft, isRight)
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import qualified Data.Text as T
import HomeAgents.Container.Resume (ClaimPhase (..))
import HomeAgents.Persistence
import HomeAgents.StateMachine (TaskEvent (..))
import HomeAgents.Store
import HomeAgents.Types
import System.Directory (createDirectory, createDirectoryLink, doesFileExist, removeDirectory, removeFile)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath ((</>))
import System.IO.Error (ioeGetErrorString)
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (fileMode, getFileStatus)
import System.Posix.Process (ProcessStatus (..), forkProcess, getProcessStatus)
import Test.Hspec

spec :: Spec
spec = describe "metadata persistence" $ do
  it "migrates a version 1 attempts table to store attempt prompts" $ withSystemTempDirectory "home-agents-persistence" $ \directory -> do
    let path = directory </> "state.db"
    old <- SQLite.open path
    SQLite.execute_ old "CREATE TABLE schema_meta (key TEXT PRIMARY KEY, value TEXT NOT NULL)"
    SQLite.execute_ old "INSERT INTO schema_meta(key, value) VALUES ('schema_version', '1')"
    SQLite.execute_
      old
      "CREATE TABLE tasks (\
      \ task_id TEXT PRIMARY KEY,\
      \ prompt TEXT NOT NULL,\
      \ repository_id TEXT,\
      \ model TEXT,\
      \ resources_json TEXT,\
      \ client_label TEXT NOT NULL,\
      \ created_at TEXT NOT NULL\
      \)"
    SQLite.execute_
      old
      "INSERT INTO tasks(task_id, prompt, repository_id, model, resources_json, client_label, created_at) VALUES ('task-old', 'old', NULL, NULL, NULL, 'test', '2026-12-10T00:00:00Z')"
    SQLite.execute_
      old
      "CREATE TABLE attempts (\
      \ attempt_id TEXT PRIMARY KEY,\
      \ task_id TEXT NOT NULL,\
      \ ordinal INTEGER NOT NULL,\
      \ state TEXT NOT NULL,\
      \ step TEXT,\
      \ created_at TEXT NOT NULL,\
      \ updated_at TEXT NOT NULL,\
      \ started_at TEXT,\
      \ finished_at TEXT,\
      \ reason TEXT,\
      \ exit_code INTEGER,\
      \ changed_files_json TEXT NOT NULL,\
      \ UNIQUE(task_id, ordinal)\
      \)"
    SQLite.execute_
      old
      "INSERT INTO attempts(attempt_id, task_id, ordinal, state, step, created_at, updated_at, changed_files_json) \
      \VALUES ('attempt-old', 'task-old', 0, 'queued', NULL, '2026-12-10T00:00:00Z', '2026-12-10T00:00:00Z', '[]')"
    SQLite.close old
    opened <- openPersistence path
    persistence <- either (\err -> expectationFailure (show err) >> fail "unreachable") pure opened
    reader <- SQLite.open path
    columns <- SQLite.query_ reader "SELECT name FROM pragma_table_info('attempts')" :: IO [SQLite.Only T.Text]
    map SQLite.fromOnly columns `shouldContain` ["prompt"]
    taskColumns <- SQLite.query_ reader "SELECT name FROM pragma_table_info('tasks')" :: IO [SQLite.Only T.Text]
    length (filter (== "repository_binding_json") (map SQLite.fromOnly taskColumns)) `shouldBe` 1
    versions <- SQLite.query_ reader "SELECT value FROM schema_meta WHERE key = 'schema_version'" :: IO [SQLite.Only T.Text]
    map SQLite.fromOnly versions `shouldBe` ["3"]
    migrated <- SQLite.query_ reader "SELECT attempt_id, prompt FROM attempts" :: IO [(T.Text, Maybe T.Text)]
    migrated `shouldBe` [("attempt-old", Nothing)]
    SQLite.close reader
    loaded <- loadPersistedStore persistence
    case loaded of
      Left err -> expectationFailure (show err)
      Right store -> case getTask (either (error . show) id (mkTaskId "task-old")) store of
        Left err -> expectationFailure (show err)
        Right task -> attemptState (currentAttempt task) `shouldBe` Queued
    closePersistence persistence

  it "round-trips a terminal task and its attempts" $ withDatabase $ \persistence -> do
    let task = terminalTask
    persisted <- persistTask persistence task
    persisted `shouldBe` Right ()
    loaded <- loadPersistedStore persistence
    case loaded of
      Left err -> expectationFailure (show err)
      Right store -> do
        getTask (taskId task) store `shouldBe` Right task
        queuedStartupAttempts store `shouldBe` []

  it "round-trips the prompt of a follow-up attempt" $ withDatabase $ \persistence -> do
    let resumedAttempt = rightOrFail (mkAttemptId "attempt-next")
    case resumeTaskWithPrompt t2 (taskId terminalTask) "next change" resumedAttempt =<< insertTask terminalTask emptyStore of
      Left err -> expectationFailure (show err)
      Right store -> do
        let task = rightOrFail (getTask (taskId terminalTask) store)
        persisted <- persistTask persistence task
        persisted `shouldBe` Right ()
        loaded <- loadPersistedStore persistence
        case loaded of
          Left err -> expectationFailure (show err)
          Right restored ->
            case getTask (taskId terminalTask) restored of
              Left err -> expectationFailure (show err)
              Right restoredTask -> attemptPrompt (currentAttempt restoredTask) `shouldBe` Just "next change"

  it "rolls back a write when COMMIT cannot acquire the lock" $ withSystemTempDirectory "home-agents-persistence" $ \directory -> do
    let path = directory </> "state.db"
    opened <- openPersistence path
    persistence <- case opened of
      Left err -> expectationFailure (show err) >> fail "unreachable"
      Right value -> pure value
    reader <- SQLite.open path
    SQLite.execute_ reader "BEGIN"
    _ <- SQLite.query_ reader "SELECT task_id FROM tasks" :: IO [SQLite.Only String]
    first <- persistTask persistence queuedTask
    first `shouldSatisfy` isLeft
    SQLite.execute_ reader "ROLLBACK"
    second <- persistTask persistence queuedTask
    second `shouldBe` Right ()
    loaded <- loadPersistedStore persistence
    loaded `shouldSatisfy` isRight
    SQLite.close reader
    closePersistence persistence

  it "removes a persisted task before handoff" $ withDatabase $ \persistence -> do
    persisted <- persistTask persistence queuedTask
    persisted `shouldBe` Right ()
    loaded <- loadPersistedStore persistence
    store <- newTVarIO (either (error . show) id loaded)
    deleted <- deletePersistedTask persistence store (taskId queuedTask)
    deleted `shouldBe` Right ()
    remaining <- loadPersistedStore persistence
    case remaining of
      Left err -> expectationFailure (show err)
      Right value -> getTask (taskId queuedTask) value `shouldSatisfy` isLeft

  it "appends a resumed attempt through the metadata journal" $ withDatabase $ \persistence -> do
    store <- newTVarIO (rightOrFail (insertTask terminalTask emptyStore))
    let resumedAttempt = rightOrFail (mkAttemptId "attempt-resume")
    withMetadata persistence store (\current -> (, taskId terminalTask) <$> resumeTask t2 (taskId terminalTask) resumedAttempt current)
      `shouldReturn` Right ()
    loaded <- loadPersistedStore persistence
    case loaded of
      Left err -> expectationFailure (show err)
      Right value ->
        case getTask (taskId terminalTask) value of
          Left err -> expectationFailure (show err)
          Right task -> do
            lengthAttempts task `shouldBe` 2
            attemptState (currentAttempt task) `shouldBe` Queued

  it "rejects a delayed failure for the previous attempt without changing the resumed attempt or journal" $ withDatabasePath $ \persistence databasePath -> do
    store <- newTVarIO (rightOrFail (insertTask terminalTask emptyStore))
    let oldAttempt = attemptId (currentAttempt terminalTask)
        resumedAttempt = rightOrFail (mkAttemptId "attempt-resume")
    withMetadata persistence store (\current -> (, taskId terminalTask) <$> resumeTask t2 (taskId terminalTask) resumedAttempt current)
      `shouldReturn` Right ()
    delayed <-
      withMetadata persistence store $ \current ->
        (, taskId terminalTask) <$> applyTaskEventForAttempt t2 (taskId terminalTask) oldAttempt (Fail StartupError) current
    delayed `shouldBe` Left (StoreAttemptNotCurrent (taskId terminalTask) oldAttempt)
    after <- readTVarIO store
    case getTask (taskId terminalTask) after of
      Left err -> expectationFailure (show err)
      Right task -> attemptState (currentAttempt task) `shouldBe` Queued
    doesFileExist (journalPathFor databasePath) `shouldReturn` False
    loaded <- loadPersistedStore persistence
    case loaded of
      Left err -> expectationFailure (show err)
      Right value ->
        case getTask (taskId terminalTask) value of
          Left err -> expectationFailure (show err)
          Right task -> do
            lengthAttempts task `shouldBe` 2
            attemptState (currentAttempt task) `shouldBe` Queued

  it "does not publish a resumed attempt when the journal write fails" $ withDatabase $ \persistence -> do
    store <- newTVarIO (rightOrFail (insertTask terminalTask emptyStore))
    let oldAttempt = attemptId (currentAttempt terminalTask)
        resumedAttempt = rightOrFail (mkAttemptId "attempt-resume")
    setJournalSyncFailure persistence True
    result <-
      withMetadata persistence store $ \current ->
        (, taskId terminalTask) <$> resumeTaskExpected t2 (taskId terminalTask) oldAttempt resumedAttempt current
    result `shouldSatisfy` isLeft
    setJournalSyncFailure persistence False
    after <- readTVarIO store
    case getTask (taskId terminalTask) after of
      Left err -> expectationFailure (show err)
      Right task -> do
        lengthAttempts task `shouldBe` 1
        attemptId (currentAttempt task) `shouldBe` oldAttempt

  it "fences and fails an unclaimed pending resume on restart" $ withDatabase $ \persistence -> do
    store <- newTVarIO (rightOrFail (insertTask terminalTask emptyStore))
    let oldAttempt = attemptId (currentAttempt terminalTask)
        resumedAttempt = rightOrFail (mkAttemptId "attempt-resume")
    appended <-
      withMetadata persistence store $ \current ->
        (, taskId terminalTask) <$> resumeTaskExpectedPending t2 (taskId terminalTask) oldAttempt resumedAttempt current
    appended `shouldBe` Right ()
    outcomes <- reconcilePendingResumesWith persistence store (Just (\_ _ -> pure (Right Nothing)))
    outcomes `shouldBe` Right [(taskId terminalTask, PendingResumeFailed)]
    after <- readTVarIO store
    case getTask (taskId terminalTask) after of
      Left err -> expectationFailure (show err)
      Right task -> do
        attemptState (currentAttempt task) `shouldBe` Failed
        attemptStep (currentAttempt task) `shouldBe` Nothing

  it "retains a claimed pending resume on restart" $ withDatabase $ \persistence -> do
    store <- newTVarIO (rightOrFail (insertTask terminalTask emptyStore))
    let oldAttempt = attemptId (currentAttempt terminalTask)
        resumedAttempt = rightOrFail (mkAttemptId "attempt-resume")
    appended <-
      withMetadata persistence store $ \current ->
        (, taskId terminalTask) <$> resumeTaskExpectedPending t2 (taskId terminalTask) oldAttempt resumedAttempt current
    appended `shouldBe` Right ()
    outcomes <- reconcilePendingResumesWith persistence store (Just (\_ _ -> pure (Right (Just Claimed))))
    outcomes `shouldBe` Right [(taskId terminalTask, PendingResumeClaimed)]
    after <- readTVarIO store
    case getTask (taskId terminalTask) after of
      Left err -> expectationFailure (show err)
      Right task -> do
        attemptState (currentAttempt task) `shouldBe` Queued
        attemptStep (currentAttempt task) `shouldBe` Just resumeLaunchStep

  it "retains a started pending resume on restart" $ withDatabase $ \persistence -> do
    store <- newTVarIO (rightOrFail (insertTask terminalTask emptyStore))
    let oldAttempt = attemptId (currentAttempt terminalTask)
        resumedAttempt = rightOrFail (mkAttemptId "attempt-resume")
    appended <-
      withMetadata persistence store $ \current ->
        (, taskId terminalTask) <$> resumeTaskExpectedPending t2 (taskId terminalTask) oldAttempt resumedAttempt current
    appended `shouldBe` Right ()
    outcomes <- reconcilePendingResumesWith persistence store (Just (\_ _ -> pure (Right (Just Started))))
    outcomes `shouldBe` Right [(taskId terminalTask, PendingResumeStarted)]
    after <- readTVarIO store
    case getTask (taskId terminalTask) after of
      Left err -> expectationFailure (show err)
      Right task -> do
        attemptState (currentAttempt task) `shouldBe` Queued
        attemptStep (currentAttempt task) `shouldBe` Just resumeLaunchStep

  it "retains a pending resume when fencing cannot be confirmed" $ withDatabase $ \persistence -> do
    store <- newTVarIO (rightOrFail (insertTask terminalTask emptyStore))
    let oldAttempt = attemptId (currentAttempt terminalTask)
        resumedAttempt = rightOrFail (mkAttemptId "attempt-resume")
    appended <-
      withMetadata persistence store $ \current ->
        (, taskId terminalTask) <$> resumeTaskExpectedPending t2 (taskId terminalTask) oldAttempt resumedAttempt current
    appended `shouldBe` Right ()
    outcomes <- reconcilePendingResumesWith persistence store (Just (\_ _ -> pure (Left "fence_failed")))
    outcomes `shouldBe` Right [(taskId terminalTask, PendingResumeUnconfirmed "fence_failed")]
    after <- readTVarIO store
    case getTask (taskId terminalTask) after of
      Left err -> expectationFailure (show err)
      Right task -> do
        attemptState (currentAttempt task) `shouldBe` Queued
        attemptStep (currentAttempt task) `shouldBe` Just resumeLaunchStep

  it "does not fail a stale attempt after the fence returns" $ withDatabase $ \persistence -> do
    store <- newTVarIO (rightOrFail (insertTask terminalTask emptyStore))
    let oldAttempt = attemptId (currentAttempt terminalTask)
        resumedAttempt = rightOrFail (mkAttemptId "attempt-resume")
        nextAttempt = rightOrFail (mkAttemptId "attempt-next")
    appended <-
      withMetadata persistence store $ \current ->
        (, taskId terminalTask) <$> resumeTaskExpectedPending t2 (taskId terminalTask) oldAttempt resumedAttempt current
    appended `shouldBe` Right ()
    let fence _ _ = do
          replaced <-
            withMetadata persistence store $ \current -> do
              cancelled <- cancelQueuedTask t2 (taskId terminalTask) resumedAttempt current
              (, taskId terminalTask) <$> resumeTaskExpected t2 (taskId terminalTask) resumedAttempt nextAttempt cancelled
          replaced `shouldBe` Right ()
          pure (Right Nothing)
    outcomes <- reconcilePendingResumesWith persistence store (Just fence)
    outcomes `shouldBe` Right [(taskId terminalTask, PendingResumeSuperseded)]
    after <- readTVarIO store
    case getTask (taskId terminalTask) after of
      Left err -> expectationFailure (show err)
      Right task -> do
        attemptId (currentAttempt task) `shouldBe` nextAttempt
        attemptState (currentAttempt task) `shouldBe` Queued
        attemptStep (currentAttempt task) `shouldBe` Nothing

  it "does not claim a failure applied by the fence callback" $ withDatabase $ \persistence -> do
    store <- newTVarIO (rightOrFail (insertTask terminalTask emptyStore))
    let oldAttempt = attemptId (currentAttempt terminalTask)
        resumedAttempt = rightOrFail (mkAttemptId "attempt-resume")
    appended <-
      withMetadata persistence store $ \current ->
        (, taskId terminalTask) <$> resumeTaskExpectedPending t2 (taskId terminalTask) oldAttempt resumedAttempt current
    appended `shouldBe` Right ()
    let fence _ _ = do
          failed <- withMetadata persistence store $ \current -> (, taskId terminalTask) <$> applyTaskEvent t2 (taskId terminalTask) (Fail StartupError) current
          failed `shouldBe` Right ()
          pure (Right Nothing)
    outcomes <- reconcilePendingResumesWith persistence store (Just fence)
    outcomes `shouldBe` Right [(taskId terminalTask, PendingResumeSuperseded)]
    after <- readTVarIO store
    case getTask (taskId terminalTask) after of
      Left err -> expectationFailure (show err)
      Right task -> do
        attemptState (currentAttempt task) `shouldBe` Failed
        attemptStep (currentAttempt task) `shouldBe` Nothing

  it "retains a pending resume when no fence source is configured" $ withDatabase $ \persistence -> do
    store <- newTVarIO (rightOrFail (insertTask terminalTask emptyStore))
    let oldAttempt = attemptId (currentAttempt terminalTask)
        resumedAttempt = rightOrFail (mkAttemptId "attempt-resume")
    appended <-
      withMetadata persistence store $ \current ->
        (, taskId terminalTask) <$> resumeTaskExpectedPending t2 (taskId terminalTask) oldAttempt resumedAttempt current
    appended `shouldBe` Right ()
    outcomes <- reconcilePendingResumesWith persistence store Nothing
    outcomes `shouldBe` Right [(taskId terminalTask, PendingResumeUnconfirmed "helper_unavailable")]
    after <- readTVarIO store
    case getTask (taskId terminalTask) after of
      Left err -> expectationFailure (show err)
      Right task -> do
        attemptState (currentAttempt task) `shouldBe` Queued
        attemptStep (currentAttempt task) `shouldBe` Just resumeLaunchStep

  it "preserves attempt history across a resume" $ withDatabase $ \persistence -> do
    let resumed = resumeOnce terminalTask
    persisted <- persistTask persistence resumed
    persisted `shouldBe` Right ()
    loaded <- loadPersistedStore persistence
    case loaded of
      Left err -> expectationFailure (show err)
      Right store ->
        case getTask (taskId resumed) store of
          Left err -> expectationFailure (show err)
          Right task -> lengthAttempts task `shouldBe` 2

  it "reconciles live attempts and leaves queued attempts queued" $ withDatabase $ \persistence -> do
    let starting = transitionedTask (taskWithIds "task-start" "attempt-start") [Dispatch]
        running = transitionedTask (taskWithIds "task-run" "attempt-run") [Dispatch, AgentReady]
        cancelling = transitionedTask (taskWithIds "task-cancel" "attempt-cancel") [Dispatch, AgentReady, RequestCancel]
        terminal = transitionedTask (taskWithIds "task-terminal" "attempt-terminal") [Dispatch, AgentReady, Complete]
        tasks = [starting, running, cancelling, terminal, queuedTask]
    forM_ tasks $ \task -> persistTask persistence task `shouldReturn` Right ()
    loaded <- loadPersistedStore persistence
    store <- case loaded of
      Left err -> expectationFailure (show err) >> fail "unreachable"
      Right value -> newTVarIO value
    reconciled <- reconcileStartup persistence store
    case reconciled of
      Left err -> expectationFailure (show err)
      Right ids -> sort ids `shouldBe` sort [taskId starting, taskId running, taskId cancelling]
    updated <- readTVarIO store
    forM_ [starting, running, cancelling] $ \task ->
      attemptState (currentAttempt (rightOrFail (getTask (taskId task) updated))) `shouldBe` Interrupted
    attemptState (currentAttempt (rightOrFail (getTask (taskId terminal) updated))) `shouldBe` Succeeded
    attemptState (currentAttempt (rightOrFail (getTask (taskId queuedTask) updated))) `shouldBe` Queued
    queuedStartupAttempts updated
      `shouldBe` [(taskId queuedTask, attemptId (currentAttempt queuedTask), Queued)]
    persistedAgain <- loadPersistedStore persistence
    case persistedAgain of
      Left err -> expectationFailure (show err)
      Right persistedStore -> do
        forM_ [starting, running, cancelling] $ \task ->
          attemptState (currentAttempt (rightOrFail (getTask (taskId task) persistedStore))) `shouldBe` Interrupted
        attemptState (currentAttempt (rightOrFail (getTask (taskId terminal) persistedStore))) `shouldBe` Succeeded

  it "stops startup reconciliation at the first persistence failure" $ withDatabase $ \persistence -> do
    let first = transitionedTask (taskWithIds "task-a-first" "attempt-a-first") [Dispatch]
        second = transitionedTask (taskWithIds "task-b-second" "attempt-b-second") [Dispatch, AgentReady]
    persistTask persistence first `shouldReturn` Right ()
    persistTask persistence second `shouldReturn` Right ()
    loaded <- loadPersistedStore persistence
    store <- case loaded of
      Left err -> expectationFailure (show err) >> fail "unreachable"
      Right value -> newTVarIO value
    setJournalSyncFailure persistence True
    failed <- reconcileStartup persistence store
    case failed of
      Left (tid, _) -> tid `shouldBe` taskId first
      Right _ -> expectationFailure "reconciliation should stop at the first persistence failure"
    afterFailure <- readTVarIO store
    attemptState (currentAttempt (rightOrFail (getTask (taskId first) afterFailure))) `shouldBe` Starting
    attemptState (currentAttempt (rightOrFail (getTask (taskId second) afterFailure))) `shouldBe` Running
    setJournalSyncFailure persistence False
    retried <- reconcileStartup persistence store
    case retried of
      Left err -> expectationFailure (show err)
      Right ids -> sort ids `shouldBe` sort [taskId first, taskId second]
    updated <- readTVarIO store
    forM_ [first, second] $ \task ->
      attemptState (currentAttempt (rightOrFail (getTask (taskId task) updated))) `shouldBe` Interrupted

  it "resumes reconciliation after reopening and replaying the database" $
    withSystemTempDirectory "home-agents-persistence" $ \directory -> do
      let databasePath = directory </> "state.db"
          done = transitionedTask (taskWithIds "task-a-done" "attempt-a-done") [Dispatch, HostRestart]
          pending = transitionedTask (taskWithIds "task-b-pending" "attempt-b-pending") [Dispatch, AgentReady]
      firstRun <- openOrFail databasePath
      persistTask firstRun done `shouldReturn` Right ()
      persistTask firstRun pending `shouldReturn` Right ()
      loaded <- loadPersistedStore firstRun
      store <- case loaded of
        Left err -> expectationFailure (show err) >> fail "unreachable"
        Right value -> newTVarIO value
      setJournalSyncFailure firstRun True
      failed <- reconcileStartup firstRun store
      case failed of
        Left (tid, _) -> tid `shouldBe` taskId pending
        Right _ -> expectationFailure "reconciliation should fail on the remaining live attempt"
      afterFailure <- readTVarIO store
      attemptState (currentAttempt (rightOrFail (getTask (taskId done) afterFailure))) `shouldBe` Interrupted
      attemptState (currentAttempt (rightOrFail (getTask (taskId pending) afterFailure))) `shouldBe` Running
      closePersistence firstRun

      secondRun <- openOrFail databasePath
      recoverJournal secondRun `shouldReturn` Right ()
      replayed <- loadPersistedStore secondRun
      replayStore <- case replayed of
        Left err -> expectationFailure (show err) >> fail "unreachable"
        Right value -> newTVarIO value
      afterReplay <- readTVarIO replayStore
      forM_ [done, pending] $ \task ->
        attemptState (currentAttempt (rightOrFail (getTask (taskId task) afterReplay))) `shouldBe` Interrupted
      reconcileStartup secondRun replayStore `shouldReturn` Right []
      closePersistence secondRun

      finalRun <- openOrFail databasePath
      finalLoaded <- loadPersistedStore finalRun
      forM_ [done, pending] $ \task ->
        attemptState (currentAttempt (rightOrFail (getTask (taskId task) (rightOrFail finalLoaded)))) `shouldBe` Interrupted
      closePersistence finalRun

  it "reports queued attempts after startup reconciliation" $ withDatabase $ \persistence -> do
    persisted <- persistTask persistence queuedTask
    persisted `shouldBe` Right ()
    loaded <- loadPersistedStore persistence
    case loaded of
      Left err -> expectationFailure (show err)
      Right store ->
        queuedStartupAttempts store
          `shouldBe` [(taskId queuedTask, attemptId (currentAttempt queuedTask), Queued)]

  it "treats a committed write as successful when the commit result is uncertain" $ withDatabase $ \persistence -> do
    store <- newTVarIO emptyStore
    setAfterCommitFailure persistence True
    result <-
      withMetadataPendingInsert persistence store $ \current ->
        (, taskId queuedTask) <$> insertTask queuedTask current
    result `shouldBe` Right ()
    stored <- readTVarIO store
    getTask (taskId queuedTask) stored `shouldBe` Right queuedTask
    setAfterCommitFailure persistence False

  it "canonicalizes the journal directory beside a symlinked database and sets private modes" $ withSystemTempDirectory "home-agents-persistence" $ \directory -> do
    let realDirectory = directory </> "real"
        realPath = realDirectory </> "state.db"
        linkPath = directory </> "link.db"
    createDirectory realDirectory
    initial <- openOrFail realPath
    closePersistence initial
    createDirectoryLink realPath linkPath
    persistence <- openOrFail linkPath
    store <- newTVarIO emptyStore
    withMetadataPendingInsert persistence store (\current -> (, taskId queuedTask) <$> insertTask queuedTask current)
      `shouldReturn` Right ()
    doesFileExist (journalPathFor realPath) `shouldReturn` True
    doesFileExist (linkPath <> ".journal" </> "task-task-persist.intent") `shouldReturn` False
    journalMode <- fileMode <$> getFileStatus (journalPathFor realPath)
    (journalMode .&. 0o777) `shouldBe` 0o600
    databaseMode <- fileMode <$> getFileStatus realPath
    (databaseMode .&. 0o777) `shouldBe` 0o600
    directoryMode <- fileMode <$> getFileStatus (realPath <> ".journal")
    (directoryMode .&. 0o777) `shouldBe` 0o700
    closePersistence persistence

  it "excludes a second exclusive metadata holder across processes and releases on close" $ withSystemTempDirectory "home-agents-persistence" $ \directory -> do
    let path = directory </> "state.db"
    first <- openOrFail path
    acquirePersistenceLock first `shouldReturn` Right ()
    pid <- forkProcess $ do
      opened <- openPersistence path
      case opened of
        Left _ -> exitWith (ExitFailure 2)
        Right second -> do
          locked <- acquirePersistenceLock second
          closePersistence second
          case locked of
            Left (PersistenceOpenError _) -> exitWith ExitSuccess
            _ -> exitWith (ExitFailure 3)
    status <- getProcessStatus True False pid
    status `shouldBe` Just (Exited ExitSuccess)
    closePersistence first
    third <- openOrFail path
    acquirePersistenceLock third `shouldReturn` Right ()
    closePersistence third

  it "rejects oversized or symlinked journal entries" $ withDatabasePath $ \persistence databasePath -> do
    let journalDirectory = databasePath <> ".journal"
        entryPath = journalDirectory </> "task-task-persist.intent"
    BS.writeFile entryPath (BS.replicate (maxJournalEntryBytes + 1) 32)
    recoverJournal persistence >>= (`shouldSatisfy` isLeft)
    removeFile entryPath
    let target = databasePath <> ".target"
    writeFile target "{}"
    createDirectoryLink target entryPath
    recoverJournal persistence >>= (`shouldSatisfy` isLeft)

  it "reconciles a committed write when publication is interrupted" $ withDatabase $ \persistence -> do
    store <- newTVarIO emptyStore
    setBeforePublishFailure persistence True
    first <-
      try
        ( withMetadataPendingInsert persistence store $ \current ->
            (, taskId queuedTask) <$> insertTask queuedTask current
        ) :: IO (Either IOException (Either StoreError ()))
    case first of
      Left err -> ioeGetErrorString err `shouldBe` "injected failure before metadata publication"
      Right other -> expectationFailure ("expected the injected publication failure, got " <> show other)
    stored <- readTVarIO store
    getTask (taskId queuedTask) stored `shouldBe` Right queuedTask
    setBeforePublishFailure persistence False
    second <-
      withMetadata persistence store $ \current ->
        (, taskId queuedTask) <$> applyTaskEvent t0 (taskId queuedTask) Dispatch current
    second `shouldBe` Right ()
    storedAfterUpdate <- readTVarIO store
    case getTask (taskId queuedTask) storedAfterUpdate of
      Left err -> expectationFailure (show err)
      Right task -> attemptState (currentAttempt task) `shouldBe` Starting

  it "retires a journal entry after a committed write" $ withDatabasePath $ \persistence databasePath -> do
    let intentPath = journalPathFor databasePath
    persisted <- persistTask persistence runningTask
    persisted `shouldBe` Right ()
    store <- newTVarIO (either (error . show) id (insertTask runningTask emptyStore))
    setBeforePublishFailure persistence True
    first <-
      try
        ( withMetadata persistence store $ \current ->
            (, taskId runningTask) <$> applyTaskEvent t2 (taskId runningTask) Complete current
        ) :: IO (Either IOException (Either StoreError ()))
    first `shouldSatisfy` isLeft
    doesFileExist intentPath `shouldReturn` True
    setBeforePublishFailure persistence False
    recovered <- recoverJournal persistence
    recovered `shouldBe` Right ()
    loaded <- loadPersistedStore persistence
    case loaded of
      Left err -> expectationFailure (show err)
      Right value ->
        case getTask (taskId runningTask) value of
          Left err -> expectationFailure (show err)
          Right task -> attemptState (currentAttempt task) `shouldBe` Succeeded
    doesFileExist intentPath `shouldReturn` False

  it "discards a pending insert journal when startup replays it" $ withDatabase $ \persistence -> do
    store <- newTVarIO emptyStore
    inserted <-
      withMetadataPendingInsert persistence store $ \current ->
        (, taskId queuedTask) <$> insertTask queuedTask current
    inserted `shouldBe` Right ()
    recovered <- recoverJournal persistence
    recovered `shouldBe` Right ()
    loaded <- loadPersistedStore persistence
    case loaded of
      Left err -> expectationFailure (show err)
      Right value -> getTask (taskId queuedTask) value `shouldSatisfy` isLeft

  it "rejects an insert through the update-only metadata path" $ withDatabasePath $ \persistence databasePath -> do
    let intentPath = journalPathFor databasePath
    store <- newTVarIO emptyStore
    result <-
      withMetadata persistence store $ \current ->
        (, taskId queuedTask) <$> insertTask queuedTask current
    result `shouldBe` Left (StoreTaskNotFound (taskId queuedTask))
    doesFileExist intentPath `shouldReturn` False
    loaded <- loadPersistedStore persistence
    case loaded of
      Left err -> expectationFailure (show err)
      Right value -> getTasks value `shouldBe` []
    recovered <- recoverJournal persistence
    recovered `shouldBe` Right ()

  it "returns a persistence error when the journal temp file cannot be created" $ withDatabasePath $ \persistence databasePath -> do
    removeDirectory (databasePath <> ".journal")
    store <- newTVarIO emptyStore
    result <-
      withMetadataPendingInsert persistence store $ \current ->
        (, taskId queuedTask) <$> insertTask queuedTask current
    case result of
      Left (StorePersistenceError _) -> pure ()
      other -> expectationFailure ("expected journal write failure, got " <> show other)
    loaded <- loadPersistedStore persistence
    case loaded of
      Left err -> expectationFailure (show err)
      Right value -> getTasks value `shouldBe` []

  it "does not mutate the database when journal fsync fails" $ withDatabasePath $ \persistence databasePath -> do
    let intentPath = journalPathFor databasePath
    store <- newTVarIO emptyStore
    setJournalSyncFailure persistence True
    first <-
      withMetadataPendingInsert persistence store $ \current ->
        (, taskId queuedTask) <$> insertTask queuedTask current
    first `shouldSatisfy` isLeft
    doesFileExist intentPath `shouldReturn` True
    setJournalSyncFailure persistence False
    loaded <- loadPersistedStore persistence
    case loaded of
      Left err -> expectationFailure (show err)
      Right value -> getTasks value `shouldBe` []
    recovered <- recoverJournal persistence
    recovered `shouldBe` Right ()
    doesFileExist intentPath `shouldReturn` False

  it "replaces a pending insert with a recovery intent before the commit" $ withSystemTempDirectory "home-agents-persistence" $ \directory -> do
    let path = directory </> "state.db"
    opened <- openPersistence path
    persistence <- either (fail . show) pure opened
    store <- newTVarIO emptyStore
    inserted <-
      withMetadataPendingInsert persistence store $ \current ->
        (, taskId queuedTask) <$> insertTask queuedTask current
    inserted `shouldBe` Right ()
    reader <- SQLite.open path
    SQLite.execute_ reader "BEGIN"
    _ <- SQLite.query_ reader "SELECT task_id FROM tasks" :: IO [SQLite.Only String]
    failed <-
      withMetadata persistence store $ \current ->
        (, taskId queuedTask) <$> applyTaskEvent t1 (taskId queuedTask) Dispatch current
    failed `shouldSatisfy` isLeft
    SQLite.execute_ reader "ROLLBACK"
    SQLite.close reader
    recovered <- recoverJournal persistence
    recovered `shouldBe` Right ()
    loaded <- loadPersistedStore persistence
    case loaded of
      Left err -> expectationFailure (show err)
      Right value ->
        case getTask (taskId queuedTask) value of
          Left err -> expectationFailure (show err)
          Right task -> attemptState (currentAttempt task) `shouldBe` Starting
    closePersistence persistence

  it "keeps a pending insert when the task has left queued" $ withDatabase $ \persistence -> do
    store <- newTVarIO emptyStore
    inserted <-
      withMetadataPendingInsert persistence store $ \current ->
        (, taskId queuedTask) <$> insertTask queuedTask current
    inserted `shouldBe` Right ()
    persisted <- persistTask persistence startingTask
    persisted `shouldBe` Right ()
    recovered <- recoverJournal persistence
    recovered `shouldBe` Right ()
    loaded <- loadPersistedStore persistence
    case loaded of
      Left err -> expectationFailure (show err)
      Right value ->
        case getTask (taskId queuedTask) value of
          Left err -> expectationFailure (show err)
          Right task -> attemptState (currentAttempt task) `shouldBe` Starting

  it "replays a terminal transition that could not be committed" $ withSystemTempDirectory "home-agents-persistence" $ \directory -> do
    let path = directory </> "state.db"
    opened <- openPersistence path
    persistence <- either (fail . show) pure opened
    persisted <- persistTask persistence runningTask
    persisted `shouldBe` Right ()
    store <- newTVarIO (either (error . show) id (insertTask runningTask emptyStore))
    reader <- SQLite.open path
    SQLite.execute_ reader "BEGIN"
    _ <- SQLite.query_ reader "SELECT task_id FROM tasks" :: IO [SQLite.Only String]
    failed <-
      withMetadata persistence store $ \current ->
        (, taskId runningTask) <$> applyTaskEvent t2 (taskId runningTask) Complete current
    failed `shouldSatisfy` isLeft
    SQLite.execute_ reader "ROLLBACK"
    SQLite.close reader
    recovered <- recoverJournal persistence
    recovered `shouldBe` Right ()
    loaded <- loadPersistedStore persistence
    case loaded of
      Left err -> expectationFailure (show err)
      Right value ->
        case getTask (taskId runningTask) value of
          Left err -> expectationFailure (show err)
          Right task -> attemptState (currentAttempt task) `shouldBe` Succeeded
    closePersistence persistence

  it "replays a delete that could not be committed" $ withSystemTempDirectory "home-agents-persistence" $ \directory -> do
    let path = directory </> "state.db"
    opened <- openPersistence path
    persistence <- either (fail . show) pure opened
    persisted <- persistTask persistence queuedTask
    persisted `shouldBe` Right ()
    store <- newTVarIO (either (error . show) id (insertTask queuedTask emptyStore))
    reader <- SQLite.open path
    SQLite.execute_ reader "BEGIN"
    _ <- SQLite.query_ reader "SELECT task_id FROM tasks" :: IO [SQLite.Only String]
    failed <- deletePersistedTask persistence store (taskId queuedTask)
    failed `shouldSatisfy` isLeft
    SQLite.execute_ reader "ROLLBACK"
    SQLite.close reader
    recovered <- recoverJournal persistence
    recovered `shouldBe` Right ()
    loaded <- loadPersistedStore persistence
    case loaded of
      Left err -> expectationFailure (show err)
      Right value -> getTask (taskId queuedTask) value `shouldSatisfy` isLeft
    closePersistence persistence

  it "rejects an immediate delete whose expected task no longer matches" $ withDatabasePath $ \persistence databasePath -> do
    let intentPath = journalPathFor databasePath
    persisted <- persistTask persistence queuedTask
    persisted `shouldBe` Right ()
    let newer = queuedTask {taskCreatedAt = t1}
    replaced <- persistTask persistence newer
    replaced `shouldBe` Right ()
    store <- newTVarIO (either (error . show) id (insertTask queuedTask emptyStore))
    result <- deletePersistedTask persistence store (taskId queuedTask)
    result `shouldSatisfy` isLeft
    doesFileExist intentPath `shouldReturn` False
    loaded <- loadPersistedStore persistence
    case loaded of
      Left err -> expectationFailure (show err)
      Right value -> getTask (taskId queuedTask) value `shouldBe` Right newer

  it "does not replay a delete tombstone over a newer task" $ withSystemTempDirectory "home-agents-persistence" $ \directory -> do
    let path = directory </> "state.db"
    opened <- openPersistence path
    persistence <- either (fail . show) pure opened
    persisted <- persistTask persistence queuedTask
    persisted `shouldBe` Right ()
    store <- newTVarIO (either (error . show) id (insertTask queuedTask emptyStore))
    reader <- SQLite.open path
    SQLite.execute_ reader "BEGIN"
    _ <- SQLite.query_ reader "SELECT task_id FROM tasks" :: IO [SQLite.Only String]
    failed <- deletePersistedTask persistence store (taskId queuedTask)
    failed `shouldSatisfy` isLeft
    SQLite.execute_ reader "ROLLBACK"
    SQLite.close reader
    let newer = queuedTask {taskCreatedAt = t1}
    replaced <- persistTask persistence newer
    replaced `shouldBe` Right ()
    recovered <- recoverJournal persistence
    recovered `shouldSatisfy` isLeft
    loaded <- loadPersistedStore persistence
    case loaded of
      Left err -> expectationFailure (show err)
      Right value -> getTask (taskId queuedTask) value `shouldBe` Right newer
    closePersistence persistence

  it "preserves the log cache when publishing a task snapshot" $ do
    let inserted = either (error . show) id (insertTask queuedTask emptyStore)
        (_, withLog) = either (error . show) id (appendLogMessage (taskId queuedTask) t0 AgentStream InfoLevel "line" inserted)
        transitioned = either (error . show) id (applyTaskEvent t0 (taskId queuedTask) Dispatch inserted)
        transitionedTask = either (error . show) id (getTask (taskId queuedTask) transitioned)
        published = publishTask transitionedTask withLog
    logsFor (taskId queuedTask) published `shouldBe` logsFor (taskId queuedTask) withLog
    logsFor (taskId queuedTask) published `shouldSatisfy` (\entries -> length entries == 1)

  it "does not publish a metadata change when the database write fails" $ do
    withSystemTempDirectory "home-agents-persistence" $ \directory -> do
      opened <- openPersistence (directory </> "state.db")
      persistence <- case opened of
        Left err -> expectationFailure (show err) >> fail "unreachable"
        Right value -> pure value
      store <- newTVarIO emptyStore
      closePersistence persistence
      result <-
        withMetadataPendingInsert persistence store $ \current ->
          (, taskId queuedTask) <$> insertTask queuedTask current
      case result of
        Left (StorePersistenceError _) -> pure ()
        other -> expectationFailure ("expected persistence failure, got " <> show other)
      getTasks <$> readTVarIO store `shouldReturn` []
      later <- withMetadataPendingInsert persistence store $ \current -> (, taskId queuedTask) <$> insertTask queuedTask current
      case later of
        Left (StorePersistenceError message) -> message `shouldSatisfy` T.isInfixOf "unavailable"
        other -> expectationFailure ("expected the persistence boundary to stay closed, got " <> show other)

journalPathFor :: FilePath -> FilePath
journalPathFor databasePath = databasePath <> ".journal" </> "task-task-persist.intent"

withDatabase :: (Persistence -> IO a) -> IO a
withDatabase action = withDatabasePath (\persistence _ -> action persistence)

withDatabasePath :: (Persistence -> FilePath -> IO a) -> IO a
withDatabasePath action =
  withSystemTempDirectory "home-agents-persistence" $ \directory -> do
    let databasePath = directory </> "state.db"
    bracket
      (do
        opened <- openPersistence databasePath
        either (fail . show) pure opened
      )
      closePersistence
      (\persistence -> action persistence databasePath)

taskWithIds :: T.Text -> T.Text -> Task
taskWithIds rawTaskId rawAttemptId =
  newTask
    (rightOrFail (mkTaskId rawTaskId))
    (rightOrFail (mkAttemptId rawAttemptId))
    (taskClient queuedTask)
    t0
    (taskSpec queuedTask)

transitionedTask :: Task -> [TaskEvent] -> Task
transitionedTask task events =
  case foldl step (insertTask task emptyStore) events of
    Left err -> error (show err)
    Right store -> rightOrFail (getTask (taskId task) store)
  where
    step store event = store >>= applyTaskEvent t1 (taskId task) event

rightOrFail :: Show e => Either e a -> a
rightOrFail = either (error . show) id

openOrFail :: FilePath -> IO Persistence
openOrFail path = do
  opened <- openPersistence path
  either (\err -> expectationFailure (show err) >> fail "unreachable") pure opened

queuedTask :: Task
queuedTask =
  newTask
    (either (error . show) id (mkTaskId "task-persist"))
    (either (error . show) id (mkAttemptId "attempt-persist"))
    (either (error . show) id (mkClientLabel "test"))
    t0
    TaskSpec
      { taskPrompt = "persist me"
      , taskRepository = Just "demo"
      , taskModel = Just "example/model"
      , taskResources = Just (Resources (Just 2) (Just 512) (Just 60))
      , taskSessionFile = Nothing
      }

terminalTask :: Task
terminalTask =
  case applyTaskEvent t0 (taskId queuedTask) Dispatch =<< insertTask queuedTask emptyStore of
    Left err -> error (show err)
    Right store1 ->
      case applyTaskEvent t1 (taskId queuedTask) AgentReady store1 of
        Left err -> error (show err)
        Right store2 ->
          case applyTaskEvent t2 (taskId queuedTask) Complete store2 of
            Left err -> error (show err)
            Right store3 -> either (error . show) id (getTask (taskId queuedTask) store3)

startingTask :: Task
startingTask =
  case applyTaskEvent t1 (taskId queuedTask) Dispatch =<< insertTask queuedTask emptyStore of
    Left err -> error (show err)
    Right store -> either (error . show) id (getTask (taskId queuedTask) store)

runningTask :: Task
runningTask =
  case applyTaskEvent t1 (taskId queuedTask) AgentReady =<< insertTask startingTask emptyStore of
    Left err -> error (show err)
    Right store -> either (error . show) id (getTask (taskId queuedTask) store)

resumeOnce :: Task -> Task
resumeOnce task =
  case resumeTask t2 (taskId task) (either (error . show) id (mkAttemptId "attempt-resume")) =<< insertTask task emptyStore of
    Left err -> error (show err)
    Right store -> either (error . show) id (getTask (taskId task) store)

lengthAttempts :: Task -> Int
lengthAttempts = length . (\(x :| xs) -> x : xs) . taskAttempts

t0 :: UTCTime
t0 = UTCTime (fromGregorian 2026 12 10) 0

t1 :: UTCTime
t1 = UTCTime (fromGregorian 2026 12 10) 1.123456

t2 :: UTCTime
t2 = UTCTime (fromGregorian 2026 12 10) 2
