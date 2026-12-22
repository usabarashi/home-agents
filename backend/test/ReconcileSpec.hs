{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Data.Time.Clock (UTCTime (..))
import Data.Time.Calendar (fromGregorian)
import Control.Concurrent.STM (newTVarIO)
import HomeAgents.Persistence (closePersistence, loadPersistedStore, openPersistence, persistTask)
import HomeAgents.Store (emptyStore, getTask, insertTask, resumeLaunchStep, setAttemptStep)
import HomeAgents.Store.Log (appendLogMessageToFile, newLogWriter, readLogEntries, taskLogPath)
import HomeAgents.Types (AttemptId, LogEntry (..), LogLevel (..), LogStream (..), TaskId, TaskSpec (..), TaskState (..), attemptState, attemptStep, currentAttempt, mkAttemptId, mkClientLabel, mkTaskId, newTask)
import System.Directory (createDirectory, createDirectoryIfMissing, doesDirectoryExist, doesFileExist)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (CreateProcess (env), readCreateProcessWithExitCode, readProcessWithExitCode, proc)
import Test.Hspec

main :: IO ()
main = hspec $ do
  describe "manual reconciliation command" $ do
    it "fails a retained pending-resume attempt and records the reason" $
      withSystemTempDirectory "home-agents-reconcile" $ \root -> do
        let database = root </> "metadata.db"
            logRoot = root </> "logs"
            taskId = either (error . show) id (mkTaskId "task-1")
            attemptId = either (error . show) id (mkAttemptId "attempt-1")
            wrongEnv = [("HOME_AGENTS_DATABASE", root </> "wrong.db"), ("HOME_AGENTS_LOG_ROOT", root </> "wrong-logs")]
        opened <- openPersistence database
        persistence <- either (error . show) pure opened
        let task = newTask taskId attemptId (either (error . show) id (mkClientLabel "test")) testNow (TaskSpec "prompt" Nothing Nothing Nothing Nothing [])
        let pendingStore = either (error . show) id (setAttemptStep testNow taskId (Just resumeLaunchStep) (either (error . show) id (insertTask task emptyStore)))
        seeded <- persistTask persistence (either (error . show) id (getTask taskId pendingStore))
        seeded `shouldBe` Right ()
        existing <- appendExistingLog database logRoot taskId
        existing `shouldBe` Right ()
        (preflightCode, preflightOut, preflightErr) <-
          runWithEnv wrongEnv ["--database", database, "--log-root", logRoot, "--task", "task-1", "--attempt", "attempt-1"]
        preflightCode `shouldBe` ExitSuccess
        preflightErr `shouldBe` ""
        preflightOut `shouldContain` "state=ready"
        (code, out, err) <-
          runWithEnv wrongEnv
            [ "--database", database
            , "--log-root", logRoot
            , "--task", "task-1"
            , "--attempt", "attempt-1"
            , "--reason", "verified old unit inactive"
            , "--apply"
            , "--confirm", "task-1"
            ]
        code `shouldBe` ExitSuccess
        err `shouldBe` ""
        out `shouldContain` "state=failed"
        loaded <- either (error . show) pure =<< loadPersistedStore persistence
        case getTask taskId loaded of
          Left errValue -> expectationFailure (show errValue)
          Right taskValue -> do
            attemptState (currentAttempt taskValue) `shouldBe` Failed
            attemptStep (currentAttempt taskValue) `shouldBe` Nothing
        let logFile = taskLogPath logRoot taskId
        exists <- doesFileExist logFile
        exists `shouldBe` True
        logBytes <- readFile logFile
        logBytes `shouldContain` "manual reconciliation: verified old unit inactive"
        logEntries <- either (error . show) pure =<< readLogEntries logFile
        map logSeq logEntries `shouldBe` [1, 2]
        map logMessage logEntries `shouldBe` ["existing entry", "manual reconciliation: verified old unit inactive"]
        doesDirectoryExist (root </> "wrong-logs") `shouldReturn` False
        (againCode, _, againErr) <-
          run
            [ "--database", database
            , "--log-root", logRoot
            , "--task", "task-1"
            , "--attempt", "attempt-1"
            , "--reason", "retry"
            , "--apply"
            , "--confirm", "task-1"
            ]
        againCode `shouldBe` ExitFailure 1
        againErr `shouldContain` "not a retained pending resume"
        closePersistence persistence

    it "reports a log write failure after the transition" $
      withSystemTempDirectory "home-agents-reconcile-log-failure" $ \root -> do
        let database = root </> "metadata.db"
            badLogRoot = root </> "bad-logs"
            taskId = either (error . show) id (mkTaskId "task-1")
            attemptId = either (error . show) id (mkAttemptId "attempt-1")
        seeded <- seedPending database taskId attemptId
        seeded `shouldBe` Right ()
        createDirectory badLogRoot
        writeFile (badLogRoot </> "tasks") "not a directory"
        (code, _, err) <-
          run
            [ "--database", database
            , "--log-root", badLogRoot
            , "--task", "task-1"
            , "--attempt", "attempt-1"
            , "--reason", "verified old unit inactive"
            , "--apply"
            , "--confirm", "task-1"
            ]
        code `shouldBe` ExitFailure 1
        err `shouldContain` "task transitioned to failed but log write failed"
        reopened <- either (error . show) pure =<< openPersistence database
        loaded <- either (error . show) pure =<< loadPersistedStore reopened
        case getTask taskId loaded of
          Left errValue -> expectationFailure (show errValue)
          Right taskValue -> attemptState (currentAttempt taskValue) `shouldBe` Failed
        closePersistence reopened
        (againCode, _, againErr) <-
          run
            [ "--database", database
            , "--log-root", badLogRoot
            , "--task", "task-1"
            , "--attempt", "attempt-1"
            , "--reason", "retry"
            , "--apply"
            , "--confirm", "task-1"
            ]
        againCode `shouldBe` ExitFailure 1
        againErr `shouldContain` "not a retained pending resume"



    it "refuses to transition when the existing log is malformed" $
      withSystemTempDirectory "home-agents-reconcile-bad-log" $ \root -> do
        let database = root </> "metadata.db"
            logRoot = root </> "logs"
            taskId = either (error . show) id (mkTaskId "task-1")
            attemptId = either (error . show) id (mkAttemptId "attempt-1")
            logFile = taskLogPath logRoot taskId
        seeded <- seedPending database taskId attemptId
        seeded `shouldBe` Right ()
        createDirectoryIfMissing True (takeDirectory logFile)
        writeFile logFile "not json\n"
        (code, _, err) <-
          run
            [ "--database", database
            , "--log-root", logRoot
            , "--task", "task-1"
            , "--attempt", "attempt-1"
            , "--reason", "verified old unit inactive"
            , "--apply"
            , "--confirm", "task-1"
            ]
        code `shouldBe` ExitFailure 1
        err `shouldContain` "cannot parse"
        reopened <- either (error . show) pure =<< openPersistence database
        loaded <- either (error . show) pure =<< loadPersistedStore reopened
        case getTask taskId loaded of
          Left errValue -> expectationFailure (show errValue)
          Right taskValue -> do
            attemptState (currentAttempt taskValue) `shouldBe` Queued
            attemptStep (currentAttempt taskValue) `shouldBe` Just resumeLaunchStep
        closePersistence reopened


    it "rejects empty path arguments before changing the task" $
      withSystemTempDirectory "home-agents-reconcile-empty-path" $ \root -> do
        let database = root </> "metadata.db"
            taskId = either (error . show) id (mkTaskId "task-1")
            attemptId = either (error . show) id (mkAttemptId "attempt-1")
        seeded <- seedPending database taskId attemptId
        seeded `shouldBe` Right ()
        (logCode, _, logErr) <-
          run
            [ "--database", database
            , "--log-root", ""
            , "--task", "task-1"
            , "--attempt", "attempt-1"
            , "--reason", "verified old unit inactive"
            , "--apply"
            , "--confirm", "task-1"
            ]
        logCode `shouldBe` ExitFailure 2
        logErr `shouldContain` "--log-root must not be empty"
        (dbCode, _, dbErr) <-
          run
            [ "--database", ""
            , "--log-root", (root </> "logs")
            , "--task", "task-1"
            , "--attempt", "attempt-1"
            , "--reason", "verified old unit inactive"
            , "--apply"
            , "--confirm", "task-1"
            ]
        dbCode `shouldBe` ExitFailure 2
        dbErr `shouldContain` "--database must not be empty"
        reopened <- either (error . show) pure =<< openPersistence database
        loaded <- either (error . show) pure =<< loadPersistedStore reopened
        case getTask taskId loaded of
          Left errValue -> expectationFailure (show errValue)
          Right taskValue -> do
            attemptState (currentAttempt taskValue) `shouldBe` Queued
            attemptStep (currentAttempt taskValue) `shouldBe` Just resumeLaunchStep
        closePersistence reopened
appendExistingLog :: FilePath -> FilePath -> TaskId -> IO (Either String ())
appendExistingLog database logRoot taskId = do
  opened <- openPersistence database
  case opened of
    Left err -> pure (Left (show err))
    Right persistence -> do
      loaded <- loadPersistedStore persistence
      case loaded of
        Left err -> closePersistence persistence >> pure (Left (show err))
        Right store -> do
          storeVar <- newTVarIO store
          writer <- newLogWriter
          result <- appendLogMessageToFile writer (taskLogPath logRoot taskId) taskId testNow RunnerStream InfoLevel "existing entry" storeVar
          closePersistence persistence
          pure (either (Left . show) (const (Right ())) result)

seedPending :: FilePath -> TaskId -> AttemptId -> IO (Either String ())
seedPending database taskId attemptId = do
  opened <- openPersistence database
  case opened of
    Left err -> pure (Left (show err))
    Right persistence -> do
      let task = newTask taskId attemptId (either (error . show) id (mkClientLabel "test")) testNow (TaskSpec "prompt" Nothing Nothing Nothing Nothing [])
          pending = either (error . show) id (setAttemptStep testNow taskId (Just resumeLaunchStep) (either (error . show) id (insertTask task emptyStore)))
          pendingTask = either (error . show) id (getTask taskId pending)
      result <- persistTask persistence pendingTask
      closePersistence persistence
      pure (either (Left . show) (const (Right ())) result)


run :: [String] -> IO (ExitCode, String, String)
run args = readProcessWithExitCode "home-agents-reconcile" args ""

runWithEnv :: [(String, String)] -> [String] -> IO (ExitCode, String, String)
runWithEnv values args = do
  base <- getEnvironment
  let cleaned = filter (\(name, _) -> name `notElem` map fst values) base
      command = (proc "home-agents-reconcile" args) {env = Just (values <> cleaned)}
  readCreateProcessWithExitCode command ""

testNow :: UTCTime
testNow = UTCTime (fromGregorian 2026 12 13) 0
