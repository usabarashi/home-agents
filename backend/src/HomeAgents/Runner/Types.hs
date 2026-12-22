{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.Runner.Types
  ( RunnerTargetBackend (..)
  , RunnerTarget (..)
  , RunnerSpawn
  , RunnerStop
  , RunnerResumeStatus
  , RunnerResumeClaim
  , RunnerResumeStart
  , RunnerConfig (..)
  ) where

import Control.Concurrent.STM (TVar)
import Control.Concurrent.MVar (MVar)
import Control.Concurrent.QSem (QSem)
import Data.Text (Text)
import HomeAgents.Container.Resume (ClaimPhase)
import HomeAgents.Persistence (Persistence)
import HomeAgents.Store (Store)
import HomeAgents.Store.Log (LogWriter)
import HomeAgents.Types (Attachment, AttemptId, TaskId, TaskSpec)
import System.Exit (ExitCode)
import System.IO (Handle)
import System.Process (ProcessHandle)
import System.Posix.Types (CPid)
import Data.Map.Strict (Map)
import qualified Control.Concurrent.STM as STM

data RunnerTargetBackend
  = LocalProcess ProcessHandle (Maybe CPid)
  | ContainerProcess String -- ^ Identifier assigned by the container backend.

data RunnerTarget = RunnerTarget
  { runnerTargetId :: String
  , runnerTargetWait :: IO ExitCode
  , runnerTargetBackend :: RunnerTargetBackend
  }

type RunnerSpawn = TaskId -> FilePath -> TaskSpec -> IO (Either String (Maybe Handle, Maybe Handle, RunnerTarget))

type RunnerStop = Int -> RunnerTarget -> IO ()

type RunnerResumeStatus = TaskId -> IO (Either String (Maybe Integer))

type RunnerResumeClaim = TaskId -> AttemptId -> Integer -> IO (Either String ClaimPhase)

type RunnerResumeStart = TaskId -> AttemptId -> Integer -> Text -> [Attachment] -> IO (Either String RunnerTarget)


data RunnerConfig = RunnerConfig
  { runnerSpawn :: RunnerSpawn
  , runnerStop :: RunnerStop
  , runnerMaxConcurrency :: Int
  , runnerDefaultTimeoutSeconds :: Int
  , runnerTermGraceSeconds :: Int
  , runnerLogRoot :: FilePath
  , runnerWorkspaceRoot :: FilePath
  , runnerSessionRoot :: Maybe FilePath
  , runnerResumeSupported :: Bool
  , runnerResumeStatus :: Maybe RunnerResumeStatus
  , runnerResumeClaim :: Maybe RunnerResumeClaim
  , runnerResumeStart :: Maybe RunnerResumeStart
  , runnerSlotWaitHook :: Maybe (IO ())
  }

