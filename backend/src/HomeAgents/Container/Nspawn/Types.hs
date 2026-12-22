{-# LANGUAGE DerivingStrategies #-}

module HomeAgents.Container.Nspawn.Types
  ( NspawnConfig (..)
  , NspawnHooks (..)
  , LaunchMode (..)
  , defaultNspawnHooks
  , InvalidTaskId (..)
  , WorkspaceExists (..)
  , WorkspaceCreateFailed (..)
  , WorkspaceOwnershipFailed (..)
  , ContainerSlot (..)
  , ExitObservation (..)
  , RunningContainer (..)
  , slotGeneration
  , resumeErrorCode
  ) where

import Control.Exception (Exception)
import HomeAgents.Container.Unit (UnitPresence)
import Control.Concurrent (ThreadId)
import Control.Concurrent.MVar (MVar)
import HomeAgents.Types (AttemptId)
import qualified HomeAgents.Container.Resume as Resume
import System.Exit (ExitCode)
import System.Posix.Types (CPid)
import System.Process (ProcessHandle)

data NspawnConfig = NspawnConfig
  { nspawnExecutable :: FilePath
  , nspawnRootfs :: FilePath
  , nspawnWorkspaceRoot :: FilePath
  , nspawnPiPath :: FilePath
  , nspawnModel :: String
  , nspawnStore :: FilePath
  , nspawnPiSettings :: Maybe FilePath
  , nspawnAgentsMd :: Maybe FilePath
  , nspawnCpuCores :: Int
  , nspawnMemoryMiB :: Int
  , nspawnHooks :: NspawnHooks
  }

data NspawnHooks = NspawnHooks
  { hookSetOwner :: Maybe (FilePath -> IO ())
  , hookRemoveWorkspace :: Maybe (FilePath -> IO ())
  , hookBeforeSpawn :: Maybe (IO ())
  , hookAfterSpawn :: Maybe (ProcessHandle -> IO ())
  , hookTerminate :: Maybe (ProcessHandle -> IO Bool)
  , hookAfterStop :: Maybe (IO ())
  , hookStartUnit :: Maybe (String -> IO (Either String ()))
  , hookUnitPresence :: Maybe (String -> IO UnitPresence)
  , hookSystemd :: Bool
  }

defaultNspawnHooks :: NspawnHooks
defaultNspawnHooks = NspawnHooks Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing False

data LaunchMode
  = FreshLaunch
  | ResumeLaunch AttemptId Integer
  deriving (Eq, Show)


data InvalidTaskId = InvalidTaskId deriving (Show)
instance Exception InvalidTaskId

data WorkspaceExists = WorkspaceExists deriving (Show)
instance Exception WorkspaceExists

data WorkspaceCreateFailed = WorkspaceCreateFailed deriving (Show)
instance Exception WorkspaceCreateFailed

data WorkspaceOwnershipFailed = WorkspaceOwnershipFailed deriving (Show)
instance Exception WorkspaceOwnershipFailed

data ContainerSlot
  = Reserved Integer
  | Active Integer RunningContainer
  | CleanupPending Integer RunningContainer
  | Cleaning Integer RunningContainer
  | DestroyFailed Integer RunningContainer

data ExitObservation
  = ExitObserved ExitCode
  | ExitObservationFailed
  deriving (Eq, Show)

data RunningContainer
  = LiveContainer (Maybe ProcessHandle) (IO (Maybe ExitCode)) (Maybe String) (MVar ExitObservation) (Maybe CPid) ThreadId
  | RecoveredContainer String String
  | FinishedContainer


slotGeneration :: ContainerSlot -> Integer
slotGeneration slot = case slot of
  Reserved generation -> generation
  Active generation _ -> generation
  CleanupPending generation _ -> generation
  Cleaning generation _ -> generation
  DestroyFailed generation _ -> generation

resumeErrorCode :: Resume.ResumeError -> String
resumeErrorCode err = case err of
  Resume.ResumeNotStopped -> "not_stopped"
  Resume.ResumeGenerationMismatch -> "generation_mismatch"
  Resume.ResumeStaleGeneration -> "stale_generation"
  Resume.ResumeFenced -> "fenced"
  Resume.ResumeAlreadyClaimed -> "already_claimed"
  Resume.ResumeAlreadyStarted -> "already_started"
  Resume.ResumeClaimActive -> "claim_active"
  Resume.ResumeStartBeforeClaim -> "start_before_claim"
  Resume.ResumeStartGenerationMismatch -> "start_generation_mismatch"
  Resume.ResumeStopPending -> "stop_pending"

