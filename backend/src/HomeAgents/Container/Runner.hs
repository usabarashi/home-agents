{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.Container.Runner
  ( nspawnSpawn
  , nspawnStop
  , nspawnResumeStatus
  , nspawnClaimResume
  , nspawnStartResume
  , nspawnFenceResume
  ) where

import Control.Concurrent (threadDelay)
import qualified Data.Text as T
import HomeAgents.Container
import HomeAgents.Container.Client (sendContainerRequest)
import HomeAgents.Container.Resume (ClaimPhase (..))
import HomeAgents.Runner (RunnerResumeClaim, RunnerResumeStart, RunnerResumeStatus, RunnerSpawn, RunnerStop, RunnerTarget (..), RunnerTargetBackend (..))
import HomeAgents.Types (Attachment, AttemptId, TaskId, TaskSpec (taskAttachments, taskPrompt), mkTaskId, taskIdText)
import System.Exit (ExitCode (..))
import System.IO (IOMode (ReadMode), openFile)
import System.Timeout (timeout)

nspawnSpawn :: FilePath -> RunnerSpawn
nspawnSpawn socket tid _workspace spec = do
  response <- sendContainerRequest socket (StartContainer tid (taskPrompt spec) (taskAttachments spec))
  case response of
    Left err -> pure (Left err)
    Right (ContainerStarted containerId) -> do
      outHandle <- openFile "/dev/null" ReadMode
      errHandle <- openFile "/dev/null" ReadMode
      pure (Right (Just outHandle, Just errHandle, RunnerTarget (T.unpack (taskIdText tid)) (waitFor socket tid) (ContainerProcess containerId)))
    Right (ContainerFailed code) -> pure (Left code)
    Right _ -> pure (Left "unexpected start response")

nspawnResumeStatus :: FilePath -> RunnerResumeStatus
nspawnResumeStatus socket tid = do
  response <- sendContainerRequest socket (ResumeStatus tid)
  pure $ case response of
    Right (ContainerResumeStatus generation) -> Right generation
    Right (ContainerFailed code) -> Left code
    Left err -> Left err
    _ -> Left "unexpected resume status response"

nspawnClaimResume :: FilePath -> RunnerResumeClaim
nspawnClaimResume socket tid aid expected = do
  response <- sendContainerRequest socket (ClaimResume tid aid expected)
  pure $ case response of
    Right ContainerResumeClaimed -> Right Claimed
    Right ContainerResumeStarted -> Right Started
    Right (ContainerFailed code) -> Left code
    Left err -> Left err
    _ -> Left "unexpected resume claim response"

nspawnFenceResume :: FilePath -> TaskId -> AttemptId -> IO (Either String (Maybe ClaimPhase))
nspawnFenceResume socket tid aid = do
  response <- timeout fenceTimeoutMicros (sendContainerRequest socket (FenceResume tid aid))
  pure $ case response of
    Nothing -> Left "fence_timeout"
    Just (Right ContainerFenced) -> Right Nothing
    Just (Right ContainerResumeClaimed) -> Right (Just Claimed)
    Just (Right ContainerResumeStarted) -> Right (Just Started)
    Just (Right (ContainerFailed code)) -> Left code
    Just (Left err) -> Left err
    Just _ -> Left "unexpected fence response"

fenceTimeoutMicros :: Int
fenceTimeoutMicros = 5000000

nspawnStartResume :: FilePath -> RunnerResumeStart
nspawnStartResume socket tid aid expected prompt attachments = do
  response <- sendContainerRequest socket (StartResume tid aid expected prompt attachments)
  pure $ case response of
    Right ContainerResumeStarted ->
      Right (RunnerTarget (T.unpack (taskIdText tid)) (waitFor socket tid) (ContainerProcess (T.unpack (taskIdText tid))))
    Right (ContainerFailed code) -> Left code
    Left err -> Left err
    _ -> Left "unexpected resume start response"

nspawnStop :: FilePath -> RunnerStop
nspawnStop socket _ target = do
  case mkTaskId (T.pack (runnerTargetId target)) of
    Left err -> ioError (userError (show err))
    Right tid -> do
      response <- sendContainerRequest socket (StopContainer tid)
      case response of
        Right ContainerStopped -> pure ()
        Right (ContainerFailed code) -> ioError (userError code)
        Left err -> ioError (userError err)
        _ -> ioError (userError "unexpected stop response")

waitFor :: FilePath -> TaskId -> IO ExitCode
waitFor socket tid = go (0 :: Int)
  where
    maxConsecutiveFailures = 30
    go failures = do
      response <- timeout 5000000 (sendContainerRequest socket (WaitContainer tid))
      case response of
        Just (Right (ContainerExited code signal)) -> pure (exitFor code signal)
        Just (Right (ContainerFailed "not_found")) -> pure (ExitFailure 125)
        Just (Right (ContainerFailed "exit_status_unavailable")) -> pure (ExitFailure 125)
        Just (Right (ContainerFailed "not_ready")) -> threadDelay 100000 >> go 0
        Just (Right (ContainerFailed "timeout")) -> retry failures
        Just (Right (ContainerFailed _)) -> retry failures
        Just (Left _) -> retry failures
        Just _ -> retry failures
        Nothing -> retry failures
    retry failures =
      if failures + 1 >= maxConsecutiveFailures
        then pure (ExitFailure 125)
        else threadDelayOrRetry failures
    threadDelayOrRetry failures = threadDelay 100000 >> go (failures + 1)

exitFor :: Int -> Maybe Int -> ExitCode
exitFor 0 Nothing = ExitSuccess
exitFor code Nothing = ExitFailure code
exitFor _ (Just signal) = ExitFailure (128 + signal)
