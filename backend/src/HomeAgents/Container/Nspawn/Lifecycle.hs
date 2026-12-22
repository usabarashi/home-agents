{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module HomeAgents.Container.Nspawn.Lifecycle where

import Control.Concurrent (ThreadId, killThread, threadDelay)
import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, readMVar, tryReadMVar)
import Control.Exception (IOException, SomeAsyncException, SomeException, catch, finally, fromException, mask, throwIO, try)
import Control.Monad (void, when)
import Data.List (isPrefixOf)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import qualified Data.Text as T
import Data.Time.Clock (getCurrentTime)
import HomeAgents.Container.Nspawn.Attachments (attachmentTaskDirectory)
import HomeAgents.Container.Nspawn.Types
import HomeAgents.Container.Nspawn.Workspace (removeLaunchArtifacts, removeTaskState, reservedContainerId)
import HomeAgents.Container.Resume (ClaimPhase)
import qualified HomeAgents.Container.Resume as Resume
import qualified HomeAgents.Container.State as State
import HomeAgents.Container.Unit (UnitPresence (..), UnitStopResult (..), stopUnit, stopUnitDetailed, unitPresence, waitUnitExit)
import qualified HomeAgents.PiSession as PiSession
import HomeAgents.Types (TaskId, taskIdText)
import System.Directory (doesDirectoryExist, removeDirectoryRecursive)
import System.Exit (ExitCode (..))
import System.IO.Error (isDoesNotExistError)
import System.Posix.Signals (nullSignal, sigKILL, sigTERM, signalProcess)
import System.Posix.Types (CPid)
import System.Process (ProcessHandle, getPid, terminateProcess, waitForProcess)
import System.Timeout (timeout)

recordStopped :: NspawnConfig -> String -> Integer -> IO (Either String ())
recordStopped config containerId generation = do
  now <- getCurrentTime
  Resume.transitionResumeStateIO (nspawnWorkspaceRoot config) (T.pack containerId) $ \state ->
    pure $ case Resume.stopVerifiedAt now generation state of
      Left err -> Left (resumeErrorCode err)
      Right next -> Right ((), next)

runResumeAction :: forall a. IO (Either String a) -> IO (Either String a)
runResumeAction action = do
  result <- try action :: IO (Either SomeException (Either String a))
  case result of
    Left err
      | Just (_ :: SomeAsyncException) <- fromException err -> throwIO err
      | otherwise -> pure (Left "resume_io_failed")
    Right value -> pure value

prepareStop :: NspawnConfig -> String -> Integer -> IO (Either String ())
prepareStop config containerId generation = do
  result <- runResumeAction $
    Resume.transitionResumeStateIO (nspawnWorkspaceRoot config) (T.pack containerId) $ \state ->
      pure $ case Resume.beginStop generation state of
        Left err -> Left (resumeErrorCode err)
        Right next -> Right ((), next)
  pure (either (const (Left "stop_preflight_failed")) (const (Right ())) result)

finishStop :: NspawnConfig -> String -> Integer -> IO (Either String ())
finishStop config containerId generation = do
  result <- runResumeAction (recordStopped config containerId generation)
  pure (either (const (Left "stop_state_failed")) (const (Right ())) result)

removeResumeArtifacts :: NspawnConfig -> String -> IO (Either String ())
removeResumeArtifacts config containerId = do
  result <- try (Resume.removeResumeStateLocked (nspawnWorkspaceRoot config) (T.pack containerId)) :: IO (Either IOException ())
  pure (either (const (Left "destroy_failed")) (const (Right ())) result)

waitContainer :: MVar (Map String ContainerSlot) -> String -> IO (Either String (Int, Maybe Int))
waitContainer containers containerId = do
  current <- readMVar containers
  case Map.lookup containerId current of
    Nothing -> pure (Left "not_found")
    Just (Reserved _) -> pure (Left "not_ready")
    Just (CleanupPending _ _) -> pure (Left "not_ready")
    Just (Cleaning _ _) -> pure (Left "not_ready")
    Just (DestroyFailed _ _) -> pure (Left "not_ready")
    Just (Active _ (RecoveredContainer _ _)) -> pure (Left "exit_status_unavailable")
    Just (Active _ FinishedContainer) -> pure (Left "exit_status_unavailable")
    Just (Active _ (LiveContainer _ _ _ exitVar _ _)) -> do
      result <- tryReadMVar exitVar
      pure $ case result of
        Nothing -> Left "not_ready"
        Just ExitObservationFailed -> Left "exit_status_unavailable"
        Just (ExitObserved ExitSuccess) -> Right (0, Nothing)
        Just (ExitObserved (ExitFailure code)) -> Right (code, Nothing)


completeStop :: UnitStopResult -> MVar ExitObservation -> IO Bool
completeStop = completeStopWith stopObservationTimeoutMicros

completeStopWith :: Int -> UnitStopResult -> MVar ExitObservation -> IO Bool
completeStopWith _ UnitStopped _ = pure True
completeStopWith _ (UnitStopError _) _ = pure False
completeStopWith micros UnitStopAbsent exitVar = do
  exited <- timeout micros (readMVar exitVar)
  pure $ case exited of
    Just (ExitObserved _) -> True
    _ -> False

stopObservationTimeoutMicros :: Int
stopObservationTimeoutMicros = 5000000

cleanupWaiterOnSuccess :: ThreadId -> IO (Either String ()) -> IO (Either String ())
cleanupWaiterOnSuccess waiter action = do
  result <- action
  case result of
    Right () -> killThread waiter
    Left _ -> pure ()
  pure result

stopContainer :: NspawnConfig -> MVar (Map String ContainerSlot) -> String -> IO (Either String ())
stopContainer config containers containerId = do
  current <- readMVar containers
  case Map.lookup containerId current of
    Nothing -> pure (Left "not_found")
    Just (Reserved _) -> pure (Left "not_ready")
    Just (CleanupPending _ _) -> pure (Left "not_ready")
    Just (Cleaning _ _) -> pure (Left "not_ready")
    Just (DestroyFailed _ _) -> pure (Left "not_ready")
    Just (Active generation (RecoveredContainer unit _)) -> do
      prepared <- prepareStop config containerId generation
      case prepared of
        Left _ -> pure (Left "stop_preflight_failed")
        Right () -> do
          result <- stopUnit unit
          case result of
            Left _ -> pure (Left "stop_failed")
            Right () -> do
              maybe (pure ()) id (hookAfterStop (nspawnHooks config))
              finishStop config containerId generation
    Just (Active generation (LiveContainer _ _ (Just unit) exitVar _ _)) -> do
      prepared <- prepareStop config containerId generation
      case prepared of
        Left _ -> pure (Left "stop_preflight_failed")
        Right () -> do
          result <- stopUnitDetailed unit
          completed <- completeStop result exitVar
          if completed
            then do
              maybe (pure ()) id (hookAfterStop (nspawnHooks config))
              finishStop config containerId generation
            else pure (Left "stop_failed")
    Just (Active _ (LiveContainer Nothing _ Nothing _ _ _)) -> pure (Left "not_ready")
    Just (Active generation FinishedContainer) -> do
      prepared <- prepareStop config containerId generation
      case prepared of
        Left _ -> pure (Left "stop_preflight_failed")
        Right () -> do
          maybe (pure ()) id (hookAfterStop (nspawnHooks config))
          finishStop config containerId generation
    Just (Active generation (LiveContainer (Just process) _ Nothing _ groupId _)) -> do
      prepared <- prepareStop config containerId generation
      case prepared of
        Left _ -> pure (Left "stop_preflight_failed")
        Right () -> do
          reaped <- terminateHandle config process groupId
          if reaped
            then do
              maybe (pure ()) id (hookAfterStop (nspawnHooks config))
              finishStop config containerId generation
            else ioError (userError "stop_failed")

destroyContainer :: NspawnConfig -> MVar (Map String ContainerSlot) -> String -> IO (Either String ())
destroyContainer config containers containerId
  | reservedContainerId containerId = pure (Left "not_ready")
  | otherwise = mask $ \restore ->
  Resume.withResumeTaskLock (nspawnWorkspaceRoot config) (T.pack containerId) $ do
    resume <- Resume.readResumeState (nspawnWorkspaceRoot config) (T.pack containerId)
    case resume of
      Left _ -> pure (Left "not_ready")
      Right state | Resume.blocksDestroy state -> pure (Left "not_ready")
      Right state -> do
        transition <- modifyMVar containers $ \current ->
          case Map.lookup containerId current of
            Nothing -> pure (current, Left "not_found")
            Just (Active generation container) -> pure (Map.insert containerId (Cleaning generation container) current, Right (generation, container))
            Just (DestroyFailed generation container) -> pure (Map.insert containerId (Cleaning generation container) current, Right (generation, container))
            Just _ -> pure (current, Left "not_ready")
        case transition of
          Left "not_found"
            | Resume.resumeStoppedGeneration state /= Nothing -> do
                removed <- try (removeTaskState config containerId) :: IO (Either IOException ())
                case removed of
                  Left err | not (isDoesNotExistError err) -> pure (Left "destroy_failed")
                  _ -> removeResumeArtifacts config containerId >>= either (const (pure (Left "destroy_failed"))) (const (pure (Right ())))
          Left code -> pure (Left code)
          Right (generation, container) -> do
            result <- try (restore (destroyOwned generation container)) :: IO (Either SomeException (Either String ()))
            case result of
              Right (Right ()) -> do
                removeIfSame containers containerId generation
                pure (Right ())
              Right (Left code) -> do
                restoreDestroyFailed containers containerId generation container
                pure (Left code)
              Left err -> do
                restoreDestroyFailed containers containerId generation container
                case fromException err :: Maybe SomeAsyncException of
                  Just _ -> throwIO err
                  Nothing -> pure (Left "destroy_failed")
  where
    destroyOwned _ (LiveContainer Nothing _ Nothing _ _ _) = pure (Left "destroy_failed")
    destroyOwned generation FinishedContainer = removeStopped generation
    destroyOwned generation (RecoveredContainer unit _) = do
      result <- stopUnit unit
      case result of
        Right () -> removeStopped generation
        Left _ -> removeStoppedIfAbsent generation unit
    destroyOwned generation (LiveContainer _ _ (Just unit) _ _ waiter) = do
      result <- stopUnit unit
      case result of
        Left _ -> cleanupWaiterOnSuccess waiter (removeStoppedIfAbsent generation unit)
        Right () -> do
          exited <- timeout 5000000 (waitUnitExit unit)
          case exited of
            Just (Just _) -> cleanupWaiterOnSuccess waiter (removeStopped generation)
            _ -> pure (Left "destroy_failed")
    destroyOwned generation (LiveContainer (Just process) wait Nothing _ groupId waiter) = do
      _ <- terminateHandle config process groupId
      exited <- timeout 5000000 wait
      case exited of
        Just (Just _) -> cleanupWaiterOnSuccess waiter (removeStopped generation)
        _ -> pure (Left "destroy_failed")
    removeStopped generation = do
      removed <- try (removeTaskState config containerId) :: IO (Either IOException ())
      case removed of
        Left err | not (isDoesNotExistError err) -> pure (Left "destroy_failed")
        _ -> do
          removeLaunchArtifacts config containerId generation
          removeResumeArtifacts config containerId >>= either (const (pure (Left "destroy_failed"))) (const (pure (Right ())))
    removeStoppedIfAbsent generation unit = do
      presence <- maybe (unitPresence unit) ($ unit) (hookUnitPresence (nspawnHooks config))
      state <- Resume.readResumeState (nspawnWorkspaceRoot config) (T.pack containerId)
      case state of
        Right value
          | presence == UnitAbsent
          , Resume.resumeStoppedGeneration value == Just generation -> removeStopped generation
        _ -> pure (Left "destroy_failed")


setDestroyFailed :: MVar (Map String ContainerSlot) -> String -> Integer -> RunningContainer -> IO ()
setDestroyFailed containers containerId generation container =
  modifyMVar_ containers $ \current ->
    pure $ case Map.lookup containerId current of
      Just slot | slotGeneration slot == generation -> Map.insert containerId (DestroyFailed generation container) current
      _ -> current

restoreDestroyFailed :: MVar (Map String ContainerSlot) -> String -> Integer -> RunningContainer -> IO ()
restoreDestroyFailed containers containerId generation container =
  modifyMVar_ containers $ \current ->
    pure $ case Map.lookup containerId current of
      Just (Cleaning currentGeneration _) | currentGeneration == generation ->
        Map.insert containerId (DestroyFailed generation container) current
      _ -> current

removeIfSame :: MVar (Map String ContainerSlot) -> String -> Integer -> IO ()
removeIfSame = removeIfGeneration

removeIfGeneration :: MVar (Map String ContainerSlot) -> String -> Integer -> IO ()
removeIfGeneration containers containerId generation =
  modifyMVar_ containers $ \current ->
    pure $ case Map.lookup containerId current of
      Just slot | slotGeneration slot == generation -> Map.delete containerId current
      _ -> current

setCleaning :: MVar (Map String ContainerSlot) -> String -> Integer -> RunningContainer -> IO ()
setCleaning containers containerId generation container =
  modifyMVar_ containers $ \current ->
    pure $ case Map.lookup containerId current of
      Just (Reserved currentGeneration) | currentGeneration == generation ->
        Map.insert containerId (Cleaning generation container) current
      _ -> current

runCleanup :: NspawnConfig -> MVar (Map String ContainerSlot) -> String -> Integer -> RunningContainer -> IO Bool
runCleanup _ containers containerId generation recovered@(RecoveredContainer _ _) =
  setDestroyFailed containers containerId generation recovered >> pure False
runCleanup _ containers containerId generation finished@FinishedContainer =
  setDestroyFailed containers containerId generation finished >> pure False
runCleanup _ containers containerId generation live@(LiveContainer Nothing _ Nothing _ _ _) = setCleanupPending containers containerId generation live >> pure False
runCleanup _ containers containerId generation live@(LiveContainer _ _ (Just unit) _ _ waiter) = do
  result <- try (stopUnit unit) :: IO (Either SomeException (Either String ()))
  case result of
    Right (Right ()) -> do
      exited <- timeout 5000000 (waitUnitExit unit)
      case exited of
        Just (Just _) -> killThread waiter >> pure True
        _ -> setCleanupPending containers containerId generation live >> pure False
    _ -> setCleanupPending containers containerId generation live >> pure False
runCleanup config containers containerId generation live@(LiveContainer (Just process) _ Nothing _ groupId waiter) = do
  result <- try (terminateHandle config process groupId) :: IO (Either SomeException Bool)
  case result of
    Right True -> killThread waiter >> pure True
    Right False -> setCleanupPending containers containerId generation live >> pure False
    Left err | Just (_ :: SomeAsyncException) <- fromException err -> do
      setCleanupPending containers containerId generation live
      throwIO err
    Left _ -> setCleanupPending containers containerId generation live >> pure False

claimCleanup :: MVar (Map String ContainerSlot) -> String -> Integer -> RunningContainer -> IO ()
claimCleanup containers containerId generation container =
  modifyMVar_ containers $ \current ->
    pure $ case Map.lookup containerId current of
      Nothing -> Map.insert containerId (Cleaning generation container) current
      Just (Reserved currentGeneration) | currentGeneration == generation -> Map.insert containerId (Cleaning generation container) current
      _ -> current

setCleanupPending :: MVar (Map String ContainerSlot) -> String -> Integer -> RunningContainer -> IO ()
setCleanupPending containers containerId generation container =
  modifyMVar_ containers $ \current ->
    pure $ case Map.lookup containerId current of
      Just (Reserved currentGeneration) | currentGeneration == generation ->
        Map.insert containerId (CleanupPending generation container) current
      Just (Cleaning currentGeneration currentContainer) | currentGeneration == generation ->
        Map.insert containerId (CleanupPending generation currentContainer) current
      _ -> current

terminateHandle :: NspawnConfig -> ProcessHandle -> Maybe CPid -> IO Bool
terminateHandle config handle groupId = maybe (terminateGroup handle groupId) (\action -> action handle) (hookTerminate (nspawnHooks config))

terminateGroup :: ProcessHandle -> Maybe CPid -> IO Bool
terminateGroup handle groupId = do
  pid <- case groupId of
    Just value -> pure (Just value)
    Nothing -> getPid handle
  case pid of
    Nothing -> pure False
    Just value -> do
      sent <- try (signalProcess sigTERM (negate value)) :: IO (Either IOException ())
      case sent of
        Left _ -> do
          reaped <- timeout 2000000 (waitForProcess handle)
          alive <- groupAlive value
          pure (maybe False (const (alive == Just False)) reaped)
        Right () -> do
          exited <- timeout 2000000 (waitForProcess handle)
          case exited of
            Just _ -> do
              alive <- groupAlive value
              case alive of
                Just True -> killGroup value
                Just False -> pure True
                Nothing -> groupGone value
            Nothing -> do
              killed <- try (signalProcess sigKILL (negate value)) :: IO (Either IOException ())
              case killed of
                Left _ -> do
                  reaped <- timeout 2000000 (waitForProcess handle)
                  alive <- groupAlive value
                  pure (maybe False (const (alive == Just False)) reaped)
                Right () -> do
                  reaped <- timeout 2000000 (waitForProcess handle)
                  gone <- groupGone value
                  pure (isJust reaped && gone)
  where
    groupAlive pid = do
      result <- try (signalProcess nullSignal (negate pid)) :: IO (Either IOException ())
      pure $ case result of
        Right () -> Just True
        Left err | isDoesNotExistError err -> Just False
        Left _ -> Nothing
    groupGone pid = go (50 :: Int)
      where
        go 0 = pure False
        go remaining = do
          alive <- groupAlive pid
          case alive of
            Just False -> pure True
            Just True -> threadDelay 100000 >> go (remaining - 1)
            Nothing -> threadDelay 100000 >> go (remaining - 1)
    killGroup pid = do
      killed <- try (signalProcess sigKILL (negate pid)) :: IO (Either IOException ())
      case killed of
        Left err
          | isDoesNotExistError err -> groupGone pid
          | otherwise -> pure False
        Right () -> groupGone pid
minimalEnvironment :: IO [(String, String)]
minimalEnvironment = pure [("PATH", "/run/current-system/sw/bin:/usr/bin:/bin")]

