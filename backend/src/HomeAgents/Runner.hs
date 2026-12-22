{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module HomeAgents.Runner
  ( RunnerConfig (..)
  , defaultRunnerConfig
  , defaultPiModel
  , piArguments
  , piArgumentsWithSession
  , RunnerSpawn
  , RunnerTargetBackend (..)
  , RunnerTarget (..)
  , memoizeWait
  , localSpawn
  , localSpawnWithSession
  , localSpawnWithSessionAndAttachments
  , RunnerStop
  , localStop
  , RunnerResumeStatus
  , RunnerResumeClaim
  , RunnerResumeStart
  , helperResumeConfigured
  , Runner
  , runnerConfig
  , RunnerError (..)
  , runnerErrorText
  , newRunner
  , newRunnerWithPersistence
  , launchTask
  , adoptTask
  , adoptTaskReserved
  , acquireRunnerSlot
  , releaseRunnerSlot
  , cancelTask
  , cancelAllTasks
  , runnerTasks
  , runnerHasLiveTask
  , appendRunnerLog
  , reapReader
  ) where

import Control.Concurrent (ThreadId, forkFinally, forkIOWithUnmask, killThread, threadDelay)
import Control.Concurrent.MVar (MVar, modifyMVar, newEmptyMVar, newMVar, readMVar, tryPutMVar)
import Control.Concurrent.QSem (QSem, newQSem, signalQSem, waitQSem)
import Control.Concurrent.STM
import Control.Exception (IOException, SomeException, bracket, bracketOnError, bracket_, catch, finally, mask, onException, throwIO, try, uninterruptibleMask_)
import Control.Monad (foldM, forM_, void, when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Char (isDigit)
import Data.List (isPrefixOf)
import Data.Map.Strict (Map)
import Data.Maybe (isJust)
import qualified Data.Map.Strict as Map
import Data.Aeson (Value (..), eitherDecodeStrict')
import qualified Data.Aeson.KeyMap as KM
import Data.Foldable (toList)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding (decodeUtf8With, encodeUtf8)
import Data.Text.Encoding.Error (lenientDecode)
import Data.Time.Clock (UTCTime, getCurrentTime)
import HomeAgents.Attachment (AttachmentError, attachmentAttemptIdText, attachmentErrorText, attachmentExtension, readAttachmentAtRoot)
import HomeAgents.Config (filterGitConfigEnvironment)
import HomeAgents.GitHub.Sha256 (sha256Hex)
import HomeAgents.Container.Resume (ClaimPhase)
import HomeAgents.Runner.Local
import HomeAgents.Runner.Types
import HomeAgents.Persistence
import HomeAgents.StateMachine (TaskEvent (..))
import HomeAgents.Store
import HomeAgents.Store.Log (LogWriter, appendLogMessageToFile, loadTaskLogsInto, newLogWriter, taskLogPath)
import HomeAgents.Types
import System.Directory (canonicalizePath, createDirectoryIfMissing, doesDirectoryExist, getTemporaryDirectory, listDirectory, removeFile)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath (isAbsolute, makeRelative, splitDirectories, (</>))
import System.IO (Handle, IOMode (ReadMode), hClose, hSetBinaryMode, openBinaryTempFile, openFile)
import System.IO.Error (isDoesNotExistError, isEOFError)
import System.Info (os)
import System.Posix.Files (FileStatus, fileSize, getFdStatus, getSymbolicLinkStatus, isRegularFile, setFileMode)
import System.Posix.IO (OpenFileFlags (cloexec, nofollow, nonBlock), OpenMode (ReadOnly), closeFd, defaultFileFlags, openFd)
import qualified System.Posix.IO.ByteString as PIO
import System.Posix.Signals (Signal, sigKILL, sigTERM, signalProcess)
import System.Posix.Types (CPid, Fd)
import System.Process
import System.Timeout (timeout)
import Text.Read (readMaybe)

helperResumeConfigured :: RunnerConfig -> Bool
helperResumeConfigured config =
  isJust (runnerResumeStatus config)
    && isJust (runnerResumeClaim config)
    && isJust (runnerResumeStart config)

data Runner = Runner
  { runnerConfig :: RunnerConfig
  , runnerStore :: TVar Store
  , runnerCancels :: TVar (Map TaskId (AttemptId, TMVar ()))
  , runnerSlots :: QSem
  , runnerLogWriter :: LogWriter
  , runnerPersistence :: Maybe Persistence
  }

data TaskOutcome
  = ProcessExited ExitCode
  | WaitFailed String
  | CancelRequested
  | ReaderFailed String

data RunnerError
  = RunnerTaskNotFound TaskId
  | RunnerAttemptMismatch TaskId
  | RunnerAlreadyLaunched TaskId
  | RunnerInvalidWorkingDirectory FilePath String
  | RunnerTaskNotQueued TaskState
  | RunnerTaskNotCancellable AttemptId TaskState
  | RunnerCancelConflict AttemptId TaskState
  | RunnerStoreFailure StoreError
  | RunnerSpawnFailure TaskId String
  | RunnerUnsupportedResources TaskId Text
  | RunnerAdoptionStopped String
  deriving stock (Eq, Show)

runnerErrorText :: RunnerError -> Text
runnerErrorText err = case err of
  RunnerTaskNotFound tid -> "task not found: " <> taskIdText tid
  RunnerAttemptMismatch tid -> "attempt mismatch: " <> taskIdText tid
  RunnerAlreadyLaunched tid -> "task is already launched: " <> taskIdText tid
  RunnerInvalidWorkingDirectory path message -> "invalid working directory " <> T.pack path <> ": " <> T.pack message
  RunnerTaskNotQueued state -> "task is not queued: " <> stateToText state
  RunnerTaskNotCancellable _ state -> "task is not cancellable: " <> stateToText state
  RunnerCancelConflict _ state -> "task is not cancellable: " <> stateToText state
  RunnerStoreFailure storeError -> storeErrorText storeError
  RunnerSpawnFailure tid message -> "cannot spawn " <> taskIdText tid <> ": " <> T.pack message
  RunnerUnsupportedResources tid message -> "unsupported resources for " <> taskIdText tid <> ": " <> message
  RunnerAdoptionStopped message -> "adoption failed after teardown: " <> T.pack message

newRunner :: RunnerConfig -> TVar Store -> IO Runner
newRunner = newRunnerWithPersistence Nothing

newRunnerWithPersistence :: Maybe Persistence -> RunnerConfig -> TVar Store -> IO Runner
newRunnerWithPersistence persistence config store = do
  cancels <- newTVarIO Map.empty
  slots <- newQSem (max 1 (runnerMaxConcurrency config))
  logWriter <- newLogWriter
  pure
    Runner
      { runnerConfig = config
      , runnerStore = store
      , runnerCancels = cancels
      , runnerSlots = slots
      , runnerLogWriter = logWriter
      , runnerPersistence = persistence
      }

launchTask :: Runner -> TaskId -> AttemptId -> FilePath -> TaskSpec -> IO (Either RunnerError ())
launchTask runner = launchTaskWithSpawn runner (runnerSpawn (runnerConfig runner)) Nothing

launchTaskWithSpawn :: Runner -> RunnerSpawn -> Maybe RunnerTarget -> TaskId -> AttemptId -> FilePath -> TaskSpec -> IO (Either RunnerError ())
launchTaskWithSpawn = launchTaskWithSpawnMode False

launchTaskWithSpawnReserved :: Runner -> RunnerSpawn -> Maybe RunnerTarget -> TaskId -> AttemptId -> FilePath -> TaskSpec -> IO (Either RunnerError ())
launchTaskWithSpawnReserved = launchTaskWithSpawnMode True

launchTaskWithSpawnMode :: Bool -> Runner -> RunnerSpawn -> Maybe RunnerTarget -> TaskId -> AttemptId -> FilePath -> TaskSpec -> IO (Either RunnerError ())
launchTaskWithSpawnMode reserved runner spawn prestarted tid aid cwd spec =
  case taskResources spec >>= resourcePolicyError of
    Just message -> pure (Left (RunnerUnsupportedResources tid message))
    Nothing -> launchTaskWithSpawnModeUnchecked reserved runner spawn prestarted tid aid cwd spec

launchTaskWithSpawnModeUnchecked :: Bool -> Runner -> RunnerSpawn -> Maybe RunnerTarget -> TaskId -> AttemptId -> FilePath -> TaskSpec -> IO (Either RunnerError ())
launchTaskWithSpawnModeUnchecked reserved runner spawn prestarted tid aid cwd spec = mask $ \restore -> do
  attempt <- readAttempt runner tid
  case attempt of
    Left err -> pure (Left err)
    Right current
      | attemptId current /= aid -> pure (Left (RunnerAttemptMismatch tid))
      | attemptState current /= Queued -> pure (Left (RunnerTaskNotQueued (attemptState current)))
      | otherwise -> do
          valid <- restore (validateWorkingDirectory (runnerConfig runner) cwd)
          case valid of
            Left err -> pure (Left err)
            Right canonicalCwd -> do
              loaded <- restore (loadTaskLogsInto (runnerLogWriter runner) (runnerLogRoot (runnerConfig runner)) tid (runnerStore runner))
              case loaded of
                Left err -> pure (Left (RunnerStoreFailure err))
                Right () -> do
                  cancelVar <- newEmptyTMVarIO
                  registration <- registerCancel runner tid aid cancelVar
                  case registration of
                    Left err -> pure (Left err)
                    Right () -> do
                      let runWorker =
                            if reserved
                              then runAdopted runner spawn prestarted tid aid canonicalCwd spec cancelVar
                              else runQueued runner spawn prestarted tid aid canonicalCwd spec cancelVar
                      forked <- try (forkIOWithUnmask $ \unmask ->
                        (unmask runWorker `finally` cleanup runner tid)) :: IO (Either SomeException ThreadId)
                      case forked of
                        Left exception -> do
                          atomically $ modifyTVar' (runnerCancels runner) (Map.delete tid)
                          throwIO exception
                        Right _ -> pure (Right ())

registerCancel :: Runner -> TaskId -> AttemptId -> TMVar () -> IO (Either RunnerError ())
registerCancel runner tid aid cancelVar =
  atomically $ do
    store <- readTVar (runnerStore runner)
    cancels <- readTVar (runnerCancels runner)
    case getTask tid store of
      Left _ -> pure (Left (RunnerTaskNotFound tid))
      Right task ->
        case validateQueuedAttempt tid aid (currentAttempt task) (Map.member tid cancels) of
          Left err -> pure (Left err)
          Right () -> do
            writeTVar (runnerCancels runner) (Map.insert tid (aid, cancelVar) cancels)
            pure (Right ())

validateQueuedAttempt :: TaskId -> AttemptId -> Attempt -> Bool -> Either RunnerError ()
validateQueuedAttempt tid aid queuedAttempt alreadyRegistered
  | attemptId queuedAttempt /= aid = Left (RunnerAttemptMismatch tid)
  | attemptState queuedAttempt /= Queued = Left (RunnerTaskNotQueued (attemptState queuedAttempt))
  | alreadyRegistered = Left (RunnerAlreadyLaunched tid)
  | otherwise = Right ()

adoptTask :: Runner -> TaskId -> AttemptId -> FilePath -> TaskSpec -> RunnerTarget -> IO (Either RunnerError ())
adoptTask runner tid aid cwd spec target = mask $ \_ -> do
  let stopTarget = runnerStop (runnerConfig runner) (runnerTermGraceSeconds (runnerConfig runner)) target
  result <- launchTaskWithSpawn runner (adoptSpawnFor target) (Just target) tid aid cwd spec
    `onException` stopTarget
  case result of
    Left err -> stopTarget >> pure (Left err)
    Right () -> pure (Right ())

adoptTaskReserved :: Runner -> TaskId -> AttemptId -> FilePath -> TaskSpec -> RunnerTarget -> IO (Either RunnerError ())
adoptTaskReserved runner tid aid cwd spec target = mask $ \_ -> do
  let stopTarget = runnerStop (runnerConfig runner) (runnerTermGraceSeconds (runnerConfig runner)) target
  result <- try (launchTaskWithSpawnReserved runner (adoptSpawnFor target) (Just target) tid aid cwd spec) :: IO (Either SomeException (Either RunnerError ()))
  case result of
    Left exception -> do
      stopped <- try stopTarget :: IO (Either SomeException ())
      case stopped of
        Right () -> pure (Left (RunnerAdoptionStopped (show exception)))
        Left _ -> throwIO exception
    Right (Left err) -> stopTarget >> pure (Left err)
    Right (Right ()) -> pure (Right ())

adoptSpawnFor :: RunnerTarget -> RunnerSpawn
adoptSpawnFor target _ _ _ = do
  let openStreams =
        bracketOnError (openFile "/dev/null" ReadMode) hClose $ \outHandle ->
          bracketOnError (openFile "/dev/null" ReadMode) hClose $ \errHandle ->
            pure (outHandle, errHandle)
  streams <- try openStreams :: IO (Either IOException (Handle, Handle))
  pure $ case streams of
    Left err -> Left (show err)
    Right (outHandle, errHandle) -> Right (Just outHandle, Just errHandle, target)

acquireRunnerSlot :: Runner -> IO ()
acquireRunnerSlot runner = mask $ \_ -> do
  maybe (pure ()) id (runnerSlotWaitHook (runnerConfig runner))
  waitQSem (runnerSlots runner)

releaseRunnerSlot :: Runner -> IO ()
releaseRunnerSlot = signalQSem . runnerSlots

runAdopted :: Runner -> RunnerSpawn -> Maybe RunnerTarget -> TaskId -> AttemptId -> FilePath -> TaskSpec -> TMVar () -> IO ()
runAdopted runner spawn prestarted tid aid cwd spec cancelVar = do
  attempt <- readAttempt runner tid
  case attempt of
    Right current
      | attemptId current == aid && attemptState current == Queued ->
          runStarted runner spawn prestarted tid aid cwd spec cancelVar `finally` releaseRunnerSlot runner
    _ -> (maybe (pure ()) (\target -> runnerStop (runnerConfig runner) (runnerTermGraceSeconds (runnerConfig runner)) target) prestarted)
      `finally` releaseRunnerSlot runner

cancelTask :: Runner -> TaskId -> IO (Either RunnerError ())
cancelTask runner tid = do
  attempt <- readAttempt runner tid
  case attempt of
    Left err -> pure (Left err)
    Right current -> case attemptState current of
      Queued
        | helperResumeConfigured (runnerConfig runner)
        , attemptStep current == Just resumeLaunchStep ->
            pure (Left (RunnerTaskNotCancellable (attemptId current) Queued))
        | otherwise -> cancelQueued runner tid (attemptId current)
      Starting -> cancelLiveOrLocally runner tid (attemptId current)
      Running -> cancelLiveOrLocally runner tid (attemptId current)
      Cancelling -> cancelLiveOrLocally runner tid (attemptId current)
      state -> pure (Left (RunnerTaskNotCancellable (attemptId current) state))

validateWorkingDirectory :: RunnerConfig -> FilePath -> IO (Either RunnerError FilePath)
validateWorkingDirectory config cwd = do
  exists <- doesDirectoryExist cwd
  if not exists
    then pure (Left (RunnerInvalidWorkingDirectory cwd "directory does not exist"))
    else do
      result <- try $ do
        root <- canonicalizePath (runnerWorkspaceRoot config)
        target <- canonicalizePath cwd
        let relative = makeRelative root target
            escapes = isAbsolute relative || case splitDirectories relative of
              (".." : _) -> True
              _ -> False
        pure (if escapes then Left (RunnerInvalidWorkingDirectory cwd "outside workspace root") else Right target)
      pure $ case result of
        Left exception -> Left (RunnerInvalidWorkingDirectory cwd (show (exception :: SomeException)))
        Right value -> value

runQueued :: Runner -> RunnerSpawn -> Maybe RunnerTarget -> TaskId -> AttemptId -> FilePath -> TaskSpec -> TMVar () -> IO ()
runQueued runner spawn prestarted tid aid cwd spec cancelVar =
  bracket_ (waitQSem (runnerSlots runner)) (signalQSem (runnerSlots runner)) $ do
    attempt <- readAttempt runner tid
    case attempt of
      Right current
        | attemptId current == aid && attemptState current == Queued ->
            runStarted runner spawn prestarted tid aid cwd spec cancelVar
      _ -> maybe (pure ()) (\target -> runnerStop (runnerConfig runner) (runnerTermGraceSeconds (runnerConfig runner)) target) prestarted

dispatchWithRetry :: Runner -> UTCTime -> TaskId -> AttemptId -> IO Bool
dispatchWithRetry runner now tid aid = go
  where
    go = do
      result <- applyEvent runner now tid aid Dispatch
      case result of
        Right () -> pure True
        Left (RunnerStoreFailure (StorePersistenceError _)) -> threadDelay 1000000 >> go
        Left _ -> pure False

dispatchWithRetryBounded :: Int -> Runner -> UTCTime -> TaskId -> AttemptId -> IO Bool
dispatchWithRetryBounded remaining runner now tid aid
  | remaining <= 0 = pure False
  | otherwise = do
      result <- applyEvent runner now tid aid Dispatch
      case result of
        Right () -> pure True
        Left (RunnerStoreFailure (StorePersistenceError _)) -> threadDelay 1000000 >> dispatchWithRetryBounded (remaining - 1) runner now tid aid
        Left _ -> pure False

runStarted :: Runner -> RunnerSpawn -> Maybe RunnerTarget -> TaskId -> AttemptId -> FilePath -> TaskSpec -> TMVar () -> IO ()
runStarted runner spawn prestarted tid aid cwd spec cancelVar = do
  let stopPrestarted = maybe (pure ()) (\target -> runnerStop (runnerConfig runner) (runnerTermGraceSeconds (runnerConfig runner)) target) prestarted
  now <- getCurrentTime
  dispatched <- case prestarted of
    Just _ -> dispatchWithRetryBounded 3 runner now tid aid
    Nothing -> dispatchWithRetry runner now tid aid
  if dispatched then do
      revalidated <- validateWorkingDirectory (runnerConfig runner) cwd
      case revalidated of
        Left err -> do
          failureTime <- getCurrentTime
          void $ appendLog runner tid failureTime RunnerStream ("runner working directory failed: " <> runnerErrorText err)
          stopPrestarted
          void $ applyEvent runner failureTime tid aid (Fail StartupError)
        Right spawnCwd -> mask $ \restore -> do
          spawned <- spawn tid spawnCwd spec
          case spawned of
            Left message -> do
              failureTime <- getCurrentTime
              void $ appendLog runner tid failureTime RunnerStream ("runner spawn failed: " <> T.pack message)
              stopPrestarted
              void $ applyEvent runner failureTime tid aid (Fail StartupError)
            Right (Just outHandle, Just errHandle, target) -> do
              outThreadRef <- newIORef Nothing
              errThreadRef <- newIORef Nothing
              exitVar <- newEmptyTMVarIO :: IO (TMVar (Either SomeException ExitCode))
              waitThreadRef <- newIORef Nothing
              let waitForExit = atomically (readTMVar exitVar)
                  cleanupSpawned = do
                    outThread <- readIORef outThreadRef
                    errThread <- readIORef errThreadRef
                    maybe (pure ()) (ignoreException . killThread) outThread
                    maybe (pure ()) (ignoreException . killThread) errThread
                    ignoreIOException (hClose outHandle)
                    ignoreIOException (hClose errHandle)
                    ignoreException (runnerStop (runnerConfig runner) (runnerTermGraceSeconds (runnerConfig runner)) target)
                    waiter <- readIORef waitThreadRef
                    case waiter of
                      Just _ -> ignoreException (void waitForExit)
                      Nothing -> ignoreException (void (runnerTargetWait target))
              let runSpawned = do
                    hSetBinaryMode outHandle True
                    hSetBinaryMode errHandle True
                    outDone <- newEmptyMVar
                    errDone <- newEmptyMVar
                    failureVar <- newEmptyTMVarIO
                    outThread <- mask $ \restoreReader -> do
                      thread <- forkFinally (restoreReader (readLogs runner tid AgentStream outHandle)) (notifyReader failureVar outDone)
                      writeIORef outThreadRef (Just thread)
                      pure thread
                    errThread <- mask $ \restoreReader -> do
                      thread <- forkFinally (restoreReader (readLogs runner tid StderrStream errHandle)) (notifyReader failureVar errDone)
                      writeIORef errThreadRef (Just thread)
                      pure thread
                    _ <- mask $ \_ -> do
                      waiter <- forkFinally (runnerTargetWait target) (\result -> atomically (putTMVar exitVar result))
                      writeIORef waitThreadRef (Just waiter)
                      pure waiter
                    readyTime <- getCurrentTime
                    ready <- applyEvent runner readyTime tid aid AgentReady
                    case ready of
                      Left _ -> do
                        runnerStop (runnerConfig runner) (runnerTermGraceSeconds (runnerConfig runner)) target
                        exitResult <- waitForExit
                        _ <- waitReaders outThread errThread outHandle errHandle outDone errDone
                        rejectionTime <- getCurrentTime
                        recordReadyRejection runner rejectionTime tid aid exitResult
                      Right () -> do
                        let timeoutMicros = fromIntegral (max 1 (taskTimeout runner spec)) * 1000000
                        outcome <-
                          timeout timeoutMicros $
                            atomically $
                              ((\result -> either (WaitFailed . show) ProcessExited result) <$> readTMVar exitVar)
                                `orElse` (CancelRequested <$ takeTMVar cancelVar)
                                `orElse` (ReaderFailed <$> takeTMVar failureVar)
                        case outcome of
                          Nothing -> do
                            runnerStop (runnerConfig runner) (runnerTermGraceSeconds (runnerConfig runner)) target
                            exitResult <- waitForExit
                            _ <- waitReaders outThread errThread outHandle errHandle outDone errDone
                            failureTime <- getCurrentTime
                            recordFailureAfterWait runner failureTime tid aid (case exitResult of Left _ -> True; Right _ -> False) Timeout
                          Just CancelRequested -> do
                            runnerStop (runnerConfig runner) (runnerTermGraceSeconds (runnerConfig runner)) target
                            exitResult <- waitForExit
                            _ <- waitReaders outThread errThread outHandle errHandle outDone errDone
                            finishTime <- getCurrentTime
                            case exitResult of
                              Right _ -> void $ applyEvent runner finishTime tid aid TeardownComplete
                              Left _ -> void $ applyEvent runner finishTime tid aid (Fail TeardownError)
                          Just (ReaderFailed _) -> do
                            runnerStop (runnerConfig runner) (runnerTermGraceSeconds (runnerConfig runner)) target
                            exitResult <- waitForExit
                            _ <- waitReaders outThread errThread outHandle errHandle outDone errDone
                            failureTime <- getCurrentTime
                            recordFailureAfterWait runner failureTime tid aid (case exitResult of Left _ -> True; Right _ -> False) InternalError
                          Just (WaitFailed message) -> do
                            runnerStop (runnerConfig runner) (runnerTermGraceSeconds (runnerConfig runner)) target
                            void waitForExit
                            _ <- waitReaders outThread errThread outHandle errHandle outDone errDone
                            failureTime <- getCurrentTime
                            void $ appendLog runner tid failureTime RunnerStream ("runner wait failed: " <> T.pack message)
                            recordFailureAfterWait runner failureTime tid aid True InternalError
                          Just (ProcessExited ExitSuccess) -> do
                            runnerStop (runnerConfig runner) (runnerTermGraceSeconds (runnerConfig runner)) target
                            readers <- waitReaders outThread errThread outHandle errHandle outDone errDone
                            finishTime <- getCurrentTime
                            case readers of
                              Right () -> finishSuccess runner tid aid finishTime 0
                              Left _ -> void $ applyEventWithExit runner finishTime tid aid 0 (Fail InternalError)
                          Just (ProcessExited (ExitFailure code)) -> do
                            runnerStop (runnerConfig runner) (runnerTermGraceSeconds (runnerConfig runner)) target
                            _ <- waitReaders outThread errThread outHandle errHandle outDone errDone
                            finishTime <- getCurrentTime
                            finishFailure runner tid aid finishTime code
              restore runSpawned `onException` cleanupSpawned
            Right (outHandle, errHandle, target) -> do
              mapM_ (maybe (pure ()) (ignoreIOException . hClose)) [outHandle, errHandle]
              maybe (runnerStop (runnerConfig runner) (runnerTermGraceSeconds (runnerConfig runner)) target) (const stopPrestarted) prestarted
              void (runnerTargetWait target)
              failureTime <- getCurrentTime
              void $ appendLog runner tid failureTime RunnerStream "runner spawn failed: missing process handles"
              void $ applyEvent runner failureTime tid aid (Fail StartupError)
  else stopPrestarted

runMetadataTransition :: Runner -> (Store -> Either StoreError (Store, TaskId)) -> IO (Either StoreError ())
runMetadataTransition runner transition =
  case runnerPersistence runner of
    Nothing -> atomically $ do
      store <- readTVar (runnerStore runner)
      case transition store of
        Left err -> pure (Left err)
        Right (updated, _) -> writeTVar (runnerStore runner) updated >> pure (Right ())
    Just persistence -> withMetadata persistence (runnerStore runner) transition

runMetadataTransitionRetrying :: Runner -> (Store -> Either StoreError (Store, TaskId)) -> IO (Either StoreError ())
runMetadataTransitionRetrying runner transition =
  case runnerPersistence runner of
    Nothing -> runMetadataTransition runner transition
    Just persistence -> retryMetadata 3 (withMetadata persistence (runnerStore runner) transition)

toRunnerResult :: TaskId -> Either StoreError () -> Either RunnerError ()
toRunnerResult tid result = case result of
  Right () -> Right ()
  Left (StoreAttemptNotCurrent _ _) -> Left (RunnerAttemptMismatch tid)
  Left err -> Left (RunnerStoreFailure err)

applyEventWithExit :: Runner -> UTCTime -> TaskId -> AttemptId -> Int -> TaskEvent -> IO (Either RunnerError ())
applyEventWithExit runner now tid aid exitCode event = do
  let transition store = do
        withExit <- setAttemptExitCode now tid (Just exitCode) store
        (, tid) <$> applyTaskEventForAttempt now tid aid event withExit
  toRunnerResult tid <$> runMetadataTransitionRetrying runner transition

applyTerminalWithExit :: Runner -> UTCTime -> TaskId -> AttemptId -> Int -> TaskEvent -> IO (Either RunnerError ())
applyTerminalWithExit runner now tid aid exitCode preferred = do
  let transition store = do
        task <- getTask tid store
        let current = currentAttempt task
        if attemptId current /= aid
          then Left (StoreAttemptNotCurrent tid aid)
          else do
            withExit <- setAttemptExitCode now tid (Just exitCode) store
            let event = if preferred == Complete && attemptState current == Cancelling then TeardownComplete else preferred
            (, tid) <$> applyTaskEventForAttempt now tid aid event withExit
  toRunnerResult tid <$> runMetadataTransition runner transition

recordReadyRejection :: Runner -> UTCTime -> TaskId -> AttemptId -> Either SomeException ExitCode -> IO ()
recordReadyRejection runner now tid aid exitResult =
  recordWithRetry runner now tid aid "ready rejection" (applyReadyRejected runner now tid aid exitResult)

applyReadyRejected :: Runner -> UTCTime -> TaskId -> AttemptId -> Either SomeException ExitCode -> IO (Either RunnerError ())
applyReadyRejected runner now tid aid exitResult = do
  let transition store = do
        task <- getTask tid store
        let current = currentAttempt task
        if attemptId current /= aid
          then Left (StoreAttemptNotCurrent tid aid)
          else case attemptState current of
            Cancelling ->
              let event = case exitResult of
                    Right _ -> TeardownComplete
                    Left _ -> Fail TeardownError
               in (, tid) <$> applyTaskEventForAttempt now tid aid event store
            Starting -> (, tid) <$> applyTaskEventForAttempt now tid aid (Fail InternalError) store
            _ -> pure (store, tid)
  toRunnerResult tid <$> runMetadataTransition runner transition

recordFailureAfterWait :: Runner -> UTCTime -> TaskId -> AttemptId -> Bool -> FailureReason -> IO ()
recordFailureAfterWait runner now tid aid waitFailed preferred =
  recordWithRetry runner now tid aid "failure after wait" (applyFailureAfterWait runner now tid aid waitFailed preferred)

applyFailureAfterWait :: Runner -> UTCTime -> TaskId -> AttemptId -> Bool -> FailureReason -> IO (Either RunnerError ())
applyFailureAfterWait runner now tid aid waitFailed preferred = do
  let transition store = do
        task <- getTask tid store
        let current = currentAttempt task
        if attemptId current /= aid
          then Left (StoreAttemptNotCurrent tid aid)
          else
            let reason = if waitFailed && attemptState current == Cancelling then TeardownError else preferred
             in (, tid) <$> applyTaskEventForAttempt now tid aid (Fail reason) store
  toRunnerResult tid <$> runMetadataTransition runner transition

finishSuccess :: Runner -> TaskId -> AttemptId -> UTCTime -> Int -> IO ()
finishSuccess runner tid aid now exitCode =
  finishTerminal runner tid aid now exitCode Complete

finishFailure :: Runner -> TaskId -> AttemptId -> UTCTime -> Int -> IO ()
finishFailure runner tid aid now exitCode =
  finishTerminal runner tid aid now exitCode (Fail AgentError)

finishTerminal :: Runner -> TaskId -> AttemptId -> UTCTime -> Int -> TaskEvent -> IO ()
finishTerminal runner tid aid now exitCode preferred =
  recordWithRetry runner now tid aid "terminal state" (applyTerminalWithExit runner now tid aid exitCode preferred)

recordWithRetry :: Runner -> UTCTime -> TaskId -> AttemptId -> String -> IO (Either RunnerError ()) -> IO ()
recordWithRetry runner now tid aid label action = go (3 :: Int)
  where
    go 0 = do
      void $ appendLog runner tid now RunnerStream ("cannot persist " <> T.pack label <> " after retries")
      ioError (userError ("cannot persist " <> label <> " for " <> T.unpack (taskIdText tid) <> "/" <> T.unpack (attemptIdText aid)))
    go remaining = do
      result <- action
      case result of
        Right () -> pure ()
        Left (RunnerAttemptMismatch _) -> pure ()
        Left err@(RunnerStoreFailure (StorePersistenceError _))
          | remaining <= 1 -> do
              void $ appendLog runner tid now RunnerStream ("cannot persist " <> T.pack label <> ": " <> runnerErrorText err)
              ioError (userError ("cannot persist " <> label <> " for " <> T.unpack (taskIdText tid) <> "/" <> T.unpack (attemptIdText aid) <> ": " <> T.unpack (runnerErrorText err)))
          | otherwise -> do
              void $ appendLog runner tid now RunnerStream (T.pack label <> " is not persisted yet: " <> runnerErrorText err)
              threadDelay 1000000
              go (remaining - 1)
        Left err -> do
          void $ appendLog runner tid now RunnerStream ("cannot record " <> T.pack label <> ": " <> runnerErrorText err)
          ioError (userError ("cannot record " <> label <> ": " <> T.unpack (runnerErrorText err)))

cancelQueued :: Runner -> TaskId -> AttemptId -> IO (Either RunnerError ())
cancelQueued runner tid aid = do
  now <- getCurrentTime
  result <- applyQueuedCancellation runner now tid aid
  case result of
    Right () -> signalCancel runner tid aid >> pure (Right ())
    Left (RunnerTaskNotQueued state)
      | state `elem` [Starting, Running, Cancelling] -> requestCancel runner tid aid
    Left (RunnerTaskNotQueued state) -> pure (Left (RunnerTaskNotCancellable aid state))
    other -> pure other

cancelLocally :: Runner -> TaskId -> AttemptId -> IO (Either RunnerError ())
cancelLocally runner tid aid = do
  now <- getCurrentTime
  result <- applyEvents runner now tid aid [RequestCancel, TeardownComplete]
  case result of
    Right () -> signalCancel runner tid aid >> pure (Right ())
    other -> pure other

cancelLiveOrLocally :: Runner -> TaskId -> AttemptId -> IO (Either RunnerError ())
cancelLiveOrLocally runner tid aid = do
  registered <- atomically $ Map.lookup tid <$> readTVar (runnerCancels runner)
  if maybe False ((== aid) . fst) registered
    then requestCancel runner tid aid
    else cancelLocally runner tid aid

requestCancel :: Runner -> TaskId -> AttemptId -> IO (Either RunnerError ())
requestCancel runner tid aid = do
  now <- getCurrentTime
  transitioned <- applyEvent runner now tid aid RequestCancel
  case transitioned of
    Right () -> signalCancel runner tid aid
    Left _ -> pure ()
  pure transitioned

signalCancel :: Runner -> TaskId -> AttemptId -> IO ()
signalCancel runner tid aid =
  atomically $ do
    cancels <- readTVar (runnerCancels runner)
    case Map.lookup tid cancels of
      Nothing -> pure ()
      Just (registeredAid, cancelVar) ->
        when (registeredAid == aid) (void (tryPutTMVar cancelVar ()))

readAttempt :: Runner -> TaskId -> IO (Either RunnerError Attempt)
readAttempt runner tid =
  atomically $ do
    store <- readTVar (runnerStore runner)
    pure $ case getTask tid store of
      Left err -> Left (RunnerStoreFailure err)
      Right task -> Right (currentAttempt task)

applyQueuedCancellation :: Runner -> UTCTime -> TaskId -> AttemptId -> IO (Either RunnerError ())
applyQueuedCancellation runner now tid aid = do
  let transition store = (, tid) <$> cancelQueuedTask now tid aid store
  result <- runMetadataTransitionRetrying runner transition
  pure $ case result of
    Right () -> Right ()
    Left (StoreAttemptNotCurrent _ _) -> Left (RunnerAttemptMismatch tid)
    Left (StoreTaskNotQueued state) -> Left (RunnerTaskNotQueued state)
    Left err -> Left (RunnerStoreFailure err)

applyEvents :: Runner -> UTCTime -> TaskId -> AttemptId -> [TaskEvent] -> IO (Either RunnerError ())
applyEvents runner now tid aid events = do
  let transition store = (, tid) <$> foldM (\current event -> applyTaskEventForAttempt now tid aid event current) store events
  result <- runMetadataTransitionRetrying runner transition
  case result of
    Right () -> pure (Right ())
    Left (StoreAttemptNotCurrent _ _) -> pure (Left (RunnerAttemptMismatch tid))
    Left (StoreTransitionError _) -> do
      attempt <- readAttempt runner tid
      pure $ case attempt of
        Left err -> Left err
        Right current -> Left (RunnerCancelConflict (attemptId current) (attemptState current))
    Left err -> pure (Left (RunnerStoreFailure err))

applyEvent :: Runner -> UTCTime -> TaskId -> AttemptId -> TaskEvent -> IO (Either RunnerError ())
applyEvent runner now tid aid event = do
  let transition store = (, tid) <$> applyTaskEventForAttempt now tid aid event store
  result <- runMetadataTransitionRetrying runner transition
  case result of
    Right () -> pure (Right ())
    Left (StoreAttemptNotCurrent _ _) -> pure (Left (RunnerAttemptMismatch tid))
    Left (StoreTransitionError _) | event == RequestCancel || event == TeardownComplete -> do
      attempt <- readAttempt runner tid
      pure $ case attempt of
        Left err -> Left err
        Right current -> Left (RunnerCancelConflict (attemptId current) (attemptState current))
    Left err -> pure (Left (RunnerStoreFailure err))

redactLogLine :: BS.ByteString -> BS.ByteString
redactLogLine bytes
  | BS.length bytes >= maxLogLineChars * 4 =
      "{\"type\":\"home_agents_redacted\",\"reason\":\"oversized\"}"
  | containsImagePayload bytes =
      "{\"type\":\"home_agents_redacted\",\"reason\":\"image_payload\"}"
  | otherwise = bytes
  where
    containsImagePayload line =
      case eitherDecodeStrict' line of
        Right value -> valueHasImagePayload value || byteHeuristic line
        Left _ ->
          case embeddedJson line of
            Right value -> valueHasImagePayload value || byteHeuristic line
            Left _ -> byteHeuristic line
    embeddedJson line = tryCandidates 0 (candidateStarts line)
      where
        candidateStarts bytes =
          take 16 [index | index <- [0 .. BS.length bytes - 1], let byte = BS.index bytes index, byte == 0x7b || byte == 0x5b]
        tryCandidates _ [] = Left "no embedded json"
        tryCandidates attempts (index : rest) =
          case eitherDecodeStrict' (BS.drop index line) of
            Right value -> Right value
            Left _
              | attempts + 1 < 16 -> tryCandidates (attempts + 1) rest
              | otherwise -> Left "no embedded json"

    valueHasImagePayload value =
      case value of
        Object objectValue ->
          let values = KM.elems objectValue
              hasData = KM.member "data" objectValue
              imageField = any isImageField values
           in (hasData && imageField) || any valueHasImagePayload values
        Array values -> any valueHasImagePayload (toList values)
        String text ->
          let lower = T.toLower text
           in "data:image/" `T.isInfixOf` lower
                || (T.length text > 4096 && ("base64" `T.isInfixOf` lower || "\"mimeType\"" `T.isInfixOf` text))
                || case eitherDecodeStrict' (TE.encodeUtf8 text) of
                  Right nested -> valueHasImagePayload nested
                  Left _ -> byteHeuristic (TE.encodeUtf8 text)
        _ -> False
    isImageField value =
      case value of
        String text ->
          let lower = T.toLower text
           in "image/" `T.isInfixOf` lower || "base64" `T.isInfixOf` lower
        _ -> False
    byteHeuristic line =
      let normalized = decodeUnicodeEscapes line
          hasData =
            BS.isInfixOf "\"data\"" normalized
              || BS.isInfixOf "\\\"data\\\"" normalized
              || BS.isInfixOf "data:image/" normalized
              || BS.isInfixOf ";base64," normalized
          hasUnicodeEscape = BS.isInfixOf "\\u" line
          hasImage =
            BS.isInfixOf "image/" normalized
              || BS.isInfixOf "\"mimeType\"" normalized
              || BS.isInfixOf "\\\"mimeType\\\"" normalized
              || BS.isInfixOf "\"image\"" normalized
              || BS.isInfixOf "\"base64\"" normalized
       in (hasData && (hasImage || BS.length normalized > 4096)) || (BS.length normalized > 4096 && hasImage) || (hasUnicodeEscape && hasImage)

decodeUnicodeEscapes :: BS.ByteString -> BS.ByteString
decodeUnicodeEscapes = BS.concat . go
  where
    go bytes
      | BS.null bytes = []
      | otherwise =
          let (before, after) = BS.breakSubstring "\\u" bytes
           in if BS.null after
                then [before]
                else before : decodeUnicodeEscape after

    decodeUnicodeEscape after =
      let rest = BS.drop 2 after
       in if BS.length rest >= 4
            then
              case hexValue (BS.take 4 rest) of
                Just codepoint
                  | codepoint >= 0x20 && codepoint <= 0x7e ->
                      BS.singleton (fromIntegral codepoint) : go (BS.drop 4 rest)
                _ -> BS.take 6 after : go (BS.drop 6 after)
            else [after]

    hexValue hex =
      case traverse hexDigit (BS.unpack hex) of
        Just [a, b, c, d] -> Just (a * 4096 + b * 256 + c * 16 + d)
        _ -> Nothing
    hexDigit byte
      | byte >= 48 && byte <= 57 = Just (fromIntegral (byte - 48) :: Int)
      | byte >= 65 && byte <= 70 = Just (fromIntegral (byte - 55) :: Int)
      | byte >= 97 && byte <= 102 = Just (fromIntegral (byte - 87) :: Int)
      | otherwise = Nothing

readLogs :: Runner -> TaskId -> LogStream -> Handle -> IO (Either String ())
readLogs runner tid stream handle = do
  bufferRef <- newIORef BS.empty
  (loop bufferRef `catch` handleIOException) `finally` hClose handle
  where
    loop bufferRef = do
      line <- readBoundedLine handle (maxLogLineChars * 4) bufferRef
      case line of
        Nothing -> pure (Right ())
        Just bytes
          | BS.null bytes -> loop bufferRef
          | otherwise -> do
              now <- getCurrentTime
              appended <- appendLog runner tid now stream (decodeUtf8With lenientDecode (redactLogLine bytes))
              case appended of
                Left err -> pure (Left err)
                Right () -> loop bufferRef

    handleIOException :: IOException -> IO (Either String ())
    handleIOException exception
      | isEOFError exception = pure (Right ())
      | otherwise = pure (Left (show exception))

readBoundedLine :: Handle -> Int -> IORef BS.ByteString -> IO (Maybe BS.ByteString)
readBoundedLine handle maxBytes bufferRef = go BS.empty
  where
    go accumulated = do
      buffer <- readIORef bufferRef
      let (line, rest) = BS.break (== 10) buffer
      if not (BS.null rest)
        then do
          writeIORef bufferRef (BS.drop 1 rest)
          pure (Just (BS.take maxBytes (accumulated <> line)))
        else do
          let room = max 0 (maxBytes - BS.length accumulated)
              kept = BS.take room line
              next = accumulated <> kept
          writeIORef bufferRef BS.empty
          chunk <- BS.hGetSome handle 4096
          if BS.null chunk
            then pure (if BS.null next then Nothing else Just next)
            else do
              writeIORef bufferRef chunk
              go next

appendLog :: Runner -> TaskId -> UTCTime -> LogStream -> Text -> IO (Either String ())
appendLog runner tid now stream message = do
  result <- appendLogEntry runner tid now stream message
  pure (either (Left . T.unpack . storeErrorText) (const (Right ())) result)

appendLogEntry :: Runner -> TaskId -> UTCTime -> LogStream -> Text -> IO (Either StoreError ())
appendLogEntry runner tid now stream message = do
  result <-
    appendLogMessageToFile
      (runnerLogWriter runner)
      (taskLogPath (runnerLogRoot (runnerConfig runner)) tid)
      tid
      now
      stream
      InfoLevel
      (T.take maxLogLineChars message)
      (runnerStore runner)
  pure (const () <$> result)

retryMetadata :: Int -> IO (Either StoreError ()) -> IO (Either StoreError ())
retryMetadata attempts action = go attempts
  where
    go 0 = action
    go remaining = do
      result <- action
      case result of
        Left (StorePersistenceError _) | remaining > 1 -> threadDelay 100000 >> go (remaining - 1)
        _ -> pure result

maxLogLineChars :: Int
maxLogLineChars = 65536

appendRunnerLog :: Runner -> TaskId -> UTCTime -> LogStream -> Text -> IO (Either RunnerError ())
appendRunnerLog runner tid now stream message = do
  result <- appendLogEntry runner tid now stream message
  pure (either (Left . RunnerStoreFailure) (const (Right ())) result)

runnerTasks :: Runner -> IO [Task]
runnerTasks runner = getTasks <$> readTVarIO (runnerStore runner)

runnerHasLiveTask :: Runner -> TaskId -> IO Bool
runnerHasLiveTask runner tid = atomically $ Map.member tid <$> readTVar (runnerCancels runner)

cancelAllTasks :: Runner -> IO ()
cancelAllTasks runner = do
  tasks <- readTVarIO (runnerStore runner)
  mapM_ cancel (getTasks tasks)
  where
    cancel task =
      let attempt = currentAttempt task
          unresolvedHelperResume =
            helperResumeConfigured (runnerConfig runner)
              && attemptState attempt == Queued
              && attemptStep attempt == Just resumeLaunchStep
       in if unresolvedHelperResume
            then pure ()
            else void (cancelTask runner (taskId task))

cleanup :: Runner -> TaskId -> IO ()
cleanup runner tid =
  atomically $ do
    modifyTVar' (runnerCancels runner) (Map.delete tid)

notifyReader :: TMVar String -> MVar (Either String ()) -> Either SomeException (Either String ()) -> IO ()
notifyReader failureVar done result = do
  let value = either (Left . show) id result
  void (tryPutMVar done value)
  case value of
    Left message -> atomically (void (tryPutTMVar failureVar message))
    Right () -> pure ()

waitReaders :: ThreadId -> ThreadId -> Handle -> Handle -> MVar (Either String ()) -> MVar (Either String ()) -> IO (Either String ())
waitReaders outThread errThread outHandle errHandle outDone errDone = do
  result <- timeout readerTimeoutMicros (collect outDone errDone)
  case result of
    Just value -> pure value
    Nothing -> do
      second <- timeout readerTimeoutMicros (collect outDone errDone)
      case second of
        Just value -> pure value
        Nothing ->
          reapReaders outThread errThread outHandle errHandle outDone errDone
  where
    collect outVar errVar = do
      outResult <- readMVar outVar
      errResult <- readMVar errVar
      pure (outResult >> errResult)

reapReader :: ThreadId -> Handle -> MVar (Either String ()) -> IO (Either String ())
reapReader threadId handle done = do
  ignoreIOException (killThread threadId)
  ignoreIOException (hClose handle)
  readMVar done

reapReaders :: ThreadId -> ThreadId -> Handle -> Handle -> MVar (Either String ()) -> MVar (Either String ()) -> IO (Either String ())
reapReaders outThread errThread outHandle errHandle outDone errDone = do
  outResultVar <- newEmptyMVar
  errResultVar <- newEmptyMVar
  void $ forkFinally (reapReader outThread outHandle outDone) (\result -> void (tryPutMVar outResultVar (either (Left . show) id result)))
  void $ forkFinally (reapReader errThread errHandle errDone) (\result -> void (tryPutMVar errResultVar (either (Left . show) id result)))
  waited <-
    timeout readerCleanupMicros $ do
      outResult <- readMVar outResultVar
      errResult <- readMVar errResultVar
      pure (outResult >> errResult)
  pure (maybe (Left "log reader cleanup timed out") id waited)

readerTimeoutMicros :: Int
readerTimeoutMicros = 2000000

readerCleanupMicros :: Int
readerCleanupMicros = 1000000

taskTimeout :: Runner -> TaskSpec -> Int
taskTimeout runner spec =
  max 1 $
    min maxTaskTimeoutSeconds $
      case taskResources spec >>= resourceTimeoutSeconds of
        Just seconds -> seconds
        Nothing -> runnerDefaultTimeoutSeconds (runnerConfig runner)

maxTaskTimeoutSeconds :: Int
maxTaskTimeoutSeconds = 86400
