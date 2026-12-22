{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module HomeAgents.Container.Nspawn
  ( NspawnConfig (..)
  , NspawnHooks (..)
  , LaunchMode (..)
  , defaultNspawnHooks
  , minimalEnvironment
  , nspawnActions
  , recoveryDecision
  , UnitPresence (..)
  , ExitObservation (..)
  , completeStop
  , completeStopWith
  , cleanupWaiterOnSuccess
  , migrateOwnership
  , migrateOwnershipWith
  , prepareAttachmentMount
  ) where

import Control.Monad (forM_, void, when)
import Control.Concurrent (ThreadId, forkIO, killThread, threadDelay)
import Control.Concurrent.MVar (MVar, modifyMVar, newEmptyMVar, putMVar, readMVar, tryReadMVar, modifyMVar_, newMVar, withMVar)
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Control.Exception (Exception, IOException, SomeAsyncException, SomeException, catch, finally, fromException, mask, onException, throwIO, try, uninterruptibleMask_)
import Data.Bits ((.&.))
import Data.List (intercalate, isPrefixOf)
import Data.Maybe (isJust, isNothing)
import Data.Time.Clock (getCurrentTime)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.ByteString as BS
import qualified Data.Text as T
import Data.Word (Word64)
import HomeAgents.Container.Helper (HelperActions (..))
import HomeAgents.Container.Nspawn.Attachments (attachmentTaskDirectory, prepareAttachmentMount, removeAttachmentDirectory)
import HomeAgents.Container.Nspawn.Lifecycle
import HomeAgents.Container.Nspawn.Types
import HomeAgents.Container.Nspawn.Workspace
import qualified HomeAgents.Container.Resume as Resume
import qualified HomeAgents.Container.State as State
import qualified HomeAgents.Retention as Retention
import qualified HomeAgents.PiSession as PiSession
import HomeAgents.Container.Unit (UnitLimits (..), UnitPresence (..), UnitStopResult (..), readUnitSnapshot, runSync, startUnit, stopUnit, stopUnitDetailed, unitPresence, waitUnitExit)
import HomeAgents.Attachment (attachmentAttemptIdText, attachmentExtension, maxAttachmentBytes, validAttachmentComponent)
import HomeAgents.GitHub.Sha256 (sha256Hex)
import HomeAgents.Types (Attachment (..), AttemptId, TaskId, attemptIdText, taskIdText)
import System.Directory (canonicalizePath, createDirectory, createDirectoryIfMissing, doesDirectoryExist, listDirectory, removeDirectory, removeDirectoryRecursive, removeFile)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>), isAbsolute, makeRelative, splitDirectories, takeDirectory, takeFileName)
import System.IO (Handle, hClose, hPutStr, hSetEncoding, utf8)
import System.IO.Error (isAlreadyExistsError, isDoesNotExistError)
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.Files (FileStatus, deviceID, fileMode, fileOwner, fileSize, getFdStatus, getSymbolicLinkStatus, isDirectory, isRegularFile, isSymbolicLink, setFdMode, setFileMode, setOwnerAndGroup)
import System.Posix.Signals (nullSignal, sigKILL, sigTERM, signalProcess)
import System.Posix.Types (CGid, CMode (..), CPid, CUid, DeviceID, Fd (..))
import System.Posix.User (getEffectiveUserID)
import System.Posix.Unistd (fileSynchronise)
import System.Posix.IO (OpenFileFlags (cloexec, creat, directory, exclusive, nofollow, nonBlock, trunc), OpenMode (ReadOnly, WriteOnly), closeFd, defaultFileFlags, fdToHandle, openFd, openFdAt)
import qualified System.Posix.IO.ByteString as PIO
import Control.Exception (bracket)
import Foreign.C (CString)
import Foreign.C.Error (throwErrnoIfMinus1_)
import Foreign.C.Types (CInt (..), CUInt (..))
import Foreign.C.String (peekCString, withCString)
import Foreign.Ptr (FunPtr, freeHaskellFunPtr)
import System.Process
import System.Timeout (timeout)

waitRecordedExit :: FilePath -> IO (Maybe ExitCode)
waitRecordedExit path = go
  where
    go = do
      recorded <- State.readExitRecord path
      case recorded of
        Nothing -> threadDelay 100000 >> go
        Just (result, code, status, _) ->
          pure $ case (result, code, status) of
            ("success", _, _) -> Just ExitSuccess
            (_, "exited", value) -> case reads value of
              [(number, "")] -> Just (if number == 0 then ExitSuccess else ExitFailure number)
              _ -> Nothing
            _ -> Nothing

waitUnitSnapshot :: String -> IO (Either String State.UnitSnapshot)
waitUnitSnapshot unit = go (2 :: Int)
  where
    go 0 = pure (Left "unit snapshot timeout")
    go remaining = do
      result <- readUnitSnapshot unit
      case result of
        Right value -> pure (Right value)
        Left _ -> threadDelay 100000 >> go (remaining - 1)

writePromptFileExclusive :: FilePath -> String -> IO ()
writePromptFileExclusive path content = do
  removeFile path `catch` \(err :: IOException) ->
    if isDoesNotExistError err then pure () else ioError err
  fd <-
    openFd
      path
      WriteOnly
      defaultFileFlags
        { creat = Just 0o644
        , exclusive = True
        , nofollow = True
        , trunc = True
        }
  setFdMode fd 0o644 `onException` closeFd fd
  handle <- fdToHandle fd `onException` closeFd fd
  (hSetEncoding handle utf8 >> hPutStr handle content) `finally` hClose handle


nspawnActions :: NspawnConfig -> IO HelperActions
nspawnActions config = do
  containers <- newMVar Map.empty
  claimGate <- newMVar ()
  stored <- State.readGenerationRecord (State.globalGenerationPath (nspawnWorkspaceRoot config))
  initial <- case stored of
    Left err -> ioError (userError err)
    Right (Just value) -> pure value
    Right Nothing -> pure 0
  generations <- newIORef initial
  recoverContainers config containers generations
  pure
    HelperActions
      { helperStart = \tid prompt attachments -> do
          blocked <- freshStartBlocked config tid
          case blocked of
            Left code -> pure (Left code)
            Right () ->
              ( (startContainer config containers generations tid prompt attachments `catch` \WorkspaceExists -> pure (Left "workspace_exists"))
                  `catch` \WorkspaceCreateFailed -> pure (Left "workspace_create_failed")
              )
                `catch` \WorkspaceOwnershipFailed -> pure (Left "workspace_ownership_failed")
                `catch` \InvalidTaskId -> pure (Left "invalid_task_id")
      , helperWait = waitContainer containers
      , helperStop = stopContainer config containers
      , helperDestroy = destroyContainer config containers
      , helperClaimResume = claimResumeContainer config
      , helperStartResume = startResumeContainer config containers generations
      , helperResumeStatus = resumeStatusContainer config
      , helperFenceResume = fenceResumeContainer config
      , helperClaimGate = claimGate
      , helperClaimStatus = claimStatusContainer config
      }

freshStartBlocked :: NspawnConfig -> TaskId -> IO (Either String ())
freshStartBlocked config tid = do
  rootCheck <- validateWorkspaceRoot (nspawnWorkspaceRoot config)
  case rootCheck of
    Left code -> pure (Left code)
    Right () -> do
      rootIsDirectory <- doesDirectoryExist (nspawnWorkspaceRoot config)
      if not rootIsDirectory
        then pure (Right ())
        else do
          result <- Retention.readRetentionRecord (nspawnWorkspaceRoot config) tid
          pure $ case result of
            Left _ -> Left "resume_state_unreadable"
            Right Nothing -> Right ()
            Right (Just _) -> Left "task_id_retained"

validateWorkspaceRoot :: FilePath -> IO (Either String ())
validateWorkspaceRoot root = do
  statusResult <- try (getSymbolicLinkStatus root) :: IO (Either IOException FileStatus)
  case statusResult of
    Left err
      | isDoesNotExistError err -> pure (Right ())
      | otherwise -> pure (Left "workspace_ownership_failed")
    Right status
      | isSymbolicLink status -> pure (Left "workspace_ownership_failed")
      | not (isDirectory status) -> pure (Right ())
      | otherwise -> do
          uid <- getEffectiveUserID
          if uid /= 0
            then pure (Right ())
            else do
              checked <- try (requireRootOwnedParent (root </> ".root-check")) :: IO (Either WorkspaceOwnershipFailed ())
              pure $ either (const (Left "workspace_ownership_failed")) (const (Right ())) checked

retentionBlocked :: NspawnConfig -> TaskId -> IO (Either String ())
retentionBlocked config tid = do
  result <- Retention.readRetentionRecord (nspawnWorkspaceRoot config) tid
  pure $ case result of
    Left _ -> Left "resume_state_unreadable"
    Right Nothing -> Right ()
    Right (Just _) -> Left "resume_deleted"

claimResumeContainer :: NspawnConfig -> TaskId -> AttemptId -> Integer -> IO (Either String Resume.ClaimPhase)
claimResumeContainer config tid aid expected
  | reservedContainerId (T.unpack (taskIdText tid)) = pure (Left "invalid_task_id")
  | otherwise = do
      blocked <- retentionBlocked config tid
      case blocked of
        Left code -> pure (Left code)
        Right () -> claimResumeContainerNotDeleted config tid aid expected

claimResumeContainerNotDeleted :: NspawnConfig -> TaskId -> AttemptId -> Integer -> IO (Either String Resume.ClaimPhase)
claimResumeContainerNotDeleted config tid aid expected =
  Resume.transitionResumeStateIOGuarded (nspawnWorkspaceRoot config) (taskIdText tid) (retentionBlocked config tid) $ \state ->
    case Map.lookup (attemptIdText aid) (Resume.resumeClaims state) of
      Just claim
        | Resume.claimStoppedGeneration claim == expected -> pure (Right (Resume.claimPhase claim, state))
        | otherwise -> pure (Left "generation_mismatch")
      Nothing -> do
        workspace <- workspaceDirectory config (T.unpack (taskIdText tid))
        exists <- doesDirectoryExist workspace
        if not exists
          then pure (Left "workspace_missing")
          else case Resume.claimResume (attemptIdText aid) expected state of
            Left err -> pure (Left (resumeErrorCode err))
            Right next -> do
              session <- PiSession.selectPiSessionFile (sessionRootPath config) (taskIdText tid) "/workspace"
              pure $ case session of
                Left err -> Left (sessionErrorCode err)
                Right _ -> Right (Resume.Claimed, next)

claimStatusContainer :: NspawnConfig -> TaskId -> AttemptId -> IO (Either String (Maybe Resume.ClaimPhase))
claimStatusContainer config tid aid
  | reservedContainerId (T.unpack (taskIdText tid)) = pure (Left "invalid_task_id")
  | otherwise = do
      blocked <- retentionBlocked config tid
      case blocked of
        Left code -> pure (Left code)
        Right () -> claimStatusContainerNotDeleted config tid aid

claimStatusContainerNotDeleted :: NspawnConfig -> TaskId -> AttemptId -> IO (Either String (Maybe Resume.ClaimPhase))
claimStatusContainerNotDeleted config tid aid =
  Resume.withResumeTaskLock (nspawnWorkspaceRoot config) (taskIdText tid) $ do
    blocked <- retentionBlocked config tid
    case blocked of
      Left code -> pure (Left code)
      Right () -> do
        state <- Resume.readResumeState (nspawnWorkspaceRoot config) (taskIdText tid)
        pure $ case state of
          Left _ -> Left "resume_state_unreadable"
          Right value -> Right (Resume.claimPhase <$> Map.lookup (attemptIdText aid) (Resume.resumeClaims value))

fenceResumeContainer :: NspawnConfig -> TaskId -> AttemptId -> IO (Either String (Maybe Resume.ClaimPhase))
fenceResumeContainer config tid aid
  | reservedContainerId (T.unpack (taskIdText tid)) = pure (Left "invalid_task_id")
  | otherwise = do
      blocked <- retentionBlocked config tid
      case blocked of
        Left code -> pure (Left code)
        Right () -> fenceResumeContainerNotDeleted config tid aid

fenceResumeContainerNotDeleted :: NspawnConfig -> TaskId -> AttemptId -> IO (Either String (Maybe Resume.ClaimPhase))
fenceResumeContainerNotDeleted config tid aid =
  Resume.transitionResumeStateIOGuarded (nspawnWorkspaceRoot config) (taskIdText tid) (retentionBlocked config tid) $ \state ->
    let (decision, next) = Resume.fenceResume (attemptIdText aid) state
        phase = case decision of
          Resume.FenceObserved value -> Just value
          Resume.FenceInstalled -> Nothing
     in pure (Right (phase, next))

sessionErrorCode :: PiSession.PiSessionError -> String
sessionErrorCode err = case err of
  PiSession.PiSessionMissing -> "session_missing"
  PiSession.PiSessionAmbiguous -> "session_ambiguous"
  PiSession.PiSessionInvalid -> "session_invalid"

recoveryDecision :: State.LaunchRecord -> Either String State.UnitSnapshot -> Bool -> UnitPresence -> State.LaunchDecision
recoveryDecision record snapshot confirmed presence = case snapshot of
  Left _ | confirmed && State.launchPhase record == State.Creating && presence == UnitAbsent -> State.RemoveFinishedLaunch
  _ -> State.reconcileLaunch record (either (const Nothing) Just snapshot)

recoverContainers :: NspawnConfig -> MVar (Map String ContainerSlot) -> IORef Integer -> IO ()
recoverContainers config containers generations = do
  _ <- try (State.ensureStateDirectory (nspawnWorkspaceRoot config)) :: IO (Either IOException ())
  records <- State.listLaunchRecords (nspawnWorkspaceRoot config)
  forM_ records $ \(path, parsed) ->
    case parsed of
      Left _ -> pure ()
      Right record ->
        Resume.withResumeTaskLock (nspawnWorkspaceRoot config) (State.launchTaskId record) $ do
          snapshot <- readUnitSnapshot (State.launchUnit record)
          let generation = State.launchGeneration record
              task = T.unpack (State.launchTaskId record)
              recovered = RecoveredContainer (State.launchUnit record) (maybe "" id (State.launchInvocation record))
          atomicModifyIORef' generations (\value -> (max value generation, ()))
          confirmed <- State.readAcceptedRecord (State.acceptedPath (nspawnWorkspaceRoot config) (State.launchTaskId record <> "-" <> T.pack (show generation)))
          presence <- maybe (unitPresence (State.launchUnit record)) ($ State.launchUnit record) (hookUnitPresence (nspawnHooks config))
          resume <- Resume.readResumeState (nspawnWorkspaceRoot config) (State.launchTaskId record)
          let retained = case resume of
                Left _ -> True
                Right value -> Resume.retainsGeneration generation value
              preserve = modifyMVar_ containers (\current -> pure (Map.insert task (DestroyFailed generation recovered) current))
          case recoveryDecision record snapshot confirmed presence of
            State.RecoverLaunch -> preserve
            State.PreserveLaunch -> preserve
            State.RemoveFinishedLaunch
              | retained -> preserve
              | otherwise -> do
                  removed <- try (removeTaskState config task) :: IO (Either IOException ())
                  case removed of
                    Left err | not (isDoesNotExistError err) ->
                      modifyMVar_ containers (\current -> pure (Map.insert task (DestroyFailed generation FinishedContainer) current))
                    _ -> do
                      State.removeLaunchRecord path
                      State.removeAcceptedRecord (State.acceptedPath (nspawnWorkspaceRoot config) (State.launchTaskId record <> "-" <> T.pack (show generation)))

allocateGeneration :: NspawnConfig -> IORef Integer -> IO Integer
allocateGeneration config generations = do
  result <- try (Resume.withResumeTaskLock (nspawnWorkspaceRoot config) "generation" $ do
    stored <- State.readGenerationRecord (State.globalGenerationPath (nspawnWorkspaceRoot config))
    case stored of
      Left err -> ioError (userError err)
      Right current -> do
        next <- atomicModifyIORef' generations (\value ->
          let candidate = max (value + 1) (maybe 1 (+ 1) current)
           in (candidate, candidate))
        State.writeGenerationRecord (State.globalGenerationPath (nspawnWorkspaceRoot config)) next
        pure next) :: IO (Either IOException Integer)
  case result of
    Left _ -> throwIO WorkspaceCreateFailed
    Right value -> pure value

recordGenerationAtLeast :: NspawnConfig -> IORef Integer -> Integer -> IO Integer
recordGenerationAtLeast config generations target = do
  result <- try (Resume.withResumeTaskLock (nspawnWorkspaceRoot config) "generation" $ do
    stored <- State.readGenerationRecord (State.globalGenerationPath (nspawnWorkspaceRoot config))
    case stored of
      Left err -> ioError (userError err)
      Right current -> do
        let next = max target (maybe 0 id current)
        _ <- atomicModifyIORef' generations (\value -> (max value next, ()))
        State.writeGenerationRecord (State.globalGenerationPath (nspawnWorkspaceRoot config)) next
        pure target) :: IO (Either IOException Integer)
  case result of
    Left _ -> throwIO WorkspaceCreateFailed
    Right value -> pure value

startContainer :: NspawnConfig -> MVar (Map String ContainerSlot) -> IORef Integer -> TaskId -> T.Text -> [Attachment] -> IO (Either String String)
startContainer config containers generations tid prompt attachments = do
  prepared <- prepareAttachmentMount config tid FreshLaunch attachments
  case prepared of
    Left code -> pure (Left code)
    Right (attachmentMount, attachmentArgs) -> do
      result <- startContainerWith FreshLaunch config containers generations tid prompt attachments attachmentMount attachmentArgs
        `onException` removeAttachmentDirectory config tid FreshLaunch attachments
      case result of
        Left _ -> removeAttachmentDirectory config tid FreshLaunch attachments >> pure result
        Right _ -> pure result

resumeStatusContainer :: NspawnConfig -> TaskId -> IO (Either String (Maybe Integer))
resumeStatusContainer config tid
  | reservedContainerId (T.unpack (taskIdText tid)) = pure (Left "invalid_task_id")
  | otherwise = do
      blocked <- retentionBlocked config tid
      case blocked of
        Left code -> pure (Left code)
        Right () -> resumeStatusContainerNotDeleted config tid

resumeStatusContainerNotDeleted :: NspawnConfig -> TaskId -> IO (Either String (Maybe Integer))
resumeStatusContainerNotDeleted config tid = do
      let root = nspawnWorkspaceRoot config
          task = taskIdText tid
      status <- try (getSymbolicLinkStatus (Resume.resumePath root task)) :: IO (Either IOException FileStatus)
      case status of
        Left err
          | isDoesNotExistError err -> pure (Right Nothing)
          | otherwise -> pure (Left "resume_state_unreadable")
        Right _ -> Resume.withResumeTaskLock root task $ do
          blocked <- retentionBlocked config tid
          case blocked of
            Left code -> pure (Left code)
            Right () -> do
              state <- Resume.readResumeState root task
              pure $ case state of
                Left _ -> Left "resume_state_unreadable"
                Right value -> Right (Resume.resumeStoppedGeneration value)

startResumeContainer :: NspawnConfig -> MVar (Map String ContainerSlot) -> IORef Integer -> TaskId -> AttemptId -> Integer -> T.Text -> [Attachment] -> IO (Either String String)
startResumeContainer config containers generations tid aid expected prompt attachments
  | reservedContainerId (T.unpack (taskIdText tid)) = pure (Left "invalid_task_id")
  | otherwise = do
      blocked <- retentionBlocked config tid
      case blocked of
        Left code -> pure (Left code)
        Right () -> startResumeContainerNotDeleted config containers generations tid aid expected prompt attachments

startResumeContainerNotDeleted :: NspawnConfig -> MVar (Map String ContainerSlot) -> IORef Integer -> TaskId -> AttemptId -> Integer -> T.Text -> [Attachment] -> IO (Either String String)
startResumeContainerNotDeleted config containers generations tid aid expected prompt attachments = do
  let root = nspawnWorkspaceRoot config
      task = taskIdText tid
  preflight <- Resume.withResumeTaskLock root task $ do
    blocked <- retentionBlocked config tid
    case blocked of
      Left code -> pure (Left code)
      Right () -> do
        state <- Resume.readResumeState root task
        case state of
          Left _ -> pure (Left "resume_state_unreadable")
          Right value ->
            case Map.lookup (attemptIdText aid) (Resume.resumeClaims value) of
              Nothing -> pure (Left "not_claimed")
              Just claim
                | Resume.claimPhase claim == Resume.Started -> pure (Left "already_started")
                | Resume.claimStoppedGeneration claim /= expected -> pure (Left "generation_mismatch")
                | otherwise -> do
                    marked <- Resume.hasLaunchMarker root task
                    if marked
                      then pure (Left "launch_unknown")
                      else do
                        written <- try (Resume.writeLaunchMarker root task) :: IO (Either IOException ())
                        pure $ case written of
                          Left _ -> Left "launch_marker_failed"
                          Right () -> Right ()
  case preflight of
    Left code -> pure (Left code)
    Right () -> do
      prepared <- prepareAttachmentMount config tid (ResumeLaunch aid expected) attachments
      case prepared of
        Left code -> do
          when (code `elem` ["invalid_attachment", "attachment_copy_failed", "attachment_storage_full", "attachments_unavailable"]) $
            void (try (Resume.removeLaunchMarker root task) :: IO (Either IOException ()))
          pure (Left code)
        Right (attachmentMount, attachmentArgs) -> do
          result <-
            (startContainerWith (ResumeLaunch aid expected) config containers generations tid prompt attachments attachmentMount attachmentArgs
              `catch` \(_ :: WorkspaceOwnershipFailed) -> pure (Left "workspace_ownership_failed"))
              `onException` removeAttachmentDirectory config tid (ResumeLaunch aid expected) attachments
          case result of
            Right containerId -> do
              _ <- try (Resume.removeLaunchMarker root task) :: IO (Either IOException ())
              pure (Right containerId)
            Left code -> do
              removeAttachmentDirectory config tid (ResumeLaunch aid expected) attachments
              when (code `elem` ["not_ready", "invalid_workspace", "workspace_missing", "cleanup_pending", "invalid_task_id", "workspace_ownership_failed"]) $ void (try (Resume.removeLaunchMarker root task) :: IO (Either IOException ()))
              pure (Left code)

startContainerWith :: LaunchMode -> NspawnConfig -> MVar (Map String ContainerSlot) -> IORef Integer -> TaskId -> T.Text -> [Attachment] -> Maybe FilePath -> [String] -> IO (Either String String)
startContainerWith mode config containers generations tid prompt attachments attachmentMount attachmentArgs = mask $ \restore -> do
  when (hookSystemd (nspawnHooks config) && isNothing (State.launchUnitName (taskIdText tid) 1)) (throwIO InvalidTaskId)
  workspace <- restore (workspacePath tid)
  case workspace of
    Left message -> pure (Left message)
    Right directory -> do
      generation <- case mode of
        FreshLaunch -> allocateGeneration config generations
        ResumeLaunch _ expected -> recordGenerationAtLeast config generations (expected + 1)
      reserved <- modifyMVar containers $ \current ->
        case Map.lookup containerId current of
          Nothing
            | isFreshLaunch mode -> pure (Map.insert containerId (Reserved generation) current, Right ())
          Nothing
            | ResumeLaunch _ _ <- mode -> pure (Map.insert containerId (Reserved generation) current, Right ())
          Just (Active currentGeneration _)
            | ResumeLaunch _ expected <- mode
            , currentGeneration == expected -> pure (Map.insert containerId (Reserved generation) current, Right ())
          Just (CleanupPending pendingGeneration pendingContainer) -> pure (current, Left (Right (Just (pendingGeneration, pendingContainer))))
          Just (DestroyFailed currentGeneration _)
            | ResumeLaunch _ expected <- mode
            , currentGeneration == expected -> pure (Map.insert containerId (Reserved generation) current, Right ())
          Just (DestroyFailed _ _) -> pure (current, Left (Left "not_ready"))
          Just _ -> pure (current, Left (Right Nothing))
          Nothing -> pure (current, Left (Left "not_ready"))
      case reserved of
        Left (Left code) -> pure (Left code)
        Left (Right (Just (pendingGeneration, _pendingContainer))) -> do
          claimed <- modifyMVar containers $ \current ->
            case Map.lookup containerId current of
              Just (CleanupPending currentGeneration currentContainer) | currentGeneration == pendingGeneration ->
                pure (Map.insert containerId (Cleaning currentGeneration currentContainer) current, Just currentContainer)
              _ -> pure (current, Nothing)
          case claimed of
            Nothing -> pure (Left "cleanup_pending")
            Just currentContainer -> do
              reaped <- runCleanup config containers containerId pendingGeneration currentContainer
              if reaped
                then do
                  removeTaskStateOrLaunchArtifacts mode config containerId pendingGeneration `finally` removeIfGeneration containers containerId pendingGeneration
                  if isFreshLaunch mode
                    then do
                      preparedAgain <- prepareAttachmentMount config tid mode attachments
                      case preparedAgain of
                        Left code -> pure (Left code)
                        Right (newMount, newArgs) ->
                          startContainerWith mode config containers generations tid prompt attachments newMount newArgs
                    else startContainerWith mode config containers generations tid prompt attachments attachmentMount attachmentArgs
                else pure (Left "cleanup_pending")
        Left (Right Nothing) -> pure (Left "already_started")
        Right () -> do
          uidShift <-
            (withUidShiftLock config $ case mode of
              FreshLaunch -> do
                shift <- allocateUidShift config generation
                prepareWorkspace config shift directory
                pure shift
              ResumeLaunch _ _ -> resolveResumeUidShift config generation containerId directory)
              `onException` removeIfGeneration containers containerId generation
          when (isFreshLaunch mode) $
            prepareSessionDirectory config uidShift containerId
              `onException` do
                _ <- try (removeWorkspace config directory) :: IO (Either IOException ())
                removeIfGeneration containers containerId generation
          let promptFileName = ".prompt-" <> show generation <> ".md"
              promptHostPath = sessionDirectory config containerId </> promptFileName
              removePromptFile = void (try (removeFile promptHostPath) :: IO (Either IOException ()))
              cleanupSpawnFailure = do
                removePromptFile
                removeAttachmentDirectory config tid mode attachments
                removed <- try (removeTaskStateOrLaunchArtifacts mode config containerId generation) :: IO (Either IOException ())
                case removed of
                  Left err | not (isDoesNotExistError err) ->
                    setDestroyFailed containers containerId generation FinishedContainer
                  _ -> do
                    when (hookSystemd (nspawnHooks config)) $ do
                      State.removeAcceptedRecord (State.acceptedPath (nspawnWorkspaceRoot config) (taskIdText tid <> "-" <> T.pack (show generation)))
                      State.removeLaunchRecord (State.statePath (nspawnWorkspaceRoot config) (taskIdText tid))
                    removeIfGeneration containers containerId generation
          (restore (maybe (pure ()) id (hookBeforeSpawn (nspawnHooks config))))
            `onException` cleanupSpawnFailure
          (recorder, environment) <-
            (do
               found <- lookupEnv "HOME_AGENTS_HELPER_RECORDER"
               env <- minimalEnvironment
               pure (found, env))
              `onException` cleanupSpawnFailure
          promptWritten <-
            (try (writePromptFileExclusive promptHostPath (T.unpack prompt)) :: IO (Either IOException ()))
              `onException` cleanupSpawnFailure
          let startPrepared = do
                let piCommand =
                      case (nspawnPiSettings config, nspawnAgentsMd config) of
                        (Nothing, Nothing) -> [nspawnPiPath config]
                        (Just settingsPath, Nothing) ->
                          [ "/bin/sh"
                          , "-c"
                          , "/bin/mkdir -p /tmp/pi-agent && /bin/chmod 700 /tmp/pi-agent && /bin/cp \"$1\" /tmp/pi-agent/settings.json && /bin/chmod 600 /tmp/pi-agent/settings.json && export PI_CODING_AGENT_DIR=/tmp/pi-agent && shift && exec \"$@\""
                          , "home-agents-pi"
                          , settingsPath
                          , nspawnPiPath config
                          ]
                        (Nothing, Just agentsMdPath) ->
                          [ nspawnPiPath config
                          , "--append-system-prompt"
                          , agentsMdPath
                          ]
                        (Just settingsPath, Just agentsMdPath) ->
                          [ "/bin/sh"
                          , "-c"
                          , "/bin/mkdir -p /tmp/pi-agent && /bin/chmod 700 /tmp/pi-agent && /bin/cp \"$1\" /tmp/pi-agent/settings.json && /bin/chmod 600 /tmp/pi-agent/settings.json && /bin/cp \"$2\" /tmp/pi-agent/AGENTS.md && /bin/chmod 600 /tmp/pi-agent/AGENTS.md && export PI_CODING_AGENT_DIR=/tmp/pi-agent && shift 2 && exec \"$@\""
                          , "home-agents-pi"
                          , settingsPath
                          , agentsMdPath
                          , nspawnPiPath config
                          ]
                    args =
                      [ "--quiet"
                      , "--settings=no"
                      , "--directory"
                      , nspawnRootfs config
                      , "--volatile=overlay"
                      , "--as-pid2"
                      , "--private-network"
                      , "--private-users=" <> show uidShift
                      , "--private-users-ownership=off"
                      , "--drop-capability=" <> nspawnDroppedCapabilities
                      , "--tmpfs"
                      , "/tmp:mode=1777"
                      , "--bind-ro"
                      , nspawnStore config <> ":/nix/store"
                      , "--bind"
                      , directory <> ":/workspace"
                      , "--bind"
                      , sessionDirectory config containerId <> ":/sessions"
                      ]
                      <> (case attachmentMount of
                            Just path -> ["--bind-ro", path <> ":/attachments"]
                            Nothing -> [])
                      <> [ "--chdir"
                      , "/workspace"
                      , "--"
                      , "/bin/setpriv"
                      , "--reuid=1000"
                      , "--regid=1000"
                      , "--clear-groups"
                      , "--inh-caps=-all"
                      , "--bounding-set=-all"
                      , "--no-new-privs"
                      ]
                      <> piCommand
                      <> [ "--mode"
                         , "json"
                         , "--session-dir"
                         , "/sessions"
                         , "--session-id"
                         , T.unpack (taskIdText tid)
                         , "--model"
                         , nspawnModel config
                         , "--"
                         , "@/sessions/" <> promptFileName
                         ]
                         <> attachmentArgs
                    unitNameMaybe = State.launchUnitName (taskIdText tid) generation
                    command = nspawnExecutable config : args
                    stopPost = case recorder of
                      Nothing -> Nothing
                      Just exe -> Just [exe, "--record-exit", nspawnWorkspaceRoot config, T.unpack (taskIdText tid), show generation]
                    process =
                      (proc (nspawnExecutable config) args)
                        { cwd = Just directory
                        , std_in = NoStream
                        , std_out = NoStream
                        , std_err = if hookSystemd (nspawnHooks config) then Inherit else NoStream
                        , create_group = True
                        , close_fds = True
                        , env = Just environment
                        }
                (when (hookSystemd (nspawnHooks config)) $ do
                   State.ensureStateDirectory (nspawnWorkspaceRoot config)
                   case unitNameMaybe of
                     Nothing -> pure ()
                     Just unit ->
                       State.writeLaunchRecord
                         (State.statePath (nspawnWorkspaceRoot config) (taskIdText tid))
                         (State.LaunchRecord (taskIdText tid) (T.pack containerId) generation State.Creating unit Nothing Nothing))
                  `onException` cleanupSpawnFailure
                launched <-
                  if hookSystemd (nspawnHooks config)
                    then case unitNameMaybe of
                      Nothing -> pure (Right Nothing)
                      Just unit -> do
                        let limits = UnitLimits (nspawnCpuCores config) (nspawnMemoryMiB config) nspawnTasksMax nspawnRuntimeMaxSeconds
                        result <- maybe (startUnit unit generation limits command stopPost) ($ unit) (hookStartUnit (nspawnHooks config))
                        case result of
                          Left err -> do
                            presence <- maybe (unitPresence unit) ($ unit) (hookUnitPresence (nspawnHooks config))
                            case presence of
                              UnitAbsent -> cleanupSpawnFailure
                              _ -> pure ()
                            pure (Left err)
                          Right () -> do
                            marker <- runSync (State.writeAcceptedRecord (State.acceptedPath (nspawnWorkspaceRoot config) (taskIdText tid <> "-" <> T.pack (show generation))))
                            case marker of
                              Left err -> do
                                stopped <- stopUnit unit
                                case stopped of
                                  Right () -> cleanupSpawnFailure >> pure (Left err)
                                  Left _ -> pure (Left "start_failed")
                              Right () -> pure (Right Nothing)
                    else do
                      spawned <- (try (uninterruptibleMask_ (createProcess process)) :: IO (Either IOException (Maybe Handle, Maybe Handle, Maybe Handle, ProcessHandle)))
                        `onException` cleanupSpawnFailure
                      case spawned of
                        Left err -> cleanupSpawnFailure >> pure (Left (show err))
                        Right (_, _, _, handle) -> pure (Right (Just handle))
                case launched of
                  Left err -> pure (Left err)
                  Right handle -> do
                    groupId <- maybe (pure Nothing) getPid handle
                    let liveUnit = if hookSystemd (nspawnHooks config) then unitNameMaybe else Nothing
                    let baseWait = case liveUnit of
                          Just unit | hookSystemd (nspawnHooks config) ->
                            case recorder of
                              Just _ -> waitRecordedExit (State.exitPath (nspawnWorkspaceRoot config) (taskIdText tid <> "-" <> T.pack (show generation)))
                              Nothing -> waitUnitExit unit
                          _ -> maybe (pure Nothing) (fmap Just . waitForProcess) handle
                        wait = baseWait `finally` removePromptFile
                    exitVar <- newEmptyMVar
                    waiter <- forkIO $ do
                      observed <- (wait `catch` \(_ :: SomeException) -> pure Nothing)
                      putMVar exitVar (maybe ExitObservationFailed ExitObserved observed)
                    let container = LiveContainer handle wait liveUnit exitVar groupId waiter
                        cleanupStart = do
                          setCleaning containers containerId generation container
                          reaped <- runCleanup config containers containerId generation container
                          if reaped
                            then do
                              waited <- case container of
                                LiveContainer _ waitAction _ _ _ _ -> isJust <$> timeout 2000000 waitAction
                                RecoveredContainer _ _ -> pure True
                                FinishedContainer -> pure True
                              if waited
                                then
                                  (removeTaskStateOrLaunchArtifacts mode config containerId generation >> removeIfGeneration containers containerId generation)
                                    `catch` \(_ :: IOException) -> setDestroyFailed containers containerId generation container
                                else setCleanupPending containers containerId generation container
                            else pure ()
                    (do
                       when (hookSystemd (nspawnHooks config)) $
                         case unitNameMaybe of
                           Nothing -> pure ()
                           Just unit -> do
                             snapshot <- waitUnitSnapshot unit
                             case snapshot of
                               Left _ ->
                                 State.writeLaunchRecord
                                   (State.statePath (nspawnWorkspaceRoot config) (taskIdText tid))
                                   (State.LaunchRecord (taskIdText tid) (T.pack containerId) generation State.Running unit Nothing Nothing)
                               Right value ->
                                 State.writeLaunchRecord
                                   (State.statePath (nspawnWorkspaceRoot config) (taskIdText tid))
                                   (State.LaunchRecord (taskIdText tid) (T.pack containerId) generation State.Running unit (Just (State.unitInvocation value)) (State.unitExitStatus value))
                       maybe (pure ()) (\hook -> maybe (pure ()) hook handle) (hookAfterSpawn (nspawnHooks config))
                       published <- modifyMVar containers $ \current ->
                         case Map.lookup containerId current of
                           Just (Reserved currentGeneration) | currentGeneration == generation ->
                             pure (Map.insert containerId (Active generation (LiveContainer handle wait liveUnit exitVar groupId waiter)) current, True)
                           _ -> pure (current, False)
                       if published
                         then case mode of
                           FreshLaunch -> pure (Right containerId)
                           ResumeLaunch aid _ -> do
                             marked <- try (Resume.transitionResumeStateIOGuarded (nspawnWorkspaceRoot config) (taskIdText tid) (retentionBlocked config tid) $ \state ->
                               pure $ case Resume.markStarted (attemptIdText aid) generation state of
                                 Left err -> Left (resumeErrorCode err)
                                 Right next -> Right ((), next)) :: IO (Either IOException (Either String ()))
                             case marked of
                               Right (Right ()) -> pure (Right containerId)
                               _ -> do
                                 cleanupStart
                                 pure (Left "claim_failed")
                         else do
                           let cleanedContainer = LiveContainer handle wait liveUnit exitVar groupId waiter
                           claimCleanup containers containerId generation cleanedContainer
                           reaped <- runCleanup config containers containerId generation cleanedContainer
                           if reaped
                             then do
                               removeDirectoryRecursive directory `finally` removeIfGeneration containers containerId generation
                               pure (Left "already_started")
                             else pure (Left "start_failed")
                      )
                      `onException` cleanupStart
          case promptWritten of
            Left _ -> cleanupSpawnFailure >> pure (Left "start_failed")
            Right () -> startPrepared
  where
    containerId = T.unpack (taskIdText tid)
    workspacePath tid' = do
      let root = nspawnWorkspaceRoot config
          path = root </> T.unpack (taskIdText tid')
      if reservedContainerId (T.unpack (taskIdText tid'))
        then pure (Left "invalid_task_id")
        else if validRelative root path
          then pure (Right path)
          else pure (Left "invalid_workspace")
    validRelative root workspace =
      let relative = makeRelative root workspace
       in null relative || (not (".." `elem` splitDirectories relative) && not ("/" `isPrefixOf` relative))
