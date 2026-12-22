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

foreign import ccall unsafe "mkdirat" c_mkdirat :: CInt -> CString -> CMode -> IO CInt

type ChownHook = CString -> IO ()

foreign import ccall unsafe "home_agents_chown_tree_fd"
  c_chown_tree_fd :: CInt -> CUInt -> CUInt -> IO CInt

foreign import ccall safe "home_agents_chown_tree_fd_hook"
  c_chown_tree_fd_hook :: CInt -> CUInt -> CUInt -> FunPtr ChownHook -> IO CInt

foreign import ccall "wrapper"
  mkChownHook :: ChownHook -> IO (FunPtr ChownHook)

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

data LaunchMode
  = FreshLaunch
  | ResumeLaunch AttemptId Integer
  deriving (Eq, Show)

data ExitObservation
  = ExitObserved ExitCode
  | ExitObservationFailed
  deriving (Eq, Show)

data RunningContainer
  = LiveContainer (Maybe ProcessHandle) (IO (Maybe ExitCode)) (Maybe String) (MVar ExitObservation) (Maybe CPid) ThreadId
  | RecoveredContainer String String
  | FinishedContainer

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


slotGeneration :: ContainerSlot -> Integer
slotGeneration slot = case slot of
  Reserved generation -> generation
  Active generation _ -> generation
  CleanupPending generation _ -> generation
  Cleaning generation _ -> generation
  DestroyFailed generation _ -> generation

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

reservedContainerId :: String -> Bool
reservedContainerId value = value `elem` ["state", "sessions", "attachments"]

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

sessionErrorCode :: PiSession.PiSessionError -> String
sessionErrorCode err = case err of
  PiSession.PiSessionMissing -> "session_missing"
  PiSession.PiSessionAmbiguous -> "session_ambiguous"
  PiSession.PiSessionInvalid -> "session_invalid"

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

attachmentCopyGate :: MVar ()
attachmentCopyGate = unsafePerformIO (newMVar ())
{-# NOINLINE attachmentCopyGate #-}

maxHelperAttachmentBytes :: Integer
maxHelperAttachmentBytes = 512 * 1024 * 1024

maxHelperAttachmentEntries :: Integer
maxHelperAttachmentEntries = 4096

helperAttachmentUsage :: NspawnConfig -> IO (Maybe (Integer, Integer))
helperAttachmentUsage config = do
  helperUid <- getEffectiveUserID
  let root = nspawnWorkspaceRoot config </> "attachments"
  statusResult <- try (getSymbolicLinkStatus root) :: IO (Either IOException FileStatus)
  case statusResult of
    Left err
      | isDoesNotExistError err -> pure (Just (0, 0))
      | otherwise -> pure Nothing
    Right status
      | not (isDirectory status) || isSymbolicLink status || fileOwner status /= helperUid || (fileMode status .&. 0o022) /= 0 -> pure Nothing
      | otherwise -> scanDirectory root
  where
    scanDirectory path = do
      exists <- doesDirectoryExist path
      if not exists
        then pure (Just (0, 0))
        else do
          entriesResult <- try (listDirectory path) :: IO (Either IOException [FilePath])
          case entriesResult of
            Left _ -> pure Nothing
            Right entries -> do
              parts <- traverse (scanEntry path) entries
              pure (fmap (foldl addUsage (0, 0)) (sequence parts))
    scanEntry path entry = do
      let child = path </> entry
      statusResult <- try (getSymbolicLinkStatus child) :: IO (Either IOException FileStatus)
      case statusResult of
        Left _ -> pure Nothing
        Right status
          | isDirectory status && not (isSymbolicLink status) -> do
              childUsage <- scanDirectory child
              pure (fmap (\(bytes, entries) -> (bytes, entries + 1)) childUsage)
          | isRegularFile status -> pure (Just (fromIntegral (fileSize status), 1))
          | otherwise -> pure (Just (0, 0))
    addUsage (bytes, entries) (moreBytes, moreEntries) = (bytes + moreBytes, entries + moreEntries)

attachmentTaskDirectory :: NspawnConfig -> String -> FilePath
attachmentTaskDirectory config taskText =
  nspawnWorkspaceRoot config </> "attachments" </> taskText

pathExists :: FilePath -> IO Bool
pathExists path = do
  result <- try (getSymbolicLinkStatus path) :: IO (Either IOException FileStatus)
  pure $ case result of
    Left err -> not (isDoesNotExistError err)
    Right _ -> True

prepareAttachmentMount :: NspawnConfig -> TaskId -> LaunchMode -> [Attachment] -> IO (Either String (Maybe FilePath, [String]))
prepareAttachmentMount _ _ _ [] = pure (Right (Nothing, []))
prepareAttachmentMount config tid mode attachments = do
  sourceRootResult <- lookupEnv "HOME_AGENTS_HELPER_ATTACHMENT_SOURCE_ROOT"
  case sourceRootResult of
    Nothing -> pure (Left "attachments_unavailable")
    Just sourceRoot -> do
      let taskText = taskIdText tid
          attemptText = case mode of
            FreshLaunch -> attachmentAttemptIdText (head attachments)
            ResumeLaunch aid _ -> attemptIdText aid
      if not (validAttachmentComponent attemptText)
        || any (\attachment -> not (validAttachmentComponent (attachmentId attachment)) || attachmentAttemptIdText attachment /= attemptText) attachments
        then pure (Left "invalid_attachment")
        else do
          openedRoot <- try (openFd sourceRoot ReadOnly defaultFileFlags {directory = True, nofollow = True, cloexec = True, nonBlock = True}) :: IO (Either IOException Fd)
          case openedRoot of
            Left _ -> pure (Left "attachment_copy_failed")
            Right sourceRootFd -> bracket (pure sourceRootFd) closeFd $ \rootFd -> do
              rootStatusResult <- try (getFdStatus rootFd) :: IO (Either IOException FileStatus)
              case rootStatusResult of
                Left _ -> pure (Left "attachment_copy_failed")
                Right rootStatus
                  | not (isDirectory rootStatus) || isSymbolicLink rootStatus -> pure (Left "attachment_copy_failed")
                  | otherwise -> do
                      let taskDir = attachmentTaskDirectory config (T.unpack taskText)
                          destDir = taskDir </> T.unpack attemptText
                          rootOwner = fileOwner rootStatus
                          rootDevice = deviceID rootStatus
                      withMVar attachmentCopyGate $ \_ -> do
                        rootCheck <- validateResumeTaskDir config mode taskDir
                        case rootCheck of
                          Left reason -> pure (Left reason)
                          Right () -> do
                            destinationExists <- case mode of
                              FreshLaunch -> pathExists taskDir
                              ResumeLaunch _ _ -> pathExists destDir
                            if destinationExists
                              then pure (Left "already_started")
                              else do
                                usage <- helperAttachmentUsage config
                                let newBytes = sum (map (toInteger . attachmentSize) attachments)
                                    newEntries = toInteger (length attachments) + 2
                                case usage of
                                  Nothing -> pure (Left "attachment_storage_full")
                                  Just (usedBytes, usedEntries)
                                    | usedBytes + newBytes > maxHelperAttachmentBytes || usedEntries + newEntries > maxHelperAttachmentEntries ->
                                        pure (Left "attachment_storage_full")
                                    | otherwise -> do
                                        dirResult <- try $ do
                                          helperUid <- getEffectiveUserID
                                          let attachmentsRoot = takeDirectory taskDir
                                          createDirectoryIfMissing True attachmentsRoot
                                          rootStatus <- getSymbolicLinkStatus attachmentsRoot
                                          when (not (isDirectory rootStatus) || isSymbolicLink rootStatus || fileOwner rootStatus /= helperUid || (fileMode rootStatus .&. 0o022) /= 0) $
                                            ioError (userError "unsafe attachment storage root")
                                          case mode of
                                            FreshLaunch -> createDirectory taskDir >> createDirectory destDir
                                            ResumeLaunch _ _ -> do
                                              taskExists <- pathExists taskDir
                                              when taskExists $ do
                                                taskStatus <- getSymbolicLinkStatus taskDir
                                                when (not (isDirectory taskStatus) || isSymbolicLink taskStatus || fileOwner taskStatus /= helperUid || (fileMode taskStatus .&. 0o022) /= 0) $
                                                  ioError (userError "unsafe task attachment directory")
                                              createDirectoryIfMissing True taskDir
                                              createDirectory destDir
                                        case dirResult of
                                          Left err
                                            | isAlreadyExistsError err -> pure (Left "already_started")
                                            | otherwise -> pure (Left "attachment_copy_failed")
                                          Right () -> do
                                            result <- try $ do
                                              helperUid <- getEffectiveUserID
                                              destFd <- openFd destDir ReadOnly defaultFileFlags {directory = True, nofollow = True, cloexec = True, nonBlock = True}
                                              bracket (pure destFd) closeFd $ \destDirectoryFd -> do
                                                destStatus <- getFdStatus destDirectoryFd
                                                if not (isDirectory destStatus) || fileOwner destStatus /= helperUid
                                                  then pure (Left "attachment_copy_failed")
                                                  else do
                                                    copied <- withAttachmentDir rootOwner rootDevice rootFd (T.unpack taskText) $ \taskFd ->
                                                      withAttachmentDir rootOwner rootDevice taskFd (T.unpack attemptText) $ \attemptFd ->
                                                        copyAll rootOwner rootDevice attemptFd destDirectoryFd attachments
                                                    case copied of
                                                      Left reason -> pure (Left reason)
                                                      Right () -> do
                                                        setFdMode destDirectoryFd 0o555
                                                        fileSynchronise destDirectoryFd
                                                        pure (Right (Just destDir, ["@/attachments/" <> T.unpack (attachmentId attachment) <> "." <> attachmentExtension attachment | attachment <- attachments]))
                                            case result of
                                              Left (_ :: IOException) -> do
                                                cleanupPartial
                                                pure (Left "attachment_copy_failed")
                                              Right (Left reason) -> do
                                                cleanupPartial
                                                pure (Left reason)
                                              Right value -> pure value
                                            where
                                              cleanupPartial = do
                                                void (try (removeDirectoryRecursive destDir) :: IO (Either IOException ()))
                                                void (try (removeDirectory taskDir) :: IO (Either IOException ()))

validateResumeTaskDir :: NspawnConfig -> LaunchMode -> FilePath -> IO (Either String ())
validateResumeTaskDir config mode taskDir = do
  helperUid <- getEffectiveUserID
  let root = nspawnWorkspaceRoot config </> "attachments"
  rootResult <- try $ do
    createDirectoryIfMissing True root
    status <- getSymbolicLinkStatus root
    when (not (isDirectory status) || isSymbolicLink status || fileOwner status /= helperUid || (fileMode status .&. 0o022) /= 0) $
      ioError (userError "unsafe attachment storage root")
  case rootResult of
    Left (_ :: IOException) -> pure (Left "attachment_copy_failed")
    Right () -> case mode of
      FreshLaunch -> pure (Right ())
      ResumeLaunch _ _ -> do
        statusResult <- try (getSymbolicLinkStatus taskDir) :: IO (Either IOException FileStatus)
        pure $ case statusResult of
          Left err
            | isDoesNotExistError err -> Right ()
            | otherwise -> Left "attachment_copy_failed"
          Right status
            | isDirectory status
            , not (isSymbolicLink status)
            , fileOwner status == helperUid
            , (fileMode status .&. 0o022) == 0 -> Right ()
            | otherwise -> Left "attachment_copy_failed"

copyAll :: CUid -> DeviceID -> Fd -> Fd -> [Attachment] -> IO (Either String ())
copyAll _ _ _ _ [] = pure (Right ())
copyAll rootOwner rootDevice attemptFd destFd (attachment : rest) = do
  let fileName = T.unpack (attachmentId attachment) <> "." <> attachmentExtension attachment
  copied <- copyAttachmentFile rootOwner rootDevice attemptFd destFd fileName attachment
  case copied of
    Left reason -> pure (Left reason)
    Right () -> copyAll rootOwner rootDevice attemptFd destFd rest

withAttachmentDir :: CUid -> DeviceID -> Fd -> String -> (Fd -> IO (Either String a)) -> IO (Either String a)
withAttachmentDir expectedOwner expectedDevice parent name action = do
  opened <- try (openFdAt (Just parent) name ReadOnly defaultFileFlags {directory = True, nofollow = True, cloexec = True, nonBlock = True}) :: IO (Either IOException Fd)
  case opened of
    Left _ -> pure (Left "attachment_copy_failed")
    Right fd -> do
      statusResult <- try (getFdStatus fd) :: IO (Either IOException FileStatus)
      case statusResult of
        Right status
          | isDirectory status && not (isSymbolicLink status)
          , fileOwner status == expectedOwner
          , deviceID status == expectedDevice ->
              action fd `finally` closeFd fd
        _ -> closeFd fd >> pure (Left "attachment_copy_failed")

writeAllFd :: Fd -> BS.ByteString -> IO ()
writeAllFd fd bytes
  | BS.null bytes = pure ()
  | otherwise = do
      written <- PIO.fdWrite fd bytes
      when (written <= 0) (ioError (userError "cannot write attachment"))
      writeAllFd fd (BS.drop (fromIntegral written) bytes)

copyAttachmentFile :: CUid -> DeviceID -> Fd -> Fd -> String -> Attachment -> IO (Either String ())
copyAttachmentFile expectedOwner expectedDevice attemptFd destFd fileName attachment = do
  if attachmentSize attachment <= 0 || attachmentSize attachment > maxAttachmentBytes
    then pure (Left "attachment_copy_failed")
    else do
      opened <- try (openFdAt (Just attemptFd) fileName ReadOnly defaultFileFlags {nofollow = True, cloexec = True, nonBlock = True}) :: IO (Either IOException Fd)
      case opened of
        Left _ -> pure (Left "attachment_copy_failed")
        Right fileFd -> bracket (pure fileFd) closeFd $ \fd -> do
          statusResult <- try (getFdStatus fd) :: IO (Either IOException FileStatus)
          case statusResult of
            Right status
              | isRegularFile status
              , fileOwner status == expectedOwner
              , deviceID status == expectedDevice
              , fileSize status == fromIntegral (attachmentSize attachment) -> do
                  bytesResult <- readAttachmentBytes fd (attachmentSize attachment)
                  case bytesResult of
                    Left reason -> pure (Left reason)
                    Right bytes
                      | T.pack (sha256Hex bytes) /= attachmentSha256 attachment -> pure (Left "attachment_copy_failed")
                      | otherwise -> do
                          writeResult <- try $ do
                            destFile <- openFdAt (Just destFd) fileName WriteOnly defaultFileFlags {creat = Just 0o600, exclusive = True, nofollow = True, cloexec = True, nonBlock = True}
                            bracket (pure destFile) closeFd $ \destinationHandle -> do
                              writeAllFd destinationHandle bytes
                              setFdMode destinationHandle 0o444
                              fileSynchronise destinationHandle
                          pure $ either (const (Left "attachment_copy_failed")) (const (Right ())) (writeResult :: Either IOException ())
            _ -> pure (Left "attachment_copy_failed")

readAttachmentBytes :: Fd -> Int -> IO (Either String BS.ByteString)
readAttachmentBytes fd expectedSize = go 0 []
  where
    go total chunks
      | total == expectedSize = pure (Right (BS.concat (reverse chunks)))
      | total > expectedSize = pure (Left "attachment_copy_failed")
      | otherwise = do
          let remaining = expectedSize - total
          chunkResult <- try (PIO.fdRead fd (fromIntegral (min remaining 65536))) :: IO (Either IOException BS.ByteString)
          case chunkResult of
            Left _ -> pure (Left "attachment_copy_failed")
            Right chunk
              | BS.null chunk -> pure (Left "attachment_copy_failed")
              | otherwise -> go (total + BS.length chunk) (chunk : chunks)

removeAttachmentDirectory :: NspawnConfig -> TaskId -> LaunchMode -> [Attachment] -> IO ()
removeAttachmentDirectory _ _ _ [] = pure ()
removeAttachmentDirectory config tid mode _ = do
  let taskDir = attachmentTaskDirectory config (T.unpack (taskIdText tid))
      path = case mode of
        FreshLaunch -> taskDir
        ResumeLaunch aid _ -> taskDir </> T.unpack (attemptIdText aid)
  void (try (removeDirectoryRecursive path) :: IO (Either IOException ()))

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

isFreshLaunch :: LaunchMode -> Bool
isFreshLaunch FreshLaunch = True
isFreshLaunch (ResumeLaunch _ _) = False

removeTaskStateOrLaunchArtifacts :: LaunchMode -> NspawnConfig -> String -> Integer -> IO ()
removeTaskStateOrLaunchArtifacts FreshLaunch config containerId generation = do
  removeTaskState config containerId
  removeLaunchArtifacts config containerId generation
removeTaskStateOrLaunchArtifacts (ResumeLaunch _ _) config containerId generation =
  removeLaunchArtifacts config containerId generation

createWorkspaceDirectory :: FilePath -> IO ()
createWorkspaceDirectory path = do
  let parent = takeDirectory path
      components = filter (/= "/") (splitDirectories parent)
  bracket
    (openFd "/" ReadOnly defaultFileFlags { directory = True, nofollow = True })
    closeFd
    (\root -> walk root components)
  where
    name = takeFileName path

    walk (Fd fd) [] =
      withCString name (\cname -> throwErrnoIfMinus1_ "mkdirat" (c_mkdirat fd cname 0o700))
    walk fd (component : rest) =
      bracket
        (openFdAt (Just fd) component ReadOnly defaultFileFlags { directory = True, nofollow = True })
        closeFd
        (\next -> walk next rest)

prepareWorkspace :: NspawnConfig -> Integer -> FilePath -> IO ()
prepareWorkspace config uidShift path = do
  uid <- getEffectiveUserID
  when (uid == 0) (requireRootOwnedParent path)
  created <- try (createWorkspaceDirectory path) :: IO (Either IOException ())
  case created of
    Left err
      | isAlreadyExistsError err -> throwIO WorkspaceExists
      | otherwise -> throwIO WorkspaceCreateFailed
    Right () -> pure ()
  owned <- try (applyOwnership config uid uidShift path) :: IO (Either IOException ())
  case owned of
    Left _ -> do
      _ <- try (removeDirectory path) :: IO (Either IOException ())
      throwIO WorkspaceOwnershipFailed
    Right () -> pure ()

applyOwnership :: NspawnConfig -> CUid -> Integer -> FilePath -> IO ()
applyOwnership config uid uidShift path =
  case hookSetOwner (nspawnHooks config) of
    Just setOwner -> setOwner path
    Nothing | uid == 0 -> setOwnerAndGroup path (hostTaskId uidShift) (hostTaskGid uidShift)
    Nothing -> pure ()

prepareSessionRoot :: NspawnConfig -> IO FilePath
prepareSessionRoot config = do
  uid <- getEffectiveUserID
  let path = sessionRootPath config
  status <- try (getSymbolicLinkStatus path) :: IO (Either IOException FileStatus)
  case status of
    Right value
      | isDirectory value -> do
          when (uid == 0 && fileOwner value /= 0) (throwIO WorkspaceOwnershipFailed)
          modeSet <- try (setFileMode path 0o700) :: IO (Either IOException ())
          either (const (throwIO WorkspaceOwnershipFailed)) pure modeSet
      | otherwise -> throwIO WorkspaceCreateFailed
    Left err
      | isDoesNotExistError err -> do
          created <- try (createDirectory path) :: IO (Either IOException ())
          case created of
            Left createErr
              | isAlreadyExistsError createErr -> void (prepareSessionRoot config)
              | otherwise -> throwIO WorkspaceCreateFailed
            Right () -> do
              modeSet <- try (setFileMode path 0o700) :: IO (Either IOException ())
              case modeSet of
                Left _ -> removeDirectory path >> throwIO WorkspaceOwnershipFailed
                Right () -> pure ()
              when (uid == 0) $ do
                owned <- try (setOwnerAndGroup path 0 0) :: IO (Either IOException ())
                either (const (removeDirectory path >> throwIO WorkspaceOwnershipFailed)) pure owned
      | otherwise -> throwIO WorkspaceCreateFailed
  pure path

prepareSessionDirectory :: NspawnConfig -> Integer -> String -> IO ()
prepareSessionDirectory config uidShift containerId = do
  uid <- getEffectiveUserID
  root <- prepareSessionRoot config
  let path = root </> containerId
  created <- try (createDirectory path) :: IO (Either IOException ())
  case created of
    Left err
      | isAlreadyExistsError err -> throwIO WorkspaceCreateFailed
      | otherwise -> throwIO WorkspaceCreateFailed
    Right () -> do
      configured <- try (do
        setFileMode path 0o700
        applyOwnership config uid uidShift path) :: IO (Either IOException ())
      case configured of
        Left _ -> do
          _ <- try (removeDirectoryRecursive path) :: IO (Either IOException ())
          throwIO WorkspaceOwnershipFailed
        Right () -> pure ()

removeSessionDirectory :: NspawnConfig -> String -> IO ()
removeSessionDirectory config containerId = do
  uid <- getEffectiveUserID
  let root = sessionRootPath config
      path = root </> containerId
  rootStatus <- try (getSymbolicLinkStatus root) :: IO (Either IOException FileStatus)
  case rootStatus of
    Left err | isDoesNotExistError err -> pure ()
    Left _ -> ioError (userError "cannot inspect session root")
    Right value
      | not (isDirectory value) || isSymbolicLink value -> ioError (userError "session root is not a directory")
      | uid == 0 && fileOwner value /= 0 -> ioError (userError "session root is not root-owned")
      | fileMode value .&. 0o022 /= 0 -> ioError (userError "session root is writable by others")
      | otherwise -> removeLeaf path
  where
    removeLeaf path = do
      status <- try (getSymbolicLinkStatus path) :: IO (Either IOException FileStatus)
      case status of
        Left err | isDoesNotExistError err -> pure ()
        Left _ -> ioError (userError "cannot inspect session directory")
        Right value
          | isDirectory value && not (isSymbolicLink value) -> removeDirectoryRecursive path
          | otherwise -> removeFile path

removeTaskState :: NspawnConfig -> String -> IO ()
removeTaskState config containerId
  | reservedContainerId containerId = ioError (userError "reserved task id")
  | otherwise = do
      workspace <- workspaceDirectory config containerId
      workspaceResult <- try (removeWorkspace config workspace) :: IO (Either IOException ())
      sessionResult <- try (removeSessionDirectory config containerId) :: IO (Either IOException ())
      attachmentResult <- try (removeDirectoryRecursive (attachmentTaskDirectory config containerId)) :: IO (Either IOException ())
      case (workspaceResult, sessionResult, attachmentResult) of
        (Left err, _, _) | not (isDoesNotExistError err) -> throwIO err
        (_, Left err, _) | not (isDoesNotExistError err) -> throwIO err
        (_, _, Left err) | not (isDoesNotExistError err) -> throwIO err
        _ -> pure ()

removeWorkspace :: NspawnConfig -> FilePath -> IO ()
removeWorkspace config path = maybe (removeDirectoryRecursive path) ($ path) (hookRemoveWorkspace (nspawnHooks config))

requireRootOwnedParent :: FilePath -> IO ()
requireRootOwnedParent path = do
  result <- try (checkParent path) :: IO (Either IOException ())
  either (const (throwIO WorkspaceOwnershipFailed)) pure result
  where
    checkParent target = do
      when (not (isAbsolute target)) (ioError (userError "workspace path is relative"))
      let parent = takeDirectory target
      resolvedParent <- canonicalizePath parent
      when (resolvedParent /= parent) (ioError (userError "workspace parent is a symlink"))
      forM_ (scanl1 (</>) (splitDirectories parent)) $ \directory -> do
        status <- getSymbolicLinkStatus directory
        when
          ( isSymbolicLink status
              || not (isDirectory status)
              || fileOwner status /= 0
              || fileMode status .&. 0o022 /= 0
          )
          (ioError (userError "workspace parent is not root-owned"))

workspaceDirectory :: NspawnConfig -> String -> IO FilePath
workspaceDirectory config containerId = pure (nspawnWorkspaceRoot config </> containerId)

sessionRootPath :: NspawnConfig -> FilePath
sessionRootPath config = nspawnWorkspaceRoot config </> "sessions"

sessionDirectory :: NspawnConfig -> String -> FilePath
sessionDirectory config containerId = sessionRootPath config </> containerId

containerTaskUid :: Integer
containerTaskUid = 1000

uidRangeSize :: Integer
uidRangeSize = 65536

uidShiftBase :: Integer
uidShiftBase = 524288

maxUidShift :: Integer
maxUidShift = 1878982656

nspawnTasksMax :: Word64
nspawnTasksMax = 512

nspawnRuntimeMaxSeconds :: Int
nspawnRuntimeMaxSeconds = 86400 + 60

nspawnDroppedCapabilities :: String
nspawnDroppedCapabilities = intercalate ","
  [ "CAP_AUDIT_CONTROL"
  , "CAP_AUDIT_WRITE"
  , "CAP_FSETID"
  , "CAP_IPC_OWNER"
  , "CAP_LEASE"
  , "CAP_LINUX_IMMUTABLE"
  , "CAP_NET_BIND_SERVICE"
  , "CAP_NET_BROADCAST"
  , "CAP_NET_RAW"
  , "CAP_SETFCAP"
  , "CAP_SYS_BOOT"
  , "CAP_SYS_NICE"
  , "CAP_SYS_PTRACE"
  , "CAP_SYS_RESOURCE"
  , "CAP_SYS_TTY_CONFIG"
  ]

validUidShift :: Integer -> Bool
validUidShift shift =
  shift >= uidShiftBase
    && shift `mod` uidRangeSize == 0
    && shift <= maxUidShift

uidShiftCount :: Integer
uidShiftCount = (maxUidShift - uidShiftBase) `div` uidRangeSize + 1

shiftForGeneration :: Integer -> Maybe Integer
shiftForGeneration generation
  | generation < 1 = Nothing
  | validUidShift shift = Just shift
  | otherwise = Nothing
  where
    shift = uidShiftBase + generation * uidRangeSize

hostTaskId :: Integer -> CUid
hostTaskId shift = fromInteger (shift + containerTaskUid)

hostTaskGid :: Integer -> CGid
hostTaskGid shift = fromInteger (shift + containerTaskUid)

withUidShiftLock :: NspawnConfig -> IO a -> IO a
withUidShiftLock config = Resume.withResumeTaskLock (nspawnWorkspaceRoot config) "uid-shift"

usedUidShifts :: NspawnConfig -> IO (Set.Set Integer)
usedUidShifts config = do
  workspaceShifts <- shiftsIn (nspawnWorkspaceRoot config)
  sessionShifts <- shiftsIn (sessionRootPath config)
  pure (Set.union workspaceShifts sessionShifts)
  where
    shiftsIn root = do
      exists <- doesDirectoryExist root
      if not exists
        then pure Set.empty
        else do
          entriesResult <- try (listDirectory root) :: IO (Either IOException [FilePath])
          entries <- either (const (throwIO WorkspaceOwnershipFailed)) pure entriesResult
          shifts <- mapM (shiftAt root) entries
          pure (Set.fromList [shift | Just shift <- shifts])
    shiftAt root name = do
      statusResult <- try (getSymbolicLinkStatus (root </> name)) :: IO (Either IOException FileStatus)
      case statusResult of
        Left err
          | isDoesNotExistError err -> pure Nothing
          | otherwise -> throwIO WorkspaceOwnershipFailed
        Right status
          | not (isDirectory status) || isSymbolicLink status -> pure Nothing
          | otherwise ->
              let candidate = toInteger (fileOwner status) - containerTaskUid
               in pure (if validUidShift candidate then Just candidate else Nothing)

allocateUidShift :: NspawnConfig -> Integer -> IO Integer
allocateUidShift config generation = do
  used <- usedUidShifts config
  let start = fromInteger (generation `mod` uidShiftCount)
      indices = [start .. uidShiftCount - 1] ++ [0 .. start - 1]
      shifts = map (\index -> uidShiftBase + index * uidRangeSize) indices
  case filter (\shift -> not (Set.member shift used)) shifts of
    shift : _ -> pure shift
    [] -> throwIO WorkspaceOwnershipFailed

migrateOwnership :: FilePath -> CUid -> CGid -> IO ()
migrateOwnership = migrateOwnershipWith Nothing

migrateOwnershipWith :: Maybe (String -> IO ()) -> FilePath -> CUid -> CGid -> IO ()
migrateOwnershipWith hook path uid gid = do
  opened <- try (openFd path ReadOnly readOnlyDirectoryFlags) :: IO (Either IOException Fd)
  case opened of
    Left _ -> throwIO WorkspaceOwnershipFailed
    Right fd -> do
      result <- (try (runChown fd) :: IO (Either IOException ())) `finally` closeFd fd
      either (const (throwIO WorkspaceOwnershipFailed)) pure result
  where
    readOnlyDirectoryFlags = defaultFileFlags { directory = True, nofollow = True }
    runChown fd =
      case hook of
        Nothing ->
          throwErrnoIfMinus1_
            "chown tree"
            (c_chown_tree_fd (fromIntegral fd) (fromIntegral uid) (fromIntegral gid))
        Just hookAction -> do
          wrapped <-
            mkChownHook $ \cname ->
              (peekCString cname >>= hookAction) `catch` \(_ :: SomeException) -> pure ()
          let chown =
                throwErrnoIfMinus1_
                  "chown tree"
                  (c_chown_tree_fd_hook (fromIntegral fd) (fromIntegral uid) (fromIntegral gid) wrapped)
          chown `finally` freeHaskellFunPtr wrapped

migrateSessionOwnership :: NspawnConfig -> String -> Integer -> IO ()
migrateSessionOwnership config containerId shift = do
  let path = sessionDirectory config containerId
      expectedOwner = toInteger (hostTaskId shift)
  statusResult <- try (getSymbolicLinkStatus path) :: IO (Either IOException FileStatus)
  status <- either (const (throwIO WorkspaceOwnershipFailed)) pure statusResult
  if not (isDirectory status) || isSymbolicLink status
    then throwIO WorkspaceOwnershipFailed
    else do
      let owner = toInteger (fileOwner status)
      if owner == expectedOwner
        then pure ()
        else
          if owner == containerTaskUid
            then migrateOwnership path (hostTaskId shift) (hostTaskGid shift)
            else throwIO WorkspaceOwnershipFailed

resolveResumeUidShift :: NspawnConfig -> Integer -> String -> FilePath -> IO Integer
resolveResumeUidShift config generation containerId workspace = do
  uid <- getEffectiveUserID
  if uid /= 0
    then maybe (throwIO WorkspaceOwnershipFailed) pure (shiftForGeneration generation)
    else do
      statusResult <- try (getSymbolicLinkStatus workspace) :: IO (Either IOException FileStatus)
      status <- either (const (throwIO WorkspaceOwnershipFailed)) pure statusResult
      if not (isDirectory status) || isSymbolicLink status
        then throwIO WorkspaceOwnershipFailed
        else do
          let owner = toInteger (fileOwner status)
          if owner == containerTaskUid
            then do
              shift <- allocateUidShift config generation
              migrateOwnership workspace (hostTaskId shift) (hostTaskGid shift)
              migrateSessionOwnership config containerId shift
              pure shift
            else do
              let candidate = owner - containerTaskUid
              if validUidShift candidate
                then do
                  migrateSessionOwnership config containerId candidate
                  pure candidate
                else throwIO WorkspaceOwnershipFailed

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


removeLaunchArtifacts :: NspawnConfig -> String -> Integer -> IO ()
removeLaunchArtifacts config containerId generation = do
  let task = T.pack containerId
  State.removeLaunchRecord (State.statePath (nspawnWorkspaceRoot config) task)
  State.removeLaunchRecord (State.exitPath (nspawnWorkspaceRoot config) (task <> "-" <> T.pack (show generation)))
  State.removeAcceptedRecord (State.acceptedPath (nspawnWorkspaceRoot config) (task <> "-" <> T.pack (show generation)))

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
