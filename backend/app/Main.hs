{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import Control.Concurrent.STM (TVar, atomically, newTVarIO, readTVar, readTVarIO, writeTVar)
import Control.Monad (forM_, void, when)
import qualified Data.ByteString as BS
import Data.Maybe (isNothing)
import Data.String (fromString)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import HomeAgents.API (ApiConfig (..), AppEnv (..), GitHubAccess (..), apiApp, newAppEnvWithPersistenceAndAttachmentStore, shutdownApp)
import HomeAgents.Attachment (AttachmentConfig (..), defaultAttachmentQuotaBytes, defaultAttachmentTaskQuotaBytes, defaultAttachmentQuotaEntries, newAttachmentStore, reconcileAttachmentRoot, refreshAttachmentUsage, verifyTaskAttachments)
import HomeAgents.Config (isLoopbackHost, parseModel, parsePort, parsePositiveIntBounded, parseWriteRepositories)
import HomeAgents.Repository (RepositoryPolicy (..))
import HomeAgents.Runner (RunnerConfig (..), defaultPiModel, defaultRunnerConfig, localSpawnWithSessionAndAttachments, localStop, newRunnerWithPersistence, piArgumentsWithSession)
import HomeAgents.Container.Runner (nspawnClaimResume, nspawnFenceResume, nspawnResumeStatus, nspawnSpawn, nspawnStartResume, nspawnStop)
import HomeAgents.Persistence (PendingResumeDisposition (..), Persistence, acquirePersistenceLock, closePersistence, loadPersistedStore, openPersistence, persistenceErrorText, reconcilePendingResumesWith, reconcileStartup, recoverJournal, withMetadata)
import HomeAgents.Store (Store, applyTaskEventForAttempt, emptyStore, getTasks, resumeLaunchStep, storeErrorText)
import HomeAgents.Store.Log (loadTaskLogsInto, newLogWriter)
import HomeAgents.StateMachine (TaskEvent (Fail))
import HomeAgents.Types (FailureReason (StartupError), TaskState (Queued), attemptId, attemptIdText, attemptState, attemptStep, currentAttempt, stateToText, taskId, taskIdText)
import Network.Wai.Handler.Warp (defaultSettings, runSettings, setHost, setPort)
import System.Directory (doesDirectoryExist, makeAbsolute)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (ExitSuccess), exitFailure)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import Data.Time.Clock (getCurrentTime)
import System.Posix.Process (exitImmediately)
import System.Posix.Signals (Handler (Catch), installHandler, sigINT, sigTERM)

main :: IO ()
main = do
  workspace <- requireWorkspace
  portEnv <- lookupEnv "HOME_AGENTS_PORT"
  port <- either (ioError . userError) pure (maybe (Right 8080) parsePort portEnv)
  host <- maybe "127.0.0.1" id <$> lookupEnv "HOME_AGENTS_HOST"
  warnIfNonLoopback host
  extraHosts <- parseAllowedHosts <$> lookupEnv "HOME_AGENTS_ALLOWED_HOSTS"
  piPath <- maybe "pi" id <$> lookupEnv "HOME_AGENTS_PI_PATH"
  logRoot <- maybe "var/home-agents" id <$> lookupEnv "HOME_AGENTS_LOG_ROOT"
  attachmentRootEnv <- lookupEnv "HOME_AGENTS_ATTACHMENT_ROOT"
  attachmentRoot <- case attachmentRootEnv of
    Nothing -> makeAbsolute (logRoot </> "attachments")
    Just value | null value -> ioError (userError "HOME_AGENTS_ATTACHMENT_ROOT must not be empty")
    Just value -> makeAbsolute value
  attachmentsEnabled <- readBoolEnv "HOME_AGENTS_ATTACHMENTS_ENABLED" False
  attachmentImageModels <- maybe [] parseCommaList <$> lookupEnv "HOME_AGENTS_ATTACHMENT_IMAGE_MODELS"
  sessionRoot <- makeAbsolute (logRoot </> "pi-sessions")
  model <- lookupModel
  maxConcurrency <- readPositiveIntBounded "HOME_AGENTS_MAX_CONCURRENCY" 2 64
  timeoutSeconds <- readPositiveIntBounded "HOME_AGENTS_TIMEOUT_SECONDS" 1800 86400
  helperSocket <- lookupEnv "HOME_AGENTS_HELPER_SOCKET"
  repositories <- either (ioError . userError) pure . parseWriteRepositories =<< lookupEnv "HOME_AGENTS_WRITE_REPOSITORIES"
  repositoryClone <- readRepositoryClone
  databasePath <- lookupEnv "HOME_AGENTS_DATABASE"
  persistence <- traverse openDatabase databasePath
  store <- case persistence of
    Nothing -> newTVarIO emptyStore
    Just handle -> do
      either (ioError . userError . T.unpack . persistenceErrorText) pure =<< recoverJournal handle
      loaded <- either (ioError . userError . T.unpack . persistenceErrorText) pure =<< loadPersistedStore handle
      store <- newTVarIO loaded
      reconciled <- reconcileStartup handle store
      case reconciled of
        Left (tid, err) -> do
          hPutStrLn stderr ("cannot reconcile interrupted attempt for task " <> T.unpack (taskIdText tid) <> ": " <> T.unpack (storeErrorText err))
          exitFailure
        Right taskIds ->
          forM_ taskIds $ \tid ->
            hPutStrLn stderr ("warning: marked task " <> T.unpack (taskIdText tid) <> " as interrupted after restart")
      pending <- reconcilePendingResumesWith handle store (nspawnFenceResume <$> helperSocket)
      case pending of
        Left (tid, err) -> do
          hPutStrLn stderr ("cannot reconcile pending resume for task " <> T.unpack (taskIdText tid) <> ": " <> T.unpack (storeErrorText err))
          exitFailure
        Right outcomes ->
          forM_ outcomes $ \(tid, disposition) ->
            case disposition of
              PendingResumeFailed ->
                hPutStrLn stderr ("warning: failed fenced pending resume task " <> T.unpack (taskIdText tid) <> " after restart")
              PendingResumeSuperseded ->
                hPutStrLn stderr ("warning: skipped superseded pending resume task " <> T.unpack (taskIdText tid))
              PendingResumeClaimed ->
                hPutStrLn stderr ("warning: retained claimed pending resume task " <> T.unpack (taskIdText tid) <> " for manual reconciliation")
              PendingResumeStarted ->
                hPutStrLn stderr ("warning: retained started pending resume task " <> T.unpack (taskIdText tid) <> " for manual reconciliation")
              PendingResumeUnconfirmed code ->
                hPutStrLn stderr ("warning: cannot confirm pending resume task " <> T.unpack (taskIdText tid) <> " (" <> code <> "); retaining it")
      tasks <- getTasks <$> readTVarIO store
      forM_ tasks $ \task -> do
        let attempt = currentAttempt task
        when (attemptState attempt == Queued && attemptStep attempt /= Just resumeLaunchStep) $
          hPutStrLn stderr ("warning: queued task " <> T.unpack (taskIdText (taskId task)) <> " attempt " <> T.unpack (attemptIdText (attemptId attempt)) <> " is " <> T.unpack (stateToText (attemptState attempt)) <> "; it will not be dispatched after restart, cancel it")
      pure store
  forM_ persistence $ \_ -> loadStoredLogs logRoot store
  let attachmentConfig = AttachmentConfig attachmentsEnabled attachmentRoot defaultAttachmentQuotaBytes defaultAttachmentTaskQuotaBytes defaultAttachmentQuotaEntries attachmentImageModels (T.pack model)
  tasksForAttachments <- getTasks <$> readTVarIO store
  attachmentStore <- newAttachmentStore attachmentConfig
  reconcileAttachmentRoot attachmentConfig tasksForAttachments 3600
  refreshAttachmentUsage attachmentStore
  nowForAttachments <- getCurrentTime
  forM_ tasksForAttachments $ \task -> do
    let attempt = currentAttempt task
    when (attemptState attempt == Queued) $ do
      verified <- verifyTaskAttachments attachmentStore task
      case verified of
        Left message -> do
          let transition current = (, taskId task) <$> applyTaskEventForAttempt nowForAttachments (taskId task) (attemptId attempt) (Fail StartupError) current
          result <- case persistence of
            Nothing -> atomically $ do
              current <- readTVar store
              case transition current of
                Left err -> pure (Left err)
                Right (updated, _) -> writeTVar store updated >> pure (Right ())
            Just handle -> withMetadata handle store transition
          hPutStrLn stderr ("warning: failing queued task " <> T.unpack (taskIdText (taskId task)) <> ": " <> T.unpack message)
          case result of
            Left err -> hPutStrLn stderr ("cannot fail task " <> T.unpack (taskIdText (taskId task)) <> ": " <> T.unpack (storeErrorText err))
            Right () -> pure ()
        Right () -> pure ()
  let (spawn, stop) = case helperSocket of
        Just socket -> (nspawnSpawn socket, nspawnStop socket)
        Nothing -> (localSpawnWithSessionAndAttachments piPath sessionRoot (Just attachmentRoot) (piArgumentsWithSession model sessionRoot), localStop)
      localRunner = isNothing helperSocket
      runnerConfig =
        (defaultRunnerConfig piPath workspace)
          { runnerSpawn = spawn
          , runnerStop = stop
          , runnerMaxConcurrency = maxConcurrency
          , runnerDefaultTimeoutSeconds = timeoutSeconds
          , runnerLogRoot = logRoot
          , runnerSessionRoot = if localRunner then Just sessionRoot else Nothing
          , runnerResumeSupported = True
          , runnerResumeStatus = nspawnResumeStatus <$> helperSocket
          , runnerResumeClaim = nspawnClaimResume <$> helperSocket
          , runnerResumeStart = nspawnStartResume <$> helperSocket
          }
  runner <- newRunnerWithPersistence persistence runnerConfig store
  env <- newAppEnvWithPersistenceAndAttachmentStore persistence store runner workspace (ApiConfig port host extraHosts (RepositoryPolicy (repositoryClone && isNothing helperSocket) False 120000000 "git" [] repositories) GitHubAccessDisabled) attachmentStore
  installShutdown env
  runSettings (setHost (fromString host) (setPort port defaultSettings)) (apiApp env)

openDatabase :: FilePath -> IO Persistence
openDatabase path = do
  result <- openPersistence path
  persistence <- either (ioError . userError . T.unpack . persistenceErrorText) pure result
  locked <- acquirePersistenceLock persistence
  case locked of
    Left err -> closePersistence persistence >> ioError (userError (T.unpack (persistenceErrorText err)))
    Right () -> pure persistence

loadStoredLogs :: FilePath -> TVar Store -> IO ()
loadStoredLogs logRoot store = do
  tasks <- getTasks <$> readTVarIO store
  writer <- newLogWriter
  forM_ tasks $ \task -> do
    result <- loadTaskLogsInto writer logRoot (taskId task) store
    case result of
      Left err -> hPutStrLn stderr ("warning: cannot load logs for " <> T.unpack (taskIdText (taskId task)) <> ": " <> T.unpack (storeErrorText err))
      Right () -> pure ()

requireWorkspace :: IO FilePath
requireWorkspace = do
  value <- lookupEnv "HOME_AGENTS_WORKSPACE"
  case value of
    Just workspace | not (null workspace) -> do
      exists <- doesDirectoryExist workspace
      if exists
        then pure workspace
        else ioError (userError ("HOME_AGENTS_WORKSPACE is not a directory: " <> workspace))
    _ -> ioError (userError "HOME_AGENTS_WORKSPACE is required")

installShutdown :: AppEnv -> IO ()
installShutdown env = do
  let shutdown = shutdownApp env >> exitImmediately ExitSuccess
  void $ installHandler sigTERM (Catch shutdown) Nothing
  void $ installHandler sigINT (Catch shutdown) Nothing

warnIfNonLoopback :: String -> IO ()
warnIfNonLoopback host =
  if isLoopbackHost host
    then pure ()
    else hPutStrLn stderr "warning: HOME_AGENTS_HOST is non-loopback; the API does not authenticate requests. Host allowlisting is only DNS rebinding protection; any reachable client can submit tasks, execute code, read state, cancel tasks, and request publication/merge operations."

lookupModel :: IO String
lookupModel = do
  value <- lookupEnv "HOME_AGENTS_MODEL"
  either (ioError . userError) pure (parseModel defaultPiModel value)


readPositiveIntBounded :: String -> Int -> Int -> IO Int
readPositiveIntBounded name fallback limit = do
  value <- lookupEnv name
  case value of
    Nothing -> pure fallback
    Just raw -> either (ioError . userError) pure (parsePositiveIntBounded name limit raw)

parseAllowedHosts :: Maybe String -> [BS.ByteString]
parseAllowedHosts Nothing = []
parseAllowedHosts (Just value) =
  filter (not . BS.null) (map (TE.encodeUtf8 . T.strip) (T.splitOn "," (T.pack value)))

readRepositoryClone :: IO Bool
readRepositoryClone = do
  value <- lookupEnv "HOME_AGENTS_REPOSITORY_CLONE"
  case value of
    Nothing -> pure False
    Just "1" -> pure True
    Just "0" -> pure False
    Just _ -> ioError (userError "HOME_AGENTS_REPOSITORY_CLONE must be 0 or 1")

readBoolEnv :: String -> Bool -> IO Bool
readBoolEnv name fallback = do
  value <- lookupEnv name
  case value of
    Nothing -> pure fallback
    Just raw -> case T.toLower (T.strip (T.pack raw)) of
      "1" -> pure True
      "true" -> pure True
      "yes" -> pure True
      "0" -> pure False
      "false" -> pure False
      "no" -> pure False
      _ -> ioError (userError (name <> " must be a boolean"))

parseCommaList :: String -> [T.Text]
parseCommaList raw =
  filter (not . T.null) (map T.strip (T.splitOn "," (T.pack raw)))
