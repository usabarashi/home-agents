{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import Control.Concurrent.STM (TVar, newTVarIO, readTVarIO)
import Control.Monad (forM_, void, when)
import qualified Data.ByteString as BS
import Data.Maybe (isJust, isNothing)
import Data.String (fromString)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import HomeAgents.API (ApiConfig (..), AppEnv, GitHubAccess (..), apiApp, newAppEnvWithPersistence, shutdownApp, startGitHubLeaseLoop, startTaskPublicationLoop)
import HomeAgents.GitHub.Gateway (GitHubGatewayConfig (..), validateGitHubGatewayConfig)
import HomeAgents.Config (isLoopbackHost, parseModel, parsePort, parsePositiveIntBounded, parseWriteRepositories)
import HomeAgents.Repository (RepositoryPolicy (..))
import HomeAgents.Runner (RunnerConfig (..), defaultPiModel, defaultRunnerConfig, localSpawnWithSession, localStop, newRunnerWithPersistence, piArgumentsWithSession)
import HomeAgents.Container.Runner (nspawnClaimResume, nspawnFenceResume, nspawnResumeStatus, nspawnSpawn, nspawnStartResume, nspawnStop)
import HomeAgents.Persistence (PendingResumeDisposition (..), Persistence, loadPersistedStore, openPersistence, persistenceErrorText, reconcilePendingResumesWith, reconcileStartup, recoverJournal)
import HomeAgents.Store (Store, emptyStore, getTasks, loadTaskLogsInto, newLogWriter, resumeLaunchStep, storeErrorText)
import HomeAgents.Types (TaskState (Queued), attemptId, attemptIdText, attemptState, attemptStep, currentAttempt, stateToText, taskId, taskIdText)
import Network.Wai.Handler.Warp (defaultSettings, runSettings, setHost, setPort)
import System.Directory (doesDirectoryExist, makeAbsolute)
import System.Environment (lookupEnv)
import Text.Read (readMaybe)
import System.Exit (ExitCode (ExitSuccess), exitFailure)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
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
  sessionRoot <- makeAbsolute (logRoot </> "pi-sessions")
  model <- lookupModel
  maxConcurrency <- readPositiveIntBounded "HOME_AGENTS_MAX_CONCURRENCY" 2 64
  timeoutSeconds <- readPositiveIntBounded "HOME_AGENTS_TIMEOUT_SECONDS" 1800 86400
  helperSocket <- lookupEnv "HOME_AGENTS_HELPER_SOCKET"
  repositories <- either (ioError . userError) pure . parseWriteRepositories =<< lookupEnv "HOME_AGENTS_WRITE_REPOSITORIES"
  repositoryClone <- readRepositoryClone
  databasePath <- lookupEnv "HOME_AGENTS_DATABASE"
  githubBrokerSocket <- lookupEnv "HOME_AGENTS_GITHUB_REQUEST_SOCKET"
  githubAccess <- loadGitHubAccess githubBrokerSocket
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
  let (spawn, stop) = case helperSocket of
        Just socket -> (nspawnSpawn socket, nspawnStop socket)
        Nothing -> (localSpawnWithSession piPath sessionRoot (piArgumentsWithSession model sessionRoot), localStop)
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
  env <- newAppEnvWithPersistence persistence store runner workspace (ApiConfig port extraHosts (RepositoryPolicy (repositoryClone && isNothing helperSocket) False 120000000 "git" [] repositories) githubAccess)
  leaseSeconds <- readLeaseSeconds
  when (isBrokerAccess githubAccess && leaseSeconds > 0) $ void (startGitHubLeaseLoop env leaseSeconds)
  when (isBrokerAccess githubAccess) $ void (startTaskPublicationLoop env)
  installShutdown env
  runSettings (setHost (fromString host) (setPort port defaultSettings)) (apiApp env)

openDatabase :: FilePath -> IO Persistence
openDatabase path = do
  result <- openPersistence path
  either (ioError . userError . T.unpack . persistenceErrorText) pure result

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
    else hPutStrLn stderr "warning: HOME_AGENTS_HOST is non-loopback; Host allowlisting is not authentication."

readLeaseSeconds :: IO Int
readLeaseSeconds = do
  value <- lookupEnv "HOME_AGENTS_GITHUB_LEASE_SECONDS"
  case value of
    Nothing -> pure 60
    Just raw -> case readMaybe raw of
      Just seconds | seconds >= 10 && seconds <= 3600 -> pure seconds
      _ -> ioError (userError "HOME_AGENTS_GITHUB_LEASE_SECONDS must be between 10 and 3600")

isBrokerAccess :: GitHubAccess -> Bool
isBrokerAccess access = case access of
  GitHubAccessBroker _ -> True
  _ -> False

loadGitHubAccess :: Maybe String -> IO GitHubAccess
loadGitHubAccess brokerSocketValue = do
  brokerSocket <- nonEmptyValue "HOME_AGENTS_GITHUB_REQUEST_SOCKET" brokerSocketValue
  gatewayUrl <- nonEmptyEnv "HOME_AGENTS_GITHUB_GATEWAY_URL"
  gatewaySettings <- mapM nonEmptyEnv gatewaySettingNames
  let gatewayAny = any isJust gatewaySettings
  case (brokerSocket, gatewayUrl) of
    (Just _, _) | gatewayAny -> ioError (userError "HOME_AGENTS_GITHUB_REQUEST_SOCKET and GitHub gateway settings are mutually exclusive")
    (Just _, Just _) -> ioError (userError "HOME_AGENTS_GITHUB_REQUEST_SOCKET and GitHub gateway settings are mutually exclusive")
    (Just socketPath, Nothing) -> pure (GitHubAccessBroker socketPath)
    (Nothing, Nothing) ->
      if gatewayAny
        then ioError (userError "HOME_AGENTS_GITHUB_GATEWAY_URL is required when gateway client settings are configured")
        else pure GitHubAccessDisabled
    (Nothing, Just url) -> do
      caFile <- requireEnv "HOME_AGENTS_GITHUB_GATEWAY_CA_FILE"
      certificateFile <- requireEnv "HOME_AGENTS_GITHUB_GATEWAY_CLIENT_CERT_FILE"
      keyFile <- requireEnv "HOME_AGENTS_GITHUB_GATEWAY_CLIENT_KEY_FILE"
      curlPath <- maybe "curl" id <$> nonEmptyEnv "HOME_AGENTS_GITHUB_GATEWAY_CURL"
      gitPath <- maybe "git" id <$> nonEmptyEnv "HOME_AGENTS_GITHUB_GATEWAY_GIT"
      let gatewayConfig =
            GitHubGatewayConfig
              { gatewayBaseUrl = T.pack url
              , gatewayCaFile = caFile
              , gatewayClientCertificateFile = certificateFile
              , gatewayClientKeyFile = keyFile
              , gatewayCurlPath = curlPath
              , gatewayGitPath = gitPath
              }
      either (ioError . userError . T.unpack) pure (validateGitHubGatewayConfig gatewayConfig)
      pure (GitHubAccessGateway gatewayConfig)

gatewaySettingNames :: [String]
gatewaySettingNames =
  [ "HOME_AGENTS_GITHUB_GATEWAY_URL"
  , "HOME_AGENTS_GITHUB_GATEWAY_CA_FILE"
  , "HOME_AGENTS_GITHUB_GATEWAY_CLIENT_CERT_FILE"
  , "HOME_AGENTS_GITHUB_GATEWAY_CLIENT_KEY_FILE"
  , "HOME_AGENTS_GITHUB_GATEWAY_CURL"
  , "HOME_AGENTS_GITHUB_GATEWAY_GIT"
  ]

nonEmptyEnv :: String -> IO (Maybe String)
nonEmptyEnv name = lookupEnv name >>= nonEmptyValue name

nonEmptyValue :: String -> Maybe String -> IO (Maybe String)
nonEmptyValue _ Nothing = pure Nothing
nonEmptyValue _ (Just value)
  | null value = pure Nothing
  | otherwise = pure (Just value)

requireEnv :: String -> IO String
requireEnv name = do
  value <- nonEmptyEnv name
  maybe (ioError (userError (name <> " is required"))) pure value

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
