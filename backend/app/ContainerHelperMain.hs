{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Exception (IOException, catch)
import Control.Monad (unless, when)
import Data.Char (isDigit)
import Foreign.C.Types (CUInt)
import HomeAgents.Config (parsePositiveIntBounded)
import HomeAgents.Container.Helper
import HomeAgents.Container.Nspawn
import System.Environment (getArgs, getEnv, lookupEnv)
import System.Exit (exitFailure)
import qualified Data.Text as T
import HomeAgents.Container.State (ensureStateDirectory, exitPath, writeExitRecord)
import HomeAgents.Types (mkTaskId, taskIdText)
import System.Posix.Files (getFdStatus, isSocket)
import System.Posix.Process (getProcessID)
import System.Posix.Types (Fd (..))
import System.IO (hPutStrLn, stderr)
import Text.Read (readMaybe)

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["--record-exit", root, task, generation] -> recordExit root task generation
    _ -> runHelper

recordExit :: FilePath -> String -> String -> IO ()
recordExit root task generation = do
  rootPath <- either (\message -> die ("--record-exit root: " <> message)) pure (parsePath root)
  tid <- either (\_ -> die "--record-exit task: invalid task id") pure (mkTaskId (T.pack task))
  when (T.toLower (taskIdText tid) `elem` ["state", "sessions"]) $
    die "--record-exit task: invalid task id"
  gen <- case parseGeneration generation of
    Nothing -> die "--record-exit generation: must be a positive integer"
    Just value -> pure value
  result <- maybe "" id <$> lookupEnv "SERVICE_RESULT"
  code <- maybe "" id <$> lookupEnv "EXIT_CODE"
  status <- maybe "" id <$> lookupEnv "EXIT_STATUS"
  invocation <- maybe "" id <$> lookupEnv "INVOCATION_ID"
  ensureStateDirectory rootPath
  writeExitRecord (exitPath rootPath (taskIdText tid <> "-" <> T.pack (show gen))) result code status invocation

parseGeneration :: String -> Maybe Integer
parseGeneration raw
  | null raw || not (all isDigit raw) = Nothing
  | otherwise = case readMaybe raw of
      Just value | value >= 1 -> Just value
      _ -> Nothing

runHelper :: IO ()
runHelper = do
  socketPath <- readPathEnv "HOME_AGENTS_HELPER_SOCKET"
  allowedUid <- readIdEnv "HOME_AGENTS_HELPER_UID"
  allowedGid <- readIdEnv "HOME_AGENTS_HELPER_GID"
  when (allowedUid `elem` [0, 1000] || allowedGid `elem` [0, 1000]) $
    die "HOME_AGENTS_HELPER_UID and HOME_AGENTS_HELPER_GID must not be 0 or 1000"
  workspaceRoot <- readPathEnv "HOME_AGENTS_HELPER_WORKSPACE_ROOT"
  rootfs <- readPathEnv "HOME_AGENTS_HELPER_ROOTFS"
  piPath <- readPathEnv "HOME_AGENTS_HELPER_PI"
  model <- readModelEnv "HOME_AGENTS_HELPER_MODEL"
  piSettings <- readOptionalPathEnv "HOME_AGENTS_HELPER_PI_SETTINGS"
  agentsMd <- readOptionalPathEnv "HOME_AGENTS_HELPER_AGENTS_MD"
  store <- readPathEnv "HOME_AGENTS_HELPER_STORE"
  cpuCores <- readOptionalPositiveIntEnv "HOME_AGENTS_HELPER_CPU" 2 65536
  memoryMiB <- readOptionalPositiveIntEnv "HOME_AGENTS_HELPER_MEMORY_MIB" 4096 1048576
  timeoutSeconds <- readTimeoutEnv "HOME_AGENTS_HELPER_TIMEOUT_SECONDS"
  listeningFd <- readOptionalIdEnv "HOME_AGENTS_HELPER_LISTEN_FD"
  mapM_ validateActivation listeningFd
  actions <-
    nspawnActions
      NspawnConfig
        { nspawnExecutable = "systemd-nspawn"
        , nspawnRootfs = rootfs
        , nspawnWorkspaceRoot = workspaceRoot
        , nspawnPiPath = piPath
        , nspawnModel = model
        , nspawnStore = store
        , nspawnPiSettings = piSettings
        , nspawnAgentsMd = agentsMd
        , nspawnCpuCores = cpuCores
        , nspawnMemoryMiB = memoryMiB
        , nspawnHooks = defaultNspawnHooks { hookSystemd = True }
        }
  serveContainerHelper
    HelperConfig
      { helperSocketPath = socketPath
      , helperAllowedUid = allowedUid
      , helperSocketOwner = Just (0, fromIntegral allowedGid)
      , helperRequireProtectedDirectory = True
      , helperMaxConnections = 16
      , helperRequestTimeoutMicros = timeoutSeconds * 1000000
      , helperListeningFd = listeningFd
      , helperActions = actions
      }

readStringEnv :: String -> IO String
readStringEnv name =
  getEnv name `catch` \(err :: IOException) -> die (name <> ": " <> show err)

readModelEnv :: String -> IO String
readModelEnv name = do
  value <- readStringEnv name
  either (\message -> die (name <> ": " <> message)) pure (parseHelperModel value)

readPathEnv :: String -> IO String
readPathEnv name = do
  value <- readStringEnv name
  either (\message -> die (name <> ": " <> message)) pure (parsePath value)

readIdEnv :: String -> IO CUInt
readIdEnv name = do
  raw <- readStringEnv name
  either (\message -> die (name <> ": " <> message)) pure (parseId raw)

validateActivation :: Int -> IO ()
validateActivation fd = do
  when (fd /= 3) (die "HOME_AGENTS_HELPER_LISTEN_FD must be 3")
  listenFds <- lookupEnv "LISTEN_FDS"
  listenPid <- lookupEnv "LISTEN_PID"
  currentPid <- getProcessID
  case (listenFds, listenPid) of
    (Just "1", Just pid) | pid == show currentPid -> pure ()
    (Nothing, _) -> die "LISTEN_FDS is missing"
    (_, Nothing) -> die "LISTEN_PID is missing"
    _ -> die "invalid systemd socket activation environment"
  status <- getFdStatus (Fd (fromIntegral fd)) `catch` \(err :: IOException) -> die ("HOME_AGENTS_HELPER_LISTEN_FD: " <> show err)
  unless (isSocket status) (die "HOME_AGENTS_HELPER_LISTEN_FD is not a socket")

readOptionalIdEnv :: String -> IO (Maybe Int)
readOptionalIdEnv name = do
  raw <- lookupEnv name
  case raw of
    Nothing -> pure Nothing
    Just value -> either (\message -> die (name <> ": " <> message)) (pure . Just . fromIntegral) (parseId value)

readOptionalPathEnv :: String -> IO (Maybe FilePath)
readOptionalPathEnv name = do
  raw <- lookupEnv name
  case raw of
    Nothing -> pure Nothing
    Just value -> either (\message -> die (name <> ": " <> message)) (pure . Just) (parsePath value)

readOptionalPositiveIntEnv :: String -> Int -> Int -> IO Int
readOptionalPositiveIntEnv name fallback limit = do
  raw <- lookupEnv name
  case raw of
    Nothing -> pure fallback
    Just value ->
      either (\message -> die (name <> ": " <> message)) pure (parsePositiveIntBounded name limit value)

readTimeoutEnv :: String -> IO Int
readTimeoutEnv name = do
  raw <- lookupEnv name
  case raw of
    Nothing -> pure 30
    Just value -> either (\message -> die (name <> ": " <> message)) pure (parseTimeout value)

die :: String -> IO a
die message = hPutStrLn stderr message >> exitFailure
