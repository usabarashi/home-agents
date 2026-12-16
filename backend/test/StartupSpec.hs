{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.MVar (MVar, newEmptyMVar, newMVar, putMVar, takeMVar)
import Control.Concurrent.STM (TVar, newTVarIO)
import Control.Exception (IOException, bracket, finally, try)
import Control.Monad (forM_, void)
import Data.ByteString (isInfixOf)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isPrefixOf)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import HomeAgents.Container.Helper
import HomeAgents.Container.Resume (ClaimPhase (..))
import HomeAgents.Persistence
import HomeAgents.StateMachine (TaskEvent (..))
import HomeAgents.Store
import HomeAgents.Types
import Network.Socket
import qualified Network.Socket.ByteString as NSB
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile)
import System.Environment (getEnvironment)
import System.FilePath ((</>))
import System.Exit (ExitCode (..))
import System.IO (IOMode (WriteMode), withFile)
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.User (getEffectiveUserID)
import System.Process
import System.Timeout (timeout)
import Test.Hspec

main :: IO ()
main = hspec spec

spec :: Spec
spec = describe "server startup reconciliation" $ do
  it "rejects partial GitHub gateway configuration without legacy fallback" $
    withSystemTempDirectory "home-agents-startup-gateway-config" $ \directory -> do
      createDirectoryIfMissing True (directory </> "workspace")
      baseEnv <- getEnvironment
      let overrides =
            [ ("HOME_AGENTS_WORKSPACE", directory </> "workspace")
            , ("HOME_AGENTS_PORT", "18091")
            , ("HOME_AGENTS_HOST", "127.0.0.1")
            , ("HOME_AGENTS_GITHUB_GATEWAY_CA_FILE", "/tmp/ca.pem")
            ]
          environment = Just (filter (\(key, _) -> not ("HOME_AGENTS_" `isPrefixOf` key)) baseEnv <> overrides)
          process =
            (proc "home-agents-server" [])
              { env = environment
              , cwd = Just directory
              , std_in = NoStream
              , std_out = NoStream
              , std_err = NoStream
              }
      (exitCode, _, errorOutput) <- readCreateProcessWithExitCode process ""
      exitCode `shouldBe` ExitFailure 1
      errorOutput `shouldContain` "HOME_AGENTS_GITHUB_GATEWAY_URL"

  it "fails an unclaimed pending resume before serving HTTP" $
    withStartupServer (Right Nothing) $ \directory started entered release -> do
      withServerProcess directory $ \(port, handle, errorPath) -> do
        waitForFence entered
        early <- timeout 1000000 (try (healthStatus port)) :: IO (Maybe (Either IOException BS.ByteString))
        early `shouldSatisfy` maybe True notHealthy
        putMVar release ()
        waitForHealth handle errorPath port
        task <- reloadTask directory
        attemptState (currentAttempt task) `shouldBe` Failed
        attemptStep (currentAttempt task) `shouldBe` Nothing
        readIORef started `shouldReturn` 0
        resume <- timeout 5000000 (resumeRequest port)
        case resume of
          Nothing -> expectationFailure "resume request did not complete" >> fail "unreachable"
          Just response -> do
            response `shouldSatisfy` containsStatus "409"
            response `shouldSatisfy` BS.isInfixOf "resume_not_stopped"

  it "retains a claimed pending resume before serving HTTP" $
    withStartupServer (Right (Just Claimed)) $ \directory started entered release -> do
      withServerProcess directory $ \(port, handle, errorHandle) -> do
        waitForFence entered
        early <- timeout 1000000 (try (healthStatus port)) :: IO (Maybe (Either IOException BS.ByteString))
        early `shouldSatisfy` maybe True notHealthy
        putMVar release ()
        waitForHealth handle errorHandle port
        task <- reloadTask directory
        attemptState (currentAttempt task) `shouldBe` Queued
        attemptStep (currentAttempt task) `shouldBe` Just resumeLaunchStep
        readIORef started `shouldReturn` 0
        resume <- timeout 5000000 (resumeRequest port)
        case resume of
          Nothing -> expectationFailure "resume request did not complete" >> fail "unreachable"
          Just response -> response `shouldSatisfy` containsStatus "409"

withStartupServer :: Either String (Maybe ClaimPhase) -> (FilePath -> IORef Int -> MVar () -> MVar () -> IO a) -> IO a
withStartupServer fenceResult action =
  withSystemTempDirectory "home-agents-startup" $ \directory -> do
    let socketPath = directory </> "h"
        databasePath = directory </> "state.db"
        workspace = directory </> "workspace"
    createDirectoryIfMissing True workspace
    uid <- fromIntegral <$> getEffectiveUserID
    started <- newIORef (0 :: Int)
    gate <- newMVar ()
    entered <- newEmptyMVar
    release <- newEmptyMVar
    let actions =
          HelperActions
            { helperStart = \_ _ -> pure (Left "unexpected_start")
            , helperWait = \_ -> pure (Left "unexpected_wait")
            , helperStop = \_ -> pure (Left "unexpected_stop")
            , helperDestroy = \_ -> pure (Left "unexpected_destroy")
            , helperClaimResume = \_ _ _ -> pure (Left "unexpected_claim")
            , helperStartResume = \_ _ _ _ -> modifyIORef' started (+ 1) >> pure (Left "unexpected_resume_start")
            , helperResumeStatus = \_ -> pure (Right Nothing)
            , helperFenceResume = \_ _ -> putMVar entered () >> takeMVar release >> pure fenceResult
            , helperClaimGate = gate
            , helperClaimStatus = \_ _ -> pure (Right Nothing)
            }
        config =
          HelperConfig
            { helperSocketPath = socketPath
            , helperAllowedUid = uid
            , helperSocketOwner = Nothing
            , helperRequireProtectedDirectory = False
            , helperMaxConnections = 16
            , helperRequestTimeoutMicros = 30000000
            , helperListeningFd = Nothing
            , helperActions = actions
            }
    bracket (forkIO (serveContainerHelper config)) (\serverThread -> killThread serverThread >> removeIfExists socketPath) $ \_ -> do
      waitForFile socketPath
      bracket (either (error . show) pure =<< openPersistence databasePath) closePersistence $ \persistence -> do
        store <- newTVarIO emptyStore
        seedPendingResume persistence store
      action directory started entered release

seedPendingResume :: Persistence -> TVar Store -> IO ()
seedPendingResume persistence store = do
  let tid = rightOrFail (mkTaskId "startup-task")
      aid = rightOrFail (mkAttemptId "startup-attempt")
      next = rightOrFail (mkAttemptId "startup-next")
      client = rightOrFail (mkClientLabel "test")
      spec = TaskSpec "fix the tests" Nothing Nothing Nothing Nothing
      task = newTask tid aid client t0 spec
  inserted <- withMetadataPendingInsert persistence store $ \current -> (, tid) <$> insertTask task current
  inserted `shouldBe` Right ()
  forM_ [Dispatch, AgentReady, Complete] $ \event -> do
    applied <- withMetadata persistence store $ \current -> (, tid) <$> applyTaskEvent t1 tid event current
    applied `shouldBe` Right ()
  appended <- withMetadata persistence store $ \current -> (, tid) <$> resumeTaskExpectedPending t2 tid aid next current
  appended `shouldBe` Right ()

withServerProcess :: FilePath -> ((Int, ProcessHandle, FilePath) -> IO a) -> IO a
withServerProcess directory action = do
  baseEnv <- getEnvironment
  port <- freePort
  let errorPath = directory </> "server.stderr"
      overrides =
        [ ("HOME_AGENTS_WORKSPACE", directory </> "workspace")
        , ("HOME_AGENTS_PORT", show port)
        , ("HOME_AGENTS_HOST", "127.0.0.1")
        , ("HOME_AGENTS_HELPER_SOCKET", directory </> "h")
        , ("HOME_AGENTS_DATABASE", directory </> "state.db")
        , ("HOME_AGENTS_LOG_ROOT", directory </> "logs")
        ]
      environment = Just (filter (\(key, _) -> not ("HOME_AGENTS_" `isPrefixOf` key)) baseEnv <> overrides)
  withFile errorPath WriteMode $ \errorHandle -> do
    let process =
          (proc "home-agents-server" [])
            { env = environment
            , cwd = Just directory
            , std_in = NoStream
            , std_out = NoStream
            , std_err = UseHandle errorHandle
            }
        cleanup (_, _, _, handle) = do
          terminateProcess handle
          void (waitForProcess handle)
    bracket (createProcess process) cleanup $ \(_, _, _, handle) ->
      action (port, handle, errorPath)

reloadTask :: FilePath -> IO Task
reloadTask directory = do
  opened <- openPersistence (directory </> "state.db")
  persistence <- either (error . show) pure opened
  loaded <- loadPersistedStore persistence
  closePersistence persistence
  store <- either (error . show) pure loaded
  either (error . show) pure (getTask (rightOrFail (mkTaskId "startup-task")) store)

waitForHealth :: ProcessHandle -> FilePath -> Int -> IO ()
waitForHealth handle errorPath port = go (0 :: Int)
  where
    go attempts
      | attempts >= 100 = expectationFailure "server did not become healthy" >> fail "unreachable"
      | otherwise = do
          exited <- getProcessExitCode handle
          case exited of
            Just code -> do
              output <- readFile errorPath
              expectationFailure ("server exited before health: " <> show code <> "\n" <> output) >> fail "unreachable"
            Nothing -> do
              healthy <- timeout 1000000 (try (healthStatus port)) :: IO (Maybe (Either IOException BS.ByteString))
              case healthy of
                Just (Right response) | "200 OK" `isInfixOf` response -> pure ()
                _ -> threadDelay 100000 >> go (attempts + 1)

notHealthy :: Either IOException BS.ByteString -> Bool
notHealthy (Left _) = True
notHealthy (Right response) = not ("200 OK" `isInfixOf` response)

containsStatus :: BS.ByteString -> BS.ByteString -> Bool
containsStatus code response = (" " <> code <> " ") `isInfixOf` response

healthStatus :: Int -> IO BS.ByteString
healthStatus port =
  bracket (socket AF_INET Stream defaultProtocol) close $ \connection -> do
    connect connection (SockAddrInet (fromIntegral port) (tupleToHostAddress (127, 0, 0, 1)))
    NSB.sendAll connection ("GET /healthz HTTP/1.1\r\nHost: 127.0.0.1:" <> BS8.pack (show port) <> "\r\nConnection: close\r\n\r\n")
    statusLine connection BS.empty
  where
    statusLine connection accumulated =
      let (line, rest) = BS.breakSubstring "\r\n" accumulated
       in if not (BS.null rest)
            then if BS.length line > 4096 then ioError (userError "HTTP status line too large") else pure line
            else if BS.length accumulated > 4097 || (BS.length accumulated == 4097 && BS.last accumulated /= 13)
              then ioError (userError "HTTP status line too large")
              else do
                chunk <- NSB.recv connection 4096
                if BS.null chunk
                  then ioError (userError "incomplete HTTP status line")
                  else statusLine connection (accumulated <> chunk)

resumeRequest :: Int -> IO BS.ByteString
resumeRequest port =
  httpRequest
    port
    "POST /v1/tasks/startup-task/resume HTTP/1.1\r\n"
    "X-Home-Agents-Client: startup-test\r\nContent-Length: 0\r\nConnection: close\r\n\r\n"

httpRequest :: Int -> BS.ByteString -> BS.ByteString -> IO BS.ByteString
httpRequest port requestLine rest =
  bracket (socket AF_INET Stream defaultProtocol) close $ \connection -> do
    connect connection (SockAddrInet (fromIntegral port) (tupleToHostAddress (127, 0, 0, 1)))
    NSB.sendAll connection (requestLine <> "Host: 127.0.0.1:" <> BS8.pack (show port) <> "\r\n" <> rest)
    collect connection BS.empty
  where
    collect connection accumulated
      | BS.length accumulated > 65536 = ioError (userError "HTTP response too large")
      | otherwise = do
          chunk <- NSB.recv connection 4096
          if BS.null chunk
            then pure accumulated
            else collect connection (accumulated <> chunk)

freePort :: IO Int
freePort =
  bracket (socket AF_INET Stream defaultProtocol) close $ \connection -> do
    bind connection (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
    address <- getSocketName connection
    case address of
      SockAddrInet port _ -> pure (fromIntegral port)
      _ -> ioError (userError "unexpected socket address")

waitForFence :: MVar () -> IO ()
waitForFence entered = do
  ready <- timeout 5000000 (takeMVar entered)
  case ready of
    Just () -> pure ()
    Nothing -> expectationFailure "startup did not reach the helper fence" >> fail "unreachable"

waitForFile :: FilePath -> IO ()
waitForFile path = do
  ready <- timeout 5000000 wait
  case ready of
    Just () -> pure ()
    Nothing -> expectationFailure ("helper socket did not appear: " <> path) >> fail "unreachable"
  where
    wait = do
      exists <- doesFileExist path
      if exists then pure () else threadDelay 10000 >> wait

removeIfExists :: FilePath -> IO ()
removeIfExists path = do
  result <- try (removeFile path) :: IO (Either IOException ())
  either (const (pure ())) pure result

rightOrFail :: Show a => Either a b -> b
rightOrFail = either (error . show) id

t0 :: UTCTime
t0 = UTCTime (fromGregorian 2026 1 1) 0

t1 :: UTCTime
t1 = UTCTime (fromGregorian 2026 1 1) 1

t2 :: UTCTime
t2 = UTCTime (fromGregorian 2026 1 1) 2
