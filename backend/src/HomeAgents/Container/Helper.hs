{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module HomeAgents.Container.Helper
  ( HelperActions (..)
  , HelperConfig (..)
  , handleContainerRequest
  , serveContainerHelper
  , parseId
  , parseTimeout
  , maxTimeoutSeconds
  , parsePath
  , parseHelperModel
  ) where

import Control.Concurrent (ThreadId, forkFinally, killThread, threadDelay)
import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newEmptyMVar, newMVar, putMVar, readMVar, withMVar)
import Control.Concurrent.QSem (newQSem, signalQSem, waitQSem)
import Control.Concurrent.STM (TMVar, TVar, atomically, modifyTVar', newEmptyTMVarIO, newTVarIO, putTMVar, readTVarIO, takeTMVar)
import Control.Exception (IOException, SomeAsyncException, SomeException, bracket, catch, finally, fromException, mask, onException, throwIO, try)
import Control.Monad (forever, void, when)
import Data.Aeson (eitherDecodeStrict', encode)
import Data.Bits ((.&.))
import Data.Char (isDigit)
import Data.Text (Text)
import Text.Read (readMaybe)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BL
import Data.Map.Strict (Map)
import qualified Data.Text as T
import qualified Data.Map.Strict as Map
import Foreign.C.Types (CUInt)
import HomeAgents.Container
import HomeAgents.Container.Resume (ClaimPhase (..))
import HomeAgents.Types (Attachment, AttemptId, TaskId, taskIdText)
import Network.Socket
import qualified Network.Socket.ByteString as NSB
import System.Directory (removeFile)
import System.FilePath (isAbsolute, splitDirectories, takeDirectory)
import System.IO.Error (isDoesNotExistError, isResourceVanishedError)
import System.Posix.Files (fileMode, fileOwner, getFileStatus, setFileCreationMask, setFileMode, setOwnerAndGroup)
import System.Posix.IO (LockRequest (WriteLock), OpenFileFlags (creat), OpenMode (ReadWrite), closeFd, defaultFileFlags, dupTo, openFd, setLock)
import System.Posix.Types (CGid, CUid, Fd (..))
import System.IO (SeekMode (AbsoluteSeek))
import System.Timeout (timeout)

data HelperActions = HelperActions
  { helperStart :: TaskId -> Text -> [Attachment] -> IO (Either String String)
  , helperWait :: String -> IO (Either String (Int, Maybe Int))
  , helperStop :: String -> IO (Either String ())
  , helperDestroy :: String -> IO (Either String ())
  , helperClaimResume :: TaskId -> AttemptId -> Integer -> IO (Either String ClaimPhase)
  , helperStartResume :: TaskId -> AttemptId -> Integer -> Text -> [Attachment] -> IO (Either String String)
  , helperResumeStatus :: TaskId -> IO (Either String (Maybe Integer))
  , helperFenceResume :: TaskId -> AttemptId -> IO (Either String (Maybe ClaimPhase))
  , helperClaimGate :: MVar ()
  , helperClaimStatus :: TaskId -> AttemptId -> IO (Either String (Maybe ClaimPhase))
  }

parseId :: String -> Either String CUInt
parseId raw
  | null raw || not (all isDigit raw) = Left "identifier must be an unsigned decimal integer"
  | otherwise =
      case readMaybe raw :: Maybe Integer of
        Just value
          | value >= 0 && value < toInteger (maxBound :: CUInt) -> Right (fromInteger value)
        _ -> Left "identifier is out of range"

parseTimeout :: String -> Either String Int
parseTimeout raw
  | null raw || not (all isDigit raw) = Left "timeout must be a decimal integer"
  | otherwise =
      case readMaybe raw :: Maybe Integer of
        Just value
          | value >= 1 && value <= toInteger maxTimeoutSeconds -> Right (fromInteger value)
        _ -> Left ("timeout must be between 1 and " <> show maxTimeoutSeconds <> " seconds")

parsePath :: String -> Either String FilePath
parsePath value
  | null value = Left "path must not be empty"
  | not (isAbsolute value) = Left "path must be absolute"
  | ".." `elem` splitDirectories value = Left "path must not contain .."
  | otherwise = Right value

parseHelperModel :: String -> Either String String
parseHelperModel value
  | null value = Left "model must not be empty"
  | otherwise = Right value

maxTimeoutSeconds :: Int
maxTimeoutSeconds = min 3600 (maxBound `div` 1000000)

data HelperConfig = HelperConfig
  { helperSocketPath :: FilePath
  , helperAllowedUid :: CUInt
  , helperSocketOwner :: Maybe (CUid, CGid)
  , helperRequireProtectedDirectory :: Bool
  , helperMaxConnections :: Int
  , helperRequestTimeoutMicros :: Int
  , helperListeningFd :: Maybe Int
  , helperActions :: HelperActions
  }

data ActionFailure
  = ActionRejected String
  | ActionThrew

data ContainerState
  = Starting
  | Running String
  | Stopping String
  | Stopped String
  | Resuming String
  | Unknown String
  | Destroying String
  deriving (Eq, Show)

safeAction :: forall a. IO (Either String a) -> IO (Either ActionFailure a)
safeAction action = do
  result <- try action :: IO (Either SomeException (Either String a))
  case result of
    Left err | Just (_ :: SomeAsyncException) <- fromException err -> throwIO err
    Left _ -> pure (Left ActionThrew)
    Right value -> pure (either (Left . ActionRejected) Right value)

handleContainerRequest :: MVar (Map TaskId ContainerState) -> HelperActions -> ContainerRequest -> IO ContainerResponse
handleContainerRequest containers actions request =
  case request of
    StartContainer tid prompt attachments -> mask $ \restore -> do
      reserved <- modifyMVar containers $ \current ->
        case Map.lookup tid current of
          Nothing -> pure (Map.insert tid Starting current, Right ())
          Just Starting -> pure (current, Left "not_ready")
          Just _ -> pure (current, Left "already_started")
      case reserved of
        Left code -> pure (ContainerFailed code)
        Right () -> do
          result <- restore (helperStart actions tid prompt attachments)
          case result of
            Left code
              | code `elem` ["workspace_exists", "workspace_create_failed", "workspace_ownership_failed", "invalid_workspace", "invalid_task_id", "not_ready", "task_id_retained", "resume_state_unreadable"] ->
                  finishStart tid (ContainerFailed code)
            Left _ -> finishStart tid (ContainerFailed "start_failed")
            Right containerId ->
              case validContainerId containerId of
                Left _ -> pure (ContainerFailed "start_failed")
                Right () -> do
                  published <- modifyMVar containers $ \latest ->
                    case Map.lookup tid latest of
                      Just Starting -> pure (Map.insert tid (Running containerId) latest, True)
                      _ -> pure (latest, False)
                  if published
                    then pure (ContainerStarted containerId)
                    else do
                      void (helperDestroy actions containerId)
                      pure (ContainerFailed "already_started")
    WaitContainer tid -> do
      current <- readState containers tid
      let waitFor containerId = do
            result <- safeAction (helperWait actions containerId)
            pure $ case result of
              Left (ActionRejected code)
                | code `elem` ["not_ready", "exit_status_unavailable"] -> ContainerFailed code
              Left _ -> ContainerFailed "wait_failed"
              Right (code, signal) -> case mapM_ validSignal signal of
                Left _ -> ContainerFailed "wait_failed"
                Right () -> ContainerExited code signal
      case current of
        Just state -> case state of
          Running containerId -> waitFor containerId
          Stopping containerId -> waitFor containerId
          Stopped containerId -> waitFor containerId
          Resuming _ -> pure (ContainerFailed "not_ready")
          Unknown containerId -> waitFor containerId
          _ -> pure (ContainerFailed "not_ready")
        Nothing -> pure (ContainerFailed "not_found")
    StopContainer tid -> do
      transition <- modifyMVar containers $ \current ->
        case Map.lookup tid current of
          Nothing -> pure (current, Left "not_found")
          Just (Running containerId) -> pure (Map.insert tid (Stopping containerId) current, Right (Running containerId, containerId))
          Just _ -> pure (current, Left "not_ready")
      case transition of
        Left code -> pure (ContainerFailed code)
        Right (previous, containerId) -> do
          result <- safeAction (helperStop actions containerId)
          case result of
            Left (ActionRejected "stop_state_failed") -> do
              setState containers tid (Stopping containerId) (Unknown containerId)
              pure (ContainerFailed "stop_state_failed")
            Left (ActionRejected _) -> do
              revertState containers tid (Stopping containerId) previous
              pure (ContainerFailed "stop_failed")
            Left ActionThrew -> pure (ContainerFailed "stop_failed")
            Right () -> do
              setState containers tid (Stopping containerId) (Stopped containerId)
              pure ContainerStopped
    ClaimResume tid aid expected ->
      withMVar (helperClaimGate actions) $ \_ -> do
        reserved <- modifyMVar containers $ \current ->
          case Map.lookup tid current of
            Just (Stopped containerId) -> pure (Map.insert tid (Resuming containerId) current, Right (containerId, Just (Stopped containerId)))
            Just state@(Resuming containerId) -> pure (current, Right (containerId, Just state))
            Just _ -> pure (current, Left "not_ready")
            Nothing ->
              let containerId = T.unpack (taskIdText tid)
               in pure (Map.insert tid (Resuming containerId) current, Right (containerId, Nothing))
        case reserved of
          Left code -> pure (ContainerFailed code)
          Right (containerId, previous) -> do
            result <- safeAction (helperClaimResume actions tid aid expected)
            case result of
              Right Claimed -> pure ContainerResumeClaimed
              Right Started -> pure ContainerResumeStarted
              Left (ActionRejected code) -> do
                modifyMVar_ containers $ \current ->
                  pure $ case Map.lookup tid current of
                    Just (Resuming currentContainer) | currentContainer == containerId ->
                      maybe (Map.delete tid current) (\state -> Map.insert tid state current) previous
                    _ -> current
                pure (ContainerFailed code)
              Left ActionThrew -> do
                status <- safeAction (helperClaimStatus actions tid aid)
                case status of
                  Right (Just Claimed) -> pure ContainerResumeClaimed
                  Right (Just Started) -> pure ContainerResumeStarted
                  Right Nothing -> do
                    modifyMVar_ containers $ \current ->
                      pure $ case Map.lookup tid current of
                        Just (Resuming currentContainer) | currentContainer == containerId ->
                          maybe (Map.delete tid current) (\state -> Map.insert tid state current) previous
                        _ -> current
                    pure (ContainerFailed "claim_failed")
                  Left _ -> pure (ContainerFailed "claim_failed")
    StartResume tid aid expected prompt attachments ->
      withMVar (helperClaimGate actions) $ \_ -> do
        current <- readState containers tid
        case current of
          Just (Resuming containerId) -> do
            result <- safeAction (helperStartResume actions tid aid expected prompt attachments)
            case result of
              Right startedId -> do
                published <- publishRunning containers tid (Resuming containerId) (Running startedId)
                pure (if published then ContainerResumeStarted else ContainerFailed "not_ready")
              Left (ActionRejected code)
                | code `elem` ["not_claimed", "already_started", "generation_mismatch", "resume_state_unreadable", "resume_deleted", "invalid_task_id", "not_ready", "attachment_storage_full", "attachment_copy_failed", "attachments_unavailable", "invalid_attachment"] ->
                    pure (ContainerFailed code)
                | otherwise -> do
                    setState containers tid (Resuming containerId) (Unknown containerId)
                    pure (ContainerFailed code)
              Left ActionThrew -> do
                setState containers tid (Resuming containerId) (Unknown containerId)
                pure (ContainerFailed "start_failed")
          _ -> pure (ContainerFailed "not_ready")
    ResumeStatus tid -> do
      result <- safeAction (helperResumeStatus actions tid)
      pure $ case result of
        Right generation -> ContainerResumeStatus generation
        Left (ActionRejected code) -> ContainerFailed code
        Left ActionThrew -> ContainerFailed "resume_status_failed"
    FenceResume tid aid -> do
      result <- safeAction (helperFenceResume actions tid aid)
      pure $ case result of
        Right Nothing -> ContainerFenced
        Right (Just Claimed) -> ContainerResumeClaimed
        Right (Just Started) -> ContainerResumeStarted
        Left (ActionRejected code) -> ContainerFailed code
        Left ActionThrew -> ContainerFailed "fence_failed"
    DestroyContainer tid -> do
      known <- Map.member tid <$> readMVar containers
      if not known
        then mask $ \restore -> do
          claimed <- modifyMVar containers $ \current ->
            pure $ case Map.lookup tid current of
              Nothing -> (Map.insert tid (Destroying "") current, True)
              Just _ -> (current, False)
          if not claimed
            then pure (ContainerFailed "not_ready")
            else do
              result <- restore (safeAction (helperDestroy actions (T.unpack (taskIdText tid)))) `finally` deleteState containers tid (Destroying "")
              pure $ case result of
                Right () -> ContainerDestroyed
                Left (ActionRejected "not_found") -> ContainerFailed "not_found"
                Left _ -> ContainerFailed "destroy_failed"
        else do
          transition <- modifyMVar containers $ \current ->
            case Map.lookup tid current of
              Nothing -> pure (current, Left "not_found")
              Just state@(Running containerId) -> pure (Map.insert tid (Destroying containerId) current, Right (state, containerId))
              Just state@(Stopped containerId) -> pure (Map.insert tid (Destroying containerId) current, Right (state, containerId))
              Just _ -> pure (current, Left "not_ready")
          case transition of
            Left code -> pure (ContainerFailed code)
            Right (previous, containerId) -> do
              result <- safeAction (helperDestroy actions containerId)
              case result of
                Left (ActionRejected _) -> do
                  revertState containers tid (Destroying containerId) previous
                  pure (ContainerFailed "destroy_failed")
                Left ActionThrew -> pure (ContainerFailed "destroy_failed")
                Right () -> do
                  deleteState containers tid (Destroying containerId)
                  pure ContainerDestroyed
  where
    finishStart tid response = do
      deleteState containers tid Starting
      pure response

readState :: MVar (Map TaskId ContainerState) -> TaskId -> IO (Maybe ContainerState)
readState containers tid = Map.lookup tid <$> readMVar containers

publishRunning :: MVar (Map TaskId ContainerState) -> TaskId -> ContainerState -> ContainerState -> IO Bool
publishRunning containers tid expected replacement =
  modifyMVar containers $ \current ->
    pure $ case Map.lookup tid current of
      Just state | state == expected -> (Map.insert tid replacement current, True)
      _ -> (current, False)

setState :: MVar (Map TaskId ContainerState) -> TaskId -> ContainerState -> ContainerState -> IO ()
setState containers tid expected replacement =
  void $ modifyMVar containers $ \current ->
    pure $ case Map.lookup tid current of
      Just state | state == expected -> (Map.insert tid replacement current, ())
      _ -> (current, ())

revertState :: MVar (Map TaskId ContainerState) -> TaskId -> ContainerState -> ContainerState -> IO ()
revertState containers tid expected replacement =
  setState containers tid expected replacement

deleteState :: MVar (Map TaskId ContainerState) -> TaskId -> ContainerState -> IO ()
deleteState containers tid expected =
  void $ modifyMVar containers $ \current ->
    pure $ case Map.lookup tid current of
      Just state | state == expected -> (Map.delete tid current, ())
      _ -> (current, ())

serveContainerHelper :: HelperConfig -> IO ()
serveContainerHelper config = do
  checkProtectedDirectory config
  case helperListeningFd config of
    Just fd ->
      bracket (socket AF_UNIX Stream defaultProtocol) close $ \listener -> do
        targetFd <- unsafeFdSocket listener
        let target = Fd targetFd
        when (target /= Fd (fromIntegral fd)) $ do
          _ <- dupTo (Fd (fromIntegral fd)) target
          closeFd (Fd (fromIntegral fd))
        setNonBlockIfNeeded targetFd
        setCloseOnExecIfNeeded targetFd
        serveLoop config listener
    Nothing ->
      withStartupLock (helperSocketPath config <> ".lock") $ do
        prepareSocketPath config
        bracket (socket AF_UNIX Stream defaultProtocol) close $ \listener ->
          bracket
            (bindSocket config listener)
            (const (removeSocket (helperSocketPath config)))
            (\() -> do
               protectSocketPath config
               listen listener (max 1 (helperMaxConnections config + 1))
               serveLoop config listener)

bindSocket :: HelperConfig -> Socket -> IO ()
bindSocket config listener =
  bracket
    (setFileCreationMask 0o077)
    (\previousMask -> void (setFileCreationMask previousMask))
    (\_ -> bind listener (SockAddrUnix (helperSocketPath config)))

withStartupLock :: FilePath -> IO () -> IO ()
withStartupLock path action =
  bracket
    (openFd path ReadWrite defaultFileFlags {creat = Just 0o600})
    closeFd
    (\fd -> do
       locked <- try (setLock fd (WriteLock, AbsoluteSeek, 0, 0))
       case locked of
         Left (_ :: IOException) -> ioError (userError "container helper is already running")
         Right () -> action)

serveLoop :: HelperConfig -> Socket -> IO ()
serveLoop config listener = do
  containers <- newMVar Map.empty
  slots <- newQSem (max 1 (helperMaxConnections config))
  workers <- newTVarIO Map.empty
  let loop = forever $ mask $ \restore -> do
        waitQSem slots
        accepted <- try (accept listener) `onException` signalQSem slots
        case accepted of
          Left err
            | isResourceVanishedError err -> signalQSem slots >> threadDelay 10000
            | otherwise -> signalQSem slots >> throwIO err
          Right (connection, _) -> do
            gate <- newEmptyTMVarIO
            done <- newEmptyTMVarIO
            threadIdRef <- newEmptyMVar
            threadId <-
              forkFinally
                (atomically (takeTMVar gate) >> restore (serveConnection config containers connection))
                (const $ do
                   workerId <- readMVar threadIdRef
                   (close connection `finally` signalQSem slots)
                     `finally` atomically (modifyTVar' workers (Map.delete workerId) >> putTMVar done ()))
                `onException` (close connection `finally` signalQSem slots)
            putMVar threadIdRef threadId
            atomically $ do
              modifyTVar' workers (Map.insert threadId done)
              putTMVar gate ()
  loop `finally` shutdownWorkers workers

shutdownWorkers :: TVar (Map ThreadId (TMVar ())) -> IO ()
shutdownWorkers workers = do
  current <- readTVarIO workers
  mapM_ killThread (Map.keys current)
  mapM_ (atomically . takeTMVar) (Map.elems current)

serveConnection :: HelperConfig -> MVar (Map TaskId ContainerState) -> Socket -> IO ()
serveConnection config containers connection = do
  peer <- getPeerCredential connection
  case peer of
    (_, Just uid, _) | uid == helperAllowedUid config -> do
      line <- timeout (helperRequestTimeoutMicros config) (readLine connection)
      case line of
        Nothing -> pure ()
        Just Nothing -> pure ()
        Just (Just bytes) -> do
          request <- case eitherDecodeStrict' bytes of
            Left _ -> pure Nothing
            Right value -> pure (either (const Nothing) Just (decodeContainerRequest value))
          response <- case request of
            Nothing -> pure (ContainerFailed "invalid_request")
            Just value -> do
              handled <- timeout (helperRequestTimeoutMicros config) (handleContainerRequest containers (helperActions config) value)
              case handled of
                Just responseValue -> pure responseValue
                Nothing -> do
                  case value of
                    StartContainer timedOutTask _ _ ->
                      modifyMVar_ containers $ \current ->
                        pure $ case Map.lookup timedOutTask current of
                          Just Starting -> Map.delete timedOutTask current
                          _ -> current
                    _ -> pure ()
                  pure (ContainerFailed "timeout")
          void $ timeout (helperRequestTimeoutMicros config) (NSB.sendAll connection (encodeResponseLine response))
    _ -> pure ()

readLine :: Socket -> IO (Maybe BS.ByteString)
readLine connection = go BS.empty
  where
    go accumulated = do
      chunk <- NSB.recv connection 4096
      if BS.null chunk
        then pure Nothing
        else
          let (line, rest) = BS.break (== 10) (accumulated <> chunk)
           in if BS.length line > 65536
                then pure Nothing
                else if BS.null rest then go line else pure (Just line)

encodeResponseLine :: ContainerResponse -> BS.ByteString
encodeResponseLine response =
  case encodeContainerResponse response of
    Left _ -> BS8.pack "{\"op\":\"failed\",\"message\":\"encode_failed\"}\n"
    Right value -> BL.toStrict (encode value) <> "\n"

prepareSocketPath :: HelperConfig -> IO ()
prepareSocketPath config = do
  checkProtectedDirectory config
  existing <- try (getFileStatus (helperSocketPath config))
  case existing of
    Left err
      | isDoesNotExistError err -> pure ()
      | otherwise -> ioError err
    Right status
      | fileMode status .&. 0o170000 /= 0o140000 -> ioError (userError "container helper socket path is not a socket")
      | otherwise -> probeSocket (helperSocketPath config)

probeSocket :: FilePath -> IO ()
probeSocket path = go (20 :: Int)
  where
    go 0 = ioError (userError "container helper socket is already in use")
    go remaining =
      bracket (socket AF_UNIX Stream defaultProtocol) close $ \probe -> do
        connected <- try (connect probe (SockAddrUnix path))
        case connected of
          Right () -> threadDelay 50000 >> go (remaining - 1)
          Left (_ :: IOException) -> removeSocket path

checkProtectedDirectory :: HelperConfig -> IO ()
checkProtectedDirectory config =
  when (helperRequireProtectedDirectory config) $ do
    status <- getFileStatus (takeDirectory (helperSocketPath config))
    when (fileOwner status /= 0 || fileMode status .&. 0o022 /= 0) $
      ioError (userError "container helper socket directory is not root-owned and protected")

protectSocketPath :: HelperConfig -> IO ()
protectSocketPath config = do
  case helperSocketOwner config of
    Nothing -> pure ()
    Just (uid, gid) -> setOwnerAndGroup (helperSocketPath config) uid gid
  setFileMode (helperSocketPath config) 0o660

removeSocket :: FilePath -> IO ()
removeSocket path =
  removeFile path `catchIOError` \err ->
    if isDoesNotExistError err then pure () else ioError err
  where
    catchIOError action handler = action `catch` handler
