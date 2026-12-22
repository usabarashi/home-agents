{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module HomeAgents.Runner.Local
  ( defaultRunnerConfig
  , defaultPiModel
  , localSpawn
  , localSpawnWithAttachmentRoot
  , localSpawnWithSession
  , localSpawnWithSessionAndAttachments
  , piArguments
  , piArgumentsWithSession
  , cleanupLocalSpawn
  , localStop
  , memoizeWait
  , ignoreException
  , ignoreIOException
  ) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (modifyMVar, newMVar)
import Control.Exception (IOException, SomeException, bracket, catch, finally, mask, onException, try, uninterruptibleMask_)
import Control.Monad (forM_, unless, void, when)
import Data.Char (isDigit)
import Data.List (isPrefixOf)
import Data.Maybe (isJust)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8)
import HomeAgents.Attachment (AttachmentError, attachmentAttemptIdText, attachmentErrorText, attachmentExtension, readAttachmentAtRoot)
import HomeAgents.Config (filterGitConfigEnvironment)
import HomeAgents.Runner.Types
import HomeAgents.Types (Attachment (..), TaskId, TaskSpec (..), taskIdText)
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory, listDirectory, removeFile)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.Info (os)
import System.FilePath ((</>), takeFileName)
import System.IO (Handle, IOMode (WriteMode), hClose, hSetEncoding, openBinaryTempFile, openFile, utf8)
import System.Posix.Files (setFileMode)
import System.Posix.Signals (Signal, sigKILL, sigTERM, signalProcess)
import System.Posix.Types (CPid)
import System.Posix.IO (OpenFileFlags (..), OpenMode (ReadOnly), closeFd, defaultFileFlags, openFd)
import System.IO.Error (isDoesNotExistError)
import System.Process (CreateProcess (..), StdStream (..), ProcessHandle, createProcess, getPid, proc, terminateProcess, waitForProcess)
import Text.Read (readMaybe)

defaultPiModel :: String
defaultPiModel = "opencode-go/deepseek-v4.1-flash"

piArguments :: String -> TaskSpec -> [String]
piArguments defaultModel spec =
  piArgumentsFor defaultModel [] spec

piArgumentsWithSession :: String -> FilePath -> TaskId -> TaskSpec -> [String]
piArgumentsWithSession defaultModel sessionRoot tid spec =
  piArgumentsFor
    defaultModel
    (case taskSessionFile spec of
       Just path -> ["--session", path]
       Nothing ->
         [ "--session-dir"
         , sessionDirectory sessionRoot tid
         , "--session-id"
         , T.unpack (taskIdText tid)
         ])
    spec

piArgumentsFor :: String -> [String] -> TaskSpec -> [String]
piArgumentsFor defaultModel sessionArguments spec =
  let model = maybe defaultModel T.unpack (taskModel spec)
   in ["--mode", "json"] <> sessionArguments <> ["--model", model]

sessionDirectory :: FilePath -> TaskId -> FilePath
sessionDirectory root tid = root </> T.unpack (taskIdText tid)

allowedEnvironmentKeys :: [String]
allowedEnvironmentKeys =
  [ "PATH"
  , "AGENT_GH_OP_REF"
  , "HOME"
  , "LANG"
  , "LC_ALL"
  , "LC_CTYPE"
  , "TZ"
  , "TMPDIR"
  , "XDG_CONFIG_HOME"
  , "XDG_CACHE_HOME"
  , "XDG_DATA_HOME"
  , "XDG_STATE_HOME"
  , "SSL_CERT_FILE"
  , "SSL_CERT_DIR"
  , "NIX_SSL_CERT_FILE"
  , "GITHUB_PROXY_URL"
  , "HTTP_PROXY"
  , "HTTPS_PROXY"
  , "http_proxy"
  , "https_proxy"
  , "NO_PROXY"
  , "no_proxy"
  , "NODE_USE_ENV_PROXY"
  , "GIT_CONFIG_NOSYSTEM"
  , "GIT_CONFIG_GLOBAL"
  , "GIT_TERMINAL_PROMPT"
  ]

safeEnvironment :: IO [(String, String)]
safeEnvironment = do
  environment <- getEnvironment
  pure (filter safe environment ++ filterGitConfigEnvironment environment)
  where
    safe (key, value) =
      key `elem` allowedEnvironmentKeys
        && (key /= "AGENT_GH_OP_REF" || "op://" `isPrefixOf` value)

defaultRunnerConfig :: FilePath -> FilePath -> RunnerConfig
defaultRunnerConfig executable workspaceRoot =
  RunnerConfig
    { runnerSpawn = localSpawn executable (piArguments defaultPiModel)
    , runnerStop = localStop
    , runnerMaxConcurrency = 2
    , runnerDefaultTimeoutSeconds = 1800
    , runnerTermGraceSeconds = 2
    , runnerLogRoot = "var/home-agents"
    , runnerWorkspaceRoot = workspaceRoot
    , runnerSessionRoot = Nothing
    , runnerResumeSupported = False
    , runnerResumeStatus = Nothing
    , runnerResumeClaim = Nothing
    , runnerResumeStart = Nothing
    , runnerSlotWaitHook = Nothing
    }

localSpawn :: FilePath -> (TaskSpec -> [String]) -> RunnerSpawn
localSpawn executable arguments = localSpawnWithAttachmentRoot executable arguments Nothing

localSpawnWithAttachmentRoot :: FilePath -> (TaskSpec -> [String]) -> Maybe FilePath -> RunnerSpawn
localSpawnWithAttachmentRoot executable arguments attachmentRoot tid cwd spec = do
  environment <- safeEnvironment
  attachmentCheck <- verifyLocalAttachments attachmentRoot tid spec
  case attachmentCheck of
    Left message -> pure (Left message)
    Right () -> do
      promptResult <- try (writePromptFile tid spec) :: IO (Either IOException FilePath)
      case promptResult of
        Left exception -> pure (Left ("cannot prepare prompt file: " <> show exception))
        Right promptFile -> do
          let cleanupPrompt = ignoreIOException (removeFile promptFile)
              processSpec =
                (proc executable (arguments spec ++ ["--", "@" <> promptFile] ++ attachmentArguments attachmentRoot tid spec))
                  { cwd = Just cwd
                  , std_in = NoStream
                  , std_out = CreatePipe
                  , std_err = CreatePipe
                  , create_group = True
                  , close_fds = True
                  , env = Just environment
                  }
          mask $ \_ -> do
            spawned <- try (createProcess processSpec) :: IO (Either IOException (Maybe Handle, Maybe Handle, Maybe Handle, ProcessHandle))
            case spawned of
              Left exception -> cleanupPrompt >> pure (Left (show exception))
              Right (_stdinHandle, Just outHandle, Just errHandle, processHandle) -> do
                let cleanupOnError = cleanupLocalSpawn tid processHandle [_stdinHandle, Just outHandle, Just errHandle] >> cleanupPrompt
                (do
                   groupId <- getPid processHandle
                   wait <- memoizeWait (waitForProcess processHandle `finally` cleanupPrompt)
                   pure (Right (Just outHandle, Just errHandle, RunnerTarget (T.unpack (taskIdText tid)) wait (LocalProcess processHandle groupId)))
                  )
                  `onException` cleanupOnError
              Right (stdinHandle, outHandle, errHandle, processHandle) -> do
                let cleanupOnError = cleanupLocalSpawn tid processHandle [stdinHandle, outHandle, errHandle] >> cleanupPrompt
                (do
                   mapM_ (maybe (pure ()) (ignoreIOException . hClose)) [stdinHandle, outHandle, errHandle]
                   groupId <- getPid processHandle
                   wait <- memoizeWait (waitForProcess processHandle `finally` cleanupPrompt)
                   pure (Right (Nothing, Nothing, RunnerTarget (T.unpack (taskIdText tid)) wait (LocalProcess processHandle groupId)))
                  )
                  `onException` cleanupOnError

verifyLocalAttachments :: Maybe FilePath -> TaskId -> TaskSpec -> IO (Either String ())
verifyLocalAttachments Nothing _ spec =
  if null (taskAttachments spec)
    then pure (Right ())
    else pure (Left "attachments_unavailable")
verifyLocalAttachments (Just root) tid spec = go (taskAttachments spec)
  where
    go [] = pure (Right ())
    go (attachment : rest) = do
      let path = attachmentPath root tid attachment
      result <- readAttachmentAtRoot root tid attachment
      case result of
        Left err -> pure (Left (attachmentErrorTextForLocal err <> ": " <> path))
        Right _ -> go rest

attachmentErrorTextForLocal :: AttachmentError -> String
attachmentErrorTextForLocal err = T.unpack (attachmentErrorText err)

attachmentArguments :: Maybe FilePath -> TaskId -> TaskSpec -> [String]
attachmentArguments Nothing _ _ = []
attachmentArguments (Just root) tid spec =
  [ "@" <> attachmentPath root tid attachment
  | attachment <- taskAttachments spec
  ]

attachmentPath :: FilePath -> TaskId -> Attachment -> FilePath
attachmentPath root tid attachment =
  root
    </> T.unpack (taskIdText tid)
    </> T.unpack (attachmentAttemptIdText attachment)
    </> T.unpack (attachmentId attachment)
    <> "."
    <> attachmentExtension attachment

writePromptFile :: TaskId -> TaskSpec -> IO FilePath
writePromptFile tid spec = do
  directory <- getTemporaryDirectory
  (path, handle) <- openBinaryTempFile directory ("home-agents-prompt-" <> T.unpack (taskIdText tid) <> "-")
  let cleanup = do
        ignoreIOException (hClose handle)
        ignoreIOException (removeFile path)
  (do
     BS.hPut handle (encodeUtf8 (taskPrompt spec))
     hClose handle
     setFileMode path 0o600
     pure path
    )
    `onException` cleanup

localSpawnWithSession :: FilePath -> FilePath -> (TaskId -> TaskSpec -> [String]) -> RunnerSpawn
localSpawnWithSession executable sessionRoot arguments = localSpawnWithSessionAndAttachments executable sessionRoot Nothing arguments

localSpawnWithSessionAndAttachments :: FilePath -> FilePath -> Maybe FilePath -> (TaskId -> TaskSpec -> [String]) -> RunnerSpawn
localSpawnWithSessionAndAttachments executable sessionRoot attachmentRoot arguments tid cwd spec = do
  prepared <- try $ do
    createDirectoryIfMissing True sessionRoot
    let directory = sessionDirectory sessionRoot tid
    createDirectoryIfMissing True directory
    -- A resume transcript must not be recreated by Pi if it disappears before launch.
    setFileMode directory (if isJust (taskSessionFile spec) then 0o555 else 0o700)
  case prepared of
    Left exception -> pure (Left ("cannot prepare Pi session directory: " <> show (exception :: IOException)))
    Right () -> localSpawnWithAttachmentRoot executable (arguments tid) attachmentRoot tid cwd spec

cleanupLocalSpawn :: TaskId -> ProcessHandle -> [Maybe Handle] -> IO ()
cleanupLocalSpawn tid processHandle handles =
  uninterruptibleMask_ $
    ( do
        mapM_ (maybe (pure ()) (ignoreIOException . hClose)) handles
        groupIdResult <- try (getPid processHandle) :: IO (Either SomeException (Maybe CPid))
        let groupId = either (const Nothing) id groupIdResult
            target = RunnerTarget (T.unpack (taskIdText tid)) (waitForProcess processHandle) (LocalProcess processHandle groupId)
        localStop 0 target
      )
      `finally` void (waitForProcess processHandle)


memoizeWait :: IO ExitCode -> IO (IO ExitCode)
memoizeWait action = do
  cached <- newMVar Nothing
  pure $
    modifyMVar cached $ \value -> case value of
      Just exitCode -> pure (value, exitCode)
      Nothing -> do
        exitCode <- action
        pure (Just exitCode, exitCode)

localStop :: RunnerStop
localStop graceSeconds target =
  case runnerTargetBackend target of
    ContainerProcess _ -> ioError (userError "localStop cannot stop a container target")
    LocalProcess processHandle groupId -> case groupId of
      Nothing -> ignoreException (terminateProcess processHandle)
      Just pid -> do
        signalDescendants pid sigTERM
        sent <- try (signalProcess sigTERM (negate pid)) :: IO (Either IOError ())
        case sent of
          Left err | isDoesNotExistError err -> pure ()
          _ -> do
            threadDelay (max 0 graceSeconds * 1000000)
            signalDescendants pid sigKILL
            ignoreException (signalProcess sigKILL (negate pid))

signalDescendants :: CPid -> Signal -> IO ()
signalDescendants pid signal = do
  descendants <- linuxDescendantPids pid
  mapM_ (\child -> ignoreException (signalProcess signal child)) descendants

linuxDescendantPids :: CPid -> IO [CPid]
linuxDescendantPids rootPid
  | os /= "linux" = pure []
  | otherwise = do
      entries <- listDirectory "/proc" `catch` \(_ :: IOException) -> pure []
      pairs <- concat <$> mapM readParent entries
      let childrenOf parent = [child | (child, currentParent) <- pairs, currentParent == parent]
          collect seen [] = seen
          collect seen (current : rest) =
            let children = filter (`notElem` seen) (childrenOf current)
             in collect (seen ++ children) (rest ++ children)
      pure (filter (/= rootPid) (collect [] [rootPid]))
  where
    readParent entry
      | not (null entry) && all isDigit entry = do
          content <- (BS8.unpack <$> BS.readFile ("/proc/" <> entry <> "/stat")) `catch` \(_ :: IOException) -> pure ""
          let afterComm = reverse (drop 1 (dropWhile (/= ')') (reverse content)))
          pure $ case words afterComm of
            _state : parentText : _
              | Just child <- readMaybePid entry
              , Just parent <- readMaybe parentText -> [(child, parent)]
            _ -> []
      | otherwise = pure []
    readMaybePid text = case readMaybe text :: Maybe Integer of
      Just value -> Just (fromInteger value)
      Nothing -> Nothing


ignoreException :: IO () -> IO ()
ignoreException action = action `catch` \(_ :: SomeException) -> pure ()

ignoreIOException :: IO () -> IO ()
ignoreIOException action = action `catch` \(_ :: IOException) -> pure ()

