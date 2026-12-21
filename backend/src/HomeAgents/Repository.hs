{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.Repository
  ( RepositoryPolicy (..)
  , RepositoryError (..)
  , prepareRepository
  , repositoryErrorText
  ) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, bracket, mask, onException, try)
import Control.Monad (void)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.ByteString.Char8 as BS8
import HomeAgents.SafeDelete (deleteTreeAt)
import System.Directory (createDirectory)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath ((</>), takeFileName)
import System.IO (Handle)
import System.IO.Error (isDoesNotExistError)
import GHC.Clock (getMonotonicTime)
import System.Posix.Files (FileStatus, deviceID, fileID, getFdStatus, isDirectory)
import System.Posix.IO (OpenFileFlags (..), OpenMode (ReadOnly), closeFd, defaultFileFlags, openFd, openFdAt)
import System.Posix.Types (CPid, DeviceID, Fd, FileID)
import System.Process (CreateProcess (..), ProcessHandle, StdStream (NoStream), createProcess, getPid, proc, terminateProcess, waitForProcess)
import System.Posix.Signals (nullSignal, sigKILL, sigTERM, signalProcess)
import System.Timeout (timeout)
import HomeAgents.Config (filterGitConfigEnvironment)
import HomeAgents.Types (TaskId, taskIdText)

data RepositoryPolicy = RepositoryPolicy
  { repositoryCloneEnabled :: Bool
  , repositoryAllowFileUrls :: Bool
  , repositoryCloneTimeoutMicros :: Int
  , repositoryGitExecutable :: FilePath
  , repositoryGitPrefix :: [String]
  , repositoryWriteMap :: Map Text Text
  }
  deriving stock (Eq, Show)

data RepositoryError
  = RepositoryNotAllowed
  | RepositoryProvisioningUnavailable
  | RepositoryCloneFailed
  | RepositoryBusy
  deriving stock (Eq, Show)

repositoryErrorText :: RepositoryError -> Text
repositoryErrorText err = case err of
  RepositoryNotAllowed -> "repository is not allowed"
  RepositoryProvisioningUnavailable -> "repository provisioning is unavailable for this runner"
  RepositoryCloneFailed -> "repository checkout failed"
  RepositoryBusy -> "repository checkout queue is full"

prepareRepository :: RepositoryPolicy -> FilePath -> TaskId -> Maybe Text -> IO (Either RepositoryError FilePath)
prepareRepository _ root _ Nothing = pure (Right root)
prepareRepository policy root tid (Just repositoryId)
  | not (repositoryCloneEnabled policy) = pure (Left RepositoryProvisioningUnavailable)
  | otherwise =
      case Map.lookup repositoryId (repositoryWriteMap policy) of
        Just url
          | not (validCloneUrl policy url) -> pure (Left RepositoryNotAllowed)
          | otherwise -> cloneInto policy root tid url
        Nothing
          | "https://" `T.isPrefixOf` repositoryId && validCloneUrl policy repositoryId -> cloneInto policy root tid repositoryId
          | otherwise -> pure (Left RepositoryNotAllowed)

cloneInto :: RepositoryPolicy -> FilePath -> TaskId -> Text -> IO (Either RepositoryError FilePath)
cloneInto policy root tid url = mask $ \restore -> do
  let target = root </> T.unpack (taskIdText tid)
  created <- try (createDirectory target) :: IO (Either IOException ())
  case created of
    Left _ -> pure (Left RepositoryCloneFailed)
    Right () -> do
      identity <- captureIdentity target
      environment <- cloneEnvironment policy target `onException` void (cleanup root target identity)
      spawned <-
        try
          ( createProcess
              (proc (repositoryGitExecutable policy) (repositoryGitPrefix policy ++ ["-c", "credential.helper=", "-c", "http.followRedirects=false", "clone", "--depth=1", "--no-recurse-submodules", "--", T.unpack url, target]))
                { env = Just environment
                , std_in = NoStream
                , std_out = NoStream
                , std_err = NoStream
                , create_group = True
                , close_fds = True
                }
          ) :: IO (Either IOException (Maybe Handle, Maybe Handle, Maybe Handle, ProcessHandle))
      case spawned of
        Left _ -> cleanup root target identity
        Right (_, _, _, processHandle) -> do
          groupIdResult <- try (getPid processHandle) :: IO (Either IOException (Maybe CPid))
          case groupIdResult of
            Left _ -> do
              _ <- try (terminateProcess processHandle) :: IO (Either IOException ())
              _ <- timeout 5000000 (waitForProcess processHandle)
              cleanup root target identity
            Right groupId -> do
              let stop = stopClone groupId processHandle
                  stopAndCleanup = do
                    gone <- stop
                    if gone then void (cleanup root target identity) else pure ()
                  action = do
                    result <- restore (timeout (repositoryCloneTimeoutMicros policy) (waitForProcess processHandle))
                    case result of
                      Just ExitSuccess -> do
                        gone <- groupGoneOrStop groupId processHandle
                        if gone then pure (Right target) else pure (Left RepositoryCloneFailed)
                      _ -> do
                        gone <- stop
                        if gone then cleanup root target identity else pure (Left RepositoryCloneFailed)
              action `onException` stopAndCleanup

groupGoneOrStop :: Maybe CPid -> ProcessHandle -> IO Bool
groupGoneOrStop Nothing _ = pure False
groupGoneOrStop (Just groupId) processHandle = do
  gone <- waitGroupGone groupId 1
  if gone then pure True else stopClone (Just groupId) processHandle

stopClone :: Maybe CPid -> ProcessHandle -> IO Bool
stopClone Nothing processHandle = do
  _ <- try (terminateProcess processHandle) :: IO (Either IOException ())
  _ <- timeout 5000000 (waitForProcess processHandle)
  pure False
stopClone (Just groupId) processHandle = do
  _ <- try (signalProcess sigTERM (negate groupId)) :: IO (Either IOException ())
  _ <- timeout 5000000 (waitForProcess processHandle)
  gone <- waitGroupGone groupId 5
  if gone
    then pure True
    else do
      _ <- try (signalProcess sigKILL (negate groupId)) :: IO (Either IOException ())
      _ <- timeout 5000000 (waitForProcess processHandle)
      waitGroupGone groupId 5

waitGroupGone :: CPid -> Int -> IO Bool
waitGroupGone groupId seconds = do
  deadline <- (+ fromIntegral seconds) <$> getMonotonicTime
  let loop = do
        state <- try (signalProcess nullSignal (negate groupId)) :: IO (Either IOException ())
        case state of
          Left err | isDoesNotExistError err -> pure True
          _ -> do
            now <- getMonotonicTime
            if now >= deadline
              then pure False
              else threadDelay 50000 >> loop
  loop

validCloneUrl :: RepositoryPolicy -> Text -> Bool
validCloneUrl policy value
  | "https://" `T.isPrefixOf` value =
      let authority = T.takeWhile (\c -> c /= '/' && c /= '?' && c /= '#') (T.drop 8 value)
       in not (T.null authority)
            && authority /= "."
            && authority /= ".."
            && not (T.any invalidChar value)
  | repositoryAllowFileUrls policy && "file://" `T.isPrefixOf` value = T.length value > 7
  | otherwise = False
  where
    invalidChar c = c == '@' || c < ' ' || c == '\DEL' || c == ' '

cleanup :: FilePath -> FilePath -> Maybe (DeviceID, FileID) -> IO (Either RepositoryError FilePath)
cleanup root target identity = do
  let name = takeFileName target
  rootResult <- try (openFd root ReadOnly directoryFlags) :: IO (Either IOException Fd)
  case rootResult of
    Left _ -> pure ()
    Right rootFd -> bracket (pure rootFd) closeFd $ \directoryFd -> do
      current <- try (openFdAt (Just directoryFd) name ReadOnly directoryFlags) :: IO (Either IOException Fd)
      case current of
        Left _ -> pure ()
        Right currentFd -> bracket (pure currentFd) closeFd $ \currentDirectory -> do
          statusResult <- try (getFdStatus currentDirectory) :: IO (Either IOException FileStatus)
          case statusResult of
            Right status
              | isDirectory status
              , Just (deviceID status, fileID status) == identity ->
                  void (try (deleteTreeAt directoryFd (BS8.pack name)) :: IO (Either IOException (Either String ())))
            _ -> pure ()
  pure (Left RepositoryCloneFailed)

captureIdentity :: FilePath -> IO (Maybe (DeviceID, FileID))
captureIdentity target = do
  opened <- try (openFd target ReadOnly directoryFlags) :: IO (Either IOException Fd)
  case opened of
    Left _ -> pure Nothing
    Right targetFd -> bracket (pure targetFd) closeFd $ \directoryFd -> do
      statusResult <- try (getFdStatus directoryFd) :: IO (Either IOException FileStatus)
      pure $ case statusResult of
        Right status | isDirectory status -> Just (deviceID status, fileID status)
        _ -> Nothing

directoryFlags :: OpenFileFlags
directoryFlags = defaultFileFlags {directory = True, nofollow = True, cloexec = True}

cloneEnvironment :: RepositoryPolicy -> FilePath -> IO [(String, String)]
cloneEnvironment policy home = do
  current <- getEnvironment
  let inherited = filter (\(key, _) -> inheritedKey key) current ++ filterGitConfigEnvironment current
  pure $
    inherited
      ++ [ ("HOME", home)
         , ("GIT_ALLOW_PROTOCOL", if repositoryAllowFileUrls policy then "https:http:file" else "https:http")
         , ("GIT_CONFIG_NOSYSTEM", "1")
         , ("GIT_CONFIG_GLOBAL", "/dev/null")
         , ("GIT_TERMINAL_PROMPT", "0")
         , ("GIT_ASKPASS", "/bin/false")
         , ("SSH_ASKPASS", "/bin/false")
         ]
  where
    inheritedKey key = key `elem` allowedInherited
    allowedInherited =
      [ "PATH"
      , "TMPDIR"
      , "LANG"
      , "LC_ALL"
      , "LC_CTYPE"
      , "SSL_CERT_FILE"
      , "SSL_CERT_DIR"
      , "NIX_SSL_CERT_FILE"
      ]
