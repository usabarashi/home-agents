{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.API.Workspace
  ( withTaskWorkspaceLock
  , withTaskRoot
  , workspaceFailure
  , fileResponse
  , saveResponse
  ) where

import Control.Concurrent.MVar (modifyMVar, newMVar, withMVar)
import Control.Exception (IOException, bracket, mask, try)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Data.Text (Text)
import HomeAgents.API.Types (AppEnv (..), WorkspaceFileResponse (..), SaveFileResponse (..))
import HomeAgents.Types (TaskId, taskIdText)
import HomeAgents.Workspace (WorkspaceError (..), WorkspaceFile (..))
import Network.HTTP.Types (Status, status400, status404, status409, status413, status500)
import System.Posix.Files (FileStatus, getFdStatus, isDirectory)
import System.Posix.IO (OpenFileFlags (..), OpenMode (ReadOnly), closeFd, defaultFileFlags, openFd, openFdAt)
import System.Posix.Types (Fd)

withTaskWorkspaceLock :: AppEnv -> TaskId -> IO a -> IO a
withTaskWorkspaceLock env tid action = mask $ \restore -> do
  lock <- modifyMVar (envWorkspaceLocks env) $ \locks ->
    case Map.lookup tid locks of
      Just existing -> pure (locks, existing)
      Nothing -> do
        created <- newMVar ()
        pure (Map.insert tid created locks, created)
  restore (withMVar lock (\_ -> action))

withTaskRoot :: AppEnv -> TaskId -> (Fd -> IO (Either (Status, Text, Text) a)) -> IO (Either (Status, Text, Text) a)
withTaskRoot env tid action =
  mask $ \restore -> do
    let root = envWorkspaceRoot env
    openedRoot <- try (openFd root ReadOnly defaultFileFlags {directory = True, nofollow = True}) :: IO (Either IOException Fd)
    case openedRoot of
      Left _ -> pure (Left (status404, "workspace_missing", "task workspace is missing"))
      Right rootFd ->
        bracket (pure rootFd) closeFd $ \fd -> do
          openedTask <- try (openFdAt (Just fd) (T.unpack (taskIdText tid)) ReadOnly defaultFileFlags {directory = True, nofollow = True}) :: IO (Either IOException Fd)
          case openedTask of
            Left _ -> pure (Left (status404, "workspace_missing", "task workspace is missing"))
            Right taskFd ->
              bracket (pure taskFd) closeFd $ \taskDirectoryFd -> restore $ do
                statusResult <- try (getFdStatus taskDirectoryFd) :: IO (Either IOException FileStatus)
                case statusResult of
                  Left _ -> pure (Left (status500, "internal_error", "workspace status unavailable"))
                  Right status ->
                    if isDirectory status
                      then action taskDirectoryFd
                      else pure (Left (status404, "workspace_missing", "task workspace is missing"))

workspaceFailure :: WorkspaceError -> (Status, Text, Text)
workspaceFailure err = case err of
  WorkspaceInvalidPath -> (status400, "invalid_path", "invalid workspace path")
  WorkspaceMissing -> (status404, "file_not_found", "file not found")
  WorkspaceNotRegular -> (status400, "file_not_regular", "only regular single-link files are editable")
  WorkspaceTooLarge -> (status413, "file_too_large", "file is too large")
  WorkspaceListingTooLarge -> (status413, "listing_too_large", "directory has too many entries")
  WorkspaceNotText -> (status400, "file_not_text", "file is not valid UTF-8 text")
  WorkspaceConflict -> (status409, "file_conflict", "file changed since it was loaded")
  WorkspaceIO _ -> (status500, "internal_error", "workspace operation failed")

fileResponse :: WorkspaceFile -> WorkspaceFileResponse
fileResponse file =
  WorkspaceFileResponse
    { responseFilePath = workspaceFilePath file
    , responseFileContent = workspaceFileContent file
    , responseFileSize = workspaceFileSize file
    }

saveResponse :: WorkspaceFile -> SaveFileResponse
saveResponse file =
  SaveFileResponse
    { savedFilePath = workspaceFilePath file
    , savedFileSize = workspaceFileSize file
    }
