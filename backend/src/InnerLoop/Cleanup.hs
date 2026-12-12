{-# LANGUAGE OverloadedStrings #-}

module InnerLoop.Cleanup
  ( CleanupCandidateStatus (..)
  , CleanupItem (..)
  , CleanupReport (..)
  , scanCleanupAt
  ) where

import Control.Exception (IOException, bracket, try)
import Control.Monad (forM)
import Data.Aeson (eitherDecodeStrict')
import qualified Data.ByteString as BS
import Data.List (sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (UTCTime, addUTCTime, diffUTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import InnerLoop.Container.Resume (ResumeState (..), validateResumeState)
import InnerLoop.Container.State (LaunchPhase (..), LaunchRecord (..))
import InnerLoop.Types (TaskId, mkTaskId, taskIdText)
import System.Directory (listDirectory)
import System.FilePath (isAbsolute, splitDirectories, (</>))
import System.IO (hClose)
import System.IO.Error (isDoesNotExistError)
import System.Posix.Files (FileStatus, fileSize, getFdStatus, getSymbolicLinkStatus, isDirectory, isRegularFile, isSymbolicLink, modificationTimeHiRes)
import System.Posix.IO (OpenFileFlags (cloexec, directory, nofollow, nonBlock), OpenMode (ReadOnly), closeFd, defaultFileFlags, fdToHandle, openFd, openFdAt)
import System.Posix.Types (Fd)

data CleanupCandidateStatus
  = CleanupCandidate
  | CleanupExcluded Text
  deriving (Eq, Show)

data CleanupItem = CleanupItem
  { cleanupTaskId :: Text
  , cleanupGeneration :: Maybe Integer
  , cleanupStateModified :: Maybe UTCTime
  , cleanupStatus :: CleanupCandidateStatus
  }
  deriving (Eq, Show)

data CleanupReport = CleanupReport
  { cleanupRoot :: FilePath
  , cleanupTtlDays :: Int
  , cleanupCutoff :: UTCTime
  , cleanupItems :: [CleanupItem]
  , cleanupHadErrors :: Bool
  }
  deriving (Eq, Show)

data FileRead
  = FileMissing
  | FileUnsafe Text
  | FileContent BS.ByteString UTCTime
  deriving (Eq, Show)

maxStateBytes :: Int
maxStateBytes = 65536

scanCleanupAt :: FilePath -> Int -> UTCTime -> IO (Either String CleanupReport)
scanCleanupAt root ttlDays now
  | ttlDays <= 0 = pure (Left "ttl must be positive")
  | otherwise = do
      opened <- openRootFd root
      case opened of
        Left _ -> pure (Left "workspace root is not a safe directory")
        Right rootFd -> bracket (pure rootFd) closeFd $ \fd -> do
          status <- getFdStatus fd
          if not (isDirectory status)
            then pure (Left "workspace root is not a directory")
            else do
              names <- try (listDirectory root) :: IO (Either IOException [FilePath])
              case names of
                Left _ -> pure (Left "cannot list workspace root")
                Right entries -> do
                  results <- forM (sort (filter taskEntry entries)) $ \entry ->
                    case mkTaskId (T.pack entry) of
                      Left _ -> pure Nothing
                      Right tid -> do
                        attempted <- try (inspectTask root fd now ttlDays tid) :: IO (Either IOException (CleanupItem, Bool))
                        pure $ case attempted of
                          Left _ -> Just (excluded tid Nothing Nothing "inspection_error" True)
                          Right value -> Just value
                  let pairs = catMaybes results
                      items = map fst pairs
                  pure $ Right CleanupReport
                    { cleanupRoot = root
                    , cleanupTtlDays = ttlDays
                    , cleanupCutoff = addUTCTime (negate (fromIntegral (toInteger ttlDays * 86400))) now
                    , cleanupItems = items
                    , cleanupHadErrors = any snd pairs
                    }
  where
    taskEntry name = name /= "state" && name /= "sessions"

inspectTask :: FilePath -> Fd -> UTCTime -> Int -> TaskId -> IO (CleanupItem, Bool)
inspectTask root rootFd now ttlDays tid = do
  let raw = T.unpack (taskIdText tid)
  workspaceLink <- try (getSymbolicLinkStatus (root </> raw)) :: IO (Either IOException FileStatus)
  case workspaceLink of
    Left _ -> pure (excluded tid Nothing Nothing "workspace_missing" False)
    Right status
      | isSymbolicLink status -> pure (excluded tid Nothing Nothing "workspace_symlink" True)
      | not (isDirectory status) -> pure (excluded tid Nothing Nothing "workspace_not_directory" True)
      | otherwise -> do
          taskFd <- openDirAt rootFd raw
          case taskFd of
            Left reason -> pure (excluded tid Nothing Nothing reason True)
            Right fd -> bracket (pure fd) closeFd $ \_ -> inspectTaskState rootFd now ttlDays tid

inspectTaskState :: Fd -> UTCTime -> Int -> TaskId -> IO (CleanupItem, Bool)
inspectTaskState rootFd now ttlDays tid = do
  let raw = T.unpack (taskIdText tid)
  stateDir <- openDirAt rootFd "state"
  case stateDir of
    Left reason -> pure (excluded tid Nothing Nothing reason True)
    Right stateFd -> bracket (pure stateFd) closeFd $ \fd -> do
      launch <- readRegularFileAt fd (raw <> ".json")
      case launch of
        FileMissing -> pure (excluded tid Nothing Nothing "launch_record_missing" False)
        FileUnsafe reason -> pure (excluded tid Nothing Nothing reason True)
        FileContent launchBytes launchModified ->
          case eitherDecodeStrict' launchBytes :: Either String LaunchRecord of
            Left _ -> pure (excluded tid Nothing Nothing "invalid_state" True)
            Right record
              | launchTaskId record /= taskIdText tid ->
                  pure (excluded tid Nothing Nothing "inconsistent_state" True)
              | launchPhase record == Creating ->
                  pure (excluded tid Nothing Nothing "inconsistent_state" True)
              | otherwise -> inspectResume rootFd stateFd now ttlDays tid record launchBytes launchModified

inspectResume :: Fd -> Fd -> UTCTime -> Int -> TaskId -> LaunchRecord -> BS.ByteString -> UTCTime -> IO (CleanupItem, Bool)
inspectResume rootFd stateFd now ttlDays tid record launchBytes launchModified = do
  let raw = T.unpack (taskIdText tid)
  resume <- readRegularFileAt stateFd (raw <> ".resume.json")
  case resume of
    FileMissing -> pure (excluded tid (Just (launchGeneration record)) Nothing "resume_state_missing" False)
    FileUnsafe reason -> pure (excluded tid (Just (launchGeneration record)) Nothing reason True)
    FileContent resumeBytes resumeModified ->
      case eitherDecodeStrict' resumeBytes >>= validateResumeState of
        Left _ -> pure (excluded tid (Just (launchGeneration record)) (Just resumeModified) "invalid_state" True)
        Right resumeState -> do
          marker <- probeFileAt stateFd (raw <> ".resume-launch")
          case marker of
            Left reason -> pure (excluded tid (Just (launchGeneration record)) (Just resumeModified) reason True)
            Right True -> pure (excluded tid (Just (launchGeneration record)) (Just resumeModified) "launch_marker_present" False)
            Right False -> inspectTaskEvidence rootFd stateFd now ttlDays tid record resumeState launchBytes launchModified resumeBytes resumeModified

inspectTaskEvidence :: Fd -> Fd -> UTCTime -> Int -> TaskId -> LaunchRecord -> ResumeState -> BS.ByteString -> UTCTime -> BS.ByteString -> UTCTime -> IO (CleanupItem, Bool)
inspectTaskEvidence rootFd stateFd now ttlDays tid record resumeState launchBytes launchModified resumeBytes resumeModified = do
  let generation = launchGeneration record
  if resumeStopPending resumeState /= Nothing
    then pure (excluded tid (Just generation) (Just resumeModified) "stop_pending" False)
    else if not (Map.null (resumeClaims resumeState))
      then pure (excluded tid (Just generation) (Just resumeModified) "claim_present" False)
      else if not (Set.null (resumeFences resumeState))
        then pure (excluded tid (Just generation) (Just resumeModified) "fence_present" False)
        else if resumeStoppedGeneration resumeState /= Just generation || resumeCurrentGeneration resumeState /= Just generation
          then pure (excluded tid (Just generation) (Just resumeModified) "not_stopped" False)
          else do
            session <- inspectSessionDirectory rootFd tid
            case session of
              Left reason -> pure (excluded tid (Just generation) (Just resumeModified) reason True)
              Right () -> do
                launchAgain <- readRegularFileAt stateFd (T.unpack (taskIdText tid) <> ".json")
                resumeAgain <- readRegularFileAt stateFd (T.unpack (taskIdText tid) <> ".resume.json")
                if sameFile launchBytes launchModified launchAgain && sameFile resumeBytes resumeModified resumeAgain
                  then pure (ageDecision now ttlDays tid generation resumeModified)
                  else pure (excluded tid (Just generation) (Just resumeModified) "state_changed" True)
  where
    inspectSessionDirectory parent task = do
      sessions <- openDirAt parent "sessions"
      case sessions of
        Left "missing" -> pure (Left "session_missing")
        Left reason -> pure (Left reason)
        Right sessionsFd -> bracket (pure sessionsFd) closeFd $ \fd -> do
          session <- openDirAt fd (T.unpack (taskIdText task))
          case session of
            Left "missing" -> pure (Left "session_missing")
            Left reason -> pure (Left reason)
            Right sessionFd -> closeFd sessionFd >> pure (Right ())

sameFile :: BS.ByteString -> UTCTime -> FileRead -> Bool
sameFile expectedBytes expectedModified current =
  case current of
    FileContent bytes modified -> bytes == expectedBytes && modified == expectedModified
    _ -> False

ageDecision :: UTCTime -> Int -> TaskId -> Integer -> UTCTime -> (CleanupItem, Bool)
ageDecision cleanupNow ttlDays tid generation modified =
  if modified > cleanupNow
    then excluded tid (Just generation) (Just modified) "invalid_timestamp" True
    else if diffUTCTime cleanupNow modified < ttlSeconds
      then excluded tid (Just generation) (Just modified) "not_old_enough" False
      else (CleanupItem (taskIdText tid) (Just generation) (Just modified) CleanupCandidate, False)
  where
    ttlSeconds = fromIntegral (toInteger ttlDays * 86400)

excluded :: TaskId -> Maybe Integer -> Maybe UTCTime -> Text -> Bool -> (CleanupItem, Bool)
excluded tid generation modified reason err =
  (CleanupItem (taskIdText tid) generation modified (CleanupExcluded reason), err)

openRootFd :: FilePath -> IO (Either Text Fd)
openRootFd path
  | not (isAbsolute path) = pure (Left "workspace root is not absolute")
  | any (\part -> part == "." || part == "..") (splitDirectories path) = pure (Left "workspace root contains a relative component")
  | otherwise = do
      opened <- try (openFd "/" ReadOnly rootFlags) :: IO (Either IOException Fd)
      case opened of
        Left _ -> pure (Left "workspace root is not a safe directory")
        Right rootFd -> walk rootFd (filter (/= "/") (splitDirectories path))
  where
    walk fd [] = do
      status <- getFdStatus fd
      if isDirectory status then pure (Right fd) else closeFd fd >> pure (Left "workspace root is not a directory")
    walk fd (part : rest) = do
      next <- openDirAt fd part
      case next of
        Left reason -> closeFd fd >> pure (Left reason)
        Right nextFd
          | null rest -> closeFd fd >> pure (Right nextFd)
          | otherwise -> closeFd fd >> walk nextFd rest

rootFlags :: OpenFileFlags
rootFlags = defaultFileFlags { directory = True, nofollow = True, cloexec = True, nonBlock = True }

fileFlags :: OpenFileFlags
fileFlags = defaultFileFlags { nofollow = True, cloexec = True, nonBlock = True }

openDirAt :: Fd -> FilePath -> IO (Either Text Fd)
openDirAt parent name = do
  opened <- try (openFdAt (Just parent) name ReadOnly rootFlags) :: IO (Either IOException Fd)
  case opened of
    Left err
      | isDoesNotExistError err -> pure (Left "missing")
      | otherwise -> pure (Left "inspection_error")
    Right fd -> do
      status <- getFdStatus fd
      if isDirectory status && not (isSymbolicLink status)
        then pure (Right fd)
        else closeFd fd >> pure (Left "unsafe_file_type")

readRegularFileAt :: Fd -> FilePath -> IO FileRead
readRegularFileAt parent name = do
  opened <- try (openFdAt (Just parent) name ReadOnly fileFlags) :: IO (Either IOException Fd)
  case opened of
    Left err
      | isDoesNotExistError err -> pure FileMissing
      | otherwise -> pure (FileUnsafe "inspection_error")
    Right fd -> do
      status <- getFdStatus fd
      if not (isRegularFile status)
        then closeFd fd >> pure (FileUnsafe "unsafe_file_type")
        else if fileSize status > fromIntegral maxStateBytes
          then closeFd fd >> pure (FileUnsafe "state_too_large")
          else do
            handle <- fdToHandle fd
            bytes <- bracket (pure handle) hClose (\h -> BS.hGet h (maxStateBytes + 1))
            if BS.length bytes > maxStateBytes
              then pure (FileUnsafe "state_too_large")
              else pure (FileContent bytes (posixSecondsToUTCTime (modificationTimeHiRes status)))

probeFileAt :: Fd -> FilePath -> IO (Either Text Bool)
probeFileAt parent name = do
  opened <- try (openFdAt (Just parent) name ReadOnly fileFlags) :: IO (Either IOException Fd)
  case opened of
    Left err
      | isDoesNotExistError err -> pure (Right False)
      | otherwise -> pure (Left "inspection_error")
    Right fd -> do
      status <- getFdStatus fd
      closeFd fd
      pure $ if isRegularFile status then Right True else Left "unsafe_file_type"
