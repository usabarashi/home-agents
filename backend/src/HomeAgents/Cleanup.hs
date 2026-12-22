{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.Cleanup
  ( CleanupCandidateStatus (..)
  , CleanupItem (..)
  , CleanupReport (..)
  , DeletionPlan (..)
  , DeletionPreflight (..)
  , preflightDeletionAt
  , DeletionOutcome (..)
  , deleteRetainedTaskAt
  , deleteRetainedTaskAtWithHook
  , recoverRetainedTaskAt
  , scanCleanupAt
  , scanCleanupAtWithHooks
  , cleanupCandidateMatches
  ) where

import Control.Exception (IOException, bracket, mask, onException, try)
import Control.Monad (forM)
import Data.Aeson (eitherDecodeStrict')
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (UTCTime, addUTCTime, diffUTCTime, getCurrentTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import HomeAgents.Attachment (withAttachmentWriteLockAt)
import HomeAgents.Container.Resume (ResumeState (..), validateResumeState)
import qualified HomeAgents.Container.Resume as Resume
import HomeAgents.Container.State (LaunchPhase (..), LaunchRecord (..))
import HomeAgents.Retention (RetentionFailure (..), RetentionPhase (..), RetentionRecord (..), exclusionReason, readRetentionRecordAt, recoverableRetentionRecord, retentionRecordFitsWithHeadroom, writeRetentionRecordAt)
import qualified HomeAgents.SafeDelete as SafeDelete
import HomeAgents.Types (TaskId, mkTaskId, taskIdText)
import System.Info (os)
import System.Environment (lookupEnv)
import qualified System.Posix.Directory as PosixDirectory
import System.FilePath (isAbsolute, splitDirectories, (</>))
import System.IO (hClose)
import System.IO.Error (isDoesNotExistError)
import System.Posix.Files (FileStatus, deviceID, fileID, fileSize, getFdStatus, getSymbolicLinkStatus, isDirectory, isRegularFile, isSymbolicLink, modificationTimeHiRes)
import System.Posix.IO (OpenFileFlags (cloexec, directory, nofollow, nonBlock), OpenMode (ReadOnly), closeFd, defaultFileFlags, fdToHandle, openFd, openFdAt)
import System.Posix.Types (DeviceID, Fd, FileID)
import System.Posix.User (getEffectiveUserID)
import System.Posix.Unistd (fileSynchronise)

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

data DeletionPlan = DeletionPlan
  { deletionTaskId :: Text
  , deletionGeneration :: Integer
  , deletionStoppedAt :: UTCTime
  , deletionWorkspace :: FilePath
  , deletionSession :: FilePath
  }
  deriving (Eq, Show)

data DeletionPreflight
  = DeletionReady DeletionPlan
  | DeletionBlocked CleanupItem Bool
  deriving (Eq, Show)

data DeletionOutcome
  = DeletionCompleted RetentionRecord
  | DeletionFailed RetentionRecord
  deriving (Eq, Show)

data FileRead
  = FileMissing
  | FileUnsafe Text
  | FileContent BS.ByteString UTCTime
  deriving (Eq, Show)

maxStateBytes :: Int
maxStateBytes = 65536

scanCleanupAt :: FilePath -> Int -> UTCTime -> IO (Either String CleanupReport)
scanCleanupAt = scanCleanupAtWithHooks (pure ()) (pure ())

scanCleanupAtWithHooks :: IO () -> IO () -> FilePath -> Int -> UTCTime -> IO (Either String CleanupReport)
scanCleanupAtWithHooks beforeLock underLock root ttlDays now
  | ttlDays <= 0 = pure (Left "ttl must be positive")
  | otherwise = mask $ \restore -> do
      opened <- openRootFd root
      case opened of
        Left _ -> pure (Left "workspace root is not a safe directory")
        Right rootFd -> bracket (pure rootFd) closeFd $ \fd -> restore $ do
          status <- getFdStatus fd
          if not (isDirectory status)
            then pure (Left "workspace root is not a directory")
            else do
              names <- taskEntries fd root
              case names of
                Left _ -> pure (Left "cannot list workspace root")
                Right entries -> do
                  results <- forM entries $ \entry ->
                    case mkTaskId (T.pack entry) of
                      Left _ -> pure Nothing
                      Right tid -> do
                        attempted <- try (inspectTaskWithRevalidation beforeLock underLock root fd now ttlDays tid) :: IO (Either IOException (CleanupItem, Bool))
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
    taskEntries parent rootPath = do
      workspace <- listDirectoryAt parent rootPath
      state <- listRelative parent rootPath "state"
      retention <- listRetention parent rootPath
      sessions <- listRelative parent rootPath "sessions"
      pure $ do
        workspaceNames <- workspace
        stateNames <- state
        retentionNames <- retention
        sessionNames <- sessions
        let discovered =
              filter taskEntry workspaceNames
                ++ mapMaybe stateTaskId stateNames
                ++ mapMaybe retentionTaskId retentionNames
                ++ mapMaybe sessionTaskId sessionNames
        pure (Set.toAscList (Set.fromList (filter taskEntry discovered)))
    listRelative parent rootPath name = do
      result <- withDirAt parent name (\fd -> listDirectoryAt fd (rootPath </> name))
      pure $ case result of
        Left "missing" -> Right []
        Left reason -> Left (T.unpack reason)
        Right (Left reason) -> Left reason
        Right (Right names) -> Right names
    listRetention parent rootPath = do
      result <- withDirAt parent "state" $ \stateFd -> do
        inner <- withDirAt stateFd "retention" $ \retentionFd ->
          listDirectoryAt retentionFd (rootPath </> "state" </> "retention")
        pure $ case inner of
          Left "missing" -> Right []
          Left reason -> Left (T.unpack reason)
          Right (Left reason) -> Left reason
          Right (Right names) -> Right names
      pure $ case result of
        Left "missing" -> Right []
        Left reason -> Left (T.unpack reason)
        Right value -> value
    stateTaskId name =
      case [value | suffix <- [".resume.json", ".json", ".resume-launch"], Just value <- [T.stripSuffix suffix (T.pack name)]] of
        value : _ -> Just (T.unpack value)
        [] -> Nothing
    retentionTaskId name =
      case T.stripSuffix ".json" (T.pack name) of
        Just value -> Just (T.unpack value)
        Nothing -> Nothing
    sessionTaskId name = Just name

-- | Compute a deletion plan without changing files. The plan is a snapshot
-- taken under the shared task lock, not authorization: deletion must revalidate
-- under the exclusive lock and persist 'Deleting' before removing anything.
preflightDeletionAt :: FilePath -> Int -> UTCTime -> TaskId -> IO (Either String DeletionPreflight)
preflightDeletionAt root ttlDays now tid
  | T.toLower (taskIdText tid) `elem` ["state", "sessions"] = pure (Left "reserved task id")
  | ttlDays <= 0 = pure (Left "ttl must be positive")
  | otherwise = mask $ \restore -> do
      opened <- openRootFd root
      case opened of
        Left reason -> pure (Left (T.unpack reason))
        Right rootFd -> bracket (pure rootFd) closeFd $ \fd -> restore $ do
          statusResult <- try (getFdStatus fd) :: IO (Either IOException FileStatus)
          case statusResult of
            Left _ -> pure (Left "inspection_error")
            Right status
              | not (isDirectory status) -> pure (Left "workspace root is not a directory")
              | otherwise -> do
                  attempted <- try (inspectTaskWithRevalidation (pure ()) (pure ()) root fd now ttlDays tid) :: IO (Either IOException (CleanupItem, Bool))
                  pure $ Right $ case attempted of
                    Left _ -> blocked (excluded tid Nothing Nothing "inspection_error" True)
                    Right (item, hadError) ->
                      case (cleanupStatus item, hadError) of
                        (CleanupCandidate, False) ->
                          case (cleanupGeneration item, cleanupStateModified item) of
                            (Just generation, Just stoppedAt) ->
                              DeletionReady
                                DeletionPlan
                                  { deletionTaskId = taskIdText tid
                                  , deletionGeneration = generation
                                  , deletionStoppedAt = stoppedAt
                                  , deletionWorkspace = root </> raw
                                  , deletionSession = root </> "sessions" </> raw
                                  }
                            _ -> DeletionBlocked item True
                        _ -> DeletionBlocked item hadError
  where
    raw = T.unpack (taskIdText tid)
    blocked (item, hadError) = DeletionBlocked item hadError

deleteRetainedTaskAt :: FilePath -> Int -> Maybe Integer -> UTCTime -> TaskId -> Text -> IO (Either String DeletionOutcome)
deleteRetainedTaskAt = deleteRetainedTaskAtWithHook (pure ())

deleteRetainedTaskAtWithHook :: IO () -> FilePath -> Int -> Maybe Integer -> UTCTime -> TaskId -> Text -> IO (Either String DeletionOutcome)
deleteRetainedTaskAtWithHook beforeLock root ttlDays expectedGeneration now tid operator
  | T.toLower (taskIdText tid) `elem` ["state", "sessions"] = pure (Left "reserved task id")
  | ttlDays <= 0 = pure (Left "ttl must be positive")
  | maybe False (< 1) expectedGeneration = pure (Left "generation must be positive")
  | otherwise = mask $ \restore -> do
      opened <- openRootFd root
      case opened of
        Left reason -> pure (Left (T.unpack reason))
        Right rootFd -> bracket (pure rootFd) closeFd $ \fd -> restore $ do
          statusResult <- try (getFdStatus fd) :: IO (Either IOException FileStatus)
          case statusResult of
            Left _ -> pure (Left "inspection_error")
            Right status
              | not (isDirectory status) -> pure (Left "workspace root is not a directory")
              | otherwise -> do
                  stateResult <- withDirAt fd "state" $ \stateHandle -> do
                    first <- inspectTaskInitial fd now ttlDays tid
                    beforeLock
                    case first of
                      (item, _, Just identity) | cleanupStatus item == CleanupCandidate -> do
                        locked <- Resume.tryWithResumeTaskWriteLockAt stateHandle (Resume.resumePath root (taskIdText tid) <> ".lock") (taskIdText tid) $ do
                          second <- inspectTaskWithState fd stateHandle now ttlDays tid
                          sameIdentity <- sameStateIdentity identity stateHandle
                          sameState <- sameStateDirectory fd stateHandle
                          let generationMatches = maybe True (\expected -> cleanupGeneration (fst second) == Just expected) expectedGeneration
                          if cleanupCandidateMatches item (fst second) && sameIdentity && sameState && generationMatches
                            then executeDeletion fd stateHandle tid operator now (fst second)
                            else pure (Left (if generationMatches then reasonOf second else "generation_mismatch"))
                        pure (either Left id locked)
                      (item, _, _) -> pure (Left (reasonOf (item, False)))
                  pure $ case stateResult of
                    Left reason -> Left (T.unpack reason)
                    Right value -> value
  where
    reasonOf (item, _) = case cleanupStatus item of
      CleanupExcluded reason -> T.unpack reason
      CleanupCandidate -> "state_changed"
    executeDeletion rootFd stateFd task operatorName startedAt item =
      case (cleanupGeneration item, cleanupStateModified item) of
        (Just generation, Just stoppedAt) -> do
          uid <- fromIntegral <$> getEffectiveUserID
          let deleting = RetentionRecord (taskIdText task) generation stoppedAt RetentionDeleting startedAt Nothing operatorName Nothing (Just uid) Nothing
              deletedPreview = deleting {retentionPhase = RetentionDeleted, retentionFinishedAt = Just startedAt}
              failedPreview = deleting {retentionPhase = RetentionFailed, retentionFinishedAt = Just startedAt, retentionError = Just "delete_failed"}
          if not (all retentionRecordFitsWithHeadroom [deleting, deletedPreview, failedPreview])
            then pure (Left "state_too_large")
            else do
              written <- writeRetentionRecordAt stateFd task deleting
              case written of
                Left reason -> pure (Left reason)
                Right () -> completeDeletion rootFd stateFd task deleting
        _ -> pure (Left "state_changed")

recoverRetainedTaskAt :: FilePath -> Integer -> TaskId -> Text -> IO (Either String DeletionOutcome)
recoverRetainedTaskAt root expectedGeneration tid operator
  | T.toLower (taskIdText tid) `elem` ["state", "sessions"] = pure (Left "reserved task id")
  | expectedGeneration < 1 = pure (Left "generation must be positive")
  | otherwise = mask $ \restore -> do
      opened <- openRootFd root
      case opened of
        Left reason -> pure (Left (T.unpack reason))
        Right rootFd -> bracket (pure rootFd) closeFd $ \fd -> restore $ do
          statusResult <- try (getFdStatus fd) :: IO (Either IOException FileStatus)
          case statusResult of
            Left _ -> pure (Left "inspection_error")
            Right status
              | not (isDirectory status) -> pure (Left "workspace root is not a directory")
              | otherwise -> do
                  stateResult <- withDirAt fd "state" $ \stateHandle -> do
                    locked <- Resume.tryWithResumeTaskWriteLockAt stateHandle (Resume.resumePath root (taskIdText tid) <> ".lock") (taskIdText tid) $ do
                      current <- readRetentionRecordAt stateHandle tid
                      case current of
                        Left reason -> pure (Left reason)
                        Right Nothing -> pure (Left "retention_missing")
                        Right (Just record)
                          | retentionGeneration record /= expectedGeneration -> pure (Left "generation_mismatch")
                          | not (recoverableRetentionRecord record) -> pure (Left (T.unpack (exclusionReason record)))
                          | otherwise -> do
                              identity <- recoveryIdentityMatches stateHandle tid record
                              case identity of
                                Left reason -> pure (Left reason)
                                Right () -> recoveryDeletion fd stateHandle tid operator record
                    pure (either Left id locked)
                  pure $ case stateResult of
                    Left reason -> Left (T.unpack reason)
                    Right value -> value

recoveryIdentityMatches :: Fd -> TaskId -> RetentionRecord -> IO (Either String ())
recoveryIdentityMatches stateFd task record = do
  let raw = T.unpack (taskIdText task)
  launch <- readRegularFileAt stateFd (raw <> ".json")
  case launch of
    FileMissing -> pure (Left "identity_unknown")
    FileUnsafe _ -> pure (Left "state_unreadable")
    FileContent launchBytes _ ->
      case eitherDecodeStrict' launchBytes :: Either String LaunchRecord of
        Left _ -> pure (Left "invalid_state")
        Right launchRecordValue
          | launchTaskId launchRecordValue /= taskIdText task -> pure (Left "identity_launch_task")
          | launchGeneration launchRecordValue /= retentionGeneration record -> pure (Left "identity_launch_generation")
          | otherwise -> checkResume raw
  where
    checkResume raw = do
      resume <- readRegularFileAt stateFd (raw <> ".resume.json")
      pure $ case resume of
        FileMissing -> Left "identity_unknown"
        FileUnsafe _ -> Left "state_unreadable"
        FileContent resumeBytes _ ->
          case eitherDecodeStrict' resumeBytes >>= validateResumeState of
            Left _ -> Left "invalid_state"
            Right state
              | resumeCurrentGeneration state /= Just (retentionGeneration record) -> Left "identity_current_generation"
              | resumeStoppedGeneration state /= Just (retentionGeneration record) -> Left "identity_stopped_generation"
              | resumeStoppedAt state /= Just (retentionStoppedAt record) -> Left "identity_stopped_at"
              | resumeStopPending state /= Nothing -> Left "identity_busy"
              | not (Map.null (resumeClaims state)) -> Left "identity_busy"
              | not (Set.null (resumeFences state)) -> Left "identity_busy"
              | otherwise -> Right ()

recoveryDeletion :: Fd -> Fd -> TaskId -> Text -> RetentionRecord -> IO (Either String DeletionOutcome)
recoveryDeletion rootFd stateFd task operatorName record = do
  uid <- fromIntegral <$> getEffectiveUserID
  let original = case retentionOriginalFailure record of
        Just failure -> failure
        Nothing ->
          RetentionFailure
            { retentionFailureFinishedAt = fromMaybe (retentionStartedAt record) (retentionFinishedAt record)
            , retentionFailureOperator = retentionOperator record
            , retentionFailureOperatorUid = retentionOperatorUid record
            , retentionFailureError = retentionError record
            }
      deleting =
        record
          { retentionPhase = RetentionDeleting
          , retentionFinishedAt = Nothing
          , retentionOperator = operatorName
          , retentionError = Nothing
          , retentionOperatorUid = Just uid
          , retentionOriginalFailure = Just original
          }
      deletedPreview = deleting {retentionPhase = RetentionDeleted, retentionFinishedAt = Just (retentionStartedAt record)}
      failedPreview = deleting {retentionPhase = RetentionFailed, retentionFinishedAt = Just (retentionStartedAt record), retentionError = Just "delete_failed"}
  if not (all retentionRecordFitsWithHeadroom [deleting, deletedPreview, failedPreview])
    then pure (Left "state_too_large")
    else do
      written <- writeRetentionRecordAt stateFd task deleting
      case written of
        Left reason -> pure (Left reason)
        Right () -> completeDeletion rootFd stateFd task deleting

completeDeletion :: Fd -> Fd -> TaskId -> RetentionRecord -> IO (Either String DeletionOutcome)
completeDeletion rootFd stateFd task deleting = do
  let raw = T.unpack (taskIdText task)
  workspace <- SafeDelete.deleteTreeAt rootFd (BS8.pack raw)
  case workspace of
    Left _ -> failDeletion stateFd task deleting
    Right () -> do
      session <- withDirAt rootFd "sessions" $ \sessionsFd -> do
        deleted <- SafeDelete.deleteTreeAt sessionsFd (BS8.pack raw)
        case deleted of
          Left reason -> pure (Left reason)
          Right () -> do
            synced <- try (fileSynchronise sessionsFd) :: IO (Either IOException ())
            pure $ either (const (Left "delete_failed")) (const (Right ())) synced
      case session of
        Left "missing" -> deleteAttachmentsAndFinish
        Left _ -> failDeletion stateFd task deleting
        Right (Left _) -> failDeletion stateFd task deleting
        Right (Right ()) -> deleteAttachmentsAndFinish
  where
    deleteAttachmentsAndFinish = do
      helperResult <- deleteHelperAttachmentTask rootFd task
      case helperResult of
        Left _ -> failDeletion stateFd task deleting
        Right () -> do
          attachments <- deleteAttachmentTask task
          case attachments of
            Left _ -> failDeletion stateFd task deleting
            Right () -> finish
    finish = do
      synced <- try (fileSynchronise rootFd) :: IO (Either IOException ())
      case synced of
        Left _ -> failDeletion stateFd task deleting
        Right () -> do
          finishedAt <- getCurrentTime
          let deleted = deleting {retentionPhase = RetentionDeleted, retentionFinishedAt = Just finishedAt}
          result <- writeRetentionRecordAt stateFd task deleted
          pure $ either Left (const (Right (DeletionCompleted deleted))) result

deleteHelperAttachmentTask :: Fd -> TaskId -> IO (Either String ())
deleteHelperAttachmentTask rootFd task = do
  result <- withDirAt rootFd "attachments" $ \attachmentsFd -> do
    deleted <- SafeDelete.deleteTreeAt attachmentsFd (BS8.pack (T.unpack (taskIdText task)))
    case deleted of
      Left reason -> pure (Left reason)
      Right () -> do
        synced <- try (fileSynchronise attachmentsFd) :: IO (Either IOException ())
        pure $ either (const (Left "delete_failed")) (const (Right ())) synced
  pure $ case result of
    Left "missing" -> Right ()
    Left _ -> Left "delete_failed"
    Right (Left _) -> Left "delete_failed"
    Right (Right ()) -> Right ()

-- Delete the API canonical attachment directory for a task when configured.
deleteAttachmentTask :: TaskId -> IO (Either String ())
deleteAttachmentTask task = do
  configured <- lookupEnv "HOME_AGENTS_ATTACHMENT_ROOT"
  logRoot <- lookupEnv "HOME_AGENTS_LOG_ROOT"
  enabled <- lookupEnv "HOME_AGENTS_ATTACHMENTS_ENABLED"
  resolved <- case configured of
    Just root -> pure (Right (Just root))
    Nothing -> case logRoot of
      Just root | not (null root) -> pure (Right (Just (root </> "attachments")))
      _ -> case fmap (T.toLower . T.strip . T.pack) enabled of
        Just value | value `elem` ["1", "true", "yes"] -> pure (Left "delete_failed")
        _ -> pure (Right Nothing)
  case resolved of
    Left reason -> pure (Left reason)
    Right Nothing -> pure (Right ())
    Right (Just root) -> deleteAttachmentRoot task root

deleteAttachmentRoot :: TaskId -> FilePath -> IO (Either String ())
deleteAttachmentRoot task root = do
      statusResult <- try (getSymbolicLinkStatus root) :: IO (Either IOException FileStatus)
      case statusResult of
        Left err | isDoesNotExistError err -> pure (Right ())
        Left _ -> pure (Left "delete_failed")
        Right status
          | not (isDirectory status) || isSymbolicLink status -> pure (Left "delete_failed")
          | otherwise -> do
              locked <- try (withAttachmentWriteLockAt root deleteUnderLock) :: IO (Either IOException (Either String ()))
              pure (either (const (Left "delete_failed")) id locked)
  where
    deleteUnderLock rootFd = do
      deleted <- SafeDelete.deleteTreeAt rootFd (BS8.pack (T.unpack (taskIdText task)))
      case deleted of
        Left _ -> pure (Left "delete_failed")
        Right () -> do
          historyResult <- withDirAt rootFd ".history" $ \historyFd -> do
            markerResult <- SafeDelete.deleteFileAt historyFd (BS8.pack (T.unpack (taskIdText task)))
            case markerResult of
              Right () -> fileSynchronise historyFd
              Left _ -> pure ()
            pure markerResult
          case historyResult of
            Left "missing" -> finishAttachmentSync rootFd
            Left _ -> pure (Left "delete_failed")
            Right (Left _) -> pure (Left "delete_failed")
            Right (Right ()) -> finishAttachmentSync rootFd

finishAttachmentSync :: Fd -> IO (Either String ())
finishAttachmentSync fd = do
  synced <- try (fileSynchronise fd) :: IO (Either IOException ())
  pure (either (const (Left "delete_failed")) (const (Right ())) synced)

failDeletion :: Fd -> TaskId -> RetentionRecord -> IO (Either String DeletionOutcome)
failDeletion stateFd task deleting = do
  finishedAt <- getCurrentTime
  let failed = deleting {retentionPhase = RetentionFailed, retentionFinishedAt = Just finishedAt, retentionError = Just "delete_failed"}
  result <- writeRetentionRecordAt stateFd task failed
  pure $ either Left (const (Right (DeletionFailed failed))) result

retentionExclusion :: Text -> Bool
retentionExclusion reason =
  reason `elem` ["deletion_in_progress", "deletion_recorded", "deletion_failed"]

cleanupCandidateMatches :: CleanupItem -> CleanupItem -> Bool
cleanupCandidateMatches first second =
  cleanupStatus second == CleanupCandidate
    && cleanupGeneration second == cleanupGeneration first
    && cleanupStateModified second == cleanupStateModified first

type StateIdentity = (DeviceID, FileID)

inspectTaskWithRevalidation :: IO () -> IO () -> FilePath -> Fd -> UTCTime -> Int -> TaskId -> IO (CleanupItem, Bool)
inspectTaskWithRevalidation beforeLock underLock root rootFd now ttlDays tid = do
  (first, firstError, initialIdentity) <- inspectTaskInitial rootFd now ttlDays tid
  case cleanupStatus first of
    CleanupCandidate -> case initialIdentity of
      Nothing -> pure (excluded tid (cleanupGeneration first) (cleanupStateModified first) "state_changed" True)
      Just initialState -> do
        beforeLock
        result <- withDirAt rootFd "state" $ \stateFd -> do
          sameInitial <- sameStateIdentity initialState stateFd
          if not sameInitial
            then pure (excluded tid (cleanupGeneration first) (cleanupStateModified first) "state_changed" True)
            else do
              let revalidate = do
                    underLock
                    second <- inspectTaskWithState rootFd stateFd now ttlDays tid
                    case cleanupStatus (fst second) of
                      CleanupCandidate -> do
                        sameState <- sameStateDirectory rootFd stateFd
                        pure $ if sameState
                          then second
                          else excluded tid (cleanupGeneration (fst second)) (cleanupStateModified (fst second)) "state_changed" True
                      _ -> pure second
              locked <- Resume.tryWithResumeTaskReadLockAt stateFd (Resume.resumePath root (taskIdText tid) <> ".lock") (taskIdText tid) revalidate
              case locked of
                Left reason -> pure (excluded tid (cleanupGeneration first) (cleanupStateModified first) (T.pack reason) True)
                Right second@(item, _)
                  | cleanupCandidateMatches first item -> pure second
                  | otherwise ->
                      case cleanupStatus item of
                        CleanupCandidate -> pure (excluded tid (cleanupGeneration item) (cleanupStateModified item) "state_changed" True)
                        CleanupExcluded reason
                          | retentionExclusion reason -> pure second
                          | otherwise -> pure (excluded tid (cleanupGeneration item) (cleanupStateModified item) "state_changed" True)
        pure $ case result of
          Left reason -> excluded tid (cleanupGeneration first) (cleanupStateModified first) reason True
          Right value -> value
    _ -> pure (first, firstError)

inspectTaskInitial :: Fd -> UTCTime -> Int -> TaskId -> IO (CleanupItem, Bool, Maybe StateIdentity)
inspectTaskInitial rootFd now ttlDays tid = do
  retention <- inspectRetention rootFd tid
  case retention of
    Just (item, hadError) -> pure (item, hadError, Nothing)
    Nothing -> inspectTaskInitialWithoutRetention rootFd now ttlDays tid

inspectTaskInitialWithoutRetention :: Fd -> UTCTime -> Int -> TaskId -> IO (CleanupItem, Bool, Maybe StateIdentity)
inspectTaskInitialWithoutRetention rootFd now ttlDays tid = do
  let raw = T.unpack (taskIdText tid)
  result <- withDirAt rootFd raw $ const $ do
    stateResult <- withDirAt rootFd "state" $ \stateFd -> do
      identity <- stateIdentity stateFd
      value <- inspectTaskStateFrom rootFd stateFd now ttlDays tid
      pure (value, identity)
    pure $ case stateResult of
      Left reason -> (excluded tid Nothing Nothing reason True, Nothing)
      Right (value, identity) -> (value, Just identity)
  pure $ case result of
    Left "missing" -> let (item, err) = excluded tid Nothing Nothing "workspace_missing" False in (item, err, Nothing)
    Left reason -> let (item, err) = excluded tid Nothing Nothing reason True in (item, err, Nothing)
    Right (value, identity) -> (fst value, snd value, identity)

inspectTaskWithState :: Fd -> Fd -> UTCTime -> Int -> TaskId -> IO (CleanupItem, Bool)
inspectTaskWithState rootFd stateFd now ttlDays tid = do
  retention <- inspectRetentionAt stateFd tid
  case retention of
    Just item -> pure item
    Nothing -> inspectWorkspace rootFd tid (inspectTaskStateFrom rootFd stateFd now ttlDays tid)

inspectWorkspace :: Fd -> TaskId -> IO (CleanupItem, Bool) -> IO (CleanupItem, Bool)
inspectWorkspace rootFd tid action = do
  let raw = T.unpack (taskIdText tid)
  result <- withDirAt rootFd raw (const action)
  pure $ case result of
    Left "missing" -> excluded tid Nothing Nothing "workspace_missing" False
    Left reason -> excluded tid Nothing Nothing reason True
    Right value -> value

inspectTaskStateFrom :: Fd -> Fd -> UTCTime -> Int -> TaskId -> IO (CleanupItem, Bool)
inspectTaskStateFrom rootFd stateFd now ttlDays tid = do
  retention <- inspectRetentionAt stateFd tid
  case retention of
    Just item -> pure item
    Nothing -> inspectLaunchRecord rootFd stateFd now ttlDays tid

inspectLaunchRecord :: Fd -> Fd -> UTCTime -> Int -> TaskId -> IO (CleanupItem, Bool)
inspectLaunchRecord rootFd stateFd now ttlDays tid = do
  let raw = T.unpack (taskIdText tid)
  launch <- readRegularFileAt stateFd (raw <> ".json")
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

inspectRetention :: Fd -> TaskId -> IO (Maybe (CleanupItem, Bool))
inspectRetention rootFd tid = do
  result <- withDirAt rootFd "state" $ \stateFd -> inspectRetentionAt stateFd tid
  pure $ case result of
    Right value -> value
    Left "missing" -> Nothing
    Left reason -> Just (excluded tid Nothing Nothing reason True)

inspectRetentionAt :: Fd -> TaskId -> IO (Maybe (CleanupItem, Bool))
inspectRetentionAt stateFd tid = do
  retention <- readRetentionRecordAt stateFd tid
  pure $ case retention of
    Left reason -> Just (excluded tid Nothing Nothing (T.pack reason) True)
    Right Nothing -> Nothing
    Right (Just record) ->
      Just (excluded tid (Just (retentionGeneration record)) Nothing (exclusionReason record) False)

stateIdentity :: Fd -> IO StateIdentity
stateIdentity fd = do
  status <- getFdStatus fd
  pure (deviceID status, fileID status)

sameStateIdentity :: StateIdentity -> Fd -> IO Bool
sameStateIdentity identity fd = (== identity) <$> stateIdentity fd

sameStateDirectory :: Fd -> Fd -> IO Bool
sameStateDirectory rootFd stateFd = do
  result <- withDirAt rootFd "state" $ \currentFd -> do
    kept <- getFdStatus stateFd
    current <- getFdStatus currentFd
    pure (fileID kept == fileID current && deviceID kept == deviceID current)
  pure $ case result of
    Right True -> True
    _ -> False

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
    then pure (excluded tid (Just generation) (resumeStoppedAt resumeState) "stop_pending" False)
    else if not (Map.null (resumeClaims resumeState))
      then pure (excluded tid (Just generation) (resumeStoppedAt resumeState) "claim_present" False)
      else if not (Set.null (resumeFences resumeState))
        then pure (excluded tid (Just generation) (resumeStoppedAt resumeState) "fence_present" False)
        else if resumeStoppedGeneration resumeState /= Just generation || resumeCurrentGeneration resumeState /= Just generation
          then pure (excluded tid (Just generation) (resumeStoppedAt resumeState) "not_stopped" False)
          else case resumeStoppedAt resumeState of
            Nothing -> pure (excluded tid (Just generation) Nothing "missing_evidence" True)
            Just stoppedAt -> do
              session <- inspectSessionDirectory rootFd tid
              case session of
                Left reason -> pure (excluded tid (Just generation) (Just stoppedAt) reason True)
                Right () -> do
                  launchAgain <- readRegularFileAt stateFd (T.unpack (taskIdText tid) <> ".json")
                  resumeAgain <- readRegularFileAt stateFd (T.unpack (taskIdText tid) <> ".resume.json")
                  if sameFile launchBytes launchModified launchAgain && sameFile resumeBytes resumeModified resumeAgain
                    then pure (ageDecision now ttlDays tid generation stoppedAt)
                    else pure (excluded tid (Just generation) (Just stoppedAt) "state_changed" True)
  where
    inspectSessionDirectory parent task = do
      result <- withDirAt parent "sessions" $ \sessionsFd ->
        withDirAt sessionsFd (T.unpack (taskIdText task)) (const (pure ()))
      pure $ case result of
        Left "missing" -> Left "session_missing"
        Left reason -> Left reason
        Right inner -> case inner of
          Left "missing" -> Left "session_missing"
          Left reason -> Left reason
          Right () -> Right ()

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

listDirectoryAt :: Fd -> FilePath -> IO (Either String [FilePath])
listDirectoryAt fd root
  -- macOS fdesc does not support directory streams; the helper is Linux-only.
  | os == "darwin" = listPath root
  | otherwise = listPath ("/proc/self/fd/" <> show fd)
  where
    listPath path = do
      result <- mask $ \restore -> try (bracket (PosixDirectory.openDirStream path) PosixDirectory.closeDirStream (\stream -> restore (go stream []))) :: IO (Either IOException [FilePath])
      pure $ case result of
        Left _ -> Left "cannot list workspace root"
        Right names -> Right names
    go stream names = do
      entry <- PosixDirectory.readDirStreamMaybe stream
      case entry of
        Nothing -> pure (reverse names)
        Just name
          | name == "." || name == ".." -> go stream names
          | otherwise -> go stream (name : names)

openRootFd :: FilePath -> IO (Either Text Fd)
openRootFd path = mask $ \_ ->
  if not (isAbsolute path)
    then pure (Left "workspace root is not absolute")
    else if any (\part -> part == "." || part == "..") (splitDirectories path)
    then pure (Left "workspace root contains a relative component")
    else do
      opened <- try (openFd "/" ReadOnly rootFlags) :: IO (Either IOException Fd)
      case opened of
        Left _ -> pure (Left "workspace root is not a safe directory")
        Right rootFd -> walk rootFd (filter (/= "/") (splitDirectories path))
  where
    walk fd [] = do
      statusResult <- try (getFdStatus fd) :: IO (Either IOException FileStatus)
      case statusResult of
        Left _ -> closeFd fd >> pure (Left "inspection_error")
        Right status ->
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

withDirAt :: Fd -> FilePath -> (Fd -> IO a) -> IO (Either Text a)
withDirAt parent name action = mask $ \restore -> do
  opened <- openDirAt parent name
  case opened of
    Left reason -> pure (Left reason)
    Right fd -> bracket (pure fd) closeFd (\_ -> Right <$> restore (action fd))

openDirAt :: Fd -> FilePath -> IO (Either Text Fd)
openDirAt parent name = mask $ \_ -> do
  opened <- try (openFdAt (Just parent) name ReadOnly rootFlags) :: IO (Either IOException Fd)
  case opened of
    Left err
      | isDoesNotExistError err -> pure (Left "missing")
      | otherwise -> pure (Left "inspection_error")
    Right fd -> do
      statusResult <- try (getFdStatus fd) :: IO (Either IOException FileStatus)
      case statusResult of
        Left _ -> closeFd fd >> pure (Left "inspection_error")
        Right status ->
          if isDirectory status && not (isSymbolicLink status)
            then pure (Right fd)
            else closeFd fd >> pure (Left "unsafe_file_type")

readRegularFileAt :: Fd -> FilePath -> IO FileRead
readRegularFileAt parent name = mask $ \restore -> do
  opened <- try (openFdAt (Just parent) name ReadOnly fileFlags) :: IO (Either IOException Fd)
  case opened of
    Left err
      | isDoesNotExistError err -> pure FileMissing
      | otherwise -> pure (FileUnsafe "inspection_error")
    Right fd -> do
      statusResult <- try (getFdStatus fd) :: IO (Either IOException FileStatus)
      case statusResult of
        Left _ -> closeFd fd >> pure (FileUnsafe "inspection_error")
        Right status ->
          if not (isRegularFile status)
            then closeFd fd >> pure (FileUnsafe "unsafe_file_type")
            else if fileSize status > fromIntegral maxStateBytes
              then closeFd fd >> pure (FileUnsafe "state_too_large")
              else do
                handle <- fdToHandle fd `onException` closeFd fd
                bytes <- bracket (pure handle) hClose (\h -> restore (BS.hGet h (maxStateBytes + 1)))
                if BS.length bytes > maxStateBytes
                  then pure (FileUnsafe "state_too_large")
                  else pure (FileContent bytes (posixSecondsToUTCTime (modificationTimeHiRes status)))

probeFileAt :: Fd -> FilePath -> IO (Either Text Bool)
probeFileAt parent name = mask $ \_ -> do
  opened <- try (openFdAt (Just parent) name ReadOnly fileFlags) :: IO (Either IOException Fd)
  case opened of
    Left err
      | isDoesNotExistError err -> pure (Right False)
      | otherwise -> pure (Left "inspection_error")
    Right fd -> do
      statusResult <- try (getFdStatus fd) :: IO (Either IOException FileStatus)
      case statusResult of
        Left _ -> closeFd fd >> pure (Left "inspection_error")
        Right status -> do
          closeFd fd
          pure $ if isRegularFile status then Right True else Left "unsafe_file_type"
