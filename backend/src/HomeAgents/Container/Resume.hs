{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.Container.Resume
  ( ClaimPhase (..)
  , ResumeClaim (..)
  , ResumeState (..)
  , emptyResumeState
  , ResumeError (..)
  , FenceDecision (..)
  , beginStop
  , stopVerifiedAt
  , claimResume
  , markStarted
  , fenceResume
  , transitionResumeState
  , transitionResumeStateWith
  , transitionResumeStateIO
  , transitionResumeStateIOGuarded
  , removeResumeState
  , removeResumeStateLocked
  , retainsGeneration
  , blocksDestroy
  , withResumeTaskLock
  , tryWithResumeTaskReadLockAt
  , tryWithResumeTaskWriteLockAt
  , resumePath
  , launchMarkerPath
  , hasLaunchMarker
  , writeLaunchMarker
  , removeLaunchMarker
  , readResumeState
  , validateResumeState
  ) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (MVar, modifyMVar, newMVar, putMVar, tryTakeMVar, withMVar)
import Control.Exception (IOException, bracket, catch, finally, mask, onException, try)
import Data.Aeson (FromJSON, ToJSON, eitherDecodeStrict', encode)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text, unpack)
import Data.Time.Clock (UTCTime)
import GHC.Generics (Generic)
import HomeAgents.Container.State (ensureStateDirectory)
import System.Directory (doesFileExist, removeFile, renameFile)
import System.FilePath (takeFileName, (</>))
import System.IO (SeekMode (AbsoluteSeek), hClose, hFlush)
import System.IO.Error (ioeGetErrorType, isDoesNotExistError)
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.Files (FileStatus, deviceID, fileID, getFdStatus, isRegularFile)
import System.Posix.Types (DeviceID, Fd, FileID)
import System.Posix.Unistd (fileSynchronise)
import GHC.IO.Exception (IOErrorType (InvalidArgument, PermissionDenied, ResourceExhausted))
import System.Posix.IO
  ( LockRequest (ReadLock, WriteLock)
  , OpenFileFlags (cloexec, creat, directory, nofollow, nonBlock, trunc)
  , OpenMode (ReadOnly, ReadWrite, WriteOnly)
  , closeFd
  , defaultFileFlags
  , fdToHandle
  , openFd
  , openFdAt
  , setLock
  )

data ClaimPhase = Claimed | Started
  deriving (Eq, Show, Generic)

instance ToJSON ClaimPhase
instance FromJSON ClaimPhase

data ResumeClaim = ResumeClaim
  { claimAttempt :: Text
  , claimPhase :: ClaimPhase
  , claimStoppedGeneration :: Integer
  , claimNewGeneration :: Integer
  }
  deriving (Eq, Show, Generic)

instance ToJSON ResumeClaim
instance FromJSON ResumeClaim

data ResumeState = ResumeState
  { resumeCurrentGeneration :: Maybe Integer
  , resumeStoppedGeneration :: Maybe Integer
  , resumeStopPending :: Maybe Integer
  , resumeStoppedAt :: Maybe UTCTime
  , resumeClaims :: Map Text ResumeClaim
  , resumeFences :: Set Text
  }
  deriving (Eq, Show, Generic)

instance ToJSON ResumeState
instance FromJSON ResumeState

emptyResumeState :: ResumeState
emptyResumeState = ResumeState Nothing Nothing Nothing Nothing Map.empty Set.empty

data ResumeError
  = ResumeNotStopped
  | ResumeGenerationMismatch
  | ResumeStaleGeneration
  | ResumeFenced
  | ResumeAlreadyClaimed
  | ResumeAlreadyStarted
  | ResumeClaimActive
  | ResumeStartBeforeClaim
  | ResumeStartGenerationMismatch
  | ResumeStopPending
  deriving (Eq, Show)

data FenceDecision
  = FenceObserved ClaimPhase
  | FenceInstalled
  deriving (Eq, Show)

beginStop :: Integer -> ResumeState -> Either ResumeError ResumeState
beginStop generation state
  | generation < 1 = Left ResumeGenerationMismatch
  | Just pending <- resumeStopPending state
  , pending /= generation = Left ResumeStopPending
  | any ((== Claimed) . claimPhase) (Map.elems (resumeClaims state)) = Left ResumeClaimActive
  | Just current <- resumeCurrentGeneration state
  , generation /= current = Left ResumeStaleGeneration
  | otherwise = Right state
      { resumeStopPending = Just generation
      , resumeStoppedAt = if resumeStoppedGeneration state == Just generation then resumeStoppedAt state else Nothing
      }

stopVerifiedAt :: UTCTime -> Integer -> ResumeState -> Either ResumeError ResumeState
stopVerifiedAt now = stopVerifiedWith (Just now)

stopVerifiedWith :: Maybe UTCTime -> Integer -> ResumeState -> Either ResumeError ResumeState
stopVerifiedWith stoppedAt generation state
  | generation < 1 = Left ResumeGenerationMismatch
  | Just pending <- resumeStopPending state
  , pending /= generation = Left ResumeStopPending
  | any ((== Claimed) . claimPhase) (Map.elems (resumeClaims state)) = Left ResumeClaimActive
  | Just current <- resumeCurrentGeneration state
  , generation /= current = Left ResumeStaleGeneration
  | otherwise =
      Right
        state
          { resumeCurrentGeneration = Just generation
          , resumeStoppedGeneration = Just generation
          , resumeStopPending = Nothing
          , resumeStoppedAt = case resumeStoppedAt state of
              Just existing
                | resumeStoppedGeneration state == Just generation -> Just existing
              _ -> stoppedAt
          }

claimResume :: Text -> Integer -> ResumeState -> Either ResumeError ResumeState
claimResume attempt expected state
  | resumeStopPending state /= Nothing = Left ResumeStopPending
  | Just existing <- Map.lookup attempt (resumeClaims state) =
      Left (if claimPhase existing == Started then ResumeAlreadyStarted else ResumeAlreadyClaimed)
  | Set.member attempt (resumeFences state) = Left ResumeFenced
  | any ((== Claimed) . claimPhase) (Map.elems (resumeClaims state)) = Left ResumeAlreadyClaimed
  | otherwise =
      case resumeStoppedGeneration state of
        Nothing -> Left ResumeNotStopped
        Just stopped
          | stopped /= expected -> Left ResumeGenerationMismatch
          | otherwise ->
              let claim =
                    ResumeClaim
                      { claimAttempt = attempt
                      , claimPhase = Claimed
                      , claimStoppedGeneration = stopped
                      , claimNewGeneration = stopped + 1
                      }
               in Right
                    state
                      { resumeCurrentGeneration = Just (stopped + 1)
                      , resumeStoppedGeneration = Nothing
                      , resumeStoppedAt = Nothing
                      , resumeClaims = Map.insert attempt claim (resumeClaims state)
                      }

markStarted :: Text -> Integer -> ResumeState -> Either ResumeError ResumeState
markStarted attempt generation state =
  case Map.lookup attempt (resumeClaims state) of
    Nothing -> Left ResumeStartBeforeClaim
    Just claim
      | claimPhase claim == Started -> Left ResumeAlreadyStarted
      | claimNewGeneration claim /= generation -> Left ResumeStartGenerationMismatch
      | otherwise ->
          Right
            state
              { resumeClaims =
                  Map.insert attempt (claim {claimPhase = Started}) (resumeClaims state)
              }

fenceResume :: Text -> ResumeState -> (FenceDecision, ResumeState)
fenceResume attempt state =
  case Map.lookup attempt (resumeClaims state) of
    Just claim -> (FenceObserved (claimPhase claim), state)
    Nothing ->
      ( FenceInstalled
      , state {resumeFences = Set.insert attempt (resumeFences state)}
      )

transitionResumeState :: FilePath -> Text -> (ResumeState -> (a, ResumeState)) -> IO (Either String a)
transitionResumeState root taskId = transitionResumeStateWith root taskId (pure ())

transitionResumeStateWith :: FilePath -> Text -> IO () -> (ResumeState -> (a, ResumeState)) -> IO (Either String a)
transitionResumeStateWith root taskId onContention step =
  transitionResumeStateIOWith root taskId onContention $ \state -> pure (Right (step state))

transitionResumeStateIO :: FilePath -> Text -> (ResumeState -> IO (Either String (a, ResumeState))) -> IO (Either String a)
transitionResumeStateIO root taskId = transitionResumeStateIOWith root taskId (pure ())

transitionResumeStateIOGuarded :: FilePath -> Text -> IO (Either String ()) -> (ResumeState -> IO (Either String (a, ResumeState))) -> IO (Either String a)
transitionResumeStateIOGuarded root taskId guard = transitionResumeStateIOWithGuard root taskId (pure ()) guard

transitionResumeStateIOWithGuard :: FilePath -> Text -> IO () -> IO (Either String ()) -> (ResumeState -> IO (Either String (a, ResumeState))) -> IO (Either String a)
transitionResumeStateIOWithGuard root taskId onContention guard step =
  withResumeTaskLockWith root taskId onContention $ do
    checked <- guard
    case checked of
      Left reason -> pure (Left reason)
      Right () -> transitionUnderLock root taskId step

transitionResumeStateIOWith :: FilePath -> Text -> IO () -> (ResumeState -> IO (Either String (a, ResumeState))) -> IO (Either String a)
transitionResumeStateIOWith root taskId onContention step =
  withResumeTaskLockWith root taskId onContention $ transitionUnderLock root taskId step

transitionUnderLock :: FilePath -> Text -> (ResumeState -> IO (Either String (a, ResumeState))) -> IO (Either String a)
transitionUnderLock root taskId step = do
    current <- readResumeState root taskId
    case current of
      Left _ -> pure (Left "resume_state_unreadable")
      Right state -> do
        stepped <- step state
        case stepped of
          Left err -> pure (Left err)
          Right (result, next) ->
            case validateResumeState next of
              Left err -> pure (Left err)
              Right valid ->
                if valid == state
                  then syncResumeDirectories root >> pure (Right result)
                  else writeResumeState root taskId valid >> pure (Right result)

retainsGeneration :: Integer -> ResumeState -> Bool
retainsGeneration generation state =
  maybe False (>= generation) (resumeCurrentGeneration state)
    || resumeStoppedGeneration state == Just generation
    || resumeStopPending state /= Nothing
    || not (Map.null (resumeClaims state))
    || not (Set.null (resumeFences state))

blocksDestroy :: ResumeState -> Bool
blocksDestroy state =
  resumeStopPending state /= Nothing
    || not (Map.null (resumeClaims state))
    || not (Set.null (resumeFences state))

removeResumeState :: FilePath -> Text -> IO ()
removeResumeState root taskId = do
  exists <- doesFileExist (resumePath root taskId)
  if not exists
    then pure ()
    else withResumeTaskLock root taskId (removeResumeStateLocked root taskId)

removeResumeStateLocked :: FilePath -> Text -> IO ()
removeResumeStateLocked root taskId = do
  result <- try (removeFile (resumePath root taskId)) :: IO (Either IOException ())
  case result of
    Left err | not (isDoesNotExistError err) -> ioError err
    _ -> syncResumeDirectories root
  removeLaunchMarker root taskId

launchMarkerPath :: FilePath -> Text -> FilePath
launchMarkerPath root taskId = root </> "state" </> (unpack taskId <> ".resume-launch")

hasLaunchMarker :: FilePath -> Text -> IO Bool
hasLaunchMarker root taskId = doesFileExist (launchMarkerPath root taskId)

writeLaunchMarker :: FilePath -> Text -> IO ()
writeLaunchMarker root taskId = do
  ensureStateDirectory root
  let path = launchMarkerPath root taskId
      temporary = path <> ".tmp"
  bracket
    (openFd temporary WriteOnly defaultFileFlags {creat = Just 0o600, trunc = True})
    closeFd
    fileSynchronise
  renameFile temporary path
  syncResumeDirectories root

removeLaunchMarker :: FilePath -> Text -> IO ()
removeLaunchMarker root taskId = do
  result <- try (removeFile (launchMarkerPath root taskId)) :: IO (Either IOException ())
  case result of
    Left err | not (isDoesNotExistError err) -> ioError err
    _ -> pure ()

{-# NOINLINE resumeLocks #-}
type ResumeLockKey = (DeviceID, FileID, FilePath)

resumeLocks :: MVar (Map ResumeLockKey (MVar ()))
resumeLocks = unsafePerformIO (newMVar Map.empty)

tryWithResumeTaskReadLockAt :: Fd -> FilePath -> Text -> IO a -> IO (Either String a)
tryWithResumeTaskReadLockAt = tryWithResumeTaskLockAt ReadOnly ReadLock

tryWithResumeTaskWriteLockAt :: Fd -> FilePath -> Text -> IO a -> IO (Either String a)
tryWithResumeTaskWriteLockAt = tryWithResumeTaskLockAt ReadWrite WriteLock

tryWithResumeTaskLockAt :: OpenMode -> LockRequest -> Fd -> FilePath -> Text -> IO a -> IO (Either String a)
tryWithResumeTaskLockAt mode request stateFd key _taskId action = mask $ \restore -> do
  identityResult <- try (getFdStatus stateFd) :: IO (Either IOException FileStatus)
  case identityResult of
    Left _ -> pure (Left "lock_error")
    Right identity -> do
      let lockKey = (deviceID identity, fileID identity, takeFileName key)
      gate <- modifyMVar resumeLocks $ \locks ->
        case Map.lookup lockKey locks of
          Just value -> pure (locks, value)
          Nothing -> do
            value <- newMVar ()
            pure (Map.insert lockKey value locks, value)
      taken <- tryTakeMVar gate
      case taken of
        Nothing -> pure (Left "lock_busy")
        Just () -> restore lockFile `finally` putMVar gate ()
  where
    lockFile = mask $ \restore -> do
      opened <- try (openFdAt (Just stateFd) (takeFileName key) mode defaultFileFlags {nofollow = True, cloexec = True, nonBlock = True}) :: IO (Either IOException Fd)
      case opened of
        Left err
          | isDoesNotExistError err -> pure (Left "lock_missing")
          | ioeGetErrorType err == InvalidArgument -> pure (Left "lock_unsafe")
          | otherwise -> pure (Left "lock_error")
        Right fd -> do
          statusResult <- try (getFdStatus fd) :: IO (Either IOException FileStatus)
          case statusResult of
            Left _ -> closeFd fd >> pure (Left "lock_error")
            Right status
              | not (isRegularFile status) -> closeFd fd >> pure (Left "lock_unsafe")
            Right _ -> do
              locked <- try (setLock fd (request, AbsoluteSeek, 0, 0)) :: IO (Either IOException ())
              case locked of
                Left err -> closeFd fd >> pure (Left (if isLockConflict err then "lock_busy" else "lock_error"))
                Right () -> restore (Right <$> action) `finally` closeFd fd

withResumeTaskLock :: FilePath -> Text -> IO a -> IO a
withResumeTaskLock root taskId = withResumeTaskLockWith root taskId (pure ())

withResumeTaskLockWith :: FilePath -> Text -> IO () -> IO a -> IO a
withResumeTaskLockWith root taskId onContention action = do
  ensureStateDirectory root
  bracket (openFd (root </> "state") ReadOnly defaultFileFlags {directory = True, nofollow = True}) closeFd $ \stateFd -> do
    stateStatus <- getFdStatus stateFd
    let path = resumePath root taskId <> ".lock"
        lockName = takeFileName path
        lockKey = (deviceID stateStatus, fileID stateStatus, lockName)
    gate <- modifyMVar resumeLocks $ \locks ->
      case Map.lookup lockKey locks of
        Just value -> pure (locks, value)
        Nothing -> do
          value <- newMVar ()
          pure (Map.insert lockKey value locks, value)
    withMVar gate $ \_ ->
      bracket (acquire stateFd lockName) release (const action)
  where
    acquire stateFd lockName = do
      fd <- openFdAt (Just stateFd) lockName ReadWrite defaultFileFlags {creat = Just 0o600, nofollow = True, cloexec = True, nonBlock = True}
      status <- getFdStatus fd `onException` closeFd fd
      if not (isRegularFile status)
        then closeFd fd >> ioError (userError "lock file is not regular")
        else do
          acquireLockWith fd onContention `onException` closeFd fd
          pure fd
    release = closeFd

acquireLockWith :: Fd -> IO () -> IO ()
acquireLockWith fd onContention =
  setLock fd (WriteLock, AbsoluteSeek, 0, 0)
    `catch` \err ->
      if isLockConflict err
        then onContention >> threadDelay 10000 >> acquireLockWith fd onContention
        else ioError err

isLockConflict :: IOException -> Bool
isLockConflict err = ioeGetErrorType err `elem` [ResourceExhausted, PermissionDenied]

resumePath :: FilePath -> Text -> FilePath
resumePath root taskId = root </> "state" </> (unpack taskId <> ".resume.json")

readResumeState :: FilePath -> Text -> IO (Either String ResumeState)
readResumeState root taskId = do
  let path = resumePath root taskId
  bytes <- try (BS.readFile path) :: IO (Either IOException BS.ByteString)
  pure $ case bytes of
    Left err
      | isDoesNotExistError err -> Right emptyResumeState
      | otherwise -> Left (show err)
    Right value -> eitherDecodeStrict' value >>= validateResumeState

validateResumeState :: ResumeState -> Either String ResumeState
validateResumeState state
  | maybe False (< 1) current = Left "invalid current generation"
  | not stoppedValid = Left "invalid stopped generation"
  | not stoppedAtValid = Left "invalid stopped timestamp"
  | not currentSuccessor = Left "current generation has no claim"
  | not pendingValid = Left "invalid pending stop"
  | not claimsValid = Left "invalid resume claim"
  | not (Set.null (Set.intersection (resumeFences state) (Map.keysSet (resumeClaims state)))) =
      Left "fenced attempt has a resume claim"
  | otherwise = Right state
  where
    current = resumeCurrentGeneration state
    stopped = resumeStoppedGeneration state
    pendingValid = case resumeStopPending state of
      Nothing -> True
      Just generation -> generation >= 1 && maybe True (== generation) current
    stoppedValid = case stopped of
      Nothing -> True
      Just generation -> generation >= 1 && current == Just generation
    stoppedAtValid = maybe True (const (stopped /= Nothing)) (resumeStoppedAt state)
    currentSuccessor = case current of
      Nothing -> Map.null (resumeClaims state)
      Just generation ->
        stopped == Just generation
          || any ((== generation) . claimNewGeneration) (Map.elems (resumeClaims state))
    claimsValid = all validClaim (Map.toList (resumeClaims state)) && uniqueStopped
    uniqueStopped = length stoppedGenerations == Set.size (Set.fromList stoppedGenerations)
    stoppedGenerations = map claimStoppedGeneration (Map.elems (resumeClaims state))
    validClaim (key, claim) =
      claimAttempt claim == key
        && claimStoppedGeneration claim >= 1
        && claimNewGeneration claim == claimStoppedGeneration claim + 1
        && maybe False (>= claimNewGeneration claim) current
        && case claimPhase claim of
          Claimed -> current == Just (claimNewGeneration claim) && stopped == Nothing
          Started -> True

syncDirectory :: FilePath -> IO ()
syncDirectory path =
  bracket
    (openFd path ReadOnly defaultFileFlags {directory = True})
    closeFd
    fileSynchronise

writeResumeState :: FilePath -> Text -> ResumeState -> IO ()
writeResumeState root taskId state = do
  ensureStateDirectory root
  bracket acquire release $ \(fd, handle) -> do
    BS.hPut handle (BL.toStrict (encode state))
    hFlush handle
    fileSynchronise fd
  renameFile temporary path
  syncResumeDirectories root
  where
    path = resumePath root taskId
    temporary = path <> ".tmp"
    acquire = do
      fd <- openFd temporary WriteOnly defaultFileFlags {creat = Just 0o600, trunc = True}
      handle <- fdToHandle fd `onException` closeFd fd
      pure (fd, handle)
    release (_, handle) = hClose handle

syncResumeDirectories :: FilePath -> IO ()
syncResumeDirectories root = syncDirectory (root </> "state") >> syncDirectory root
