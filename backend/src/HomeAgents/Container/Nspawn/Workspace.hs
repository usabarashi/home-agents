{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module HomeAgents.Container.Nspawn.Workspace where

import Control.Exception (Exception, IOException, SomeException, bracket, catch, finally, throwIO, try)
import Control.Monad (forM_, void, when)
import Data.Bits ((.&.))
import Data.List (intercalate, isPrefixOf)
import qualified Data.Set as Set
import qualified Data.Text as T
import Data.Word (Word64)
import Foreign.C (CString)
import Foreign.C.Error (throwErrnoIfMinus1_)
import Foreign.C.String (peekCString, withCString)
import Foreign.C.Types (CInt (..), CUInt (..))

import Foreign.Ptr (FunPtr, freeHaskellFunPtr)
import HomeAgents.Container.Nspawn.Attachments (attachmentTaskDirectory)
import HomeAgents.Container.Nspawn.Types
import qualified HomeAgents.Container.State as State
import qualified HomeAgents.Container.Resume as Resume
import HomeAgents.Types (AttemptId, TaskId, taskIdText)
import System.Directory (canonicalizePath, createDirectory, createDirectoryIfMissing, doesDirectoryExist, listDirectory, removeDirectory, removeDirectoryRecursive, removeFile)
import System.FilePath ((</>), isAbsolute, splitDirectories, takeDirectory, takeFileName)
import System.IO.Error (isAlreadyExistsError, isDoesNotExistError)
import System.Posix.Files (FileStatus, deviceID, fileMode, fileOwner, getFdStatus, getSymbolicLinkStatus, isDirectory, isRegularFile, isSymbolicLink, setFdMode, setFileMode, setOwnerAndGroup)
import System.Posix.IO (OpenFileFlags (..), OpenMode (ReadOnly), closeFd, defaultFileFlags, openFd, openFdAt)
import System.Posix.Types (CGid, CMode (..), CUid, DeviceID, Fd (..))
import System.Posix.User (getEffectiveUserID)
import System.Posix.Unistd (fileSynchronise)

foreign import ccall unsafe "mkdirat" c_mkdirat :: CInt -> CString -> CMode -> IO CInt

type ChownHook = CString -> IO ()

foreign import ccall unsafe "home_agents_chown_tree_fd"
  c_chown_tree_fd :: CInt -> CUInt -> CUInt -> IO CInt

foreign import ccall safe "home_agents_chown_tree_fd_hook"
  c_chown_tree_fd_hook :: CInt -> CUInt -> CUInt -> FunPtr ChownHook -> IO CInt

foreign import ccall "wrapper"
  mkChownHook :: ChownHook -> IO (FunPtr ChownHook)


isFreshLaunch :: LaunchMode -> Bool
isFreshLaunch FreshLaunch = True
isFreshLaunch (ResumeLaunch _ _) = False

removeTaskStateOrLaunchArtifacts :: LaunchMode -> NspawnConfig -> String -> Integer -> IO ()
removeTaskStateOrLaunchArtifacts FreshLaunch config containerId generation = do
  removeTaskState config containerId
  removeLaunchArtifacts config containerId generation
removeTaskStateOrLaunchArtifacts (ResumeLaunch _ _) config containerId generation =
  removeLaunchArtifacts config containerId generation

createWorkspaceDirectory :: FilePath -> IO ()
createWorkspaceDirectory path = do
  let parent = takeDirectory path
      components = filter (/= "/") (splitDirectories parent)
  bracket
    (openFd "/" ReadOnly defaultFileFlags { directory = True, nofollow = True })
    closeFd
    (\root -> walk root components)
  where
    name = takeFileName path

    walk (Fd fd) [] =
      withCString name (\cname -> throwErrnoIfMinus1_ "mkdirat" (c_mkdirat fd cname 0o700))
    walk fd (component : rest) =
      bracket
        (openFdAt (Just fd) component ReadOnly defaultFileFlags { directory = True, nofollow = True })
        closeFd
        (\next -> walk next rest)

prepareWorkspace :: NspawnConfig -> Integer -> FilePath -> IO ()
prepareWorkspace config uidShift path = do
  uid <- getEffectiveUserID
  when (uid == 0) (requireRootOwnedParent path)
  created <- try (createWorkspaceDirectory path) :: IO (Either IOException ())
  case created of
    Left err
      | isAlreadyExistsError err -> throwIO WorkspaceExists
      | otherwise -> throwIO WorkspaceCreateFailed
    Right () -> pure ()
  owned <- try (applyOwnership config uid uidShift path) :: IO (Either IOException ())
  case owned of
    Left _ -> do
      _ <- try (removeDirectory path) :: IO (Either IOException ())
      throwIO WorkspaceOwnershipFailed
    Right () -> pure ()

applyOwnership :: NspawnConfig -> CUid -> Integer -> FilePath -> IO ()
applyOwnership config uid uidShift path =
  case hookSetOwner (nspawnHooks config) of
    Just setOwner -> setOwner path
    Nothing | uid == 0 -> setOwnerAndGroup path (hostTaskId uidShift) (hostTaskGid uidShift)
    Nothing -> pure ()

prepareSessionRoot :: NspawnConfig -> IO FilePath
prepareSessionRoot config = do
  uid <- getEffectiveUserID
  let path = sessionRootPath config
  status <- try (getSymbolicLinkStatus path) :: IO (Either IOException FileStatus)
  case status of
    Right value
      | isDirectory value -> do
          when (uid == 0 && fileOwner value /= 0) (throwIO WorkspaceOwnershipFailed)
          modeSet <- try (setFileMode path 0o700) :: IO (Either IOException ())
          either (const (throwIO WorkspaceOwnershipFailed)) pure modeSet
      | otherwise -> throwIO WorkspaceCreateFailed
    Left err
      | isDoesNotExistError err -> do
          created <- try (createDirectory path) :: IO (Either IOException ())
          case created of
            Left createErr
              | isAlreadyExistsError createErr -> void (prepareSessionRoot config)
              | otherwise -> throwIO WorkspaceCreateFailed
            Right () -> do
              modeSet <- try (setFileMode path 0o700) :: IO (Either IOException ())
              case modeSet of
                Left _ -> removeDirectory path >> throwIO WorkspaceOwnershipFailed
                Right () -> pure ()
              when (uid == 0) $ do
                owned <- try (setOwnerAndGroup path 0 0) :: IO (Either IOException ())
                either (const (removeDirectory path >> throwIO WorkspaceOwnershipFailed)) pure owned
      | otherwise -> throwIO WorkspaceCreateFailed
  pure path

prepareSessionDirectory :: NspawnConfig -> Integer -> String -> IO ()
prepareSessionDirectory config uidShift containerId = do
  uid <- getEffectiveUserID
  root <- prepareSessionRoot config
  let path = root </> containerId
  created <- try (createDirectory path) :: IO (Either IOException ())
  case created of
    Left err
      | isAlreadyExistsError err -> throwIO WorkspaceCreateFailed
      | otherwise -> throwIO WorkspaceCreateFailed
    Right () -> do
      configured <- try (do
        setFileMode path 0o700
        applyOwnership config uid uidShift path) :: IO (Either IOException ())
      case configured of
        Left _ -> do
          _ <- try (removeDirectoryRecursive path) :: IO (Either IOException ())
          throwIO WorkspaceOwnershipFailed
        Right () -> pure ()

removeSessionDirectory :: NspawnConfig -> String -> IO ()
removeSessionDirectory config containerId = do
  uid <- getEffectiveUserID
  let root = sessionRootPath config
      path = root </> containerId
  rootStatus <- try (getSymbolicLinkStatus root) :: IO (Either IOException FileStatus)
  case rootStatus of
    Left err | isDoesNotExistError err -> pure ()
    Left _ -> ioError (userError "cannot inspect session root")
    Right value
      | not (isDirectory value) || isSymbolicLink value -> ioError (userError "session root is not a directory")
      | uid == 0 && fileOwner value /= 0 -> ioError (userError "session root is not root-owned")
      | fileMode value .&. 0o022 /= 0 -> ioError (userError "session root is writable by others")
      | otherwise -> removeLeaf path
  where
    removeLeaf path = do
      status <- try (getSymbolicLinkStatus path) :: IO (Either IOException FileStatus)
      case status of
        Left err | isDoesNotExistError err -> pure ()
        Left _ -> ioError (userError "cannot inspect session directory")
        Right value
          | isDirectory value && not (isSymbolicLink value) -> removeDirectoryRecursive path
          | otherwise -> removeFile path

removeTaskState :: NspawnConfig -> String -> IO ()
removeTaskState config containerId
  | reservedContainerId containerId = ioError (userError "reserved task id")
  | otherwise = do
      workspace <- workspaceDirectory config containerId
      workspaceResult <- try (removeWorkspace config workspace) :: IO (Either IOException ())
      sessionResult <- try (removeSessionDirectory config containerId) :: IO (Either IOException ())
      attachmentResult <- try (removeDirectoryRecursive (attachmentTaskDirectory config containerId)) :: IO (Either IOException ())
      case (workspaceResult, sessionResult, attachmentResult) of
        (Left err, _, _) | not (isDoesNotExistError err) -> throwIO err
        (_, Left err, _) | not (isDoesNotExistError err) -> throwIO err
        (_, _, Left err) | not (isDoesNotExistError err) -> throwIO err
        _ -> pure ()

removeWorkspace :: NspawnConfig -> FilePath -> IO ()
removeWorkspace config path = maybe (removeDirectoryRecursive path) ($ path) (hookRemoveWorkspace (nspawnHooks config))

requireRootOwnedParent :: FilePath -> IO ()
requireRootOwnedParent path = do
  result <- try (checkParent path) :: IO (Either IOException ())
  either (const (throwIO WorkspaceOwnershipFailed)) pure result
  where
    checkParent target = do
      when (not (isAbsolute target)) (ioError (userError "workspace path is relative"))
      let parent = takeDirectory target
      resolvedParent <- canonicalizePath parent
      when (resolvedParent /= parent) (ioError (userError "workspace parent is a symlink"))
      forM_ (scanl1 (</>) (splitDirectories parent)) $ \directory -> do
        status <- getSymbolicLinkStatus directory
        when
          ( isSymbolicLink status
              || not (isDirectory status)
              || fileOwner status /= 0
              || fileMode status .&. 0o022 /= 0
          )
          (ioError (userError "workspace parent is not root-owned"))

workspaceDirectory :: NspawnConfig -> String -> IO FilePath
workspaceDirectory config containerId = pure (nspawnWorkspaceRoot config </> containerId)

sessionRootPath :: NspawnConfig -> FilePath
sessionRootPath config = nspawnWorkspaceRoot config </> "sessions"

sessionDirectory :: NspawnConfig -> String -> FilePath
sessionDirectory config containerId = sessionRootPath config </> containerId

containerTaskUid :: Integer
containerTaskUid = 1000

uidRangeSize :: Integer
uidRangeSize = 65536

uidShiftBase :: Integer
uidShiftBase = 524288

maxUidShift :: Integer
maxUidShift = 1878982656

nspawnTasksMax :: Word64
nspawnTasksMax = 512

nspawnRuntimeMaxSeconds :: Int
nspawnRuntimeMaxSeconds = 86400 + 60

nspawnDroppedCapabilities :: String
nspawnDroppedCapabilities = intercalate ","
  [ "CAP_AUDIT_CONTROL"
  , "CAP_AUDIT_WRITE"
  , "CAP_FSETID"
  , "CAP_IPC_OWNER"
  , "CAP_LEASE"
  , "CAP_LINUX_IMMUTABLE"
  , "CAP_NET_BIND_SERVICE"
  , "CAP_NET_BROADCAST"
  , "CAP_NET_RAW"
  , "CAP_SETFCAP"
  , "CAP_SYS_BOOT"
  , "CAP_SYS_NICE"
  , "CAP_SYS_PTRACE"
  , "CAP_SYS_RESOURCE"
  , "CAP_SYS_TTY_CONFIG"
  ]

validUidShift :: Integer -> Bool
validUidShift shift =
  shift >= uidShiftBase
    && shift `mod` uidRangeSize == 0
    && shift <= maxUidShift

uidShiftCount :: Integer
uidShiftCount = (maxUidShift - uidShiftBase) `div` uidRangeSize + 1

shiftForGeneration :: Integer -> Maybe Integer
shiftForGeneration generation
  | generation < 1 = Nothing
  | validUidShift shift = Just shift
  | otherwise = Nothing
  where
    shift = uidShiftBase + generation * uidRangeSize

hostTaskId :: Integer -> CUid
hostTaskId shift = fromInteger (shift + containerTaskUid)

hostTaskGid :: Integer -> CGid
hostTaskGid shift = fromInteger (shift + containerTaskUid)

withUidShiftLock :: NspawnConfig -> IO a -> IO a
withUidShiftLock config = Resume.withResumeTaskLock (nspawnWorkspaceRoot config) "uid-shift"

usedUidShifts :: NspawnConfig -> IO (Set.Set Integer)
usedUidShifts config = do
  workspaceShifts <- shiftsIn (nspawnWorkspaceRoot config)
  sessionShifts <- shiftsIn (sessionRootPath config)
  pure (Set.union workspaceShifts sessionShifts)
  where
    shiftsIn root = do
      exists <- doesDirectoryExist root
      if not exists
        then pure Set.empty
        else do
          entriesResult <- try (listDirectory root) :: IO (Either IOException [FilePath])
          entries <- either (const (throwIO WorkspaceOwnershipFailed)) pure entriesResult
          shifts <- mapM (shiftAt root) entries
          pure (Set.fromList [shift | Just shift <- shifts])
    shiftAt root name = do
      statusResult <- try (getSymbolicLinkStatus (root </> name)) :: IO (Either IOException FileStatus)
      case statusResult of
        Left err
          | isDoesNotExistError err -> pure Nothing
          | otherwise -> throwIO WorkspaceOwnershipFailed
        Right status
          | not (isDirectory status) || isSymbolicLink status -> pure Nothing
          | otherwise ->
              let candidate = toInteger (fileOwner status) - containerTaskUid
               in pure (if validUidShift candidate then Just candidate else Nothing)

allocateUidShift :: NspawnConfig -> Integer -> IO Integer
allocateUidShift config generation = do
  used <- usedUidShifts config
  let start = fromInteger (generation `mod` uidShiftCount)
      indices = [start .. uidShiftCount - 1] ++ [0 .. start - 1]
      shifts = map (\index -> uidShiftBase + index * uidRangeSize) indices
  case filter (\shift -> not (Set.member shift used)) shifts of
    shift : _ -> pure shift
    [] -> throwIO WorkspaceOwnershipFailed

migrateOwnership :: FilePath -> CUid -> CGid -> IO ()
migrateOwnership = migrateOwnershipWith Nothing

migrateOwnershipWith :: Maybe (String -> IO ()) -> FilePath -> CUid -> CGid -> IO ()
migrateOwnershipWith hook path uid gid = do
  opened <- try (openFd path ReadOnly readOnlyDirectoryFlags) :: IO (Either IOException Fd)
  case opened of
    Left _ -> throwIO WorkspaceOwnershipFailed
    Right fd -> do
      result <- (try (runChown fd) :: IO (Either IOException ())) `finally` closeFd fd
      either (const (throwIO WorkspaceOwnershipFailed)) pure result
  where
    readOnlyDirectoryFlags = defaultFileFlags { directory = True, nofollow = True }
    runChown fd =
      case hook of
        Nothing ->
          throwErrnoIfMinus1_
            "chown tree"
            (c_chown_tree_fd (fromIntegral fd) (fromIntegral uid) (fromIntegral gid))
        Just hookAction -> do
          wrapped <-
            mkChownHook $ \cname ->
              (peekCString cname >>= hookAction) `catch` \(_ :: SomeException) -> pure ()
          let chown =
                throwErrnoIfMinus1_
                  "chown tree"
                  (c_chown_tree_fd_hook (fromIntegral fd) (fromIntegral uid) (fromIntegral gid) wrapped)
          chown `finally` freeHaskellFunPtr wrapped

migrateSessionOwnership :: NspawnConfig -> String -> Integer -> IO ()
migrateSessionOwnership config containerId shift = do
  let path = sessionDirectory config containerId
      expectedOwner = toInteger (hostTaskId shift)
  statusResult <- try (getSymbolicLinkStatus path) :: IO (Either IOException FileStatus)
  status <- either (const (throwIO WorkspaceOwnershipFailed)) pure statusResult
  if not (isDirectory status) || isSymbolicLink status
    then throwIO WorkspaceOwnershipFailed
    else do
      let owner = toInteger (fileOwner status)
      if owner == expectedOwner
        then pure ()
        else
          if owner == containerTaskUid
            then migrateOwnership path (hostTaskId shift) (hostTaskGid shift)
            else throwIO WorkspaceOwnershipFailed

resolveResumeUidShift :: NspawnConfig -> Integer -> String -> FilePath -> IO Integer
resolveResumeUidShift config generation containerId workspace = do
  uid <- getEffectiveUserID
  if uid /= 0
    then maybe (throwIO WorkspaceOwnershipFailed) pure (shiftForGeneration generation)
    else do
      statusResult <- try (getSymbolicLinkStatus workspace) :: IO (Either IOException FileStatus)
      status <- either (const (throwIO WorkspaceOwnershipFailed)) pure statusResult
      if not (isDirectory status) || isSymbolicLink status
        then throwIO WorkspaceOwnershipFailed
        else do
          let owner = toInteger (fileOwner status)
          if owner == containerTaskUid
            then do
              shift <- allocateUidShift config generation
              migrateOwnership workspace (hostTaskId shift) (hostTaskGid shift)
              migrateSessionOwnership config containerId shift
              pure shift
            else do
              let candidate = owner - containerTaskUid
              if validUidShift candidate
                then do
                  migrateSessionOwnership config containerId candidate
                  pure candidate
                else throwIO WorkspaceOwnershipFailed


reservedContainerId :: String -> Bool
reservedContainerId value = value `elem` ["state", "sessions", "attachments"]

removeLaunchArtifacts :: NspawnConfig -> String -> Integer -> IO ()
removeLaunchArtifacts config containerId generation = do
  let task = T.pack containerId
  State.removeLaunchRecord (State.statePath (nspawnWorkspaceRoot config) task)
  State.removeLaunchRecord (State.exitPath (nspawnWorkspaceRoot config) (task <> "-" <> T.pack (show generation)))
  State.removeAcceptedRecord (State.acceptedPath (nspawnWorkspaceRoot config) (task <> "-" <> T.pack (show generation)))

