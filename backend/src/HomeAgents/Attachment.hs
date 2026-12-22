{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.Attachment
  ( AttachmentUpload (..)
  , AttachmentConfig (..)
  , AttachmentStore
  , AttachmentError (..)
  , attachmentErrorStatus
  , attachmentErrorCode
  , attachmentErrorText
  , defaultAttachmentConfig
  , newAttachmentStore
  , refreshAttachmentUsage
  , withAttachmentReadLockAt
  , withAttachmentWriteLockAt
  , attachmentStoreEnabled
  , attachmentStoreRoot
  , storeUploads
  , loadAttachment
  , readAttachmentAtRoot
  , deleteAttachments
  , attachmentAttemptIdText
  , validAttachmentComponent
  , attachmentExtension
  , reconcileAttachmentRoot
  , verifyTaskAttachments
  , maxAttachmentsPerRequest
  , maxAttachmentBytes
  , maxAttachmentTotalBytes
  , maxAttachmentDimension
  , maxAttachmentPixels
  , defaultAttachmentQuotaBytes
  , defaultAttachmentTaskQuotaBytes
  , defaultAttachmentQuotaEntries
  , attachmentModelSupportsImages
  , markTaskImages
  , unmarkTaskImages
  , taskHasImages
  ) where

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar, withMVar)
import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVarIO, writeTVar)
import Control.Exception (IOException, bracket, bracketOnError, catch, finally, try)
import Control.Monad (forM, forM_, unless, when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.List (foldl')
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Map.Strict as Map
import qualified Data.List.NonEmpty as NE
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock.POSIX (getPOSIXTime)
import Foreign.C (CInt (..), CString)
import Foreign.C.Error (throwErrnoIfMinus1_)
import Foreign.C.String (withCString)
import HomeAgents.Attachment.Types
import HomeAgents.Attachment.Validation
import HomeAgents.GitHub.Sha256 (sha256Hex)
import HomeAgents.SafeDelete (deleteFileAt, deleteTreeAt)
import HomeAgents.Types
import HomeAgents.Types.Attachment (Attachment (..))
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, listDirectory, removeDirectory, removeFile)
import System.FilePath ((</>), isAbsolute, splitDirectories, takeBaseName)
import System.Posix.Files (FileStatus, deviceID, fileID, fileSize, getFdStatus, getSymbolicLinkStatus, isDirectory, isRegularFile, isSymbolicLink, modificationTimeHiRes, setFdMode, setFileMode)
import System.IO (SeekMode (AbsoluteSeek))
import System.IO.Error (isAlreadyExistsError, isDoesNotExistError, isEOFError)
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.IO (LockRequest (ReadLock, WriteLock), OpenFileFlags (cloexec, creat, directory, exclusive, nofollow, nonBlock, trunc), OpenMode (ReadOnly, WriteOnly, ReadWrite), closeFd, defaultFileFlags, openFd, openFdAt, setLock, waitToSetLock)
import qualified System.Posix.IO.ByteString as PIO
import System.Posix.Types (CMode (..), DeviceID, Fd (..), FileID)
import System.Posix.Unistd (fileSynchronise)

foreign import ccall unsafe "mkdirat" c_mkdirat :: CInt -> CString -> CMode -> IO CInt
foreign import ccall unsafe "linkat" c_linkat :: CInt -> CString -> CInt -> CString -> CInt -> IO CInt

data AttachmentStore = AttachmentStore
  { storeConfig :: AttachmentConfig
  , storeLock :: MVar ()
  , storeUsage :: TVar Usage
  , storeLockFd :: Maybe Fd
  }

attachmentStoreEnabled :: AttachmentStore -> Bool
attachmentStoreEnabled = attachmentEnabled . storeConfig

attachmentStoreRoot :: AttachmentStore -> FilePath
attachmentStoreRoot = attachmentRoot . storeConfig

lockedRoots :: MVar (Set.Set FilePath)
lockedRoots = unsafePerformIO (newMVar Set.empty)
{-# NOINLINE lockedRoots #-}

acquireProcessRoot :: FilePath -> IO Bool
acquireProcessRoot root = modifyMVar lockedRoots $ \roots ->
  if Set.member root roots
    then pure (roots, False)
    else pure (Set.insert root roots, True)

releaseProcessRoot :: FilePath -> IO ()
releaseProcessRoot root = modifyMVar lockedRoots $ \roots -> pure (Set.delete root roots, ())

newAttachmentStore :: AttachmentConfig -> IO AttachmentStore
newAttachmentStore config = do
  let root = attachmentRoot config
  rootExists <- doesDirectoryExist root
  if not (attachmentEnabled config) && not rootExists
    then do
      usage <- newTVarIO (Usage 0 0)
      lock <- newMVar ()
      pure (AttachmentStore config lock usage Nothing)
    else do
      ensureSafeDirectory root
      processLocked <- acquireProcessRoot root
      if not processLocked
        then ioError (userError "attachment root is already in use by another process")
        else do
          lockFd <- openFd (root </> ".lock") ReadWrite defaultFileFlags {creat = Just 0o600, nofollow = True} `catch` \(err :: IOException) -> releaseProcessRoot root >> ioError (userError ("cannot open attachment lock: " <> show err))
          locked <- try (setLock lockFd (WriteLock, AbsoluteSeek, 0, 0)) :: IO (Either IOException ())
          case locked of
            Left _ -> closeFd lockFd >> releaseProcessRoot root >> ioError (userError "attachment root is already in use by another process")
            Right () -> do
              setFileMode (root </> ".lock") 0o600
              ioLockFd <- openFd (root </> ".io.lock") ReadWrite defaultFileFlags {creat = Just 0o600, nofollow = True}
              closeFd ioLockFd
              setFileMode (root </> ".io.lock") 0o600
              initial <- scanUsage root
              usage <- newTVarIO (usageOrOverQuota config initial)
              lock <- newMVar ()
              pure (AttachmentStore config lock usage (Just lockFd))

refreshAttachmentUsage :: AttachmentStore -> IO ()
refreshAttachmentUsage store = withMVar (storeLock store) $ \_ -> do
  scanned <- scanUsage (attachmentRoot (storeConfig store))
  atomically $ writeTVar (storeUsage store) (usageOrOverQuota (storeConfig store) scanned)

rootIoMutexes :: MVar (Map.Map (DeviceID, FileID) (MVar ()))
rootIoMutexes = unsafePerformIO (newMVar Map.empty)
{-# NOINLINE rootIoMutexes #-}

withRootIoMutex :: (DeviceID, FileID) -> IO a -> IO a
withRootIoMutex key action = do
  mutex <- modifyMVar rootIoMutexes $ \current ->
    case Map.lookup key current of
      Just value -> pure (current, value)
      Nothing -> do
        value <- newMVar ()
        pure (Map.insert key value current, value)
  withMVar mutex (\_ -> action)

withAttachmentReadLockAt :: FilePath -> (Fd -> IO a) -> IO a
withAttachmentReadLockAt root = withIoLock root ReadOnly ReadLock

withAttachmentReadLockOrMissing :: FilePath -> (Fd -> IO (Either AttachmentError a)) -> IO (Either AttachmentError a)
withAttachmentReadLockOrMissing root action =
  catch
    (withAttachmentReadLockAt root action)
    (\(err :: IOException) ->
      if isDoesNotExistError err
        then pure (Left AttachmentNotFound)
        else pure (Left (AttachmentStorageError (T.pack (show err)))))

withAttachmentWriteLockAt :: FilePath -> (Fd -> IO a) -> IO a
withAttachmentWriteLockAt root = withIoLock root ReadWrite WriteLock

withIoLock :: FilePath -> OpenMode -> LockRequest -> (Fd -> IO a) -> IO a
withIoLock root mode lockRequest action =
  bracket (openExistingRootDirectory root) closeFd $ \rootFd -> do
    status <- getFdStatus rootFd
    withRootIoMutex (deviceID status, fileID status) $
      bracket (openIoLockAt rootFd mode) closeFd $ \lockFd -> do
        waitToSetLock lockFd (lockRequest, AbsoluteSeek, 0, 0)
        action rootFd

openIoLockAt :: Fd -> OpenMode -> IO Fd
openIoLockAt rootFd mode = do
  let flags = defaultFileFlags {nofollow = True, cloexec = True, nonBlock = False, creat = if mode == ReadOnly then Nothing else Just 0o600}
  openFdAt (Just rootFd) ".io.lock" mode flags

scanUsage :: FilePath -> IO (Maybe Usage)
scanUsage root = go root
  where
    go path = do
      exists <- doesDirectoryExist path
      if not exists
        then pure (Just (Usage 0 0))
        else do
          entriesResult <- try (listDirectory path) :: IO (Either IOException [FilePath])
          case entriesResult of
            Left _ -> pure Nothing
            Right entries -> do
              let visibleEntries = if path == root then filter (`notElem` [".lock", ".io.lock", ".history"]) entries else entries
              parts <- traverse (readEntry path) visibleEntries
              pure (fmap (foldl' addUsage (Usage 0 0)) (sequence parts))
    readEntry path entry = do
      let child = path </> entry
      statusResult <- try (getSymbolicLinkStatus child) :: IO (Either IOException FileStatus)
      case statusResult of
        Left _ -> pure Nothing
        Right status
          | isDirectory status -> do
              childUsage <- go child
              pure (fmap (\u -> Usage (usageBytes u) (usageEntries u + 1)) childUsage)
          | isRegularFile status -> pure (Just (Usage (fromIntegral (fileSize status)) 1))
          | otherwise -> pure (Just (Usage 0 0))
    addUsage (Usage bytes entries) (Usage moreBytes moreEntries) =
      Usage (bytes + moreBytes) (entries + moreEntries)

storeUploads :: AttachmentStore -> TaskId -> AttemptId -> [AttachmentUpload] -> IO (Either AttachmentError [Attachment])
storeUploads store tid aid uploads
  | null uploads = pure (Right [])
  | not (attachmentStoreEnabled store) = pure (Left AttachmentsUnavailable)
  | length uploads > maxAttachmentsPerRequest = pure (Left TooManyAttachments)
  | otherwise =
      case validateUploads uploads of
        Left err -> pure (Left err)
        Right validated -> storeValidated store tid aid validated

storeValidated :: AttachmentStore -> TaskId -> AttemptId -> [ValidatedAttachment] -> IO (Either AttachmentError [Attachment])
storeValidated store tid aid validated = withMVar (storeLock store) $ \_ ->
  withAttachmentWriteLockAt (attachmentRoot (storeConfig store)) $ \rootFd -> storeValidatedUnlocked rootFd store tid aid validated

storeValidatedUnlocked rootFd store tid aid validated = do
  let config = storeConfig store
      root = attachmentRoot config
      taskName = T.unpack (taskIdText tid)
      attemptName = T.unpack (attemptIdText aid)
      newBytes = sum (map (BS.length . validatedBytes) validated)
  withBorrowedFd rootFd $ \fd -> do
    taskProbe <- tryOpenDirAt fd taskName
    case taskProbe of
      Left exception -> pure (Left (AttachmentStorageError (T.pack (show exception))))
      Right maybeTaskFd -> do
        let taskExists = isJust maybeTaskFd
        maybe (pure ()) closeFd maybeTaskFd
        let newEntries = length validated + 1 + (if taskExists then 0 else 1)
            overQuota usage =
              usageBytes usage + newBytes > attachmentQuotaBytes config
                || usageEntries usage + newEntries > attachmentQuotaEntries config
        usage <- readTVarIO (storeUsage store)
        usageResult <-
          if overQuota usage
            then do
              fresh <- scanUsage root
              case fresh of
                Nothing -> pure (Left InsufficientStorage)
                Just scanned -> do
                  atomically (writeTVar (storeUsage store) scanned)
                  if overQuota scanned then pure (Left InsufficientStorage) else pure (Right scanned)
            else pure (Right usage)
        case usageResult of
          Left err -> pure (Left err)
          Right checkedUsage ->
            storeValidatedAttempt
              store
              config
              root
              fd
              tid
              aid
              taskName
              attemptName
              validated
              newBytes
              newEntries
              checkedUsage

storeValidatedAttempt ::
  AttachmentStore ->
  AttachmentConfig ->
  FilePath ->
  Fd ->
  TaskId ->
  AttemptId ->
  FilePath ->
  FilePath ->
  [ValidatedAttachment] ->
  Int ->
  Int ->
  Usage ->
  IO (Either AttachmentError [Attachment])
storeValidatedAttempt store config root fd tid aid taskName attemptName validated newBytes newEntries _usage = do
  taskUsageResult <- scanUsage (root </> taskName)
  case taskUsageResult of
    Nothing -> pure (Left InsufficientStorage)
    Just taskUsage
      | usageBytes taskUsage + newBytes > attachmentTaskQuotaBytes config -> pure (Left InsufficientStorage)
      | otherwise -> do
          created <- try (writeValidatedAttempt fd tid aid taskName attemptName validated)
          case created of
            Left exception -> do
              fresh <- scanUsage root
              atomically $ writeTVar (storeUsage store) (usageOrOverQuota config fresh)
              pure (Left (AttachmentStorageError (T.pack (show (exception :: IOException)))))
            Right attachments -> do
              atomically $ modifyTVar' (storeUsage store) (\current -> current {usageBytes = usageBytes current + newBytes, usageEntries = usageEntries current + newEntries})
              pure (Right attachments)

writeValidatedAttempt :: Fd -> TaskId -> AttemptId -> FilePath -> FilePath -> [ValidatedAttachment] -> IO [Attachment]
writeValidatedAttempt fd tid aid taskName attemptName validated = do
  taskFd <- openOrCreateDirAt fd taskName
  bracket (pure taskFd) closeFd $ \taskDirectoryFd ->
    bracketOnError
      (mkdirAtExclusive taskDirectoryFd attemptName >> openDirAtPath taskDirectoryFd attemptName)
      (\attemptFd -> closeFd attemptFd >> ignoreTreeDelete taskDirectoryFd attemptName)
      (\attemptFd -> do
         result <- forM (zip [0 ..] validated) $ \(index, item) ->
           writeValidatedAttachment attemptFd tid aid index item
         fsyncFd attemptFd
         fsyncFd taskDirectoryFd
         fsyncFd fd
         closeFd attemptFd
         pure result)

writeValidatedAttachment :: Fd -> TaskId -> AttemptId -> Int -> ValidatedAttachment -> IO Attachment
writeValidatedAttachment attemptFd _tid aid index item = do
  let attachmentId = "att_" <> T.unpack (attemptIdText aid) <> "_" <> show index
      fileName = attachmentId <> "." <> validatedExtension item
      temporaryName = fileName <> ".tmp"
  writeFileAtExclusive attemptFd temporaryName (validatedBytes item)
  linkFileAt attemptFd temporaryName fileName
  deleteFileAtOrThrow attemptFd temporaryName
  pure
    Attachment
      { attachmentId = T.pack attachmentId
      , attachmentName = validatedName item
      , attachmentMediaType = validatedMediaType item
      , attachmentSize = BS.length (validatedBytes item)
      , attachmentSha256 = validatedSha256 item
      }

directoryOpenFlags :: OpenFileFlags
directoryOpenFlags = defaultFileFlags {directory = True, nofollow = True, cloexec = True, nonBlock = True}

fileReadFlags :: OpenFileFlags
fileReadFlags = defaultFileFlags {nofollow = True, cloexec = True, nonBlock = True}

fileCreateFlags :: OpenFileFlags
fileCreateFlags = defaultFileFlags {creat = Just 0o600, exclusive = True, nofollow = True, cloexec = True, nonBlock = True}

fdNumber :: Fd -> CInt
fdNumber (Fd fd) = fd

openDirAtPath :: Fd -> FilePath -> IO Fd
openDirAtPath parent name = do
  fd <- openFdAt (Just parent) name ReadOnly directoryOpenFlags
  statusResult <- try (getFdStatus fd) :: IO (Either IOException FileStatus)
  case statusResult of
    Right status | isDirectory status -> pure fd
    _ -> closeFd fd >> ioError (userError "attachment directory is not a directory")

tryOpenDirAt :: Fd -> FilePath -> IO (Either IOException (Maybe Fd))
tryOpenDirAt parent name = do
  opened <- try (openFdAt (Just parent) name ReadOnly directoryOpenFlags) :: IO (Either IOException Fd)
  case opened of
    Left err
      | isDoesNotExistError err -> pure (Right Nothing)
      | otherwise -> pure (Left err)
    Right fd -> do
      statusResult <- try (getFdStatus fd) :: IO (Either IOException FileStatus)
      case statusResult of
        Left err -> closeFd fd >> pure (Left err)
        Right status
          | isDirectory status -> pure (Right (Just fd))
          | otherwise -> closeFd fd >> pure (Left (userError "attachment directory is not a directory"))

mkdirAtExclusive :: Fd -> FilePath -> IO ()
mkdirAtExclusive parent name =
  withCString name $ \cname ->
    throwErrnoIfMinus1_ "mkdirat" (c_mkdirat (fdNumber parent) cname 0o700)

openOrCreateDirAt :: Fd -> FilePath -> IO Fd
openOrCreateDirAt parent name = do
  existing <- tryOpenDirAt parent name
  case existing of
    Right (Just fd) -> pure fd
    Right Nothing -> do
      created <- try (mkdirAtExclusive parent name) :: IO (Either IOException ())
      case created of
        Right () -> openDirAtPath parent name
        Left err
          | isAlreadyExistsError err -> openDirAtPath parent name
          | otherwise -> ioError err
    Left err -> ioError err

openRootDirectory :: FilePath -> IO Fd
openRootDirectory = openRootDirectoryWith True

openExistingRootDirectory :: FilePath -> IO Fd
openExistingRootDirectory = openRootDirectoryWith False

openRootDirectoryWith :: Bool -> FilePath -> IO Fd
openRootDirectoryWith createMissing path = do
  let parts = filter (/= "/") (splitDirectories path)
  if not (isAbsolute path) || any (\part -> part == "." || part == "..") parts
    then ioError (userError "attachment root must be an absolute normalized path")
    else do
      rootFd <- openFd "/" ReadOnly directoryOpenFlags
      go createMissing rootFd parts
  where
    go _ fd [] = pure fd
    go createMissing fd (part : rest) = do
      nextResult <-
        (if createMissing then try (openOrCreateDirAt fd part) else try (openDirAtPath fd part))
          :: IO (Either IOException Fd)
      case nextResult of
        Left err -> closeFd fd >> ioError err
        Right next -> closeFd fd >> go createMissing next rest

writeAllFd :: Fd -> BS.ByteString -> IO ()
writeAllFd fd bytes
  | BS.null bytes = pure ()
  | otherwise = do
      written <- PIO.fdWrite fd bytes
      when (written <= 0) (ioError (userError "cannot write attachment"))
      writeAllFd fd (BS.drop (fromIntegral written) bytes)

writeFileAtExclusive :: Fd -> FilePath -> BS.ByteString -> IO ()
writeFileAtExclusive parent name bytes = do
  fd <- openFdAt (Just parent) name WriteOnly fileCreateFlags
  (writeAllFd fd bytes >> setFdMode fd 0o600 >> fileSynchronise fd) `finally` closeFd fd

linkFileAt :: Fd -> FilePath -> FilePath -> IO ()
linkFileAt parent oldName newName =
  withCString oldName $ \oldC ->
    withCString newName $ \newC ->
      throwErrnoIfMinus1_ "linkat" (c_linkat (fdNumber parent) oldC (fdNumber parent) newC 0)

deleteFileAtOrThrow :: Fd -> FilePath -> IO ()
deleteFileAtOrThrow parent name = do
  result <- deleteFileAt parent (BS8.pack name)
  case result of
    Left reason -> ioError (userError reason)
    Right () -> pure ()

withBorrowedFd :: Fd -> (Fd -> IO a) -> IO a
withBorrowedFd fd action = action fd

fsyncFd :: Fd -> IO ()
fsyncFd = fileSynchronise

ensureSafeDirectory :: FilePath -> IO ()
ensureSafeDirectory path = bracket (openRootDirectory path) closeFd (\_ -> pure ())

readFdLimited :: Fd -> Int -> IO (Either String BS.ByteString)
readFdLimited fd limit = go 0 []
  where
    go total chunks
      | total > limit = pure (Left "attachment size mismatch")
      | otherwise = do
          let want = fromIntegral (min 65536 (limit + 1 - total))
          chunkResult <- try (PIO.fdRead fd want) :: IO (Either IOException BS.ByteString)
          case chunkResult of
            Left err
              | isEOFError err -> pure (Right (BS.concat (reverse chunks)))
              | otherwise -> ioError err
            Right chunk
              | BS.null chunk -> pure (Right (BS.concat (reverse chunks)))
              | otherwise -> go (total + BS.length chunk) (chunk : chunks)

ignoreTreeDelete :: Fd -> FilePath -> IO ()
ignoreTreeDelete parent name = do
  _ <- try (deleteTreeAt parent (BS8.pack name)) :: IO (Either IOException (Either String ()))
  pure ()

ignore :: IO () -> IO ()
ignore action = do
  _ <- try action :: IO (Either IOException ())
  pure ()

readAttachmentAtRoot :: FilePath -> TaskId -> Attachment -> IO (Either AttachmentError BS.ByteString)
readAttachmentAtRoot root tid attachment
  | not (validAttachmentComponent (attachmentId attachment)) =
      pure (Left (AttachmentStorageError "attachment metadata id is invalid"))
  | not (validAttachmentComponent (attachmentAttemptIdText attachment)) =
      pure (Left (AttachmentStorageError "attachment metadata attempt id is invalid"))
  | attachmentMediaType attachment `notElem` supportedMediaTypes =
      pure (Left (AttachmentStorageError "attachment metadata media type is invalid"))
  | attachmentSize attachment <= 0 || attachmentSize attachment > maxAttachmentBytes =
      pure (Left (AttachmentStorageError "attachment metadata size is invalid"))
  | otherwise = do
      let taskName = T.unpack (taskIdText tid)
          attemptName = T.unpack (attachmentAttemptIdText attachment)
          fileName = T.unpack (attachmentId attachment) <> "." <> extensionFor (attachmentMediaType attachment)
      result <-
        try (bracket (openExistingRootDirectory root) closeFd $ \rootFd ->
          bracket (openDirAtPath rootFd taskName) closeFd $ \taskFd ->
            bracket (openDirAtPath taskFd attemptName) closeFd $ \attemptFd ->
              bracket (openFdAt (Just attemptFd) fileName ReadOnly fileReadFlags) closeFd $ \fileFd -> do
                status <- getFdStatus fileFd
                if not (isRegularFile status) || fileSize status /= fromIntegral (attachmentSize attachment)
                  then pure (Left (AttachmentStorageError "attachment is not a regular file"))
                  else do
                    bytesResult <- readFdLimited fileFd (attachmentSize attachment)
                    case bytesResult of
                      Left message -> pure (Left (AttachmentStorageError (T.pack message)))
                      Right bytes
                        | BS.length bytes /= attachmentSize attachment -> pure (Left (AttachmentStorageError "attachment size mismatch"))
                        | T.pack (sha256Hex bytes) /= attachmentSha256 attachment -> pure (Left (AttachmentStorageError "attachment integrity check failed"))
                        | otherwise -> pure (Right bytes)) :: IO (Either IOException (Either AttachmentError BS.ByteString))
      pure $ case result of
        Left err
          | isDoesNotExistError err -> Left AttachmentNotFound
          | otherwise -> Left (AttachmentStorageError (T.pack (show err)))
        Right value -> value

loadAttachment :: AttachmentStore -> TaskId -> AttemptId -> Attachment -> IO (Either AttachmentError (Text, BS.ByteString))
loadAttachment store tid aid attachment
  | not (validAttachmentComponent (attachmentId attachment)) =
      pure (Left (AttachmentStorageError "attachment metadata id is invalid"))
  | attachmentAttemptIdText attachment /= attemptIdText aid =
      pure (Left (AttachmentStorageError "attachment metadata attempt id is invalid"))
  | attachmentMediaType attachment `notElem` supportedMediaTypes =
      pure (Left (AttachmentStorageError "attachment metadata media type is invalid"))
  | attachmentSize attachment <= 0 || attachmentSize attachment > maxAttachmentBytes =
      pure (Left (AttachmentStorageError "attachment metadata size is invalid"))
  | otherwise = withAttachmentReadLockOrMissing (attachmentRoot (storeConfig store)) $ \rootFd -> do
      let taskName = T.unpack (taskIdText tid)
          attemptName = T.unpack (attemptIdText aid)
          fileName = T.unpack (attachmentId attachment) <> "." <> extensionFor (attachmentMediaType attachment)
      withBorrowedFd rootFd $ \fd -> do
          taskResult <- tryOpenDirAt fd taskName
          case taskResult of
            Left exception -> pure (Left (AttachmentStorageError (T.pack (show exception))))
            Right Nothing -> pure (Left AttachmentNotFound)
            Right (Just taskFd) -> bracket (pure taskFd) closeFd $ \taskDirectoryFd -> do
              attemptResult <- tryOpenDirAt taskDirectoryFd attemptName
              case attemptResult of
                Left exception -> pure (Left (AttachmentStorageError (T.pack (show exception))))
                Right Nothing -> pure (Left AttachmentNotFound)
                Right (Just attemptFd) -> bracket (pure attemptFd) closeFd $ \attemptDirectoryFd -> do
                  opened <- try (openFdAt (Just attemptDirectoryFd) fileName ReadOnly fileReadFlags) :: IO (Either IOException Fd)
                  case opened of
                    Left err
                      | isDoesNotExistError err -> pure (Left AttachmentNotFound)
                      | otherwise -> pure (Left (AttachmentStorageError (T.pack (show err))))
                    Right fileFd -> bracket (pure fileFd) closeFd $ \fileHandle -> do
                      statusResult <- try (getFdStatus fileHandle) :: IO (Either IOException FileStatus)
                      case statusResult of
                        Left _ -> pure (Left (AttachmentStorageError "attachment is not a regular file"))
                        Right status
                          | not (isRegularFile status) -> pure (Left (AttachmentStorageError "attachment is not a regular file"))
                          | fileSize status /= fromIntegral (attachmentSize attachment) -> pure (Left (AttachmentStorageError "attachment size mismatch"))
                          | otherwise -> do
                              bytesResult <- try (readFdLimited fileHandle (attachmentSize attachment)) :: IO (Either IOException (Either String BS.ByteString))
                              case bytesResult of
                                Left exception -> pure (Left (AttachmentStorageError (T.pack (show exception))))
                                Right (Left message) -> pure (Left (AttachmentStorageError (T.pack message)))
                                Right (Right bytes)
                                  | BS.length bytes /= attachmentSize attachment -> pure (Left (AttachmentStorageError "attachment size mismatch"))
                                  | T.pack (sha256Hex bytes) /= attachmentSha256 attachment -> pure (Left (AttachmentStorageError "attachment integrity check failed"))
                                  | otherwise -> pure (Right (attachmentMediaType attachment, bytes))

deleteAttachments :: AttachmentStore -> TaskId -> AttemptId -> [Attachment] -> IO ()
deleteAttachments store tid aid attachments
  | null attachments = pure ()
  | otherwise = withMVar (storeLock store) $ \_ -> withAttachmentWriteLockAt (attachmentRoot (storeConfig store)) $ \rootFd -> do
      let removable = filter (validAttachmentComponent . attachmentId) attachments
          taskName = T.unpack (taskIdText tid)
          attemptName = T.unpack (attemptIdText aid)
          removedBytes = sum (map attachmentSize removable)
          removedEntries = length removable + 1
      unless (null removable) $ do
        withBorrowedFd rootFd $ \fd -> do
            taskResult <- tryOpenDirAt fd taskName
            case taskResult of
              Right (Just taskFd) -> bracket (pure taskFd) closeFd $ \taskDirectoryFd -> do
                attemptResult <- tryOpenDirAt taskDirectoryFd attemptName
                case attemptResult of
                  Right (Just attemptFd) -> bracket (pure attemptFd) closeFd $ \attemptDirectoryFd -> do
                    let deleteOne attachment =
                          deleteFileAt attemptDirectoryFd
                            (BS8.pack (T.unpack (attachmentId attachment) <> "." <> extensionFor (attachmentMediaType attachment)))
                    deleted <- forM removable deleteOne
                    removedDir <- deleteTreeAt taskDirectoryFd (BS8.pack attemptName)
                    let succeeded =
                          all (either (const False) (const True)) deleted
                            && either (const False) (const True) removedDir
                    when succeeded $ do
                      fsyncFd taskDirectoryFd
                      fsyncFd fd
                      atomically $ modifyTVar' (storeUsage store) $ \current ->
                        current
                          { usageBytes = max 0 (usageBytes current - removedBytes)
                          , usageEntries = max 0 (usageEntries current - removedEntries)
                          }
                  _ -> pure ()
              _ -> pure ()

attachmentModelSupportsImages :: AttachmentStore -> Maybe Text -> Bool
attachmentModelSupportsImages store modelOverride =
  let config = storeConfig store
      effectiveModel = fromMaybe (attachmentDefaultModel config) modelOverride
   in "*" `elem` attachmentImageModels config || effectiveModel `elem` attachmentImageModels config

historyDirectory :: AttachmentStore -> FilePath
historyDirectory store = attachmentRoot (storeConfig store) </> ".history"

markTaskImages :: AttachmentStore -> TaskId -> IO ()
markTaskImages store tid = withAttachmentWriteLockAt (attachmentRoot (storeConfig store)) $ \rootFd -> do
  historyFd <- openOrCreateDirAt rootFd ".history"
  bracket (pure historyFd) closeFd $ \historyDirectoryFd -> do
    let name = T.unpack (taskIdText tid)
    fd <-
      openFdAt
        (Just historyDirectoryFd)
        name
        WriteOnly
        defaultFileFlags {creat = Just 0o600, trunc = True, nofollow = True, cloexec = True, nonBlock = True}
    (writeAllFd fd "1\n" >> setFdMode fd 0o600 >> fileSynchronise fd) `finally` closeFd fd
    fsyncFd historyDirectoryFd
    fsyncFd rootFd

unmarkTaskImages :: AttachmentStore -> TaskId -> IO ()
unmarkTaskImages store tid =
  ignore $ withAttachmentWriteLockAt (attachmentRoot (storeConfig store)) $ \rootFd -> do
    historyResult <- tryOpenDirAt rootFd ".history"
    case historyResult of
      Right (Just historyDirectoryFd) -> bracket (pure historyDirectoryFd) closeFd $ \fd -> do
        _ <- deleteFileAt fd (BS8.pack (T.unpack (taskIdText tid)))
        fsyncFd fd
        fsyncFd rootFd
      _ -> pure ()

taskHasImages :: AttachmentStore -> TaskId -> IO Bool
taskHasImages store tid = do
  result <-
    try (withAttachmentReadLockAt (attachmentRoot (storeConfig store)) $ \rootFd ->
      bracket
        (openFdAt (Just rootFd) ".history" ReadOnly directoryOpenFlags)
        closeFd
        $ \historyFd -> do
          historyStatus <- getFdStatus historyFd
          if not (isDirectory historyStatus)
            then pure False
            else
              bracket
                (openFdAt (Just historyFd) (T.unpack (taskIdText tid)) ReadOnly fileReadFlags)
                closeFd
                $ \markerFd -> isRegularFile <$> getFdStatus markerFd)
  case result of
    Right value -> pure value
    Left err
      | isDoesNotExistError err -> pure False
      | otherwise -> ioError err

verifyTaskAttachments :: AttachmentStore -> Task -> IO (Either Text ())
verifyTaskAttachments store task = do
  let attempt = currentAttempt task
  verify (attemptAttachments attempt)
  where
    verify [] = pure (Right ())
    verify (attachment : rest) = do
      checked <- loadAttachment store (taskId task) (attemptId (currentAttempt task)) attachment
      case checked of
        Left err -> pure (Left (attachmentErrorText err))
        Right _ -> verify rest

-- Remove unreferenced attachment files and empty directories older than the grace period.
reconcileAttachmentRoot :: AttachmentConfig -> [Task] -> Integer -> IO ()
reconcileAttachmentRoot config tasks graceSeconds = do
  now <- round <$> getPOSIXTime :: IO Integer
  let root = attachmentRoot config
      referenced =
        Set.fromList
          [ (taskIdText (taskId task), attemptIdText (attemptId attempt), attachmentId attachment)
          | task <- tasks
          , attempt <- NE.toList (taskAttempts task)
          , attachment <- attemptAttachments attempt
          ]
  rootExists <- doesDirectoryExist root
  when rootExists $ do
    taskEntries <- listDirectory root
    forM_ taskEntries $ \taskEntry -> do
      let taskPath = root </> taskEntry
      taskStatus <- try (getSymbolicLinkStatus taskPath) :: IO (Either IOException FileStatus)
      case taskStatus of
        Right status | isDirectory status && not (isSymbolicLink status) -> do
          attemptEntries <- listDirectory taskPath
          forM_ attemptEntries $ \attemptEntry -> do
            let attemptPath = taskPath </> attemptEntry
            attemptStatus <- try (getSymbolicLinkStatus attemptPath) :: IO (Either IOException FileStatus)
            case attemptStatus of
              Right aStatus | isDirectory aStatus && not (isSymbolicLink aStatus) -> do
                fileEntries <- listDirectory attemptPath
                forM_ fileEntries $ \fileEntry -> do
                  let filePath = attemptPath </> fileEntry
                      attachmentKey = (T.pack taskEntry, T.pack attemptEntry, T.pack (takeBaseName fileEntry))
                  fileStatus <- try (getSymbolicLinkStatus filePath) :: IO (Either IOException FileStatus)
                  case fileStatus of
                    Right fStatus | isRegularFile fStatus -> do
                      let mtime = round (modificationTimeHiRes fStatus) :: Integer
                      when (not (Set.member attachmentKey referenced) && now - mtime >= graceSeconds) $
                        ignore (removeFile filePath)
                    _ -> pure ()
                remaining <- listDirectory attemptPath
                when (null remaining) $ ignore (removeDirectory attemptPath)
              _ -> pure ()
          remainingTasks <- listDirectory taskPath
          when (null remainingTasks) $ ignore (removeDirectory taskPath)
        _ -> pure ()

attachmentPath :: AttachmentStore -> TaskId -> AttemptId -> Attachment -> FilePath
attachmentPath store tid aid attachment =
  attachmentRoot (storeConfig store)
    </> T.unpack (taskIdText tid)
    </> T.unpack (attemptIdText aid)
    </> T.unpack (attachmentId attachment)
    <> "."
    <> extensionFor (attachmentMediaType attachment)

