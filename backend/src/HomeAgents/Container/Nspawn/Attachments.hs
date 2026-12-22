{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module HomeAgents.Container.Nspawn.Attachments
  ( prepareAttachmentMount
  , removeAttachmentDirectory
  , attachmentTaskDirectory
  ) where

import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Exception (IOException, bracket, finally, try)
import Control.Monad (void, when)
import Data.Bits ((.&.))
import qualified Data.ByteString as BS
import qualified Data.Text as T
import HomeAgents.Attachment (attachmentAttemptIdText, attachmentExtension, maxAttachmentBytes, validAttachmentComponent)
import HomeAgents.Container.Nspawn.Types
import HomeAgents.GitHub.Sha256 (sha256Hex)
import HomeAgents.Types (Attachment (..), AttemptId, TaskId, attemptIdText, taskIdText)
import System.Directory (createDirectory, createDirectoryIfMissing, doesDirectoryExist, listDirectory, removeDirectory, removeDirectoryRecursive)
import System.Environment (lookupEnv)
import System.FilePath ((</>), takeDirectory)
import System.IO.Error (isAlreadyExistsError, isDoesNotExistError)
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.Files (FileStatus, deviceID, fileMode, fileOwner, fileSize, getFdStatus, getSymbolicLinkStatus, isDirectory, isRegularFile, isSymbolicLink, setFdMode)
import System.Posix.IO (OpenFileFlags (cloexec, creat, directory, exclusive, nofollow, nonBlock), OpenMode (ReadOnly, WriteOnly), closeFd, defaultFileFlags, openFd, openFdAt)
import qualified System.Posix.IO.ByteString as PIO
import System.Posix.Types (CUid, DeviceID, Fd (..))
import System.Posix.User (getEffectiveUserID)
import System.Posix.Unistd (fileSynchronise)

attachmentCopyGate :: MVar ()
attachmentCopyGate = unsafePerformIO (newMVar ())
{-# NOINLINE attachmentCopyGate #-}

maxHelperAttachmentBytes :: Integer
maxHelperAttachmentBytes = 512 * 1024 * 1024

maxHelperAttachmentEntries :: Integer
maxHelperAttachmentEntries = 4096

helperAttachmentUsage :: NspawnConfig -> IO (Maybe (Integer, Integer))
helperAttachmentUsage config = do
  helperUid <- getEffectiveUserID
  let root = nspawnWorkspaceRoot config </> "attachments"
  statusResult <- try (getSymbolicLinkStatus root) :: IO (Either IOException FileStatus)
  case statusResult of
    Left err
      | isDoesNotExistError err -> pure (Just (0, 0))
      | otherwise -> pure Nothing
    Right status
      | not (isDirectory status) || isSymbolicLink status || fileOwner status /= helperUid || (fileMode status .&. 0o022) /= 0 -> pure Nothing
      | otherwise -> scanDirectory root
  where
    scanDirectory path = do
      exists <- doesDirectoryExist path
      if not exists
        then pure (Just (0, 0))
        else do
          entriesResult <- try (listDirectory path) :: IO (Either IOException [FilePath])
          case entriesResult of
            Left _ -> pure Nothing
            Right entries -> do
              parts <- traverse (scanEntry path) entries
              pure (fmap (foldl addUsage (0, 0)) (sequence parts))
    scanEntry path entry = do
      let child = path </> entry
      statusResult <- try (getSymbolicLinkStatus child) :: IO (Either IOException FileStatus)
      case statusResult of
        Left _ -> pure Nothing
        Right status
          | isDirectory status && not (isSymbolicLink status) -> do
              childUsage <- scanDirectory child
              pure (fmap (\(bytes, entries) -> (bytes, entries + 1)) childUsage)
          | isRegularFile status -> pure (Just (fromIntegral (fileSize status), 1))
          | otherwise -> pure (Just (0, 0))
    addUsage (bytes, entries) (moreBytes, moreEntries) = (bytes + moreBytes, entries + moreEntries)

attachmentTaskDirectory :: NspawnConfig -> String -> FilePath
attachmentTaskDirectory config taskText =
  nspawnWorkspaceRoot config </> "attachments" </> taskText

pathExists :: FilePath -> IO Bool
pathExists path = do
  result <- try (getSymbolicLinkStatus path) :: IO (Either IOException FileStatus)
  pure $ case result of
    Left err -> not (isDoesNotExistError err)
    Right _ -> True

prepareAttachmentMount :: NspawnConfig -> TaskId -> LaunchMode -> [Attachment] -> IO (Either String (Maybe FilePath, [String]))
prepareAttachmentMount _ _ _ [] = pure (Right (Nothing, []))
prepareAttachmentMount config tid mode attachments@(firstAttachment : _) = do
  sourceRootResult <- lookupEnv "HOME_AGENTS_HELPER_ATTACHMENT_SOURCE_ROOT"
  case sourceRootResult of
    Nothing -> pure (Left "attachments_unavailable")
    Just sourceRoot ->
      case attachmentMountNames tid mode attachments firstAttachment of
        Left err -> pure (Left err)
        Right (taskText, attemptText) ->
          withAttachmentSourceRoot sourceRoot $ \rootFd rootStatus ->
            withMVar attachmentCopyGate $ \_ ->
              prepareMountLocked config mode taskText attemptText attachments rootFd rootStatus

attachmentMountNames :: TaskId -> LaunchMode -> [Attachment] -> Attachment -> Either String (T.Text, T.Text)
attachmentMountNames tid mode attachments firstAttachment =
  let taskText = taskIdText tid
      attemptText = case mode of
        FreshLaunch -> attachmentAttemptIdText firstAttachment
        ResumeLaunch aid _ -> attemptIdText aid
      validAttachment attachment =
        validAttachmentComponent (attachmentId attachment)
          && attachmentAttemptIdText attachment == attemptText
   in if validAttachmentComponent attemptText && all validAttachment attachments
        then Right (taskText, attemptText)
        else Left "invalid_attachment"

withAttachmentSourceRoot :: FilePath -> (Fd -> FileStatus -> IO (Either String a)) -> IO (Either String a)
withAttachmentSourceRoot sourceRoot action = do
  openedRoot <- try (openFd sourceRoot ReadOnly defaultFileFlags {directory = True, nofollow = True, cloexec = True, nonBlock = True}) :: IO (Either IOException Fd)
  case openedRoot of
    Left _ -> pure (Left "attachment_copy_failed")
    Right sourceRootFd -> bracket (pure sourceRootFd) closeFd $ \rootFd -> do
      rootStatusResult <- try (getFdStatus rootFd) :: IO (Either IOException FileStatus)
      case rootStatusResult of
        Left _ -> pure (Left "attachment_copy_failed")
        Right rootStatus
          | not (isDirectory rootStatus) || isSymbolicLink rootStatus -> pure (Left "attachment_copy_failed")
          | otherwise -> action rootFd rootStatus

prepareMountLocked :: NspawnConfig -> LaunchMode -> T.Text -> T.Text -> [Attachment] -> Fd -> FileStatus -> IO (Either String (Maybe FilePath, [String]))
prepareMountLocked config mode taskText attemptText attachments rootFd rootStatus = do
  let taskDir = attachmentTaskDirectory config (T.unpack taskText)
      destDir = taskDir </> T.unpack attemptText
      rootOwner = fileOwner rootStatus
      rootDevice = deviceID rootStatus
  rootCheck <- validateResumeTaskDir config mode taskDir
  case rootCheck of
    Left reason -> pure (Left reason)
    Right () -> do
      destinationExists <- destinationExistsFor mode taskDir destDir
      if destinationExists
        then pure (Left "already_started")
        else do
          usage <- helperAttachmentUsage config
          case checkAttachmentUsage config usage attachments of
            Left reason -> pure (Left reason)
            Right () -> do
              dirResult <- try (createAttachmentDestination mode taskDir destDir)
              case dirResult of
                Left err
                  | isAlreadyExistsError err -> pure (Left "already_started")
                  | otherwise -> pure (Left "attachment_copy_failed")
                Right () ->
                  copyAttachmentDestination
                    config
                    taskDir
                    destDir
                    taskText
                    attemptText
                    attachments
                    rootOwner
                    rootDevice
                    rootFd

destinationExistsFor :: LaunchMode -> FilePath -> FilePath -> IO Bool
destinationExistsFor mode taskDir destDir =
  case mode of
    FreshLaunch -> pathExists taskDir
    ResumeLaunch _ _ -> pathExists destDir

checkAttachmentUsage :: NspawnConfig -> Maybe (Integer, Integer) -> [Attachment] -> Either String ()
checkAttachmentUsage _ Nothing _ = Left "attachment_storage_full"
checkAttachmentUsage _ (Just (usedBytes, usedEntries)) attachments
  | usedBytes + newBytes > maxHelperAttachmentBytes || usedEntries + newEntries > maxHelperAttachmentEntries =
      Left "attachment_storage_full"
  | otherwise = Right ()
  where
    newBytes = sum (map (toInteger . attachmentSize) attachments)
    newEntries = toInteger (length attachments) + 2

createAttachmentDestination :: LaunchMode -> FilePath -> FilePath -> IO ()
createAttachmentDestination mode taskDir destDir = do
  helperUid <- getEffectiveUserID
  let attachmentsRoot = takeDirectory taskDir
  createDirectoryIfMissing True attachmentsRoot
  rootStatus <- getSymbolicLinkStatus attachmentsRoot
  when (not (isDirectory rootStatus) || isSymbolicLink rootStatus || fileOwner rootStatus /= helperUid || (fileMode rootStatus .&. 0o022) /= 0) $
    ioError (userError "unsafe attachment storage root")
  case mode of
    FreshLaunch -> createDirectory taskDir >> createDirectory destDir
    ResumeLaunch _ _ -> do
      taskExists <- pathExists taskDir
      when taskExists $ do
        taskStatus <- getSymbolicLinkStatus taskDir
        when (not (isDirectory taskStatus) || isSymbolicLink taskStatus || fileOwner taskStatus /= helperUid || (fileMode taskStatus .&. 0o022) /= 0) $
          ioError (userError "unsafe task attachment directory")
      createDirectoryIfMissing True taskDir
      createDirectory destDir

copyAttachmentDestination ::
  NspawnConfig ->
  FilePath ->
  FilePath ->
  T.Text ->
  T.Text ->
  [Attachment] ->
  CUid ->
  DeviceID ->
  Fd ->
  IO (Either String (Maybe FilePath, [String]))
copyAttachmentDestination config taskDir destDir taskText attemptText attachments rootOwner rootDevice rootFd = do
  result <- try $ do
    helperUid <- getEffectiveUserID
    destFd <- openFd destDir ReadOnly defaultFileFlags {directory = True, nofollow = True, cloexec = True, nonBlock = True}
    bracket (pure destFd) closeFd $ \destDirectoryFd -> do
      destStatus <- getFdStatus destDirectoryFd
      if not (isDirectory destStatus) || fileOwner destStatus /= helperUid
        then pure (Left "attachment_copy_failed")
        else do
          copied <-
            withAttachmentDir rootOwner rootDevice rootFd (T.unpack taskText) $ \taskFd ->
              withAttachmentDir rootOwner rootDevice taskFd (T.unpack attemptText) $ \attemptFd ->
                copyAll rootOwner rootDevice attemptFd destDirectoryFd attachments
          case copied of
            Left reason -> pure (Left reason)
            Right () -> do
              setFdMode destDirectoryFd 0o555
              fileSynchronise destDirectoryFd
              pure (Right (Just destDir, map (attachmentMountReference attachments) attachments))
  case result of
    Left (_ :: IOException) -> cleanupPartial >> pure (Left "attachment_copy_failed")
    Right (Left reason) -> cleanupPartial >> pure (Left reason)
    Right value -> pure value
  where
    cleanupPartial = do
      void (try (removeDirectoryRecursive destDir) :: IO (Either IOException ()))
      void (try (removeDirectory taskDir) :: IO (Either IOException ()))
    attachmentMountReference _ attachment =
      "@/attachments/" <> T.unpack (attachmentId attachment) <> "." <> attachmentExtension attachment

validateResumeTaskDir :: NspawnConfig -> LaunchMode -> FilePath -> IO (Either String ())
validateResumeTaskDir config mode taskDir = do
  helperUid <- getEffectiveUserID
  let root = nspawnWorkspaceRoot config </> "attachments"
  rootResult <- try $ do
    createDirectoryIfMissing True root
    status <- getSymbolicLinkStatus root
    when (not (isDirectory status) || isSymbolicLink status || fileOwner status /= helperUid || (fileMode status .&. 0o022) /= 0) $
      ioError (userError "unsafe attachment storage root")
  case rootResult of
    Left (_ :: IOException) -> pure (Left "attachment_copy_failed")
    Right () -> case mode of
      FreshLaunch -> pure (Right ())
      ResumeLaunch _ _ -> do
        statusResult <- try (getSymbolicLinkStatus taskDir) :: IO (Either IOException FileStatus)
        pure $ case statusResult of
          Left err
            | isDoesNotExistError err -> Right ()
            | otherwise -> Left "attachment_copy_failed"
          Right status
            | isDirectory status
            , not (isSymbolicLink status)
            , fileOwner status == helperUid
            , (fileMode status .&. 0o022) == 0 -> Right ()
            | otherwise -> Left "attachment_copy_failed"

copyAll :: CUid -> DeviceID -> Fd -> Fd -> [Attachment] -> IO (Either String ())
copyAll _ _ _ _ [] = pure (Right ())
copyAll rootOwner rootDevice attemptFd destFd (attachment : rest) = do
  let fileName = T.unpack (attachmentId attachment) <> "." <> attachmentExtension attachment
  copied <- copyAttachmentFile rootOwner rootDevice attemptFd destFd fileName attachment
  case copied of
    Left reason -> pure (Left reason)
    Right () -> copyAll rootOwner rootDevice attemptFd destFd rest

withAttachmentDir :: CUid -> DeviceID -> Fd -> String -> (Fd -> IO (Either String a)) -> IO (Either String a)
withAttachmentDir expectedOwner expectedDevice parent name action = do
  opened <- try (openFdAt (Just parent) name ReadOnly defaultFileFlags {directory = True, nofollow = True, cloexec = True, nonBlock = True}) :: IO (Either IOException Fd)
  case opened of
    Left _ -> pure (Left "attachment_copy_failed")
    Right fd -> do
      statusResult <- try (getFdStatus fd) :: IO (Either IOException FileStatus)
      case statusResult of
        Right status
          | isDirectory status && not (isSymbolicLink status)
          , fileOwner status == expectedOwner
          , deviceID status == expectedDevice ->
              action fd `finally` closeFd fd
        _ -> closeFd fd >> pure (Left "attachment_copy_failed")

writeAllFd :: Fd -> BS.ByteString -> IO ()
writeAllFd fd bytes
  | BS.null bytes = pure ()
  | otherwise = do
      written <- PIO.fdWrite fd bytes
      when (written <= 0) (ioError (userError "cannot write attachment"))
      writeAllFd fd (BS.drop (fromIntegral written) bytes)

copyAttachmentFile :: CUid -> DeviceID -> Fd -> Fd -> String -> Attachment -> IO (Either String ())
copyAttachmentFile expectedOwner expectedDevice attemptFd destFd fileName attachment = do
  if attachmentSize attachment <= 0 || attachmentSize attachment > maxAttachmentBytes
    then pure (Left "attachment_copy_failed")
    else do
      opened <- try (openFdAt (Just attemptFd) fileName ReadOnly defaultFileFlags {nofollow = True, cloexec = True, nonBlock = True}) :: IO (Either IOException Fd)
      case opened of
        Left _ -> pure (Left "attachment_copy_failed")
        Right fileFd -> bracket (pure fileFd) closeFd $ \fd -> do
          statusResult <- try (getFdStatus fd) :: IO (Either IOException FileStatus)
          case statusResult of
            Right status
              | isRegularFile status
              , fileOwner status == expectedOwner
              , deviceID status == expectedDevice
              , fileSize status == fromIntegral (attachmentSize attachment) -> do
                  bytesResult <- readAttachmentBytes fd (attachmentSize attachment)
                  case bytesResult of
                    Left reason -> pure (Left reason)
                    Right bytes
                      | T.pack (sha256Hex bytes) /= attachmentSha256 attachment -> pure (Left "attachment_copy_failed")
                      | otherwise -> do
                          writeResult <- try $ do
                            destFile <- openFdAt (Just destFd) fileName WriteOnly defaultFileFlags {creat = Just 0o600, exclusive = True, nofollow = True, cloexec = True, nonBlock = True}
                            bracket (pure destFile) closeFd $ \destinationHandle -> do
                              writeAllFd destinationHandle bytes
                              setFdMode destinationHandle 0o444
                              fileSynchronise destinationHandle
                          pure $ either (const (Left "attachment_copy_failed")) (const (Right ())) (writeResult :: Either IOException ())
            _ -> pure (Left "attachment_copy_failed")

readAttachmentBytes :: Fd -> Int -> IO (Either String BS.ByteString)
readAttachmentBytes fd expectedSize = go 0 []
  where
    go total chunks
      | total == expectedSize = pure (Right (BS.concat (reverse chunks)))
      | total > expectedSize = pure (Left "attachment_copy_failed")
      | otherwise = do
          let remaining = expectedSize - total
          chunkResult <- try (PIO.fdRead fd (fromIntegral (min remaining 65536))) :: IO (Either IOException BS.ByteString)
          case chunkResult of
            Left _ -> pure (Left "attachment_copy_failed")
            Right chunk
              | BS.null chunk -> pure (Left "attachment_copy_failed")
              | otherwise -> go (total + BS.length chunk) (chunk : chunks)

removeAttachmentDirectory :: NspawnConfig -> TaskId -> LaunchMode -> [Attachment] -> IO ()
removeAttachmentDirectory _ _ _ [] = pure ()
removeAttachmentDirectory config tid mode _ = do
  let taskDir = attachmentTaskDirectory config (T.unpack (taskIdText tid))
      path = case mode of
        FreshLaunch -> taskDir
        ResumeLaunch aid _ -> taskDir </> T.unpack (attemptIdText aid)
  void (try (removeDirectoryRecursive path) :: IO (Either IOException ()))

