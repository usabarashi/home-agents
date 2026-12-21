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
  , attachmentStoreEnabled
  , attachmentStoreRoot
  , storeUploads
  , loadAttachment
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
  , defaultAttachmentQuotaEntries
  , attachmentModelSupportsImages
  , markTaskImages
  , unmarkTaskImages
  , taskHasImages
  ) where

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar, withMVar)
import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVarIO, writeTVar)
import Control.Exception (IOException, catch, finally, try)
import Control.Monad (forM, forM_, unless, when)
import Data.Aeson (FromJSON (..), Value, withObject, (.:), (.:?), (.=))
import Data.Aeson.Key (toText)
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (Parser)
import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Internal as BSI
import qualified Data.ByteString.Char8 as BS8
import Data.Char (isControl)
import Data.List (foldl')
import qualified Data.List.NonEmpty as NE
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word32, Word8)
import Foreign.Ptr (Ptr)
import Foreign.Storable (pokeByteOff)
import HomeAgents.GitHub.Sha256 (sha256Hex)
import HomeAgents.Types
import HomeAgents.Types.Attachment (Attachment (..))
import Network.HTTP.Types (Status, mkStatus, status400, status404, status409, status413, status415, status500)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, listDirectory, removeDirectory, removeFile)
import System.FilePath ((</>), takeBaseName)
import System.Posix.Files (FileStatus, createLink, fileSize, getSymbolicLinkStatus, isDirectory, isRegularFile, isSymbolicLink, modificationTimeHiRes, setFileMode)
import System.IO (SeekMode (AbsoluteSeek))
import System.IO.Error (isDoesNotExistError)
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.IO (LockRequest (WriteLock), OpenFileFlags (creat, directory, nofollow), OpenMode (ReadOnly, ReadWrite), closeFd, defaultFileFlags, openFd, setLock)
import System.Posix.Types (Fd)
import System.Posix.Unistd (fileSynchronise)

maxAttachmentsPerRequest :: Int
maxAttachmentsPerRequest = 4

maxAttachmentBytes :: Int
maxAttachmentBytes = 4 * 1024 * 1024

maxAttachmentTotalBytes :: Int
maxAttachmentTotalBytes = 8 * 1024 * 1024

maxAttachmentDimension :: Int
maxAttachmentDimension = 8192

maxAttachmentPixels :: Int
maxAttachmentPixels = 33 * 1000 * 1000

defaultAttachmentQuotaBytes :: Int
defaultAttachmentQuotaBytes = 512 * 1024 * 1024

defaultAttachmentQuotaEntries :: Int
defaultAttachmentQuotaEntries = 4096

data AttachmentUpload = AttachmentUpload
  { uploadName :: Maybe Text
  , uploadMediaType :: Text
  , uploadData :: Text
  }
  deriving stock (Eq, Show)

instance FromJSON AttachmentUpload where
  parseJSON = withObject "AttachmentUpload" $ \objectValue -> do
    rejectCaseVariants objectValue
    name <- objectValue .:? "name"
    mediaType <- objectValue .: "media_type"
    dataValue <- objectValue .: "data"
    pure (AttachmentUpload name mediaType dataValue)

rejectCaseVariants :: KM.KeyMap Value -> Parser ()
rejectCaseVariants objectValue =
  let fields = ["name", "media_type", "data"]
      badKeys =
        [ toText key
        | (key, _) <- KM.toList objectValue
        , let lower = T.toLower (toText key)
        , lower `elem` fields && toText key /= lower
        ]
   in unless (null badKeys) (fail "invalid attachment field")

data AttachmentConfig = AttachmentConfig
  { attachmentEnabled :: Bool
  , attachmentRoot :: FilePath
  , attachmentQuotaBytes :: Int
  , attachmentQuotaEntries :: Int
  , attachmentImageModels :: [Text]
  , attachmentDefaultModel :: Text
  }
  deriving stock (Eq, Show)

data Usage = Usage
  { usageBytes :: Int
  , usageEntries :: Int
  }
  deriving stock (Eq, Show)

data AttachmentStore = AttachmentStore
  { storeConfig :: AttachmentConfig
  , storeLock :: MVar ()
  , storeUsage :: TVar Usage
  , storeLockFd :: Maybe Fd
  }

data AttachmentError
  = AttachmentsUnavailable
  | InvalidAttachment Text
  | UnsupportedAttachmentType Text
  | AttachmentTooLarge Text
  | TooManyAttachments
  | InsufficientStorage
  | AttachmentNotFound
  | AttachmentStorageError Text
  deriving stock (Eq, Show)

attachmentErrorStatus :: AttachmentError -> Status
attachmentErrorStatus err = case err of
  AttachmentsUnavailable -> status409
  InvalidAttachment _ -> status400
  UnsupportedAttachmentType _ -> status415
  AttachmentTooLarge _ -> status413
  TooManyAttachments -> status400
  InsufficientStorage -> mkStatus 507 "Insufficient Storage"
  AttachmentNotFound -> status404
  AttachmentStorageError _ -> status500

attachmentErrorCode :: AttachmentError -> Text
attachmentErrorCode err = case err of
  AttachmentsUnavailable -> "attachments_unavailable"
  InvalidAttachment _ -> "invalid_attachment"
  UnsupportedAttachmentType _ -> "unsupported_attachment_type"
  AttachmentTooLarge _ -> "attachment_too_large"
  TooManyAttachments -> "too_many_attachments"
  InsufficientStorage -> "insufficient_storage"
  AttachmentNotFound -> "attachment_not_found"
  AttachmentStorageError _ -> "attachment_storage_error"

attachmentErrorText :: AttachmentError -> Text
attachmentErrorText err = case err of
  AttachmentsUnavailable -> "attachments are not enabled"
  InvalidAttachment message -> message
  UnsupportedAttachmentType mediaType -> "unsupported attachment media type: " <> mediaType
  AttachmentTooLarge message -> message
  TooManyAttachments -> "too many attachments"
  InsufficientStorage -> "insufficient attachment storage"
  AttachmentNotFound -> "attachment not found"
  AttachmentStorageError message -> message

defaultAttachmentConfig :: FilePath -> AttachmentConfig
defaultAttachmentConfig logRoot =
  AttachmentConfig
    { attachmentEnabled = False
    , attachmentRoot = logRoot </> "attachments"
    , attachmentQuotaBytes = defaultAttachmentQuotaBytes
    , attachmentQuotaEntries = defaultAttachmentQuotaEntries
    , attachmentImageModels = []
    , attachmentDefaultModel = ""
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
              initial <- scanUsage root
              usage <- newTVarIO (maybe (Usage (attachmentQuotaBytes config + 1) (attachmentQuotaEntries config + 1)) id initial)
              lock <- newMVar ()
              pure (AttachmentStore config lock usage (Just lockFd))

refreshAttachmentUsage :: AttachmentStore -> IO ()
refreshAttachmentUsage store = do
  scanned <- scanUsage (attachmentRoot (storeConfig store))
  withMVar (storeLock store) $ \_ ->
    atomically $ writeTVar (storeUsage store) (maybe (Usage (attachmentQuotaBytes (storeConfig store) + 1) (attachmentQuotaEntries (storeConfig store) + 1)) id scanned)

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
              let visibleEntries = if path == root then filter (`notElem` [".lock", ".history"]) entries else entries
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

data ValidatedAttachment = ValidatedAttachment
  { validatedName :: Maybe Text
  , validatedMediaType :: Text
  , validatedBytes :: BS.ByteString
  , validatedExtension :: String
  , validatedSha256 :: Text
  }

storeUploads :: AttachmentStore -> TaskId -> AttemptId -> [AttachmentUpload] -> IO (Either AttachmentError [Attachment])
storeUploads store tid aid uploads
  | null uploads = pure (Right [])
  | not (attachmentStoreEnabled store) = pure (Left AttachmentsUnavailable)
  | length uploads > maxAttachmentsPerRequest = pure (Left TooManyAttachments)
  | otherwise =
      case validateUploads uploads of
        Left err -> pure (Left err)
        Right validated -> storeValidated store tid aid validated

validateUploads :: [AttachmentUpload] -> Either AttachmentError [ValidatedAttachment]
validateUploads uploads = do
  validated <- traverse validateOne uploads
  let totalBytes = sum (map (BS.length . validatedBytes) validated)
  when (totalBytes > maxAttachmentTotalBytes) $
    Left (AttachmentTooLarge "attachments total size exceeds limit")
  pure validated
  where
    validateOne upload = do
      let mediaType = uploadMediaType upload
          raw = uploadData upload
      unless (mediaType `elem` supportedMediaTypes) $
        Left (UnsupportedAttachmentType mediaType)
      case uploadName upload of
        Nothing -> pure ()
        Just name
          | T.null name || T.length name > 255 || T.any (\c -> isControl c || c == '/' || c == '\\') name ->
              Left (InvalidAttachment "invalid attachment name")
          | otherwise -> pure ()
      when (T.length raw > maxBase64Length maxAttachmentBytes) $
        Left (AttachmentTooLarge "attachment is too large")
      bytes <- case decodeBase64Strict (TE.encodeUtf8 raw) of
        Left message -> Left (InvalidAttachment message)
        Right value -> Right value
      when (BS.null bytes) $ Left (InvalidAttachment "attachment is empty")
      when (BS.length bytes > maxAttachmentBytes) $
        Left (AttachmentTooLarge "attachment is too large")
      let extension = extensionFor mediaType
      case validateImage mediaType bytes of
        Left err -> Left err
        Right () -> pure ()
      pure
        ValidatedAttachment
          { validatedName = uploadName upload
          , validatedMediaType = mediaType
          , validatedBytes = bytes
          , validatedExtension = extension
          , validatedSha256 = T.pack (sha256Hex bytes)
          }

supportedMediaTypes :: [Text]
supportedMediaTypes = ["image/png", "image/jpeg", "image/webp"]

attachmentExtension :: Attachment -> String
attachmentExtension attachment = extensionFor (attachmentMediaType attachment)

validAttachmentComponent :: Text -> Bool
validAttachmentComponent value =
  not (T.null value)
    && T.length value <= 255
    && value /= "."
    && value /= ".."
    && T.all (\c -> c /= '/' && c /= '\\' && c /= '\0') value

attachmentAttemptIdText :: Attachment -> Text
attachmentAttemptIdText attachment =
  let raw = T.drop 4 (attachmentId attachment)
      (prefix, suffix) = T.breakOnEnd "_" raw
   in if T.null suffix then raw else T.dropEnd 1 prefix

extensionFor :: Text -> String
extensionFor mediaType = case mediaType of
  "image/png" -> "png"
  "image/jpeg" -> "jpg"
  "image/webp" -> "webp"
  _ -> "bin"

maxBase64Length :: Int -> Int
maxBase64Length decodedBytes = ((decodedBytes + 2) `div` 3) * 4

storeValidated :: AttachmentStore -> TaskId -> AttemptId -> [ValidatedAttachment] -> IO (Either AttachmentError [Attachment])
storeValidated store tid aid validated = withMVar (storeLock store) $ \_ -> do
  usage <- readTVarIO (storeUsage store)
  let config = storeConfig store
      root = attachmentRoot config
      taskDirectory = root </> T.unpack (taskIdText tid)
      attemptDirectory = taskDirectory </> T.unpack (attemptIdText aid)
      newBytes = sum (map (BS.length . validatedBytes) validated)
  taskDirectoryExists <- doesDirectoryExist taskDirectory
  let newEntries = length validated + 1 + (if taskDirectoryExists then 0 else 1)
  if usageBytes usage + newBytes > attachmentQuotaBytes config || usageEntries usage + newEntries > attachmentQuotaEntries config
    then pure (Left InsufficientStorage)
    else do
      created <- try $ do
        attemptExists <- pathExists attemptDirectory
        when attemptExists (ioError (userError "attachment attempt directory already exists"))
        ensureSafeDirectory root
        ensureSafeDirectory taskDirectory
        ensureSafeDirectory attemptDirectory
        attachments <- forM (zip [0 ..] validated) $ \(index, item) -> do
          let attachmentId = "att_" <> T.unpack (attemptIdText aid) <> "_" <> show index
              finalPath = attemptDirectory </> attachmentId <> "." <> validatedExtension item
              temporaryPath = finalPath <> ".tmp"
          BS.writeFile temporaryPath (validatedBytes item)
          setFileMode temporaryPath 0o600
          publishTempFile temporaryPath finalPath
          pure
            Attachment
              { attachmentId = T.pack attachmentId
              , attachmentName = validatedName item
              , attachmentMediaType = validatedMediaType item
              , attachmentSize = BS.length (validatedBytes item)
              , attachmentSha256 = validatedSha256 item
              }
        mapM_ fsyncDirectory [attemptDirectory, taskDirectory, root]
        pure attachments
      case created of
        Left exception -> do
          cleanupAttemptDirectory attemptDirectory
          pure (Left (AttachmentStorageError (T.pack (show (exception :: IOException)))))
        Right attachments -> do
          atomically $ modifyTVar' (storeUsage store) (\current -> current {usageBytes = usageBytes current + newBytes, usageEntries = usageEntries current + newEntries})
          pure (Right attachments)

pathExists :: FilePath -> IO Bool
pathExists path = do
  result <- try (getSymbolicLinkStatus path) :: IO (Either IOException FileStatus)
  pure $ case result of
    Left err -> not (isDoesNotExistError err)
    Right _ -> True

ensureSafeDirectory :: FilePath -> IO ()
ensureSafeDirectory path = do
  exists <- doesDirectoryExist path
  if exists
    then do
      status <- getSymbolicLinkStatus path
      unless (isDirectory status) (ioError (userError "attachment directory is not a directory"))
    else do
      createDirectoryIfMissing True path
      status <- getSymbolicLinkStatus path
      unless (isDirectory status) (ioError (userError "attachment directory is not a directory"))
      setFileMode path 0o700

fsyncDirectory :: FilePath -> IO ()
fsyncDirectory path = do
  fd <- openFd path ReadOnly defaultFileFlags {directory = True, nofollow = True}
  fileSynchronise fd `finally` closeFd fd

publishTempFile :: FilePath -> FilePath -> IO ()
publishTempFile temporaryPath finalPath = do
  fd <- openFd temporaryPath ReadOnly defaultFileFlags {nofollow = True}
  fileSynchronise fd `finally` closeFd fd
  createLink temporaryPath finalPath
  removeFile temporaryPath

cleanupAttemptDirectory :: FilePath -> IO ()
cleanupAttemptDirectory directory = do
  entriesResult <- try (listDirectory directory) :: IO (Either IOException [FilePath])
  case entriesResult of
    Left _ -> pure ()
    Right entries -> do
      forM_ entries $ \entry -> do
        let path = directory </> entry
        statusResult <- try (getSymbolicLinkStatus path) :: IO (Either IOException FileStatus)
        case statusResult of
          Right status | isRegularFile status -> ignore (removeFile path)
          _ -> pure ()
      ignore (removeDirectory directory)

ignore :: IO () -> IO ()
ignore action = do
  _ <- try action :: IO (Either IOException ())
  pure ()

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
  | otherwise = do
      let path = attachmentPath store tid aid attachment
      statusResult <- try (getSymbolicLinkStatus path) :: IO (Either IOException FileStatus)
      case statusResult of
        Left _ -> pure (Left (AttachmentStorageError "attachment file is missing"))
        Right status
          | not (isRegularFile status) -> pure (Left (AttachmentStorageError "attachment is not a regular file"))
          | fileSize status /= fromIntegral (attachmentSize attachment) -> pure (Left (AttachmentStorageError "attachment size mismatch"))
          | otherwise -> do
              bytesResult <- try (BS.readFile path) :: IO (Either IOException BS.ByteString)
              case bytesResult of
                Left exception -> pure (Left (AttachmentStorageError (T.pack (show exception))))
                Right bytes
                  | BS.length bytes /= attachmentSize attachment -> pure (Left (AttachmentStorageError "attachment size mismatch"))
                  | T.pack (sha256Hex bytes) /= attachmentSha256 attachment -> pure (Left (AttachmentStorageError "attachment integrity check failed"))
                  | otherwise -> pure (Right (attachmentMediaType attachment, bytes))

deleteAttachments :: AttachmentStore -> TaskId -> AttemptId -> [Attachment] -> IO ()
deleteAttachments store tid aid attachments
  | null attachments = pure ()
  | otherwise = do
      let removable = filter (validAttachmentComponent . attachmentId) attachments
          directory = attachmentRoot (storeConfig store) </> T.unpack (taskIdText tid) </> T.unpack (attemptIdText aid)
          removedBytes = sum (map attachmentSize removable)
          removedEntries = length removable + 1
      unless (null removable) $ do
        forM_ removable $ \attachment -> ignore (removeFile (attachmentPath store tid aid attachment))
        ignore (removeDirectory directory)
        withMVar (storeLock store) $ \_ ->
          atomically $ modifyTVar' (storeUsage store) $ \current ->
            current
              { usageBytes = max 0 (usageBytes current - removedBytes)
              , usageEntries = max 0 (usageEntries current - removedEntries)
              }

attachmentModelSupportsImages :: AttachmentStore -> Maybe Text -> Bool
attachmentModelSupportsImages store modelOverride =
  let config = storeConfig store
      effectiveModel = maybe (attachmentDefaultModel config) id modelOverride
   in "*" `elem` attachmentImageModels config || effectiveModel `elem` attachmentImageModels config

historyDirectory :: AttachmentStore -> FilePath
historyDirectory store = attachmentRoot (storeConfig store) </> ".history"

markTaskImages :: AttachmentStore -> TaskId -> IO ()
markTaskImages store tid = do
  let directory = historyDirectory store
      path = directory </> T.unpack (taskIdText tid)
  createDirectoryIfMissing True directory
  setFileMode directory 0o700
  BS.writeFile path ("1\n")
  setFileMode path 0o600

unmarkTaskImages :: AttachmentStore -> TaskId -> IO ()
unmarkTaskImages store tid =
  ignore (removeFile (historyDirectory store </> T.unpack (taskIdText tid)))

taskHasImages :: AttachmentStore -> TaskId -> IO Bool
taskHasImages store tid = doesFileExist (historyDirectory store </> T.unpack (taskIdText tid))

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

-- Base64 ---------------------------------------------------------------------

decodeBase64Strict :: BS.ByteString -> Either Text BS.ByteString
decodeBase64Strict raw
  | BS.null raw = Right BS.empty
  | BS.length raw `mod` 4 /= 0 = Left "attachment data is not valid Base64"
  | otherwise = do
      let (prefix, padding) = BS.span (/= 61) raw
          paddingLength = BS.length padding
          expectedLength = (BS.length raw * 3) `div` 4 - paddingLength
      when (paddingLength > 2) $ Left "attachment data is not valid Base64"
      when (not (BS.all (== 61) padding)) $ Left "attachment data is not valid Base64"
      when (BS.length prefix `mod` 4 == 1) $ Left "attachment data is not valid Base64"
      when (expectedLength < 0) $ Left "attachment data is not valid Base64"
      validateBase64Prefix prefix paddingLength
      pure (BSI.unsafeCreate expectedLength (fillBase64 prefix expectedLength))

validateBase64Prefix :: BS.ByteString -> Int -> Either Text ()
validateBase64Prefix prefix paddingLength = go 0 Nothing
  where
    lengthValue = BS.length prefix
    go index lastValue
      | index >= lengthValue =
          case (paddingLength, lastValue) of
            (0, _) -> Right ()
            (1, Just value) | value .&. 0x03 == 0 -> Right ()
            (2, Just value) | value .&. 0x0F == 0 -> Right ()
            _ -> Left "attachment data is not valid Base64"
      | otherwise =
          case decodeBase64Value (BS.index prefix index) of
            Nothing -> Left "attachment data is not valid Base64"
            Just value -> go (index + 1) (Just value)

fillBase64 :: BS.ByteString -> Int -> Ptr Word8 -> IO ()
fillBase64 prefix expectedLength ptr = go 0 0
  where
    lengthValue = BS.length prefix
    go inputOffset outputOffset
      | outputOffset >= expectedLength = pure ()
      | inputOffset + 4 <= lengthValue = do
          let a = valueAt inputOffset
              b = valueAt (inputOffset + 1)
              c = valueAt (inputOffset + 2)
              d = valueAt (inputOffset + 3)
              combined =
                (fromIntegral a `shiftL` 18)
                  .|. (fromIntegral b `shiftL` 12)
                  .|. (fromIntegral c `shiftL` 6)
                  .|. fromIntegral d :: Word32
          pokeByteOff ptr outputOffset (fromIntegral ((combined `shiftR` 16) .&. 0xFF) :: Word8)
          pokeByteOff ptr (outputOffset + 1) (fromIntegral ((combined `shiftR` 8) .&. 0xFF) :: Word8)
          pokeByteOff ptr (outputOffset + 2) (fromIntegral (combined .&. 0xFF) :: Word8)
          go (inputOffset + 4) (outputOffset + 3)
      | otherwise = do
          let a = valueAt inputOffset
              b = valueAt (inputOffset + 1)
          pokeByteOff ptr outputOffset (fromIntegral ((a `shiftL` 2) .|. (b `shiftR` 4)) :: Word8)
          when (inputOffset + 2 < lengthValue) $ do
            let c = valueAt (inputOffset + 2)
            pokeByteOff ptr (outputOffset + 1) (fromIntegral (((b .&. 0x0F) `shiftL` 4) .|. (c `shiftR` 2)) :: Word8)
    valueAt index = maybe 0 id (decodeBase64Value (BS.index prefix index))

decodeBase64Value :: Word8 -> Maybe Word8
decodeBase64Value byte
  | byte >= 65 && byte <= 90 = Just (byte - 65)
  | byte >= 97 && byte <= 122 = Just (byte - 71)
  | byte >= 48 && byte <= 57 = Just (byte + 4)
  | byte == 43 = Just 62
  | byte == 47 = Just 63
  | otherwise = Nothing


-- Image validation -----------------------------------------------------------

validateImage :: Text -> BS.ByteString -> Either AttachmentError ()
validateImage mediaType bytes = case mediaType of
  "image/png" -> validatePng bytes
  "image/jpeg" -> validateJpeg bytes
  "image/webp" -> validateWebp bytes
  _ -> Left (UnsupportedAttachmentType mediaType)

checkDimensions :: Int -> Int -> Either AttachmentError ()
checkDimensions width height
  | width <= 0 || height <= 0 = Left (InvalidAttachment "invalid image dimensions")
  | width > maxAttachmentDimension || height > maxAttachmentDimension = Left (AttachmentTooLarge "image dimensions exceed limit")
  | width * height > maxAttachmentPixels = Left (AttachmentTooLarge "image pixel count exceeds limit")
  | otherwise = Right ()

validatePng :: BS.ByteString -> Either AttachmentError ()
validatePng bytes
  | BS.length bytes < 33 || BS.take 8 bytes /= BS.pack [137, 80, 78, 71, 13, 10, 26, 10] =
      Left (InvalidAttachment "invalid PNG data")
  | beWord32At bytes 8 /= 13 || BS.take 4 (BS.drop 12 bytes) /= "IHDR" =
      Left (InvalidAttachment "PNG does not start with IHDR")
  | otherwise = do
      let (width, height) = (fromIntegral (beWord32At bytes 16), fromIntegral (beWord32At bytes 20)) :: (Int, Int)
      checkDimensions width height
      scanChunks (BS.drop 8 bytes)
  where
    scanChunks remaining
      | BS.length remaining < 12 = Left (InvalidAttachment "truncated PNG chunk")
      | otherwise =
          let chunkLength = fromIntegral (beWord32At remaining 0) :: Int
              chunkType = BS.take 4 (BS.drop 4 remaining)
              total = 12 + chunkLength
           in if chunkLength < 0 || BS.length remaining < total
                then Left (InvalidAttachment "truncated PNG chunk")
                else if chunkType == "acTL"
                  then Left (InvalidAttachment "animated PNG is not supported")
                  else if chunkType == "IEND"
                    then Right ()
                    else scanChunks (BS.drop total remaining)

validateJpeg :: BS.ByteString -> Either AttachmentError ()
validateJpeg bytes
  | BS.length bytes < 4 || BS.take 2 bytes /= BS.pack [0xFF, 0xD8] =
      Left (InvalidAttachment "invalid JPEG data")
  | otherwise = scan 2 Nothing
  where
    scan offset found
      | offset + 1 >= BS.length bytes = Left (InvalidAttachment "truncated JPEG data")
      | BS.index bytes offset /= 0xFF = Left (InvalidAttachment "invalid JPEG marker")
      | otherwise =
          let marker = BS.index bytes (offset + 1)
           in case marker of
                0xD9 -> case found of
                  Just () -> Right ()
                  Nothing -> Left (InvalidAttachment "JPEG has no frame header")
                0x01 -> scan (offset + 2) found
                0xD0 -> scan (offset + 2) found
                0xD1 -> scan (offset + 2) found
                0xD2 -> scan (offset + 2) found
                0xD3 -> scan (offset + 2) found
                0xD4 -> scan (offset + 2) found
                0xD5 -> scan (offset + 2) found
                0xD6 -> scan (offset + 2) found
                0xD7 -> scan (offset + 2) found
                _
                  | marker >= 0xD0 && marker <= 0xD9 -> scan (offset + 2) found
                  | offset + 3 >= BS.length bytes -> Left (InvalidAttachment "truncated JPEG segment")
                  | otherwise ->
                      let segmentLength = fromIntegral (beWord16At bytes (offset + 2)) :: Int
                       in if segmentLength < 2 || offset + 2 + segmentLength > BS.length bytes
                            then Left (InvalidAttachment "invalid JPEG segment length")
                            else if marker == 0xE2 && BS.isInfixOf (BS8.pack "MPF\0") (BS.take segmentLength (BS.drop (offset + 4) bytes))
                              then Left (InvalidAttachment "multi-picture JPEG is not supported")
                              else if marker == 0xDA then
                                case found of
                                  Nothing -> Left (InvalidAttachment "JPEG has no frame header")
                                  Just () ->
                                    if BS.isInfixOf (BS.pack [0xFF, 0xD9]) (BS.drop (offset + 2 + segmentLength) bytes)
                                      then Right ()
                                      else Left (InvalidAttachment "truncated JPEG data")
                              else if marker `elem` [0xC0, 0xC1, 0xC2, 0xC3, 0xC5, 0xC6, 0xC7, 0xC9, 0xCA, 0xCB, 0xCD, 0xCE, 0xCF]
                                then do
                                  when (segmentLength < 7) $ Left (InvalidAttachment "invalid JPEG frame header")
                                  let height = fromIntegral (beWord16At bytes (offset + 5)) :: Int
                                      width = fromIntegral (beWord16At bytes (offset + 7)) :: Int
                                  checkDimensions width height
                                  case found of
                                    Just () -> Left (InvalidAttachment "multiple JPEG frames are not supported")
                                    Nothing -> scan (offset + 2 + segmentLength) (Just ())
                                else scan (offset + 2 + segmentLength) found

validateWebp :: BS.ByteString -> Either AttachmentError ()
validateWebp bytes
  | BS.length bytes < 20 || BS.take 4 bytes /= "RIFF" || BS.take 4 (BS.drop 8 bytes) /= "WEBP" =
      Left (InvalidAttachment "invalid WebP data")
  | otherwise = do
      let declared = fromIntegral (leWord32At bytes 4) :: Int
      when (declared + 8 > BS.length bytes) $ Left (InvalidAttachment "truncated WebP data")
      scan 12 Nothing Nothing
  where
    scan offset found animationFlag
      | offset + 8 > BS.length bytes = case found of
          Just () -> Right ()
          Nothing -> Left (InvalidAttachment "WebP has no image data")
      | otherwise =
          let chunkType = BS.take 4 (BS.drop offset bytes)
              chunkSize = fromIntegral (leWord32At bytes (offset + 4)) :: Int
              payloadOffset = offset + 8
              nextOffset = payloadOffset + chunkSize + (chunkSize `mod` 2)
           in if chunkSize < 0 || payloadOffset + chunkSize > BS.length bytes
                then Left (InvalidAttachment "truncated WebP chunk")
                else case chunkType of
                  "ANIM" -> Left (InvalidAttachment "animated WebP is not supported")
                  "ANMF" -> Left (InvalidAttachment "animated WebP is not supported")
                  "VP8X" -> do
                    when (chunkSize < 10) $ Left (InvalidAttachment "invalid WebP VP8X chunk")
                    let flags = BS.index bytes payloadOffset
                    when ((flags .&. 0x02) /= 0) $ Left (InvalidAttachment "animated WebP is not supported")
                    let width = 1 + threeByteLe bytes (payloadOffset + 4)
                        height = 1 + threeByteLe bytes (payloadOffset + 7)
                    checkDimensions width height
                    scan nextOffset (Just ()) animationFlag
                  "VP8 " -> do
                    when (chunkSize < 10) $ Left (InvalidAttachment "invalid WebP VP8 chunk")
                    let width = fromIntegral (leWord16At bytes (payloadOffset + 6)) .&. 0x3FFF
                        height = fromIntegral (leWord16At bytes (payloadOffset + 8)) .&. 0x3FFF
                    checkDimensions width height
                    scan nextOffset (Just ()) animationFlag
                  "VP8L" -> do
                    when (chunkSize < 5) $ Left (InvalidAttachment "invalid WebP VP8L chunk")
                    let bits = leWord32At bytes (payloadOffset + 1)
                        width = fromIntegral ((bits .&. 0x3FFF) + 1)
                        height = fromIntegral (((bits `shiftR` 14) .&. 0x3FFF) + 1)
                    checkDimensions width height
                    scan nextOffset (Just ()) animationFlag
                  _ -> scan nextOffset found animationFlag

beWord16At :: BS.ByteString -> Int -> Word32
beWord16At bytes offset =
  (fromIntegral (BS.index bytes offset) `shiftL` 8) .|. fromIntegral (BS.index bytes (offset + 1))

beWord32At :: BS.ByteString -> Int -> Word32
beWord32At bytes offset =
  (fromIntegral (BS.index bytes offset) `shiftL` 24)
    .|. (fromIntegral (BS.index bytes (offset + 1)) `shiftL` 16)
    .|. (fromIntegral (BS.index bytes (offset + 2)) `shiftL` 8)
    .|. fromIntegral (BS.index bytes (offset + 3))

leWord16At :: BS.ByteString -> Int -> Word32
leWord16At bytes offset =
  fromIntegral (BS.index bytes offset) .|. (fromIntegral (BS.index bytes (offset + 1)) `shiftL` 8)

leWord32At :: BS.ByteString -> Int -> Word32
leWord32At bytes offset =
  fromIntegral (BS.index bytes offset)
    .|. (fromIntegral (BS.index bytes (offset + 1)) `shiftL` 8)
    .|. (fromIntegral (BS.index bytes (offset + 2)) `shiftL` 16)
    .|. (fromIntegral (BS.index bytes (offset + 3)) `shiftL` 24)

threeByteLe :: BS.ByteString -> Int -> Int
threeByteLe bytes offset =
  fromIntegral (BS.index bytes offset)
    + fromIntegral (BS.index bytes (offset + 1)) * 256
    + fromIntegral (BS.index bytes (offset + 2)) * 65536
