{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.GitHub.Snapshot
  ( BaseFile (..)
  , SnapshotFile (..)
  , SnapshotChange (..)
  , Snapshot (..)
  , SnapshotError (..)
  , snapshotErrorText
  , maxSnapshotFileBytes
  , maxSnapshotFiles
  , maxSnapshotTotalBytes
  , maxSnapshotPathBytes
  , maxSnapshotPathComponents
  , snapshotManifestDigest
  , collectSnapshot
  , listNewWorkspacePaths
  , materializeSnapshot
  , collectBaseFiles
  , loadMaterializedSnapshot
  ) where

import Control.Exception (IOException, bracket, mask, try, catch)
import Control.Monad (forM, unless, when)
import Data.Aeson (Value (..), eitherDecodeStrict', encode, object, withObject, (.:), (.:?), (.=))
import Data.Aeson.Types (parseEither)
import Data.Bits ((.&.))
import Data.Char (isControl)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import qualified Data.Text as T
import Data.Text (Text)
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Text.Encoding as TE
import Data.List (sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Foreign.C.Error (Errno (..), eLOOP, eNOENT, eNOTDIR, throwErrnoIfMinus1_)
import Foreign.C.String (CString)
import Foreign.C.Types (CChar, CInt (..), CSize (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (peek)
import GHC.IO.Exception (ioe_errno)
import HomeAgents.GitHub.Sha256 (sha256Hex)
import System.Directory (createDirectory, createDirectoryIfMissing, doesFileExist, doesPathExist, removePathForcibly, renameDirectory)
import System.FilePath (isAbsolute, splitDirectories, (</>))
import System.IO (IOMode (ReadMode), withBinaryFile)
import System.IO.Error (isEOFError)
import System.Posix.Files (FileStatus, fileMode, fileSize, getFdStatus, isDirectory, isRegularFile, linkCount, setFileMode)
import System.Posix.IO (OpenFileFlags (..), OpenMode (ReadOnly), closeFd, defaultFileFlags, dup, openFd, openFdAt)
import qualified System.Posix.IO.ByteString as PIO
import System.Posix.Process (getProcessID)
import Data.Time.Clock.POSIX (getPOSIXTime)
import System.Posix.Types (Fd)

foreign import ccall unsafe "home_agents_list_dir"
  c_list_dir :: CInt -> Ptr CSize -> CSize -> Ptr CInt -> IO (Ptr CChar)

foreign import ccall unsafe "home_agents_free"
  c_list_dir_free :: Ptr CChar -> IO ()

maxSnapshotFileBytes, maxSnapshotFiles, maxSnapshotTotalBytes, maxSnapshotPathBytes, maxSnapshotPathComponents :: Int
maxSnapshotFileBytes = 1024 * 1024
maxSnapshotFiles = 5000
maxSnapshotTotalBytes = 16 * 1024 * 1024
maxSnapshotPathBytes = 4096
maxSnapshotPathComponents = 64

data BaseFile = BaseFile
  { baseExecutable :: Bool
  , baseDigest :: Text
  }
  deriving stock (Eq, Show)

data SnapshotFile = SnapshotFile
  { snapshotPath :: Text
  , snapshotExecutable :: Bool
  , snapshotDigest :: Text
  , snapshotContent :: BS.ByteString
  }
  deriving stock (Eq, Show)

data SnapshotChange = SnapshotAdded Text | SnapshotModified Text | SnapshotDeleted Text
  deriving stock (Eq, Show)

data Snapshot = Snapshot
  { snapshotFiles :: [SnapshotFile]
  , snapshotDeletions :: [Text]
  , snapshotChanges :: [SnapshotChange]
  , snapshotDigestValue :: Text
  }
  deriving stock (Eq, Show)

data SnapshotError
  = SnapshotUnsafePath Text
  | SnapshotUnsupportedEntry Text
  | SnapshotTooManyFiles
  | SnapshotFileTooLarge Text
  | SnapshotTotalTooLarge
  | SnapshotForbiddenFile Text
  | SnapshotMissingIncludedFile Text
  | SnapshotUnreadable Text
  | SnapshotStorageFailed Text
  deriving stock (Eq, Show)

snapshotErrorText :: SnapshotError -> Text
snapshotErrorText err = case err of
  SnapshotUnsafePath path -> "unsafe snapshot path: " <> path
  SnapshotUnsupportedEntry path -> "unsupported workspace entry: " <> path
  SnapshotTooManyFiles -> "too many workspace files"
  SnapshotFileTooLarge path -> "workspace file too large: " <> path
  SnapshotTotalTooLarge -> "workspace snapshot is too large"
  SnapshotForbiddenFile path -> "forbidden publication file: " <> path
  SnapshotMissingIncludedFile path -> "included file is missing: " <> path
  SnapshotUnreadable path -> "cannot read workspace file: " <> path
  SnapshotStorageFailed message -> "cannot store snapshot: " <> message

data Collected = Collected
  { collectedFiles :: Map Text (Bool, Text, BS.ByteString)
  }

collectSnapshot :: FilePath -> Map Text BaseFile -> Set Text -> IO (Either SnapshotError Snapshot)
collectSnapshot workspaceRoot baseFiles inclusionManifest =
  withRoot workspaceRoot $ \rootFd -> do
    collected <- collectDirectory rootFd [] maxSnapshotFiles maxSnapshotTotalBytes
    case collected of
      Left err -> pure (Left err)
      Right (files, _, _) -> pure (buildSnapshot baseFiles inclusionManifest files)

listNewWorkspacePaths :: FilePath -> Map Text BaseFile -> IO (Either SnapshotError [Text])
listNewWorkspacePaths workspaceRoot baseFiles =
  withRoot workspaceRoot $ \rootFd -> do
    collected <- collectDirectory rootFd [] maxSnapshotFiles maxSnapshotTotalBytes
    case collected of
      Left err -> pure (Left err)
      Right (files, _, _) -> pure (Right (sortOn id [pathText | pathText <- Map.keys files, not (Map.member pathText baseFiles)]))

collectDirectory :: Fd -> [Text] -> Int -> Int -> IO (Either SnapshotError (Map Text (Bool, Text, BS.ByteString), Int, Int))
collectDirectory directoryFd parentComponents remainingFiles remainingBytes = do
  listed <- listDirectoryNames directoryFd
  case listed of
    Left err -> pure (Left err)
    Right names -> go names Map.empty 0 0
  where
    go [] files size entryCount
      | size > maxSnapshotTotalBytes || size > remainingBytes = pure (Left SnapshotTotalTooLarge)
      | entryCount > maxSnapshotFiles || entryCount > remainingFiles = pure (Left SnapshotTooManyFiles)
      | otherwise = pure (Right (files, entryCount, size))
    go (name : rest) files size entryCount
      | null parentComponents && T.toLower name == ".git" = go rest files size entryCount
      | entryCount >= maxSnapshotFiles || entryCount >= remainingFiles = pure (Left SnapshotTooManyFiles)
      | otherwise =
          case validateComponent name of
            Left err -> pure (Left err)
            Right () ->
              let relative = parentComponents <> [name]
                  pathText = T.intercalate "/" relative
               in if length relative > maxSnapshotPathComponents
                    then pure (Left (SnapshotUnsafePath pathText))
                    else
                      if T.toLower name == ".git"
                        then pure (Left (SnapshotUnsupportedEntry pathText))
                        else do
                          opened <- try (openFdAt (Just directoryFd) (T.unpack name) ReadOnly defaultFileFlags {nofollow = True, nonBlock = True}) :: IO (Either IOException Fd)
                          case opened of
                            Left _ -> pure (Left (SnapshotUnsupportedEntry pathText))
                            Right entryFd -> do
                              processed <-
                                bracket (pure entryFd) closeFd $ \fd -> do
                                  statusResult <- try (getFdStatus fd) :: IO (Either IOException FileStatus)
                                  case statusResult of
                                    Left _ -> pure (Left (SnapshotUnreadable pathText))
                                    Right status
                                      | isDirectory status ->
                                          if T.toLower name == ".git"
                                            then pure (Left (SnapshotUnsupportedEntry pathText))
                                            else do
                                              nested <-
                                                collectDirectory
                                                  fd
                                                  relative
                                                  (max 0 (min maxSnapshotFiles remainingFiles - entryCount - 1))
                                                  (max 0 (min maxSnapshotTotalBytes remainingBytes - size))
                                              pure $ case nested of
                                                Left err -> Left err
                                                Right (nestedFiles, nestedEntries, nestedBytes) ->
                                                  Right (nestedFiles, nestedEntries + 1, nestedBytes)
                                      | isRegularFile status && linkCount status == 1 -> do
                                          if BS.length (TE.encodeUtf8 pathText) > maxSnapshotPathBytes
                                            then pure (Left (SnapshotUnsafePath pathText))
                                            else do
                                              bytesResult <- readBoundedFd fd (maxSnapshotFileBytes + 1)
                                              pure $ case bytesResult of
                                                Left _ -> Left (SnapshotUnreadable pathText)
                                                Right bytes
                                                  | BS.length bytes > maxSnapshotFileBytes -> Left (SnapshotFileTooLarge pathText)
                                                  | otherwise ->
                                                      let executable = fileMode status .&. 0o111 /= 0
                                                          digest = T.pack (sha256Hex bytes)
                                                       in Right (Map.singleton pathText (executable, digest, bytes), 1, BS.length bytes)
                                      | otherwise -> pure (Left (SnapshotUnsupportedEntry pathText))
                              case processed of
                                Left err -> pure (Left err)
                                Right (newFiles, newEntries, bytesUsed)
                                  | size + bytesUsed > maxSnapshotTotalBytes || size + bytesUsed > remainingBytes -> pure (Left SnapshotTotalTooLarge)
                                  | entryCount + newEntries > maxSnapshotFiles || entryCount + newEntries > remainingFiles -> pure (Left SnapshotTooManyFiles)
                                  | otherwise -> go rest (Map.union newFiles files) (size + bytesUsed) (entryCount + newEntries)

buildSnapshot :: Map Text BaseFile -> Set Text -> Map Text (Bool, Text, BS.ByteString) -> Either SnapshotError Snapshot
buildSnapshot baseFiles inclusionManifest workspaceFiles = do
  mapM_ validateManifestPath (Map.keys baseFiles)
  mapM_ validateIncluded (Set.toList inclusionManifest)
  let deleted = Map.keys (Map.difference baseFiles workspaceFiles)
      newCandidates = Map.filterWithKey (\path _ -> not (Map.member path baseFiles)) workspaceFiles
      includedNew = Map.filterWithKey (\path _ -> Set.member path inclusionManifest) newCandidates
      changedBase =
        [ path
        | (path, original) <- Map.toList baseFiles
        , Just (executable, digest, _) <- [Map.lookup path workspaceFiles]
        , executable /= baseExecutable original || digest /= baseDigest original
        ]
  let additions = Map.keys includedNew
      modified = changedBase
      allFiles =
        Map.union
          (Map.filterWithKey (\path _ -> Map.member path baseFiles) workspaceFiles)
          includedNew
      digestText =
        snapshotManifestDigest
          [ (path, executable, digest)
          | (path, (executable, digest, _)) <- Map.toList allFiles
          ]
          deleted
  pure
    Snapshot
      { snapshotFiles =
          [ SnapshotFile path executable digest bytes
          | (path, (executable, digest, bytes)) <- Map.toList allFiles
          ]
      , snapshotDeletions = deleted
      , snapshotChanges = map SnapshotAdded additions ++ map SnapshotModified modified ++ map SnapshotDeleted deleted
      , snapshotDigestValue = digestText
      }
  where
    validateManifestPath path = mapM_ validateComponent (T.splitOn "/" path)
    validateIncluded path =
      case Map.lookup path workspaceFiles of
        Nothing -> Left (SnapshotMissingIncludedFile path)
        Just _ -> validateForbidden path
    validateForbidden path
      | forbiddenPath path = Left (SnapshotForbiddenFile path)
      | otherwise = Right ()
    forbiddenPath path =
      let base = T.toLower (last (T.splitOn "/" path))
       in base == ".env"
            || ".env." `T.isPrefixOf` base
            || ".pem" `T.isSuffixOf` base
            || ".key" `T.isSuffixOf` base
            || "id_rsa" `T.isPrefixOf` base

collectBaseFiles :: FilePath -> IO (Either SnapshotError (Map Text BaseFile))
collectBaseFiles workspaceRoot =
  withRoot workspaceRoot $ \rootFd -> do
    collected <- collectDirectory rootFd [] maxSnapshotFiles maxSnapshotTotalBytes
    pure $ case collected of
      Left err -> Left err
      Right (files, _, _) ->
        Right
          ( Map.map
              (\(executable, digest, _) -> BaseFile executable digest)
              files
          )

materializeSnapshot :: FilePath -> Snapshot -> IO (Either SnapshotError FilePath)
materializeSnapshot snapshotRoot snapshot = do
  createResult <- try (createDirectoryIfMissing True snapshotRoot) :: IO (Either IOException ())
  case createResult of
    Left err -> pure (Left (SnapshotStorageFailed (T.pack (show err))))
    Right () -> do
      permissions <- try (setFileMode snapshotRoot 0o700) :: IO (Either IOException ())
      case permissions of
        Left err -> pure (Left (SnapshotStorageFailed (T.pack (show err))))
        Right () -> do
          pid <- getProcessID
          now <- getPOSIXTime
          let digest = snapshotDigestValue snapshot
              target = snapshotRoot </> T.unpack digest
              temp = snapshotRoot </> (".tmp-" <> T.unpack digest <> "-" <> show pid <> "-" <> show (floor (now * 1000000) :: Integer))
          exists <- doesPathExist target
          if exists
            then do
              loaded <- loadMaterializedSnapshot snapshotRoot digest
              pure $ case loaded of
                Right _ -> Right target
                Left _ -> Left (SnapshotStorageFailed "existing snapshot manifest invalid")
            else do
              created <- try (createDirectory temp) :: IO (Either IOException ())
              case created of
                Left err -> pure (Left (SnapshotStorageFailed (T.pack (show err))))
                Right () -> do
                  written <- (writeSnapshot temp snapshot >>= pure) `catch` (\(err :: IOException) -> pure (Left (SnapshotStorageFailed (T.pack (show err)))))
                  case written of
                    Left err -> do
                      _ <- try (removePathForcibly temp) :: IO (Either IOException ())
                      pure (Left err)
                    Right () -> do
                      renamed <- try (renameDirectory temp target) :: IO (Either IOException ())
                      case renamed of
                        Right () -> pure (Right target)
                        Left err -> do
                          targetNow <- doesPathExist target
                          _ <- try (removePathForcibly temp) :: IO (Either IOException ())
                          if targetNow
                            then do
                              loaded <- loadMaterializedSnapshot snapshotRoot digest
                              pure $ case loaded of
                                Right _ -> Right target
                                Left _ -> Left (SnapshotStorageFailed "existing snapshot manifest invalid")
                            else pure (Left (SnapshotStorageFailed (T.pack (show err))))

writeSnapshot :: FilePath -> Snapshot -> IO (Either SnapshotError ())
writeSnapshot directory snapshot = do
  let filesDirectory = directory </> "files"
      manifestPath = directory </> "manifest.json"
  createDirectoryIfMissing True filesDirectory
  _ <- try (setFileMode filesDirectory 0o700) :: IO (Either IOException ())
  mapM_ (writeSnapshotFile filesDirectory) (snapshotFiles snapshot)
  let manifest =
        object
          [ "snapshot_digest" .= snapshotDigestValue snapshot
          , "files"
              .= [ object
                     [ "path" .= snapshotPath file
                     , "digest" .= snapshotDigest file
                     , "executable" .= snapshotExecutable file
                     , "size" .= BS.length (snapshotContent file)
                     ]
                 | file <- snapshotFiles snapshot
                 ]
          , "deletions" .= snapshotDeletions snapshot
          ]
  BL.writeFile manifestPath (encode manifest)
  _ <- try (setFileMode manifestPath 0o400) :: IO (Either IOException ())
  pure (Right ())
  where
    writeSnapshotFile root file = do
      let parts = T.splitOn "/" (snapshotPath file)
      case mapM_ validateComponent parts of
        Left err -> ioError (userError (T.unpack (snapshotErrorText err)))
        Right () -> do
          let components = parts
              parentParts = init components
              name = last components
              parentPath = root </> joinParts (map T.unpack parentParts)
              targetPath = parentPath </> T.unpack name
          createDirectoryIfMissing True parentPath
          BS.writeFile targetPath (snapshotContent file)
          setFileMode targetPath (if snapshotExecutable file then 0o500 else 0o400)
    joinParts [] = ""
    joinParts parts = foldr1 (</>) parts

loadMaterializedSnapshot :: FilePath -> Text -> IO (Either SnapshotError Snapshot)
loadMaterializedSnapshot snapshotRoot digest
  | not (T.isPrefixOf "snapshot-root" (T.pack (show snapshotRoot))) && T.any (\c -> c == '/' || c == '.' || c == '\NUL') digest = pure (Left (SnapshotUnsafePath digest))
  | T.length digest /= 64 || not (T.all (\c -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')) digest) = pure (Left (SnapshotUnsafePath digest))
  | otherwise = do
      let base = snapshotRoot </> T.unpack digest
          manifestPath = base </> "manifest.json"
      exists <- doesFileExist manifestPath
      if not exists
        then pure (Left (SnapshotStorageFailed "snapshot manifest missing"))
        else do
          raw <- try (BS.readFile manifestPath) :: IO (Either IOException BS.ByteString)
          case raw of
            Left err -> pure (Left (SnapshotStorageFailed (T.pack (show err))))
            Right bytes -> case eitherDecodeStrict' bytes of
              Left _ -> pure (Left (SnapshotStorageFailed "snapshot manifest invalid"))
              Right (Object objectValue) -> do
                case (objectValue KM.!? "snapshot_digest", objectValue KM.!? "files", objectValue KM.!? "deletions") of
                  (Just (String manifestDigest), Just (Array fileValues), Just (Array deletionValues)) -> do
                    if manifestDigest /= digest
                      then pure (Left (SnapshotStorageFailed "snapshot digest mismatch"))
                      else do
                        let deletionTexts = [value | String value <- foldr (:) [] deletionValues]
                        decoded <- forM (foldr (:) [] fileValues) (decodeMaterializedFile base)
                        pure $ case sequence decoded of
                          Left err -> Left err
                          Right files ->
                            let recomputed =
                                  snapshotManifestDigest
                                    [ (snapshotPath file, snapshotExecutable file, snapshotDigest file)
                                    | file <- files
                                    ]
                                    deletionTexts
                             in if recomputed /= digest
                                  then Left (SnapshotStorageFailed "snapshot digest mismatch")
                                  else Right (Snapshot files deletionTexts [] digest)
                  _ -> pure (Left (SnapshotStorageFailed "snapshot manifest fields missing"))
              Right _ -> pure (Left (SnapshotStorageFailed "snapshot manifest invalid"))
  where
    decodeMaterializedFile base value =
      case parseEitherValue value of
        Left err -> pure (Left err)
        Right (pathText, fileDigest, executable, expectedSize) ->
          case mapM_ validateComponent (T.splitOn "/" pathText) of
            Left err -> pure (Left err)
            Right () -> do
              let filePath = base </> "files" </> T.unpack pathText
              bytesResult <- try (BS.readFile filePath) :: IO (Either IOException BS.ByteString)
              pure $ case bytesResult of
                Left err -> Left (SnapshotUnreadable (T.pack (show err)))
                Right bytes
                  | BS.length bytes /= expectedSize -> Left (SnapshotStorageFailed "snapshot file size mismatch")
                  | T.pack (sha256Hex bytes) /= fileDigest -> Left (SnapshotStorageFailed "snapshot file digest mismatch")
                  | otherwise -> Right (SnapshotFile pathText executable fileDigest bytes)
    parseEitherValue value =
      case parseEither (withObject "snapshot_file" $ \objectValue -> do
        pathText <- objectValue .: "path"
        fileDigest <- objectValue .: "digest"
        executable <- objectValue .: "executable"
        expectedSize <- objectValue .: "size"
        pure (pathText, fileDigest, executable, expectedSize)) value of
        Left _ -> Left (SnapshotStorageFailed "snapshot file entry invalid")
        Right parsed -> Right parsed

validateComponent :: Text -> Either SnapshotError ()
validateComponent component
  | T.null component || component == "." || component == ".." || T.any isControl component = Left (SnapshotUnsafePath component)
  | BS.length (TE.encodeUtf8 component) > 255 = Left (SnapshotUnsafePath component)
  | otherwise = Right ()

snapshotManifestDigest :: [(Text, Bool, Text)] -> [Text] -> Text
snapshotManifestDigest files deletions =
  let encodeField value = T.pack (show (T.length value)) <> ":" <> value
      fileLines =
        [ "F" <> encodeField path <> encodeField (if executable then "100755" else "100644") <> encodeField digest
        | (path, executable, digest) <- files
        ]
      deletionLines = ["D" <> encodeField path | path <- deletions]
      canonical = T.concat (sortOn id (fileLines ++ deletionLines))
   in T.pack (sha256Hex (TE.encodeUtf8 canonical))

listDirectoryNames :: Fd -> IO (Either SnapshotError [Text])
listDirectoryNames fd = mask $ \restore -> do
  copied <- try (dup fd) :: IO (Either IOException Fd)
  case copied of
    Left _ -> pure (Left (SnapshotUnreadable "directory"))
    Right copiedFd -> do
      names <- alloca $ \lengthPtr ->
        alloca $ \overflowPtr -> do
          pointer <- c_list_dir (fromIntegral copiedFd) lengthPtr (fromIntegral (maxSnapshotFiles + 1)) overflowPtr
          if pointer == nullPtr
            then pure (Left (SnapshotUnreadable "directory"))
            else bracket (pure pointer) c_list_dir_free $ \ptr -> restore $ do
              lengthValue <- peek lengthPtr
              overflowed <- peek overflowPtr
              bytes <- BS.packCStringLen (ptr, fromIntegral lengthValue)
              if overflowed /= 0
                then pure (Left SnapshotTooManyFiles)
                else
                  let rawNames = filter (not . BS.null) (BS.split 0 bytes)
                   in case traverse TE.decodeUtf8' rawNames of
                        Left _ -> pure (Left (SnapshotUnreadable "directory entry is not UTF-8"))
                        Right names -> pure (Right names)
      pure names

readBoundedFd :: Fd -> Int -> IO (Either IOException BS.ByteString)
readBoundedFd fd limit = go 0 []
  where
    go total chunks
      | total >= limit = pure (Right (BS.concat (reverse chunks)))
      | otherwise = do
          chunkResult <- try (PIO.fdRead fd (fromIntegral (limit - total))) :: IO (Either IOException BS.ByteString)
          case chunkResult of
            Left err
              | isEOFError err -> pure (Right (BS.concat (reverse chunks)))
              | otherwise -> pure (Left err)
            Right chunk
              | BS.null chunk -> pure (Right (BS.concat (reverse chunks)))
              | otherwise -> go (total + BS.length chunk) (chunk : chunks)

withRoot :: FilePath -> (Fd -> IO (Either SnapshotError a)) -> IO (Either SnapshotError a)
withRoot root action =
  mask $ \restore -> do
    opened <- try (openFd root ReadOnly defaultFileFlags {directory = True, nofollow = True}) :: IO (Either IOException Fd)
    case opened of
      Left _ -> pure (Left (SnapshotUnreadable "workspace root"))
      Right fd -> bracket (pure fd) closeFd (restore . action)
