{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.GitHub.WorkspaceState
  ( BaseManifest (..)
  , saveBaseManifest
  , loadBaseManifest
  ) where

import Control.Exception (IOException, try)
import Data.Aeson (FromJSON (..), ToJSON (..), eitherDecodeStrict', encode, object, withObject, (.:), (.:?), (.=))
import qualified Data.ByteString.Lazy as BL
import Data.Map.Strict (Map)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (UTCTime)
import HomeAgents.GitHub.Snapshot (BaseFile (..))
import HomeAgents.Types (TaskId, TaskPullRequestBinding, mkTaskId, taskIdText)
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile, renameFile)
import System.FilePath ((</>))
import System.Posix.Files (setFileMode)

data BaseManifest = BaseManifest
  { manifestTaskId :: TaskId
  , manifestRepositoryId :: Integer
  , manifestBaseSha :: Text
  , manifestPullRequest :: Maybe TaskPullRequestBinding
  , manifestCapturedAt :: UTCTime
  , manifestFiles :: Map Text BaseFile
  }
  deriving stock (Eq, Show)

instance ToJSON BaseFile where
  toJSON file = object ["executable" .= baseExecutable file, "digest" .= baseDigest file]

instance FromJSON BaseFile where
  parseJSON = withObject "BaseFile" $ \objectValue ->
    BaseFile <$> objectValue .: "executable" <*> objectValue .: "digest"

instance ToJSON BaseManifest where
  toJSON manifest =
    object
      [ "task_id" .= taskIdText (manifestTaskId manifest)
      , "repository_id" .= manifestRepositoryId manifest
      , "base_sha" .= manifestBaseSha manifest
      , "pull_request" .= manifestPullRequest manifest
      , "captured_at" .= manifestCapturedAt manifest
      , "files" .= manifestFiles manifest
      ]

instance FromJSON BaseManifest where
  parseJSON = withObject "BaseManifest" $ \objectValue -> do
    rawTaskId <- objectValue .: "task_id"
    taskIdValue <- case mkTaskId rawTaskId of
      Left err -> fail (show err)
      Right parsed -> pure parsed
    repositoryId <- objectValue .: "repository_id"
    BaseManifest taskIdValue repositoryId
      <$> objectValue .: "base_sha"
      <*> objectValue .:? "pull_request"
      <*> objectValue .: "captured_at"
      <*> objectValue .: "files"

baseManifestPath :: FilePath -> TaskId -> FilePath
baseManifestPath stateRoot tid = stateRoot </> "base" </> (T.unpack (taskIdText tid) <> ".json")

saveBaseManifest :: FilePath -> BaseManifest -> IO (Either Text ())
saveBaseManifest stateRoot manifest = do
  let directory = stateRoot </> "base"
      target = baseManifestPath stateRoot (manifestTaskId manifest)
      temp = target <> ".tmp"
  result <- try $ do
    createDirectoryIfMissing True directory
    _ <- setFileMode directory 0o700
    BL.writeFile temp (encode manifest)
    _ <- setFileMode temp 0o600
    renameFile temp target
  case result of
    Left (_ :: IOException) -> do
      _ <- try (removeFile temp) :: IO (Either IOException ())
      pure (Left "base_manifest_write_failed")
    Right () -> pure (Right ())

loadBaseManifest :: FilePath -> TaskId -> IO (Either Text BaseManifest)
loadBaseManifest stateRoot tid = do
  let path = baseManifestPath stateRoot tid
  exists <- doesFileExist path
  if not exists
    then pure (Left "base_manifest_missing")
    else do
      result <- try (BL.readFile path) :: IO (Either IOException BL.ByteString)
      pure $ case result of
        Left _ -> Left "base_manifest_unreadable"
        Right bytes -> case eitherDecodeStrict' (BL.toStrict bytes) of
          Left _ -> Left "base_manifest_invalid"
          Right manifest
            | manifestTaskId manifest /= tid -> Left "base_manifest_mismatch"
            | otherwise -> Right manifest
