{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.Container.State
  ( LaunchPhase (..)
  , LaunchRecord (..)
  , launchUnitName
  , ensureStateDirectory
  , statePath
  , writeLaunchRecord
  , readLaunchRecord
  , listLaunchRecords
  , removeLaunchRecord
  , generationPath
  , globalGenerationPath
  , readGenerationRecord
  , writeGenerationRecord
  , exitPath
  , writeExitRecord
  , readExitRecord
  , acceptedPath
  , writeAcceptedRecord
  , readAcceptedRecord
  , removeAcceptedRecord
  , UnitSnapshot (..)
  , LaunchDecision (..)
  , reconcileLaunch
  ) where

import Control.Exception (IOException, bracket, try)
import Control.Monad (when)
import Data.Aeson (FromJSON, ToJSON, eitherDecodeStrict', encode)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Text (Text, unpack)
import GHC.Generics (Generic)
import qualified System.Directory as Directory
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, listDirectory, removeFile, renameFile)
import System.FilePath ((</>), takeDirectory, takeExtension)
import Text.Read (readMaybe)
import System.Posix.Files (setFileMode)
import System.IO (IOMode (WriteMode), hClose, hFlush, openBinaryFile)
import System.Posix.IO (OpenFileFlags (directory), OpenMode (ReadOnly), closeFd, defaultFileFlags, openFd)
import System.Posix.Unistd (fileSynchronise)


data LaunchPhase = Creating | Running
  deriving (Eq, Show, Generic)

instance ToJSON LaunchPhase
instance FromJSON LaunchPhase

data UnitSnapshot = UnitSnapshot
  { unitGeneration :: Integer
  , unitInvocation :: String
  , unitActive :: Bool
  , unitExitStatus :: Maybe Int
  }
  deriving (Eq, Show)

data LaunchDecision = RecoverLaunch | PreserveLaunch | RemoveFinishedLaunch
  deriving (Eq, Show)

data LaunchRecord = LaunchRecord
  { launchTaskId :: Text
  , launchContainerId :: Text
  , launchGeneration :: Integer
  , launchPhase :: LaunchPhase
  , launchUnit :: String
  , launchInvocation :: Maybe String
  , launchExitStatus :: Maybe Int
  }
  deriving (Eq, Show, Generic)

instance ToJSON LaunchRecord
instance FromJSON LaunchRecord

reconcileLaunch :: LaunchRecord -> Maybe UnitSnapshot -> LaunchDecision
reconcileLaunch record snapshot =
  case snapshot of
    Nothing -> PreserveLaunch
    Just unit
      | launchGeneration record /= unitGeneration unit -> PreserveLaunch
      | not (unitActive unit) -> RemoveFinishedLaunch
      | launchPhase record == Creating -> RecoverLaunch
      | launchInvocation record == Just (unitInvocation unit) -> RecoverLaunch
      | otherwise -> PreserveLaunch

launchUnitName :: Text -> Integer -> Maybe String
launchUnitName taskId generation
  | null (unpack taskId) || length (unpack taskId) > 64 = Nothing
  | any (\c -> not (valid c)) (unpack taskId) = Nothing
  | generation < 1 = Nothing
  | otherwise = Just ("home-agents-" <> unpack taskId <> "-" <> show generation)
  where
    valid c = (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c == '-'

listLaunchRecords :: FilePath -> IO [(FilePath, Either String LaunchRecord)]
listLaunchRecords root = do
  let directory = root </> "state"
  present <- doesDirectoryExist directory
  if not present
    then pure []
    else do
      entries <- listDirectory directory
      mapM
        (\entry -> do
           let path = directory </> entry
           record <- readLaunchRecord path
           pure (path, record))
        [entry | entry <- entries, takeExtension entry == ".json"]

ensureStateDirectory :: FilePath -> IO ()
ensureStateDirectory root = do
  let directory = root </> "state"
  createDirectoryIfMissing True directory
  setFileMode directory 0o700

exitPath :: FilePath -> Text -> FilePath
exitPath root taskId = root </> "state" </> unpack taskId <> ".exit"

writeExitRecord :: FilePath -> String -> String -> String -> String -> IO ()
writeExitRecord path result code status invocation = do
  let temporary = path <> ".tmp"
  writeFile temporary (unlines [result, code, status, invocation])
  renameFile temporary path

readExitRecord :: FilePath -> IO (Maybe (String, String, String, String))
readExitRecord path = do
  exists <- doesFileExist path
  if not exists
    then pure Nothing
    else do
      values <- lines <$> readFile path
      pure $ case values of
        [result, code, status, invocation] -> Just (result, code, status, invocation)
        _ -> Nothing

generationPath :: FilePath -> Text -> FilePath
generationPath root taskId = root </> "state" </> (unpack taskId <> ".generation")

globalGenerationPath :: FilePath -> FilePath
globalGenerationPath root = root </> "state" </> "generation"

readGenerationRecord :: FilePath -> IO (Either String (Maybe Integer))
readGenerationRecord path = do
  exists <- doesFileExist path
  if not exists
    then pure (Right Nothing)
    else do
      value <- readFile path
      pure $ case readMaybe value of
        Just generation | generation >= 1 -> Right (Just generation)
        _ -> Left "invalid generation record"

writeGenerationRecord :: FilePath -> Integer -> IO ()
writeGenerationRecord path generation = do
  let temporary = path <> ".tmp"
  writeFile temporary (show generation)
  syncFile temporary
  renameFile temporary path
  syncDirectory (takeDirectory path)

syncFile :: FilePath -> IO ()
syncFile path =
  bracket
    (openFd path ReadOnly defaultFileFlags)
    closeFd
    fileSynchronise

syncDirectory :: FilePath -> IO ()
syncDirectory path =
  bracket
    (openFd path ReadOnly defaultFileFlags {directory = True})
    closeFd
    fileSynchronise

acceptedPath :: FilePath -> Text -> FilePath
acceptedPath root taskId = root </> "state" </> unpack taskId <> ".accepted"

writeAcceptedRecord :: FilePath -> IO ()
writeAcceptedRecord path = writeFile path ""

readAcceptedRecord :: FilePath -> IO Bool
readAcceptedRecord = doesFileExist

removeAcceptedRecord :: FilePath -> IO ()
removeAcceptedRecord path = do
  exists <- doesFileExist path
  when exists (removeFile path)

statePath :: FilePath -> Text -> FilePath
statePath root taskId = root </> "state" </> unpack taskId <> ".json"

writeLaunchRecord :: FilePath -> LaunchRecord -> IO ()
writeLaunchRecord path record = do
  let temporary = path <> ".tmp"
  bracket (openBinaryFile temporary WriteMode) hClose $ \handle -> do
    BS.hPut handle (encodeRecord record)
    hFlush handle
  renameFile temporary path

readLaunchRecord :: FilePath -> IO (Either String LaunchRecord)
readLaunchRecord path = do
  bytes <- try (BS.readFile path) :: IO (Either IOException BS.ByteString)
  pure $ case bytes of
    Left err -> Left (show err)
    Right value -> eitherDecodeStrict' value

removeLaunchRecord :: FilePath -> IO ()
removeLaunchRecord path = do
  _ <- try (Directory.removeFile path) :: IO (Either IOException ())
  pure ()

encodeRecord :: LaunchRecord -> BS.ByteString
encodeRecord = BL.toStrict . encode
