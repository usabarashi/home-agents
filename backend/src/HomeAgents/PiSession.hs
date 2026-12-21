{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.PiSession
  ( PiSessionHeader (..)
  , PiSessionError (..)
  , selectPiSessionFile
  , readPiSessionHeader
  ) where

import Control.Exception (IOException, finally, mask, try)
import Data.Aeson (FromJSON (..), eitherDecodeStrict', withObject, (.:))
import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text as T
import System.Directory (listDirectory)
import System.FilePath ((</>), takeExtension)
import System.IO (Handle, hClose)
import System.IO.Error (isDoesNotExistError)
import System.Posix.Files (FileStatus, getFdStatus, getSymbolicLinkStatus, isDirectory, isRegularFile, isSymbolicLink)
import System.Posix.IO (OpenFileFlags (..), OpenMode (ReadOnly), closeFd, defaultFileFlags, fdToHandle, openFd)
import System.Posix.Types (Fd)

data PiSessionHeader = PiSessionHeader
  { piSessionHeaderType :: Text
  , piSessionHeaderId :: Text
  , piSessionHeaderCwd :: FilePath
  }
  deriving stock (Eq, Show)

instance FromJSON PiSessionHeader where
  parseJSON = withObject "PiSessionHeader" $ \objectValue ->
    PiSessionHeader
      <$> objectValue .: "type"
      <*> objectValue .: "id"
      <*> objectValue .: "cwd"

data PiSessionError
  = PiSessionMissing
  | PiSessionAmbiguous
  | PiSessionInvalid
  deriving stock (Eq, Show)

-- The session root and task directory must not be replaceable by the task.
-- Callers that expose the task directory must not expose its parent.
selectPiSessionFile :: FilePath -> Text -> FilePath -> IO (Either PiSessionError FilePath)
selectPiSessionFile root taskId expectedCwd = do
  rootStatus <- try (getSymbolicLinkStatus root) :: IO (Either IOException FileStatus)
  case rootStatus of
    Left err
      | isDoesNotExistError err -> pure (Left PiSessionMissing)
      | otherwise -> pure (Left PiSessionInvalid)
    Right value
      | not (isDirectory value) || isSymbolicLink value -> pure (Left PiSessionInvalid)
      | otherwise -> selectTaskDirectory (root </> T.unpack taskId)
  where
    selectTaskDirectory directory = do
      status <- try (getSymbolicLinkStatus directory) :: IO (Either IOException FileStatus)
      case status of
        Left err
          | isDoesNotExistError err -> pure (Left PiSessionMissing)
          | otherwise -> pure (Left PiSessionInvalid)
        Right value
          | not (isDirectory value) || isSymbolicLink value -> pure (Left PiSessionInvalid)
          | otherwise -> do
              listed <- try (listDirectory directory) :: IO (Either IOException [FilePath])
              case listed of
                Left _ -> pure (Left PiSessionInvalid)
                Right entries ->
                  case filter ((== ".jsonl") . takeExtension) entries of
                    [] -> pure (Left PiSessionMissing)
                    [entry] -> do
                      header <- readPiSessionHeader (directory </> entry)
                      pure $ case header of
                        Just headerValue | matches headerValue -> Right (directory </> entry)
                        _ -> Left PiSessionInvalid
                    _ -> pure (Left PiSessionAmbiguous)
    matches header =
      piSessionHeaderType header == "session"
        && piSessionHeaderId header == taskId
        && piSessionHeaderCwd header == expectedCwd

maxPiSessionHeaderBytes :: Int
maxPiSessionHeaderBytes = 4096

readPiSessionHeader :: FilePath -> IO (Maybe PiSessionHeader)
readPiSessionHeader path = mask $ \restore -> do
  opened <- try (openFd path ReadOnly defaultFileFlags { nonBlock = True, nofollow = True, cloexec = True }) :: IO (Either IOException Fd)
  case opened of
    Left _ -> pure Nothing
    Right fd -> do
      status <- try (getFdStatus fd) :: IO (Either IOException FileStatus)
      case status of
        Left _ -> closeFd fd >> pure Nothing
        Right value
          | not (isRegularFile value) -> closeFd fd >> pure Nothing
          | otherwise -> do
              converted <- try (fdToHandle fd) :: IO (Either IOException Handle)
              case converted of
                Left _ -> closeFd fd >> pure Nothing
                Right handle -> do
                  result <- try (restore (BS.hGet handle maxPiSessionHeaderBytes) `finally` hClose handle) :: IO (Either IOException BS.ByteString)
                  pure $ case result of
                    Left _ -> Nothing
                    Right bytes ->
                      let (line, rest) = BS.break (== 10) bytes
                       in if BS.null rest then Nothing else either (const Nothing) Just (eitherDecodeStrict' line)
