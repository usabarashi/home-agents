{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.Store.Log
  ( taskLogPath
  , LogWriter
  , newLogWriter
  , appendLogMessageToFile
  , readLogEntries
  , loadTaskLogs
  , loadTaskLogsInto
  ) where

import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Concurrent.STM (TVar, atomically, modifyTVar', readTVar, readTVarIO, writeTVar)
import Control.Exception (IOException, catch, mask, onException, try)
import Data.Aeson (eitherDecodeStrict', encode)
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Lazy.Char8 as BL8
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (UTCTime)
import HomeAgents.Store (Store, StoreError (..), appendLogMessage, getTask, insertLogEntry, setTaskLogs)
import HomeAgents.Types
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile)
import System.FilePath ((</>), takeDirectory)
import System.IO (IOMode (AppendMode, ReadMode, ReadWriteMode), hFileSize, hFlush, hSetFileSize, withFile)

taskLogPath :: FilePath -> TaskId -> FilePath
taskLogPath root tid = root </> "tasks" </> T.unpack (taskIdText tid) </> "events.jsonl"

newtype LogWriter = LogWriter (MVar ())

newLogWriter :: IO LogWriter
newLogWriter = LogWriter <$> newMVar ()

appendLogMessageToFile :: LogWriter -> FilePath -> TaskId -> UTCTime -> LogStream -> LogLevel -> Text -> TVar Store -> IO (Either StoreError LogEntry)
appendLogMessageToFile (LogWriter lock) path tid timestamp stream level message storeVar =
  withMVar lock $ \_ -> mask $ \_ -> do
    store <- readTVarIO storeVar
    case appendLogMessage tid timestamp stream level message store of
      Left err -> pure (Left err)
      Right (entry, _) -> do
        written <- try (appendLogEntryUnlocked path entry) :: IO (Either IOException ())
        case written of
          Left exception -> pure (Left (StoreLogWriteError path (show exception)))
          Right () -> do
            atomically $ modifyTVar' storeVar (insertLogEntry tid entry)
            pure (Right entry)

appendLogEntryUnlocked :: FilePath -> LogEntry -> IO ()
appendLogEntryUnlocked path entry = mask $ \restore -> do
  createDirectoryIfMissing True (takeDirectory path)
  let bytes = encode entry <> "\n"
  exists <- doesFileExist path
  size <- if exists then withFile path ReadMode hFileSize else pure 0
  let rollback =
        if exists
          then ignoreIOException $ withFile path ReadWriteMode $ \handle -> hSetFileSize handle size
          else ignoreIOException (removeFile path)
  restore (withFile path AppendMode $ \handle -> BL.hPut handle bytes >> hFlush handle)
    `onException` rollback

ignoreIOException :: IO () -> IO ()
ignoreIOException action = action `catch` \(_ :: IOException) -> pure ()

readLogEntries :: FilePath -> IO (Either StoreError [LogEntry])
readLogEntries path = do
  exists <- doesFileExist path
  if not exists
    then pure (Right [])
    else do
      content <- BL.readFile path
      let endsWithNewline = not (BL.null content) && BL.last content == 10
          linesToParse = filter (not . BL.null) (BL8.lines content)
      pure (parseAll endsWithNewline linesToParse)
  where
    parseAll endsWithNewline linesToParse =
      case traverse parseLine (zip [1 :: Int ..] linesToParse) of
        Right entries -> Right entries
        Left err
          | not endsWithNewline && not (null linesToParse) ->
              case traverse parseLine (zip [1 :: Int ..] (init linesToParse)) of
                Right entries -> Right entries
                Left err' -> Left err'
          | otherwise -> Left err

    parseLine (lineNo, line) =
      case eitherDecodeStrict' (BL.toStrict line) of
        Left message -> Left (StoreLogParseError path lineNo message)
        Right entry -> Right entry

repairLogTail :: FilePath -> IO (Either StoreError ())
repairLogTail path = do
  exists <- doesFileExist path
  if not exists
    then pure (Right ())
    else do
      content <- BL.readFile path
      if BL.null content || BL.last content == 10
        then pure (Right ())
        else do
          let (prefix, lastLine) =
                case BL.elemIndexEnd 10 content of
                  Nothing -> (BL.empty, content)
                  Just index -> (BL.take (index + 1) content, BL.drop (index + 1) content)
          case eitherDecodeStrict' (BL.toStrict lastLine) :: Either String LogEntry of
            Right _ -> BL.appendFile path "\n" >> pure (Right ())
            Left _ -> do
              withFile path ReadWriteMode $ \handle -> hSetFileSize handle (fromIntegral (BL.length prefix))
              pure (Right ())

loadTaskLogs :: FilePath -> TaskId -> Store -> IO (Either StoreError Store)
loadTaskLogs root tid store = do
  let path = taskLogPath root tid
  repaired <- repairLogTail path
  entries <-
    case repaired of
      Left err -> pure (Left err)
      Right () -> readLogEntries path
  pure $ do
    _ <- getTask tid store
    parsed <- entries
    validateLogOrder tid parsed
    setTaskLogs tid parsed store

loadTaskLogsInto :: LogWriter -> FilePath -> TaskId -> TVar Store -> IO (Either StoreError ())
loadTaskLogsInto (LogWriter lock) root tid storeVar =
  withMVar lock $ \_ -> do
    let path = taskLogPath root tid
    repaired <- repairLogTail path
    entries <-
      case repaired of
        Left err -> pure (Left err)
        Right () -> readLogEntries path
    case entries of
      Left err -> pure (Left err)
      Right parsed ->
        case validateLogOrder tid parsed of
          Left err -> pure (Left err)
          Right () ->
            atomically $ do
              store <- readTVar storeVar
              case setTaskLogs tid parsed store of
                Left err -> pure (Left err)
                Right updated -> writeTVar storeVar updated >> pure (Right ())

validateLogOrder :: TaskId -> [LogEntry] -> Either StoreError ()
validateLogOrder tid entries =
  if and (zipWith (<) (map logSeq entries) (drop 1 (map logSeq entries)))
    then Right ()
    else Left (StoreLogOrderError tid)
