{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Monad (foldM, when)
import Data.Aeson (FromJSON (..), eitherDecodeStrict', withObject, (.:))
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Lazy.Char8 as BL8
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import HomeAgents.StateMachine (TaskEvent (..))
import HomeAgents.Store
import HomeAgents.Types
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

data TraceLine = TraceLine
  { lineTraceId :: Text
  , lineTaskId :: Text
  , lineAttemptId :: Text
  , lineEvent :: Text
  , lineExpectedState :: Text
  }
  deriving stock (Show)

instance FromJSON TraceLine where
  parseJSON = withObject "TraceLine" $ \objectValue ->
    TraceLine
      <$> objectValue .: "trace_id"
      <*> objectValue .: "task_id"
      <*> objectValue .: "attempt_id"
      <*> objectValue .: "event"
      <*> objectValue .: "expected_state"

main :: IO ()
main = do
  args <- getArgs
  case args of
    [path] -> do
      result <- replayFile path
      case result of
        Left message -> hPutStrLn stderr message >> exitFailure
        Right (eventCount, traceCount) ->
          putStrLn $
            "replayed " <> show eventCount <> " events across "
              <> show traceCount <> " traces"
    _ -> hPutStrLn stderr "usage: trace-replay <trace.jsonl>" >> exitFailure

replayFile :: FilePath -> IO (Either String (Int, Int))
replayFile path = do
  content <- BL.readFile path
  let traceLines = filter (not . BL.null) (BL8.lines content)
  pure $ do
    parsed <- traverse parseLine (zip [1 :: Int ..] traceLines)
    (stores, eventCount) <- foldM step (Map.empty, 0) parsed
    Right (eventCount, Map.size stores)
  where
    parseLine (lineNo, line) =
      case eitherDecodeStrict' (BL.toStrict line) of
        Left message -> Left (path <> ":" <> show lineNo <> ": " <> message)
        Right traceLine -> Right traceLine

    step (stores, eventCount) traceLine = do
      let traceId = lineTraceId traceLine
          store = Map.findWithDefault emptyStore traceId stores
          timestamp = UTCTime (fromGregorian 2026 12 10) (fromIntegral (eventCount + 1))
      updated <- applyLine timestamp store traceLine
      pure (Map.insert traceId updated stores, eventCount + 1)

applyLine :: UTCTime -> Store -> TraceLine -> Either String Store
applyLine timestamp store traceLine = do
  taskId <- parseTaskId (lineTaskId traceLine)
  attemptId' <- parseAttemptId (lineAttemptId traceLine)
  updated <-
    case lineEvent traceLine of
      "start" -> do
        ensureTaskAbsent taskId store
        let task =
              newTask
                taskId
                attemptId'
                traceClient
                timestamp
                (TaskSpec "tla trace" Nothing Nothing Nothing Nothing [])
        storeOrFail (insertTask task store)
      "resume" -> do
        beforeTask <- storeOrFail (getTask taskId store)
        let beforeAttempt = currentAttempt beforeTask
        resumed <- storeOrFail (resumeTask timestamp taskId attemptId' store)
        afterTask <- storeOrFail (getTask taskId resumed)
        case findAttempt (attemptId beforeAttempt) afterTask of
          Nothing -> Left "old attempt disappeared after resume"
          Just preserved ->
            when (attemptState preserved /= attemptState beforeAttempt) $
              Left "old attempt state changed after resume"
        pure resumed
      eventName -> do
        task <- storeOrFail (getTask taskId store)
        let attempt = currentAttempt task
        when (attemptId attempt /= attemptId') $
          Left ("attempt mismatch for " <> T.unpack (lineTaskId traceLine))
        event <-
          maybe
            (Left ("unknown event: " <> T.unpack eventName))
            Right
            (eventFor eventName)
        storeOrFail (applyTaskEvent timestamp taskId event store)
  checkExpectedState taskId attemptId' (lineExpectedState traceLine) updated
  pure updated

checkExpectedState :: TaskId -> AttemptId -> Text -> Store -> Either String ()
checkExpectedState taskId attemptId' expected store = do
  task <- storeOrFail (getTask taskId store)
  let attempt = currentAttempt task
  when (attemptId attempt /= attemptId') $
    Left ("attempt mismatch after event for " <> T.unpack (taskIdText taskId))
  when (stateToText (attemptState attempt) /= expected) $
    Left $
      "state mismatch for " <> T.unpack (taskIdText taskId)
        <> ": expected " <> T.unpack expected
        <> ", got " <> T.unpack (stateToText (attemptState attempt))

ensureTaskAbsent :: TaskId -> Store -> Either String ()
ensureTaskAbsent taskId store =
  case getTask taskId store of
    Right _ -> Left ("task already exists: " <> T.unpack (taskIdText taskId))
    Left (StoreTaskNotFound _) -> Right ()
    Left err -> Left (T.unpack (storeErrorText err))

eventFor :: Text -> Maybe TaskEvent
eventFor eventName = case eventName of
  "dispatch" -> Just Dispatch
  "agent_ready" -> Just AgentReady
  "complete" -> Just Complete
  "fail" -> Just (Fail AgentError)
  "cancel" -> Just RequestCancel
  "cancel_again" -> Just RequestCancel
  "teardown_complete" -> Just TeardownComplete
  "host_restart" -> Just HostRestart
  _ -> Nothing

parseTaskId :: Text -> Either String TaskId
parseTaskId text = either (Left . T.unpack . taskErrorText) Right (mkTaskId text)

parseAttemptId :: Text -> Either String AttemptId
parseAttemptId text = either (Left . T.unpack . taskErrorText) Right (mkAttemptId text)

storeOrFail :: Either StoreError a -> Either String a
storeOrFail = either (Left . T.unpack . storeErrorText) Right

traceClient :: ClientLabel
traceClient = either (error . T.unpack . taskErrorText) id (mkClientLabel "tla-trace")
