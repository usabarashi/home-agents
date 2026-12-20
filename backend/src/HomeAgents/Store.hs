{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.Store
  ( Store
  , emptyStore
  , StoreError (..)
  , storeErrorText
  , insertTask
  , getTask
  , getTasks
  , SessionCursor (..)
  , listSessionsPage
  , unfinishedTaskCount
  , appendLogMessage
  , logsSince
  , logsFor
  , applyTaskEvent
  , applyTaskEventForAttempt
  , resumeTask
  , resumeTaskWithPrompt
  , resumeTaskExpected
  , resumeTaskExpectedWithPrompt
  , resumeTaskExpectedPending
  , resumeTaskExpectedPendingWithPrompt
  , resumeLaunchStep
  , cancelQueuedTask
  , setAttemptStep
  , setAttemptExitCode
  , setChangedFiles
  , taskLogPath
  , LogWriter
  , newLogWriter
  , appendLogMessageToFile
  , readLogEntries
  , loadTaskLogs
  , loadTaskLogsInto
  , deleteTask
  , publishTask
  , replaceTaskMap
  ) where

import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Concurrent.STM (TVar, atomically, modifyTVar', readTVar, readTVarIO, writeTVar)
import Control.Exception (IOException, catch, mask, onException, try)
import Data.Aeson (FromJSON (..), ToJSON (..), eitherDecodeStrict', encode, object, withObject, (.:), (.=))
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Lazy.Char8 as BL8
import Data.Foldable (toList)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import Data.Sequence (Seq, fromList, (|>))
import qualified Data.Sequence as Seq
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (UTCTime)
import HomeAgents.StateMachine (TaskEvent (..), TransitionError, transition)
import HomeAgents.Types
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile)
import System.IO (IOMode (AppendMode, ReadMode, ReadWriteMode), hFileSize, hFlush, hSetFileSize, withFile)
import System.FilePath ((</>), takeDirectory)

data Store = Store
  { storeTasks :: Map.Map TaskId Task
  , storeLogs :: Map.Map TaskId (Seq LogEntry)
  }
  deriving stock (Eq, Show)

emptyStore :: Store
emptyStore = Store Map.empty Map.empty

data StoreError
  = StoreTaskNotFound TaskId
  | StoreTaskAlreadyExists TaskId
  | StoreTransitionError TransitionError
  | StoreAttemptNotCurrent TaskId AttemptId
  | StoreResumeNotTerminal TaskState
  | StoreResumeNotCurrent TaskId AttemptId
  | StoreTaskNotQueued TaskState
  | StoreTerminalAttempt TaskState
  | StoreAttemptAlreadyExists AttemptId
  | StoreReconcileNotPending TaskId AttemptId
  | StoreLogOrderError TaskId
  | StoreLogWriteError FilePath String
  | StoreLogParseError FilePath Int String
  | StorePersistenceError Text
  deriving stock (Eq, Show)

storeErrorText :: StoreError -> Text
storeErrorText err = case err of
  StoreTaskNotFound tid -> "task not found: " <> taskIdText tid
  StoreTaskAlreadyExists tid -> "task already exists: " <> taskIdText tid
  StoreTransitionError transitionError -> "invalid transition: " <> T.pack (show transitionError)
  StoreAttemptNotCurrent tid aid -> "attempt is not current: " <> taskIdText tid <> " " <> attemptIdText aid
  StoreResumeNotTerminal taskState -> "cannot resume from state: " <> stateToText taskState
  StoreResumeNotCurrent tid aid -> "resume predecessor is not current: " <> taskIdText tid <> " " <> attemptIdText aid
  StoreTaskNotQueued state -> "task is not queued: " <> stateToText state
  StoreTerminalAttempt taskState -> "cannot update terminal attempt: " <> stateToText taskState
  StoreAttemptAlreadyExists aid -> "attempt already exists: " <> attemptIdText aid
  StoreReconcileNotPending tid aid ->
    "attempt is not a retained pending resume: " <> taskIdText tid <> " " <> attemptIdText aid
  StoreLogOrderError tid -> "log sequence is not strictly increasing for task: " <> taskIdText tid
  StoreLogWriteError path message -> "cannot write " <> T.pack path <> ": " <> T.pack message
  StoreLogParseError path lineNo message ->
    "cannot parse " <> T.pack path <> ":" <> T.pack (show lineNo) <> ": " <> T.pack message
  StorePersistenceError message -> "metadata persistence failed: " <> message

insertTask :: Task -> Store -> Either StoreError Store
insertTask task store
  | Map.member (taskId task) (storeTasks store) =
      Left (StoreTaskAlreadyExists (taskId task))
  | otherwise =
      Right store {storeTasks = Map.insert (taskId task) task (storeTasks store)}

getTask :: TaskId -> Store -> Either StoreError Task
getTask tid store =
  maybe (Left (StoreTaskNotFound tid)) Right (Map.lookup tid (storeTasks store))

getTasks :: Store -> [Task]
getTasks = Map.elems . storeTasks

data SessionCursor = SessionCursor
  { sessionCursorUnfinished :: Bool
  , sessionCursorUpdatedAt :: UTCTime
  , sessionCursorTaskId :: TaskId
  }
  deriving stock (Eq, Show)

instance ToJSON SessionCursor where
  toJSON cursor =
    object
      [ "unfinished" .= sessionCursorUnfinished cursor
      , "updated_at" .= sessionCursorUpdatedAt cursor
      , "task_id" .= sessionCursorTaskId cursor
      ]

instance FromJSON SessionCursor where
  parseJSON = withObject "SessionCursor" $ \objectValue ->
    SessionCursor
      <$> objectValue .: "unfinished"
      <*> objectValue .: "updated_at"
      <*> objectValue .: "task_id"


listSessionsPage :: Int -> Maybe SessionCursor -> Store -> Either StoreError ([Task], Maybe SessionCursor)
listSessionsPage limit cursor store =
  let ordered = reverse (sortOn sessionOrderKey (getTasks store))
      remaining = case cursor of
        Nothing -> ordered
        Just value -> filter (\task -> sessionOrderKey task < sessionCursorKey value) ordered
      pagePlus = take (limit + 1) remaining
      page = take limit pagePlus
      nextCursor =
        if limit > 0 && length pagePlus > limit
          then Just (sessionCursorFor (last page))
          else Nothing
   in Right (page, nextCursor)


sessionOrderKey :: Task -> (Bool, UTCTime, TaskId)
sessionOrderKey task =
  let attempt = currentAttempt task
   in (not (isTerminal (attemptState attempt)), attemptUpdatedAt attempt, taskId task)


sessionCursorKey :: SessionCursor -> (Bool, UTCTime, TaskId)
sessionCursorKey cursor =
  ( sessionCursorUnfinished cursor
  , sessionCursorUpdatedAt cursor
  , sessionCursorTaskId cursor
  )


sessionCursorFor :: Task -> SessionCursor
sessionCursorFor task =
  let (unfinished, updatedAt, tid) = sessionOrderKey task
   in SessionCursor unfinished updatedAt tid


unfinishedTaskCount :: Store -> Int
unfinishedTaskCount store =
  length (filter (not . isTerminal . attemptState . currentAttempt) (getTasks store))

deleteTask :: TaskId -> Store -> Either StoreError Store
deleteTask tid store
  | Map.member tid (storeTasks store) =
      Right store {storeTasks = Map.delete tid (storeTasks store), storeLogs = Map.delete tid (storeLogs store)}
  | otherwise = Left (StoreTaskNotFound tid)

publishTask :: Task -> Store -> Store
publishTask task store = store {storeTasks = Map.insert (taskId task) task (storeTasks store)}

replaceTaskMap :: Store -> Store -> Store
replaceTaskMap source target = target {storeTasks = storeTasks source}

appendLogMessage :: TaskId -> UTCTime -> LogStream -> LogLevel -> Text -> Store -> Either StoreError (LogEntry, Store)
appendLogMessage tid timestamp stream level message store = do
  _ <- getTask tid store
  let logs = Map.findWithDefault Seq.empty tid (storeLogs store)
      nextSeq =
        if Seq.null logs
          then 1
          else logSeq (Seq.index logs (Seq.length logs - 1)) + 1
      entry = LogEntry nextSeq timestamp stream level message
      appended = logs |> entry
  pure (entry, store {storeLogs = Map.insert tid (trimLogEntries appended) (storeLogs store)})

maxLogEntriesPerTask :: Int
maxLogEntriesPerTask = 10000

trimLogEntries :: Seq LogEntry -> Seq LogEntry
trimLogEntries entries =
  if Seq.length entries > maxLogEntriesPerTask
    then Seq.drop (Seq.length entries - maxLogEntriesPerTask) entries
    else entries

logsFor :: TaskId -> Store -> Either StoreError [LogEntry]
logsFor tid store = do
  _ <- getTask tid store
  pure (maybe [] toList (Map.lookup tid (storeLogs store)))

logsSince :: TaskId -> Maybe Int -> Store -> Either StoreError [LogEntry]
logsSince tid since store = do
  entries <- logsFor tid store
  pure $ case since of
    Nothing -> entries
    Just cursor -> filter ((> cursor) . logSeq) entries

applyTaskEvent :: UTCTime -> TaskId -> TaskEvent -> Store -> Either StoreError Store
applyTaskEvent now tid event store = do
  task <- getTask tid store
  case transition (attemptState (currentAttempt task)) event of
    Left transitionError -> Left (StoreTransitionError transitionError)
    Right newState -> do
      cleared <- clearResumeMarker now tid event store
      updateAttemptStateUnchecked now tid newState (eventReason event) cleared

clearResumeMarker :: UTCTime -> TaskId -> TaskEvent -> Store -> Either StoreError Store
clearResumeMarker now tid event store = case event of
  Dispatch -> clear
  Fail _ -> clear
  _ -> Right store
  where
    clear = do
      task <- getTask tid store
      if attemptStep (currentAttempt task) == Just resumeLaunchStep
        then updateCurrentAttempt now tid (\attempt -> attempt {attemptStep = Nothing}) store
        else Right store

applyTaskEventForAttempt :: UTCTime -> TaskId -> AttemptId -> TaskEvent -> Store -> Either StoreError Store
applyTaskEventForAttempt now tid aid event store = do
  task <- getTask tid store
  let current = currentAttempt task
  if attemptId current /= aid
    then Left (StoreAttemptNotCurrent tid aid)
    else applyTaskEvent now tid event store

updateCurrentAttempt :: UTCTime -> TaskId -> (Attempt -> Attempt) -> Store -> Either StoreError Store
updateCurrentAttempt now tid updateFn store = do
  task <- getTask tid store
  let attempts =
        updateLast
          (\attempt -> let updated = updateFn attempt in updated {attemptUpdatedAt = now})
          (taskAttempts task)
  pure store {storeTasks = Map.insert tid (task {taskAttempts = attempts}) (storeTasks store)}

updateAttemptStateUnchecked :: UTCTime -> TaskId -> TaskState -> Maybe FailureReason -> Store -> Either StoreError Store
updateAttemptStateUnchecked now tid newState reason =
  updateCurrentAttempt now tid $ \attempt ->
    attempt
      { attemptState = newState
      , attemptStartedAt = startedAt attempt
      , attemptFinishedAt = finishedAt attempt
      , attemptReason = maybe (attemptReason attempt) Just reason
      }
  where
    startedAt attempt = case attemptStartedAt attempt of
      Just timestamp -> Just timestamp
      Nothing
        | newState == Starting || newState == Running -> Just now
        | otherwise -> Nothing
    finishedAt attempt
      | isTerminal newState = maybe (Just now) Just (attemptFinishedAt attempt)
      | otherwise = attemptFinishedAt attempt

eventReason :: TaskEvent -> Maybe FailureReason
eventReason event = case event of
  Fail reason -> Just reason
  _ -> Nothing

resumeTask :: UTCTime -> TaskId -> AttemptId -> Store -> Either StoreError Store
resumeTask now tid newAttemptId = resumeTaskFrom now tid Nothing Nothing newAttemptId

resumeTaskWithPrompt :: UTCTime -> TaskId -> Text -> AttemptId -> Store -> Either StoreError Store
resumeTaskWithPrompt now tid prompt newAttemptId = resumeTaskFrom now tid Nothing (Just prompt) newAttemptId

resumeTaskExpected :: UTCTime -> TaskId -> AttemptId -> AttemptId -> Store -> Either StoreError Store
resumeTaskExpected now tid expectedAttemptId newAttemptId = resumeTaskFrom now tid (Just expectedAttemptId) Nothing newAttemptId

resumeTaskExpectedWithPrompt :: UTCTime -> TaskId -> AttemptId -> Text -> AttemptId -> Store -> Either StoreError Store
resumeTaskExpectedWithPrompt now tid expectedAttemptId prompt newAttemptId = resumeTaskFrom now tid (Just expectedAttemptId) (Just prompt) newAttemptId

resumeTaskExpectedPending :: UTCTime -> TaskId -> AttemptId -> AttemptId -> Store -> Either StoreError Store
resumeTaskExpectedPending now tid expectedAttemptId newAttemptId store = do
  resumed <- resumeTaskExpected now tid expectedAttemptId newAttemptId store
  setAttemptStep now tid (Just resumeLaunchStep) resumed

resumeTaskExpectedPendingWithPrompt :: UTCTime -> TaskId -> AttemptId -> Text -> AttemptId -> Store -> Either StoreError Store
resumeTaskExpectedPendingWithPrompt now tid expectedAttemptId prompt newAttemptId store = do
  resumed <- resumeTaskExpectedWithPrompt now tid expectedAttemptId prompt newAttemptId store
  setAttemptStep now tid (Just resumeLaunchStep) resumed

resumeLaunchStep :: Text
resumeLaunchStep = "resume_launch"

resumeTaskFrom :: UTCTime -> TaskId -> Maybe AttemptId -> Maybe Text -> AttemptId -> Store -> Either StoreError Store
resumeTaskFrom now tid expectedAttemptId prompt newAttemptId store = do
  task <- getTask tid store
  let current = currentAttempt task
  case expectedAttemptId of
    Just expected | attemptId current /= expected -> Left (StoreResumeNotCurrent tid expected)
    _
      | not (isTerminal (attemptState current)) -> Left (StoreResumeNotTerminal (attemptState current))
      | any ((== newAttemptId) . attemptId) (NE.toList (taskAttempts task)) -> Left (StoreAttemptAlreadyExists newAttemptId)
      | otherwise ->
          let attempt =
                Attempt
                  { attemptId = newAttemptId
                  , attemptState = Queued
                  , attemptStep = Nothing
                  , attemptPrompt = prompt
                  , attemptCreatedAt = now
                  , attemptUpdatedAt = now
                  , attemptStartedAt = Nothing
                  , attemptFinishedAt = Nothing
                  , attemptReason = Nothing
                  , attemptExitCode = Nothing
                  , attemptChangedFiles = []
                  }
              attempts = taskAttempts task <> (attempt :| [])
           in pure store {storeTasks = Map.insert tid (task {taskAttempts = attempts}) (storeTasks store)}

cancelQueuedTask :: UTCTime -> TaskId -> AttemptId -> Store -> Either StoreError Store
cancelQueuedTask now tid aid store = do
  task <- getTask tid store
  let current = currentAttempt task
  if attemptId current /= aid
    then Left (StoreAttemptNotCurrent tid aid)
    else if attemptState current /= Queued
      then Left (StoreTaskNotQueued (attemptState current))
      else do
        cancelling <- applyTaskEvent now tid RequestCancel store
        applyTaskEvent now tid TeardownComplete cancelling

ensureMutableAttempt :: Store -> TaskId -> Either StoreError ()
ensureMutableAttempt store tid = do
  task <- getTask tid store
  let state = attemptState (currentAttempt task)
  if isTerminal state then Left (StoreTerminalAttempt state) else Right ()

setAttemptStep :: UTCTime -> TaskId -> Maybe Text -> Store -> Either StoreError Store
setAttemptStep now tid step store = do
  _ <- ensureMutableAttempt store tid
  updateCurrentAttempt now tid (\attempt -> attempt {attemptStep = step}) store

setAttemptExitCode :: UTCTime -> TaskId -> Maybe Int -> Store -> Either StoreError Store
setAttemptExitCode now tid exitCode store = do
  _ <- ensureMutableAttempt store tid
  updateCurrentAttempt now tid (\attempt -> attempt {attemptExitCode = exitCode}) store

setChangedFiles :: UTCTime -> TaskId -> [Text] -> Store -> Either StoreError Store
setChangedFiles now tid files store = do
  _ <- ensureMutableAttempt store tid
  updateCurrentAttempt now tid (\attempt -> attempt {attemptChangedFiles = files}) store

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

insertLogEntry :: TaskId -> LogEntry -> Store -> Store
insertLogEntry tid entry store =
  let logs = Map.findWithDefault Seq.empty tid (storeLogs store) |> entry
   in store {storeLogs = Map.insert tid (trimLogEntries logs) (storeLogs store)}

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

setTaskLogs :: TaskId -> [LogEntry] -> Store -> Either StoreError Store
setTaskLogs tid entries store = do
  _ <- getTask tid store
  let kept = drop (max 0 (length entries - maxLogEntriesPerTask)) entries
  pure store {storeLogs = Map.insert tid (fromList kept) (storeLogs store)}

validateLogOrder :: TaskId -> [LogEntry] -> Either StoreError ()
validateLogOrder tid entries =
  if and (zipWith (<) (map logSeq entries) (drop 1 (map logSeq entries)))
    then Right ()
    else Left (StoreLogOrderError tid)

updateLast :: (a -> a) -> NonEmpty a -> NonEmpty a
updateLast updateFn (x :| []) = updateFn x :| []
updateLast updateFn (x :| (y : ys)) = x :| toList (updateLast updateFn (y :| ys))
