{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.Persistence
  ( Persistence
  , PersistenceError (..)
  , persistenceErrorText
  , openPersistence
  , closePersistence
  , acquirePersistenceLock
  , loadPersistedStore
  , maxJournalEntryBytes
  , persistTask
  , withMetadata
  , withMetadataPendingInsert
  , confirmPendingInsert
  , discardPersistedTask
  , recoverJournal
  , reconcileStartup
  , reconcilePendingResumesWith
  , PendingResumeDisposition (..)
  , deletePersistedTask
  , setBeforePublishFailure
  , setAfterCommitFailure
  , setJournalSyncFailure
  , queuedStartupAttempts
  ) where

import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVarIO, writeTVar)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Control.Exception (IOException, SomeAsyncException, SomeException, bracket, fromException, mask, onException, throwIO, try)
import Control.Monad (foldM, forM, unless, void, when)
import qualified Data.Aeson as Aeson
import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, (.:), (.:?), (.=))
import qualified Data.ByteString as BS
import Data.List (isPrefixOf)
import qualified Data.ByteString.Lazy as BL
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (UTCTime, defaultTimeLocale, formatTime, getCurrentTime, parseTimeM)
import Foreign.C (CInt (..), CString, withCString)
import Foreign.C.Error (throwErrnoIfMinus1_)
import HomeAgents.Container.Resume (ClaimPhase (..))
import HomeAgents.StateMachine (TaskEvent (Fail, HostRestart))
import HomeAgents.Store
import HomeAgents.Types
import qualified Database.SQLite.Simple as SQLite
import Database.SQLite.Simple.FromRow (FromRow (..), field)
import Database.SQLite.Simple.ToField (ToField (..))
import System.Directory (canonicalizePath, createDirectoryIfMissing, doesFileExist, listDirectory)
import System.FilePath (takeBaseName, takeDirectory, takeExtension, takeFileName, (</>))
import System.IO (Handle, SeekMode (AbsoluteSeek), hClose)
import System.Posix.Files (FileStatus, fileSize, getFdStatus, isDirectory, isRegularFile, linkCount, setFdMode, setFileMode)
import System.Posix.IO (LockRequest (WriteLock), OpenFileFlags (..), OpenMode (ReadOnly, ReadWrite, WriteOnly), closeFd, defaultFileFlags, fdToHandle, openFd, openFdAt, setLock)
import qualified System.Posix.IO.ByteString as PIO
import System.Posix.Process (getProcessID)
import System.Posix.Types (Fd (..))
import System.Posix.Unistd (fileSynchronise)

foreign import ccall unsafe "renameat" c_renameat :: CInt -> CString -> CInt -> CString -> IO CInt

foreign import ccall unsafe "unlinkat" c_unlinkat :: CInt -> CString -> CInt -> IO CInt

maxJournalEntryBytes :: Int
maxJournalEntryBytes = 1024 * 1024

data Persistence = Persistence
  { persistenceConnection :: SQLite.Connection
  , persistenceLock :: MVar ()
  , persistenceBroken :: TVar Bool
  , persistenceBeforePublish :: IORef Bool
  , persistenceAfterCommitFailure :: IORef Bool
  , persistenceDatabasePath :: FilePath
  , persistenceJournalDirectory :: FilePath
  , persistenceIntentCounter :: IORef Integer
  , persistenceJournalSyncFailure :: IORef Bool
  , persistenceInstanceLock :: IORef (Maybe Fd)
  }

data PersistenceError
  = PersistenceOpenError String
  | PersistenceQueryError String
  | PersistenceDecodeError String
  deriving stock (Eq, Show)

persistenceErrorText :: PersistenceError -> Text
persistenceErrorText err = case err of
  PersistenceOpenError message -> "cannot open database: " <> T.pack message
  PersistenceQueryError message -> "database error: " <> T.pack message
  PersistenceDecodeError message -> "invalid persisted metadata: " <> T.pack message

openPersistence :: FilePath -> IO (Either PersistenceError Persistence)
openPersistence path = do
  result <- try $ do
    createDirectoryIfMissing True (takeDirectory path)
    canonicalDirectory <- canonicalizePath (takeDirectory path)
    let candidatePath = canonicalDirectory </> takeFileName path
    fileExists <- doesFileExist candidatePath
    canonicalPath <- if fileExists then canonicalizePath candidatePath else pure candidatePath
    let journalDirectory = canonicalPath <> ".journal"
    createDirectoryIfMissing True journalDirectory
    setFileMode journalDirectory 0o700
    syncDirectory (takeDirectory journalDirectory)
    connection <- SQLite.open canonicalPath
    setFileMode canonicalPath 0o600
    SQLite.execute_ connection "PRAGMA foreign_keys = ON"
    ensureSchema connection
    lock <- newMVar ()
    broken <- newTVarIO False
    beforePublish <- newIORef False
    afterCommitFailure <- newIORef False
    intentCounter <- newIORef 0
    journalSyncFailure <- newIORef False
    instanceLock <- newIORef Nothing
    pure (Persistence connection lock broken beforePublish afterCommitFailure canonicalPath journalDirectory intentCounter journalSyncFailure instanceLock)
  pure $ case result of
    Left exception -> Left (PersistenceOpenError (show (exception :: SomeException)))
    Right value -> Right value

closePersistence :: Persistence -> IO ()
closePersistence persistence = do
  held <- atomicModifyIORef' (persistenceInstanceLock persistence) (\value -> (Nothing, value))
  case held of
    Nothing -> pure ()
    Just fd -> void (try (closeFd fd) :: IO (Either IOException ()))
  SQLite.close (persistenceConnection persistence)

acquirePersistenceLock :: Persistence -> IO (Either PersistenceError ())
acquirePersistenceLock persistence = do
  held <- readIORef (persistenceInstanceLock persistence)
  case held of
    Just _ -> pure (Right ())
    Nothing -> do
      let lockPath = persistenceDatabasePath persistence <> ".lock"
      result <- try $ do
        fd <- openFd lockPath ReadWrite defaultFileFlags {creat = Just 0o600, nofollow = True, cloexec = True}
        status <- getFdStatus fd
        if not (isRegularFile status) || linkCount status /= 1
          then closeFd fd >> ioError (userError "database lock path is unsafe")
          else do
            setLock fd (WriteLock, AbsoluteSeek, 0, 0)
              `onException` closeFd fd
            setFdMode fd 0o600
            writeIORef (persistenceInstanceLock persistence) (Just fd)
            pure ()
      case result of
        Left (exception :: IOException) -> pure (Left (PersistenceOpenError ("cannot lock database: " <> show exception)))
        Right () -> pure (Right ())

openJournalDirectory :: Persistence -> IO Fd
openJournalDirectory persistence = do
  fd <- openFd (persistenceJournalDirectory persistence) ReadOnly defaultFileFlags {directory = True, nofollow = True, cloexec = True}
  status <- getFdStatus fd
  if isDirectory status
    then pure fd
    else closeFd fd >> ioError (userError "journal path is not a directory")

unlinkAt :: Fd -> FilePath -> IO ()
unlinkAt directory name =
  withCString name $ \path ->
    throwErrnoIfMinus1_ "unlinkat" (c_unlinkat (fdNumber directory) path 0)

renameAt :: Fd -> FilePath -> FilePath -> IO ()
renameAt directory oldName newName =
  withCString oldName $ \oldPath ->
    withCString newName $ \newPath ->
      throwErrnoIfMinus1_ "renameat" (c_renameat (fdNumber directory) oldPath (fdNumber directory) newPath)

fdNumber :: Fd -> CInt
fdNumber (Fd fd) = fd

ensureSchema :: SQLite.Connection -> IO ()
ensureSchema connection =
  withTransactionSafe connection $ do
    SQLite.execute_
      connection
      "CREATE TABLE IF NOT EXISTS schema_meta (key TEXT PRIMARY KEY, value TEXT NOT NULL)"
    SQLite.execute_
      connection
      "CREATE TABLE IF NOT EXISTS tasks (\
      \ task_id TEXT PRIMARY KEY,\
      \ prompt TEXT NOT NULL,\
      \ repository_id TEXT,\
      \ model TEXT,\
      \ resources_json TEXT,\
      \ client_label TEXT NOT NULL,\
      \ created_at TEXT NOT NULL,\
      \ repository_binding_json TEXT\
      \)"
    SQLite.execute_
      connection
      "CREATE TABLE IF NOT EXISTS attempts (\
      \ attempt_id TEXT PRIMARY KEY,\
      \ task_id TEXT NOT NULL REFERENCES tasks(task_id) ON DELETE CASCADE,\
      \ ordinal INTEGER NOT NULL,\
      \ state TEXT NOT NULL,\
      \ step TEXT,\
      \ prompt TEXT,\
      \ created_at TEXT NOT NULL,\
      \ updated_at TEXT NOT NULL,\
      \ started_at TEXT,\
      \ finished_at TEXT,\
      \ reason TEXT,\
      \ exit_code INTEGER,\
      \ changed_files_json TEXT NOT NULL,\
      \ UNIQUE(task_id, ordinal)\
      \)"
    SQLite.execute_
      connection
      "CREATE INDEX IF NOT EXISTS attempts_task_idx ON attempts(task_id, ordinal)"
    SQLite.execute_
      connection
      "INSERT OR IGNORE INTO schema_meta(key, value) VALUES ('schema_version', '2')"
    versions <- SQLite.query_ connection "SELECT value FROM schema_meta WHERE key = 'schema_version'"
    case versions of
      [SQLite.Only version] | version == ("1" :: Text) -> do
        SQLite.execute_ connection "ALTER TABLE attempts ADD COLUMN prompt TEXT"
        SQLite.execute_ connection "UPDATE schema_meta SET value = '2' WHERE key = 'schema_version'"
        migrateToThree connection
      [SQLite.Only version] | version == ("2" :: Text) -> migrateToThree connection
      [SQLite.Only version] | version == ("3" :: Text) -> pure ()
      _ -> fail "unsupported database schema version"

migrateToThree :: SQLite.Connection -> IO ()
migrateToThree connection = do
  columns <- SQLite.query_ connection "SELECT name FROM pragma_table_info('tasks')" :: IO [SQLite.Only Text]
  let hasColumn = not (null [() | SQLite.Only name <- columns, name == "repository_binding_json"])
  unless hasColumn $
    SQLite.execute_ connection "ALTER TABLE tasks ADD COLUMN repository_binding_json TEXT"
  SQLite.execute_ connection "UPDATE schema_meta SET value = '3' WHERE key = 'schema_version'"

loadPersistedStore :: Persistence -> IO (Either PersistenceError Store)
loadPersistedStore persistence =
  withMVar (persistenceLock persistence) $ \_ -> loadStoreUnlocked persistence

loadStoreUnlocked :: Persistence -> IO (Either PersistenceError Store)
loadStoreUnlocked persistence = do
  result <- trySync $ do
    taskRows <- SQLite.query_ (persistenceConnection persistence) selectTasks
    attemptRows <- SQLite.query_ (persistenceConnection persistence) selectAttempts
    let attemptsByTask :: Map.Map Text [AttemptRow]
        attemptsByTask =
          Map.fromListWith (flip (<>))
            [ (rowAttemptTaskId attemptRow, [attemptRow])
            | attemptRow <- attemptRows
            ]
    case traverse (decodeTask attemptsByTask) taskRows of
      Left err -> pure (Left err)
      Right tasks -> pure (Right (foldr insertIntoEmpty emptyStore tasks))
  pure $ case result of
    Left exception -> Left (PersistenceQueryError (show exception))
    Right (Left err) -> Left err
    Right (Right store) -> Right store
  where
    insertIntoEmpty task store =
      case insertTask task store of
        Right updated -> updated
        Left _ -> store

loadPersistedTaskUnlocked :: Persistence -> TaskId -> IO (Either PersistenceError (Maybe Task))
loadPersistedTaskUnlocked persistence tid = do
  result <- trySync $ do
    taskRows <- SQLite.query (persistenceConnection persistence) selectTaskById (SQLite.Only (taskIdText tid))
    attemptRows <- SQLite.query (persistenceConnection persistence) selectAttemptsByTask (SQLite.Only (taskIdText tid))
    case taskRows of
      [] -> pure (Right Nothing)
      [taskRow] ->
        pure (Just <$> decodeTask (Map.singleton (taskIdText tid) attemptRows) taskRow)
      _ -> pure (Left (PersistenceDecodeError ("duplicate task row: " <> T.unpack (taskIdText tid))))
  pure $ case result of
    Left exception -> Left (PersistenceQueryError (show exception))
    Right value -> value

selectTasks :: SQLite.Query
selectTasks =
  "SELECT task_id, prompt, repository_id, model, resources_json, client_label, created_at, repository_binding_json \
  \FROM tasks ORDER BY created_at, task_id"

selectAttempts :: SQLite.Query
selectAttempts =
  "SELECT task_id, attempt_id, ordinal, state, step, prompt, created_at, updated_at, \
  \started_at, finished_at, reason, exit_code, changed_files_json \
  \FROM attempts ORDER BY task_id, ordinal"

selectTaskById :: SQLite.Query
selectTaskById =
  "SELECT task_id, prompt, repository_id, model, resources_json, client_label, created_at, repository_binding_json \
  \FROM tasks WHERE task_id = ?"

selectAttemptsByTask :: SQLite.Query
selectAttemptsByTask =
  "SELECT task_id, attempt_id, ordinal, state, step, prompt, created_at, updated_at, \
  \started_at, finished_at, reason, exit_code, changed_files_json \
  \FROM attempts WHERE task_id = ? ORDER BY ordinal"

data TaskRow = TaskRow
  { rowTaskId :: Text
  , rowPrompt :: Text
  , rowRepository :: Maybe Text
  , rowModel :: Maybe Text
  , rowResources :: Maybe Text
  , rowClient :: Text
  , rowCreatedAt :: Text
  , rowRepositoryBinding :: Maybe Text
  }

instance FromRow TaskRow where
  fromRow =
    TaskRow
      <$> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field

data AttemptRow = AttemptRow
  { rowAttemptTaskId :: Text
  , rowAttemptId :: Text
  , rowOrdinal :: Int
  , rowState :: Text
  , rowStep :: Maybe Text
  , rowAttemptPrompt :: Maybe Text
  , rowAttemptCreatedAt :: Text
  , rowAttemptUpdatedAt :: Text
  , rowAttemptStartedAt :: Maybe Text
  , rowAttemptFinishedAt :: Maybe Text
  , rowReason :: Maybe Text
  , rowExitCode :: Maybe Int
  , rowChangedFiles :: Text
  }

instance FromRow AttemptRow where
  fromRow =
    AttemptRow
      <$> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field

decodeTask :: Map.Map Text [AttemptRow] -> TaskRow -> Either PersistenceError Task
decodeTask attemptsByTask row = do
  taskIdValue <- either (Left . PersistenceDecodeError . T.unpack . taskErrorText) Right (mkTaskId (rowTaskId row))
  clientValue <- either (Left . PersistenceDecodeError . T.unpack . taskErrorText) Right (mkClientLabel (rowClient row))
  createdAt <- decodeTime "tasks.created_at" (rowCreatedAt row)
  resources <- traverse (decodeJson "tasks.resources_json") (rowResources row)
  repositoryBinding <- traverse (decodeJson "tasks.repository_binding_json") (rowRepositoryBinding row)
  attemptRows <- sortAttempts (Map.findWithDefault [] (rowTaskId row) attemptsByTask)
  attempts <- traverse decodeAttempt attemptRows
  case attempts of
    [] -> Left (PersistenceDecodeError ("task has no attempts: " <> T.unpack (rowTaskId row)))
    first : rest ->
      Right
        Task
          { taskId = taskIdValue
          , taskSpec =
              TaskSpec
                { taskPrompt = rowPrompt row
                , taskRepository = rowRepository row
                , taskModel = rowModel row
                , taskResources = resources
                , taskSessionFile = Nothing
                }
          , taskClient = clientValue
          , taskCreatedAt = createdAt
          , taskAttempts = first :| rest
          , taskRepositoryBinding = repositoryBinding
          }

decodeAttempt :: AttemptRow -> Either PersistenceError Attempt
decodeAttempt row = do
  attemptIdValue <- either (Left . PersistenceDecodeError . T.unpack . taskErrorText) Right (mkAttemptId (rowAttemptId row))
  state <- maybe (Left (PersistenceDecodeError ("unknown attempt state: " <> T.unpack (rowState row)))) Right (parseState (rowState row))
  reason <- case rowReason row of
    Nothing -> pure Nothing
    Just raw ->
      case parseFailureReason raw of
        Nothing -> Left (PersistenceDecodeError ("unknown failure reason: " <> T.unpack raw))
        Just parsed -> pure (Just parsed)
  created <- decodeTime "attempts.created_at" (rowAttemptCreatedAt row)
  updated <- decodeTime "attempts.updated_at" (rowAttemptUpdatedAt row)
  started <- traverse (decodeTime "attempts.started_at") (rowAttemptStartedAt row)
  finished <- traverse (decodeTime "attempts.finished_at") (rowAttemptFinishedAt row)
  changedFiles <- decodeJson "attempts.changed_files_json" (rowChangedFiles row)
  pure
    Attempt
      { attemptId = attemptIdValue
      , attemptState = state
      , attemptStep = rowStep row
      , attemptPrompt = rowAttemptPrompt row
      , attemptCreatedAt = created
      , attemptUpdatedAt = updated
      , attemptStartedAt = started
      , attemptFinishedAt = finished
      , attemptReason = reason
      , attemptExitCode = rowExitCode row
      , attemptChangedFiles = changedFiles
      }

sortAttempts :: [AttemptRow] -> Either PersistenceError [AttemptRow]
sortAttempts rows =
  let ordered = map snd (Map.toAscList (Map.fromList [(rowOrdinal row, row) | row <- rows]))
   in if length ordered == length rows
        then Right ordered
        else Left (PersistenceDecodeError "duplicate attempt ordinal")

setBeforePublishFailure :: Persistence -> Bool -> IO ()
setBeforePublishFailure persistence enabled =
  writeIORef (persistenceBeforePublish persistence) enabled

setAfterCommitFailure :: Persistence -> Bool -> IO ()
setAfterCommitFailure persistence enabled =
  writeIORef (persistenceAfterCommitFailure persistence) enabled

setJournalSyncFailure :: Persistence -> Bool -> IO ()
setJournalSyncFailure persistence enabled =
  writeIORef (persistenceJournalSyncFailure persistence) enabled

data JournalKind
  = PendingInsertJournal
  | RecoveryJournal
  | DeleteJournal
  deriving stock (Eq, Ord, Show)

data JournalIntent
  = JournalUpsert JournalKind Task
  | JournalDelete TaskId

data JournalExpectation = JournalExpectation
  { journalExpectedState :: Maybe TaskState
  , journalExpectedAttemptId :: Maybe AttemptId
  , journalExpectedCreatedAt :: Maybe UTCTime
  }

emptyJournalExpectation :: JournalExpectation
emptyJournalExpectation = JournalExpectation Nothing Nothing Nothing

data JournalEntry = JournalEntry
  { journalIntentId :: Text
  , journalExpectation :: JournalExpectation
  , journalIntent :: JournalIntent
  }

instance ToJSON JournalEntry where
  toJSON entry =
    object
      [ "intent_id" .= journalIntentId entry
      , "expected_state" .= journalExpectedState (journalExpectation entry)
      , "expected_attempt_id" .= journalExpectedAttemptId (journalExpectation entry)
      , "expected_created_at" .= journalExpectedCreatedAt (journalExpectation entry)
      , "kind" .= journalKindText (journalIntentKind (journalIntent entry))
      , "task" .= journalTaskValue (journalIntent entry)
      , "task_id" .= journalTaskId (journalIntent entry)
      ]

instance FromJSON JournalEntry where
  parseJSON = withObject "JournalEntry" $ \objectValue -> do
    intentId <- objectValue .: "intent_id"
    expectedState <- objectValue .:? "expected_state"
    expectedAttemptId <- objectValue .:? "expected_attempt_id"
    expectedCreatedAt <- objectValue .:? "expected_created_at"
    kind <- objectValue .: "kind"
    let expectation = JournalExpectation expectedState expectedAttemptId expectedCreatedAt
    case (kind :: Text) of
      "pending_insert" -> JournalEntry intentId expectation . JournalUpsert PendingInsertJournal <$> objectValue .: "task"
      "recovery" -> JournalEntry intentId expectation . JournalUpsert RecoveryJournal <$> objectValue .: "task"
      "delete" -> JournalEntry intentId expectation . JournalDelete <$> objectValue .: "task_id"
      _ -> fail ("unknown journal kind: " <> T.unpack kind)

journalKindText :: JournalKind -> Text
journalKindText kind = case kind of
  PendingInsertJournal -> "pending_insert"
  RecoveryJournal -> "recovery"
  DeleteJournal -> "delete"

journalIntentKind :: JournalIntent -> JournalKind
journalIntentKind intent = case intent of
  JournalUpsert kind _ -> kind
  JournalDelete _ -> DeleteJournal

journalTaskValue :: JournalIntent -> Maybe Task
journalTaskValue intent = case intent of
  JournalUpsert _ task -> Just task
  JournalDelete _ -> Nothing

journalTaskId :: JournalIntent -> TaskId
journalTaskId intent = case intent of
  JournalUpsert _ task -> taskId task
  JournalDelete tid -> tid

journalTaskPath :: Persistence -> TaskId -> FilePath
journalTaskPath persistence tid =
  persistenceJournalDirectory persistence
    </> ("task-" <> T.unpack (taskIdText tid) <> ".intent")

journalPath :: Persistence -> JournalIntent -> FilePath
journalPath persistence intent = journalTaskPath persistence (journalTaskId intent)

journalTaskIdFromPath :: FilePath -> Maybe TaskId
journalTaskIdFromPath path
  | takeExtension path /= ".intent" = Nothing
  | otherwise =
      case stripPrefix "task-" (takeBaseName path) of
        Just raw -> either (const Nothing) Just (mkTaskId (T.pack raw))
        Nothing -> Nothing
  where
    stripPrefix prefix value =
      if prefix `isPrefixOf` value then Just (drop (length prefix) value) else Nothing

writeJournalIntent :: Persistence -> JournalExpectation -> JournalIntent -> IO (Either PersistenceError (Text, FilePath))
writeJournalIntent persistence expectation intent = do
  intentId <- newIntentId persistence
  let path = journalPath persistence intent
      finalName = "task-" <> T.unpack (taskIdText (journalTaskId intent)) <> ".intent"
      tempName = "." <> finalName <> ".tmp-" <> T.unpack intentId
      bytes = BL.toStrict (Aeson.encode (JournalEntry intentId expectation intent))
  renamed <- newIORef False
  result <- trySync $ do
    directory <- openJournalDirectory persistence
    bracket (pure directory) closeFd $ \dirFd -> do
      tempFd <- openFdAt (Just dirFd) tempName WriteOnly defaultFileFlags {creat = Just 0o600, exclusive = True, nofollow = True, cloexec = True, trunc = True}
      let removeTemp = void (try (unlinkAt dirFd tempName) :: IO (Either IOException ()))
          closeTemp = void (try (closeFd tempFd) :: IO (Either IOException ()))
      written <- try (setFdMode tempFd 0o600 >> writeJournalBytes tempFd bytes >> fileSynchronise tempFd) `onException` (closeTemp >> removeTemp) :: IO (Either IOException ())
      case written of
        Left exception -> throwIO exception
        Right () -> do
          closed <- try (closeFd tempFd) `onException` removeTemp :: IO (Either IOException ())
          either throwIO (const (pure ())) closed
      renamedResult <- try (renameAt dirFd tempName finalName) `onException` removeTemp :: IO (Either IOException ())
      either throwIO (const (pure ())) renamedResult
      writeIORef renamed True
      syncJournalDirectory persistence
      pure (intentId, path)
  case result of
    Right value -> pure (Right value)
    Left exception -> do
      wasRenamed <- readIORef renamed
      unless wasRenamed (syncDirectoryBestEffort (persistenceJournalDirectory persistence))
      pure (Left (PersistenceQueryError ("cannot write journal: " <> show exception)))

writeJournalBytes :: Fd -> BS.ByteString -> IO ()
writeJournalBytes fd bytes = go bytes
  where
    go remaining
      | BS.null remaining = pure ()
      | otherwise = do
          written <- PIO.fdWrite fd remaining
          if written <= 0
            then ioError (userError "journal write made no progress")
            else go (BS.drop (fromIntegral written) remaining)


newIntentId :: Persistence -> IO Text
newIntentId persistence = do
  now <- getCurrentTime
  pid <- getProcessID
  counter <- atomicModifyIORef' (persistenceIntentCounter persistence) (\value -> (value + 1, value))
  pure (T.pack (formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S%QZ" now <> "-" <> show pid <> "-" <> show counter))

syncJournalDirectory :: Persistence -> IO ()
syncJournalDirectory persistence = do
  injected <- readIORef (persistenceJournalSyncFailure persistence)
  when injected (throwIO (userError "injected journal directory fsync failure"))
  syncDirectory (persistenceJournalDirectory persistence)

syncDirectory :: FilePath -> IO ()
syncDirectory path = bracket (openFd path ReadOnly defaultFileFlags) closeFd fileSynchronise

syncDirectoryBestEffort :: FilePath -> IO ()
syncDirectoryBestEffort path =
  void (try (syncDirectory path) :: IO (Either IOException ()))

removeJournalIntent :: Persistence -> Text -> FilePath -> IO ()
removeJournalIntent persistence intentId path = do
  let name = takeFileName path
  void (try (withJournalDirectory persistence $ \directory -> do
    bytes <- readJournalBytes directory name
    case bytes of
      Right content -> case Aeson.eitherDecodeStrict' content of
        Right entry | journalIntentId entry == intentId -> do
          unlinkAt directory name
          syncDirectoryBestEffort (persistenceJournalDirectory persistence)
        _ -> pure ()
      Left _ -> pure ()) :: IO (Either IOException ()))

removeJournalIfKind :: Persistence -> TaskId -> JournalKind -> IO ()
removeJournalIfKind persistence tid kind =
  void (try (withJournalDirectory persistence $ \directory -> do
    let name = takeFileName (journalTaskPath persistence tid)
    bytes <- readJournalBytes directory name
    case bytes of
      Right content -> case Aeson.eitherDecodeStrict' content of
        Right entry | journalIntentKind (journalIntent entry) == kind -> do
          unlinkAt directory name
          syncDirectoryBestEffort (persistenceJournalDirectory persistence)
        _ -> pure ()
      Left _ -> pure ()) :: IO (Either IOException ()))

removeJournalForTask :: Persistence -> TaskId -> IO ()
removeJournalForTask persistence tid =
  void (try (withJournalDirectory persistence $ \directory -> do
    let name = takeFileName (journalTaskPath persistence tid)
        legacyTemp = name <> ".tmp"
    void (try (unlinkAt directory name) :: IO (Either IOException ()))
    void (try (unlinkAt directory legacyTemp) :: IO (Either IOException ()))
    syncDirectoryBestEffort (persistenceJournalDirectory persistence)) :: IO (Either IOException ()))

withJournalDirectory :: Persistence -> (Fd -> IO a) -> IO a
withJournalDirectory persistence action = do
  directory <- openJournalDirectory persistence
  bracket (pure directory) closeFd action

readJournalBytes :: Fd -> FilePath -> IO (Either PersistenceError BS.ByteString)
readJournalBytes directory file = do
  opened <- try (openFdAt (Just directory) file ReadOnly defaultFileFlags {nofollow = True, cloexec = True, nonBlock = True}) :: IO (Either IOException Fd)
  case opened of
    Left exception -> pure (Left (PersistenceDecodeError ("journal entry unreadable: " <> file <> ": " <> show exception)))
    Right fd -> do
      statusResult <- try (getFdStatus fd) :: IO (Either IOException FileStatus)
      case statusResult of
        Left exception -> closeFd fd >> pure (Left (PersistenceDecodeError ("journal entry unreadable: " <> file <> ": " <> show exception)))
        Right status
          | not (isRegularFile status) || linkCount status /= 1 ->
              closeFd fd >> pure (Left (PersistenceDecodeError ("journal entry unsafe: " <> file)))
          | fileSize status > fromIntegral maxJournalEntryBytes ->
              closeFd fd >> pure (Left (PersistenceDecodeError ("journal entry too large: " <> file)))
          | otherwise -> do
              handleResult <- try (fdToHandle fd) :: IO (Either IOException Handle)
              case handleResult of
                Left exception -> closeFd fd >> pure (Left (PersistenceDecodeError ("journal entry unreadable: " <> file <> ": " <> show exception)))
                Right handle -> do
                  bytesResult <- try (bracket (pure handle) hClose (\h -> BS.hGet h (maxJournalEntryBytes + 1))) :: IO (Either IOException BS.ByteString)
                  pure $ case bytesResult of
                    Left exception -> Left (PersistenceDecodeError ("journal entry unreadable: " <> file <> ": " <> show exception))
                    Right bytes
                      | BS.length bytes > maxJournalEntryBytes -> Left (PersistenceDecodeError ("journal entry too large: " <> file))
                      | otherwise -> Right bytes

readJournalEntries :: Persistence -> IO (Either PersistenceError [JournalEntry])
readJournalEntries persistence = do
  result <- trySync $
    withJournalDirectory persistence $ \directory -> do
      files <- listDirectory (persistenceJournalDirectory persistence)
      parsed <- forM files $ \file ->
        case journalTaskIdFromPath file of
          Nothing -> pure (Right [])
          Just fileTaskId -> do
            bytes <- readJournalBytes directory file
            pure $ case bytes of
              Left err -> Left err
              Right content -> case Aeson.eitherDecodeStrict' content of
                Left message -> Left (PersistenceDecodeError ("invalid journal entry " <> file <> ": " <> message))
                Right entry
                  | journalTaskId (journalIntent entry) == fileTaskId -> Right [entry]
                  | otherwise -> Left (PersistenceDecodeError ("journal task id mismatch: " <> file))
      pure (concat <$> sequence parsed)
  pure $ case result of
    Left exception -> Left (PersistenceQueryError ("cannot read journal: " <> show exception))
    Right entries -> entries

recoverJournal :: Persistence -> IO (Either PersistenceError ())
recoverJournal persistence =
  withMVar (persistenceLock persistence) $ \_ -> do
    entries <- readJournalEntries persistence
    case entries of
      Left err -> pure (Left err)
      Right rawEntries -> do
        store <- loadStoreUnlocked persistence
        case store of
          Left err -> pure (Left err)
          Right loaded -> do
            let step (Left err) _ = pure (Left err)
                step (Right current) currentEntry = replayJournal persistence current currentEntry
            replayed <- foldM step (Right loaded) rawEntries
            pure (() <$ replayed)

replayJournal :: Persistence -> Store -> JournalEntry -> IO (Either PersistenceError Store)
replayJournal persistence store entry =
  case journalIntent entry of
    JournalUpsert PendingInsertJournal task -> do
      case getTask (taskId task) store of
        Left _ -> do
          removeJournalForTask persistence (taskId task)
          pure (Right store)
        Right current
          | attemptState (currentAttempt current) == Queued -> do
              deleted <- deleteTaskRow persistence (taskId task)
              case deleted of
                Left err -> pure (Left err)
                Right () -> do
                  removeJournalForTask persistence (taskId task)
                  pure (Right (either (const store) id (deleteTask (taskId task) store)))
          | otherwise -> do
              removeJournalForTask persistence (taskId task)
              pure (Right store)
    JournalUpsert RecoveryJournal task -> do
      case getTask (taskId task) store of
        Right current
          | current == task -> do
              removeJournalForTask persistence (taskId task)
              pure (Right store)
          | expectedMatches entry current -> do
              persisted <- persistTaskUnlocked persistence task
              case persisted of
                Left err -> pure (Left err)
                Right () -> do
                  removeJournalForTask persistence (taskId task)
                  pure (Right (publishTask task store))
          | otherwise ->
              pure (Left (PersistenceQueryError ("journal conflict for task " <> T.unpack (taskIdText (taskId task)))))
        Left _ ->
          pure (Left (PersistenceQueryError ("journal task is missing: " <> T.unpack (taskIdText (taskId task)))))
    JournalUpsert DeleteJournal _ ->
      pure (Left (PersistenceDecodeError "delete journal cannot use recovery kind"))
    JournalDelete tid -> do
      case getTask tid store of
        Left _ -> do
          removeJournalForTask persistence tid
          pure (Right store)
        Right current
          | expectedMatches entry current -> do
              deleted <- deleteTaskRow persistence tid
              case deleted of
                Left err -> pure (Left err)
                Right () -> do
                  removeJournalForTask persistence tid
                  pure (Right (either (const store) id (deleteTask tid store)))
          | otherwise ->
              pure (Left (PersistenceQueryError ("delete journal conflict for task " <> T.unpack (taskIdText tid))))

deleteTaskRow :: Persistence -> TaskId -> IO (Either PersistenceError ())
deleteTaskRow persistence tid = do
  result <-
    trySync $
      withTransactionSafe (persistenceConnection persistence) $
        SQLite.execute
          (persistenceConnection persistence)
          "DELETE FROM tasks WHERE task_id = ?"
          (SQLite.Only (taskIdText tid))
  pure $ case result of
    Left exception -> Left (PersistenceQueryError (show exception))
    Right () -> Right ()

expectationMatches :: JournalExpectation -> Task -> Bool
expectationMatches expectation current =
  let stateMatches = maybe True (== attemptState (currentAttempt current)) (journalExpectedState expectation)
      attemptMatches = maybe True (== attemptId (currentAttempt current)) (journalExpectedAttemptId expectation)
      createdMatches = maybe True (== taskCreatedAt current) (journalExpectedCreatedAt expectation)
   in stateMatches && attemptMatches && createdMatches

expectedMatches :: JournalEntry -> Task -> Bool
expectedMatches entry = expectationMatches (journalExpectation entry)

persistTask :: Persistence -> Task -> IO (Either PersistenceError ())
persistTask persistence task =
  withMVar (persistenceLock persistence) $ \_ -> do
    broken <- readTVarIO (persistenceBroken persistence)
    if broken
      then pure (Left (PersistenceQueryError "metadata persistence is unavailable after an interrupted commit; restart the API"))
      else persistTaskUnlocked persistence task

persistTaskUnlocked :: Persistence -> Task -> IO (Either PersistenceError ())
persistTaskUnlocked persistence task = do
  result <- trySync $
    withTransactionSafe (persistenceConnection persistence) $ do
      SQLite.execute
        (persistenceConnection persistence)
        "INSERT INTO tasks(task_id, prompt, repository_id, model, resources_json, client_label, created_at, repository_binding_json) \
        \VALUES (?, ?, ?, ?, ?, ?, ?, ?) \
        \ON CONFLICT(task_id) DO UPDATE SET \
        \prompt = excluded.prompt, repository_id = excluded.repository_id, model = excluded.model, \
        \resources_json = excluded.resources_json, client_label = excluded.client_label, \
        \created_at = excluded.created_at, repository_binding_json = excluded.repository_binding_json"
        ( taskIdText (taskId task)
        , taskPrompt (taskSpec task)
        , taskRepository (taskSpec task)
        , taskModel (taskSpec task)
        , encodeMaybeJson (taskResources (taskSpec task))
        , clientLabelText (taskClient task)
        , encodeTime (taskCreatedAt task)
        , encodeMaybeJson (taskRepositoryBinding task)
        )
      SQLite.execute
        (persistenceConnection persistence)
        "DELETE FROM attempts WHERE task_id = ?"
        (SQLite.Only (taskIdText (taskId task)))
      mapM_ (insertAttempt persistence (taskId task)) (zip [0 ..] (NE.toList (taskAttempts task)))
  case result of
    Left exception -> pure (Left (PersistenceQueryError (show exception)))
    Right () -> do
      injected <- readIORef (persistenceAfterCommitFailure persistence)
      if injected
        then pure (Left (PersistenceQueryError "injected uncertain commit"))
        else pure (Right ())

data AttemptWrite = AttemptWrite
  { writeTaskId :: Text
  , writeAttemptId :: Text
  , writeOrdinal :: Int
  , writeState :: Text
  , writeStep :: Maybe Text
  , writePrompt :: Maybe Text
  , writeCreatedAt :: Text
  , writeUpdatedAt :: Text
  , writeStartedAt :: Maybe Text
  , writeFinishedAt :: Maybe Text
  , writeReason :: Maybe Text
  , writeExitCode :: Maybe Int
  , writeChangedFiles :: Text
  }

instance SQLite.ToRow AttemptWrite where
  toRow row =
    [ toField (writeTaskId row)
    , toField (writeAttemptId row)
    , toField (writeOrdinal row)
    , toField (writeState row)
    , toField (writeStep row)
    , toField (writePrompt row)
    , toField (writeCreatedAt row)
    , toField (writeUpdatedAt row)
    , toField (writeStartedAt row)
    , toField (writeFinishedAt row)
    , toField (writeReason row)
    , toField (writeExitCode row)
    , toField (writeChangedFiles row)
    ]

insertAttempt :: Persistence -> TaskId -> (Int, Attempt) -> IO ()
insertAttempt persistence tid (ordinal, attempt) =
  SQLite.execute
    (persistenceConnection persistence)
    "INSERT INTO attempts(\
    \task_id, attempt_id, ordinal, state, step, prompt, created_at, updated_at, started_at, finished_at, \
    \reason, exit_code, changed_files_json) \
    \VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
    ( AttemptWrite
        { writeTaskId = taskIdText tid
        , writeAttemptId = attemptIdText (attemptId attempt)
        , writeOrdinal = ordinal
        , writeState = stateToText (attemptState attempt)
        , writeStep = attemptStep attempt
        , writePrompt = attemptPrompt attempt
        , writeCreatedAt = encodeTime (attemptCreatedAt attempt)
        , writeUpdatedAt = encodeTime (attemptUpdatedAt attempt)
        , writeStartedAt = fmap encodeTime (attemptStartedAt attempt)
        , writeFinishedAt = fmap encodeTime (attemptFinishedAt attempt)
        , writeReason = fmap failureReasonToText (attemptReason attempt)
        , writeExitCode = attemptExitCode attempt
        , writeChangedFiles = encodeJson (attemptChangedFiles attempt)
        }
    )

data MetadataJournalMode = MetadataRecovery | MetadataPendingInsert
  deriving stock (Eq)

withMetadata :: Persistence -> TVar Store -> (Store -> Either StoreError (Store, TaskId)) -> IO (Either StoreError ())
withMetadata persistence storeVar transition =
  fmap (fmap (const ())) (withMetadataMaybe persistence storeVar (\store -> fmap (\(next, tid) -> Just (next, tid, ())) (transition store)))

withMetadataPendingInsert :: Persistence -> TVar Store -> (Store -> Either StoreError (Store, TaskId)) -> IO (Either StoreError ())
withMetadataPendingInsert = withMetadataJournal MetadataPendingInsert

withMetadataMaybe :: Persistence -> TVar Store -> (Store -> Either StoreError (Maybe (Store, TaskId, a))) -> IO (Either StoreError (Maybe a))
withMetadataMaybe = withMetadataJournalMaybe MetadataRecovery

withMetadataJournal :: MetadataJournalMode -> Persistence -> TVar Store -> (Store -> Either StoreError (Store, TaskId)) -> IO (Either StoreError ())
withMetadataJournal mode persistence storeVar transition =
  fmap (fmap (const ())) (withMetadataJournalMaybe mode persistence storeVar (\store -> fmap (\(next, tid) -> Just (next, tid, ())) (transition store)))

withMetadataJournalMaybe :: MetadataJournalMode -> Persistence -> TVar Store -> (Store -> Either StoreError (Maybe (Store, TaskId, a))) -> IO (Either StoreError (Maybe a))
withMetadataJournalMaybe mode persistence storeVar transition =
  withMVar (persistenceLock persistence) $ \_ -> mask $ \restore -> do
    broken <- readTVarIO (persistenceBroken persistence)
    if broken
      then pure (Left (StorePersistenceError "metadata persistence is unavailable after an interrupted commit; restart the API"))
      else do
        current <- readTVarIO storeVar
        case transition current of
          Left err -> pure (Left err)
          Right Nothing -> pure (Right Nothing)
          Right (Just (next, tid, value)) ->
            case getTask tid next of
              Left err -> pure (Left err)
              Right task ->
                case (mode, getTask tid current) of
                  (MetadataRecovery, Left err) -> pure (Left err)
                  _ -> do
                    let kind = case mode of
                          MetadataRecovery -> RecoveryJournal
                          MetadataPendingInsert -> PendingInsertJournal
                    let expectation = case (mode, getTask tid current) of
                          (MetadataRecovery, Right before) ->
                            JournalExpectation
                              (Just (attemptState (currentAttempt before)))
                              (Just (attemptId (currentAttempt before)))
                              (Just (taskCreatedAt before))
                          _ -> emptyJournalExpectation
                    journal <- writeJournalIntent persistence expectation (JournalUpsert kind task)
                    case journal of
                      Left err -> pure (Left (StorePersistenceError (persistenceErrorText err)))
                      Right (intentId, path) -> do
                        let reconcile = do
                              atomically $ writeTVar (persistenceBroken persistence) True
                              loaded <- loadStoreUnlocked persistence
                              case loaded of
                                Left _ -> pure Nothing
                                Right store -> do
                                  atomically $ modifyTVar' storeVar (replaceTaskMap store)
                                  atomically $ writeTVar (persistenceBroken persistence) False
                                  pure (Just (getTask (taskId task) store == Right task))
                            removeOnSuccess =
                              when (mode == MetadataRecovery) (removeJournalIntent persistence intentId path)
                        persisted <- restore
                          (do
                            result <- persistTaskUnlocked persistence task
                            case result of
                              Left err -> pure (Left err)
                              Right () -> do
                                injected <- readIORef (persistenceBeforePublish persistence)
                                when injected (throwIO (userError "injected failure before metadata publication"))
                                pure (Right ())
                          )
                          `onException` void reconcile
                        case persisted of
                          Left err -> do
                            reconciled <- reconcile
                            case reconciled of
                              Just True -> do
                                removeOnSuccess
                                pure (Right (Just value))
                              _ -> pure (Left (StorePersistenceError (persistenceErrorText err)))
                          Right () -> do
                            atomically $ modifyTVar' storeVar (publishTask task)
                            removeOnSuccess
                            pure (Right (Just value))

confirmPendingInsert :: Persistence -> TaskId -> IO ()
confirmPendingInsert persistence tid =
  withMVar (persistenceLock persistence) $ \_ -> do
    loaded <- loadPersistedTaskUnlocked persistence tid
    case loaded of
      Right (Just task)
        | attemptState (currentAttempt task) == Queued -> pure ()
      Right _ -> removeJournalIfKind persistence tid PendingInsertJournal
      Left _ -> pure ()

discardPersistedTask :: Persistence -> TVar Store -> Task -> IO (Either StoreError ())
discardPersistedTask persistence storeVar task =
  deletePersistedTaskWithExpectation
    persistence
    storeVar
    (taskId task)
    (JournalExpectation Nothing Nothing (Just (taskCreatedAt task)))

deletePersistedTask :: Persistence -> TVar Store -> TaskId -> IO (Either StoreError ())
deletePersistedTask persistence storeVar tid = do
  current <- readTVarIO storeVar
  let expectation = case getTask tid current of
        Right task -> JournalExpectation Nothing Nothing (Just (taskCreatedAt task))
        Left _ -> emptyJournalExpectation
  deletePersistedTaskWithExpectation persistence storeVar tid expectation

deletePersistedTaskWithExpectation :: Persistence -> TVar Store -> TaskId -> JournalExpectation -> IO (Either StoreError ())
deletePersistedTaskWithExpectation persistence storeVar tid expectation =
  withMVar (persistenceLock persistence) $ \_ -> do
    loaded <- loadPersistedTaskUnlocked persistence tid
    case loaded of
      Left err -> pure (Left (StorePersistenceError (persistenceErrorText err)))
      Right Nothing -> do
        atomically $ modifyTVar' storeVar (\store -> either (const store) id (deleteTask tid store))
        removeJournalForTask persistence tid
        pure (Right ())
      Right (Just task)
        | not (expectationMatches expectation task) ->
            pure (Left (StorePersistenceError ("delete expectation mismatch for task " <> taskIdText tid)))
        | otherwise -> do
            journal <- writeJournalIntent persistence expectation (JournalDelete tid)
            case journal of
              Left err -> pure (Left (StorePersistenceError (persistenceErrorText err)))
              Right (intentId, path) -> do
                deleted <- deleteTaskRow persistence tid
                case deleted of
                  Left err -> pure (Left (StorePersistenceError (persistenceErrorText err)))
                  Right () -> do
                    atomically $ modifyTVar' storeVar (\store -> either (const store) id (deleteTask tid store))
                    removeJournalIntent persistence intentId path
                    pure (Right ())

reconcileStartup :: Persistence -> TVar Store -> IO (Either (TaskId, StoreError) [TaskId])
reconcileStartup persistence storeVar = do
  now <- getCurrentTime
  tasks <- getTasks <$> readTVarIO storeVar
  let live = [taskId task | task <- tasks, attemptState (currentAttempt task) `elem` [Starting, Running, Cancelling]]
  go now [] live
  where
    go _ reconciled [] = pure (Right (reverse reconciled))
    go now reconciled (tid : rest) = do
      result <- withMetadata persistence storeVar $ \store -> (, tid) <$> applyTaskEvent now tid HostRestart store
      case result of
        Left err -> pure (Left (tid, err))
        Right () -> go now (tid : reconciled) rest

data PendingResumeDisposition
  = PendingResumeFailed
  | PendingResumeSuperseded
  | PendingResumeClaimed
  | PendingResumeStarted
  | PendingResumeUnconfirmed String
  deriving (Eq, Show)

reconcilePendingResumesWith :: Persistence -> TVar Store -> Maybe (TaskId -> AttemptId -> IO (Either String (Maybe ClaimPhase))) -> IO (Either (TaskId, StoreError) [(TaskId, PendingResumeDisposition)])
reconcilePendingResumesWith persistence storeVar fence = do
  now <- getCurrentTime
  tasks <- getTasks <$> readTVarIO storeVar
  let pending =
        [ (taskId task, attemptId (currentAttempt task))
        | task <- tasks
        , let attempt = currentAttempt task
        , attemptState attempt == Queued
        , attemptStep attempt == Just resumeLaunchStep
        ]
  go now [] pending
  where
    go _ reconciled [] = pure (Right (reverse reconciled))
    go now reconciled ((tid, aid) : rest) = do
      case fence of
        Nothing -> go now ((tid, PendingResumeUnconfirmed "helper_unavailable") : reconciled) rest
        Just observe -> do
          fenced <- observe tid aid
          case fenced of
            Right Nothing -> failAttempt
            Right (Just Claimed) -> go now ((tid, PendingResumeClaimed) : reconciled) rest
            Right (Just Started) -> go now ((tid, PendingResumeStarted) : reconciled) rest
            Left code -> go now ((tid, PendingResumeUnconfirmed code) : reconciled) rest
      where
        failAttempt = do
          result <- withMetadataMaybe persistence storeVar $ \store -> do
            task <- getTask tid store
            let current = currentAttempt task
            if attemptId current == aid
              && attemptState current == Queued
              && attemptStep current == Just resumeLaunchStep
              then do
                next <- applyTaskEvent now tid (Fail StartupError) store
                pure (Just (next, tid, PendingResumeFailed))
              else pure Nothing
          case result of
            Left err -> pure (Left (tid, err))
            Right Nothing -> go now ((tid, PendingResumeSuperseded) : reconciled) rest
            Right (Just disposition) -> go now ((tid, disposition) : reconciled) rest

queuedStartupAttempts :: Store -> [(TaskId, AttemptId, TaskState)]
queuedStartupAttempts store =
  [ (taskId task, attemptId attempt, attemptState attempt)
  | task <- getTasks store
  , let attempt = currentAttempt task
  , attemptState attempt == Queued
  ]

withTransactionSafe :: SQLite.Connection -> IO a -> IO a
withTransactionSafe connection action =
  mask $ \restore -> do
    SQLite.execute_ connection "BEGIN IMMEDIATE"
    result <- restore action `onException` rollback
    committed <- try (SQLite.execute_ connection "COMMIT") :: IO (Either SomeException ())
    case committed of
      Right () -> pure result
      Left exception -> do
        rollback
        throwIO exception
  where
    rollback =
      void (try (SQLite.execute_ connection "ROLLBACK") :: IO (Either SomeException ()))

trySync :: IO a -> IO (Either SomeException a)
trySync action = do
  result <- try action
  case result of
    Left exception
      | Just async <- fromException exception -> throwIO (async :: SomeAsyncException)
    _ -> pure result

encodeTime :: UTCTime -> Text
encodeTime = T.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S%QZ"

decodeTime :: String -> Text -> Either PersistenceError UTCTime
decodeTime fieldName value =
  case parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M:%S%QZ" (T.unpack value) of
    Just timestamp -> Right timestamp
    Nothing -> Left (PersistenceDecodeError ("invalid timestamp in " <> fieldName <> ": " <> T.unpack value))

encodeMaybeJson :: Aeson.ToJSON a => Maybe a -> Maybe Text
encodeMaybeJson = fmap encodeJson

encodeJson :: Aeson.ToJSON a => a -> Text
encodeJson = TE.decodeUtf8 . BL.toStrict . Aeson.encode

decodeJson :: Aeson.FromJSON a => String -> Text -> Either PersistenceError a
decodeJson fieldName value =
  case Aeson.eitherDecodeStrict' (TE.encodeUtf8 value) of
    Left message -> Left (PersistenceDecodeError ("invalid JSON in " <> fieldName <> ": " <> message))
    Right parsed -> Right parsed
