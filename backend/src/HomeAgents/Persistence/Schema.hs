{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.Persistence.Schema
  ( ensureSchema
  , withTransactionSafe
  , withReadTransactionSafe
  , trySync
  ) where

import Control.Exception (SomeAsyncException, SomeException, fromException, mask, onException, throwIO, try)
import Control.Monad (unless, void)
import Data.Text (Text)
import qualified Database.SQLite.Simple as SQLite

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
      \ repository_binding_json TEXT,\
      \ attachments_json TEXT NOT NULL DEFAULT '[]'\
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
      \ attachments_json TEXT NOT NULL DEFAULT '[]',\
      \ UNIQUE(task_id, ordinal)\
      \)"
    SQLite.execute_
      connection
      "CREATE INDEX IF NOT EXISTS attempts_task_idx ON attempts(task_id, ordinal)"
    SQLite.execute_
      connection
      "INSERT OR IGNORE INTO schema_meta(key, value) VALUES ('schema_version', '4')"
    versions <- SQLite.query_ connection "SELECT value FROM schema_meta WHERE key = 'schema_version'"
    case versions of
      [SQLite.Only version] | version == ("1" :: Text) -> do
        SQLite.execute_ connection "ALTER TABLE attempts ADD COLUMN prompt TEXT"
        SQLite.execute_ connection "UPDATE schema_meta SET value = '2' WHERE key = 'schema_version'"
        migrateToThree connection
      [SQLite.Only version] | version == ("2" :: Text) -> migrateToThree connection
      [SQLite.Only version] | version == ("3" :: Text) -> migrateToFour connection
      [SQLite.Only version] | version == ("4" :: Text) -> pure ()
      _ -> fail "unsupported database schema version"

migrateToFour :: SQLite.Connection -> IO ()
migrateToFour connection = do
  taskColumns <- SQLite.query_ connection "SELECT name FROM pragma_table_info('tasks')" :: IO [SQLite.Only Text]
  let hasTaskAttachments = not (null [() | SQLite.Only name <- taskColumns, name == "attachments_json"])
  unless hasTaskAttachments $
    SQLite.execute_ connection "ALTER TABLE tasks ADD COLUMN attachments_json TEXT NOT NULL DEFAULT '[]'"
  attemptColumns <- SQLite.query_ connection "SELECT name FROM pragma_table_info('attempts')" :: IO [SQLite.Only Text]
  let hasAttemptAttachments = not (null [() | SQLite.Only name <- attemptColumns, name == "attachments_json"])
  unless hasAttemptAttachments $
    SQLite.execute_ connection "ALTER TABLE attempts ADD COLUMN attachments_json TEXT NOT NULL DEFAULT '[]'"
  SQLite.execute_ connection "UPDATE schema_meta SET value = '4' WHERE key = 'schema_version'"

migrateToThree :: SQLite.Connection -> IO ()
migrateToThree connection = do
  columns <- SQLite.query_ connection "SELECT name FROM pragma_table_info('tasks')" :: IO [SQLite.Only Text]
  let hasColumn = not (null [() | SQLite.Only name <- columns, name == "repository_binding_json"])
  unless hasColumn $
    SQLite.execute_ connection "ALTER TABLE tasks ADD COLUMN repository_binding_json TEXT"
  SQLite.execute_ connection "UPDATE schema_meta SET value = '3' WHERE key = 'schema_version'"
  migrateToFour connection

withTransactionSafe :: SQLite.Connection -> IO a -> IO a
withTransactionSafe = withTransactionMode "BEGIN IMMEDIATE"

withReadTransactionSafe :: SQLite.Connection -> IO a -> IO a
withReadTransactionSafe = withTransactionMode "BEGIN DEFERRED"

withTransactionMode :: SQLite.Query -> SQLite.Connection -> IO a -> IO a
withTransactionMode beginStatement connection action =
  mask $ \restore -> do
    SQLite.execute_ connection beginStatement
    result <- restore action `onException` rollback
    SQLite.execute_ connection "COMMIT" `onException` rollback
    pure result
  where
    rollback =
      void (trySync (SQLite.execute_ connection "ROLLBACK"))

trySync :: IO a -> IO (Either SomeException a)
trySync action = do
  result <- try action
  case result of
    Left exception
      | Just async <- fromException exception -> throwIO (async :: SomeAsyncException)
    _ -> pure result
