{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.GitHub.BrokerStore.Schema
  ( ensureBrokerSchema
  ) where

import Control.Monad (when)
import Data.Text (Text)
import HomeAgents.Persistence.Schema (withTransactionSafe)
import qualified Database.SQLite.Simple as SQLite

ensureBrokerSchema :: SQLite.Connection -> IO ()
ensureBrokerSchema connection =
  withTransactionSafe connection $ do
    SQLite.execute_
      connection
      "CREATE TABLE IF NOT EXISTS broker_meta (key TEXT PRIMARY KEY, value TEXT NOT NULL)"
    SQLite.execute_
      connection
      "CREATE TABLE IF NOT EXISTS repository_bindings (\
      \ task_id TEXT PRIMARY KEY,\
      \ repository_url TEXT NOT NULL,\
      \ repository_id INTEGER NOT NULL,\
      \ owner_id INTEGER NOT NULL,\
      \ owner_login TEXT NOT NULL,\
      \ repository_name TEXT NOT NULL,\
      \ installation_id INTEGER,\
      \ capability TEXT NOT NULL CHECK(capability IN ('editable','read_only')),\
      \ default_branch TEXT NOT NULL,\
      \ pull_request_json TEXT,\
      \ created_at TEXT NOT NULL,\
      \ updated_at TEXT NOT NULL\
      \)"
    SQLite.execute_
      connection
      "CREATE TABLE IF NOT EXISTS publications (\
      \ operation_id TEXT PRIMARY KEY,\
      \ task_id TEXT NOT NULL,\
      \ attempt_id TEXT NOT NULL,\
      \ repository_id INTEGER NOT NULL,\
      \ installation_id INTEGER NOT NULL,\
      \ branch TEXT NOT NULL,\
      \ base_ref TEXT NOT NULL,\
      \ base_sha TEXT,\
      \ parent_sha TEXT,\
      \ merge_base_sha TEXT,\
      \ expected_old_sha TEXT,\
      \ snapshot_digest TEXT,\
      \ payload_digest TEXT,\
      \ revision INTEGER NOT NULL CHECK(revision > 0),\
      \ state TEXT NOT NULL,\
      \ pr_id INTEGER,\
      \ pr_number INTEGER,\
      \ commit_sha TEXT,\
      \ tree_sha TEXT,\
      \ operator_uid INTEGER,\
      \ requested_at TEXT NOT NULL,\
      \ snapshot_at TEXT,\
      \ approved_at TEXT,\
      \ rejected_at TEXT,\
      \ consumed_at TEXT,\
      \ expires_at TEXT,\
      \ error_code TEXT,\
      \ preparation_generation INTEGER NOT NULL CHECK(preparation_generation > 0),\
      \ inclusion_manifest_json TEXT NOT NULL,\
      \ UNIQUE(task_id, revision)\
      \)"
    SQLite.execute_
      connection
      "CREATE INDEX IF NOT EXISTS publications_task_idx ON publications(task_id, revision)"
    SQLite.execute_
      connection
      "CREATE INDEX IF NOT EXISTS publications_state_idx ON publications(state)"
    SQLite.execute_
      connection
      "INSERT OR IGNORE INTO broker_meta(key, value) VALUES ('schema_version', '1')"
    versions <- SQLite.query_ connection "SELECT value FROM broker_meta WHERE key = 'schema_version'" :: IO [SQLite.Only Text]
    case versions of
      [SQLite.Only "1"] -> do
        columns <- SQLite.query_ connection "SELECT name FROM pragma_table_info('publications')" :: IO [SQLite.Only Text]
        let hasColumn name = not (null [() | SQLite.Only value <- columns, value == name])
        when (not (hasColumn "pr_id")) (SQLite.execute_ connection "ALTER TABLE publications ADD COLUMN pr_id INTEGER")
        when (not (hasColumn "pr_number")) (SQLite.execute_ connection "ALTER TABLE publications ADD COLUMN pr_number INTEGER")
        SQLite.execute_ connection "UPDATE broker_meta SET value = '2' WHERE key = 'schema_version'"
        migrateToThree connection
        migrateToFour connection
        migrateToFive connection
        migrateToSix connection
        migrateToSeven connection
        migrateToEight connection
        migrateToNine connection
        migrateToTen connection
        migrateToEleven connection
      [SQLite.Only "2"] -> migrateToThree connection >> migrateToFour connection >> migrateToFive connection >> migrateToSix connection >> migrateToSeven connection >> migrateToEight connection >> migrateToNine connection >> migrateToTen connection >> migrateToEleven connection
      [SQLite.Only "3"] -> migrateToFour connection >> migrateToFive connection >> migrateToSix connection >> migrateToSeven connection >> migrateToEight connection >> migrateToNine connection >> migrateToTen connection >> migrateToEleven connection
      [SQLite.Only "4"] -> migrateToFive connection >> migrateToSix connection >> migrateToSeven connection >> migrateToEight connection >> migrateToNine connection >> migrateToTen connection >> migrateToEleven connection
      [SQLite.Only "5"] -> migrateToSix connection >> migrateToSeven connection >> migrateToEight connection >> migrateToNine connection >> migrateToTen connection >> migrateToEleven connection
      [SQLite.Only "6"] -> migrateToSeven connection >> migrateToEight connection >> migrateToNine connection >> migrateToTen connection >> migrateToEleven connection
      [SQLite.Only "7"] -> migrateToEight connection >> migrateToNine connection >> migrateToTen connection >> migrateToEleven connection
      [SQLite.Only "8"] -> migrateToNine connection >> migrateToTen connection >> migrateToEleven connection
      [SQLite.Only "9"] -> migrateToTen connection >> migrateToEleven connection
      [SQLite.Only "10"] -> migrateToEleven connection
      [SQLite.Only "11"] -> pure ()
      _ -> fail "unsupported broker database schema version"

migrateToThree :: SQLite.Connection -> IO ()
migrateToThree connection = do
  columns <- SQLite.query_ connection "SELECT name FROM pragma_table_info('publications')" :: IO [SQLite.Only Text]
  let hasColumn name = not (null [() | SQLite.Only value <- columns, value == name])
  when (not (hasColumn "commit_sha")) (SQLite.execute_ connection "ALTER TABLE publications ADD COLUMN commit_sha TEXT")
  when (not (hasColumn "tree_sha")) (SQLite.execute_ connection "ALTER TABLE publications ADD COLUMN tree_sha TEXT")
  SQLite.execute_ connection "UPDATE broker_meta SET value = '3' WHERE key = 'schema_version'"

migrateToFour :: SQLite.Connection -> IO ()
migrateToFour connection = do
  columns <- SQLite.query_ connection "SELECT name FROM pragma_table_info('publications')" :: IO [SQLite.Only Text]
  let hasColumn name = not (null [() | SQLite.Only value <- columns, value == name])
  when (not (hasColumn "preparation_generation")) (SQLite.execute_ connection "ALTER TABLE publications ADD COLUMN preparation_generation INTEGER NOT NULL DEFAULT 1")
  when (not (hasColumn "inclusion_manifest_json")) (SQLite.execute_ connection "ALTER TABLE publications ADD COLUMN inclusion_manifest_json TEXT NOT NULL DEFAULT '[]'")
  SQLite.execute_ connection "UPDATE broker_meta SET value = '4' WHERE key = 'schema_version'"
  SQLite.execute_
    connection
    "CREATE UNIQUE INDEX IF NOT EXISTS publications_active_task_idx ON publications(task_id) WHERE state IN ('snapshot_pending','commit_pending','snapshot_ready','approved','consumed','pushed_pending_approval','post_write_verification_pending')"

migrateToFive :: SQLite.Connection -> IO ()
migrateToFive connection = do
  columns <- SQLite.query_ connection "SELECT name FROM pragma_table_info('repository_bindings')" :: IO [SQLite.Only Text]
  let hasColumn name = not (null [() | SQLite.Only value <- columns, value == name])
  when (not (hasColumn "pull_request_json")) (SQLite.execute_ connection "ALTER TABLE repository_bindings ADD COLUMN pull_request_json TEXT")
  SQLite.execute_ connection "UPDATE broker_meta SET value = '5' WHERE key = 'schema_version'"

migrateToSix :: SQLite.Connection -> IO ()
migrateToSix connection = do
  SQLite.execute_
    connection
    "CREATE TABLE IF NOT EXISTS merge_operations (\
    \ operation_id TEXT PRIMARY KEY,\
    \ task_id TEXT NOT NULL,\
    \ attempt_id TEXT NOT NULL,\
    \ revision INTEGER NOT NULL CHECK(revision > 0),\
    \ repository_id INTEGER NOT NULL,\
    \ pull_request_number INTEGER NOT NULL,\
    \ pull_request_id INTEGER NOT NULL,\
    \ head_repository_id INTEGER NOT NULL,\
    \ head_sha TEXT NOT NULL,\
    \ base_ref TEXT NOT NULL,\
    \ base_sha TEXT NOT NULL,\
    \ merge_method TEXT NOT NULL,\
    \ policy_digest TEXT NOT NULL,\
    \ payload_digest TEXT NOT NULL,\
    \ state TEXT NOT NULL,\
    \ merge_commit_sha TEXT,\
    \ operator_uid INTEGER,\
    \ requested_at TEXT NOT NULL,\
    \ approved_at TEXT,\
    \ rejected_at TEXT,\
    \ consumed_at TEXT,\
    \ expires_at TEXT,\
    \ error_code TEXT,\
    \ UNIQUE(task_id, revision)\
    \)"
  SQLite.execute_ connection "CREATE INDEX IF NOT EXISTS merge_operations_task_idx ON merge_operations(task_id, revision)"
  SQLite.execute_ connection "CREATE INDEX IF NOT EXISTS merge_operations_state_idx ON merge_operations(state)"
  SQLite.execute_ connection "CREATE UNIQUE INDEX IF NOT EXISTS merge_operations_active_task_idx ON merge_operations(task_id) WHERE state IN ('awaiting_approval','approved','executing','outcome_unknown')"
  SQLite.execute_ connection "UPDATE broker_meta SET value = '6' WHERE key = 'schema_version'"

migrateToSeven :: SQLite.Connection -> IO ()
migrateToSeven connection = do
  SQLite.execute_
    connection
    "CREATE TABLE IF NOT EXISTS pull_request_updates (\
    \ operation_id TEXT PRIMARY KEY,\
    \ task_id TEXT NOT NULL,\
    \ attempt_id TEXT NOT NULL,\
    \ revision INTEGER NOT NULL CHECK(revision > 0),\
    \ repository_id INTEGER NOT NULL,\
    \ installation_id INTEGER NOT NULL,\
    \ pull_request_number INTEGER NOT NULL,\
    \ pull_request_id INTEGER NOT NULL,\
    \ head_repository_id INTEGER NOT NULL,\
    \ head_ref TEXT NOT NULL,\
    \ expected_head_sha TEXT NOT NULL,\
    \ base_ref TEXT NOT NULL,\
    \ base_sha TEXT NOT NULL,\
    \ snapshot_digest TEXT NOT NULL,\
    \ tree_sha TEXT NOT NULL,\
    \ commit_message TEXT NOT NULL,\
    \ payload_digest TEXT NOT NULL,\
    \ policy_digest TEXT NOT NULL,\
    \ state TEXT NOT NULL,\
    \ new_commit_sha TEXT,\
    \ operator_uid INTEGER,\
    \ requested_at TEXT NOT NULL,\
    \ approved_at TEXT,\
    \ rejected_at TEXT,\
    \ consumed_at TEXT,\
    \ expires_at TEXT,\
    \ error_code TEXT,\
    \ UNIQUE(task_id, revision)\
    \)"
  SQLite.execute_ connection "CREATE INDEX IF NOT EXISTS pull_request_updates_task_idx ON pull_request_updates(task_id, revision)"
  SQLite.execute_ connection "CREATE INDEX IF NOT EXISTS pull_request_updates_state_idx ON pull_request_updates(state)"
  SQLite.execute_ connection "CREATE UNIQUE INDEX IF NOT EXISTS pull_request_updates_active_task_idx ON pull_request_updates(task_id) WHERE state IN ('awaiting_approval','approved','executing','outcome_unknown')"
  SQLite.execute_ connection "UPDATE broker_meta SET value = '7' WHERE key = 'schema_version'"

migrateToEight :: SQLite.Connection -> IO ()
migrateToEight connection = do
  SQLite.execute_ connection "DROP INDEX IF EXISTS pull_request_updates_active_task_idx"
  SQLite.execute_ connection "CREATE UNIQUE INDEX IF NOT EXISTS pull_request_updates_active_task_idx ON pull_request_updates(task_id) WHERE state IN ('preparing','awaiting_approval','approved','executing','outcome_unknown')"
  SQLite.execute_ connection "UPDATE broker_meta SET value = '8' WHERE key = 'schema_version'"

migrateToNine :: SQLite.Connection -> IO ()
migrateToNine connection = do
  columns <- SQLite.query_ connection "SELECT name FROM pragma_table_info('pull_request_updates')" :: IO [SQLite.Only Text]
  let hasColumn name = not (null [() | SQLite.Only value <- columns, value == name])
  when (not (hasColumn "delta_digest")) (SQLite.execute_ connection "ALTER TABLE pull_request_updates ADD COLUMN delta_digest TEXT NOT NULL DEFAULT ''")
  SQLite.execute_ connection "UPDATE pull_request_updates SET state = 'preparation_failed', error_code = 'legacy_delta_unavailable' WHERE delta_digest = '' AND state IN ('awaiting_approval','approved')"
  SQLite.execute_ connection "UPDATE broker_meta SET value = '9' WHERE key = 'schema_version'"

migrateToTen :: SQLite.Connection -> IO ()
migrateToTen connection = do
  SQLite.execute_ connection "CREATE TABLE IF NOT EXISTS publication_intents (task_id TEXT PRIMARY KEY, mode TEXT NOT NULL, updated_at TEXT NOT NULL)"
  SQLite.execute_ connection "CREATE TABLE IF NOT EXISTS automatic_publications (operation_id TEXT PRIMARY KEY, task_id TEXT NOT NULL UNIQUE, created_at TEXT NOT NULL)"
  SQLite.execute_ connection "UPDATE broker_meta SET value = '10' WHERE key = 'schema_version'"

migrateToEleven :: SQLite.Connection -> IO ()
migrateToEleven connection = do
  SQLite.execute_
    connection
    "CREATE TABLE IF NOT EXISTS publication_intents_v11 (\
    \ task_id TEXT PRIMARY KEY,\
    \ mode TEXT NOT NULL,\
    \ repository_id INTEGER NOT NULL,\
    \ installation_id INTEGER NOT NULL,\
    \ expires_at TEXT NOT NULL,\
    \ updated_at TEXT NOT NULL\
    \)"
  SQLite.execute_ connection "DROP TABLE IF EXISTS publication_intents"
  SQLite.execute_ connection "ALTER TABLE publication_intents_v11 RENAME TO publication_intents"
  SQLite.execute_
    connection
    "CREATE TABLE IF NOT EXISTS automatic_publications_v11 (\
    \ operation_id TEXT PRIMARY KEY,\
    \ task_id TEXT NOT NULL,\
    \ created_at TEXT NOT NULL\
    \)"
  SQLite.execute_ connection "INSERT OR IGNORE INTO automatic_publications_v11(operation_id, task_id, created_at) SELECT operation_id, task_id, created_at FROM automatic_publications"
  SQLite.execute_ connection "DROP TABLE automatic_publications"
  SQLite.execute_ connection "ALTER TABLE automatic_publications_v11 RENAME TO automatic_publications"
  SQLite.execute_ connection "CREATE INDEX IF NOT EXISTS automatic_publications_task_idx ON automatic_publications(task_id, created_at)"
  SQLite.execute_ connection "CREATE INDEX IF NOT EXISTS publication_intents_repository_idx ON publication_intents(task_id, repository_id, installation_id)"
  SQLite.execute_ connection "UPDATE pull_request_updates SET state = 'preparation_failed', error_code = 'legacy_digest_unavailable' WHERE state IN ('awaiting_approval','approved')"
  SQLite.execute_ connection "UPDATE publications SET state = 'failed', error_code = 'legacy_approval_digest' WHERE state = 'approved'"
  SQLite.execute_ connection "UPDATE broker_meta SET value = '11' WHERE key = 'schema_version'"

