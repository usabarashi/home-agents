{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module HomeAgents.GitHub.BrokerStore.Core
  ( BrokerStore (..)
  , openBrokerStore
  , closeBrokerStore
  , withStore
  , withReadStore
  , withLockedStore
  ) where

import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Exception (AsyncException, SomeAsyncException, SomeException, fromException, throwIO, try)
import HomeAgents.GitHub.BrokerStore.Schema (ensureBrokerSchema)
import HomeAgents.GitHub.BrokerStore.Types
import HomeAgents.Persistence.Schema (withReadTransactionSafe, withTransactionSafe)
import qualified Database.SQLite.Simple as SQLite
import System.Directory (createDirectoryIfMissing)

data BrokerStore = BrokerStore
  { brokerStoreConnection :: SQLite.Connection
  , brokerStoreLock :: MVar ()
  }

openBrokerStore :: FilePath -> IO (Either BrokerStoreError BrokerStore)
openBrokerStore path = do
  result <- try $ do
    createDirectoryIfMissing True (parentDirectory path)
    connection <- SQLite.open path
    SQLite.execute_ connection "PRAGMA foreign_keys = ON"
    ensureBrokerSchema connection
    lock <- newMVar ()
    pure (BrokerStore connection lock)
  pure $ case result of
    Left exception -> Left (BrokerStoreOpenError (show (exception :: SomeException)))
    Right store -> Right store

closeBrokerStore :: BrokerStore -> IO ()
closeBrokerStore = SQLite.close . brokerStoreConnection

parentDirectory :: FilePath -> FilePath
parentDirectory path =
  case break (== '/') (reverse path) of
    (_, []) -> "."
    (_, _ : rest) -> reverse rest

withStore :: forall a. BrokerStore -> IO (Either BrokerStoreError a) -> IO (Either BrokerStoreError a)
withStore store action =
  withLockedStore withTransactionSafe store action

withReadStore :: forall a. BrokerStore -> IO (Either BrokerStoreError a) -> IO (Either BrokerStoreError a)
withReadStore store action =
  withLockedStore withReadTransactionSafe store action

withLockedStore :: forall a. (SQLite.Connection -> IO (Either BrokerStoreError a) -> IO (Either BrokerStoreError a)) -> BrokerStore -> IO (Either BrokerStoreError a) -> IO (Either BrokerStoreError a)
withLockedStore transaction store action =
  withMVar (brokerStoreLock store) $ \_ -> do
    result <- try (transaction (brokerStoreConnection store) action) :: IO (Either SomeException (Either BrokerStoreError a))
    case result of
      Left exception
        | isAsyncException exception -> throwIO exception
        | otherwise -> pure (Left (BrokerStoreQueryError (show exception)))
      Right value -> pure value
  where
    isAsyncException exception =
      case (fromException exception :: Maybe SomeAsyncException, fromException exception :: Maybe AsyncException) of
        (Just _, _) -> True
        (_, Just _) -> True
        _ -> False

