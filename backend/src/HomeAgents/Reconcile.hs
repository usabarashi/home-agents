{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.Reconcile
  ( applyReconcile
  , reconcilePreflight
  ) where

import Control.Concurrent.STM (TVar)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (getCurrentTime)
import HomeAgents.Persistence (Persistence, withMetadata)
import HomeAgents.StateMachine (TaskEvent (Fail))
import HomeAgents.Store
import HomeAgents.Store.Log (appendLogMessageToFile, loadTaskLogsInto, newLogWriter, taskLogPath)
import HomeAgents.Types

reconcilePreflight :: TaskId -> AttemptId -> Store -> Either StoreError ()
reconcilePreflight tid aid store = do
  task <- getTask tid store
  let current = currentAttempt task
  if attemptId current /= aid
    then Left (StoreAttemptNotCurrent tid aid)
    else if attemptState current /= Queued || attemptStep current /= Just resumeLaunchStep
      then Left (StoreReconcileNotPending tid aid)
      else Right ()

applyReconcile :: Persistence -> TVar Store -> FilePath -> TaskId -> AttemptId -> Text -> IO (Either String ())
applyReconcile persistence storeVar logRoot tid aid reason = do
  now <- getCurrentTime
  writer <- newLogWriter
  loadedLogs <- loadTaskLogsInto writer logRoot tid storeVar
  case loadedLogs of
    Left err -> pure (Left (T.unpack (storeErrorText err)))
    Right () -> do
      applied <- withMetadata persistence storeVar $ \store -> do
        reconcilePreflight tid aid store
        updated <- applyTaskEventForAttempt now tid aid (Fail StartupError) store
        pure (updated, tid)
      case applied of
        Left err -> pure (Left (T.unpack (storeErrorText err)))
        Right () -> do
          logged <-
            appendLogMessageToFile
              writer
              (taskLogPath logRoot tid)
              tid
              now
              RunnerStream
              InfoLevel
              ("manual reconciliation: " <> reason)
              storeVar
          pure $ either (\err -> Left ("task transitioned to failed but log write failed: " <> T.unpack (storeErrorText err))) (const (Right ())) logged
