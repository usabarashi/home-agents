{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Concurrent.STM (newTVarIO)
import Control.Exception (bracket)
import Control.Monad (unless)
import Data.Text (Text)
import qualified Data.Text as T
import HomeAgents.Persistence (acquirePersistenceLock, closePersistence, loadPersistedStore, openPersistence, persistenceErrorText, recoverJournal)
import HomeAgents.Reconcile (applyReconcile, reconcilePreflight)
import HomeAgents.Store (storeErrorText)
import HomeAgents.Types (AttemptId, TaskId, attemptIdText, mkAttemptId, mkTaskId, taskIdText)
import System.Directory (doesFileExist)
import System.Environment (getArgs, lookupEnv)
import System.Exit (exitSuccess, exitWith, ExitCode (ExitFailure))
import System.IO (hPutStrLn, stderr)

data Options = Options
  { optionsDatabase :: FilePath
  , optionsLogRoot :: FilePath
  , optionsTask :: TaskId
  , optionsAttempt :: AttemptId
  , optionsReason :: Maybe Text
  , optionsApply :: Bool
  }

main :: IO ()
main = do
  args <- getArgs
  database <- lookupEnv "HOME_AGENTS_DATABASE"
  logRoot <- lookupEnv "HOME_AGENTS_LOG_ROOT"
  case parseOptions database logRoot args of
    Left message -> usageError message
    Right options -> runReconcile options

parseOptions :: Maybe FilePath -> Maybe FilePath -> [String] -> Either String Options
parseOptions database logRoot = go Nothing Nothing Nothing Nothing Nothing Nothing False
  where
    go db root task attempt reason confirm apply [] =
      case (orElse db database, orElse root logRoot, task, attempt) of
        (Nothing, _, _, _) -> Left reconcileUsage
        (_, Nothing, _, _) -> Left reconcileUsage
        (_, _, Nothing, _) -> Left "--task is required"
        (_, _, _, Nothing) -> Left "--attempt is required"
        (Just databasePath, Just logRootPath, Just taskId, Just attemptId)
          | null databasePath -> Left "--database must not be empty"
          | null logRootPath -> Left "--log-root must not be empty"
          | not apply -> Right (Options databasePath logRootPath taskId attemptId reason apply)
          | otherwise -> case reason of
              Nothing -> Left "--reason is required with --apply"
              Just value
                | T.null (T.strip value) -> Left "--reason must not be empty"
                | otherwise -> case confirm of
                    Just confirmed | confirmed == T.unpack (taskIdText taskId) -> Right (Options databasePath logRootPath taskId attemptId reason apply)
                    _ -> Left "--confirm must equal --task with --apply"
    go db root task attempt reason confirm apply ("--database" : value : rest) = case db of
      Just _ -> Left "--database specified more than once"
      Nothing -> go (Just value) root task attempt reason confirm apply rest
    go db root task attempt reason confirm apply ("--log-root" : value : rest) = case root of
      Just _ -> Left "--log-root specified more than once"
      Nothing -> go db (Just value) task attempt reason confirm apply rest
    go db root task attempt reason confirm apply ("--task" : value : rest) = case task of
      Just _ -> Left "--task specified more than once"
      Nothing -> case mkTaskId (T.pack value) of
        Left err -> Left (show err)
        Right taskId -> go db root (Just taskId) attempt reason confirm apply rest
    go db root task attempt reason confirm apply ("--attempt" : value : rest) = case attempt of
      Just _ -> Left "--attempt specified more than once"
      Nothing -> case mkAttemptId (T.pack value) of
        Left err -> Left (show err)
        Right attemptId -> go db root task (Just attemptId) reason confirm apply rest
    go db root task attempt reason confirm apply ("--reason" : value : rest) = case reason of
      Just _ -> Left "--reason specified more than once"
      Nothing -> go db root task attempt (Just (T.pack value)) confirm apply rest
    go db root task attempt reason confirm apply ("--confirm" : value : rest) = case confirm of
      Just _ -> Left "--confirm specified more than once"
      Nothing -> go db root task attempt reason (Just value) apply rest
    go db root task attempt reason confirm _ ("--apply" : rest) = go db root task attempt reason confirm True rest
    go _ _ _ _ _ _ _ (value : _) = Left ("unknown option: " <> value)

orElse :: Maybe a -> Maybe a -> Maybe a
orElse (Just value) _ = Just value
orElse Nothing fallback = fallback

runReconcile :: Options -> IO ()
runReconcile options = do
  exists <- doesFileExist (optionsDatabase options)
  unless exists $ failWith ("database not found: " <> optionsDatabase options)
  opened <- openPersistence (optionsDatabase options)
  case opened of
    Left err -> failWith (T.unpack (persistenceErrorText err))
    Right persistence -> bracket (pure persistence) closePersistence $ \handle -> do
      locked <- acquirePersistenceLock handle
      case locked of
        Left err -> failWith (T.unpack (persistenceErrorText err))
        Right () -> do
          recovered <- recoverJournal handle
          case recovered of
            Left err -> failWith (T.unpack (persistenceErrorText err))
            Right () ->
              loadAndRun handle
  where
    loadAndRun handle = do
      loaded <- loadPersistedStore handle
      case loaded of
        Left err -> failWith (T.unpack (persistenceErrorText err))
        Right store -> do
          storeVar <- newTVarIO store
          case reconcilePreflight (optionsTask options) (optionsAttempt options) store of
            Left err -> failWith (T.unpack (storeErrorText err))
            Right ()
              | not (optionsApply options) -> do
                  putStrLn
                    ( "reconcile preflight: state=ready task="
                        <> T.unpack (taskIdText (optionsTask options))
                        <> " attempt="
                        <> T.unpack (attemptIdText (optionsAttempt options))
                        <> " action=fail"
                    )
                  exitSuccess
              | otherwise -> do
                  applied <-
                    applyReconcile
                      handle
                      storeVar
                      (optionsLogRoot options)
                      (optionsTask options)
                      (optionsAttempt options)
                      (maybe "" id (optionsReason options))
                  case applied of
                    Left message -> failWith ("reconciliation failed: " <> message)
                    Right () -> do
                      putStrLn
                        ( "reconcile applied: task="
                            <> T.unpack (taskIdText (optionsTask options))
                            <> " attempt="
                            <> T.unpack (attemptIdText (optionsAttempt options))
                            <> " state=failed"
                        )
                      exitSuccess

reconcileUsage :: String
reconcileUsage = "usage: home-agents-reconcile --database PATH --log-root PATH --task ID --attempt ID [--reason TEXT] [--apply --confirm ID]"

failWith :: String -> IO a
failWith message = do
  hPutStrLn stderr message
  exitWith (ExitFailure 1)

usageError :: String -> IO a
usageError message = do
  hPutStrLn stderr message
  exitWith (ExitFailure 2)
