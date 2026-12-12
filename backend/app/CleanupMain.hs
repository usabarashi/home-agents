{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Monad (forM_)
import qualified Data.Text as T
import Data.Time.Clock (getCurrentTime)
import System.FilePath (isAbsolute)
import InnerLoop.Cleanup
import System.Environment (getArgs, lookupEnv)
import System.Exit (ExitCode (ExitFailure), exitSuccess, exitWith)
import System.IO (hPutStrLn, stderr)
import Text.Read (readMaybe)

data Options = Options
  { optionsWorkspaceRoot :: FilePath
  , optionsTtlDays :: Int
  }

main :: IO ()
main = do
  args <- getArgs
  envRoot <- lookupEnv "INNER_LOOP_HELPER_WORKSPACE_ROOT"
  case parseOptions envRoot args of
    Left message -> do
      hPutStrLn stderr message
      exitWith (ExitFailure 2)
    Right options -> do
      now <- getCurrentTime
      result <- scanCleanupAt (optionsWorkspaceRoot options) (optionsTtlDays options) now
      case result of
        Left message -> do
          hPutStrLn stderr ("cleanup scan failed: " <> message)
          exitWith (ExitFailure 1)
        Right report -> do
          renderReport report
          if cleanupHadErrors report then exitWith (ExitFailure 1) else exitSuccess

parseOptions :: Maybe FilePath -> [String] -> Either String Options
parseOptions envRoot = go envRoot 30
  where
    go root ttl [] =
      case root of
        Nothing -> Left "usage: inner-loop-cleanup --workspace-root PATH [--ttl-days DAYS]"
        Just value
          | isAbsolute value -> Right (Options value ttl)
          | otherwise -> Left "--workspace-root must be an absolute path"
    go _ _ ("--apply" : _) = Left "--apply is not supported; this command is dry-run only"
    go _root ttl ("--workspace-root" : value : rest) = go (Just value) ttl rest
    go root _ ("--ttl-days" : value : rest) =
      case readMaybe value :: Maybe Integer of
        Just days | days >= 1 && days <= 36500 -> go root (fromInteger days) rest
        _ -> Left "--ttl-days must be between 1 and 36500"
    go _ _ (value : _) = Left ("unknown option: " <> value)

renderReport :: CleanupReport -> IO ()
renderReport report = do
  putStrLn ("cleanup dry run: mode=dry-run deletion_authorized=false root=" <> cleanupRoot report)
  putStrLn ("ttl_days=" <> show (cleanupTtlDays report) <> " cutoff=" <> show (cleanupCutoff report) <> " age_source=resume_state_mtime")
  forM_ (cleanupItems report) $ \item ->
    case cleanupStatus item of
      CleanupCandidate ->
        putStrLn ("CANDIDATE task=" <> taskText item <> " generation=" <> generationText item <> " state_mtime=" <> modifiedText item)
      CleanupExcluded reason ->
        putStrLn ("SKIP task=" <> taskText item <> " reason=" <> T.unpack reason)
  putStrLn ("summary: candidates=" <> show (length [() | item <- cleanupItems report, cleanupStatus item == CleanupCandidate]) <> " skipped=" <> show (length [() | item <- cleanupItems report, isExcluded item]) <> " errors=" <> yesNo (cleanupHadErrors report))
  where
    taskText = T.unpack . cleanupTaskId
    generationText = maybe "-" show . cleanupGeneration
    modifiedText = maybe "-" show . cleanupStateModified
    isExcluded item = case cleanupStatus item of
      CleanupExcluded _ -> True
      CleanupCandidate -> False
    yesNo True = "yes"
    yesNo False = "no"
