{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Monad (unless)
import Data.Aeson (encode)
import qualified Data.ByteString.Lazy.Char8 as BL8
import Data.Char (isControl)
import Data.Text (Text)
import qualified Data.Text as T
import HomeAgents.GitHub.Broker
import HomeAgents.Types (TaskId, mkTaskId)
import System.Environment (getArgs, lookupEnv)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)
import System.Posix.Files (FileStatus, getFileStatus, isSocket)
import Control.Exception (IOException, try)

data Command
  = CommandInspect Text
  | CommandList TaskId
  | CommandApprove Text Text
  | CommandReject Text
  | CommandInclude Text [Text]
  | CommandInspectMerge Text
  | CommandListMerges TaskId
  | CommandApproveMerge Text Text
  | CommandRejectMerge Text
  | CommandReconcileMerge Text
  | CommandInspectPullRequestUpdate Text
  | CommandListPullRequestUpdates TaskId
  | CommandApprovePullRequestUpdate Text Text
  | CommandRejectPullRequestUpdate Text
  | CommandReconcilePullRequestUpdate Text

data Options = Options
  { optionsSocketPath :: Maybe FilePath
  , optionsCommand :: Command
  }

main :: IO ()
main = do
  envSocket <- lookupEnv "HOME_AGENTS_GITHUB_OPERATOR_SOCKET"
  args <- getArgs
  case parseOptions envSocket args of
    Left message -> die message
    Right options -> runCommand options

runCommand :: Options -> IO ()
runCommand options = do
  socketPath <- case optionsSocketPath options of
    Just path -> pure path
    Nothing -> die "operator socket path is required (--socket or HOME_AGENTS_GITHUB_OPERATOR_SOCKET)"
  validateSocketPath socketPath
  let request = case optionsCommand options of
        CommandInspect operationId -> OperatorInspectPublication operationId
        CommandList taskId -> OperatorListPublications taskId
        CommandApprove operationId digest -> OperatorApprovePublication operationId digest
        CommandReject operationId -> OperatorRejectPublication operationId
        CommandInclude operationId paths -> OperatorIncludePublicationFiles operationId paths
        CommandInspectMerge operationId -> OperatorInspectMerge operationId
        CommandListMerges taskId -> OperatorListMerges taskId
        CommandApproveMerge operationId digest -> OperatorApproveMerge operationId digest
        CommandRejectMerge operationId -> OperatorRejectMerge operationId
        CommandReconcileMerge operationId -> OperatorReconcileMerge operationId
        CommandInspectPullRequestUpdate operationId -> OperatorInspectPullRequestUpdate operationId
        CommandListPullRequestUpdates taskId -> OperatorListPullRequestUpdates taskId
        CommandApprovePullRequestUpdate operationId digest -> OperatorApprovePullRequestUpdate operationId digest
        CommandRejectPullRequestUpdate operationId -> OperatorRejectPullRequestUpdate operationId
        CommandReconcilePullRequestUpdate operationId -> OperatorReconcilePullRequestUpdate operationId
  result <- sendOperatorRequest socketPath request
  case result of
    Left err -> die err
    Right response -> do
      BL8.putStrLn (encode response)
      case response of
        BrokerSuccess _ -> exitSuccess
        BrokerFailure code message -> do
          hPutStrLn stderr (T.unpack code <> ": " <> T.unpack message)
          exitFailure

validateSocketPath :: FilePath -> IO ()
validateSocketPath path = do
  when' (null path) "operator socket path must not be empty"
  statusResult <- try (getFileStatus path) :: IO (Either IOException FileStatus)
  case statusResult of
    Left err -> die ("cannot inspect operator socket: " ++ show err)
    Right status ->
      unless (isSocket status) (die "operator socket path is not a socket")

parseOptions :: Maybe String -> [String] -> Either String Options
parseOptions envSocket = go Nothing
  where
    go socketPath ("--socket" : value : rest) =
      if null value
        then Left "--socket must not be empty"
        else go (Just value) rest
    go socketPath args =
      case parseCommand args of
        Left message -> Left message
        Right command ->
          Right
            Options
              { optionsSocketPath = case socketPath of { Just value -> Just value; Nothing -> envSocket }
              , optionsCommand = command
              }
    parseCommand ["inspect", operationId] = CommandInspect <$> validateToken "operation_id" operationId
    parseCommand ["list", taskId] = CommandList <$> validateTaskId taskId
    parseCommand ["approve", operationId, digest] =
      CommandApprove <$> validateToken "operation_id" operationId <*> validateDigest digest
    parseCommand ["reject", operationId] = CommandReject <$> validateToken "operation_id" operationId
    parseCommand ("include" : operationId : paths)
      | null paths = Left "include requires at least one path"
      | otherwise = CommandInclude <$> validateToken "operation_id" operationId <*> mapM (validatePathArg "path") paths
    parseCommand ["inspect-merge", operationId] = CommandInspectMerge <$> validateToken "operation_id" operationId
    parseCommand ["list-merges", taskId] = CommandListMerges <$> validateTaskId taskId
    parseCommand ["approve-merge", operationId, digest] =
      CommandApproveMerge <$> validateToken "operation_id" operationId <*> validateDigest digest
    parseCommand ["reject-merge", operationId] = CommandRejectMerge <$> validateToken "operation_id" operationId
    parseCommand ["reconcile-merge", operationId] = CommandReconcileMerge <$> validateToken "operation_id" operationId
    parseCommand ["inspect-update", operationId] = CommandInspectPullRequestUpdate <$> validateToken "operation_id" operationId
    parseCommand ["list-updates", taskId] = CommandListPullRequestUpdates <$> validateTaskId taskId
    parseCommand ["approve-update", operationId, digest] =
      CommandApprovePullRequestUpdate <$> validateToken "operation_id" operationId <*> validateDigest digest
    parseCommand ["reject-update", operationId] = CommandRejectPullRequestUpdate <$> validateToken "operation_id" operationId
    parseCommand ["reconcile-update", operationId] = CommandReconcilePullRequestUpdate <$> validateToken "operation_id" operationId
    parseCommand _ =
      Left "usage: home-agents-github-operator [--socket PATH] (inspect OP | list TASK | approve OP DIGEST | reject OP | include OP PATH... | inspect-merge OP | list-merges TASK | approve-merge OP DIGEST | reject-merge OP | reconcile-merge OP | inspect-update OP | list-updates TASK | approve-update OP DIGEST | reject-update OP | reconcile-update OP)"

validateTaskId :: String -> Either String TaskId
validateTaskId raw =
  case mkTaskId (T.pack raw) of
    Left _ -> Left "invalid task_id"
    Right tid -> Right tid

validateToken :: String -> String -> Either String Text
validateToken field raw
  | null raw = Left (field ++ " must not be empty")
  | length raw > 256 = Left (field ++ " is too long")
  | any (\c -> isControl c || c == '\n' || c == '\r' || c == ' ') raw = Left (field ++ " contains invalid characters")
  | otherwise = Right (T.pack raw)

validatePathArg :: String -> String -> Either String Text
validatePathArg field raw
  | null raw = Left (field ++ " must not be empty")
  | head raw == '/' = Left (field ++ " must be relative")
  | any (== '\NUL') raw = Left (field ++ " contains NUL")
  | ".." `elem` splitOnSlash raw = Left (field ++ " must not contain ..")
  | ".git" `elem` map (map lowerAscii) (splitOnSlash raw) = Left (field ++ " must not touch .git")
  | otherwise = Right (T.pack raw)
  where
    splitOnSlash value = case break (== '/') value of
      (part, []) -> [part]
      (part, _ : rest) -> part : splitOnSlash rest
    lowerAscii c = if c >= 'A' && c <= 'Z' then toEnum (fromEnum c + 32) else c

validateDigest :: String -> Either String Text
validateDigest raw
  | null raw || length raw > 128 = Left "snapshot digest must be bounded"
  | not (all (\c -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')) raw) =
      Left "snapshot digest must be hexadecimal"
  | otherwise = Right (T.pack raw)

when' :: Bool -> String -> IO ()
when' condition message = if condition then die message else pure ()

die :: String -> IO a
die message = hPutStrLn stderr message >> exitFailure
