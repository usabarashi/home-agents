{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Exception (IOException, SomeAsyncException, SomeException, fromException, throwIO, try)
import Control.Monad (forM_)
import Data.List (isPrefixOf)
import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (UTCTime, getCurrentTime)
import Data.Time.Format (defaultTimeLocale, parseTimeM)
import HomeAgents.Audit (AuditEvent (..), AuditResult (..), appendAuditEvent)
import qualified HomeAgents.Audit as Audit
import HomeAgents.Cleanup
import qualified HomeAgents.Retention as Retention
import HomeAgents.Types (TaskId, mkTaskId, taskIdText)
import System.Environment (getArgs, lookupEnv)
import System.Posix.Process (getProcessID)
import System.Posix.Types (CPid)
import System.Posix.User (getEffectiveUserID)
import System.Exit (ExitCode (ExitFailure), exitSuccess, exitWith)
import System.FilePath (isAbsolute)
import System.IO (IOMode (ReadMode), hClose, hPutStrLn, openBinaryFile, stderr)
import Text.Read (readMaybe)

data Command = DryRun Options | Delete DeleteOptions | Retention RetentionOptions | Recover RecoverOptions | Audit AuditOptions | Prune PruneOptions

data Options = Options
  { optionsWorkspaceRoot :: FilePath
  , optionsTtlDays :: Int
  }

data RetentionOptions = RetentionOptions
  { retentionWorkspaceRoot :: FilePath
  , retentionTask :: TaskId
  }

data DeleteOptions = DeleteOptions
  { deleteWorkspaceRoot :: FilePath
  , deleteTtlDays :: Int
  , deleteTask :: TaskId
  , deleteGeneration :: Integer
  , deleteOperator :: Maybe Text
  , deleteApply :: Bool
  }

data AuditOptions = AuditOptions
  { auditWorkspaceRoot :: FilePath
  , auditLimit :: Maybe Int
  }

data PruneOptions = PruneOptions
  { pruneWorkspaceRoot :: FilePath
  , pruneBefore :: UTCTime
  , pruneBeforeText :: String
  , pruneOperator :: Maybe Text
  , pruneReason :: Maybe Text
  , pruneConfirm :: Maybe String
  , pruneApply :: Bool
  }

data RecoverOptions = RecoverOptions
  { recoverWorkspaceRoot :: FilePath
  , recoverTask :: TaskId
  , recoverGeneration :: Integer
  , recoverOperator :: Maybe Text
  , recoverApply :: Bool
  }

main :: IO ()
main = do
  args <- getArgs
  envRoot <- lookupEnv "HOME_AGENTS_HELPER_WORKSPACE_ROOT"
  case parseCommand envRoot args of
    Left message -> usageError message
    Right (DryRun options) -> runDryRun options
    Right (Delete options) -> runDelete options
    Right (Retention options) -> runRetention options
    Right (Recover options) -> runRecover options
    Right (Audit options) -> runAudit options
    Right (Prune options) -> runPrune options

parseCommand :: Maybe FilePath -> [String] -> Either String Command
parseCommand envRoot ("delete" : rest) = Delete <$> parseDelete envRoot rest
parseCommand envRoot ("retention" : rest) = Retention <$> parseRetention envRoot rest
parseCommand envRoot ("recover" : rest) = Recover <$> parseRecover envRoot rest
parseCommand envRoot ("audit" : rest) = Audit <$> parseAudit envRoot rest
parseCommand envRoot ("audit-prune" : rest) = Prune <$> parsePrune envRoot rest
parseCommand envRoot args = DryRun <$> parseOptions envRoot args

parseOptions :: Maybe FilePath -> [String] -> Either String Options
parseOptions envRoot = go envRoot 30 False False
  where
    go root ttl _ _ [] =
      case root of
        Nothing -> Left dryRunUsage
        Just value
          | isAbsolute value -> Right (Options value ttl)
          | otherwise -> Left "--workspace-root must be an absolute path"
    go _ _ _ _ ("--apply" : _) = Left "--apply requires the delete subcommand"
    go _ ttl rootSet ttlSet ("--workspace-root" : value : rest)
      | rootSet = Left "--workspace-root specified more than once"
      | otherwise = go (Just value) ttl True ttlSet rest
    go root _ rootSet ttlSet ("--ttl-days" : value : rest)
      | ttlSet = Left "--ttl-days specified more than once"
      | otherwise = case parseTtlDays value of
          Just days -> go root days rootSet True rest
          Nothing -> Left "--ttl-days must be between 1 and 36500"
    go _ _ _ _ (value : _) = Left ("unknown option: " <> value)

parseDelete :: Maybe FilePath -> [String] -> Either String DeleteOptions
parseDelete envRoot = go envRoot 30 False False Nothing Nothing Nothing Nothing False
  where
    go root ttl _ _ task generation operator confirm apply [] =
      case root of
        Nothing -> Left deleteUsage
        Just value
          | not (isAbsolute value) -> Left "--workspace-root must be an absolute path"
          | otherwise ->
              case (task, generation) of
                (Nothing, _) -> Left "--task is required"
                (_, Nothing) -> Left "--generation is required"
                (Just taskId, Just generationValue) ->
                  if not apply
                    then Right (DeleteOptions value ttl taskId generationValue operator apply)
                    else case operator of
                      Nothing -> Left "--operator is required with --apply"
                      Just label
                        | T.null (T.strip label) -> Left "--operator must not be empty"
                        | otherwise -> case confirm of
                            Nothing -> Left "--confirm is required with --apply"
                            Just value' -> case compareConfirmation taskId value' of
                              Just message -> Left message
                              Nothing -> Right (DeleteOptions value ttl taskId generationValue operator apply)
    go _ ttl rootSet ttlSet task generation operator confirm apply ("--workspace-root" : value : rest)
      | rootSet = Left "--workspace-root specified more than once"
      | otherwise = go (Just value) ttl True ttlSet task generation operator confirm apply rest
    go root _ rootSet ttlSet task generation operator confirm apply ("--ttl-days" : value : rest)
      | ttlSet = Left "--ttl-days specified more than once"
      | otherwise = case parseTtlDays value of
          Just days -> go root days rootSet True task generation operator confirm apply rest
          Nothing -> Left "--ttl-days must be between 1 and 36500"
    go root ttl rootSet ttlSet task generation operator confirm apply ("--task" : value : rest)
      | Just _ <- task = Left "--task specified more than once"
      | otherwise = case mkTaskId (T.pack value) of
          Left err -> Left ("invalid task id: " <> show err)
          Right taskId -> go root ttl rootSet ttlSet (Just taskId) generation operator confirm apply rest
    go root ttl rootSet ttlSet task generation operator confirm apply ("--generation" : value : rest)
      | Just _ <- generation = Left "--generation specified more than once"
      | otherwise = case readMaybe value :: Maybe Integer of
          Just generationValue | generationValue >= 1 -> go root ttl rootSet ttlSet task (Just generationValue) operator confirm apply rest
          _ -> Left "--generation must be a positive integer"
    go root ttl rootSet ttlSet task generation operator confirm apply ("--operator" : value : rest)
      | Just _ <- operator = Left "--operator specified more than once"
      | "--" `isPrefixOf` value = Left "--operator requires a value"
      | otherwise = go root ttl rootSet ttlSet task generation (Just (T.pack value)) confirm apply rest
    go root ttl rootSet ttlSet task generation operator confirm apply ("--confirm" : value : rest)
      | Just _ <- confirm = Left "--confirm specified more than once"
      | "--" `isPrefixOf` value = Left "--confirm requires a value"
      | otherwise = go root ttl rootSet ttlSet task generation operator (Just (T.pack value)) apply rest
    go root ttl rootSet ttlSet task generation operator confirm apply ("--apply" : rest)
      | apply = Left "--apply specified more than once"
      | otherwise = go root ttl rootSet ttlSet task generation operator confirm True rest
    go _ _ _ _ _ _ _ _ _ (value : _) = Left ("unknown option: " <> value)

parseRetention :: Maybe FilePath -> [String] -> Either String RetentionOptions
parseRetention envRoot = go envRoot Nothing False
  where
    go root task _ [] =
      case root of
        Nothing -> Left retentionUsage
        Just value
          | not (isAbsolute value) -> Left "--workspace-root must be an absolute path"
          | otherwise -> case task of
              Nothing -> Left "--task is required"
              Just taskId -> Right (RetentionOptions value taskId)
    go _ task rootSet ("--workspace-root" : value : rest)
      | rootSet = Left "--workspace-root specified more than once"
      | otherwise = go (Just value) task True rest
    go root task rootSet ("--task" : value : rest)
      | Just _ <- task = Left "--task specified more than once"
      | otherwise = case mkTaskId (T.pack value) of
          Left err -> Left ("invalid task id: " <> show err)
          Right taskId -> go root (Just taskId) rootSet rest
    go _ _ _ ("--apply" : _) = Left "--apply is not supported for retention inspection"
    go _ _ _ (value : _) = Left ("unknown option: " <> value)

parseRecover :: Maybe FilePath -> [String] -> Either String RecoverOptions
parseRecover envRoot = go envRoot False Nothing Nothing Nothing Nothing False
  where
    go root _ task generation operator confirm apply [] =
      case root of
        Nothing -> Left recoverUsage
        Just value
          | not (isAbsolute value) -> Left "--workspace-root must be an absolute path"
          | otherwise ->
              case (task, generation) of
                (Nothing, _) -> Left "--task is required"
                (_, Nothing) -> Left "--generation is required"
                (Just taskId, Just generationValue) ->
                  if not apply
                    then Right (RecoverOptions value taskId generationValue operator apply)
                    else case operator of
                      Nothing -> Left "--operator is required with --apply"
                      Just label
                        | T.null (T.strip label) -> Left "--operator must not be empty"
                        | otherwise -> case confirm of
                            Nothing -> Left "--confirm is required with --apply"
                            Just value' -> case compareConfirmation taskId value' of
                              Just message -> Left message
                              Nothing -> Right (RecoverOptions value taskId generationValue operator apply)
    go _ rootSet task generation operator confirm apply ("--workspace-root" : value : rest)
      | rootSet = Left "--workspace-root specified more than once"
      | otherwise = go (Just value) True task generation operator confirm apply rest
    go root rootSet task generation operator confirm apply ("--task" : value : rest)
      | Just _ <- task = Left "--task specified more than once"
      | otherwise = case mkTaskId (T.pack value) of
          Left err -> Left ("invalid task id: " <> show err)
          Right taskId -> go root rootSet (Just taskId) generation operator confirm apply rest
    go root rootSet task generation operator confirm apply ("--generation" : value : rest)
      | Just _ <- generation = Left "--generation specified more than once"
      | otherwise = case readMaybe value :: Maybe Integer of
          Just generationValue | generationValue >= 1 -> go root rootSet task (Just generationValue) operator confirm apply rest
          _ -> Left "--generation must be a positive integer"
    go root rootSet task generation operator confirm apply ("--operator" : value : rest)
      | Just _ <- operator = Left "--operator specified more than once"
      | "--" `isPrefixOf` value = Left "--operator requires a value"
      | otherwise = go root rootSet task generation (Just (T.pack value)) confirm apply rest
    go root rootSet task generation operator confirm apply ("--confirm" : value : rest)
      | Just _ <- confirm = Left "--confirm specified more than once"
      | "--" `isPrefixOf` value = Left "--confirm requires a value"
      | otherwise = go root rootSet task generation operator (Just (T.pack value)) apply rest
    go root rootSet task generation operator confirm apply ("--apply" : rest)
      | apply = Left "--apply specified more than once"
      | otherwise = go root rootSet task generation operator confirm True rest
    go _ _ _ _ _ _ _ (value : _) = Left ("unknown option: " <> value)

parseAudit :: Maybe FilePath -> [String] -> Either String AuditOptions
parseAudit envRoot = go envRoot Nothing False
  where
    go root limit _ [] =
      case root of
        Nothing -> Left auditUsage
        Just value
          | not (isAbsolute value) -> Left "--workspace-root must be an absolute path"
          | otherwise -> Right (AuditOptions value limit)
    go _ limit rootSet ("--workspace-root" : value : rest)
      | rootSet = Left "--workspace-root specified more than once"
      | otherwise = go (Just value) limit True rest
    go root limit rootSet ("--limit" : value : rest)
      | Just _ <- limit = Left "--limit specified more than once"
      | otherwise = case readMaybe value :: Maybe Int of
          Just count | count >= 1 -> go root (Just count) rootSet rest
          _ -> Left "--limit must be a positive integer"
    go _ _ _ (value : _) = Left ("unknown option: " <> value)

parsePrune :: Maybe FilePath -> [String] -> Either String PruneOptions
parsePrune envRoot = go envRoot False Nothing Nothing Nothing Nothing Nothing False
  where
    go root _ before beforeText operator reason confirm apply [] =
      case (root, before, beforeText) of
        (Nothing, _, _) -> Left pruneUsage
        (_, Nothing, _) -> Left "--before is required"
        (Just value, Just cutoff, Just rawCutoff)
          | not (isAbsolute value) -> Left "--workspace-root must be an absolute path"
          | not apply -> Right (PruneOptions value cutoff rawCutoff operator reason confirm apply)
          | otherwise -> case operator of
              Nothing -> Left "--operator is required with --apply"
              Just label
                | T.null (T.strip label) -> Left "--operator must not be empty"
                | otherwise -> case confirm of
                    Just value' -> Right (PruneOptions value cutoff rawCutoff operator reason (Just value') apply)
                    Nothing -> Left "--confirm is required with --apply"
        _ -> Left pruneUsage
    go _ rootSet before beforeText operator reason confirm apply ("--workspace-root" : value : rest)
      | rootSet = Left "--workspace-root specified more than once"
      | otherwise = go (Just value) True before beforeText operator reason confirm apply rest
    go root rootSet before _ operator reason confirm apply ("--before" : value : rest)
      | Just _ <- before = Left "--before specified more than once"
      | otherwise = case parseBefore value of
          Nothing -> Left "--before must be an ISO-8601 UTC timestamp"
          Just cutoff -> go root rootSet (Just cutoff) (Just value) operator reason confirm apply rest
    go root rootSet before beforeText operator reason confirm apply ("--operator" : value : rest) =
      case operator of
        Just _ -> Left "--operator specified more than once"
        Nothing -> go root rootSet before beforeText (Just (T.pack value)) reason confirm apply rest
    go root rootSet before beforeText operator reason confirm apply ("--reason" : value : rest) =
      case reason of
        Just _ -> Left "--reason specified more than once"
        Nothing -> go root rootSet before beforeText operator (Just (T.pack value)) confirm apply rest
    go root rootSet before beforeText operator reason confirm apply ("--confirm" : value : rest) =
      case confirm of
        Just _ -> Left "--confirm specified more than once"
        Nothing -> go root rootSet before beforeText operator reason (Just value) apply rest
    go root rootSet before beforeText operator reason confirm _ ("--apply" : rest) =
      go root rootSet before beforeText operator reason confirm True rest
    go _ _ _ _ _ _ _ _ (value : _) = Left ("unknown option: " <> value)

parseBefore :: String -> Maybe UTCTime
parseBefore value = parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" value

compareConfirmation :: TaskId -> Text -> Maybe String
compareConfirmation task confirm
  | confirm == taskIdText task = Nothing
  | otherwise = Just "--confirm must match --task"

parseTtlDays :: String -> Maybe Int
parseTtlDays value =
  case readMaybe value :: Maybe Integer of
    Just days | days >= 1 && days <= 36500 -> Just (fromInteger days)
    _ -> Nothing

runDryRun :: Options -> IO ()
runDryRun options = do
  now <- getCurrentTime
  result <- scanCleanupAt (optionsWorkspaceRoot options) (optionsTtlDays options) now
  case result of
    Left message -> failWith ("cleanup scan failed: " <> message)
    Right report -> do
      renderReport report
      if cleanupHadErrors report then exitWith (ExitFailure 1) else exitSuccess

runRetention :: RetentionOptions -> IO ()
runRetention options = do
  result <- Retention.readRetentionRecord (retentionWorkspaceRoot options) (retentionTask options)
  case result of
    Left message -> failWith ("retention record failed: " <> message)
    Right Nothing -> do
      putStrLn ("retention record: task=" <> T.unpack (taskIdText (retentionTask options)) <> " state=none")
      exitWith (ExitFailure 1)
    Right (Just record) -> do
      renderRetentionRecord record
      exitSuccess

runDelete :: DeleteOptions -> IO ()
runDelete options = do
  now <- getCurrentTime
  if deleteApply options
    then applyDeletion options now
    else planDeletion options now

newAuditEventId :: UTCTime -> CPid -> IO Text
newAuditEventId startedAt pid = do
  randomResult <- (try $ do
    handle <- openBinaryFile "/dev/urandom" ReadMode
    bytes <- BS.hGet handle 16
    hClose handle
    pure bytes) :: IO (Either IOException BS.ByteString)
  let suffix = case randomResult of
        Right bytes | BS.length bytes == 16 -> T.pack (concatMap hexByte (BS.unpack bytes))
        _ -> T.pack (show startedAt <> "-" <> show pid)
  pure ("evt-" <> suffix)
  where
    hexByte byte =
      let value = fromIntegral byte :: Int
          digits = "0123456789abcdef"
       in [digits !! (value `div` 16), digits !! (value `mod` 16)]

planDeletion :: DeleteOptions -> UTCTime -> IO ()
planDeletion options now = do
  result <- preflightDeletionAt (deleteWorkspaceRoot options) (deleteTtlDays options) now (deleteTask options)
  case result of
    Left message -> failWith ("deletion preflight failed: " <> message)
    Right (DeletionReady plan)
      | deletionGeneration plan /= deleteGeneration options -> do
          putStrLn
            ( "deletion preflight: state=blocked task="
                <> T.unpack (deletionTaskId plan)
                <> " reason=generation_mismatch errors=no"
            )
          exitWith (ExitFailure 1)
      | otherwise -> do
          putStrLn
            ( "deletion preflight: state=ready task="
                <> T.unpack (deletionTaskId plan)
                <> " generation="
                <> show (deletionGeneration plan)
                <> " stopped_at="
                <> show (deletionStoppedAt plan)
                <> " workspace="
                <> deletionWorkspace plan
                <> " session="
                <> deletionSession plan
            )
          exitSuccess
    Right (DeletionBlocked item hadError) -> do
      putStrLn
        ( "deletion preflight: state=blocked task="
            <> T.unpack (cleanupTaskId item)
            <> " reason="
            <> reasonOf item
            <> " errors="
            <> yesNo hadError
        )
      exitWith (ExitFailure 1)

applyDeletion :: DeleteOptions -> UTCTime -> IO ()
applyDeletion options _now = do
  uid <- fromIntegral <$> getEffectiveUserID
  pid <- getProcessID
  startedAt <- getCurrentTime
  eventId <- newAuditEventId startedAt pid
  let root = deleteWorkspaceRoot options
      event result timestamp reason =
        AuditEvent
          { auditEventId = eventId
          , auditTimestamp = timestamp
          , auditOperation = "delete"
          , auditResult = result
          , auditTaskId = taskIdText (deleteTask options)
          , auditGeneration = deleteGeneration options
          , auditOperator = maybe "" id (deleteOperator options)
          , auditOperatorUid = Just uid
          , auditReason = reason
          }
      finish result reason = do
        finishedAt <- getCurrentTime
        written <- appendAuditEvent root (event result finishedAt reason)
        case written of
          Left message -> hPutStrLn stderr ("audit result unavailable: " <> message)
          Right () -> pure ()
  started <- appendAuditEvent root (event AuditStarted startedAt Nothing)
  case started of
    Left message -> failWith ("audit unavailable: " <> message)
    Right () -> do
      deleteNow <- getCurrentTime
      attempted <-
        try
          ( deleteRetainedTaskAt
              root
              (deleteTtlDays options)
              (Just (deleteGeneration options))
              deleteNow
              (deleteTask options)
              (maybe "" id (deleteOperator options))
          ) :: IO (Either SomeException (Either String DeletionOutcome))
      case attempted of
        Left exception ->
          case fromException exception :: Maybe SomeAsyncException of
            Just async -> throwIO async
            Nothing -> finish AuditFailed (Just "internal_error") >> failWith "deletion failed: internal error"
        Right (Left message) -> finish AuditFailed (Just "delete_refused") >> failWith ("deletion refused: " <> message)
        Right (Right (DeletionCompleted record)) -> do
          finish AuditCompleted Nothing
          renderRecord "deletion completed" record
          exitSuccess
        Right (Right (DeletionFailed record)) -> do
          finish AuditFailed (Just "delete_failed")
          renderRecord "deletion failed" record
          exitWith (ExitFailure 1)

renderReport :: CleanupReport -> IO ()
renderReport report = do
  putStrLn ("cleanup dry run: mode=dry-run deletion_authorized=false root=" <> cleanupRoot report)
  putStrLn ("ttl_days=" <> show (cleanupTtlDays report) <> " cutoff=" <> show (cleanupCutoff report) <> " age_source=resume_stopped_at")
  forM_ (cleanupItems report) $ \item ->
    case cleanupStatus item of
      CleanupCandidate ->
        putStrLn ("CANDIDATE task=" <> taskText item <> " generation=" <> generationText item <> " stopped_at=" <> modifiedText item)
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

runRecover :: RecoverOptions -> IO ()
runRecover options =
  if recoverApply options
    then applyRecovery options
    else planRecovery options

planRecovery :: RecoverOptions -> IO ()
planRecovery options = do
  result <- Retention.readRetentionRecord (recoverWorkspaceRoot options) (recoverTask options)
  case result of
    Left message -> failWith ("recovery preflight failed: " <> message)
    Right Nothing -> blocked "retention_missing"
    Right (Just record)
      | Retention.retentionGeneration record /= recoverGeneration options -> blocked "generation_mismatch"
      | not (Retention.recoverableRetentionRecord record) -> blocked (T.unpack (Retention.exclusionReason record))
      | otherwise -> do
          putStrLn
            ( "recovery preflight: state=ready task="
                <> T.unpack (Retention.retentionTaskId record)
                <> " generation="
                <> show (Retention.retentionGeneration record)
                <> " phase="
                <> phaseText (Retention.retentionPhase record)
                <> " original_failure_at="
                <> maybe "-" show (retentionFailureAt record)
            )
          exitSuccess
  where
    blocked reason = do
      putStrLn
        ( "recovery preflight: state=blocked task="
            <> T.unpack (taskIdText (recoverTask options))
            <> " reason="
            <> reason
        )
      exitWith (ExitFailure 1)

applyRecovery :: RecoverOptions -> IO ()
applyRecovery options = do
  uid <- fromIntegral <$> getEffectiveUserID
  pid <- getProcessID
  startedAt <- getCurrentTime
  eventId <- newAuditEventId startedAt pid
  let root = recoverWorkspaceRoot options
      event result timestamp reason =
        AuditEvent
          { auditEventId = eventId
          , auditTimestamp = timestamp
          , auditOperation = "recover"
          , auditResult = result
          , auditTaskId = taskIdText (recoverTask options)
          , auditGeneration = recoverGeneration options
          , auditOperator = maybe "" id (recoverOperator options)
          , auditOperatorUid = Just uid
          , auditReason = reason
          }
      finish result reason = do
        finishedAt <- getCurrentTime
        written <- appendAuditEvent root (event result finishedAt reason)
        case written of
          Left message -> hPutStrLn stderr ("audit result unavailable: " <> message)
          Right () -> pure ()
  started <- appendAuditEvent root (event AuditStarted startedAt Nothing)
  case started of
    Left message -> failWith ("audit unavailable: " <> message)
    Right () -> do
      attempted <-
        try
          ( recoverRetainedTaskAt
              root
              (recoverGeneration options)
              (recoverTask options)
              (maybe "" id (recoverOperator options))
          ) :: IO (Either SomeException (Either String DeletionOutcome))
      case attempted of
        Left exception ->
          case fromException exception :: Maybe SomeAsyncException of
            Just async -> throwIO async
            Nothing -> finish AuditFailed (Just "internal_error") >> failWith "recovery failed: internal error"
        Right (Left message) -> finish AuditFailed (Just "recovery_refused") >> failWith ("recovery refused: " <> message)
        Right (Right (DeletionCompleted record)) -> do
          finish AuditCompleted Nothing
          renderRecord "recovery completed" record
          exitSuccess
        Right (Right (DeletionFailed record)) -> do
          finish AuditFailed (Just "delete_failed")
          renderRecord "recovery failed" record
          exitWith (ExitFailure 1)

runAudit :: AuditOptions -> IO ()
runAudit options = do
  result <- Audit.readAuditEvents (auditWorkspaceRoot options)
  case result of
    Left message -> failWith ("audit read failed: " <> message)
    Right events -> do
      let shown = case auditLimit options of
            Nothing -> events
            Just count -> drop (max 0 (length events - count)) events
      forM_ shown renderAuditEvent
      putStrLn ("audit events=" <> show (length events) <> " shown=" <> show (length shown))

runPrune :: PruneOptions -> IO ()
runPrune options = do
  now <- getCurrentTime
  if pruneBefore options > now
    then failWith "--before must not be in the future"
    else pure ()
  planned <- Audit.pruneAuditEvents (pruneWorkspaceRoot options) (pruneBefore options) True
  case planned of
    Left message -> failWith ("audit prune failed: " <> message)
    Right plan
      | not (pruneApply options) -> do
          renderPrune "dry-run" plan
          putStrLn ("audit prune confirm=" <> expectedPruneConfirm options plan)
          exitSuccess
      | Audit.auditPrunedCount plan == 0 -> renderPrune "noop" plan >> exitSuccess
      | pruneConfirm options /= Just (expectedPruneConfirm options plan) ->
          failWith "--confirm must match the current prune plan; run without --apply and use the printed confirm value"
      | otherwise -> applyPrune options plan

expectedPruneConfirm :: PruneOptions -> Audit.AuditPrune -> String
expectedPruneConfirm options plan =
  pruneBeforeText options
    <> ":"
    <> show (Audit.auditPrunedCount plan)
    <> ":"
    <> T.unpack (Audit.auditPruneDigest plan)

applyPrune :: PruneOptions -> Audit.AuditPrune -> IO ()
applyPrune options plan = do
  uid <- fromIntegral <$> getEffectiveUserID
  pid <- getProcessID
  startedAt <- getCurrentTime
  eventId <- newAuditEventId startedAt pid
  let root = pruneWorkspaceRoot options
      event result timestamp reason =
        AuditEvent
          { auditEventId = eventId
          , auditTimestamp = timestamp
          , auditOperation = "audit_prune"
          , auditResult = result
          , auditTaskId = "audit"
          , auditGeneration = 0
          , auditOperator = maybe "" id (pruneOperator options)
          , auditOperatorUid = Just uid
          , auditReason = reason
          }
      finish result reason = do
        finishedAt <- getCurrentTime
        written <- appendAuditEvent root (event result finishedAt reason)
        case written of
          Left message -> hPutStrLn stderr ("audit result unavailable: " <> message)
          Right () -> pure ()
  started <- appendAuditEvent root (event AuditStarted startedAt (pruneReason options))
  case started of
    Left message -> failWith ("audit unavailable: " <> message)
    Right () -> do
      applied <- Audit.pruneAuditEventsConfirmed root (pruneBefore options) (Audit.auditPrunedCount plan) (Audit.auditPruneDigest plan)
      case applied of
        Left message -> do
          hPutStrLn stderr ("audit prune failed: " <> message)
          finish AuditFailed (Just "prune_failed")
          exitWith (ExitFailure 1)
        Right plan -> do
          finish AuditCompleted Nothing
          renderPrune "applied" plan
          exitSuccess

renderPrune :: String -> Audit.AuditPrune -> IO ()
renderPrune mode plan =
  putStrLn
    ( "audit prune: mode="
        <> mode
        <> " pruned="
        <> show (Audit.auditPrunedCount plan)
        <> " retained="
        <> show (Audit.auditRetainedCount plan)
    )

renderAuditEvent :: Audit.AuditEvent -> IO ()
renderAuditEvent event =
  putStrLn
    ( "audit event="
        <> T.unpack (Audit.auditEventId event)
        <> " at="
        <> show (Audit.auditTimestamp event)
        <> " operation="
        <> T.unpack (Audit.auditOperation event)
        <> " result="
        <> auditResultLabel (Audit.auditResult event)
        <> " task="
        <> T.unpack (Audit.auditTaskId event)
        <> " generation="
        <> show (Audit.auditGeneration event)
        <> " operator="
        <> show (Audit.auditOperator event)
        <> " uid="
        <> maybe "unknown" show (Audit.auditOperatorUid event)
        <> " reason="
        <> maybe "-" T.unpack (Audit.auditReason event)
    )

auditResultLabel :: Audit.AuditResult -> String
auditResultLabel result = case result of
  Audit.AuditStarted -> "started"
  Audit.AuditCompleted -> "completed"
  Audit.AuditFailed -> "failed"

retentionFailureAt :: Retention.RetentionRecord -> Maybe UTCTime
retentionFailureAt = fmap Retention.retentionFailureFinishedAt . Retention.retentionOriginalFailure

renderRetentionRecord :: Retention.RetentionRecord -> IO ()
renderRetentionRecord record =
  putStrLn
    ( "retention record: task="
        <> T.unpack (Retention.retentionTaskId record)
        <> " generation="
        <> show (Retention.retentionGeneration record)
        <> " phase="
        <> phaseText (Retention.retentionPhase record)
        <> " stopped_at="
        <> show (Retention.retentionStoppedAt record)
        <> " started_at="
        <> show (Retention.retentionStartedAt record)
        <> " finished_at="
        <> maybe "-" show (Retention.retentionFinishedAt record)
        <> " operator="
        <> show (Retention.retentionOperator record)
        <> " operator_uid="
        <> maybe "unknown" show (Retention.retentionOperatorUid record)
        <> " error="
        <> maybe "-" T.unpack (Retention.retentionError record)
        <> originalFailureText record
    )

renderRecord :: String -> Retention.RetentionRecord -> IO ()
renderRecord label record =
  putStrLn
    ( label
        <> ": task="
        <> T.unpack (Retention.retentionTaskId record)
        <> " generation="
        <> show (Retention.retentionGeneration record)
        <> " phase="
        <> phaseText (Retention.retentionPhase record)
        <> " started_at="
        <> show (Retention.retentionStartedAt record)
        <> " finished_at="
        <> maybe "-" show (Retention.retentionFinishedAt record)
        <> " error="
        <> maybe "-" T.unpack (Retention.retentionError record)
        <> " operator_uid="
        <> maybe "-" show (Retention.retentionOperatorUid record)
        <> " original_failure_at="
        <> maybe "-" show (retentionFailureAt record)
    )

originalFailureText :: Retention.RetentionRecord -> String
originalFailureText record =
  case Retention.retentionOriginalFailure record of
    Nothing -> " original_failure=-"
    Just failure ->
      " original_failure_at="
        <> show (Retention.retentionFailureFinishedAt failure)
        <> " original_failure_operator="
        <> show (Retention.retentionFailureOperator failure)
        <> " original_failure_uid="
        <> maybe "-" show (Retention.retentionFailureOperatorUid failure)
        <> " original_failure_error="
        <> maybe "-" T.unpack (Retention.retentionFailureError failure)

phaseText :: Retention.RetentionPhase -> String
phaseText phase = case phase of
  Retention.RetentionDeleting -> "Deleting"
  Retention.RetentionDeleted -> "Deleted"
  Retention.RetentionFailed -> "Failed"

reasonOf :: CleanupItem -> String
reasonOf item = case cleanupStatus item of
  CleanupExcluded reason -> T.unpack reason
  CleanupCandidate -> "missing_evidence"

yesNo :: Bool -> String
yesNo True = "yes"
yesNo False = "no"

failWith :: String -> IO a
failWith message = do
  hPutStrLn stderr message
  exitWith (ExitFailure 1)

usageError :: String -> IO a
usageError message = do
  hPutStrLn stderr message
  exitWith (ExitFailure 2)

dryRunUsage :: String
dryRunUsage = "usage: home-agents-cleanup --workspace-root PATH [--ttl-days DAYS]"

retentionUsage :: String
retentionUsage = "usage: home-agents-cleanup retention --workspace-root PATH --task ID"

auditUsage :: String
auditUsage = "usage: home-agents-cleanup audit --workspace-root PATH [--limit N]"

pruneUsage :: String
pruneUsage = "usage: home-agents-cleanup audit-prune --workspace-root PATH --before TIMESTAMP [--apply --operator NAME --confirm TIMESTAMP] [--reason TEXT]"

deleteUsage :: String
deleteUsage =
  "usage: home-agents-cleanup delete --workspace-root PATH --task ID --generation N "
    <> "[--ttl-days DAYS] [--apply --confirm ID --operator LABEL]"

recoverUsage :: String
recoverUsage =
  "usage: home-agents-cleanup recover --workspace-root PATH --task ID --generation N "
    <> "[--apply --confirm ID --operator LABEL]"
