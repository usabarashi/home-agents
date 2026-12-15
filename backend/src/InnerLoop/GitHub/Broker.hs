{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module InnerLoop.GitHub.Broker
  ( BrokerMode (..)
  , BrokerConfig (..)
  , BrokerActions (..)
  , RunningBroker (..)
  , BrokerRequest (..)
  , BrokerOperatorRequest (..)
  , BrokerResponse (..)
  , startGitHubBroker
  , stopGitHubBroker
  , sendBrokerRequest
  , sendOperatorRequest
  , handleBrokerRequest
  , handleOperatorRequest
  ) where

import Control.Concurrent (ThreadId, forkFinally, forkIO, killThread, threadDelay)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, readMVar, takeMVar)
import Control.Concurrent.QSem (QSem, newQSem, signalQSem, waitQSem)
import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVarIO)
import Control.Exception (IOException, SomeAsyncException, SomeException, bracket, catch, finally, fromException, onException, throwIO, try)
import Control.Monad (unless, void, when)
import Data.Aeson (FromJSON (..), ToJSON (..), Value, eitherDecodeStrict', encode, object, withObject, (.:), (.=))
import Data.Aeson.Types (Parser)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Bits ((.&.))
import Data.Char (isControl, isSpace)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime, defaultTimeLocale, formatTime)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Foreign.C.Types (CUInt)
import InnerLoop.GitHub
  ( RepositoryCapability (..)
  , RepositoryResolution (..)
  , RepositoryUrl
  , parseRepositoryUrl
  , repositoryUrlKey
  , repositoryUrlText
  )
import InnerLoop.GitHub.BrokerStore
import InnerLoop.GitHub.Publication (preparationFailureCode)
import InnerLoop.Types (AttemptId, TaskId, attemptIdText, mkAttemptId, mkTaskId, taskIdText)
import Network.Socket
import qualified Network.Socket.ByteString as NSB
import System.Directory (removeFile)
import System.FilePath (takeDirectory)
import System.IO.Error (isDoesNotExistError, isResourceVanishedError)
import System.Posix.Files (FileStatus, fileMode, fileOwner, getFileStatus, setFileCreationMask, setFileMode, setOwnerAndGroup)
import System.Posix.Types (CGid, CUid)
import System.Posix.User (getEffectiveUserID)
import System.Timeout (timeout)

data BrokerMode = GitHubAppMode | PublicReadOnlyMode
  deriving stock (Eq, Show)

data BrokerActions = BrokerActions
  { brokerResolveRepository :: TaskId -> RepositoryUrl -> IO (Either Text RepositoryResolution)
  , brokerCheckoutRepository :: TaskId -> RepositoryBinding -> IO (Either Text ())
  , brokerPreparePublication :: PublicationRecord -> IO (Either Text ())
  , brokerPrepareCommit :: PublicationRecord -> IO (Either Text ())
  , brokerRevalidateRepository :: RepositoryBinding -> IO (Either Text ())
  , brokerExecutePublication :: PublicationRecord -> IO (Either Text ())
  , brokerNow :: IO UTCTime
  }

data BrokerConfig = BrokerConfig
  { brokerStore :: BrokerStore
  , brokerRequestSocketPath :: FilePath
  , brokerOperatorSocketPath :: FilePath
  , brokerRequestAllowedUid :: CUInt
  , brokerOperatorAllowedUid :: CUInt
  , brokerRequestSocketOwner :: Maybe (CUid, CGid)
  , brokerOperatorSocketOwner :: Maybe (CUid, CGid)
  , brokerRequireProtectedDirectory :: Bool
  , brokerMaxConnections :: Int
  , brokerRequestTimeoutMicros :: Int
  , brokerMaxMessageBytes :: Int
  , brokerActions :: BrokerActions
  , brokerMode :: BrokerMode
  }

data RunningBroker = RunningBroker
  { brokerListenerThreads :: [ThreadId]
  , brokerWorkerThreads :: TVar (Map ThreadId ())
  , brokerSocketsToRemove :: [FilePath]
  , brokerPreparationWorker :: Maybe (ThreadId, MVar ())
  , brokerStopAction :: IO ()
  }

data BrokerRequest
  = BrokerResolveRepository TaskId Text
  | BrokerGetBinding TaskId
  | BrokerRequestPublication TaskId AttemptId
  | BrokerCheckoutRepository TaskId
  | BrokerRevalidateRepository TaskId
  | BrokerGetPublication Text
  | BrokerGetLatestPublication TaskId
  deriving stock (Eq, Show)

data BrokerOperatorRequest
  = OperatorInspectPublication Text
  | OperatorApprovePublication Text Text
  | OperatorRejectPublication Text
  | OperatorListPublications TaskId
  | OperatorIncludePublicationFiles Text [Text]
  deriving stock (Eq, Show)

data BrokerResponse = BrokerSuccess Value | BrokerFailure Text Text
  deriving stock (Eq, Show)

instance ToJSON BrokerResponse where
  toJSON response = case response of
    BrokerSuccess value -> object ["ok" .= True, "result" .= value]
    BrokerFailure code message -> object ["ok" .= False, "code" .= code, "message" .= message]

instance FromJSON BrokerResponse where
  parseJSON = withObject "BrokerResponse" $ \objectValue -> do
    ok <- objectValue .: "ok"
    if ok
      then BrokerSuccess <$> objectValue .: "result"
      else BrokerFailure <$> objectValue .: "code" <*> objectValue .: "message"

instance FromJSON BrokerRequest where
  parseJSON = withObject "BrokerRequest" $ \objectValue -> do
    operation <- objectValue .: "op" :: Parser Text
    case operation of
      "resolve_repository" -> do
        onlyKeys objectValue ["op", "task_id", "repository_url"]
        BrokerResolveRepository
          <$> (objectValue .: "task_id" >>= parseTaskIdField)
          <*> objectValue .: "repository_url"
      "get_binding" -> do
        onlyKeys objectValue ["op", "task_id"]
        BrokerGetBinding <$> (objectValue .: "task_id" >>= parseTaskIdField)
      "request_publication" -> do
        onlyKeys objectValue ["op", "task_id", "attempt_id"]
        BrokerRequestPublication
          <$> (objectValue .: "task_id" >>= parseTaskIdField)
          <*> (objectValue .: "attempt_id" >>= parseAttemptIdField)
      "checkout_repository" -> do
        onlyKeys objectValue ["op", "task_id"]
        BrokerCheckoutRepository <$> (objectValue .: "task_id" >>= parseTaskIdField)
      "revalidate_repository" -> do
        onlyKeys objectValue ["op", "task_id"]
        BrokerRevalidateRepository <$> (objectValue .: "task_id" >>= parseTaskIdField)
      "get_publication" -> do
        onlyKeys objectValue ["op", "operation_id"]
        BrokerGetPublication <$> objectValue .: "operation_id"
      "get_latest_publication" -> do
        onlyKeys objectValue ["op", "task_id"]
        BrokerGetLatestPublication <$> (objectValue .: "task_id" >>= parseTaskIdField)
      _ -> fail "unknown broker request operation"

instance ToJSON BrokerRequest where
  toJSON request = case request of
    BrokerResolveRepository tid url ->
      object ["op" .= ("resolve_repository" :: Text), "task_id" .= taskIdText tid, "repository_url" .= url]
    BrokerGetBinding tid ->
      object ["op" .= ("get_binding" :: Text), "task_id" .= taskIdText tid]
    BrokerRequestPublication tid aid ->
      object ["op" .= ("request_publication" :: Text), "task_id" .= taskIdText tid, "attempt_id" .= attemptIdText aid]
    BrokerCheckoutRepository tid ->
      object ["op" .= ("checkout_repository" :: Text), "task_id" .= taskIdText tid]
    BrokerRevalidateRepository tid ->
      object ["op" .= ("revalidate_repository" :: Text), "task_id" .= taskIdText tid]
    BrokerGetPublication operationId ->
      object ["op" .= ("get_publication" :: Text), "operation_id" .= operationId]
    BrokerGetLatestPublication tid ->
      object ["op" .= ("get_latest_publication" :: Text), "task_id" .= taskIdText tid]

instance ToJSON BrokerOperatorRequest where
  toJSON request = case request of
    OperatorInspectPublication operationId ->
      object ["op" .= ("inspect_publication" :: Text), "operation_id" .= operationId]
    OperatorApprovePublication operationId digest ->
      object ["op" .= ("approve_publication" :: Text), "operation_id" .= operationId, "snapshot_digest" .= digest]
    OperatorRejectPublication operationId ->
      object ["op" .= ("reject_publication" :: Text), "operation_id" .= operationId]
    OperatorListPublications tid ->
      object ["op" .= ("list_publications" :: Text), "task_id" .= taskIdText tid]
    OperatorIncludePublicationFiles operationId paths ->
      object ["op" .= ("include_publication_files" :: Text), "operation_id" .= operationId, "paths" .= paths]

instance FromJSON BrokerOperatorRequest where
  parseJSON = withObject "BrokerOperatorRequest" $ \objectValue -> do
    operation <- objectValue .: "op" :: Parser Text
    case operation of
      "inspect_publication" -> do
        onlyKeys objectValue ["op", "operation_id"]
        OperatorInspectPublication <$> objectValue .: "operation_id"
      "approve_publication" -> do
        onlyKeys objectValue ["op", "operation_id", "snapshot_digest"]
        OperatorApprovePublication
          <$> objectValue .: "operation_id"
          <*> objectValue .: "snapshot_digest"
      "reject_publication" -> do
        onlyKeys objectValue ["op", "operation_id"]
        OperatorRejectPublication <$> objectValue .: "operation_id"
      "list_publications" -> do
        onlyKeys objectValue ["op", "task_id"]
        OperatorListPublications <$> (objectValue .: "task_id" >>= parseTaskIdField)
      "include_publication_files" -> do
        onlyKeys objectValue ["op", "operation_id", "paths"]
        OperatorIncludePublicationFiles
          <$> objectValue .: "operation_id"
          <*> objectValue .: "paths"
      _ -> fail "unknown operator request operation"

onlyKeys :: KM.KeyMap Value -> [Key.Key] -> Parser ()
onlyKeys objectValue allowed =
  unless (all (`elem` allowed) (KM.keys objectValue)) $
    fail "unknown field"

parseTaskIdField :: Text -> Parser TaskId
parseTaskIdField raw =
  case mkTaskId raw of
    Left _ -> fail "invalid task_id"
    Right tid -> pure tid

parseAttemptIdField :: Text -> Parser AttemptId
parseAttemptIdField raw =
  case mkAttemptId raw of
    Left _ -> fail "invalid attempt_id"
    Right aid -> pure aid

handleBrokerRequest :: BrokerConfig -> BrokerRequest -> IO BrokerResponse
handleBrokerRequest config request = case request of
  BrokerResolveRepository tid rawUrl ->
    case parseRepositoryUrl rawUrl of
      Left err -> pure (failure "invalid_repository_url" (T.pack (show err)))
      Right parsed -> do
        resolved <- brokerResolveRepository (brokerActions config) tid parsed
        case resolved of
          Left code -> pure (failure code "repository resolution failed")
          Right resolution ->
            case bindingFromResolution tid parsed resolution of
              Left (code, message) -> pure (failure code message)
              Right binding -> do
                now <- brokerNow (brokerActions config)
                let stored = binding {bindingCreatedAt = now, bindingUpdatedAt = now}
                result <- upsertBinding (brokerStore config) stored
                pure $ case result of
                  Left err -> storeFailure err
                  Right () -> success (object ["binding" .= bindingValue stored])
  BrokerGetBinding tid -> do
    result <- getBinding (brokerStore config) tid
    pure $ case result of
      Left err -> storeFailure err
      Right value -> success (maybe (object ["binding" .= (Nothing :: Maybe Value)]) bindingValue value)
  BrokerRequestPublication tid aid ->
    if brokerMode config == PublicReadOnlyMode
      then pure (failure "repository_not_editable" "publication is disabled in public read-only mode")
      else do
    now <- brokerNow (brokerActions config)
    result <- requestPublicationWithStatus (brokerStore config) now tid aid
    case result of
      Left err -> pure (storeFailure err)
      Right (record, created)
        | publicationState record == PublicationSnapshotPending && created -> do
            prepared <-
              brokerPreparePublication (brokerActions config) record
                `onException` failPreparation config record "capture_interrupted"
            case prepared of
              Left code -> do
                failPreparation config record code
                pure (failure (preparationFailureCode code) "publication snapshot preparation failed")
              Right () -> do
                refreshed <- getPublication (brokerStore config) (publicationOperationId record)
                pure (either storeFailure (success . publicationValue) refreshed)
        | otherwise -> pure (success (publicationValue record))
  BrokerCheckoutRepository tid -> do
    bindingResult <- getBinding (brokerStore config) tid
    case bindingResult of
      Left err -> pure (storeFailure err)
      Right Nothing -> pure (storeFailure (BrokerBindingMissing tid))
      Right (Just binding) -> do
        if brokerMode config == PublicReadOnlyMode && bindingCapability binding == RepositoryEditable
          then pure (failure "repository_not_editable" "editable repository access is disabled in public read-only mode")
          else do
            checked <- brokerCheckoutRepository (brokerActions config) tid binding
            pure $ case checked of
              Left code -> failure code "repository checkout failed"
              Right () -> success (object ["task_id" .= taskIdText tid, "checked_out" .= True])
  BrokerRevalidateRepository tid -> do
    bindingResult <- getBinding (brokerStore config) tid
    case bindingResult of
      Left err -> pure (storeFailure err)
      Right Nothing -> pure (storeFailure (BrokerBindingMissing tid))
      Right (Just binding) -> do
        if brokerMode config == PublicReadOnlyMode && bindingCapability binding == RepositoryEditable
          then pure (failure "repository_identity_changed" "repository binding was created in GitHub App mode")
          else do
            checked <- brokerRevalidateRepository (brokerActions config) binding
            pure $ case checked of
              Left code -> failure code "repository is no longer authorized"
              Right () -> success (object ["task_id" .= taskIdText tid, "valid" .= True])
  BrokerGetPublication operationId -> do
    result <- getPublication (brokerStore config) operationId
    pure $ either storeFailure (success . publicationValue) result
  BrokerGetLatestPublication tid -> do
    result <- getPublicationByTask (brokerStore config) tid
    pure $ case result of
      Left err -> storeFailure err
      Right Nothing -> success (object ["publication" .= (Nothing :: Maybe Value)])
      Right (Just record) -> success (object ["publication" .= publicationValue record])

handleOperatorRequest :: BrokerConfig -> Integer -> BrokerOperatorRequest -> IO BrokerResponse
handleOperatorRequest config operatorUid request
  | brokerMode config == PublicReadOnlyMode = pure (failure "publication_unavailable" "publication is disabled in public read-only mode")
  | otherwise = case request of
  OperatorInspectPublication operationId -> do
    result <- getPublication (brokerStore config) operationId
    pure $ either storeFailure (success . publicationValue) result
  OperatorApprovePublication operationId expectedDigest -> do
    existing <- getPublication (brokerStore config) operationId
    case existing of
      Left err -> pure (storeFailure err)
      Right record
        | publicationState record /= PublicationSnapshotReady ->
            pure (storeFailure (BrokerInvalidState record PublicationSnapshotReady))
        | publicationSnapshotDigest record /= Just expectedDigest ->
            pure (failure "approval_snapshot_mismatch" "approved snapshot digest does not match")
        | otherwise -> do
            now <- brokerNow (brokerActions config)
            result <- approvePublication (brokerStore config) now operationId operatorUid
            case result of
              Left err -> pure (storeFailure err)
              Right approved -> do
                executed <- brokerExecutePublication (brokerActions config) approved
                case executed of
                  Left code -> pure (failure code "publication execution failed")
                  Right () -> do
                    refreshed <- getPublication (brokerStore config) operationId
                    pure (either storeFailure (success . publicationValue) refreshed)
  OperatorRejectPublication operationId -> do
    now <- brokerNow (brokerActions config)
    result <- rejectPublication (brokerStore config) now operationId operatorUid
    pure $ either storeFailure (success . publicationValue) result
  OperatorListPublications tid -> do
    result <- listPublicationsForTask (brokerStore config) tid
    pure $ case result of
      Left err -> storeFailure err
      Right records -> success (object ["publications" .= map publicationValue records])
  OperatorIncludePublicationFiles operationId paths -> do
    now <- brokerNow (brokerActions config)
    if null paths || any (\path -> T.null path || T.any (\c -> c == '\NUL' || c == '\n' || c == '\r') path || T.isPrefixOf "/" path || ".." `elem` T.splitOn "/" path || ".git" `elem` map T.toLower (T.splitOn "/" path)) paths
      then pure (failure "invalid_request" "inclusion manifest paths are invalid")
      else do
        existing <- getPublication (brokerStore config) operationId
        case existing of
          Left err -> pure (storeFailure err)
          Right record
            | publicationState record `elem` [PublicationSnapshotPending, PublicationCommitPending] ->
                pure (failure "publication_preparing" "publication preparation is in progress")
            | publicationState record /= PublicationSnapshotReady ->
                pure (storeFailure (BrokerInvalidState record PublicationSnapshotReady))
            | otherwise -> do
                reset <- resetPublicationSnapshot (brokerStore config) now operationId paths
                case reset of
                  Left err -> pure (storeFailure err)
                  Right resetRecord -> do
                    prepared <-
                      brokerPreparePublication (brokerActions config) resetRecord
                        `onException` failPreparation config resetRecord "capture_interrupted"
                    case prepared of
                      Left code -> do
                        failPreparation config resetRecord code
                        pure (failure (preparationFailureCode code) "publication snapshot preparation failed")
                      Right () -> do
                        refreshed <- getPublication (brokerStore config) operationId
                        pure (either storeFailure (success . publicationValue) refreshed)

bindingFromResolution ::
  TaskId ->
  RepositoryUrl ->
  RepositoryResolution ->
  Either (Text, Text) RepositoryBinding
bindingFromResolution tid parsed resolution
  | repositoryUrlKey parsed /= (T.toLower (resolvedRepositoryOwnerLogin resolution), T.toLower (resolvedRepositoryName resolution)) =
      Left ("repository_identity_mismatch", "resolved repository identity does not match the requested URL")
  | resolvedRepositoryId resolution <= 0 || resolvedRepositoryOwnerId resolution <= 0 =
      Left ("repository_identity_mismatch", "resolved repository identity is invalid")
  | capability == RepositoryEditable && not (isJust installation) =
      Left ("repository_identity_mismatch", "editable repository requires an installation")
  | capability == RepositoryReadOnly && not (isNothing installation) =
      Left ("repository_identity_mismatch", "read-only repository must not have an installation")
  | not (validBaseBranch (resolvedRepositoryDefaultBranch resolution)) =
      Left ("invalid_default_branch", "resolved default branch is invalid")
  | otherwise =
      Right
        RepositoryBinding
          { bindingTaskId = tid
          , bindingRepositoryUrl = repositoryUrlText parsed
          , bindingRepositoryId = resolvedRepositoryId resolution
          , bindingOwnerId = resolvedRepositoryOwnerId resolution
          , bindingOwnerLogin = resolvedRepositoryOwnerLogin resolution
          , bindingRepositoryName = resolvedRepositoryName resolution
          , bindingInstallationId = installation
          , bindingCapability = capability
          , bindingDefaultBranch = resolvedRepositoryDefaultBranch resolution
          , bindingCreatedAt = epochPlaceholder
          , bindingUpdatedAt = epochPlaceholder
          }
  where
    capability = resolvedRepositoryCapability resolution
    installation = resolvedRepositoryInstallationId resolution
    epochPlaceholder = UTCTime (fromGregorian 1970 1 1) 0

validBaseBranch :: Text -> Bool
validBaseBranch branch =
  not (T.null branch)
    && T.length branch <= 255
    && branch /= "."
    && branch /= ".."
    && not (T.isPrefixOf "-" branch)
    && not (".." `T.isInfixOf` branch)
    && not (T.any (\c -> isSpace c || isControl c) branch)

success :: Value -> BrokerResponse
success = BrokerSuccess

failure :: Text -> Text -> BrokerResponse
failure = BrokerFailure

storeFailure :: BrokerStoreError -> BrokerResponse
storeFailure err = case err of
  BrokerBindingMissing _ -> failure "binding_missing" (brokerStoreErrorText err)
  BrokerRepositoryNotEditable _ -> failure "repository_not_editable" (brokerStoreErrorText err)
  BrokerPublicationNotFound _ -> failure "publication_not_found" (brokerStoreErrorText err)
  BrokerPublicationExists _ -> failure "publication_exists" (brokerStoreErrorText err)
  BrokerInvalidState _ _ -> failure "invalid_state" (brokerStoreErrorText err)
  BrokerApprovalExpired _ -> failure "approval_expired" (brokerStoreErrorText err)
  BrokerInvalidSnapshot _ -> failure "invalid_snapshot" (brokerStoreErrorText err)
  BrokerInvalidApproval _ -> failure "invalid_approval" (brokerStoreErrorText err)
  BrokerStoreOpenError _ -> failure "broker_unavailable" "broker database is unavailable"
  BrokerStoreQueryError _ -> failure "broker_unavailable" "broker database operation failed"
  BrokerStoreDecodeError _ -> failure "broker_unavailable" "broker metadata is invalid"

failPreparation :: BrokerConfig -> PublicationRecord -> Text -> IO ()
failPreparation config record code = do
  now <- brokerNow (brokerActions config)
  _ <-
    markPublicationPreparationFailed
      (brokerStore config)
      now
      (publicationOperationId record)
      (publicationPreparationGeneration record)
      (preparationFailureCode code)
  pure ()

preparationWorker :: BrokerConfig -> IO ()
preparationWorker config = loop
  where
    loop = do
      result <- listAllPublications (brokerStore config)
      case result of
        Left _ -> pure ()
        Right records -> mapM_ prepareOne [record | record <- records, publicationState record == PublicationCommitPending]
      threadDelay 100000
      loop

    prepareOne record = do
      outcome <-
        try (brokerPrepareCommit (brokerActions config) record) :: IO (Either SomeException (Either Text ()))
      case outcome of
        Left exception ->
          case fromException exception :: Maybe SomeAsyncException of
            Just _ -> throwIO exception
            Nothing -> failPreparation config record "commit_failed"
        Right (Right ()) -> pure ()
        Right (Left code) -> failPreparation config record code

bindingValue :: RepositoryBinding -> Value
bindingValue binding =
  object
    [ "task_id" .= taskIdText (bindingTaskId binding)
    , "repository_url" .= bindingRepositoryUrl binding
    , "repository_id" .= bindingRepositoryId binding
    , "owner_id" .= bindingOwnerId binding
    , "owner_login" .= bindingOwnerLogin binding
    , "repository_name" .= bindingRepositoryName binding
    , "installation_id" .= bindingInstallationId binding
    , "capability" .= capabilityText (bindingCapability binding)
    , "default_branch" .= bindingDefaultBranch binding
    , "created_at" .= formatTimeValue (bindingCreatedAt binding)
    , "updated_at" .= formatTimeValue (bindingUpdatedAt binding)
    ]

publicationValue :: PublicationRecord -> Value
publicationValue record =
  object
    [ "operation_id" .= publicationOperationId record
    , "task_id" .= taskIdText (publicationTaskId record)
    , "attempt_id" .= attemptIdText (publicationAttemptId record)
    , "repository_id" .= publicationRepositoryId record
    , "installation_id" .= publicationInstallationId record
    , "branch" .= publicationBranch record
    , "base_ref" .= publicationBaseRef record
    , "base_sha" .= publicationBaseSha record
    , "parent_sha" .= publicationParentSha record
    , "merge_base_sha" .= publicationMergeBaseSha record
    , "expected_old_sha" .= publicationExpectedOldSha record
    , "snapshot_digest" .= publicationSnapshotDigest record
    , "payload_digest" .= publicationPayloadDigest record
    , "revision" .= publicationRevision record
    , "preparation_generation" .= publicationPreparationGeneration record
    , "inclusion_manifest" .= publicationInclusionManifest record
    , "state" .= publicationStateToText (publicationState record)
    , "pr_id" .= publicationPullRequestId record
    , "pr_number" .= publicationPullRequestNumber record
    , "commit_sha" .= publicationCommitSha record
    , "tree_sha" .= publicationTreeSha record
    , "operator_uid" .= publicationOperatorUid record
    , "requested_at" .= formatTimeValue (publicationRequestedAt record)
    , "snapshot_at" .= fmap formatTimeValue (publicationSnapshotAt record)
    , "approved_at" .= fmap formatTimeValue (publicationApprovedAt record)
    , "rejected_at" .= fmap formatTimeValue (publicationRejectedAt record)
    , "consumed_at" .= fmap formatTimeValue (publicationConsumedAt record)
    , "expires_at" .= fmap formatTimeValue (publicationExpiresAt record)
    , "error_code" .= publicationErrorCode record
    ]

formatTimeValue :: UTCTime -> Text
formatTimeValue = T.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S%QZ"

capabilityText :: RepositoryCapability -> Text
capabilityText capability = case capability of
  RepositoryEditable -> "editable"
  RepositoryReadOnly -> "read_only"

-- Server implementation ------------------------------------------------------

data ListenerSpec = ListenerSpec
  { listenerPath :: FilePath
  , listenerAllowedUid :: CUInt
  , listenerOwner :: Maybe (CUid, CGid)
  }

prepareListeners :: BrokerConfig -> IO (Either String [(Socket, ListenerSpec)])
prepareListeners config = do
  if brokerMode config == GitHubAppMode && brokerRequestSocketPath config == brokerOperatorSocketPath config
    then pure (Left "request and operator sockets must be distinct")
    else do
      if brokerRequireProtectedDirectory config
        then do
          checked <- checkProtectedDirectory (brokerRequestSocketPath config)
          case checked of
            Left err -> pure (Left err)
            Right () -> bindAll config
        else bindAll config
  where
    bindAll cfg = do
      let requestListener =
            ListenerSpec (brokerRequestSocketPath cfg) (brokerRequestAllowedUid cfg) (brokerRequestSocketOwner cfg)
          operatorListener =
            ListenerSpec (brokerOperatorSocketPath cfg) (brokerOperatorAllowedUid cfg) (brokerOperatorSocketOwner cfg)
          specs =
            requestListener
              : [operatorListener | brokerMode cfg == GitHubAppMode]
      results <- mapM bindListener specs
      pure (sequence results)

bindListener :: ListenerSpec -> IO (Either String (Socket, ListenerSpec))
bindListener spec = do
  prepared <- prepareSocketPath spec
  case prepared of
    Left err -> pure (Left err)
    Right () -> do
      listener <- socket AF_UNIX Stream defaultProtocol
      bound <-
        try
          ( bracket
              (setFileCreationMask 0o077)
              (\previousMask -> void (setFileCreationMask previousMask))
              (\_ -> bind listener (SockAddrUnix (listenerPath spec)))
          ) :: IO (Either IOException ())
      case bound of
        Left err -> do
          close listener
          pure (Left ("cannot bind broker socket: " ++ show err))
        Right () -> do
          protected <-
            try
              (do
                case listenerOwner spec of
                  Nothing -> pure ()
                  Just (uid, gid) -> setOwnerAndGroup (listenerPath spec) uid gid
                setFileMode (listenerPath spec) 0o660
              ) :: IO (Either IOException ())
          case protected of
            Left err -> do
              close listener
              removeSocket spec
              pure (Left ("cannot protect broker socket: " ++ show err))
            Right () -> do
              listen listener (max 1 (1 + 16))
              pure (Right (listener, spec))

prepareSocketPath :: ListenerSpec -> IO (Either String ())
prepareSocketPath spec = do
  existing <- try (getFileStatus (listenerPath spec)) :: IO (Either IOException FileStatus)
  case existing of
    Left err
      | isDoesNotExistError err -> pure (Right ())
      | otherwise -> pure (Left ("cannot inspect broker socket: " ++ show err))
    Right status
      | fileMode status .&. 0o170000 /= 0o140000 -> pure (Left "broker socket path is not a socket")
      | otherwise -> probeSocket (listenerPath spec) >> pure (Right ())

probeSocket :: FilePath -> IO ()
probeSocket path = go (20 :: Int)
  where
    go 0 = ioError (userError "broker socket is already in use")
    go remaining =
      bracket (socket AF_UNIX Stream defaultProtocol) close $ \probe -> do
        connected <- try (connect probe (SockAddrUnix path)) :: IO (Either IOException ())
        case connected of
          Right () -> threadDelay 50000 >> go (remaining - 1)
          Left _ -> removeSocketPath path

checkProtectedDirectory :: FilePath -> IO (Either String ())
checkProtectedDirectory socketPath = do
  statusResult <- try (getFileStatus (takeDirectory socketPath)) :: IO (Either IOException System.Posix.Files.FileStatus)
  effectiveUid <- fromIntegral <$> getEffectiveUserID
  pure $ case statusResult of
    Left err -> Left ("cannot inspect broker socket directory: " ++ show err)
    Right status
      | fileOwner status /= 0 && fromIntegral (fileOwner status) /= effectiveUid ->
          Left "broker socket directory must be owned by root or the broker user"
      | fileMode status .&. 0o022 /= 0 ->
          Left "broker socket directory must not be group or world writable"
      | otherwise -> Right ()

removeSocket :: ListenerSpec -> IO ()
removeSocket spec = removeSocketPath (listenerPath spec)

removeSocketPath :: FilePath -> IO ()
removeSocketPath path =
  (removeFile path `catch` (\(_ :: IOException) -> pure ()))

startGitHubBroker :: BrokerConfig -> IO (Either String RunningBroker)
startGitHubBroker config = do
  listenersResult <- prepareListeners config
  case listenersResult of
    Left err -> pure (Left err)
    Right listeners -> do
      workers <- newTVarIO Map.empty
      slots <- newQSem (max 1 (brokerMaxConnections config))
      let startListener (listener, spec) = do
            threadId <-
              forkIO $
                serveListener config workers slots listener spec
                  `finally` close listener
            pure threadId
      threads <- mapM startListener listeners
      preparationWorkerHandle <-
        if brokerMode config == GitHubAppMode
          then do
            done <- newEmptyMVar
            threadId <- forkFinally (preparationWorker config) (\_ -> putMVar done ())
            pure (Just (threadId, done))
          else pure Nothing
      pure
        ( Right
            RunningBroker
              { brokerListenerThreads = threads
              , brokerWorkerThreads = workers
              , brokerSocketsToRemove = map (listenerPath . snd) listeners
              , brokerPreparationWorker = preparationWorkerHandle
              , brokerStopAction = do
                  case preparationWorkerHandle of
                    Nothing -> pure ()
                    Just (threadId, done) -> killThread threadId >> takeMVar done
                  mapM_ killThread threads
                  current <- readTVarIO workers
                  mapM_ killThread (Map.keys current)
                  mapM_ removeSocketPath (map (listenerPath . snd) listeners)
              }
        )

stopGitHubBroker :: RunningBroker -> IO ()
stopGitHubBroker = brokerStopAction

serveListener :: BrokerConfig -> TVar (Map ThreadId ()) -> QSem -> Socket -> ListenerSpec -> IO ()
serveListener config workers slots listener spec = loop
  where
    loop = do
      waitQSem slots
      accepted <- try (accept listener) :: IO (Either IOException (Socket, SockAddr))
      case accepted of
        Left err
          | isResourceVanishedError err -> signalQSem slots >> threadDelay 10000 >> loop
          | otherwise -> signalQSem slots >> pure ()
        Right (connection, _) -> do
          threadIdRef <- newEmptyMVar
          threadId <-
            forkFinally
              (serveConnectionMux config spec connection `finally` close connection)
              (\_ -> do
                 workerId <- readMVar threadIdRef
                 signalQSem slots
                 atomically (modifyTVar' workers (Map.delete workerId)))
              `onException` (close connection >> signalQSem slots)
          putMVar threadIdRef threadId
          atomically (modifyTVar' workers (Map.insert threadId ()))
          loop

serveConnectionMux :: BrokerConfig -> ListenerSpec -> Socket -> IO ()
serveConnectionMux config spec connection = do
  peer <- getPeerCredential connection
  case peer of
    (_, Just uid, _) | uid == listenerAllowedUid spec -> do
      received <- timeout (brokerRequestTimeoutMicros config) (readBrokerLine (brokerMaxMessageBytes config) connection)
      case received of
        Nothing -> pure ()
        Just Nothing -> pure ()
        Just (Just bytes) ->
          case listenerPath spec == brokerRequestSocketPath config of
            True -> serveRequestBytes config connection bytes
            False -> serveOperatorBytes config (fromIntegral uid) connection bytes
    _ -> pure ()

serveRequestBytes :: BrokerConfig -> Socket -> BS.ByteString -> IO ()
serveRequestBytes config connection bytes =
  case eitherDecodeStrict' bytes of
    Left _ -> sendResponse connection (failure "invalid_request" "request is not valid JSON")
    Right request -> do
      response <- timeout (brokerRequestTimeoutMicros config) (handleBrokerRequest config request)
      sendResponse connection (maybe (failure "timeout" "broker request timed out") id response)

serveOperatorBytes :: BrokerConfig -> Integer -> Socket -> BS.ByteString -> IO ()
serveOperatorBytes config operatorUid connection bytes =
  case eitherDecodeStrict' bytes of
    Left _ -> sendResponse connection (failure "invalid_request" "request is not valid JSON")
    Right request -> do
      response <- timeout (brokerRequestTimeoutMicros config) (handleOperatorRequest config operatorUid request)
      sendResponse connection (maybe (failure "timeout" "operator request timed out") id response)

sendResponse :: Socket -> BrokerResponse -> IO ()
sendResponse connection response =
  void (timeout 1000000 (NSB.sendAll connection (BL.toStrict (encode response) <> "\n")))

readBrokerLine :: Int -> Socket -> IO (Maybe BS.ByteString)
readBrokerLine maxBytes connection = go BS.empty
  where
    go accumulated = do
      chunk <- NSB.recv connection 4096
      if BS.null chunk
        then pure Nothing
        else
          let combined = accumulated <> chunk
              (line, rest) = BS.break (== 10) combined
           in if BS.length line > maxBytes || BS.length combined > maxBytes + 1
                then pure Nothing
                else
                  if BS.null rest
                    then go combined
                    else pure (Just line)

sendBrokerRequest :: FilePath -> BrokerRequest -> IO (Either String BrokerResponse)
sendBrokerRequest path request = sendLine path (encode request)

sendOperatorRequest :: FilePath -> BrokerOperatorRequest -> IO (Either String BrokerResponse)
sendOperatorRequest path request = sendLine path (encode request)

sendLine :: FilePath -> BL.ByteString -> IO (Either String BrokerResponse)
sendLine path body = do
  result <-
    try
      ( bracket (socket AF_UNIX Stream defaultProtocol) close $ \connection -> do
          connect connection (SockAddrUnix path)
          NSB.sendAll connection (BL.toStrict body <> "\n")
          readClientLine connection BS.empty
      ) :: IO (Either IOException BS.ByteString)
  pure $ case result of
    Left err -> Left (show err)
    Right bytes -> case eitherDecodeStrict' bytes of
      Left err -> Left ("invalid broker response: " ++ err)
      Right response -> Right response

readClientLine :: Socket -> BS.ByteString -> IO BS.ByteString
readClientLine connection accumulated
  | BS.length accumulated > 65536 = ioError (userError "broker response too large")
  | otherwise = do
      chunk <- NSB.recv connection 4096
      if BS.null chunk
        then pure accumulated
        else
          let combined = accumulated <> chunk
           in case BS.elemIndex 10 combined of
                Just index -> pure (BS.take index combined)
                Nothing -> readClientLine connection combined
