{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Concurrent.MVar (newEmptyMVar, takeMVar, tryPutMVar)
import Control.Exception (IOException, bracket, finally, try)
import Control.Monad (void)
import Data.Aeson (FromJSON (..), eitherDecodeStrict', withObject, (.:))
import Data.Char (isDigit, isSpace)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock (UTCTime, getCurrentTime)
import InnerLoop.GitHub (AllowedInstallation (..), RepositoryCapability (..), RepositoryResolution (..), parseRepositoryUrl)
import InnerLoop.GitHub.Broker
import InnerLoop.GitHub.BrokerStore
import InnerLoop.GitHub.Checkout (checkoutHeadSha, cloneRepositoryCheckout)
import InnerLoop.GitHub.Snapshot (collectBaseFiles, listNewWorkspacePaths, snapshotErrorText)
import InnerLoop.Types (MergeExecutionResult (..), PullRequestMergeTarget (..), PullRequestUpdateReconciliationResult, TaskPullRequestBinding (..), taskIdText)
import InnerLoop.GitHub.WorkspaceState (BaseManifest (..), loadBaseManifest, saveBaseManifest)
import InnerLoop.GitHub.Client (githubClientErrorCode, mintRepositoryToken, resolvePublicRepository, resolveRepository)
import InnerLoop.GitHub.Process (GitHubProcessConfig (..), newGitHubProcessClient)
import InnerLoop.GitHub.BrokerRuntime (prepareProductionCommit, productionPublicationOps, productionRecoveryOps)
import InnerLoop.GitHub.Gateway (GitHubGatewayConfig (..), gatewayClonePullRequest, gatewayCloneRepository, gatewayExecutePullRequestMerge, gatewayInspectPullRequest, gatewayPullRequestCi, gatewayReconcilePullRequestMerge, gatewayResolveRepositoryWithPublication, gatewayVerifyPullRequestMerge, validateGitHubGatewayConfig)
import InnerLoop.GitHub.GatewayPublication (gatewayPrepareCommit, gatewayPublicationOps, gatewayRecoveryOps)
import InnerLoop.GitHub.GatewayPullRequestUpdate (executePullRequestUpdate, preparePullRequestUpdate, reconcilePullRequestUpdateViaGateway)
import InnerLoop.GitHub.Publication (executeApprovedPublication, preparationFailureCode, preparePublicationSnapshot, recoverBrokerPublications, recoverInterruptedCaptures)
import InnerLoop.GitHub.SnapshotProvider (prepareSnapshotProvider)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.Environment (getEnvironment, lookupEnv)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Posix.Files (FileStatus, getFileStatus, isRegularFile, setFileMode)
import System.Posix.Signals (Handler (Catch), installHandler, sigINT, sigTERM)
import Text.Read (readMaybe)

data AllowedInstallationJson = AllowedInstallationJson
  { allowedJsonInstallationId :: Integer
  , allowedJsonAccountId :: Integer
  , allowedJsonAccountLogin :: Text
  }

instance FromJSON AllowedInstallationJson where
  parseJSON = withObject "AllowedInstallation" $ \objectValue ->
    AllowedInstallationJson
      <$> objectValue .: "installation_id"
      <*> objectValue .: "account_id"
      <*> objectValue .: "account_login"

data BrokerAppConfig = BrokerAppConfig
  { configBrokerMode :: BrokerMode
  , configDatabasePath :: FilePath
  , configRequestSocketPath :: FilePath
  , configOperatorSocketPath :: FilePath
  , configRequestUid :: Integer
  , configOperatorUid :: Integer
  , configAppId :: Integer
  , configAllowedInstallations :: Set AllowedInstallation
  , configApiBaseUrl :: Text
  , configCurlPath :: FilePath
  , configOpenSSLPath :: FilePath
  , configPrivateKeyPath :: Maybe FilePath
  , configGatewayConfig :: Maybe GitHubGatewayConfig
  , configGatewayPublicationRepositoryIds :: Set Integer
  , configCheckoutRoot :: FilePath
  , configStateRoot :: FilePath
  }

main :: IO ()
main = do
  configResult <- loadConfig
  config <- either die pure configResult
  storeResult <- openBrokerStore (configDatabasePath config)
  store <- either (die . T.unpack . brokerStoreErrorText) pure storeResult
  createDirectoryIfMissing True (configStateRoot config </> "audit")
  _ <- setFileMode (configStateRoot config </> "audit") 0o700
  bracket (pure store) closeBrokerStore $ \brokerStoreHandle -> do
    client <-
      newGitHubProcessClient
        GitHubProcessConfig
          { processAppId = configAppId config
          , processPrivateKeyPath = configPrivateKeyPath config
          , processApiBaseUrl = configApiBaseUrl config
          , processAllowedInstallations = configAllowedInstallations config
          , processCurlPath = configCurlPath config
          , processOpenSSLPath = configOpenSSLPath config
          }
    let captureBaseManifest tid = do
          let target = configCheckoutRoot config </> T.unpack (taskIdText tid)
          headResult <- checkoutHeadSha "git" (configCheckoutRoot config) tid
          case headResult of
            Left code -> pure (Left code)
            Right baseSha -> do
              collected <- collectBaseFiles target
              case collected of
                Left err -> pure (Left ("base_manifest_failed:" <> snapshotErrorText err))
                Right files -> do
                  now <- getCurrentTime
                  saved <-
                    saveBaseManifest
                      (configStateRoot config)
                      BaseManifest
                        { manifestTaskId = tid
                        , manifestBaseSha = baseSha
                        , manifestCapturedAt = now
                        , manifestFiles = files
                        }
                  pure (either Left Right saved)

        brokerModeValue = configBrokerMode config
        gatewayConfigForMode = configGatewayConfig config
        resolveForMode repositoryUrl =
          case brokerModeValue of
            PublicReadOnlyMode -> fmap (either (Left . githubClientErrorCode) Right) (resolvePublicRepository client repositoryUrl)
            GitHubAppMode -> fmap (either (Left . githubClientErrorCode) Right) (resolveRepository client repositoryUrl)
            GatewayPublicationMode -> case gatewayConfigForMode of
              Just gatewayConfig ->
                gatewayResolveRepositoryWithPublication
                  gatewayConfig
                  (configGatewayPublicationRepositoryIds config)
                  repositoryUrl
              Nothing -> pure (Left "github_unavailable")
        gatewayCheckout tid binding =
          case (gatewayConfigForMode, parseRepositoryUrl (bindingRepositoryUrl binding)) of
            (Just gatewayConfig, Right parsed) -> do
              cloned <- case bindingPullRequest binding of
                Nothing -> gatewayCloneRepository gatewayConfig (configCheckoutRoot config) tid parsed
                Just pullRequest ->
                  gatewayClonePullRequest
                    gatewayConfig
                    (configCheckoutRoot config)
                    tid
                    parsed
                    (taskPullRequestNumber pullRequest)
                    (taskPullRequestHeadSha pullRequest)
              case cloned of
                Left code -> pure (Left code)
                Right () -> captureBaseManifest tid
            _ -> pure (Left "github_checkout_unavailable")
        brokerConfig =
          BrokerConfig
            { brokerStore = brokerStoreHandle
            , brokerRequestSocketPath = configRequestSocketPath config
            , brokerOperatorSocketPath = configOperatorSocketPath config
            , brokerRequestAllowedUid = fromIntegral (configRequestUid config)
            , brokerOperatorAllowedUid = fromIntegral (configOperatorUid config)
            , brokerRequestSocketOwner = Nothing
            , brokerOperatorSocketOwner = Nothing
            , brokerRequireProtectedDirectory = True
            , brokerMaxConnections = 16
            , brokerRequestTimeoutMicros = 30 * 1000000
            , brokerMaxMessageBytes = 65536
            , brokerMode = brokerModeValue
            , brokerActions =
                BrokerActions
                  { brokerResolveRepository = \_ repositoryUrl -> resolveForMode repositoryUrl
                  , brokerResolvePullRequest = \_ repositoryUrl pullRequestNumber ->
                      case (brokerModeValue, gatewayConfigForMode) of
                        (GatewayPublicationMode, Just gatewayConfig) -> do
                          resolved <- resolveForMode repositoryUrl
                          case resolved of
                            Left code -> pure (Left code)
                            Right resolution -> do
                              inspected <-
                                gatewayInspectPullRequest
                                  gatewayConfig
                                  repositoryUrl
                                  (resolvedRepositoryId resolution)
                                  pullRequestNumber
                              pure $ case inspected of
                                Left code -> Left code
                                Right pullRequest -> Right (resolution, pullRequest)
                        _ -> pure (Left "pull_request_unavailable")
                  , brokerPullRequestCi = \binding ->
                      case (brokerModeValue, gatewayConfigForMode, parseRepositoryUrl (bindingRepositoryUrl binding), bindingPullRequest binding) of
                        (GatewayPublicationMode, Just gatewayConfig, Right repositoryUrl, Just pullRequest) ->
                          gatewayPullRequestCi
                            gatewayConfig
                            repositoryUrl
                            (bindingRepositoryId binding)
                            (taskPullRequestNumber pullRequest)
                            (taskPullRequestHeadSha pullRequest)
                        _ -> pure (Left "pull_request_unavailable")
                  , brokerVerifyMerge = \target ->
                      case (brokerModeValue, gatewayConfigForMode) of
                        (GatewayPublicationMode, Just gatewayConfig) -> gatewayVerifyPullRequestMerge gatewayConfig target
                        _ -> pure (Left "pull_request_merge_unavailable")
                  , brokerExecuteMerge = \record -> do
                      bindingResult <- getBinding brokerStoreHandle (mergeTaskId record)
                      case (bindingResult, brokerModeValue, gatewayConfigForMode) of
                        (Right (Just binding), GatewayPublicationMode, Just gatewayConfig)
                          | bindingRepositoryId binding == mergeRepositoryId record
                              && bindingCapability binding == RepositoryReadOnly
                              && case bindingPullRequest binding of
                                Just pullRequest ->
                                  taskPullRequestNumber pullRequest == mergePullRequestNumber record
                                    && taskPullRequestId pullRequest == mergePullRequestId record
                                    && taskPullRequestHeadRepositoryId pullRequest == mergeHeadRepositoryId record
                                    && taskPullRequestHeadSha pullRequest == mergeHeadSha record
                                    && taskPullRequestBaseRef pullRequest == mergeBaseRef record
                                    && taskPullRequestBaseSha pullRequest == mergeBaseSha record
                                Nothing -> False ->
                            do
                              let target =
                                    PullRequestMergeTarget
                                      { mergeTargetRepositoryId = mergeRepositoryId record
                                      , mergeTargetPullRequestNumber = mergePullRequestNumber record
                                      , mergeTargetPullRequestId = mergePullRequestId record
                                      , mergeTargetHeadRepositoryId = mergeHeadRepositoryId record
                                      , mergeTargetHeadSha = mergeHeadSha record
                                      , mergeTargetBaseRef = mergeBaseRef record
                                      , mergeTargetBaseSha = mergeBaseSha record
                                      , mergeTargetMethod = mergeMethod record
                                      }
                              result <-
                                gatewayExecutePullRequestMerge
                                  gatewayConfig
                                  (mergeOperationId record)
                                  (mergePolicyDigest record)
                                  target
                              pure $ case result of
                                Left code -> Right (MergeExecutionDenied code)
                                Right outcome -> Right outcome
                        _ -> pure (Right (MergeExecutionDenied "pull_request_changed"))
                  , brokerReconcileMerge = \record ->
                      case (brokerModeValue, gatewayConfigForMode) of
                        (GatewayPublicationMode, Just gatewayConfig) ->
                          gatewayReconcilePullRequestMerge
                            gatewayConfig
                            (mergeOperationId record)
                            (mergeRepositoryId record)
                            (mergePullRequestNumber record)
                        _ -> pure (Left "pull_request_merge_unavailable")
                  , brokerPreparePullRequestUpdate = \_tid record binding ->
                      case (brokerModeValue, gatewayConfigForMode) of
                        (GatewayPublicationMode, Just gatewayConfig) ->
                          preparePullRequestUpdate
                            gatewayConfig
                            (configStateRoot config)
                            (configCheckoutRoot config)
                            binding
                            record
                        _ -> pure (Left "pull_request_update_unavailable")
                  , brokerExecutePullRequestUpdate = \record ->
                      case (brokerModeValue, gatewayConfigForMode) of
                        (GatewayPublicationMode, Just gatewayConfig) -> do
                          bindingResult <- getBinding brokerStoreHandle (pruTaskId record)
                          case bindingResult of
                            Right (Just binding)
                              | bindingRepositoryId binding == pruRepositoryId record
                                  && bindingCapability binding == RepositoryReadOnly
                                  && case bindingPullRequest binding of
                                    Just pullRequest ->
                                      taskPullRequestNumber pullRequest == pruPullRequestNumber record
                                        && taskPullRequestId pullRequest == pruPullRequestId record
                                        && taskPullRequestHeadRepositoryId pullRequest == pruHeadRepositoryId record
                                        && taskPullRequestHeadRef pullRequest == pruHeadRef record
                                        && taskPullRequestHeadSha pullRequest == pruExpectedHeadSha record
                                        && taskPullRequestBaseRef pullRequest == pruBaseRef record
                                        && taskPullRequestBaseSha pullRequest == pruBaseSha record
                                    Nothing -> False ->
                                  executePullRequestUpdate
                                    gatewayConfig
                                    (configStateRoot config)
                                    (configCheckoutRoot config)
                                    record
                            _ -> pure (Left "pull_request_changed")
                        _ -> pure (Left "pull_request_update_unavailable")
                  , brokerReconcilePullRequestUpdate = \record ->
                      case (brokerModeValue, gatewayConfigForMode) of
                        (GatewayPublicationMode, Just gatewayConfig) ->
                          reconcilePullRequestUpdateViaGateway gatewayConfig record
                        _ -> pure (Left "pull_request_update_unavailable")
                  , brokerCheckoutRepository = \tid binding ->
                      case (brokerModeValue, bindingCapability binding, bindingInstallationId binding) of
                        (PublicReadOnlyMode, RepositoryEditable, _) -> pure (Left "repository_not_editable")
                        (GatewayPublicationMode, _, _) -> gatewayCheckout tid binding
                        (_, RepositoryReadOnly, _) -> do
                          cloned <- cloneRepositoryCheckout "git" (configCheckoutRoot config) tid (bindingRepositoryUrl binding) Nothing
                          case cloned of
                            Left code -> pure (Left code)
                            Right () -> captureBaseManifest tid
                        (GitHubAppMode, RepositoryEditable, Just installation) -> do
                          tokenResult <- mintRepositoryToken client installation (bindingRepositoryName binding)
                          case tokenResult of
                            Left err -> pure (Left (githubClientErrorCode err))
                            Right token -> do
                              cloned <- cloneRepositoryCheckout "git" (configCheckoutRoot config) tid (bindingRepositoryUrl binding) (Just token)
                              case cloned of
                                Left code -> pure (Left code)
                                Right () -> captureBaseManifest tid
                        _ -> pure (Left "github_checkout_unavailable")
                  , brokerNow = getCurrentTime
                  , brokerExecutePublication = case brokerModeValue of
                      PublicReadOnlyMode -> \_ -> pure (Left "publication_unavailable")
                      GitHubAppMode -> \record -> do
                        ops <- productionPublicationOps brokerStoreHandle client (configStateRoot config) (configAppId config)
                        result <- executeApprovedPublication brokerStoreHandle ops (publicationOperationId record)
                        pure (either Left (const (Right ())) result)
                      GatewayPublicationMode -> \record ->
                        case gatewayConfigForMode of
                          Nothing -> pure (Left "github_unavailable")
                          Just gatewayConfig -> do
                            ops <- gatewayPublicationOps brokerStoreHandle gatewayConfig (configStateRoot config)
                            result <- executeApprovedPublication brokerStoreHandle ops (publicationOperationId record)
                            pure (either Left (const (Right ())) result)
                  , brokerRevalidateRepository = \binding ->
                      case parseRepositoryUrl (bindingRepositoryUrl binding) of
                        Left _ -> pure (Left "invalid_repository_url")
                        Right url -> do
                          resolved <- resolveForMode url
                          case resolved of
                            Left err -> pure (Left err)
                            Right resolution -> do
                              let identityMatches =
                                    resolvedRepositoryId resolution == bindingRepositoryId binding
                                      && resolvedRepositoryOwnerId resolution == bindingOwnerId binding
                                      && resolvedRepositoryOwnerLogin resolution == bindingOwnerLogin binding
                                      && resolvedRepositoryName resolution == bindingRepositoryName binding
                                      && resolvedRepositoryDefaultBranch resolution == bindingDefaultBranch binding
                                  capabilityMatches =
                                    case bindingPullRequest binding of
                                      Just _ -> bindingCapability binding == RepositoryReadOnly
                                      Nothing ->
                                        resolvedRepositoryInstallationId resolution == bindingInstallationId binding
                                          && resolvedRepositoryCapability resolution == bindingCapability binding
                              if not (identityMatches && capabilityMatches)
                                then pure (Left "repository_identity_changed")
                                else case bindingPullRequest binding of
                                  Nothing -> pure (Right ())
                                  Just pullRequest ->
                                    case (brokerModeValue, gatewayConfigForMode) of
                                      (GatewayPublicationMode, Just gatewayConfig) -> do
                                        inspected <-
                                          gatewayInspectPullRequest
                                            gatewayConfig
                                            url
                                            (resolvedRepositoryId resolution)
                                            (taskPullRequestNumber pullRequest)
                                        pure $ case inspected of
                                          Left code -> Left code
                                          Right current
                                            | current == pullRequest -> Right ()
                                            | otherwise -> Left "pull_request_changed"
                                      _ -> pure (Left "pull_request_unavailable")
                  , brokerListNewWorkspaceFiles = \tid -> do
                      manifestResult <- loadBaseManifest (configStateRoot config) tid
                      case manifestResult of
                        Left err -> pure (Left err)
                        Right manifest -> do
                          discovered <-
                            listNewWorkspacePaths
                              (configCheckoutRoot config </> T.unpack (taskIdText tid))
                              (manifestFiles manifest)
                          pure $ case discovered of
                            Left err -> Left ("snapshot_failed:" <> snapshotErrorText err)
                            Right paths -> Right paths
                  , brokerPreparePublication = case brokerModeValue of
                      PublicReadOnlyMode -> \_ -> pure (Left "repository_not_editable")
                      _ -> prepareCapture
                  , brokerPrepareCommit = case brokerModeValue of
                      PublicReadOnlyMode -> \_ -> pure (Left "publication_unavailable")
                      GitHubAppMode -> \record -> do
                        now <- getCurrentTime
                        case publicationExpiresAt record of
                          Just expiresAt | now >= expiresAt -> pure (Left "approval_expired")
                          _ -> do
                            bindingResult <- getBinding brokerStoreHandle (publicationTaskId record)
                            case bindingResult of
                              Left err -> pure (Left (brokerStoreErrorText err))
                              Right Nothing -> pure (Left "binding_missing")
                              Right (Just binding) -> prepareProductionCommit brokerStoreHandle client (configStateRoot config) record binding
                      GatewayPublicationMode -> \record -> do
                        now <- getCurrentTime
                        case publicationExpiresAt record of
                          Just expiresAt | now >= expiresAt -> pure (Left "approval_expired")
                          _ -> do
                            bindingResult <- getBinding brokerStoreHandle (publicationTaskId record)
                            case (bindingResult, gatewayConfigForMode) of
                              (Left err, _) -> pure (Left (brokerStoreErrorText err))
                              (Right Nothing, _) -> pure (Left "binding_missing")
                              (Right (Just _), Nothing) -> pure (Left "github_unavailable")
                              (Right (Just binding), Just gatewayConfig) ->
                                gatewayPrepareCommit brokerStoreHandle gatewayConfig (configStateRoot config) record binding
                  }
            }
        prepareCapture record = do
          now <- getCurrentTime
          bindingResult <- getBinding brokerStoreHandle (publicationTaskId record)
          case bindingResult of
            Left err -> pure (Left (brokerStoreErrorText err))
            Right Nothing -> pure (Left "binding_missing")
            Right (Just _) -> do
              result <-
                preparePublicationSnapshot
                  brokerStoreHandle
                  (\publication bindingValue ->
                    prepareSnapshotProvider
                      brokerStoreHandle
                      (configStateRoot config)
                      (configCheckoutRoot config)
                      (configStateRoot config </> "snapshots")
                      (3600 :: Integer)
                      now
                      publication
                      bindingValue
                      (Set.fromList (publicationInclusionManifest publication)))
                  (publicationOperationId record)
              pure (either (Left . preparationFailureCode) (const (Right ())) result)
    startupNow <- getCurrentTime
    interrupted <- recoverInterruptedCaptures brokerStoreHandle startupNow
    either (die . T.unpack) pure interrupted
    recoveryOps <-
      case (configBrokerMode config, configGatewayConfig config) of
        (GatewayPublicationMode, Just gatewayConfig) -> gatewayRecoveryOps gatewayConfig (configStateRoot config)
        (GatewayPublicationMode, Nothing) -> die "gateway publication mode requires gateway configuration"
        _ -> productionRecoveryOps client (configStateRoot config)
    recovered <- recoverBrokerPublications brokerStoreHandle recoveryOps
    either (die . T.unpack) pure recovered
    started <- startGitHubBroker brokerConfig
    case started of
      Left err -> die err
      Right running -> do
        stopSignal <- newEmptyMVar
        let requestStop = void (tryPutMVar stopSignal ())
        void (installHandler sigTERM (Catch requestStop) Nothing)
        void (installHandler sigINT (Catch requestStop) Nothing)
        takeMVar stopSignal `finally` stopGitHubBroker running

loadConfig :: IO (Either String BrokerAppConfig)
loadConfig = do
  env <- getEnvironment
  case parseConfigEnv env of
    Left err -> pure (Left err)
    Right config -> case configPrivateKeyPath config of
      Nothing -> pure (Right config)
      Just privateKeyPath -> do
        exists <- doesFileExist privateKeyPath
        if not exists
          then pure (Left ("GitHub App private key not found: " <> privateKeyPath))
          else do
            statusResult <- try (getFileStatus privateKeyPath) :: IO (Either IOException FileStatus)
            pure $ case statusResult of
              Left err -> Left ("cannot inspect GitHub App private key: " ++ show err)
              Right status
                | isRegularFile status -> Right config
                | otherwise -> Left "GitHub App private key must be a regular file"

brokerModeFromEnv :: [(String, String)] -> Either String BrokerMode
brokerModeFromEnv env =
  case lookup "INNER_LOOP_GITHUB_BROKER_MODE" env of
    Nothing -> Right GitHubAppMode
    Just "github-app" -> Right GitHubAppMode
    Just "public-read-only" -> Right PublicReadOnlyMode
    Just "gateway-publication" -> Right GatewayPublicationMode
    Just _ -> Left "INNER_LOOP_GITHUB_BROKER_MODE must be github-app, public-read-only, or gateway-publication"

parseConfigEnv :: [(String, String)] -> Either String BrokerAppConfig
parseConfigEnv env = do
  mode <- brokerModeFromEnv env
  databasePath <- requireNonEmpty env "INNER_LOOP_GITHUB_BROKER_DB"
  requestSocketPath <- requireAbsolutePath env "INNER_LOOP_GITHUB_REQUEST_SOCKET"
  requestUid <- requirePositiveInteger env "INNER_LOOP_GITHUB_REQUEST_UID"
  apiBase <- maybe (Right "https://api.github.com") validateApiBase (lookup "INNER_LOOP_GITHUB_API_BASE_URL" env)
  let curlPath = maybe "curl" id (lookup "INNER_LOOP_GITHUB_CURL" env)
      openSSLPath = maybe "openssl" id (lookup "INNER_LOOP_GITHUB_OPENSSL" env)
  if null curlPath || null openSSLPath
    then Left "curl and openssl paths must not be empty"
    else Right ()
  checkoutRoot <- requireAbsolutePath env "INNER_LOOP_GITHUB_CHECKOUT_ROOT"
  stateRoot <- requireAbsolutePath env "INNER_LOOP_GITHUB_STATE_ROOT"
  case mode of
    GitHubAppMode -> do
      operatorSocketPath <- requireAbsolutePath env "INNER_LOOP_GITHUB_OPERATOR_SOCKET"
      operatorUid <- requirePositiveIntegerAllowZero env "INNER_LOOP_GITHUB_OPERATOR_UID"
      if requestUid == operatorUid
        then Left "request and operator UIDs must be distinct"
        else Right ()
      appId <- requirePositiveInteger env "INNER_LOOP_GITHUB_APP_ID"
      allowedJson <- requireNonEmpty env "INNER_LOOP_GITHUB_ALLOWED_INSTALLATIONS"
      allowedEntries <-
        case eitherDecodeStrict' (TE.encodeUtf8 (T.pack allowedJson)) of
          Left err -> Left ("invalid INNER_LOOP_GITHUB_ALLOWED_INSTALLATIONS JSON: " <> err)
          Right entries -> validateAllowed entries
      privateKeyPath <- resolvePrivateKeyPath env
      pure
        BrokerAppConfig
          { configBrokerMode = GitHubAppMode
          , configDatabasePath = databasePath
          , configRequestSocketPath = requestSocketPath
          , configOperatorSocketPath = operatorSocketPath
          , configRequestUid = requestUid
          , configOperatorUid = operatorUid
          , configAppId = appId
          , configAllowedInstallations = Set.fromList (map toAllowed allowedEntries)
          , configApiBaseUrl = apiBase
          , configCurlPath = curlPath
          , configOpenSSLPath = openSSLPath
          , configPrivateKeyPath = Just privateKeyPath
          , configGatewayConfig = Nothing
          , configGatewayPublicationRepositoryIds = Set.empty
          , configCheckoutRoot = checkoutRoot
          , configStateRoot = stateRoot
          }
    PublicReadOnlyMode -> do
      rejectEnv env "INNER_LOOP_GITHUB_APP_ID"
      rejectEnv env "INNER_LOOP_GITHUB_ALLOWED_INSTALLATIONS"
      rejectEnv env "INNER_LOOP_GITHUB_PRIVATE_KEY_PATH"
      rejectEnv env "INNER_LOOP_GITHUB_OPERATOR_SOCKET"
      pure
        BrokerAppConfig
          { configBrokerMode = PublicReadOnlyMode
          , configDatabasePath = databasePath
          , configRequestSocketPath = requestSocketPath
          , configOperatorSocketPath = ""
          , configRequestUid = requestUid
          , configOperatorUid = 0
          , configAppId = 0
          , configAllowedInstallations = Set.empty
          , configApiBaseUrl = apiBase
          , configCurlPath = curlPath
          , configOpenSSLPath = openSSLPath
          , configPrivateKeyPath = Nothing
          , configGatewayConfig = Nothing
          , configGatewayPublicationRepositoryIds = Set.empty
          , configCheckoutRoot = checkoutRoot
          , configStateRoot = stateRoot
          }
    GatewayPublicationMode -> do
      operatorSocketPath <- requireAbsolutePath env "INNER_LOOP_GITHUB_OPERATOR_SOCKET"
      operatorUid <- requirePositiveIntegerAllowZero env "INNER_LOOP_GITHUB_OPERATOR_UID"
      if requestUid == operatorUid
        then Left "request and operator UIDs must be distinct"
        else Right ()
      rejectGatewayModeLocalApp env "INNER_LOOP_GITHUB_APP_ID"
      rejectGatewayModeLocalApp env "INNER_LOOP_GITHUB_ALLOWED_INSTALLATIONS"
      rejectGatewayModeLocalApp env "INNER_LOOP_GITHUB_PRIVATE_KEY_PATH"
      gatewayUrl <- requireNonEmpty env "INNER_LOOP_GITHUB_GATEWAY_URL"
      gatewayCa <- requireNonEmpty env "INNER_LOOP_GITHUB_GATEWAY_CA_FILE"
      gatewayCert <- requireNonEmpty env "INNER_LOOP_GITHUB_GATEWAY_CLIENT_CERT_FILE"
      gatewayKey <- requireNonEmpty env "INNER_LOOP_GITHUB_GATEWAY_CLIENT_KEY_FILE"
      let gatewayCurl = maybe "curl" id (lookup "INNER_LOOP_GITHUB_GATEWAY_CURL" env)
          gatewayGit = maybe "git" id (lookup "INNER_LOOP_GITHUB_GATEWAY_GIT" env)
      if null gatewayCurl || null gatewayGit
        then Left "gateway curl and git paths must not be empty"
        else Right ()
      let gatewayConfig =
            GitHubGatewayConfig
              { gatewayBaseUrl = T.pack gatewayUrl
              , gatewayCaFile = gatewayCa
              , gatewayClientCertificateFile = gatewayCert
              , gatewayClientKeyFile = gatewayKey
              , gatewayCurlPath = gatewayCurl
              , gatewayGitPath = gatewayGit
              }
      case validateGitHubGatewayConfig gatewayConfig of
        Left err -> Left (T.unpack err)
        Right () -> Right ()
      publicationIds <- parsePublicationRepositoryIds env
      pure
        BrokerAppConfig
          { configBrokerMode = GatewayPublicationMode
          , configDatabasePath = databasePath
          , configRequestSocketPath = requestSocketPath
          , configOperatorSocketPath = operatorSocketPath
          , configRequestUid = requestUid
          , configOperatorUid = operatorUid
          , configAppId = 0
          , configAllowedInstallations = Set.empty
          , configApiBaseUrl = apiBase
          , configCurlPath = curlPath
          , configOpenSSLPath = openSSLPath
          , configPrivateKeyPath = Nothing
          , configGatewayConfig = Just gatewayConfig
          , configGatewayPublicationRepositoryIds = publicationIds
          , configCheckoutRoot = checkoutRoot
          , configStateRoot = stateRoot
          }
  where
    rejectGatewayModeLocalApp vars name =
      case lookup name vars of
        Nothing -> Right ()
        Just _ -> Left (name <> " must not be set in gateway-publication mode")
    parsePublicationRepositoryIds vars = do
      raw <- requireNonEmpty vars "INNER_LOOP_GITHUB_GATEWAY_PUBLICATION_REPOSITORY_IDS"
      case eitherDecodeStrict' (TE.encodeUtf8 (T.pack raw)) :: Either String [Integer] of
        Left err -> Left ("invalid INNER_LOOP_GITHUB_GATEWAY_PUBLICATION_REPOSITORY_IDS JSON: " <> err)
        Right ids
          | null ids -> Left "INNER_LOOP_GITHUB_GATEWAY_PUBLICATION_REPOSITORY_IDS must not be empty"
          | any (<= 0) ids -> Left "INNER_LOOP_GITHUB_GATEWAY_PUBLICATION_REPOSITORY_IDS must be positive"
          | otherwise -> Right (Set.fromList ids)
    rejectEnv vars name =
      case lookup name vars of
        Nothing -> Right ()
        Just _ -> Left (name <> " must not be set in public-read-only mode")
    toAllowed entry =
      AllowedInstallation
        { allowedInstallationId = allowedJsonInstallationId entry
        , allowedInstallationAccountId = allowedJsonAccountId entry
        , allowedInstallationAccountLogin = allowedJsonAccountLogin entry
        }
    validateAllowed entries =
      if null entries
        then Left "INNER_LOOP_GITHUB_ALLOWED_INSTALLATIONS must contain at least one installation"
        else mapM validateEntry entries >> pure entries
    validateEntry entry
      | allowedJsonInstallationId entry <= 0 = Left "allowed installation_id must be positive"
      | allowedJsonAccountId entry <= 0 = Left "allowed account_id must be positive"
      | T.null (T.strip (allowedJsonAccountLogin entry)) = Left "allowed account_login must not be empty"
      | otherwise = Right entry
    validateApiBase value
      | not ("https://" `T.isPrefixOf` T.pack value) = Left "INNER_LOOP_GITHUB_API_BASE_URL must be https"
      | any (\c -> isSpace c || c == '@' || c == '?' || c == '#' || c == '\\' || fromEnum c < 32) value = Left "INNER_LOOP_GITHUB_API_BASE_URL is invalid"
      | otherwise = Right (T.pack value)
    resolvePrivateKeyPath vars =
      case lookup "INNER_LOOP_GITHUB_PRIVATE_KEY_PATH" vars of
        Just value
          | null value -> Left "INNER_LOOP_GITHUB_PRIVATE_KEY_PATH must not be empty"
          | otherwise -> Right value
        Nothing -> case lookup "CREDENTIALS_DIRECTORY" vars of
          Just directory
            | not (null directory) -> Right (directory </> "github-app.pem")
          _ -> Left "CREDENTIALS_DIRECTORY or INNER_LOOP_GITHUB_PRIVATE_KEY_PATH is required"

requireNonEmpty :: [(String, String)] -> String -> Either String String
requireNonEmpty env name = case lookup name env of
  Just value | not (null value) -> Right value
  Just _ -> Left (name <> " must not be empty")
  Nothing -> Left (name <> " is required")

requireAbsolutePath :: [(String, String)] -> String -> Either String FilePath
requireAbsolutePath env name = do
  value <- requireNonEmpty env name
  if not (null value) && head value == '/'
    then Right value
    else Left (name <> " must be absolute")

requirePositiveInteger :: [(String, String)] -> String -> Either String Integer
requirePositiveInteger env name = do
  value <- requirePositiveIntegerAllowZero env name
  if value <= 0 then Left (name <> " must be positive") else Right value

requirePositiveIntegerAllowZero :: [(String, String)] -> String -> Either String Integer
requirePositiveIntegerAllowZero env name = do
  raw <- requireNonEmpty env name
  case parseUnsigned raw of
    Just value -> Right value
    Nothing -> Left (name <> " must be a non-negative integer")

parseUnsigned :: String -> Maybe Integer
parseUnsigned value
  | null value || not (all isDigit value) = Nothing
  | otherwise = readMaybe value

die :: String -> IO a
die message = hPutStrLn stderr message >> exitFailure
