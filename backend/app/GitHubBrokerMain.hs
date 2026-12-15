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
import InnerLoop.GitHub.Snapshot (collectBaseFiles, snapshotErrorText)
import InnerLoop.Types (taskIdText)
import InnerLoop.GitHub.WorkspaceState (BaseManifest (..), saveBaseManifest)
import InnerLoop.GitHub.Client (githubClientErrorCode, mintRepositoryToken, resolvePublicRepository, resolveRepository)
import InnerLoop.GitHub.Process (GitHubProcessConfig (..), newGitHubProcessClient)
import InnerLoop.GitHub.BrokerRuntime (prepareProductionCommit, productionPublicationOps, productionRecoveryOps)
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
        resolveForMode repositoryUrl =
          case brokerModeValue of
            PublicReadOnlyMode -> resolvePublicRepository client repositoryUrl
            GitHubAppMode -> resolveRepository client repositoryUrl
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
                  { brokerResolveRepository = \_ repositoryUrl -> do
                      resolved <- resolveForMode repositoryUrl
                      pure $ case resolved of
                        Left err -> Left (githubClientErrorCode err)
                        Right resolution -> Right resolution
                  , brokerCheckoutRepository = \tid binding ->
                      case (brokerModeValue, bindingCapability binding, bindingInstallationId binding) of
                        (PublicReadOnlyMode, RepositoryEditable, _) -> pure (Left "repository_not_editable")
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
                  , brokerRevalidateRepository = \binding ->
                      case parseRepositoryUrl (bindingRepositoryUrl binding) of
                        Left _ -> pure (Left "invalid_repository_url")
                        Right url -> do
                          resolved <- resolveForMode url
                          pure $ case resolved of
                            Left err -> Left (githubClientErrorCode err)
                            Right resolution ->
                              if resolvedRepositoryId resolution == bindingRepositoryId binding
                                && resolvedRepositoryOwnerId resolution == bindingOwnerId binding
                                && resolvedRepositoryOwnerLogin resolution == bindingOwnerLogin binding
                                && resolvedRepositoryName resolution == bindingRepositoryName binding
                                && resolvedRepositoryInstallationId resolution == bindingInstallationId binding
                                && resolvedRepositoryCapability resolution == bindingCapability binding
                                && resolvedRepositoryDefaultBranch resolution == bindingDefaultBranch binding
                                then Right ()
                                else Left "repository_identity_changed"
                  , brokerPreparePublication = case brokerModeValue of
                      PublicReadOnlyMode -> \_ -> pure (Left "repository_not_editable")
                      GitHubAppMode -> prepareCapture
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
    recoveryOps <- productionRecoveryOps client (configStateRoot config)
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
    Just _ -> Left "INNER_LOOP_GITHUB_BROKER_MODE must be github-app or public-read-only"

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
          , configCheckoutRoot = checkoutRoot
          , configStateRoot = stateRoot
          }
  where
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
