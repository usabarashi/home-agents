{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module HomeAgents.GitHub.Gateway
  ( GitHubGatewayConfig (..)
  , validateGitHubGatewayConfig
  , validateKeyFileOwner
  , requireValidGatewayConfig
  , gatewayResolveRepository
  , gatewayResolveRepositoryWithPublication
  , gatewayInspectPullRequest
  , gatewayPullRequestCi
  , gatewayVerifyPullRequestMerge
  , gatewayExecutePullRequestMerge
  , gatewayReconcilePullRequestMerge
  , gatewayVerifyPullRequestUpdate
  , gatewayExecutePullRequestUpdate
  , gatewayReconcilePullRequestUpdate
  , gatewayCloneRepository
  , gatewayClonePullRequest
  , gatewayFetchParentCommit
  , gatewayPostJson
  ) where

import Control.Exception (IOException, bracket, mask, onException, try)
import Data.Maybe (fromMaybe, isJust)
import Data.Aeson
  ( Value (..)
  , eitherDecodeStrict'
  , object
  , withObject
  , (.:)
  , (.:?)
  , (.=)
  )
import qualified Data.Aeson as Aeson
import Data.Aeson.Types (Parser, parseEither)
import Data.Bits ((.&.))
import Data.Char (isAsciiLower, isAsciiUpper, isControl, isDigit, isSpace)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BL
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import HomeAgents.GitHub.Checkout (terminateProcessGroup)
import HomeAgents.SafeDelete (deleteTreeAt)
import HomeAgents.GitHub
  ( RepositoryCapability (..)
  , RepositoryResolution (..)
  , RepositoryUrl (..)
  , repositoryUrlKey
  )
import HomeAgents.Types (MergeExecutionResult (..), MergeReconciliationResult (..), PullRequestCiEvidence (..), PullRequestCommitStatus (..), PullRequestCheckRun (..), PullRequestMergeTarget (..), PullRequestUpdateExecutionResult (..), PullRequestUpdateReconciliationResult (..), PullRequestUpdateTarget (..), TaskId, TaskPullRequestBinding (..), taskIdText)
import System.Directory (createDirectory, createDirectoryIfMissing, makeAbsolute)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath ((</>), takeDirectory, takeFileName)
import System.IO (hClose, hPutStrLn, stderr)
import System.IO.Error (isAlreadyExistsError)
import System.Posix.Files (FileStatus, fileMode, fileOwner, getFileStatus, isDirectory, isRegularFile)
import System.Posix.IO (OpenFileFlags (..), OpenMode (ReadOnly), closeFd, defaultFileFlags, openFd)
import System.Posix.Types (Fd, UserID)
import System.Posix.User (getEffectiveUserID)
import System.Process (CreateProcess (..), StdStream (..), createProcess, proc, waitForProcess)
import System.Timeout (timeout)
import Text.Read (readMaybe)

data GitHubGatewayConfig = GitHubGatewayConfig
  { gatewayBaseUrl :: Text
  , gatewayCaFile :: FilePath
  , gatewayClientCertificateFile :: FilePath
  , gatewayClientKeyFile :: FilePath
  , gatewayCurlPath :: FilePath
  , gatewayGitPath :: FilePath
  }
  deriving stock (Eq, Show)

validateGitHubGatewayConfig :: GitHubGatewayConfig -> IO (Either Text ())
validateGitHubGatewayConfig config =
  case validateGatewayPaths config of
    Left err -> pure (Left err)
    Right () -> validateGatewayCredentialFiles config

validateGatewayPaths :: GitHubGatewayConfig -> Either Text ()
validateGatewayPaths config = do
  validateGatewayBaseUrl (gatewayBaseUrl config)
  validateAbsoluteFile "gateway CA file" (gatewayCaFile config)
  validateAbsoluteFile "gateway client certificate file" (gatewayClientCertificateFile config)
  validateAbsoluteFile "gateway client key file" (gatewayClientKeyFile config)
  validateExecutable "gateway curl path" (gatewayCurlPath config)
  validateExecutable "gateway git path" (gatewayGitPath config)

validateGatewayCredentialFiles :: GitHubGatewayConfig -> IO (Either Text ())
validateGatewayCredentialFiles config = do
  effectiveUid <- getEffectiveUserID
  caResult <- validateCredentialFile "gateway CA file" (gatewayCaFile config)
  case caResult of
    Left err -> pure (Left err)
    Right () -> do
      certificateResult <- validateCredentialFile "gateway client certificate file" (gatewayClientCertificateFile config)
      case certificateResult of
        Left err -> pure (Left err)
        Right () -> validateKeyFile effectiveUid (gatewayClientKeyFile config)

validateCredentialFile :: String -> FilePath -> IO (Either Text ())
validateCredentialFile label path = do
  statusResult <- try (getFileStatus path) :: IO (Either IOException FileStatus)
  pure $ case statusResult of
    Left _ -> Left (T.pack (label <> " does not exist or cannot be inspected"))
    Right status
      | not (isRegularFile status) -> Left (T.pack (label <> " must be a regular file"))
      | fileMode status .&. 0o022 /= 0 -> Left (T.pack (label <> " must not be group or world writable"))
      | otherwise -> Right ()

validateKeyFile :: UserID -> FilePath -> IO (Either Text ())
validateKeyFile effectiveUid path = do
  statusResult <- try (getFileStatus path) :: IO (Either IOException FileStatus)
  case statusResult of
    Left _ -> pure (Left "gateway client key file does not exist or cannot be inspected")
    Right status
      | not (isRegularFile status) -> pure (Left "gateway client key file must be a regular file")
      | otherwise ->
          case validateKeyFileOwner (fileOwner status) effectiveUid of
            Left err -> pure (Left err)
            Right ()
              | fileMode status .&. 0o077 /= 0 ->
                  pure (Left "gateway client key file must not allow group or other access")
              | otherwise -> validateKeyParentDirectory path

validateKeyFileOwner :: UserID -> UserID -> Either Text ()
validateKeyFileOwner owner effectiveUid
  | owner == 0 || owner == effectiveUid = Right ()
  | otherwise = Left "gateway client key file must be owned by the effective user or root"

validateKeyParentDirectory :: FilePath -> IO (Either Text ())
validateKeyParentDirectory path = do
  statusResult <- try (getFileStatus (takeDirectory path)) :: IO (Either IOException FileStatus)
  pure $ case statusResult of
    Left _ -> Left "gateway client key file parent directory does not exist or cannot be inspected"
    Right status
      | not (isDirectory status) -> Left "gateway client key file parent directory is not a directory"
      | fileMode status .&. 0o022 /= 0 && fileMode status .&. 0o1000 == 0 ->
          Left "gateway client key file parent directory must not be group or world writable"
      | otherwise -> Right ()

newtype ValidatedGatewayConfig = ValidatedGatewayConfig GitHubGatewayConfig

requireValidGatewayConfig :: GitHubGatewayConfig -> Text -> IO (Either Text a) -> IO (Either Text a)
requireValidGatewayConfig config failure action =
  withValidatedGatewayConfig config failure (const action)

withValidatedGatewayConfig :: GitHubGatewayConfig -> Text -> (ValidatedGatewayConfig -> IO (Either Text a)) -> IO (Either Text a)
withValidatedGatewayConfig config failure action = do
  validation <- validateGatewayConfigFor failure config
  case validation of
    Left _ -> pure (Left failure)
    Right () -> action (ValidatedGatewayConfig config)

validateGatewayConfigFor :: Text -> GitHubGatewayConfig -> IO (Either Text ())
validateGatewayConfigFor failure config = do
  validation <- validateGitHubGatewayConfig config
  case validation of
    Left reason -> do
      hPutStrLn stderr ("gateway configuration invalid (" <> T.unpack failure <> "): " <> T.unpack (sanitizeGatewayFailureReason reason))
      pure (Left failure)
    Right () -> pure (Right ())

sanitizeGatewayFailureReason :: Text -> Text
sanitizeGatewayFailureReason = T.take 512 . T.map replaceControl
  where
    replaceControl c
      | isControl c || c == '\DEL' = ' '
      | otherwise = c

validateGatewayBaseUrl :: Text -> Either Text ()
validateGatewayBaseUrl raw
  | not ("https://" `T.isPrefixOf` raw) = Left "invalid gateway base URL"
  | T.any invalid raw = Left "invalid gateway base URL"
  | T.null rest || T.any (== '/') rest = Left "invalid gateway base URL"
  | T.any invalidAuthority rest = Left "invalid gateway base URL"
  | otherwise = validateAuthority rest
  where
    rest = T.drop 8 raw
    invalid c = isSpace c || isControl c || c == '@' || c == '?' || c == '#' || c == '\\'
    invalidAuthority c = isSpace c || isControl c || c == '@' || c == '?' || c == '#' || c == '\\'
    validateAuthority value =
      case breakLastColon value of
        (host, Nothing) -> validateHost host >> pure ()
        (host, Just portText)
          | T.null portText || not (T.all isDigit portText) -> Left "invalid gateway base URL"
          | otherwise ->
              case (readMaybe (T.unpack portText) :: Maybe Int) of
                Just port | port >= 1 && port <= 65535 -> validateHost host
                _ -> Left "invalid gateway base URL"
    validateHost host
      | T.null host = Left "invalid gateway base URL"
      | host == "." || host == ".." = Left "invalid gateway base URL"
      | T.isPrefixOf "." host || T.isSuffixOf "." host = Left "invalid gateway base URL"
      | T.isPrefixOf "-" host || T.isSuffixOf "-" host = Left "invalid gateway base URL"
      | not (T.all hostChar host) = Left "invalid gateway base URL"
      | otherwise = Right ()
    hostChar c = isAsciiLower c || isAsciiUpper c || isDigit c || c == '.' || c == '-'
    breakLastColon value =
      case T.breakOnEnd ":" value of
        (before, after)
          | T.null before -> (value, Nothing)
          | otherwise -> (T.dropEnd 1 before, Just after)

validateAbsoluteFile :: String -> FilePath -> Either Text ()
validateAbsoluteFile label path = case path of
  [] -> Left (T.pack (label <> " is empty"))
  '/' : _
    | any (\c -> c == '\NUL' || c == '\n' || c == '\r') path -> Left (T.pack (label <> " is invalid"))
    | otherwise -> Right ()
  _ -> Left (T.pack (label <> " must be absolute"))

validateExecutable :: String -> FilePath -> Either Text ()
validateExecutable label = validateAbsoluteFile label

gatewayResolveRepository :: GitHubGatewayConfig -> RepositoryUrl -> IO (Either Text RepositoryResolution)
gatewayResolveRepository config requested =
  requireValidGatewayConfig config "github_unavailable" $ do
      let endpoint = gatewayBaseUrl config <> "/v1/repositories/resolve"
          payload = BL.toStrict (Aeson.encode (object ["repository_url" .= renderRepositoryUrl requested]))
      response <- runGatewayCurl config endpoint payload
      pure (response >>= decodeGatewayResolution requested >>= pure . fst)

gatewayResolveRepositoryWithPublication :: GitHubGatewayConfig -> RepositoryUrl -> IO (Either Text RepositoryResolution)
gatewayResolveRepositoryWithPublication config requested =
  requireValidGatewayConfig config "github_unavailable" $ do
      let endpoint = gatewayBaseUrl config <> "/v1/repositories/resolve"
          payload = BL.toStrict (Aeson.encode (object ["repository_url" .= renderRepositoryUrl requested]))
      response <- runGatewayCurl config endpoint payload
      pure $ do
        pair <- response
        (baseResolution, publicationMetadata) <- decodeGatewayResolution requested pair
        case publicationMetadata of
          Just metadata ->
            Right
              baseResolution
                { resolvedRepositoryCapability = RepositoryEditable
                , resolvedRepositoryInstallationId = Just (publicationInstallation metadata)
                }
          Nothing -> Right baseResolution

data GatewayPublicationMetadata = GatewayPublicationMetadata
  { publicationAppId :: Integer
  , publicationInstallation :: Integer
  , publicationPolicyMode :: Text
  }
  deriving stock (Eq, Show)

renderRepositoryUrl :: RepositoryUrl -> Text
renderRepositoryUrl requested =
  "https://github.com/" <> repositoryOwner requested <> "/" <> repositoryName requested

decodeGatewayResolution :: RepositoryUrl -> (Int, BS.ByteString) -> Either Text (RepositoryResolution, Maybe GatewayPublicationMetadata)
decodeGatewayResolution requested (status, body)
  | status == 200 = do
      value <- case eitherDecodeStrict' body of
        Left _ -> Left "github_invalid_response"
        Right parsed -> Right parsed
      actions <- either (const (Left "github_invalid_response")) Right (parseEither parseActions value)
      resolution <- either (const (Left "github_invalid_response")) Right (parseEither parseResolution value)
      publication <- either (const (Left "github_invalid_response")) Right (parseEither parsePublicationField value)
      let knownActions = ["read", "create_draft_pr", "merge_pull_request", "update_pull_request_head"]
      if "read" `notElem` actions || any (`notElem` knownActions) actions
        then Left "github_invalid_response"
        else if isJust publication && "create_draft_pr" `notElem` actions
          then Left "github_invalid_response"
          else pure ()
      validated <- validateResolution requested resolution
      pure (validated, publication)
  | status `elem` [400, 401, 403, 404] = Left "github_repository_denied"
  | status == 429 || status >= 500 || status < 200 = Left "github_unavailable"
  | otherwise = Left "github_unavailable"

parseActions :: Value -> Parser [Text]
parseActions = withObject "gateway actions" $ \objectValue -> objectValue .: "actions"

parsePublicationField :: Value -> Parser (Maybe GatewayPublicationMetadata)
parsePublicationField = withObject "gateway repository resolution" $ \objectValue -> do
  publicationValue <- objectValue .:? "publication" :: Parser (Maybe Value)
  case publicationValue of
    Nothing -> pure Nothing
    Just value -> Just <$> parsePublicationMetadata value

parsePublicationMetadata :: Value -> Parser GatewayPublicationMetadata
parsePublicationMetadata = withObject "gateway publication metadata" $ \objectValue -> do
  appId <- objectValue .: "app_id"
  installationId <- objectValue .: "installation_id"
  policyMode <- objectValue .: "policy_mode" :: Parser Text
  if appId <= 0 || installationId <= 0 || T.null policyMode || T.length policyMode > 128 || T.any (\c -> isControl c || isSpace c) policyMode
    then fail "invalid gateway publication metadata"
    else pure GatewayPublicationMetadata {publicationAppId = appId, publicationInstallation = installationId, publicationPolicyMode = policyMode}

parseResolution :: Value -> Parser RepositoryResolution
parseResolution = withObject "gateway repository resolution" $ \objectValue -> do
  repositoryId <- objectValue .: "repository_id"
  ownerId <- objectValue .: "owner_id"
  ownerLogin <- objectValue .: "owner_login"
  repositoryNameValue <- objectValue .: "repository_name"
  installationId <- objectValue .:? "installation_id"
  capabilityTextValue <- objectValue .: "capability" :: Parser Text
  defaultBranch <- objectValue .: "default_branch"
  if capabilityTextValue /= "read_only"
    then fail "gateway capability must be read_only"
    else pure ()
  if maybe False (const True) (installationId :: Maybe Value)
    then fail "gateway read_only resolution must not carry an installation_id"
    else pure ()
  pure
    RepositoryResolution
      { resolvedRepositoryId = repositoryId
      , resolvedRepositoryOwnerId = ownerId
      , resolvedRepositoryOwnerLogin = ownerLogin
      , resolvedRepositoryName = repositoryNameValue
      , resolvedRepositoryInstallationId = Nothing
      , resolvedRepositoryCapability = RepositoryReadOnly
      , resolvedRepositoryDefaultBranch = defaultBranch
      }

validateResolution :: RepositoryUrl -> RepositoryResolution -> Either Text RepositoryResolution
validateResolution requested resolution
  | resolvedRepositoryId resolution <= 0 || resolvedRepositoryOwnerId resolution <= 0 = Left "github_invalid_response"
  | repositoryUrlKey requested /= (T.toLower (resolvedRepositoryOwnerLogin resolution), T.toLower (resolvedRepositoryName resolution)) =
      Left "github_repository_denied"
  | not (validBranch (resolvedRepositoryDefaultBranch resolution)) = Left "github_invalid_response"
  | otherwise = Right resolution
  where
    validBranch branch =
      not (T.null branch)
        && T.length branch <= 255
        && branch /= "."
        && branch /= ".."
        && branch /= "HEAD"
        && not (T.isPrefixOf "/" branch)
        && not (T.isSuffixOf "/" branch)
        && not (T.isPrefixOf "." branch)
        && not (T.isSuffixOf "." branch)
        && not (T.isPrefixOf "-" branch)
        && not ("@{" `T.isInfixOf` branch)
        && not (".." `T.isInfixOf` branch)
        && not (T.any (\c -> isSpace c || isControl c || c `elem` ("~^:?*[\\" :: String)) branch)

gatewayGitEnvironment :: FilePath -> IO [(String, String)]
gatewayGitEnvironment homeDirectory = do
  current <- getEnvironment
  let pathValue = fromMaybe "/usr/bin:/bin" (lookup "PATH" current)
  pure
    [ ("PATH", pathValue)
    , ("HOME", homeDirectory)
    , ("GIT_ALLOW_PROTOCOL", "https")
    , ("GIT_CONFIG_NOSYSTEM", "1")
    , ("GIT_CONFIG_GLOBAL", "/dev/null")
    , ("GIT_TERMINAL_PROMPT", "0")
    , ("GIT_ASKPASS", "/bin/false")
    , ("SSH_ASKPASS", "/bin/false")
    ]

gatewayPostJson :: GitHubGatewayConfig -> Int -> Text -> BS.ByteString -> IO (Either Text (Int, BS.ByteString))
gatewayPostJson config timeoutSeconds path payload =
  withValidatedGatewayConfig config "github_unavailable" $ \validatedConfig ->
    gatewayPostJsonValidated validatedConfig timeoutSeconds path payload

gatewayPostJsonValidated :: ValidatedGatewayConfig -> Int -> Text -> BS.ByteString -> IO (Either Text (Int, BS.ByteString))
gatewayPostJsonValidated (ValidatedGatewayConfig config) timeoutSeconds path payload =
  case validateGatewayJsonPath path of
    Left _ -> pure (Left "invalid_request")
    Right () ->
      runGatewayCurlWithTimeout config timeoutSeconds (gatewayBaseUrl config <> path) payload

gatewayInspectPullRequest :: GitHubGatewayConfig -> RepositoryUrl -> Integer -> Integer -> IO (Either Text TaskPullRequestBinding)
gatewayInspectPullRequest config requested expectedRepositoryId pullRequestNumber
  | expectedRepositoryId <= 0 || pullRequestNumber <= 0 || pullRequestNumber > 1000000000 = pure (Left "invalid_pull_request")
  | otherwise =
      requireValidGatewayConfig config "github_unavailable" $ do
          let endpoint = gatewayBaseUrl config <> "/v1/pull-requests/inspect"
              payload =
                BL.toStrict
                  ( Aeson.encode
                      ( object
                          [ "repository_url" .= renderRepositoryUrl requested
                          , "pull_request_number" .= pullRequestNumber
                          ]
                      )
                  )
          response <- runGatewayCurl config endpoint payload
          pure $ case response of
            Left _ -> Left "github_unavailable"
            Right (200, body) -> do
              value <- case eitherDecodeStrict' body of
                Left _ -> Left "github_invalid_response"
                Right parsed -> Right parsed
              either (const (Left "github_invalid_response")) Right $
                parseEither (parsePullRequestBinding expectedRepositoryId pullRequestNumber) value
            Right (404, _) -> Left "pull_request_not_found"
            Right (400, _) -> Left "invalid_pull_request"
            Right (403, _) -> Left "pull_request_denied"
            Right (401, _) -> Left "pull_request_denied"
            Right (409, _) -> Left "pull_request_changed"
            Right (429, _) -> Left "github_unavailable"
            Right (status, _)
              | status >= 500 || status < 200 -> Left "github_unavailable"
              | otherwise -> Left "github_invalid_response"

parsePullRequestBinding :: Integer -> Integer -> Value -> Parser TaskPullRequestBinding
parsePullRequestBinding expectedRepositoryId expectedNumber =
  withObject "gateway pull request" $ \objectValue -> do
    repositoryId <- objectValue .: "repository_id"
    number <- objectValue .: "pull_request_number"
    pullRequestId <- objectValue .: "pull_request_id"
    stateText <- objectValue .: "state"
    merged <- objectValue .: "merged"
    baseRef <- objectValue .: "base_ref"
    baseSha <- objectValue .: "base_sha"
    headRepositoryId <- objectValue .: "head_repository_id"
    headRef <- objectValue .: "head_ref"
    headSha <- objectValue .: "head_sha"
    if stateText /= ("open" :: Text) || merged /= False
      then fail "gateway pull request is not open"
      else pure ()
    if repositoryId /= expectedRepositoryId || number /= expectedNumber
      then fail "gateway pull request identity mismatch"
      else pure ()
    if pullRequestId <= 0 || headRepositoryId /= expectedRepositoryId
      then fail "gateway pull request identity mismatch"
      else pure ()
    if not (validGatewayBranch baseRef) || not (validGatewayBranch headRef)
      then fail "invalid gateway pull request branch"
      else pure ()
    if not (validGatewaySha40 baseSha) || not (validGatewaySha40 headSha)
      then fail "invalid gateway pull request commit"
      else pure ()
    pure
      TaskPullRequestBinding
        { taskPullRequestNumber = number
        , taskPullRequestId = pullRequestId
        , taskPullRequestBaseRef = baseRef
        , taskPullRequestBaseSha = baseSha
        , taskPullRequestHeadRepositoryId = headRepositoryId
        , taskPullRequestHeadRef = headRef
        , taskPullRequestHeadSha = headSha
        }

gatewayPullRequestCi :: GitHubGatewayConfig -> RepositoryUrl -> Integer -> Integer -> Text -> IO (Either Text PullRequestCiEvidence)
gatewayPullRequestCi config requested expectedRepositoryId pullRequestNumber headSha
  | expectedRepositoryId <= 0 || pullRequestNumber <= 0 || pullRequestNumber > 1000000000 || not (validGatewaySha40 headSha) =
      pure (Left "invalid_pull_request")
  | otherwise =
      requireValidGatewayConfig config "github_unavailable" $ do
          let endpoint = gatewayBaseUrl config <> "/v1/pull-requests/ci"
              payload =
                BL.toStrict
                  ( Aeson.encode
                      ( object
                          [ "repository_url" .= renderRepositoryUrl requested
                          , "pull_request_number" .= pullRequestNumber
                          , "head_sha" .= headSha
                          ]
                      )
                  )
          response <- runGatewayCurl config endpoint payload
          pure $ case response of
            Left _ -> Left "github_unavailable"
            Right (200, body) -> do
              value <- case eitherDecodeStrict' body of
                Left _ -> Left "github_invalid_response"
                Right parsed -> Right parsed
              evidence <-
                either
                  (const (Left "github_invalid_response"))
                  Right
                  (parseEither parsePullRequestCiEvidence value)
              validatePullRequestCiEvidence expectedRepositoryId pullRequestNumber headSha evidence
            Right (404, _) -> Left "pull_request_not_found"
            Right (400, _) -> Left "invalid_pull_request"
            Right (403, _) -> Left "pull_request_denied"
            Right (401, _) -> Left "pull_request_denied"
            Right (409, _) -> Left "pull_request_changed"
            Right (429, _) -> Left "github_unavailable"
            Right (status, _)
              | status >= 500 || status < 200 -> Left "github_unavailable"
              | otherwise -> Left "github_invalid_response"

parsePullRequestCiEvidence :: Value -> Parser PullRequestCiEvidence
parsePullRequestCiEvidence =
  withObject "gateway pull request ci" $ \objectValue ->
    PullRequestCiEvidence
      <$> objectValue .: "repository_id"
      <*> objectValue .: "pull_request_number"
      <*> objectValue .: "head_sha"
      <*> objectValue .: "complete"
      <*> objectValue .: "state"
      <*> objectValue .:? "reason"
      <*> objectValue .: "check_runs"
      <*> objectValue .: "statuses"

validatePullRequestCiEvidence :: Integer -> Integer -> Text -> PullRequestCiEvidence -> Either Text PullRequestCiEvidence
validatePullRequestCiEvidence expectedRepositoryId expectedNumber expectedHeadSha evidence
  | ciRepositoryId evidence /= expectedRepositoryId = Left "github_invalid_response"
  | ciPullRequestNumber evidence /= expectedNumber = Left "github_invalid_response"
  | ciHeadSha evidence /= expectedHeadSha = Left "github_invalid_response"
  | not (validCiState (ciState evidence)) = Left "github_invalid_response"
  | ciComplete evidence && ciState evidence == "unavailable" = Left "github_invalid_response"
  | not (ciComplete evidence) && ciState evidence /= "unavailable" = Left "github_invalid_response"
  | not (validReason (ciComplete evidence) (ciReason evidence)) = Left "github_invalid_response"
  | not (all validCheckRun (ciCheckRuns evidence)) = Left "github_invalid_response"
  | not (all validCommitStatus (ciStatuses evidence)) = Left "github_invalid_response"
  | otherwise = Right evidence
  where
    validCiState state = state `elem` ["success", "failure", "pending", "no_checks", "unavailable"]
    validReason complete reason = case (complete, reason) of
      (True, Nothing) -> True
      (False, Just value) -> not (T.null value) && T.length value <= 128
      _ -> False
    validCheckRun run =
      pullRequestCheckRunId run > 0
        && validText 256 (pullRequestCheckRunName run)
        && validText 64 (pullRequestCheckRunStatus run)
        && maybe True (validText 64) (pullRequestCheckRunConclusion run)
        && pullRequestCheckRunHeadSha run == expectedHeadSha
        && maybe True (> 0) (pullRequestCheckRunAppId run)
        && maybe True (validText 128) (pullRequestCheckRunAppSlug run)
    validCommitStatus status =
      validText 256 (pullRequestStatusContext status)
        && pullRequestStatusState status `elem` ["pending", "success", "failure", "error"]
        && pullRequestStatusHeadSha status == expectedHeadSha
        && maybe True (> 0) (pullRequestStatusCreatorId status)
        && maybe True (validText 128) (pullRequestStatusCreatorLogin status)
    validText maxLength value =
      not (T.null value)
        && T.length value <= maxLength
        && not (T.any (\c -> isControl c || c == '\DEL') value)

gatewayVerifyPullRequestMerge :: GitHubGatewayConfig -> PullRequestMergeTarget -> IO (Either Text Text)
gatewayVerifyPullRequestMerge config target
  | not (validMergeTarget target) = pure (Left "invalid_merge_request")
  | otherwise =
      requireValidGatewayConfig config "github_unavailable" $ do
          let endpoint = gatewayBaseUrl config <> "/v1/pull-request-merges/verify"
              payload = BL.toStrict (Aeson.encode (mergeTargetJson target))
          response <- runGatewayCurl config endpoint payload
          pure $ case response of
            Left _ -> Left "github_unavailable"
            Right (200, body) ->
              case eitherDecodeStrict' body of
                Left _ -> Left "github_invalid_response"
                Right value ->
                  case parseEither parsePolicyDigest value of
                    Left _ -> Left "github_invalid_response"
                    Right digest
                      | validGatewayDigest digest -> Right digest
                      | otherwise -> Left "github_invalid_response"
            Right (status, body) ->
              if status == 429 || status >= 500
                then Left "github_unavailable"
                else Left (mergeGatewayErrorCode status body)

gatewayExecutePullRequestMerge ::
  GitHubGatewayConfig ->
  Text ->
  Text ->
  PullRequestMergeTarget ->
  IO (Either Text MergeExecutionResult)
gatewayExecutePullRequestMerge config operationId policyDigest target
  | not (validMergeTarget target) || T.null operationId || T.length operationId > 200 || not (validGatewayDigest policyDigest) =
      pure (Left "invalid_merge_request")
  | otherwise =
      withValidatedGatewayConfig config "github_unavailable" $ \validatedConfig -> do
          let payload =
                BL.toStrict
                  ( Aeson.encode
                      ( object
                          [ "operation_id" .= operationId
                          , "policy_digest" .= policyDigest
                          , "repository_id" .= mergeTargetRepositoryId target
                          , "pull_request_number" .= mergeTargetPullRequestNumber target
                          , "pull_request_id" .= mergeTargetPullRequestId target
                          , "head_repository_id" .= mergeTargetHeadRepositoryId target
                          , "head_sha" .= mergeTargetHeadSha target
                          , "base_ref" .= mergeTargetBaseRef target
                          , "base_sha" .= mergeTargetBaseSha target
                          , "merge_method" .= mergeTargetMethod target
                          ]
                      )
                  )
          response <- gatewayPostJsonValidated validatedConfig 60 "/v1/pull-request-merges/execute" payload
          pure $ case response of
            Left _ -> Right MergeExecutionOutcomeUnknown
            Right (200, body) ->
              case eitherDecodeStrict' body of
                Left _ -> Right MergeExecutionOutcomeUnknown
                Right value ->
                  case parseEither parseMergeExecuteResponse value of
                    Right (True, sha) | validGatewaySha40 sha -> Right (MergeExecutionMerged sha)
                    _ -> Right MergeExecutionOutcomeUnknown
            Right (status, body) ->
              case parseMergeGatewayError body of
                Just code
                  | code == "merge_outcome_unknown" -> Right MergeExecutionOutcomeUnknown
                  | otherwise -> Left code
                Nothing
                  | status >= 500 -> Right MergeExecutionOutcomeUnknown
                  | otherwise -> Left (mergeGatewayErrorCode status body)

mergeTargetJson :: PullRequestMergeTarget -> Value
mergeTargetJson target =
  object
    [ "repository_id" .= mergeTargetRepositoryId target
    , "pull_request_number" .= mergeTargetPullRequestNumber target
    , "pull_request_id" .= mergeTargetPullRequestId target
    , "head_repository_id" .= mergeTargetHeadRepositoryId target
    , "head_sha" .= mergeTargetHeadSha target
    , "base_ref" .= mergeTargetBaseRef target
    , "base_sha" .= mergeTargetBaseSha target
    , "merge_method" .= mergeTargetMethod target
    ]

validMergeTarget :: PullRequestMergeTarget -> Bool
validMergeTarget target =
  mergeTargetRepositoryId target > 0
    && mergeTargetPullRequestNumber target > 0
    && mergeTargetPullRequestNumber target <= 1000000000
    && mergeTargetPullRequestId target > 0
    && mergeTargetHeadRepositoryId target > 0
    && validGatewaySha40 (mergeTargetHeadSha target)
    && validGatewaySha40 (mergeTargetBaseSha target)
    && validGatewayBranch (mergeTargetBaseRef target)
    && mergeTargetMethod target `elem` ["merge", "squash", "rebase"]

validGatewayDigest :: Text -> Bool
validGatewayDigest value = T.length value == 64 && T.all (\c -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')) value

parsePolicyDigest :: Value -> Parser Text
parsePolicyDigest = withObject "gateway merge verify" (.: "policy_digest")

parseMergeExecuteResponse :: Value -> Parser (Bool, Text)
parseMergeExecuteResponse = withObject "gateway merge execute" $ \objectValue -> do
  merged <- objectValue .: "merged"
  sha <- objectValue .: "merge_commit_sha"
  pure (merged, sha)

mergeGatewayErrorCode :: Int -> BS.ByteString -> Text
mergeGatewayErrorCode status body =
  case parseMergeGatewayError body of
    Just code -> code
    Nothing
      | status == 403 -> "merge_policy_denied"
      | status == 409 -> "merge_failed"
      | status == 400 -> "invalid_request"
      | status == 429 || status >= 500 -> "github_unavailable"
      | otherwise -> "github_invalid_response"

parseMergeGatewayError :: BS.ByteString -> Maybe Text
parseMergeGatewayError body =
  case eitherDecodeStrict' body of
    Left _ -> Nothing
    Right value ->
      case parseEither parseErrorCode value of
        Left _ -> Nothing
        Right code
          | validMergeErrorCode code -> Just code
          | otherwise -> Nothing
  where
    parseErrorCode = withObject "gateway error" $ \objectValue ->
      objectValue .: "error" >>= (.: "code")
    validMergeErrorCode code =
      not (T.null code)
        && T.length code <= 128
        && T.all (\c -> (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c == '_') code
        && ( "merge_" `T.isPrefixOf` code
               || "update_" `T.isPrefixOf` code
               || "pull_request_" `T.isPrefixOf` code
               || code == "workflow_change_denied"
               || code == "repository_denied"
               || code == "invalid_request"
               || code == "github_unavailable"
           )

gatewayReconcilePullRequestMerge ::
  GitHubGatewayConfig ->
  Text ->
  Integer ->
  Integer ->
  IO (Either Text MergeReconciliationResult)
gatewayReconcilePullRequestMerge config operationId repositoryId pullRequestNumber
  | T.null operationId || T.length operationId > 200 || repositoryId <= 0 || pullRequestNumber <= 0 || pullRequestNumber > 1000000000 =
      pure (Left "invalid_merge_request")
  | otherwise = do
      let payload =
            BL.toStrict
              ( Aeson.encode
                  ( object
                      [ "operation_id" .= operationId
                      , "repository_id" .= repositoryId
                      , "pull_request_number" .= pullRequestNumber
                      ]
                  )
              )
      response <- gatewayPostJson config 30 "/v1/pull-request-merges/reconcile" payload
      pure $ case response of
        Left _ -> Left "github_unavailable"
        Right (200, body) ->
          case eitherDecodeStrict' body of
            Left _ -> Left "github_invalid_response"
            Right value ->
              case parseEither parseReconcileResponse value of
                Left _ -> Left "github_invalid_response"
                Right (stateText, mergeCommitShaValue) -> case stateText of
                  "reconciled_merged" ->
                    case mergeCommitShaValue of
                      Nothing -> Right (MergeReconciledMerged Nothing)
                      Just sha
                        | validGatewaySha40 sha -> Right (MergeReconciledMerged (Just sha))
                        | otherwise -> Left "github_invalid_response"
                  "reconciled_open" -> Right MergeReconciledOpen
                  "reconciled_closed" -> Right MergeReconciledClosed
                  _ -> Left "github_invalid_response"
        Right (status, body) ->
          if status == 429 || status >= 500
            then Left "github_unavailable"
            else Left (mergeGatewayErrorCode status body)

parseReconcileResponse :: Value -> Parser (Text, Maybe Text)
parseReconcileResponse = withObject "gateway merge reconcile" $ \objectValue -> do
  stateText <- objectValue .: "state"
  mergeCommitShaValue <- objectValue .:? "merge_commit_sha"
  pure (stateText, mergeCommitShaValue)

gatewayVerifyPullRequestUpdate ::
  GitHubGatewayConfig ->
  PullRequestUpdateTarget ->
  [(Text, Text, Text)] ->
  [Text] ->
  IO (Either Text Text)
gatewayVerifyPullRequestUpdate config target additions deletions
  | not (validUpdateTarget target) || null (additions <> [(path, "", "") | path <- deletions]) =
      pure (Left "invalid_update_request")
  | otherwise = do
      let payload = BL.toStrict (Aeson.encode (updateRequestJson target additions deletions))
      response <- gatewayPostJson config 30 "/v1/pull-requests/update-head/verify" payload
      pure $ case response of
        Left _ -> Left "github_unavailable"
        Right (200, body) ->
          case eitherDecodeStrict' body of
            Left _ -> Left "github_invalid_response"
            Right value ->
              case parseEither parseUpdatePolicyDigest value of
                Right digest | validGatewayDigest digest -> Right digest
                _ -> Left "github_invalid_response"
        Right (status, body) ->
          if status == 429 || status >= 500
            then Left "github_unavailable"
            else Left (updateGatewayErrorCode status body)

gatewayExecutePullRequestUpdate ::
  GitHubGatewayConfig ->
  PullRequestUpdateTarget ->
  Text ->
  [(Text, Text, Text)] ->
  [Text] ->
  IO (Either Text PullRequestUpdateExecutionResult)
gatewayExecutePullRequestUpdate config target policyDigest additions deletions
  | not (validUpdateTarget target) || not (validGatewayDigest policyDigest) || null (additions <> [(path, "", "") | path <- deletions]) =
      pure (Left "invalid_update_request")
  | otherwise =
      withValidatedGatewayConfig config "github_unavailable" $ \validatedConfig -> do
          let payload = BL.toStrict (Aeson.encode (updateExecuteRequestJson target policyDigest additions deletions))
          response <- gatewayPostJsonValidated validatedConfig 60 "/v1/pull-requests/update-head/execute" payload
          pure $ case response of
            Left _ -> Right PullRequestUpdateOutcomeUnknown
            Right (200, body) ->
              case eitherDecodeStrict' body of
                Left _ -> Right PullRequestUpdateOutcomeUnknown
                Right responseValue ->
                  case parseEither parseUpdateExecuteResponse responseValue of
                    Right (stateText, newCommitSha) ->
                      case stateText of
                        "completed" | validGatewaySha40 newCommitSha -> Right (PullRequestUpdateCompleted newCommitSha)
                        _ -> Right PullRequestUpdateOutcomeUnknown
                    Left _ -> Right PullRequestUpdateOutcomeUnknown
            Right (status, body) ->
              case parseMergeGatewayError body of
                Just code
                  | code == "update_outcome_unknown" -> Right PullRequestUpdateOutcomeUnknown
                  | otherwise -> Left code
                Nothing
                  | status >= 500 -> Right PullRequestUpdateOutcomeUnknown
                  | otherwise -> Left (updateGatewayErrorCode status body)

gatewayReconcilePullRequestUpdate ::
  GitHubGatewayConfig ->
  Text ->
  Integer ->
  Integer ->
  IO (Either Text PullRequestUpdateReconciliationResult)
gatewayReconcilePullRequestUpdate config operationId repositoryId pullRequestNumber
  | T.null operationId || T.length operationId > 200 || repositoryId <= 0 || pullRequestNumber <= 0 || pullRequestNumber > 1000000000 =
      pure (Left "invalid_update_request")
  | otherwise = do
      let payload =
            BL.toStrict
              ( Aeson.encode
                  ( object
                      [ "operation_id" .= operationId
                      , "repository_id" .= repositoryId
                      , "pull_request_number" .= pullRequestNumber
                      ]
                  )
              )
      response <- gatewayPostJson config 30 "/v1/pull-requests/update-head/reconcile" payload
      pure $ case response of
        Left _ -> Left "github_unavailable"
        Right (200, body) ->
          case eitherDecodeStrict' body of
            Left _ -> Left "github_invalid_response"
            Right value ->
              case parseEither parseUpdateReconcileResponse value of
                Left _ -> Left "github_invalid_response"
                Right (stateText, newCommitSha) -> case stateText of
                  "reconciled_succeeded" ->
                    case newCommitSha of
                      Just sha | validGatewaySha40 sha -> Right (UpdateReconciledSucceeded sha)
                      _ -> Left "github_invalid_response"
                  "reconciled_not_applied" -> Right UpdateReconciledNotApplied
                  "reconciled_conflict" -> Right UpdateReconciledConflict
                  _ -> Left "github_invalid_response"
        Right (status, body) ->
          if status == 429 || status >= 500
            then Left "github_unavailable"
            else Left (updateGatewayErrorCode status body)

updateRequestJson :: PullRequestUpdateTarget -> [(Text, Text, Text)] -> [Text] -> Value
updateRequestJson target additions deletions =
  object
    [ "operation_id" .= updateOperationId target
    , "repository_id" .= updateRepositoryId target
    , "pull_request_number" .= updatePullRequestNumber target
    , "expected_head_sha" .= updateExpectedHeadSha target
    , "tree_sha" .= updateTreeSha target
    , "commit_message" .= updateCommitMessage target
    , "additions" .= [object ["path" .= path, "content" .= content, "mode" .= mode] | (path, content, mode) <- additions]
    , "deletions" .= deletions
    ]

updateExecuteRequestJson :: PullRequestUpdateTarget -> Text -> [(Text, Text, Text)] -> [Text] -> Value
updateExecuteRequestJson target policyDigest additions deletions =
  object
    [ "operation_id" .= updateOperationId target
    , "repository_id" .= updateRepositoryId target
    , "pull_request_number" .= updatePullRequestNumber target
    , "expected_head_sha" .= updateExpectedHeadSha target
    , "tree_sha" .= updateTreeSha target
    , "commit_message" .= updateCommitMessage target
    , "policy_digest" .= policyDigest
    , "additions" .= [object ["path" .= path, "content" .= content, "mode" .= mode] | (path, content, mode) <- additions]
    , "deletions" .= deletions
    ]

validUpdateTarget :: PullRequestUpdateTarget -> Bool
validUpdateTarget target =
  not (T.null (updateOperationId target))
    && T.length (updateOperationId target) <= 200
    && updateRepositoryId target > 0
    && updatePullRequestNumber target > 0
    && updatePullRequestNumber target <= 1000000000
    && validGatewaySha40 (updateExpectedHeadSha target)
    && validGatewaySha40 (updateTreeSha target)
    && not (T.null (updateCommitMessage target))
    && T.length (updateCommitMessage target) <= 65536

updateGatewayErrorCode :: Int -> BS.ByteString -> Text
updateGatewayErrorCode status body =
  case parseMergeGatewayError body of
    Just code -> code
    Nothing
      | status == 403 -> "update_policy_denied"
      | status == 409 -> "update_failed"
      | status == 400 -> "invalid_update_request"
      | status == 429 || status >= 500 -> "github_unavailable"
      | otherwise -> "github_invalid_response"

parseUpdatePolicyDigest :: Value -> Parser Text
parseUpdatePolicyDigest = withObject "gateway update verify" (.: "policy_digest")

parseUpdateExecuteResponse :: Value -> Parser (Text, Text)
parseUpdateExecuteResponse = withObject "gateway update execute" $ \objectValue -> do
  stateText <- objectValue .: "state"
  newCommitSha <- objectValue .: "new_commit_sha"
  pure (stateText, newCommitSha)

parseUpdateReconcileResponse :: Value -> Parser (Text, Maybe Text)
parseUpdateReconcileResponse = withObject "gateway update reconcile" $ \objectValue -> do
  stateText <- objectValue .: "state"
  newCommitSha <- objectValue .:? "new_commit_sha"
  pure (stateText, newCommitSha)

gatewayFetchParentCommit :: GitHubGatewayConfig -> FilePath -> RepositoryUrl -> Text -> Text -> IO (Either Text ())
gatewayFetchParentCommit config workDirectory requested branchName expectedSha
  | not (validGatewayBranch branchName) || not (validGatewaySha40 expectedSha) = pure (Left "invalid_fetch_request")
  | otherwise =
      requireValidGatewayConfig config "git_fetch_failed" $ do
          environment <- gatewayGitEnvironment workDirectory
          let cloneUrl =
                gatewayBaseUrl config
                  <> "/git/"
                  <> repositoryOwner requested
                  <> "/"
                  <> repositoryName requested
                  <> ".git"
              commonArgs =
                [ "-c", "credential.helper="
                , "-c", "core.askPass="
                , "-c", "http.followRedirects=false"
                , "-c", "protocol.allow=never"
                , "-c", "protocol.https.allow=always"
                , "-c", "http.sslVerify=true"
                , "-c", "http.sslCAInfo=" <> gatewayCaFile config
                , "-c", "http.sslCert=" <> gatewayClientCertificateFile config
                , "-c", "http.sslKey=" <> gatewayClientKeyFile config
                ]
              fetchArgs =
                commonArgs
                  <> [ "fetch"
                     , "--quiet"
                     , "--depth=1"
                     , "--no-tags"
                     , T.unpack cloneUrl
                     , "refs/heads/" <> T.unpack branchName
                     ]
              revParseArgs = commonArgs <> ["rev-parse", "FETCH_HEAD"]
          fetched <- runGatewayGit config workDirectory environment fetchArgs Nothing
          case fetched of
            Left _ -> pure (Left "git_fetch_failed")
            Right _ -> do
              resolved <- runGatewayGit config workDirectory environment revParseArgs (Just BS.empty)
              pure $ case resolved of
                Left _ -> Left "git_fetch_failed"
                Right bytes
                  | T.strip (TE.decodeUtf8 bytes) == expectedSha -> Right ()
                  | otherwise -> Left "parent_mismatch"

gatewayCloneRepository :: GitHubGatewayConfig -> FilePath -> TaskId -> RepositoryUrl -> IO (Either Text ())
gatewayCloneRepository config checkoutRoot tid requested =
  requireValidGatewayConfig config "github_checkout_failed" $ do
      absoluteRoot <- makeAbsolute checkoutRoot
      let target = absoluteRoot </> T.unpack (taskIdText tid)
          cloneUrl = gatewayBaseUrl config <> "/git/" <> repositoryOwner requested <> "/" <> repositoryName requested <> ".git"
      withAtomicCheckoutDirectory absoluteRoot target $ \environment ->
        gatewayRunGitCommand
          config
          checkoutRoot
          environment
          ( gatewayGitBaseArgs config
              <> [ "clone"
                 , "--depth=1"
                 , "--no-recurse-submodules"
                 , "--"
                 , T.unpack cloneUrl
                 , target
                 ]
          )

gatewayClonePullRequest :: GitHubGatewayConfig -> FilePath -> TaskId -> RepositoryUrl -> Integer -> Text -> IO (Either Text ())
gatewayClonePullRequest config checkoutRoot tid requested pullRequestNumber expectedHeadSha
  | pullRequestNumber <= 0 || pullRequestNumber > 1000000000 || not (validGatewaySha40 expectedHeadSha) =
      pure (Left "invalid_pull_request")
  | otherwise =
      requireValidGatewayConfig config "github_checkout_failed" $ do
          absoluteRoot <- makeAbsolute checkoutRoot
          let target = absoluteRoot </> T.unpack (taskIdText tid)
              cloneUrl = gatewayBaseUrl config <> "/git/" <> repositoryOwner requested <> "/" <> repositoryName requested <> ".git"
              pullRef = "refs/pull/" <> T.pack (show pullRequestNumber) <> "/head"
          withAtomicCheckoutDirectory absoluteRoot target $ \environment -> do
            initialized <- gatewayRunGitCommand config checkoutRoot environment (gatewayGitBaseArgs config <> ["init", "--quiet", target])
            case initialized of
              Left _ -> pure (Left "github_checkout_failed")
              Right () -> do
                fetched <-
                  gatewayRunGitCommand
                    config
                    checkoutRoot
                    environment
                    ( gatewayGitBaseArgs config
                        <> [ "-C"
                           , target
                           , "fetch"
                           , "--quiet"
                           , "--depth=1"
                           , "--no-tags"
                           , "--"
                           , T.unpack cloneUrl
                           , T.unpack pullRef
                           ]
                    )
                case fetched of
                  Left _ -> pure (Left "github_checkout_failed")
                  Right () -> do
                    literal <-
                      gatewayRunGitOutput
                        config
                        checkoutRoot
                        environment
                        (gatewayGitBaseArgs config <> ["-C", target, "rev-parse", "FETCH_HEAD"])
                    case literal of
                      Right bytes
                        | T.strip (TE.decodeUtf8 bytes) /= expectedHeadSha -> pure (Left "pull_request_changed")
                      Right _ -> do
                        checked <-
                          gatewayRunGitCommand
                            config
                            checkoutRoot
                            environment
                            ( gatewayGitBaseArgs config
                                <> ["-C", target, "checkout", "--quiet", "--detach", T.unpack expectedHeadSha]
                            )
                        pure checked
                      Left _ -> pure (Left "github_checkout_failed")

withAtomicCheckoutDirectory :: FilePath -> FilePath -> ([(String, String)] -> IO (Either Text ())) -> IO (Either Text ())
withAtomicCheckoutDirectory checkoutRoot target action = mask $ \restore -> do
  preparedRoot <- try (createDirectoryIfMissing True checkoutRoot) :: IO (Either IOException ())
  case preparedRoot of
    Left _ -> pure (Left "github_checkout_failed")
    Right () -> do
      created <- try (createDirectory target) :: IO (Either IOException ())
      case created of
        Left err
          | isAlreadyExistsError err -> pure (Left "workspace_exists")
          | otherwise -> pure (Left "github_checkout_failed")
        Right () -> do
          let cleanup = deleteCheckoutTarget checkoutRoot (takeFileName target)
          environment <- gatewayGitEnvironment target
          result <- restore (action environment) `onException` cleanup
          case result of
            Right () -> pure (Right ())
            Left code -> do
              cleanup
              pure (Left code)

deleteCheckoutTarget :: FilePath -> FilePath -> IO ()
deleteCheckoutTarget root name = do
  rootResult <- try (openFd root ReadOnly defaultFileFlags {directory = True, nofollow = True, cloexec = True}) :: IO (Either IOException Fd)
  case rootResult of
    Left _ -> pure ()
    Right rootFd -> bracket (pure rootFd) closeFd $ \directoryFd -> do
      _ <- try (deleteTreeAt directoryFd (BS8.pack name)) :: IO (Either IOException (Either String ()))
      pure ()

gatewayGitBaseArgs :: GitHubGatewayConfig -> [String]
gatewayGitBaseArgs config =
  [ "-c", "credential.helper="
  , "-c", "core.askPass="
  , "-c", "http.followRedirects=false"
  , "-c", "core.sharedRepository=group"
  , "-c", "protocol.allow=never"
  , "-c", "protocol.https.allow=always"
  , "-c", "http.sslVerify=true"
  , "-c", "http.sslCAInfo=" <> gatewayCaFile config
  , "-c", "http.sslCert=" <> gatewayClientCertificateFile config
  , "-c", "http.sslKey=" <> gatewayClientKeyFile config
  ]

gatewayRunGitCommand :: GitHubGatewayConfig -> FilePath -> [(String, String)] -> [String] -> IO (Either Text ())
gatewayRunGitCommand config workbookDirectory environment arguments =
  fmap (const ()) <$> gatewayRunGitProcess config workbookDirectory environment arguments

gatewayRunGitOutput :: GitHubGatewayConfig -> FilePath -> [(String, String)] -> [String] -> IO (Either Text BS.ByteString)
gatewayRunGitOutput config workbookDirectory environment arguments =
  gatewayRunGitProcessCapture config workbookDirectory environment arguments

gatewayRunGitProcess :: GitHubGatewayConfig -> FilePath -> [(String, String)] -> [String] -> IO (Either Text BS.ByteString)
gatewayRunGitProcess config workbookDirectory environment arguments =
  gatewayRunGitProcessInner config workbookDirectory environment arguments True

gatewayRunGitProcessCapture :: GitHubGatewayConfig -> FilePath -> [(String, String)] -> [String] -> IO (Either Text BS.ByteString)
gatewayRunGitProcessCapture config workbookDirectory environment arguments =
  gatewayRunGitProcessInner config workbookDirectory environment arguments False

gatewayRunGitProcessInner :: GitHubGatewayConfig -> FilePath -> [(String, String)] -> [String] -> Bool -> IO (Either Text BS.ByteString)
gatewayRunGitProcessInner config workbookDirectory environment arguments discardOutput = do
  result <-
    try
      ( bracket
        ( createProcess
            (proc "/bin/sh" (["-c", "umask 0007; exec \"$@\"", "home-agents-git", gatewayGitPath config] ++ arguments))
              { cwd = Just workbookDirectory
              , env = Just environment
              , std_in = NoStream
              , std_out = if discardOutput then NoStream else CreatePipe
              , std_err = NoStream
              , create_group = True
              , close_fds = True
              }
        )
        (\(_, _, _, processHandle) -> terminateProcessGroup processHandle)
        (\(_, stdoutHandle, _, processHandle) -> do
           waited <- timeout (120 * 1000000) $ do
             bytes <- case stdoutHandle of
               Just handle -> do
                 chunk <- BS.hGetContents handle
                 hClose handle
                 pure chunk
               Nothing -> pure BS.empty
             code <- waitForProcess processHandle
             pure (code, bytes)
           pure $ case waited of
             Nothing -> Left "github_checkout_failed"
             Just (ExitFailure _, _) -> Left "github_checkout_failed"
             Just (ExitSuccess, bytes) -> Right bytes
        )
      ) :: IO (Either IOException (Either Text BS.ByteString))
  pure $ case result of
    Left _ -> Left "github_checkout_failed"
    Right value -> value

runGatewayCurl :: GitHubGatewayConfig -> Text -> BS.ByteString -> IO (Either Text (Int, BS.ByteString))
runGatewayCurl config endpoint payload =
  runGatewayCurlWithTimeout config 30 endpoint payload

runGatewayCurlWithTimeout :: GitHubGatewayConfig -> Int -> Text -> BS.ByteString -> IO (Either Text (Int, BS.ByteString))
runGatewayCurlWithTimeout config timeoutSeconds endpoint payload = do
  environment <- gatewayCurlEnvironment
  let boundedTimeout = show (max 1 (min 600 timeoutSeconds))
      arguments =
        [ "--disable"
        , "--silent"
        , "--show-error"
        , "--max-time"
        , boundedTimeout
        , "--max-filesize"
        , "1048576"
        , "--proto"
        , "=https"
        , "--max-redirs"
        , "0"
        , "--request"
        , "POST"
        , "--header"
        , "Content-Type: application/json"
        , "--header"
        , "Accept: application/json"
        , "--cert"
        , gatewayClientCertificateFile config
        , "--key"
        , gatewayClientKeyFile config
        , "--cacert"
        , gatewayCaFile config
        , "--url"
        , T.unpack endpoint
        , "--write-out"
        , "\\n%{http_code}"
        , "--data-binary"
        , "@-"
        ]
  result <-
    try
      ( mask $ \restore ->
          bracket
            ( createProcess
                (proc (gatewayCurlPath config) arguments)
                  { env = Just environment
                  , std_in = CreatePipe
                  , std_out = CreatePipe
                  , std_err = NoStream
                  , create_group = True
                  , close_fds = True
                  }
            )
            (\(_, _, _, processHandle) -> terminateProcessGroup processHandle)
            (\(stdinHandle, stdoutHandle, _, processHandle) ->
               case (stdinHandle, stdoutHandle) of
                 (Just inputHandle, Just outputHandle) -> do
                   waited <-
                     restore
                       ( timeout (boundedTimeoutSeconds * 1000000) $ do
                           BS.hPut inputHandle payload
                           hClose inputHandle
                           bytes <- BS.hGetContents outputHandle
                           hClose outputHandle
                           code <- waitForProcess processHandle
                           pure (code, bytes)
                       )
                   pure $ case waited of
                     Nothing -> Left "github_unavailable"
                     Just (ExitFailure _, _) -> Left "github_unavailable"
                     Just (ExitSuccess, bytes) -> parseCurlOutput bytes
                 _ -> pure (Left "github_unavailable")
            )
      ) :: IO (Either IOException (Either Text (Int, BS.ByteString)))
  pure $ case result of
    Left _ -> Left "github_unavailable"
    Right value -> value
  where
    boundedTimeoutSeconds = max 1 (min 600 timeoutSeconds)

runGatewayGit :: GitHubGatewayConfig -> FilePath -> [(String, String)] -> [String] -> Maybe BS.ByteString -> IO (Either Text BS.ByteString)
runGatewayGit config directory environment arguments stdinBytes = do
  result <-
    try
      ( bracket
          ( createProcess
              (proc (gatewayGitPath config) arguments)
                { cwd = Just directory
                , env = Just environment
                , std_in = CreatePipe
                , std_out = CreatePipe
                , std_err = NoStream
                , create_group = True
                , close_fds = True
                }
          )
          (\(_, _, _, processHandle) -> terminateProcessGroup processHandle)
          (\(stdinHandle, stdoutHandle, _, processHandle) ->
             case (stdinHandle, stdoutHandle) of
               (Just inputHandle, Just outputHandle) -> do
                 waited <-
                   timeout (120 * 1000000) $ do
                     case stdinBytes of
                       Just bytes -> BS.hPut inputHandle bytes
                       Nothing -> pure ()
                     hClose inputHandle
                     bytes <- BS.hGetContents outputHandle
                     hClose outputHandle
                     code <- waitForProcess processHandle
                     pure (code, bytes)
                 pure $ case waited of
                   Nothing -> Left "git_fetch_failed"
                   Just (ExitFailure _, _) -> Left "git_fetch_failed"
                   Just (ExitSuccess, bytes) -> Right bytes
               _ -> pure (Left "git_fetch_failed")
          )
      ) :: IO (Either IOException (Either Text BS.ByteString))
  pure $ case result of
    Left _ -> Left "git_fetch_failed"
    Right value -> value

validateGatewayJsonPath :: Text -> Either Text ()
validateGatewayJsonPath path
  | not (T.isPrefixOf "/" path) = Left "invalid_request"
  | "//" `T.isPrefixOf` path = Left "invalid_request"
  | T.any invalid path = Left "invalid_request"
  | otherwise = Right ()
  where
    invalid c = isSpace c || isControl c || c == '?' || c == '#' || c == '\\' || c == '\NUL'

validGatewayBranch :: Text -> Bool
validGatewayBranch value =
  not (T.null value)
    && T.length value <= 255
    && T.all (\c -> not (isSpace c) && not (isControl c) && c `notElem` ("~^:?*[\\" :: String)) value
    && not (T.isPrefixOf "-" value)
    && not (".." `T.isInfixOf` value)
    && not (T.isPrefixOf "/" value)
    && not (T.isSuffixOf "/" value)

validGatewaySha40 :: Text -> Bool
validGatewaySha40 value =
  T.length value == 40 && T.all (\c -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')) value

gatewayCurlEnvironment :: IO [(String, String)]
gatewayCurlEnvironment = do
  current <- getEnvironment
  pure [("PATH", fromMaybe "/usr/bin:/bin" (lookup "PATH" current))]

parseCurlOutput :: BS.ByteString -> Either Text (Int, BS.ByteString)
parseCurlOutput bytes =
  case lastNewline bytes of
    Nothing -> Left "github_invalid_response"
    Just index ->
      let body = BS.take index bytes
          statusText = BS.drop (index + 1) bytes
       in case readMaybe (BS8.unpack statusText) of
            Just status
              | status >= 100 && status <= 599 -> Right (status, body)
            _ -> Left "github_invalid_response"
  where
    lastNewline value =
      case [index | index <- [0 .. BS.length value - 1], BS.index value index == 10] of
        [] -> Nothing
        indices -> Just (last indices)
