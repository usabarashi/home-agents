{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

module InnerLoop.GitHub.Client
  ( GitHubHttpMethod (..)
  , GitHubHttpRequest (..)
  , GitHubHttpResponse (..)
  , GitHubClient (..)
  , GitHubClientError (..)
  , githubClientErrorCode
  , githubClientErrorMessage
  , resolveRepository
  , resolvePublicRepository
  , mintRepositoryToken
  , mintRepositoryTokenFor
  , PullRequestInput (..)
  , PullRequestIdentity (..)
  , createPullRequest
  , lookupPullRequests
  , gitHubJsonRequest
  , getBranchSha
  ) where

import Control.Monad (unless, when)
import Data.Aeson (Object, Value (..), eitherDecodeStrict', encode, object, withObject, (.:), (.:?), (.=))
import Data.Aeson.Types (Parser, parseEither)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.List (find)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import qualified Data.Text as T
import Data.Time (UTCTime, defaultTimeLocale, parseTimeM)
import InnerLoop.GitHub
  ( AllowedInstallation (..)
  , GitHubError (..)
  , GitHubInstallation (..)
  , GitHubRepository (..)
  , TokenPurpose (..)
  , tokenPermissions
  , RepositoryResolution
  , RepositorySelection (..)
  , RepositoryUrl (..)
  , RepositoryVisibility (..)
  , githubErrorText
  , resolveRepositoryAccess
  )

data GitHubHttpMethod = GitHubGet | GitHubPost
  deriving stock (Eq, Show)

data GitHubHttpRequest = GitHubHttpRequest
  { httpMethod :: GitHubHttpMethod
  , httpPath :: Text
  , httpAuthorization :: Maybe Text
  , httpBody :: Maybe Value
  }
  deriving stock (Eq, Show)

data GitHubHttpResponse = GitHubHttpResponse
  { httpStatus :: Int
  , httpBodyBytes :: BL.ByteString
  }
  deriving stock (Eq, Show)

bearerAuthorization :: Text -> Maybe Text
bearerAuthorization token = Just ("Bearer " <> token)

data GitHubClient = GitHubClient
  { githubHttp :: GitHubHttpRequest -> IO (Either Text GitHubHttpResponse)
  , githubSignJwt :: UTCTime -> IO (Either Text Text)
  , githubNow :: IO UTCTime
  , githubAppId :: Integer
  , githubAllowedInstallations :: Set AllowedInstallation
  }

data GitHubClientError
  = GitHubClientJwtFailed
  | GitHubClientHttpUnavailable Text
  | GitHubClientInvalidResponse
  | GitHubClientRequestDenied
  | GitHubClientAppIdentityMismatch
  | GitHubClientPolicyError GitHubError
  | GitHubClientPolicyViolation Text
  deriving stock (Eq, Show)

githubClientErrorCode :: GitHubClientError -> Text
githubClientErrorCode err = case err of
  GitHubClientJwtFailed -> "github_jwt_failed"
  GitHubClientHttpUnavailable _ -> "github_unavailable"
  GitHubClientInvalidResponse -> "github_invalid_response"
  GitHubClientRequestDenied -> "github_repository_denied"
  GitHubClientAppIdentityMismatch -> "github_app_identity_mismatch"
  GitHubClientPolicyError _ -> "github_policy_error"
  GitHubClientPolicyViolation _ -> "github_policy_violation"

githubClientErrorMessage :: GitHubClientError -> Text
githubClientErrorMessage err = case err of
  GitHubClientJwtFailed -> "cannot sign GitHub App JWT"
  GitHubClientHttpUnavailable message -> "GitHub API request failed: " <> message
  GitHubClientInvalidResponse -> "GitHub API returned an invalid response"
  GitHubClientRequestDenied -> "GitHub repository is not accessible"
  GitHubClientAppIdentityMismatch -> "GitHub App installation identity does not match"
  GitHubClientPolicyError policy -> githubErrorText policy
  GitHubClientPolicyViolation message -> message

maxGitHubResponseBytes :: Int
maxGitHubResponseBytes = 1024 * 1024

resolveRepository :: GitHubClient -> RepositoryUrl -> IO (Either GitHubClientError RepositoryResolution)
resolveRepository client requested = do
  now <- githubNow client
  signed <- githubSignJwt client now
  case signed of
    Left _ -> pure (Left GitHubClientJwtFailed)
    Right jwt -> do
      installationLookup <-
        httpJson
          client
          (GitHubHttpRequest GitHubGet (repositoryPath requested <> "/installation") (bearerAuthorization jwt) Nothing)
      case installationLookup of
        Left err -> pure (Left err)
        Right (404, _) -> resolveUninstalled client requested
        Right (status, body)
          | status < 200 || status >= 300 ->
              pure (Left (GitHubClientHttpUnavailable ("status " <> T.pack (show status))))
          | otherwise -> case parseEither decodeInstallationId body of
              Left _ -> pure (Left GitHubClientInvalidResponse)
              Right identifier -> resolveInstalled client now jwt requested identifier

resolvePublicRepository :: GitHubClient -> RepositoryUrl -> IO (Either GitHubClientError RepositoryResolution)
resolvePublicRepository client requested = do
  response <- httpJson client (GitHubHttpRequest GitHubGet (repositoryPath requested) Nothing Nothing)
  case response of
    Left err -> pure (Left err)
    Right (200, body) -> case decodeGitHubRepository body Nothing of
      Left err -> pure (Left err)
      Right repository ->
        pure (mapPolicyError (resolveRepositoryAccess Set.empty requested repository))
    Right (404, _) -> pure (Left GitHubClientRequestDenied)
    Right (403, _) -> pure (Left (GitHubClientHttpUnavailable "anonymous GitHub API access denied or rate limited"))
    Right (429, _) -> pure (Left (GitHubClientHttpUnavailable "anonymous GitHub API rate limit exceeded"))
    Right (status, _) -> pure (Left (GitHubClientHttpUnavailable ("status " <> T.pack (show status))))

-- The actual resolution flow after the installation lookup is defined below.
resolveUninstalled :: GitHubClient -> RepositoryUrl -> IO (Either GitHubClientError RepositoryResolution)
resolveUninstalled client requested = do
  response <- httpJson client (GitHubHttpRequest GitHubGet (repositoryPath requested) Nothing Nothing)
  case response of
    Left err -> pure (Left err)
    Right (200, body) -> case decodeGitHubRepository body Nothing of
      Left err -> pure (Left err)
      Right repository ->
        pure (mapPolicyError (resolveRepositoryAccess (githubAllowedInstallations client) requested repository))
    Right (404, _) -> pure (Left GitHubClientRequestDenied)
    Right (403, _) -> pure (Left GitHubClientRequestDenied)
    Right (status, _) -> pure (Left (GitHubClientHttpUnavailable ("status " <> T.pack (show status))))

resolveInstalled :: GitHubClient -> UTCTime -> Text -> RepositoryUrl -> Integer -> IO (Either GitHubClientError RepositoryResolution)
resolveInstalled client now jwt requested installationIdentifier = do
  installationResponse <-
    httpJson
      client
      (GitHubHttpRequest GitHubGet ("/app/installations/" <> T.pack (show installationIdentifier)) (bearerAuthorization jwt) Nothing)
  case installationResponse of
    Left err -> pure (Left err)
    Right (status, body)
      | status < 200 || status >= 300 ->
          pure (Left (GitHubClientHttpUnavailable ("status " <> T.pack (show status))))
      | otherwise ->
          case decodeInstallation installationIdentifier body of
            Left err -> pure (Left err)
            Right (appIdentifier, installation) ->
              if githubAppId client /= appIdentifier
                then pure (Left GitHubClientAppIdentityMismatch)
                else case validateInstallationPolicy (githubAllowedInstallations client) installation of
                  Left policy -> pure (Left (GitHubClientPolicyError policy))
                  Right () -> do
                    minted <- mintInstallationTokenWithPermissions client now jwt TokenCloneRead installationIdentifier (repositoryName requested)
                    case minted of
                      Left err -> pure (Left err)
                      Right token -> do
                        repositoryResponse <-
                          httpJson client (GitHubHttpRequest GitHubGet (repositoryPath requested) (bearerAuthorization token) Nothing)
                        case repositoryResponse of
                          Left err -> pure (Left err)
                          Right (repositoryStatus, repositoryBody)
                            | repositoryStatus < 200 || repositoryStatus >= 300 ->
                                pure (Left (GitHubClientHttpUnavailable ("status " <> T.pack (show repositoryStatus))))
                            | otherwise -> case decodeGitHubRepository repositoryBody (Just installation) of
                                Left err -> pure (Left err)
                                Right repository ->
                                  pure (mapPolicyError (resolveRepositoryAccess (githubAllowedInstallations client) requested repository))

validateInstallationPolicy :: Set AllowedInstallation -> GitHubInstallation -> Either GitHubError ()
validateInstallationPolicy allowed installation
  | installationSuspended installation = Left GitHubInstallationSuspended
  | installationSelection installation /= SelectedRepositories = Left GitHubInstallationScopeAll
  | not (any matches (Set.toList allowed)) = Left GitHubInstallationNotAllowed
  | otherwise = Right ()
  where
    matches entry =
      allowedInstallationId entry == installationId installation
        && allowedInstallationAccountId entry == installationAccountId installation
        && T.toLower (allowedInstallationAccountLogin entry) == T.toLower (installationAccountLogin installation)

mintRepositoryToken :: GitHubClient -> Integer -> Text -> IO (Either GitHubClientError Text)
mintRepositoryToken client = mintRepositoryTokenFor client TokenCloneRead

mintRepositoryTokenFor :: GitHubClient -> TokenPurpose -> Integer -> Text -> IO (Either GitHubClientError Text)
mintRepositoryTokenFor client purpose installationIdentifier repositoryNameValue = do
  now <- githubNow client
  signed <- githubSignJwt client now
  case signed of
    Left _ -> pure (Left GitHubClientJwtFailed)
    Right jwt -> mintInstallationTokenWithPermissions client now jwt purpose installationIdentifier repositoryNameValue

mintInstallationTokenWithPermissions :: GitHubClient -> UTCTime -> Text -> TokenPurpose -> Integer -> Text -> IO (Either GitHubClientError Text)
mintInstallationTokenWithPermissions client now jwt purpose installationIdentifier repositoryNameValue = do
  response <-
    httpJson
      client
      ( GitHubHttpRequest
          GitHubPost
          ("/app/installations/" <> T.pack (show installationIdentifier) <> "/access_tokens")
          (bearerAuthorization jwt)
          ( Just
              ( object
                  [ "repositories" .= [repositoryNameValue]
                  , "permissions" .= tokenPermissions purpose
                  ]
              )
          )
      )
  case response of
    Left err -> pure (Left err)
    Right (status, body)
      | status < 200 || status >= 300 ->
          pure (Left (GitHubClientHttpUnavailable ("token status " <> T.pack (show status))))
      | otherwise -> pure (decodeTokenResponse now purpose body)

gitHubJsonRequest :: GitHubClient -> GitHubHttpRequest -> IO (Either GitHubClientError (Int, Value))
gitHubJsonRequest = httpJson

getBranchSha :: GitHubClient -> Integer -> Text -> Text -> Text -> IO (Either GitHubClientError (Maybe Text))
getBranchSha client installationIdentifier owner repositoryNameValue branchName = do
  tokenResult <- mintRepositoryTokenFor client TokenCloneRead installationIdentifier repositoryNameValue
  case tokenResult of
    Left err -> pure (Left err)
    Right token -> do
      response <-
        httpJson
          client
          (GitHubHttpRequest GitHubGet ("/repos/" <> owner <> "/" <> repositoryNameValue <> "/git/ref/heads/" <> percentEncode branchName) (bearerAuthorization token) Nothing)
      pure $ case response of
        Left err -> Left err
        Right (404, _) -> Right Nothing
        Right (status, body)
          | status < 200 || status >= 300 -> Left (GitHubClientHttpUnavailable ("ref status " <> T.pack (show status)))
          | otherwise -> case parseEither (withObject "ref" $ \objectValue -> do
              objectField <- objectValue .: "object" :: Parser Value
              either fail pure (parseEither (withObject "object" $ \refObject -> refObject .: "sha") objectField)) body of
              Left _ -> Left GitHubClientInvalidResponse
              Right sha -> Right (Just sha)
        _ -> Left GitHubClientInvalidResponse

data PullRequestInput = PullRequestInput
  { pullRequestInputInstallationId :: Integer
  , pullRequestInputOwner :: Text
  , pullRequestInputRepository :: Text
  , pullRequestInputHead :: Text
  , pullRequestInputBase :: Text
  , pullRequestInputTitle :: Text
  , pullRequestInputBody :: Text
  , pullRequestInputDraft :: Bool
  }
  deriving stock (Eq, Show)

data PullRequestIdentity = PullRequestIdentity
  { pullRequestId :: Integer
  , pullRequestNumber :: Integer
  , pullRequestUrl :: Text
  , pullRequestState :: Text
  , pullRequestHeadRef :: Text
  , pullRequestHeadSha :: Maybe Text
  , pullRequestHeadRepoId :: Integer
  , pullRequestBaseRef :: Text
  , pullRequestBaseRepoId :: Integer
  , pullRequestCreatorLogin :: Text
  , pullRequestCreatorId :: Integer
  }
  deriving stock (Eq, Show)

createPullRequest :: GitHubClient -> PullRequestInput -> IO (Either GitHubClientError PullRequestIdentity)
createPullRequest client input = do
  tokenResult <- mintRepositoryTokenFor client TokenPullRequestWrite (pullRequestInputInstallationId input) (pullRequestInputRepository input)
  case tokenResult of
    Left err -> pure (Left err)
    Right token -> do
      response <-
        httpJson
          client
          ( GitHubHttpRequest
              GitHubPost
              ("/repos/" <> pullRequestInputOwner input <> "/" <> pullRequestInputRepository input <> "/pulls")
              (bearerAuthorization token)
              ( Just
                  ( object
                      [ "title" .= pullRequestInputTitle input
                      , "body" .= pullRequestInputBody input
                      , "head" .= pullRequestInputHead input
                      , "base" .= pullRequestInputBase input
                      , "draft" .= pullRequestInputDraft input
                      ]
                  )
              )
          )
      pure $ case response of
        Left err -> Left err
        Right (status, body)
          | status < 200 || status >= 300 ->
              Left (GitHubClientHttpUnavailable ("pull request status " <> T.pack (show status)))
          | otherwise -> withValue "pull_request" body (withObject "pull_request" decodePullRequestIdentity)

lookupPullRequests :: GitHubClient -> Integer -> Text -> Text -> Text -> Text -> IO (Either GitHubClientError [PullRequestIdentity])
lookupPullRequests client installationIdentifier owner repositoryNameValue headBranch baseBranch = do
  tokenResult <- mintRepositoryTokenFor client TokenPullRequestRead installationIdentifier repositoryNameValue
  case tokenResult of
    Left err -> pure (Left err)
    Right token -> do
      let query =
            "?state=all&head="
              <> percentEncode (owner <> ":" <> headBranch)
              <> "&base="
              <> percentEncode baseBranch
      response <-
        httpJson
          client
          (GitHubHttpRequest GitHubGet ("/repos/" <> owner <> "/" <> repositoryNameValue <> "/pulls" <> query) (bearerAuthorization token) Nothing)
      pure $ case response of
        Left err -> Left err
        Right (status, body)
          | status < 200 || status >= 300 ->
              Left (GitHubClientHttpUnavailable ("pull request lookup status " <> T.pack (show status)))
          | otherwise -> case body of
              Array values -> traverse (\value -> withValue "pull_request" value (withObject "pull_request" decodePullRequestIdentity)) (foldr (:) [] values)
              _ -> Left GitHubClientInvalidResponse

percentEncode :: Text -> Text
percentEncode text = T.concat (map encodeByte (BS.unpack (TE.encodeUtf8 text)))
  where
    encodeByte byte =
      let value = fromIntegral byte :: Int
       in if isUnreserved value
            then T.singleton (toEnum value)
            else "%" <> hexByte (value `div` 16) <> hexByte (value `mod` 16)
    isUnreserved value =
      (value >= 65 && value <= 90)
        || (value >= 97 && value <= 122)
        || (value >= 48 && value <= 57)
        || value == 45
        || value == 46
        || value == 95
        || value == 126
    hexByte value =
      let digits = "0123456789ABCDEF"
       in T.singleton (digits !! value)
httpJson :: GitHubClient -> GitHubHttpRequest -> IO (Either GitHubClientError (Int, Value))
httpJson client request =
  if not (validRequestPath (httpPath request))
    then pure (Left GitHubClientInvalidResponse)
    else do
      result <- githubHttp client request
      pure $ case result of
        Left message -> Left (GitHubClientHttpUnavailable message)
        Right response
          | BL.length (httpBodyBytes response) > fromIntegral maxGitHubResponseBytes ->
              Left GitHubClientInvalidResponse
          | httpStatus response < 200 || httpStatus response >= 300 ->
              Right (httpStatus response, object [])
          | httpStatus response == 204 -> Right (204, object [])
          | otherwise -> case eitherDecodeStrict' (BL.toStrict (httpBodyBytes response)) of
              Left _ -> Left GitHubClientInvalidResponse
              Right value -> Right (httpStatus response, value)

validRequestPath :: Text -> Bool
validRequestPath path =
  T.isPrefixOf "/" path
    && not ("//" `T.isPrefixOf` path)
    && T.all (\c -> c /= '\n' && c /= '\r' && c /= '\NUL' && fromEnum c >= 32) path

repositoryPath :: RepositoryUrl -> Text
repositoryPath url = "/repos/" <> repositoryOwner url <> "/" <> repositoryName url

mapPolicyError :: Either GitHubError RepositoryResolution -> Either GitHubClientError RepositoryResolution
mapPolicyError value = case value of
  Left err -> Left (GitHubClientPolicyError err)
  Right result -> Right result

decodeInstallationId :: Value -> Parser Integer
decodeInstallationId = withObject "installation" $ \objectValue -> do
  identifier <- objectValue .: "id"
  unless (identifier > 0) (fail "invalid installation id")
  pure identifier

decodeInstallation :: Integer -> Value -> Either GitHubClientError (Integer, GitHubInstallation)
decodeInstallation expectedId value =
  withValue "installation" value $ withObject "installation" $ \objectValue -> do
    identifier <- objectValue .: "id"
    appIdentifier <- objectValue .: "app_id"
    account <- objectValue .: "account" :: Parser Value
    (accountIdentifier, accountLogin) <-
      either fail pure $
        parseEither
          (withObject "account" $ \accountObject -> (,) <$> accountObject .: "id" <*> accountObject .: "login")
          account
    selectionText <- objectValue .: "repository_selection" :: Parser Text
    selection <- case selectionText of
      "selected" -> pure SelectedRepositories
      "all" -> pure AllRepositories
      _ -> fail "invalid repository_selection"
    suspendedAt <- objectValue .:? "suspended_at" :: Parser (Maybe Text)
    unless (identifier == expectedId && identifier > 0) (fail "installation id mismatch")
    unless (accountIdentifier > 0 && not (T.null accountLogin)) (fail "invalid installation account")
    pure
      ( appIdentifier
      , GitHubInstallation
          { installationId = identifier
          , installationAccountId = accountIdentifier
          , installationAccountLogin = accountLogin
          , installationSelection = selection
          , installationSuspended = isJust suspendedAt
          }
      )

decodeGitHubRepository :: Value -> Maybe GitHubInstallation -> Either GitHubClientError GitHubRepository
decodeGitHubRepository value installation =
  withValue "repository" value $ withObject "repository" $ \objectValue -> do
    identifier <- objectValue .: "id"
    name <- objectValue .: "name"
    owner <- objectValue .: "owner" :: Parser Value
    (ownerIdentifier, ownerLogin) <-
      either fail pure $
        parseEither
          (withObject "owner" $ \ownerObject -> (,) <$> ownerObject .: "id" <*> ownerObject .: "login")
          owner
    private <- objectValue .: "private"
    defaultBranch <- objectValue .: "default_branch"
    unless (identifier > 0 && ownerIdentifier > 0 && not (T.null name) && not (T.null ownerLogin)) (fail "invalid repository identity")
    pure
      GitHubRepository
        { gitHubRepositoryId = identifier
        , gitHubRepositoryOwnerId = ownerIdentifier
        , gitHubRepositoryOwnerLogin = ownerLogin
        , gitHubRepositoryName = name
        , gitHubRepositoryVisibility = if private then PrivateRepository else PublicRepository
        , gitHubRepositoryDefaultBranch = defaultBranch
        , gitHubRepositoryInstallation = installation
        }

decodeTokenResponse :: UTCTime -> TokenPurpose -> Value -> Either GitHubClientError Text
decodeTokenResponse now purpose value =
  withValue "token" value $ withObject "token" $ \objectValue -> do
    token <- objectValue .: "token"
    expiresAtText <- objectValue .: "expires_at" :: Parser Text
    permissions <- objectValue .: "permissions" :: Parser (Map Text Text)
    when (T.null token) (fail "empty token")
    expiresAt <- case parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M:%S%QZ" (T.unpack expiresAtText) :: Maybe UTCTime of
      Nothing -> fail "invalid token expiry"
      Just valueTime -> pure valueTime
    when (expiresAt <= now) (fail "expired token")
    unless (validTokenPermissions (tokenPermissions purpose) permissions) (fail "unexpected token permissions")
    pure token

validTokenPermissions :: Map Text Text -> Map Text Text -> Bool
validTokenPermissions expected actual =
  all requestedPresent (Map.toList expected)
    && all allowedExtra (Map.toList actual)
  where
    requestedPresent (key, value) = Map.lookup key actual == Just value
    allowedExtra (key, value) =
      Map.lookup key expected == Just value
        || (key == "metadata" && value == "read")

decodePullRequestIdentity :: Object -> Parser PullRequestIdentity
decodePullRequestIdentity objectValue = do
  identifier <- objectValue .: "id"
  number <- objectValue .: "number"
  url <- objectValue .: "html_url"
  state <- objectValue .: "state"
  headValue <- objectValue .: "head" :: Parser Value
  (headRef, headSha, headRepoId) <- either fail pure $
    parseEither
      (withObject "head" $ \headObject -> do
        ref <- headObject .: "ref"
        sha <- headObject .: "sha"
        repoValue <- headObject .: "repo" :: Parser Value
        repoId <- either fail pure (parseEither (withObject "repo" (.: "id")) repoValue)
        pure (ref, sha, repoId))
      headValue
  baseValue <- objectValue .: "base" :: Parser Value
  (baseRef, baseRepoId) <- either fail pure $
    parseEither
      (withObject "base" $ \baseObject -> do
        ref <- baseObject .: "ref"
        repoValue <- baseObject .: "repo" :: Parser Value
        repoId <- either fail pure (parseEither (withObject "repo" (.: "id")) repoValue)
        pure (ref, repoId))
      baseValue
  userValue <- objectValue .: "user" :: Parser Value
  (creatorLogin, creatorId) <- either fail pure $
    parseEither
      (withObject "user" $ \userObject -> do
        login <- userObject .: "login"
        userIdentifier <- userObject .: "id"
        pure (login, userIdentifier))
      userValue
  unless (identifier > 0 && number > 0 && headRepoId > 0 && baseRepoId > 0 && creatorId > 0 && not (T.null url)) (fail "invalid pull request identity")
  pure
    PullRequestIdentity
      { pullRequestId = identifier
      , pullRequestNumber = number
      , pullRequestUrl = url
      , pullRequestState = state
      , pullRequestHeadRef = headRef
      , pullRequestHeadSha = Just headSha
      , pullRequestHeadRepoId = headRepoId
      , pullRequestBaseRef = baseRef
      , pullRequestBaseRepoId = baseRepoId
      , pullRequestCreatorLogin = creatorLogin
      , pullRequestCreatorId = creatorId
      }

withValue :: String -> Value -> (Value -> Parser a) -> Either GitHubClientError a
withValue _ value parser = case parseEither parser value of
  Left _ -> Left GitHubClientInvalidResponse
  Right result -> Right result
