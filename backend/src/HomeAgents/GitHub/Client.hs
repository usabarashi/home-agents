{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.GitHub.Client
  ( GitHubHttpMethod (..)
  , GitHubHttpRequest (..)
  , GitHubHttpResponse (..)
  , GitHubClient (..)
  , GitHubClientError (..)
  , githubClientErrorCode
  , resolvePublicRepository
  ) where

import Data.Aeson (Value (..), eitherDecodeStrict', withObject, (.:))
import Data.Aeson.Types (Parser, parseEither)
import qualified Data.ByteString.Lazy as BL
import Data.Char (isControl, isSpace)
import Data.Text (Text)
import qualified Data.Text as T
import HomeAgents.GitHub
  ( GitHubError (..)
  , RepositoryResolution (..)
  , RepositoryUrl (..)
  , RepositoryCapability (..)
  , repositoryUrlKey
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

data GitHubClient = GitHubClient
  { githubHttp :: GitHubHttpRequest -> IO (Either Text GitHubHttpResponse)
  }

data GitHubClientError
  = GitHubClientHttpUnavailable Text
  | GitHubClientInvalidResponse
  | GitHubClientRequestDenied
  | GitHubClientPolicyError GitHubError
  deriving stock (Eq, Show)

githubClientErrorCode :: GitHubClientError -> Text
githubClientErrorCode err = case err of
  GitHubClientHttpUnavailable _ -> "github_unavailable"
  GitHubClientInvalidResponse -> "github_invalid_response"
  GitHubClientRequestDenied -> "github_repository_denied"
  GitHubClientPolicyError _ -> "github_policy_error"

maxGitHubResponseBytes :: Int
maxGitHubResponseBytes = 1024 * 1024

resolvePublicRepository :: GitHubClient -> RepositoryUrl -> IO (Either GitHubClientError RepositoryResolution)
resolvePublicRepository client requested = do
  response <- httpJson client (GitHubHttpRequest GitHubGet (repositoryPath requested) Nothing Nothing)
  case response of
    Left err -> pure (Left err)
    Right (200, body) -> pure (decodePublicRepository requested body)
    Right (404, _) -> pure (Left GitHubClientRequestDenied)
    Right (403, _) -> pure (Left (GitHubClientHttpUnavailable "anonymous GitHub API access denied or rate limited"))
    Right (429, _) -> pure (Left (GitHubClientHttpUnavailable "anonymous GitHub API rate limit exceeded"))
    Right (status, _) -> pure (Left (GitHubClientHttpUnavailable ("status " <> T.pack (show status))))

httpJson :: GitHubClient -> GitHubHttpRequest -> IO (Either GitHubClientError (Int, Value))
httpJson client request
  | not (validRequestPath (httpPath request)) = pure (Left GitHubClientInvalidResponse)
  | otherwise = do
      result <- githubHttp client request
      pure $ case result of
        Left message -> Left (GitHubClientHttpUnavailable message)
        Right response
          | BL.length (httpBodyBytes response) > fromIntegral maxGitHubResponseBytes ->
              Left GitHubClientInvalidResponse
          | httpStatus response < 200 || httpStatus response >= 300 ->
              Right (httpStatus response, Object mempty)
          | httpStatus response == 204 -> Right (204, Object mempty)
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

decodePublicRepository :: RepositoryUrl -> Value -> Either GitHubClientError RepositoryResolution
decodePublicRepository requested value =
  withValue value $ withObject "repository" $ \objectValue -> do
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
    if identifier <= 0 || ownerIdentifier <= 0 || T.null name || T.null ownerLogin
      then fail "invalid repository identity"
      else pure ()
    if repositoryUrlKey requested /= (T.toLower ownerLogin, T.toLower name)
      then fail "repository identity mismatch"
      else pure ()
    if private
      then fail "private repository"
      else pure ()
    if not (validDefaultBranch defaultBranch)
      then fail "invalid default branch"
      else pure ()
    pure
      RepositoryResolution
        { resolvedRepositoryId = identifier
        , resolvedRepositoryOwnerId = ownerIdentifier
        , resolvedRepositoryOwnerLogin = ownerLogin
        , resolvedRepositoryName = name
        , resolvedRepositoryInstallationId = Nothing
        , resolvedRepositoryCapability = RepositoryReadOnly
        , resolvedRepositoryDefaultBranch = defaultBranch
        }

withValue :: Value -> (Value -> Parser a) -> Either GitHubClientError a
withValue value parser =
  case parseEither parser value of
    Left err
      | "repository identity mismatch" `T.isInfixOf` T.pack err -> Left (GitHubClientPolicyError GitHubRepositoryIdentityMismatch)
      | "private repository" `T.isInfixOf` T.pack err -> Left (GitHubClientPolicyError GitHubRepositoryPrivate)
      | "invalid default branch" `T.isInfixOf` T.pack err -> Left (GitHubClientPolicyError GitHubInvalidDefaultBranch)
      | otherwise -> Left GitHubClientInvalidResponse
    Right result -> Right result

validDefaultBranch :: Text -> Bool
validDefaultBranch branch =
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
    && not (T.any forbidden branch)
  where
    forbidden c = isSpace c || isControl c || c `elem` ("~^:?*[\\" :: String)
