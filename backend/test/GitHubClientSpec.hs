{-# LANGUAGE OverloadedStrings #-}

module GitHubClientSpec (spec) where

import Data.Aeson (Value, encode, object, (.=))
import qualified Data.Aeson as Data.Aeson
import qualified Data.Aeson.Key as Key
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import InnerLoop.GitHub
import InnerLoop.GitHub.Client
import System.Timeout (timeout)
import Test.Hspec

spec :: Spec
spec = describe "GitHub API repository resolution" $ do
  it "resolves a selected installed repository through a downscoped read token" $ do
    requestsRef <- newIORef []
    let handler request
          | httpPath request == "/repos/example/private/installation" = do
              httpAuthorization request `shouldBe` Just "Bearer jwt-token"
              httpMethod request `shouldBe` GitHubGet
              pure (Right (response 200 (object ["id" .= (70 :: Integer)])))
          | httpPath request == "/app/installations/70" = do
              httpAuthorization request `shouldBe` Just "Bearer jwt-token"
              pure (Right (response 200 (installationJson 70 100 "example" "selected" Nothing)))
          | httpPath request == "/app/installations/70/access_tokens" = do
              httpMethod request `shouldBe` GitHubPost
              httpAuthorization request `shouldBe` Just "Bearer jwt-token"
              httpBody request
                `shouldBe` Just
                  ( object
                      [ "repositories" .= ["private" :: Text]
                      , "permissions" .= object ["contents" .= ("read" :: Text)]
                      ]
                  )
              pure (Right (response 201 tokenValue))
          | httpPath request == "/repos/example/private" = do
              httpAuthorization request `shouldBe` Just "Bearer installation-token"
              pure (Right (response 200 (repositoryValue "private" 9001 True)))
          | otherwise = expectationFailure ("unexpected request: " ++ show request) >> pure (Left "unexpected")
    (result, requests) <- runClient requestsRef handler $ \client ->
      resolveRepository client (url "https://github.com/example/private")
    case result of
      Left err -> expectationFailure (show err)
      Right resolution -> do
        resolvedRepositoryId resolution `shouldBe` 9001
        resolvedRepositoryOwnerId resolution `shouldBe` 100
        resolvedRepositoryOwnerLogin resolution `shouldBe` "example"
        resolvedRepositoryName resolution `shouldBe` "private"
        resolvedRepositoryInstallationId resolution `shouldBe` Just 70
        resolvedRepositoryCapability resolution `shouldBe` RepositoryEditable
        resolvedRepositoryDefaultBranch resolution `shouldBe` "main"
    map httpPath requests
      `shouldBe` [ "/repos/example/private/installation"
                 , "/app/installations/70"
                 , "/app/installations/70/access_tokens"
                 , "/repos/example/private"
                 ]

  it "resolves an unselected public repository anonymously as read-only" $ do
    requestsRef <- newIORef []
    let handler request
          | httpPath request == "/repos/example/public/installation" = pure (Right (response 404 (object [])))
          | httpPath request == "/repos/example/public" = do
              httpAuthorization request `shouldBe` Nothing
              pure (Right (response 200 (repositoryValue "public" 9002 False)))
          | otherwise = expectationFailure ("unexpected request: " ++ show request) >> pure (Left "unexpected")
    (result, requests) <- runClient requestsRef handler $ \client ->
      resolveRepository client (url "https://github.com/example/public")
    case result of
      Left err -> expectationFailure (show err)
      Right resolution -> do
        resolvedRepositoryId resolution `shouldBe` 9002
        resolvedRepositoryCapability resolution `shouldBe` RepositoryReadOnly
        resolvedRepositoryInstallationId resolution `shouldBe` Nothing
    map httpPath requests `shouldBe` ["/repos/example/public/installation", "/repos/example/public"]

  it "denies an unselected private repository without falling back to an installation token" $ do
    requestsRef <- newIORef []
    let handler request
          | httpPath request == "/repos/example/private/installation" = pure (Right (response 404 (object [])))
          | httpPath request == "/repos/example/private" = do
              httpAuthorization request `shouldBe` Nothing
              pure (Right (response 404 (object [])))
          | otherwise = expectationFailure ("unexpected request: " ++ show request) >> pure (Left "unexpected")
    (result, _) <- runClient requestsRef handler $ \client ->
      resolveRepository client (url "https://github.com/example/private")
    result `shouldBe` Left GitHubClientRequestDenied

  it "fails closed on every installation policy violation without minting a token" $ do
    let cases =
          [ ("all repositories", allowedInstallations, 42, installationJson 70 100 "example" "all" Nothing, Left (GitHubClientPolicyError GitHubInstallationScopeAll))
          , ("suspended", allowedInstallations, 42, installationJson 70 100 "example" "selected" (Just "2026-12-15T00:00:00Z"), Left (GitHubClientPolicyError GitHubInstallationSuspended))
          , ("not allowed", Set.empty, 42, installationJson 70 100 "example" "selected" Nothing, Left (GitHubClientPolicyError GitHubInstallationNotAllowed))
          , ("app identity mismatch", allowedInstallations, 43, installationJson 70 100 "example" "selected" Nothing, Left GitHubClientAppIdentityMismatch)
          ]
    mapM_
      (\(label, allowed, appIdentifier, installationBody, expected) -> do
        requestsRef <- newIORef []
        let handler request
              | httpPath request == "/repos/example/private/installation" = pure (Right (response 200 (object ["id" .= (70 :: Integer)])))
              | httpPath request == "/app/installations/70" = pure (Right (response 200 installationBody))
              | otherwise = expectationFailure (label ++ ": unexpected request " ++ show request) >> pure (Left "unexpected")
        (result, requests) <- runClientWith requestsRef allowed appIdentifier handler $ \client ->
          resolveRepository client (url "https://github.com/example/private")
        result `shouldBe` expected
        map httpPath requests `shouldBe` ["/repos/example/private/installation", "/app/installations/70"]
      )
      cases

  it "fails closed on installation lookup errors" $ do
    requestsRef <- newIORef []
    let handler request
          | httpPath request == "/repos/example/private/installation" = pure (Right (response 500 (object [])))
          | otherwise = expectationFailure ("unexpected request: " ++ show request) >> pure (Left "unexpected")
    (result, requests) <- runClient requestsRef handler $ \client ->
      resolveRepository client (url "https://github.com/example/private")
    case result of
      Left (GitHubClientHttpUnavailable _) -> pure ()
      other -> expectationFailure ("unexpected lookup result: " ++ show other)
    map httpPath requests `shouldBe` ["/repos/example/private/installation"]

  it "rejects unsafe token permissions and does not fetch the repository" $ do
    requestsRef <- newIORef []
    let badToken =
          object
            [ "token" .= ("installation-token" :: Text)
            , "expires_at" .= ("2026-12-15T01:00:00Z" :: Text)
            , "permissions" .= object ["administration" .= ("read" :: Text)]
            ]
        handler request
          | httpPath request == "/repos/example/private/installation" = pure (Right (response 200 (object ["id" .= (70 :: Integer)])))
          | httpPath request == "/app/installations/70" = pure (Right (response 200 (installationJson 70 100 "example" "selected" Nothing)))
          | httpPath request == "/app/installations/70/access_tokens" = pure (Right (response 201 badToken))
          | otherwise = expectationFailure ("unexpected request: " ++ show request) >> pure (Left "unexpected")
    (result, requests) <- runClient requestsRef handler $ \client ->
      resolveRepository client (url "https://github.com/example/private")
    result `shouldBe` Left GitHubClientInvalidResponse
    map httpPath requests `shouldSatisfy` (notElem "/repos/example/private")

  it "rejects an expired installation token" $ do
    requestsRef <- newIORef []
    let expiredToken =
          object
            [ "token" .= ("installation-token" :: Text)
            , "expires_at" .= ("2026-12-14T23:00:00Z" :: Text)
            , "permissions" .= object ["contents" .= ("read" :: Text)]
            ]
        handler request
          | httpPath request == "/repos/example/private/installation" = pure (Right (response 200 (object ["id" .= (70 :: Integer)])))
          | httpPath request == "/app/installations/70" = pure (Right (response 200 (installationJson 70 100 "example" "selected" Nothing)))
          | httpPath request == "/app/installations/70/access_tokens" = pure (Right (response 201 expiredToken))
          | otherwise = expectationFailure ("unexpected request: " ++ show request) >> pure (Left "unexpected")
    (result, _) <- runClient requestsRef handler $ \client ->
      resolveRepository client (url "https://github.com/example/private")
    result `shouldBe` Left GitHubClientInvalidResponse

  it "fails before any HTTP call when JWT signing fails" $ do
    requestsRef <- newIORef []
    let handler _ = expectationFailure "HTTP must not be called" >> pure (Left "unexpected")
        client = (baseClient requestsRef handler) {githubSignJwt = \_ -> pure (Left "sign failed")}
    result <- resolveRepository client (url "https://github.com/example/private")
    result `shouldBe` Left GitHubClientJwtFailed
    readIORef requestsRef `shouldReturn` []

  it "rejects a repository identity mismatch after token use" $ do
    requestsRef <- newIORef []
    let handler request
          | httpPath request == "/repos/example/private/installation" = pure (Right (response 200 (object ["id" .= (70 :: Integer)])))
          | httpPath request == "/app/installations/70" = pure (Right (response 200 (installationJson 70 100 "example" "selected" Nothing)))
          | httpPath request == "/app/installations/70/access_tokens" = pure (Right (response 201 tokenValue))
          | httpPath request == "/repos/example/private" = pure (Right (response 200 (repositoryValue "other" 9001 True)))
          | otherwise = expectationFailure ("unexpected request: " ++ show request) >> pure (Left "unexpected")
    (result, _) <- runClient requestsRef handler $ \client ->
      resolveRepository client (url "https://github.com/example/private")
    result `shouldBe` Left (GitHubClientPolicyError GitHubRepositoryIdentityMismatch)

  it "creates a draft pull request with a pull_requests:write token" $ do
    requestsRef <- newIORef []
    let handler request
          | httpPath request == "/app/installations/70/access_tokens" = do
              httpMethod request `shouldBe` GitHubPost
              httpBody request
                `shouldBe` Just
                  ( object
                      [ "repositories" .= ["private" :: Text]
                      , "permissions" .= object ["pull_requests" .= ("write" :: Text)]
                      ]
                  )
              pure (Right (response 201 (permissionToken "pull_requests" "write")))
          | httpPath request == "/repos/example/private/pulls" = do
              httpMethod request `shouldBe` GitHubPost
              httpAuthorization request `shouldBe` Just "Bearer installation-token"
              httpBody request
                `shouldBe` Just
                  ( object
                      [ "title" .= ("inner-loop: task task-1" :: Text)
                      , "body" .= ("body" :: Text)
                      , "head" .= ("inner-loop/task-1" :: Text)
                      , "base" .= ("main" :: Text)
                      , "draft" .= True
                      ]
                  )
              pure (Right (response 201 pullRequestValue))
          | otherwise = expectationFailure ("unexpected request: " ++ show request) >> pure (Left "unexpected")
    (result, _) <- runClient requestsRef handler $ \client ->
      createPullRequest
        client
        PullRequestInput
          { pullRequestInputInstallationId = 70
          , pullRequestInputOwner = "example"
          , pullRequestInputRepository = "private"
          , pullRequestInputHead = "inner-loop/task-1"
          , pullRequestInputBase = "main"
          , pullRequestInputTitle = "inner-loop: task task-1"
          , pullRequestInputBody = "body"
          , pullRequestInputDraft = True
          }
    case result of
      Left err -> expectationFailure (show err)
      Right identity -> do
        pullRequestId identity `shouldBe` 8001
        pullRequestNumber identity `shouldBe` 12
        pullRequestCreatorLogin identity `shouldBe` "inner-loop-bot"
        pullRequestHeadRepoId identity `shouldBe` 9001
        pullRequestBaseRef identity `shouldBe` "main"

  it "looks up pull requests with an encoded head/base query and pull_requests:read token" $ do
    requestsRef <- newIORef []
    let handler request
          | httpPath request == "/app/installations/70/access_tokens" = do
              httpBody request
                `shouldBe` Just
                  ( object
                      [ "repositories" .= ["private" :: Text]
                      , "permissions" .= object ["pull_requests" .= ("read" :: Text)]
                      ]
                  )
              pure (Right (response 201 (permissionToken "pull_requests" "read")))
          | "/repos/example/private/pulls?state=all&head=example%3Ainner-loop%2Ftask-1&base=main" == httpPath request = do
              httpMethod request `shouldBe` GitHubGet
              pure (Right (response 200 (Data.Aeson.toJSON [pullRequestValue])))
          | otherwise = expectationFailure ("unexpected request: " ++ show request) >> pure (Left "unexpected")
    (result, _) <- runClient requestsRef handler $ \client ->
      lookupPullRequests client 70 "example" "private" "inner-loop/task-1" "main"
    case result of
      Left err -> expectationFailure (show err)
      Right identities -> map pullRequestNumber identities `shouldBe` [12]

  it "resolves public repositories anonymously without signing an App JWT" $ do
    requestsRef <- newIORef []
    let handler request
          | httpPath request == "/repos/example/public" = do
              httpAuthorization request `shouldBe` Nothing
              httpMethod request `shouldBe` GitHubGet
              pure (Right (response 200 (repositoryValue "public" 9002 False)))
          | otherwise = expectationFailure ("unexpected request: " ++ show request) >> pure (Left "unexpected")
        client = (baseClient requestsRef handler) {githubSignJwt = \_ -> expectationFailure "JWT must not be signed" >> fail "unreachable"}
    result <- resolvePublicRepository client (url "https://github.com/example/public")
    case result of
      Left err -> expectationFailure (show err)
      Right resolution -> do
        resolvedRepositoryId resolution `shouldBe` 9002
        resolvedRepositoryCapability resolution `shouldBe` RepositoryReadOnly
        resolvedRepositoryInstallationId resolution `shouldBe` Nothing
    readIORef requestsRef `shouldReturn` [GitHubHttpRequest GitHubGet "/repos/example/public" Nothing Nothing]

  it "distinguishes anonymous repository denial from rate limits" $ do
    let cases =
          [ (404, Left GitHubClientRequestDenied)
          , (403, Left (GitHubClientHttpUnavailable "anonymous GitHub API access denied or rate limited"))
          , (429, Left (GitHubClientHttpUnavailable "anonymous GitHub API rate limit exceeded"))
          ]
    mapM_
      (\(status, expected) -> do
        requestsRef <- newIORef []
        let handler request
              | httpPath request == "/repos/example/public" = pure (Right (response status (object [])))
              | otherwise = expectationFailure ("unexpected request: " ++ show request) >> pure (Left "unexpected")
            client = (baseClient requestsRef handler) {githubSignJwt = \_ -> pure (Left "unexpected")}
        resolvePublicRepository client (url "https://github.com/example/public") `shouldReturn` expected
      )
      cases

  it "rejects a private repository from anonymous resolution" $ do
    requestsRef <- newIORef []
    let handler request
          | httpPath request == "/repos/example/private" = pure (Right (response 200 (repositoryValue "private" 9001 True)))
          | otherwise = expectationFailure ("unexpected request: " ++ show request) >> pure (Left "unexpected")
        client = (baseClient requestsRef handler) {githubSignJwt = \_ -> pure (Left "unexpected")}
    resolvePublicRepository client (url "https://github.com/example/private")
      `shouldReturn` Left (GitHubClientPolicyError GitHubRepositoryPrivate)

permissionToken :: Text -> Text -> Value
permissionToken permission value =
  object
    [ "token" .= ("installation-token" :: Text)
    , "expires_at" .= ("2026-12-15T01:00:00Z" :: Text)
    , "permissions" .= object [Key.fromText permission .= value]
    ]

pullRequestValue :: Value
pullRequestValue =
  object
    [ "id" .= (8001 :: Integer)
    , "number" .= (12 :: Integer)
    , "html_url" .= ("https://github.com/example/private/pull/12" :: Text)
    , "state" .= ("open" :: Text)
    , "head" .= object
        [ "ref" .= ("inner-loop/task-1" :: Text)
        , "sha" .= ("abc123" :: Text)
        , "repo" .= object ["id" .= (9001 :: Integer)]
        ]
    , "base" .= object
        [ "ref" .= ("main" :: Text)
        , "repo" .= object ["id" .= (9001 :: Integer)]
        ]
    , "user" .= object
        [ "login" .= ("inner-loop-bot" :: Text)
        , "id" .= (42 :: Integer)
        ]
    ]

t0 :: UTCTime
t0 = UTCTime (fromGregorian 2026 12 15) 0

response :: Int -> Value -> GitHubHttpResponse
response status body = GitHubHttpResponse status (encode body)

url :: Text -> RepositoryUrl
url raw = either (error . show) id (parseRepositoryUrl raw)

allowedInstallations :: Set AllowedInstallation
allowedInstallations =
  Set.singleton
    AllowedInstallation
      { allowedInstallationId = 70
      , allowedInstallationAccountId = 100
      , allowedInstallationAccountLogin = "example"
      }

baseClient :: IORef [GitHubHttpRequest] -> (GitHubHttpRequest -> IO (Either Text GitHubHttpResponse)) -> GitHubClient
baseClient requestsRef handler =
  GitHubClient
    { githubHttp = \request -> do
        modifyIORef' requestsRef (++ [request])
        handler request
    , githubSignJwt = \_ -> pure (Right "jwt-token")
    , githubNow = pure t0
    , githubAppId = 42
    , githubAllowedInstallations = allowedInstallations
    }

runClient :: IORef [GitHubHttpRequest] -> (GitHubHttpRequest -> IO (Either Text GitHubHttpResponse)) -> (GitHubClient -> IO a) -> IO (a, [GitHubHttpRequest])
runClient requestsRef handler action = do
  result <- timeout 5000000 (action (baseClient requestsRef handler)) >>= maybe (fail "test timed out") pure
  requests <- readIORef requestsRef
  pure (result, requests)

runClientWith :: IORef [GitHubHttpRequest] -> Set AllowedInstallation -> Integer -> (GitHubHttpRequest -> IO (Either Text GitHubHttpResponse)) -> (GitHubClient -> IO a) -> IO (a, [GitHubHttpRequest])
runClientWith requestsRef allowed appIdValue handler action = do
  let client = (baseClient requestsRef handler) {githubAllowedInstallations = allowed, githubAppId = appIdValue}
  result <- timeout 5000000 (action client) >>= maybe (fail "test timed out") pure
  requests <- readIORef requestsRef
  pure (result, requests)

installationJson :: Integer -> Integer -> Text -> Text -> Maybe Text -> Value
installationJson installationIdentifier accountIdentifier accountLogin selection suspended =
  object
    [ "id" .= installationIdentifier
    , "app_id" .= (42 :: Integer)
    , "account" .= object ["id" .= accountIdentifier, "login" .= accountLogin]
    , "repository_selection" .= selection
    , "suspended_at" .= suspended
    ]

tokenValue :: Value
tokenValue =
  object
    [ "token" .= ("installation-token" :: Text)
    , "expires_at" .= ("2026-12-15T01:00:00Z" :: Text)
    , "permissions" .= object ["contents" .= ("read" :: Text)]
    ]

repositoryValue :: Text -> Integer -> Bool -> Value
repositoryValue name identifier private =
  object
    [ "id" .= identifier
    , "name" .= name
    , "owner" .= object ["id" .= (100 :: Integer), "login" .= ("example" :: Text)]
    , "private" .= private
    , "default_branch" .= ("main" :: Text)
    ]
