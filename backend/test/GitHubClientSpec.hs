{-# LANGUAGE OverloadedStrings #-}

module GitHubClientSpec (spec) where

import Data.Aeson (encode, object, (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Text as T
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import qualified Data.ByteString.Lazy as BL
import HomeAgents.GitHub
import HomeAgents.GitHub.Client
import Test.Hspec

spec :: Spec
spec = describe "anonymous public GitHub repository resolution" $ do
  it "resolves a public repository anonymously as read-only" $ do
    requestsRef <- newIORef []
    let handler request = do
          httpMethod request `shouldBe` GitHubGet
          httpAuthorization request `shouldBe` Nothing
          httpBody request `shouldBe` Nothing
          pure (Right (GitHubHttpResponse 200 (encode (repositoryValue "public" 9002 False))))
    (result, requests) <- runClient requestsRef handler (url "https://github.com/example/public")
    case result of
      Left err -> expectationFailure (show err)
      Right resolution -> do
        resolvedRepositoryId resolution `shouldBe` 9002
        resolvedRepositoryOwnerId resolution `shouldBe` 100
        resolvedRepositoryOwnerLogin resolution `shouldBe` "example"
        resolvedRepositoryName resolution `shouldBe` "public"
        resolvedRepositoryCapability resolution `shouldBe` RepositoryReadOnly
        resolvedRepositoryInstallationId resolution `shouldBe` Nothing
        resolvedRepositoryDefaultBranch resolution `shouldBe` "main"
    map httpPath requests `shouldBe` ["/repos/example/public"]

  it "rejects private repositories, identity mismatches, and invalid responses" $ do
    requestsRef <- newIORef []
    let repositoryResponse value status body =
          GitHubHttpResponse status (if body then encode value else BL.empty)
    check requestsRef (repositoryResponse (repositoryValue "private" 9003 True) 200 True) (url "https://github.com/example/private")
      `shouldReturn` Left (GitHubClientPolicyError GitHubRepositoryPrivate)
    check requestsRef (repositoryResponse (repositoryValue "other" 9004 False) 200 True) (url "https://github.com/example/public")
      `shouldReturn` Left (GitHubClientPolicyError GitHubRepositoryIdentityMismatch)
    check requestsRef (GitHubHttpResponse 200 "not-json") (url "https://github.com/example/public")
      `shouldReturn` Left GitHubClientInvalidResponse

  it "maps anonymous API errors without retrying or authenticating" $ do
    requestsRef <- newIORef []
    result <- checkWithRequests requestsRef (GitHubHttpResponse 404 (encode (object []))) (url "https://github.com/example/public")
    fst result `shouldBe` Left GitHubClientRequestDenied
    assertAnonymousSingleRequest (snd result)
    requestsRef2 <- newIORef []
    result2 <- checkWithRequests requestsRef2 (GitHubHttpResponse 403 (encode (object []))) (url "https://github.com/example/public")
    fst result2 `shouldBe` Left (GitHubClientHttpUnavailable "anonymous GitHub API access denied or rate limited")
    assertAnonymousSingleRequest (snd result2)
    requestsRef3 <- newIORef []
    result3 <- checkWithRequests requestsRef3 (GitHubHttpResponse 429 (encode (object []))) (url "https://github.com/example/public")
    fst result3 `shouldBe` Left (GitHubClientHttpUnavailable "anonymous GitHub API rate limit exceeded")
    assertAnonymousSingleRequest (snd result3)

url :: T.Text -> RepositoryUrl
url raw = either (error . show) id (parseRepositoryUrl raw)

check :: IORef [GitHubHttpRequest] -> GitHubHttpResponse -> RepositoryUrl -> IO (Either GitHubClientError RepositoryResolution)
check requestsRef response requested =
  fst <$> runClient requestsRef (\_ -> pure (Right response)) requested

checkWithRequests :: IORef [GitHubHttpRequest] -> GitHubHttpResponse -> RepositoryUrl -> IO (Either GitHubClientError RepositoryResolution, [GitHubHttpRequest])
checkWithRequests requestsRef response requested =
  runClient requestsRef (\_ -> pure (Right response)) requested

assertAnonymousSingleRequest :: [GitHubHttpRequest] -> Expectation
assertAnonymousSingleRequest requests = do
  length requests `shouldBe` 1
  map (\request -> httpAuthorization request) requests `shouldBe` [Nothing]

runClient :: IORef [GitHubHttpRequest] -> (GitHubHttpRequest -> IO (Either T.Text GitHubHttpResponse)) -> RepositoryUrl -> IO (Either GitHubClientError RepositoryResolution, [GitHubHttpRequest])
runClient requestsRef handler requested = do
  let client =
        GitHubClient
          { githubHttp = \request -> modifyIORef' requestsRef (++ [request]) >> handler request
          }
  result <- resolvePublicRepository client requested
  requests <- readIORef requestsRef
  pure (result, requests)

repositoryValue :: T.Text -> Integer -> Bool -> Aeson.Value
repositoryValue name identifier private =
  object
    [ "id" .= identifier
    , "name" .= name
    , "owner" .= object ["id" .= (100 :: Integer), "login" .= ("example" :: T.Text)]
    , "private" .= private
    , "default_branch" .= ("main" :: T.Text)
    ]
