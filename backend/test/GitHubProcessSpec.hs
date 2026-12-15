{-# LANGUAGE OverloadedStrings #-}

module GitHubProcessSpec (spec) where

import Control.Exception (SomeException, try)
import qualified Data.Text as T
import InnerLoop.GitHub.Client (GitHubHttpMethod (..), GitHubHttpRequest (..), GitHubHttpResponse)
import InnerLoop.GitHub.Process
import Test.Hspec

spec :: Spec
spec = describe "GitHub process transport" $ do
  it "rejects unsafe API base URLs and headers before spawning curl" $ do
    let request = GitHubHttpRequest GitHubGet "/repos/example/repo" Nothing Nothing
    curlTransport "/nonexistent/curl" "http://api.github.com" request `shouldReturn` Left "invalid_api_base"
    curlTransport "/nonexistent/curl" "https://user@api.github.com" request `shouldReturn` Left "invalid_api_base"
    let badAuth = request {httpAuthorization = Just "Bearer bad\nheader"}
    curlTransport "/nonexistent/curl" "https://api.github.com" badAuth `shouldReturn` Left "invalid_authorization"
    let badPath = request {httpPath = "repos/example/repo"}
    curlTransport "/nonexistent/curl" "https://api.github.com" badPath `shouldReturn` Left "invalid_request"

  it "fails closed when the curl executable is unavailable" $ do
    let request = GitHubHttpRequest GitHubGet "/repos/example/repo" Nothing Nothing
    result <- try (curlTransport "/nonexistent/curl" "https://api.github.com" request) :: IO (Either SomeException (Either T.Text GitHubHttpResponse))
    case result of
      Left _ -> pure ()
      Right (Left _) -> pure ()
      Right (Right _) -> expectationFailure "unexpected success without curl"
