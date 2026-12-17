{-# LANGUAGE OverloadedStrings #-}

module GitHubProcessSpec (spec) where

import HomeAgents.GitHub.Client (GitHubHttpMethod (..), GitHubHttpRequest (..), GitHubHttpResponse)
import HomeAgents.GitHub.Process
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

  it "fails closed with a typed error when the curl executable is unavailable" $ do
    let request = GitHubHttpRequest GitHubGet "/repos/example/repo" Nothing Nothing
    curlTransport "/nonexistent/curl" "https://api.github.com" request
      `shouldReturn` Left "github_transport_failed"
