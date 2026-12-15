{-# LANGUAGE OverloadedStrings #-}

module GitHubGatewaySpec (spec) where

import qualified Data.Text as T
import InnerLoop.GitHub
import InnerLoop.GitHub.Gateway
import InnerLoop.Types (mkTaskId, taskIdText)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, removePathForcibly)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (setFileMode)
import Test.Hspec

spec :: Spec
spec = describe "external GitHub credential gateway consumer" $ do
  it "accepts an HTTPS gateway configuration and rejects unsafe or incomplete settings" $ withGatewayFixture $ \fixture -> do
    validateGitHubGatewayConfig (fixtureConfig fixture) `shouldBe` Right ()
    let bad base = validateGitHubGatewayConfig ((fixtureConfig fixture) {gatewayBaseUrl = base})
    mapM_
      (\base -> bad base `shouldSatisfy` isLeftText)
      [ "http://127.0.0.1:18443"
      , "https://user@127.0.0.1:18443"
      , "https://127.0.0.1:18443/"
      , "https://127.0.0.1:18443/path"
      , "https://127.0.0.1:18443?query"
      , "https://127.0.0.1:18443#fragment"
      , "https://127.0.0.1:0"
      , "https://127.0.0.1:65536"
      ]
    validateGitHubGatewayConfig ((fixtureConfig fixture) {gatewayCaFile = "relative.pem"}) `shouldSatisfy` isLeftText

  it "resolves a read-only repository through mTLS curl without redirects or client credentials" $ withGatewayFixture $ \fixture -> do
    writeResponse fixture 200 resolutionBody
    resolution <- resolveFixture fixture "https://github.com/ExampleOrg/Project"
    case resolution of
      Left err -> expectationFailure (T.unpack err)
      Right value -> do
        resolvedRepositoryId value `shouldBe` 9001
        resolvedRepositoryOwnerId value `shouldBe` 100
        resolvedRepositoryOwnerLogin value `shouldBe` "ExampleOrg"
        resolvedRepositoryName value `shouldBe` "Project"
        resolvedRepositoryInstallationId value `shouldBe` Nothing
        resolvedRepositoryCapability value `shouldBe` RepositoryReadOnly
        resolvedRepositoryDefaultBranch value `shouldBe` "main"
    args <- lines <$> readFile (fixtureDirectory fixture </> "curl-args.log")
    args `shouldContain` ["--proto", "=https"]
    args `shouldContain` ["--max-redirs", "0"]
    args `shouldContain` ["--cert", fixtureDirectory fixture </> "client.crt"]
    args `shouldContain` ["--key", fixtureDirectory fixture </> "client.key"]
    args `shouldContain` ["--cacert", fixtureDirectory fixture </> "ca.pem"]
    args `shouldContain` ["--url", "https://127.0.0.1:18443/v1/repositories/resolve"]
    args `shouldNotContain` ["--location"]
    args `shouldNotContain` ["-L"]
    body <- readFile (fixtureDirectory fixture </> "curl-stdin.log")
    body `shouldBe` "{\"repository_url\":\"https://github.com/ExampleOrg/Project\"}"
    body `shouldNotContain` "ghs_"

  it "rejects gateway contract violations and does not expose extra response fields" $ withGatewayFixture $ \fixture -> do
    writeResponse fixture 200 resolutionBody
    resolution <- resolveFixture fixture "https://github.com/OtherOrg/Project"
    resolution `shouldBe` Left "github_repository_denied"
    writeResponse fixture 200 (replaceFirst "\"installation_id\":null" "\"installation_id\":42" resolutionBody)
    resolveFixture fixture "https://github.com/ExampleOrg/Project" `shouldReturn` Left "github_invalid_response"
    writeResponse fixture 200 (replaceFirst "\"capability\":\"read_only\"" "\"capability\":\"editable\"" resolutionBody)
    resolveFixture fixture "https://github.com/ExampleOrg/Project" `shouldReturn` Left "github_invalid_response"
    writeResponse fixture 200 (addJsonField "token" "ghs_secret" resolutionBody)
    leaked <- resolveFixture fixture "https://github.com/ExampleOrg/Project"
    case leaked of
      Left err -> expectationFailure (T.unpack err)
      Right value -> do
        resolvedRepositoryId value `shouldBe` 9001
        show value `shouldNotContain` "ghs_secret"

  it "fails closed on denial, upstream availability, transport failure, and invalid responses" $ withGatewayFixture $ \fixture -> do
    writeResponse fixture 403 "{\"token\":\"ghs_secret\"}"
    resolveFixture fixture "https://github.com/ExampleOrg/Project" `shouldReturn` Left "github_repository_denied"
    writeResponse fixture 404 "{}"
    resolveFixture fixture "https://github.com/ExampleOrg/Project" `shouldReturn` Left "github_repository_denied"
    writeResponse fixture 503 "{\"token\":\"ghs_secret\"}"
    resolveFixture fixture "https://github.com/ExampleOrg/Project" `shouldReturn` Left "github_unavailable"
    writeResponse fixture 200 "not-json"
    resolveFixture fixture "https://github.com/ExampleOrg/Project" `shouldReturn` Left "github_invalid_response"
    setFakeCurlFailure fixture
    resolveFixture fixture "https://github.com/ExampleOrg/Project" `shouldReturn` Left "github_unavailable"
    removePathForcibly (fixtureDirectory fixture </> "curl-args.log")
    invalidConfigResult <- gatewayResolveRepository ((fixtureConfig fixture) {gatewayBaseUrl = "http://127.0.0.1:18443"}) (requestedRepository "https://github.com/ExampleOrg/Project")
    invalidConfigResult `shouldBe` Left "github_unavailable"
    doesFileExist (fixtureDirectory fixture </> "curl-args.log") `shouldReturn` False

  it "clones through the configured gateway URL with isolated Git settings and no fallback credentials" $ withGatewayFixture $ \fixture -> do
    let checkoutRoot = fixtureDirectory fixture </> "workspace"
        taskId = either (error . show) id (mkTaskId "task-clone")
    createDirectoryIfMissing True checkoutRoot
    result <- gatewayCloneRepository (fixtureConfig fixture) checkoutRoot taskId (requestedRepository "https://github.com/ExampleOrg/Project")
    result `shouldBe` Right ()
    gitArgs <- readFile (fixtureDirectory fixture </> "git-args.log")
    gitArgs `shouldContain` "https://127.0.0.1:18443/git/ExampleOrg/Project.git"
    gitArgs `shouldContain` ("http.sslCAInfo=" <> fixtureDirectory fixture </> "ca.pem")
    gitArgs `shouldContain` ("http.sslCert=" <> fixtureDirectory fixture </> "client.crt")
    gitArgs `shouldContain` ("http.sslKey=" <> fixtureDirectory fixture </> "client.key")
    gitArgs `shouldContain` "credential.helper="
    gitArgs `shouldContain` "http.followRedirects=false"
    gitArgs `shouldContain` "--depth=1"
    gitArgs `shouldContain` "--no-recurse-submodules"
    gitArgs `shouldNotContain` "Authorization"
    gitArgs `shouldNotContain` "ghs_"
    gitEnv <- readFile (fixtureDirectory fixture </> "git-env.log")
    gitEnv `shouldContain` "GIT_CONFIG_GLOBAL=/dev/null"
    gitEnv `shouldContain` "GIT_CONFIG_NOSYSTEM=1"
    gitEnv `shouldContain` "GIT_ALLOW_PROTOCOL=https"
    gitEnv `shouldContain` "GIT_TERMINAL_PROMPT=0"
    gitEnv `shouldNotContain` "https_proxy"
    gitEnv `shouldNotContain` "http_proxy"
    doesDirectoryExist (checkoutRoot </> T.unpack (taskIdText taskId)) `shouldReturn` True
    existing <- gatewayCloneRepository (fixtureConfig fixture) checkoutRoot taskId (requestedRepository "https://github.com/ExampleOrg/Project")
    existing `shouldBe` Left "workspace_exists"

  it "cleans the target and fails closed when the gateway clone fails" $ withGatewayFixture $ \fixture -> do
    setFakeGitFailure fixture
    let checkoutRoot = fixtureDirectory fixture </> "failed-workspace"
        taskId = either (error . show) id (mkTaskId "task-failed")
    createDirectoryIfMissing True checkoutRoot
    result <- gatewayCloneRepository (fixtureConfig fixture) checkoutRoot taskId (requestedRepository "https://github.com/ExampleOrg/Project")
    result `shouldBe` Left "github_checkout_failed"
    doesDirectoryExist (checkoutRoot </> "task-failed") `shouldReturn` False

resolutionBody :: String
resolutionBody =
  "{\"repository_id\":9001,\"owner_id\":100,\"owner_login\":\"ExampleOrg\",\"repository_name\":\"Project\",\"installation_id\":null,\"capability\":\"read_only\",\"default_branch\":\"main\"}"

replaceFirst :: String -> String -> String -> String
replaceFirst needle replacement haystack = go haystack
  where
    go [] = []
    go value@(char : rest)
      | take (length needle) value == needle = replacement <> drop (length needle) value
      | otherwise = char : go rest

addJsonField :: String -> String -> String -> String
addJsonField key value body =
  case reverse body of
    '}' : rest -> reverse rest <> ",\"" <> key <> "\":\"" <> value <> "\"}"
    _ -> body

isLeftText :: Either T.Text a -> Bool
isLeftText value = case value of
  Left _ -> True
  Right _ -> False

requestedRepository :: T.Text -> RepositoryUrl
requestedRepository raw = either (error . show) id (parseRepositoryUrl raw)

resolveFixture :: Fixture -> T.Text -> IO (Either T.Text RepositoryResolution)
resolveFixture fixture raw = gatewayResolveRepository (fixtureConfig fixture) (requestedRepository raw)

data Fixture = Fixture
  { fixtureDirectory :: FilePath
  , fixtureConfig :: GitHubGatewayConfig
  }

withGatewayFixture :: (Fixture -> IO a) -> IO a
withGatewayFixture action = withSystemTempDirectory "inner-loop-gateway" $ \directory -> do
  let fixtures = directory </> "fixtures"
      curlPath = fixtures </> "fake-curl"
      gitPath = fixtures </> "fake-git"
  createDirectoryIfMissing True fixtures
  mapM_ (\name -> writeFile (directory </> name) "dummy\n") ["ca.pem", "client.crt", "client.key"]
  writeFile (directory </> "response.status") "200"
  writeFile (directory </> "response.body") resolutionBody
  writeFile
    curlPath
    ( unlines
        [ "#!/bin/sh"
        , "set -eu"
        , "printf '%s\\n' \"$@\" > " <> shellQuote (directory </> "curl-args.log")
        , "cat > " <> shellQuote (directory </> "curl-stdin.log")
        , "if [ -f " <> shellQuote (directory </> "curl-fail") <> " ]; then exit 22; fi"
        , "cat " <> shellQuote (directory </> "response.body")
        , "printf '\\n%s' \"$(cat " <> shellQuote (directory </> "response.status") <> ")\""
        ]
    )
  writeFile
    gitPath
    ( unlines
        [ "#!/bin/sh"
        , "set -eu"
        , "printf '%s\\n' \"$@\" > " <> shellQuote (directory </> "git-args.log")
        , "printenv | sort > " <> shellQuote (directory </> "git-env.log")
        , "if [ -f " <> shellQuote (directory </> "git-fail") <> " ]; then exit 1; fi"
        , "last=\"\""
        , "for arg in \"$@\"; do last=\"$arg\"; done"
        , "mkdir -p \"$last\""
        , "printf 'ok\\n' > \"$last/README\""
        ]
    )
  setFileMode curlPath 0o755
  setFileMode gitPath 0o755
  action
    Fixture
      { fixtureDirectory = directory
      , fixtureConfig =
          GitHubGatewayConfig
            { gatewayBaseUrl = "https://127.0.0.1:18443"
            , gatewayCaFile = directory </> "ca.pem"
            , gatewayClientCertificateFile = directory </> "client.crt"
            , gatewayClientKeyFile = directory </> "client.key"
            , gatewayCurlPath = curlPath
            , gatewayGitPath = gitPath
            }
      }

shellQuote :: FilePath -> String
shellQuote value = "'" <> concatMap (\c -> if c == '\'' then "'\\''" else [c]) value <> "'"

writeResponse :: Fixture -> Int -> String -> IO ()
writeResponse fixture status body = do
  writeFile (fixtureDirectory fixture </> "response.status") (show status)
  writeFile (fixtureDirectory fixture </> "response.body") body

setFakeCurlFailure :: Fixture -> IO ()
setFakeCurlFailure fixture = writeFile (fixtureDirectory fixture </> "curl-fail") "fail"

setFakeGitFailure :: Fixture -> IO ()
setFakeGitFailure fixture = writeFile (fixtureDirectory fixture </> "git-fail") "fail"
