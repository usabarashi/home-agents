{-# LANGUAGE OverloadedStrings #-}

module PolicySpec (spec) where

import Data.Aeson (encode, object, (.=))
import qualified Data.Aeson as Aeson
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import InnerLoop.GitHub (AllowedInstallation (..), TokenPurpose (..), tokenPermissions)
import InnerLoop.GitHub.Client
import InnerLoop.GitHub.Policy
import qualified Data.Set as Set
import Test.Hspec

spec :: Spec
spec = describe "GitHub publication policy verification" $ do
  it "accepts verified base protection, force/delete protection, and scoped task namespace" $ do
    requestsRef <- newIORef []
    result <- runPolicy requestsRef successRulesets
    result `shouldBe` Right ()
    requests <- readIORef requestsRef
    length (filter (\request -> httpMethod request == GitHubPost && "/access_tokens" `suffixOf` httpPath request) requests) `shouldBe` 1

  it "rejects base protection that lets the App bypass it" $ do
    requestsRef <- newIORef []
    result <- runPolicy requestsRef [baseRuleset {bypass = [object ["actor_id" .= (42 :: Integer), "actor_type" .= ("Integration" :: Text), "bypass_mode" .= ("always" :: Text)]]}, forceRuleset, namespaceRuleset]
    result `shouldBe` Left (GitHubClientPolicyViolation "base_protection_unverified")

  it "rejects a namespace ruleset that also weakens deletion protection" $ do
    requestsRef <- newIORef []
    result <- runPolicy requestsRef (rulesetsWith (Just (namespaceRuleset {rules = ruleNames ["update", "deletion"]})))
    result `shouldBe` Left (GitHubClientPolicyViolation "task_namespace_unverified")

  it "fails closed when rulesets cannot be listed" $ do
    requestsRef <- newIORef []
    let handler request
          | httpPath request == "/app/installations/70/access_tokens" = pure (Right (GitHubHttpResponse 201 (encode tokenResponse)))
          | otherwise = pure (Right (GitHubHttpResponse 503 (encode (object []))))
    let client = testClient requestsRef handler
    result <- verifyPublicationPolicy client target
    result `shouldBe` Left (GitHubClientPolicyViolation "rulesets_unavailable")

  it "rejects a missing task namespace exception" $ do
    requestsRef <- newIORef []
    result <- runPolicy requestsRef (rulesetsWith Nothing)
    result `shouldBe` Left (GitHubClientPolicyViolation "task_namespace_unverified")

-- Helpers

data Rule = Rule
  { ruleTarget :: Text
  , enforcement :: Text
  , include :: [Text]
  , rules :: [Text]
  , bypass :: [Aeson.Value]
  }

ruleNames :: [Text] -> [Text]
ruleNames = id

baseRuleset :: Rule
baseRuleset = Rule "branch" "active" ["~DEFAULT_BRANCH"] ["deletion", "non_fast_forward", "update"] []

namespaceRuleset :: Rule
namespaceRuleset =
  Rule
    { ruleTarget = "branch"
    , enforcement = "active"
    , include = ["inner-loop/**"]
    , rules = ["update"]
    , bypass = [object ["actor_id" .= (42 :: Integer), "actor_type" .= ("Integration" :: Text), "bypass_mode" .= ("always" :: Text)]]
    }

forceRuleset :: Rule
forceRuleset = Rule "branch" "active" ["~ALL"] ["deletion", "non_fast_forward"] []

rulesetsWith :: Maybe Rule -> [Rule]
rulesetsWith namespace = [baseRuleset, forceRuleset] ++ maybe [] pure namespace

successRulesets :: [Rule]
successRulesets = rulesetsWith (Just namespaceRuleset)

runPolicy :: IORef [GitHubHttpRequest] -> [Rule] -> IO (Either GitHubClientError ())
runPolicy requestsRef rulesets = do
  let handler request
        | httpPath request == "/app/installations/70/access_tokens" = pure (Right (GitHubHttpResponse 201 (encode tokenResponse)))
        | httpPath request == "/repos/example/project/rulesets?includes_parents=true" =
            pure (Right (GitHubHttpResponse 200 (encode (map (\index -> object ["id" .= (index :: Integer)]) [1 .. fromIntegral (length rulesets)]))))
        | "/repos/example/project/rulesets/" `prefixOf` httpPath request =
            let pathText = T.unpack (httpPath request)
                identifier = read (takeWhile (/= '?') (drop (length ("/repos/example/project/rulesets/" :: String)) pathText)) :: Int
             in pure (Right (GitHubHttpResponse 200 (encode (rulesetJson (rulesets !! (identifier - 1))))))
        | otherwise = pure (Left "unexpected request")
  verifyPublicationPolicy (testClient requestsRef handler) target

rulesetJson :: Rule -> Aeson.Value
rulesetJson rule =
  object
    [ "target" .= ruleTarget rule
    , "enforcement" .= enforcement rule
    , "conditions" .= object ["ref_name" .= object ["include" .= include rule, "exclude" .= ([] :: [Text])]]
    , "rules" .= map (\ruleType -> object ["type" .= ruleType]) (rules rule)
    , "bypass_actors" .= bypass rule
    ]

testClient :: IORef [GitHubHttpRequest] -> (GitHubHttpRequest -> IO (Either Text GitHubHttpResponse)) -> GitHubClient
testClient requestsRef handler =
  GitHubClient
    { githubHttp = \request -> modifyIORef' requestsRef (++ [request]) >> handler request
    , githubSignJwt = \_ -> pure (Right "jwt")
    , githubNow = pure t0
    , githubAppId = 42
    , githubAllowedInstallations = Set.singleton (AllowedInstallation 70 100 "example")
    }

tokenResponse :: Aeson.Value
tokenResponse =
  object
    [ "token" .= ("installation-token" :: Text)
    , "expires_at" .= ("2026-12-15T01:00:00Z" :: Text)
    , "permissions" .= tokenPermissions TokenPolicyVerify
    ]

target :: PolicyTarget
target =
  PolicyTarget
    { policyInstallationId = 70
    , policyOwner = "example"
    , policyRepository = "project"
    , policyDefaultBranch = "main"
    , policyTaskBranchSample = "inner-loop/task-1"
    , policyAppId = 42
    }

t0 :: UTCTime
t0 = UTCTime (fromGregorian 2026 12 15) 0

prefixOf :: String -> Text -> Bool
prefixOf prefix value = take (length prefix) (T.unpack value) == prefix

suffixOf :: String -> Text -> Bool
suffixOf suffix value = reverse (take (length suffix) (reverse (T.unpack value))) == suffix
