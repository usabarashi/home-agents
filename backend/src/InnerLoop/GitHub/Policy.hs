{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

module InnerLoop.GitHub.Policy
  ( PolicyTarget (..)
  , verifyPublicationPolicy
  ) where

import Control.Monad (forM)
import Data.Aeson (Value (..), withObject, (.:), (.:?))
import Data.Aeson.Types (Parser, parseEither)
import Data.Text (Text)
import qualified Data.Text as T
import InnerLoop.GitHub.Client
import InnerLoop.GitHub (TokenPurpose (..))

data PolicyTarget = PolicyTarget
  { policyInstallationId :: Integer
  , policyOwner :: Text
  , policyRepository :: Text
  , policyDefaultBranch :: Text
  , policyTaskBranchSample :: Text
  , policyAppId :: Integer
  }
  deriving stock (Eq, Show)

data Ruleset = Ruleset
  { rulesetTarget :: Text
  , rulesetEnforcement :: Text
  , rulesetInclude :: [Text]
  , rulesetExclude :: [Text]
  , rulesetRuleTypes :: [Text]
  , rulesetBypass :: [(Integer, Text, Text)]
  }
  deriving stock (Eq, Show)

verifyPublicationPolicy :: GitHubClient -> PolicyTarget -> IO (Either GitHubClientError ())
verifyPublicationPolicy client target = do
  tokenResult <- mintRepositoryTokenFor client TokenPolicyVerify (policyInstallationId target) (policyRepository target)
  case tokenResult of
    Left err -> pure (Left err)
    Right token -> do
      let basePath = "/repos/" <> policyOwner target <> "/" <> policyRepository target <> "/rulesets"
      listed <- gitHubJsonRequest client (GitHubHttpRequest GitHubGet (basePath <> "?includes_parents=true") (Just ("Bearer " <> token)) Nothing)
      case listed of
        Left err -> pure (Left err)
        Right (status, body)
          | status < 200 || status >= 300 -> pure (Left (GitHubClientPolicyViolation "rulesets_unavailable"))
          | otherwise -> case parseRulesetIds body of
              Left err -> pure (Left err)
              Right identifiers -> do
                details <- forM identifiers $ \identifier -> do
                  response <- gitHubJsonRequest client (GitHubHttpRequest GitHubGet (basePath <> "/" <> T.pack (show identifier) <> "?includes_parents=true") (Just ("Bearer " <> token)) Nothing)
                  pure $ case response of
                    Left err -> Left err
                    Right (detailStatus, detailBody)
                      | detailStatus < 200 || detailStatus >= 300 -> Right (Left (GitHubClientPolicyViolation "ruleset_unavailable"))
                      | otherwise -> case parseRuleset detailBody of
                          Left err -> Right (Left err)
                          Right ruleset -> Right (Right ruleset)
                pure $ case sequence details of
                  Left err -> Left err
                  Right outcomes -> case sequence outcomes of
                    Left err -> Left err
                    Right rulesets -> verifyRulesets target rulesets

parseRulesetIds :: Value -> Either GitHubClientError [Integer]
parseRulesetIds (Array values) = traverse parseId (foldr (:) [] values)
  where
    parseId value = withValue "ruleset" value (withObject "ruleset" (\objectValue -> do
      identifier <- objectValue .: "id"
      if identifier > 0 then pure identifier else fail "invalid ruleset id"))
parseRulesetIds _ = Left GitHubClientInvalidResponse

parseRuleset :: Value -> Either GitHubClientError Ruleset
parseRuleset value = withValue "ruleset" value (withObject "ruleset" $ \objectValue -> do
  target <- objectValue .: "target"
  enforcement <- objectValue .: "enforcement"
  conditionsValue <- objectValue .: "conditions" :: Parser Value
  (includePatterns, excludePatterns) <- either fail pure $
    parseEither
      ( withObject "conditions" $ \conditionsObject -> do
          refValue <- conditionsObject .: "ref_name" :: Parser Value
          either fail pure $
            parseEither
              ( withObject "ref_name" $ \refObject -> do
                  includePatterns <- refObject .: "include" :: Parser [Text]
                  excludePatterns <- refObject .:? "exclude" :: Parser (Maybe [Text])
                  pure (includePatterns, maybe [] id excludePatterns)
              )
              refValue
      )
      conditionsValue
  rulesValue <- objectValue .: "rules" :: Parser [Value]
  ruleTypes <- forM rulesValue $ \ruleValue ->
    either fail pure (parseEither (withObject "rule" (.: "type")) ruleValue)
  bypassValue <- objectValue .:? "bypass_actors" :: Parser (Maybe [Value])
  let bypassValues = maybe [] id bypassValue
  bypass <- forM bypassValues $ \entry ->
    either fail pure $
      parseEither
        ( withObject "bypass_actor" $ \bypassObject -> do
            actorId <- bypassObject .: "actor_id"
            actorType <- bypassObject .: "actor_type"
            bypassMode <- bypassObject .: "bypass_mode"
            pure (actorId, actorType, bypassMode)
        )
        entry
  pure Ruleset
    { rulesetTarget = target
    , rulesetEnforcement = enforcement
    , rulesetInclude = includePatterns
    , rulesetExclude = excludePatterns
    , rulesetRuleTypes = ruleTypes
    , rulesetBypass = bypass
    })

verifyRulesets :: PolicyTarget -> [Ruleset] -> Either GitHubClientError ()
verifyRulesets target rulesets =
  let activeBranchRulesets = filter (\ruleset -> rulesetEnforcement ruleset == "active" && rulesetTarget ruleset == "branch") rulesets
      matchesBranch branch ruleset = patternMatches (rulesetInclude ruleset) (rulesetExclude ruleset) branch target
      baseMatches = filter (matchesBranch (policyDefaultBranch target)) activeBranchRulesets
      taskMatches = filter (matchesBranch (policyTaskBranchSample target)) activeBranchRulesets
      appBypasses ruleset = any (\(actorId, actorType, _) -> actorId == policyAppId target && T.toLower actorType == "integration") (rulesetBypass ruleset)
      noAppBypass ruleset = not (appBypasses ruleset)
      hasRule name ruleset = name `elem` rulesetRuleTypes ruleset
      baseCompliance = any (\ruleset -> hasRule "deletion" ruleset && hasRule "non_fast_forward" ruleset && hasRule "update" ruleset && noAppBypass ruleset) baseMatches
      taskCompliance = any (\ruleset -> hasRule "deletion" ruleset && hasRule "non_fast_forward" ruleset && noAppBypass ruleset) taskMatches
      taskNamespace = any (\ruleset -> hasRule "update" ruleset && appBypasses ruleset && not (hasRule "deletion" ruleset) && not (hasRule "non_fast_forward" ruleset)) taskMatches
  in if not baseCompliance
       then Left (GitHubClientPolicyViolation "base_protection_unverified")
       else if not taskCompliance
         then Left (GitHubClientPolicyViolation "force_push_deletion_unverified")
         else if not taskNamespace
           then Left (GitHubClientPolicyViolation "task_namespace_unverified")
           else Right ()

patternMatches :: [Text] -> [Text] -> Text -> PolicyTarget -> Bool
patternMatches includes excludes branch target =
  any matches includes && not (any matches excludes)
  where
    ref = "refs/heads/" <> branch
    matches rawPattern =
      let patternValue =
            case rawPattern of
              "~DEFAULT_BRANCH" -> "refs/heads/" <> policyDefaultBranch target
              "~ALL" -> "**"
              value -> value
          candidates = [ref, branch]
       in any (globMatch patternValue) candidates || (not ("/" `T.isInfixOf` patternValue) && any (globMatch ("refs/heads/" <> patternValue)) candidates)

globMatch :: Text -> Text -> Bool
globMatch patternValue value = go (T.unpack patternValue) (T.unpack value)
  where
    go [] [] = True
    go [] _ = False
    go ('*' : '*' : rest) _ = any (go rest) (take (length (T.unpack value) + 1) (iterate dropOne (T.unpack value)))
    go ('*' : rest) (c : cs) = go rest (c : cs) || go ('*' : rest) cs
    go ('*' : rest) [] = go rest []
    go (p : ps) (c : cs) = p == c && go ps cs
    go _ _ = False
    dropOne [] = []
    dropOne (_ : rest) = rest

withValue :: String -> Value -> (Value -> Parser a) -> Either GitHubClientError a
withValue _ value parser = case parseEither parser value of
  Left _ -> Left GitHubClientInvalidResponse
  Right result -> Right result
