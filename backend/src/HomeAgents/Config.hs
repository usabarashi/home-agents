{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.Config
  ( isLoopbackHost
  , parseModel
  , parsePort
  , parsePositiveIntBounded
  , parseWriteRepositories
  , filterGitConfigEnvironment
  ) where

import Data.Aeson (eitherDecodeStrict')
import Data.Char (isDigit, isSpace)
import Data.Maybe (fromMaybe)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Text.Read (readMaybe)

isLoopbackHost :: String -> Bool
isLoopbackHost host = host `elem` ["127.0.0.1", "localhost", "::1", "[::1]"]

parsePositiveIntBounded :: String -> Int -> String -> Either String Int
parsePositiveIntBounded name limit raw =
  case readMaybe raw of
    Just value
      | value > 0 && value <= limit -> Right value
      | otherwise -> Left (name <> " must be between 1 and " <> show limit)
    Nothing -> Left (name <> " must be a positive integer")

parsePort :: String -> Either String Int
parsePort = parsePositiveIntBounded "HOME_AGENTS_PORT" 65535

parseModel :: String -> Maybe String -> Either String String
parseModel fallback Nothing = Right fallback
parseModel _ (Just "") = Left "HOME_AGENTS_MODEL must not be empty"
parseModel _ (Just model) = Right model

parseWriteRepositories :: Maybe String -> Either String (Map Text Text)
parseWriteRepositories Nothing = Right Map.empty
parseWriteRepositories (Just raw) =
  case eitherDecodeStrict' (TE.encodeUtf8 (T.pack raw)) :: Either String (Map Text Text) of
    Left err -> Left ("invalid HOME_AGENTS_WRITE_REPOSITORIES JSON: " <> err)
    Right repositories -> Map.traverseWithKey validate repositories
  where
    validate key url
      | not (validRepositoryId key) = Left ("invalid repository id: " <> T.unpack key)
      | not (validRepositoryUrl url) = Left ("invalid repository URL for " <> T.unpack key)
      | otherwise = Right url

validRepositoryId :: Text -> Bool
validRepositoryId value =
  value /= "."
    && value /= ".."
    && not (T.null value)
    && T.all (\c -> isAsciiAlphaNum c || c `elem` ("-_." :: String)) value

validRepositoryUrl :: Text -> Bool
validRepositoryUrl value =
  "https://" `T.isPrefixOf` value
    && validAuthority authority
    && not (T.any invalidChar value)
  where
    authority = T.takeWhile (\c -> c /= '/' && c /= '?' && c /= '#') (T.drop 8 value)

validAuthority :: Text -> Bool
validAuthority authority =
  let (host, rest) = T.breakOn ":" authority
   in not (T.null host)
        && host /= "."
        && host /= ".."
        && validPort rest

validPort :: Text -> Bool
validPort rest
  | T.null rest = True
  | otherwise =
      let portPart = T.drop 1 rest
       in not (T.null portPart)
            && T.all isDigit portPart
            && case readMaybe (T.unpack portPart) :: Maybe Integer of
              Just port -> port > 0 && port <= 65535
              Nothing -> False

invalidChar :: Char -> Bool
invalidChar c = isSpace c || c == '@' || c < ' ' || c == '\DEL'

isAsciiAlphaNum :: Char -> Bool
isAsciiAlphaNum c =
  (c >= 'a' && c <= 'z')
    || (c >= 'A' && c <= 'Z')
    || (c >= '0' && c <= '9')

filterGitConfigEnvironment :: [(String, String)] -> [(String, String)]
filterGitConfigEnvironment environment =
  case lookup "GIT_CONFIG_COUNT" environment >>= parseCount of
    Just count
      | count >= 0 && count <= 3 && allValid count ->
          ("GIT_CONFIG_COUNT", show count)
            : concatMap entry [0 .. count - 1]
    _ -> []
  where
    parseCount raw = readMaybe raw :: Maybe Integer
    allValid count = all (\index -> isValid index) [0 .. count - 1]
    isValid index =
      case (lookup (keyName index) environment, lookup (valueName index) environment) of
        (Just _, Just _) -> True
        _ -> False
    entry index =
      [ (keyName index, fromMaybe "" (lookup (keyName index) environment))
      , (valueName index, fromMaybe "" (lookup (valueName index) environment))
      ]
    keyName index = "GIT_CONFIG_KEY_" <> show index
    valueName index = "GIT_CONFIG_VALUE_" <> show index
