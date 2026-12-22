{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.GitHub.Gateway.Config
  ( GitHubGatewayConfig (..)
  , ValidatedGatewayConfig (..)
  , validateGitHubGatewayConfig
  , validateKeyFileOwner
  , requireValidGatewayConfig
  , withValidatedGatewayConfig
  ) where

import Control.Exception (IOException, try)
import Data.Bits ((.&.))
import Data.Char (isAsciiLower, isAsciiUpper, isControl, isDigit, isSpace)
import Data.Text (Text)
import qualified Data.Text as T
import System.FilePath (takeDirectory)
import System.IO (hPutStrLn, stderr)
import System.Posix.Files (FileStatus, fileMode, fileOwner, getFileStatus, isDirectory, isRegularFile)
import System.Posix.Types (UserID)
import System.Posix.User (getEffectiveUserID)
import Text.Read (readMaybe)

data GitHubGatewayConfig = GitHubGatewayConfig
  { gatewayBaseUrl :: Text
  , gatewayCaFile :: FilePath
  , gatewayClientCertificateFile :: FilePath
  , gatewayClientKeyFile :: FilePath
  , gatewayCurlPath :: FilePath
  , gatewayGitPath :: FilePath
  }
  deriving stock (Eq, Show)

validateGitHubGatewayConfig :: GitHubGatewayConfig -> IO (Either Text ())
validateGitHubGatewayConfig config =
  case validateGatewayPaths config of
    Left err -> pure (Left err)
    Right () -> validateGatewayCredentialFiles config

validateGatewayPaths :: GitHubGatewayConfig -> Either Text ()
validateGatewayPaths config = do
  validateGatewayBaseUrl (gatewayBaseUrl config)
  validateAbsoluteFile "gateway CA file" (gatewayCaFile config)
  validateAbsoluteFile "gateway client certificate file" (gatewayClientCertificateFile config)
  validateAbsoluteFile "gateway client key file" (gatewayClientKeyFile config)
  validateExecutable "gateway curl path" (gatewayCurlPath config)
  validateExecutable "gateway git path" (gatewayGitPath config)

validateGatewayCredentialFiles :: GitHubGatewayConfig -> IO (Either Text ())
validateGatewayCredentialFiles config = do
  effectiveUid <- getEffectiveUserID
  caResult <- validateCredentialFile "gateway CA file" (gatewayCaFile config)
  case caResult of
    Left err -> pure (Left err)
    Right () -> do
      certificateResult <- validateCredentialFile "gateway client certificate file" (gatewayClientCertificateFile config)
      case certificateResult of
        Left err -> pure (Left err)
        Right () -> validateKeyFile effectiveUid (gatewayClientKeyFile config)

validateCredentialFile :: String -> FilePath -> IO (Either Text ())
validateCredentialFile label path = do
  statusResult <- try (getFileStatus path) :: IO (Either IOException FileStatus)
  pure $ case statusResult of
    Left _ -> Left (T.pack (label <> " does not exist or cannot be inspected"))
    Right status
      | not (isRegularFile status) -> Left (T.pack (label <> " must be a regular file"))
      | fileMode status .&. 0o022 /= 0 -> Left (T.pack (label <> " must not be group or world writable"))
      | otherwise -> Right ()

validateKeyFile :: UserID -> FilePath -> IO (Either Text ())
validateKeyFile effectiveUid path = do
  statusResult <- try (getFileStatus path) :: IO (Either IOException FileStatus)
  case statusResult of
    Left _ -> pure (Left "gateway client key file does not exist or cannot be inspected")
    Right status
      | not (isRegularFile status) -> pure (Left "gateway client key file must be a regular file")
      | otherwise ->
          case validateKeyFileOwner (fileOwner status) effectiveUid of
            Left err -> pure (Left err)
            Right ()
              | fileMode status .&. 0o077 /= 0 ->
                  pure (Left "gateway client key file must not allow group or other access")
              | otherwise -> validateKeyParentDirectory path

validateKeyFileOwner :: UserID -> UserID -> Either Text ()
validateKeyFileOwner owner effectiveUid
  | owner == 0 || owner == effectiveUid = Right ()
  | otherwise = Left "gateway client key file must be owned by the effective user or root"

validateKeyParentDirectory :: FilePath -> IO (Either Text ())
validateKeyParentDirectory path = do
  statusResult <- try (getFileStatus (takeDirectory path)) :: IO (Either IOException FileStatus)
  pure $ case statusResult of
    Left _ -> Left "gateway client key file parent directory does not exist or cannot be inspected"
    Right status
      | not (isDirectory status) -> Left "gateway client key file parent directory is not a directory"
      | fileMode status .&. 0o022 /= 0 && fileMode status .&. 0o1000 == 0 ->
          Left "gateway client key file parent directory must not be group or world writable"
      | otherwise -> Right ()

newtype ValidatedGatewayConfig = ValidatedGatewayConfig GitHubGatewayConfig

requireValidGatewayConfig :: GitHubGatewayConfig -> Text -> IO (Either Text a) -> IO (Either Text a)
requireValidGatewayConfig config failure action =
  withValidatedGatewayConfig config failure (const action)

withValidatedGatewayConfig :: GitHubGatewayConfig -> Text -> (ValidatedGatewayConfig -> IO (Either Text a)) -> IO (Either Text a)
withValidatedGatewayConfig config failure action = do
  validation <- validateGatewayConfigFor failure config
  case validation of
    Left _ -> pure (Left failure)
    Right () -> action (ValidatedGatewayConfig config)

validateGatewayConfigFor :: Text -> GitHubGatewayConfig -> IO (Either Text ())
validateGatewayConfigFor failure config = do
  validation <- validateGitHubGatewayConfig config
  case validation of
    Left reason -> do
      hPutStrLn stderr ("gateway configuration invalid (" <> T.unpack failure <> "): " <> T.unpack (sanitizeGatewayFailureReason reason))
      pure (Left failure)
    Right () -> pure (Right ())

sanitizeGatewayFailureReason :: Text -> Text
sanitizeGatewayFailureReason = T.take 512 . T.map replaceControl
  where
    replaceControl c
      | isControl c || c == '\DEL' = ' '
      | otherwise = c

validateGatewayBaseUrl :: Text -> Either Text ()
validateGatewayBaseUrl raw
  | not ("https://" `T.isPrefixOf` raw) = Left "invalid gateway base URL"
  | T.any invalid raw = Left "invalid gateway base URL"
  | T.null rest || T.any (== '/') rest = Left "invalid gateway base URL"
  | T.any invalidAuthority rest = Left "invalid gateway base URL"
  | otherwise = validateAuthority rest
  where
    rest = T.drop 8 raw
    invalid c = isSpace c || isControl c || c == '@' || c == '?' || c == '#' || c == '\\'
    invalidAuthority c = isSpace c || isControl c || c == '@' || c == '?' || c == '#' || c == '\\'
    validateAuthority value =
      case breakLastColon value of
        (host, Nothing) -> validateHost host >> pure ()
        (host, Just portText)
          | T.null portText || not (T.all isDigit portText) -> Left "invalid gateway base URL"
          | otherwise ->
              case (readMaybe (T.unpack portText) :: Maybe Int) of
                Just port | port >= 1 && port <= 65535 -> validateHost host
                _ -> Left "invalid gateway base URL"
    validateHost host
      | T.null host = Left "invalid gateway base URL"
      | host == "." || host == ".." = Left "invalid gateway base URL"
      | T.isPrefixOf "." host || T.isSuffixOf "." host = Left "invalid gateway base URL"
      | T.isPrefixOf "-" host || T.isSuffixOf "-" host = Left "invalid gateway base URL"
      | not (T.all hostChar host) = Left "invalid gateway base URL"
      | otherwise = Right ()
    hostChar c = isAsciiLower c || isAsciiUpper c || isDigit c || c == '.' || c == '-'
    breakLastColon value =
      case T.breakOnEnd ":" value of
        (before, after)
          | T.null before -> (value, Nothing)
          | otherwise -> (T.dropEnd 1 before, Just after)

validateAbsoluteFile :: String -> FilePath -> Either Text ()
validateAbsoluteFile label path = case path of
  [] -> Left (T.pack (label <> " is empty"))
  '/' : _
    | any (\c -> c == '\NUL' || c == '\n' || c == '\r') path -> Left (T.pack (label <> " is invalid"))
    | otherwise -> Right ()
  _ -> Left (T.pack (label <> " must be absolute"))

validateExecutable :: String -> FilePath -> Either Text ()
validateExecutable label = validateAbsoluteFile label

