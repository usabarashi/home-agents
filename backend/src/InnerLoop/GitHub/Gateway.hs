{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module InnerLoop.GitHub.Gateway
  ( GitHubGatewayConfig (..)
  , validateGitHubGatewayConfig
  , gatewayResolveRepository
  , gatewayCloneRepository
  ) where

import Control.Exception (IOException, bracket, mask, try)
import Control.Monad (void)
import Data.Aeson
  ( Value (..)
  , eitherDecodeStrict'
  , object
  , withObject
  , (.:)
  , (.:?)
  , (.=)
  )
import qualified Data.Aeson as Aeson
import Data.Aeson.Types (Parser, parseEither)
import Data.Char (isAsciiLower, isAsciiUpper, isControl, isDigit, isSpace)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BL
import Data.Text (Text)
import qualified Data.Text as T
import InnerLoop.GitHub
  ( RepositoryCapability (..)
  , RepositoryResolution (..)
  , RepositoryUrl (..)
  , repositoryUrlKey
  )
import InnerLoop.Types (TaskId, taskIdText)
import System.Directory (createDirectoryIfMissing, doesPathExist, removePathForcibly)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hClose)
import System.Posix.Files (setFileCreationMask)
import System.Process (CreateProcess (..), StdStream (..), createProcess, proc, terminateProcess, waitForProcess)
import System.Timeout (timeout)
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

validateGitHubGatewayConfig :: GitHubGatewayConfig -> Either Text ()
validateGitHubGatewayConfig config = do
  validateGatewayBaseUrl (gatewayBaseUrl config)
  validateAbsoluteFile "gateway CA file" (gatewayCaFile config)
  validateAbsoluteFile "gateway client certificate file" (gatewayClientCertificateFile config)
  validateAbsoluteFile "gateway client key file" (gatewayClientKeyFile config)
  validateExecutable "gateway curl path" (gatewayCurlPath config)
  validateExecutable "gateway git path" (gatewayGitPath config)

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
validateExecutable label path
  | null path = Left (T.pack (label <> " is empty"))
  | any (\c -> c == '\NUL' || c == '\n' || c == '\r') path = Left (T.pack (label <> " is invalid"))
  | otherwise = Right ()

gatewayResolveRepository :: GitHubGatewayConfig -> RepositoryUrl -> IO (Either Text RepositoryResolution)
gatewayResolveRepository config requested =
  case validateGitHubGatewayConfig config of
    Left _ -> pure (Left "github_unavailable")
    Right () -> do
      let endpoint = gatewayBaseUrl config <> "/v1/repositories/resolve"
          payload = BL.toStrict (Aeson.encode (object ["repository_url" .= renderRepositoryUrl requested]))
      response <- runGatewayCurl config endpoint payload
      pure (response >>= decodeGatewayResolution requested)

renderRepositoryUrl :: RepositoryUrl -> Text
renderRepositoryUrl requested =
  "https://github.com/" <> repositoryOwner requested <> "/" <> repositoryName requested

decodeGatewayResolution :: RepositoryUrl -> (Int, BS.ByteString) -> Either Text RepositoryResolution
decodeGatewayResolution requested (status, body)
  | status == 200 = do
      value <- case eitherDecodeStrict' body of
        Left _ -> Left "github_invalid_response"
        Right parsed -> Right parsed
      resolution <- either (const (Left "github_invalid_response")) Right (parseEither parseResolution value)
      validateResolution requested resolution
  | status `elem` [400, 401, 403, 404] = Left "github_repository_denied"
  | status == 429 || status >= 500 || status < 200 = Left "github_unavailable"
  | otherwise = Left "github_unavailable"

parseResolution :: Value -> Parser RepositoryResolution
parseResolution = withObject "gateway repository resolution" $ \objectValue -> do
  repositoryId <- objectValue .: "repository_id"
  ownerId <- objectValue .: "owner_id"
  ownerLogin <- objectValue .: "owner_login"
  repositoryNameValue <- objectValue .: "repository_name"
  installationId <- objectValue .:? "installation_id"
  capabilityTextValue <- objectValue .: "capability" :: Parser Text
  defaultBranch <- objectValue .: "default_branch"
  if capabilityTextValue /= "read_only"
    then fail "gateway capability must be read_only"
    else pure ()
  if maybe False (const True) (installationId :: Maybe Value)
    then fail "gateway read_only resolution must not carry an installation_id"
    else pure ()
  pure
    RepositoryResolution
      { resolvedRepositoryId = repositoryId
      , resolvedRepositoryOwnerId = ownerId
      , resolvedRepositoryOwnerLogin = ownerLogin
      , resolvedRepositoryName = repositoryNameValue
      , resolvedRepositoryInstallationId = Nothing
      , resolvedRepositoryCapability = RepositoryReadOnly
      , resolvedRepositoryDefaultBranch = defaultBranch
      }

validateResolution :: RepositoryUrl -> RepositoryResolution -> Either Text RepositoryResolution
validateResolution requested resolution
  | resolvedRepositoryId resolution <= 0 || resolvedRepositoryOwnerId resolution <= 0 = Left "github_invalid_response"
  | repositoryUrlKey requested /= (T.toLower (resolvedRepositoryOwnerLogin resolution), T.toLower (resolvedRepositoryName resolution)) =
      Left "github_repository_denied"
  | not (validBranch (resolvedRepositoryDefaultBranch resolution)) = Left "github_invalid_response"
  | otherwise = Right resolution
  where
    validBranch branch =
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
        && not (T.any (\c -> isSpace c || isControl c || c `elem` ("~^:?*[\\" :: String)) branch)

gatewayCloneRepository :: GitHubGatewayConfig -> FilePath -> TaskId -> RepositoryUrl -> IO (Either Text ())
gatewayCloneRepository config checkoutRoot tid requested =
  case validateGitHubGatewayConfig config of
    Left _ -> pure (Left "github_checkout_failed")
    Right () -> do
      let target = checkoutRoot </> T.unpack (taskIdText tid)
          cloneUrl = gatewayBaseUrl config <> "/git/" <> repositoryOwner requested <> "/" <> repositoryName requested <> ".git"
      createDirectoryIfMissing True checkoutRoot
      exists <- doesPathExist target
      if exists
        then pure (Left "workspace_exists")
        else do
          environment <- gatewayGitEnvironment checkoutRoot
          let configArgs =
                [ "-c", "credential.helper="
                , "-c", "core.askPass="
                , "-c", "http.followRedirects=false"
                , "-c", "core.sharedRepository=group"
                , "-c", "protocol.allow=never"
                , "-c", "protocol.https.allow=always"
                , "-c", "http.sslVerify=true"
                , "-c", "http.sslCAInfo=" <> gatewayCaFile config
                , "-c", "http.sslCert=" <> gatewayClientCertificateFile config
                , "-c", "http.sslKey=" <> gatewayClientKeyFile config
                , "clone"
                , "--depth=1"
                , "--no-recurse-submodules"
                , "--"
                , T.unpack cloneUrl
                , target
                ]
          result <-
            try
              ( bracket
                  (setFileCreationMask 0o002)
                  (\previousMask -> void (setFileCreationMask previousMask))
                  (\_ ->
                    bracket
                      ( createProcess
                          (proc (gatewayGitPath config) configArgs)
                            { cwd = Just checkoutRoot
                            , env = Just environment
                            , std_in = NoStream
                            , std_out = NoStream
                            , std_err = NoStream
                            , create_group = True
                            }
                      )
                      (\(_, _, _, processHandle) -> do
                         _ <- try (terminateProcess processHandle) :: IO (Either IOException ())
                         _ <- timeout 1000000 (waitForProcess processHandle)
                         pure ()
                      )
                      (\(_, _, _, processHandle) -> do
                         waited <- timeout (120 * 1000000) (waitForProcess processHandle)
                         pure (maybe (ExitFailure 124) id waited)
                      )
                  )
              ) :: IO (Either IOException ExitCode)
          case result of
            Right ExitSuccess -> pure (Right ())
            _ -> do
              _ <- try (removePathForcibly target) :: IO (Either IOException ())
              pure (Left "github_checkout_failed")

gatewayGitEnvironment :: FilePath -> IO [(String, String)]
gatewayGitEnvironment checkoutRoot = do
  current <- getEnvironment
  let inherited = filter (\(key, _) -> key `elem` allowedInherited) current
  pure
    ( inherited
        ++ [ ("HOME", checkoutRoot)
           , ("GIT_ALLOW_PROTOCOL", "https")
           , ("GIT_CONFIG_NOSYSTEM", "1")
           , ("GIT_CONFIG_GLOBAL", "/dev/null")
           , ("GIT_TERMINAL_PROMPT", "0")
           , ("GIT_ASKPASS", "/bin/false")
           , ("SSH_ASKPASS", "/bin/false")
           ]
    )
  where
    allowedInherited =
      [ "PATH"
      , "TMPDIR"
      , "LANG"
      , "LC_ALL"
      , "LC_CTYPE"
      , "SSL_CERT_FILE"
      , "SSL_CERT_DIR"
      , "NIX_SSL_CERT_FILE"
      ]

runGatewayCurl :: GitHubGatewayConfig -> Text -> BS.ByteString -> IO (Either Text (Int, BS.ByteString))
runGatewayCurl config endpoint payload = do
  environment <- gatewayCurlEnvironment
  let arguments =
        [ "--disable"
        , "--silent"
        , "--show-error"
        , "--max-time"
        , "30"
        , "--max-filesize"
        , "1048576"
        , "--proto"
        , "=https"
        , "--max-redirs"
        , "0"
        , "--request"
        , "POST"
        , "--header"
        , "Content-Type: application/json"
        , "--header"
        , "Accept: application/json"
        , "--cert"
        , gatewayClientCertificateFile config
        , "--key"
        , gatewayClientKeyFile config
        , "--cacert"
        , gatewayCaFile config
        , "--url"
        , T.unpack endpoint
        , "--write-out"
        , "\\n%{http_code}"
        , "--data-binary"
        , "@-"
        ]
  result <-
    try
      ( mask $ \restore ->
          bracket
            ( createProcess
                (proc (gatewayCurlPath config) arguments)
                  { env = Just environment
                  , std_in = CreatePipe
                  , std_out = CreatePipe
                  , std_err = NoStream
                  , create_group = True
                  }
            )
            (\(_, _, _, processHandle) -> do
               _ <- try (terminateProcess processHandle) :: IO (Either IOException ())
               _ <- timeout 1000000 (waitForProcess processHandle)
               pure ()
            )
            (\(stdinHandle, stdoutHandle, _, processHandle) ->
               case (stdinHandle, stdoutHandle) of
                 (Just inputHandle, Just outputHandle) -> do
                   BS.hPut inputHandle payload
                   hClose inputHandle
                   waited <-
                     restore
                       ( timeout (30 * 1000000) $ do
                           bytes <- BS.hGetContents outputHandle
                           hClose outputHandle
                           code <- waitForProcess processHandle
                           pure (code, bytes)
                       )
                   pure $ case waited of
                     Nothing -> Left "github_unavailable"
                     Just (ExitFailure _, _) -> Left "github_unavailable"
                     Just (ExitSuccess, bytes) -> parseCurlOutput bytes
                 _ -> pure (Left "github_unavailable")
            )
      ) :: IO (Either IOException (Either Text (Int, BS.ByteString)))
  pure $ case result of
    Left _ -> Left "github_unavailable"
    Right value -> value

gatewayCurlEnvironment :: IO [(String, String)]
gatewayCurlEnvironment = do
  current <- getEnvironment
  pure (filter (\(key, _) -> key `elem` allowedInherited) current)
  where
    allowedInherited =
      [ "PATH"
      , "TMPDIR"
      , "LANG"
      , "LC_ALL"
      , "LC_CTYPE"
      , "SSL_CERT_FILE"
      , "SSL_CERT_DIR"
      , "NIX_SSL_CERT_FILE"
      ]

parseCurlOutput :: BS.ByteString -> Either Text (Int, BS.ByteString)
parseCurlOutput bytes =
  case lastNewline bytes of
    Nothing -> Left "github_invalid_response"
    Just index ->
      let body = BS.take index bytes
          statusText = BS.drop (index + 1) bytes
       in case readMaybe (BS8.unpack statusText) of
            Just status
              | status >= 100 && status <= 599 -> Right (status, body)
            _ -> Left "github_invalid_response"
  where
    lastNewline value =
      case [index | index <- [0 .. BS.length value - 1], BS.index value index == 10] of
        [] -> Nothing
        indices -> Just (last indices)
