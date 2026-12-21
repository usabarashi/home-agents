{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module HomeAgents.GitHub.Process
  ( GitHubProcessConfig (..)
  , newGitHubProcessClient
  , curlTransport
  ) where

import Control.Exception (IOException, bracket, finally, mask, try)
import Control.Monad (unless)
import Data.Aeson (encode)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BL
import Data.Char (isAsciiLower, isAsciiUpper, isDigit, isSpace)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import HomeAgents.GitHub.Client
import System.Directory (getTemporaryDirectory, removeFile)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.IO (hClose, openBinaryTempFile)
import System.Posix.Files (setFileMode)
import System.Process (CreateProcess (..), StdStream (..), createProcess, proc, terminateProcess, waitForProcess)
import System.Timeout (timeout)

data GitHubProcessConfig = GitHubProcessConfig
  { processApiBaseUrl :: Text
  , processCurlPath :: FilePath
  }

newGitHubProcessClient :: GitHubProcessConfig -> IO GitHubClient
newGitHubProcessClient config =
  pure
    GitHubClient
      { githubHttp = curlTransport (processCurlPath config) (processApiBaseUrl config)
      }

safeEnvironment :: IO [(String, String)]
safeEnvironment = do
  current <- getEnvironment
  pure (filter allowed current)
  where
    allowed (key, _) =
      key `elem`
        [ "PATH"
        , "TMPDIR"
        , "LANG"
        , "LC_ALL"
        , "LC_CTYPE"
        , "SSL_CERT_FILE"
        , "SSL_CERT_DIR"
        , "NIX_SSL_CERT_FILE"
        ]

curlTransport :: FilePath -> Text -> GitHubHttpRequest -> IO (Either Text GitHubHttpResponse)
curlTransport curlPath apiBaseUrl request =
  case (validateApiBaseUrl apiBaseUrl, validateRequest request) of
    (Left err, _) -> pure (Left err)
    (_, Left err) -> pure (Left err)
    (Right baseUrl, Right ()) -> do
      environment <- safeEnvironment
      let url = T.unpack (baseUrl <> httpPath request)
          method = case httpMethod request of
            GitHubGet -> "GET"
            GitHubPost -> "POST"
          body = fmap (BL.toStrict . encode) (httpBody request)
      result <-
        try
          ( mask $ \restore -> do
              configPath <- createCurlConfig request
              let cleanup = do
                    _ <- try (removeFile configPath) :: IO (Either IOException ())
                    pure ()
              restore (runCurlRequest curlPath environment configPath method url body) `finally` cleanup
          ) :: IO (Either IOException (Either Text GitHubHttpResponse))
      pure $ case result of
        Left _ -> Left "github_transport_failed"
        Right value -> value

validateApiBaseUrl :: Text -> Either Text Text
validateApiBaseUrl raw
  | not ("https://" `T.isPrefixOf` raw) = Left "invalid_api_base"
  | T.any invalid raw = Left "invalid_api_base"
  | T.null authority = Left "invalid_api_base"
  | not (T.all hostChar authority) = Left "invalid_api_base"
  | T.isPrefixOf "-" authority || T.isSuffixOf "-" authority || T.isPrefixOf "." authority || T.isSuffixOf "." authority = Left "invalid_api_base"
  | otherwise = Right ("https://" <> authority)
  where
    rest = T.drop 8 raw
    authority = T.dropWhileEnd (== '/') rest
    invalid c = isSpace c || c == '@' || c == '?' || c == '#' || c == '\\' || fromEnum c < 32
    hostChar c = isAsciiLower c || isAsciiUpper c || isDigit c || c == '.' || c == '-'

validateRequest :: GitHubHttpRequest -> Either Text ()
validateRequest request
  | not (validPath (httpPath request)) = Left "invalid_request"
  | maybe False invalidHeader (httpAuthorization request) = Left "invalid_authorization"
  | otherwise = Right ()
  where
    validPath path =
      T.isPrefixOf "/" path
        && not ("//" `T.isPrefixOf` path)
        && T.all (\c -> c /= '\n' && c /= '\r' && c /= '\NUL' && fromEnum c >= 32) path
    invalidHeader value =
      T.any (\c -> c == '\n' || c == '\r' || c == '\NUL' || fromEnum c < 32) value

createCurlConfig :: GitHubHttpRequest -> IO FilePath
createCurlConfig request = do
  directory <- getTemporaryDirectory
  (path, handle) <- openBinaryTempFile directory "home-agents-curlrc"
  let headerLines =
        [ "header = \"Accept: application/vnd.github+json\""
        , "header = \"X-GitHub-Api-Version: 2022-11-28\""
        , "user-agent = \"home-agents-github-broker\""
        ]
          ++ case httpAuthorization request of
            Nothing -> []
            Just value -> ["header = \"Authorization: " <> escapeCurl (T.unpack value) <> "\""]
      content = unlines headerLines
      cleanup = do
        _ <- try (hClose handle) :: IO (Either IOException ())
        _ <- try (removeFile path) :: IO (Either IOException ())
        pure ()
  written <-
    try
      ( do
          _ <- setFileMode path 0o600
          BS.hPut handle (TE.encodeUtf8 (T.pack content))
          hClose handle
      ) :: IO (Either IOException ())
  case written of
    Left err -> cleanup >> ioError err
    Right () -> pure path
  where
    escapeCurl value = concatMap escape value
    escape '\\' = "\\\\"
    escape '"' = "\\\""
    escape c = [c]

runCurlRequest :: FilePath -> [(String, String)] -> FilePath -> String -> String -> Maybe BS.ByteString -> IO (Either Text GitHubHttpResponse)
runCurlRequest curlPath environment configPath method url body = do
  let baseArgs =
        [ "--disable"
        , "--silent"
        , "--globoff"
        , "--path-as-is"
        , "--proto"
        , "=https"
        , "--proto-redir"
        , "=https"
        , "--max-redirs"
        , "0"
        , "--max-time"
        , "15"
        , "--connect-timeout"
        , "5"
        , "--max-filesize"
        , "1048576"
        , "--write-out"
        , "\\n%{http_code}"
        , "--request"
        , method
        , "--config"
        , configPath
        , "--url"
        , url
        ]
      dataArgs = case body of
        Nothing -> []
        Just _ -> ["--data-binary", "@-"]
      args = baseArgs ++ dataArgs
      bodyBytes = maybe BS.empty id body
  result <-
    try
      ( bracket
          ( createProcess
              (proc curlPath args)
                { env = Just environment
                , std_in = CreatePipe
                , std_out = CreatePipe
                , std_err = NoStream
                , create_group = True
                , close_fds = True
                }
          )
          (\(_, _, _, processHandle) -> do
             _ <- try (terminateProcess processHandle) :: IO (Either IOException ())
             _ <- timeout 1000000 (waitForProcess processHandle)
             pure ()
          )
          (\(stdinHandle, stdoutHandle, _, processHandle) ->
             case (stdinHandle, stdoutHandle) of
               (Just stdinHandleValue, Just stdoutHandleValue) -> do
                 unless (BS.null bodyBytes) (BS.hPut stdinHandleValue bodyBytes)
                 hClose stdinHandleValue
                 output <- BS.hGetContents stdoutHandleValue
                 hClose stdoutHandleValue
                 exitCode <- waitForProcess processHandle
                 pure (exitCode, output)
               _ -> pure (ExitFailure 1, BS.empty)
          )
      ) :: IO (Either IOException (ExitCode, BS.ByteString))
  pure $ case result of
    Left _ -> Left "github_transport_failed"
    Right (ExitFailure _, _) -> Left "github_transport_failed"
    Right (ExitSuccess, output) -> parseCurlOutput output

parseCurlOutput :: BS.ByteString -> Either Text GitHubHttpResponse
parseCurlOutput output =
  case BS.elemIndex 10 (BS.reverse output) of
    Nothing -> Left "github_transport_failed"
    Just indexFromEnd ->
      let index = BS.length output - 1 - indexFromEnd
          body = BL.fromStrict (BS.take index output)
          statusBytes = BS.drop (index + 1) output
          statusText = BS8.unpack (BS.filter (/= 13) statusBytes)
       in case readMaybeInt statusText of
            Just status | status >= 100 && status <= 599 -> Right (GitHubHttpResponse status body)
            _ -> Left "github_transport_failed"

readMaybeInt :: String -> Maybe Int
readMaybeInt value =
  case reads value :: [(Int, String)] of
    [(number, "")] -> Just number
    _ -> Nothing
