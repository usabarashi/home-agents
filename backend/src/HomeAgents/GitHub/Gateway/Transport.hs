{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module HomeAgents.GitHub.Gateway.Transport where

import Control.Exception (IOException, bracket, mask, onException, try)
import Data.Maybe (fromMaybe, isJust)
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
import Data.Bits ((.&.))
import Data.Char (isAsciiLower, isAsciiUpper, isControl, isDigit, isSpace)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BL
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import HomeAgents.GitHub.Checkout (terminateProcessGroup)
import HomeAgents.GitHub.Gateway.Config
import HomeAgents.SafeDelete (deleteTreeAt)
import HomeAgents.GitHub
  ( RepositoryCapability (..)
  , RepositoryResolution (..)
  , RepositoryUrl (..)
  , repositoryUrlKey
  )
import HomeAgents.Types (MergeExecutionResult (..), MergeReconciliationResult (..), PullRequestCiEvidence (..), PullRequestCommitStatus (..), PullRequestCheckRun (..), PullRequestMergeTarget (..), PullRequestUpdateExecutionResult (..), PullRequestUpdateReconciliationResult (..), PullRequestUpdateTarget (..), TaskId, TaskPullRequestBinding (..), taskIdText)
import System.Directory (createDirectory, createDirectoryIfMissing, makeAbsolute)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath ((</>), takeDirectory, takeFileName)
import System.IO (hClose, hPutStrLn, stderr)
import System.IO.Error (isAlreadyExistsError)
import System.Posix.Files (FileStatus, fileMode, fileOwner, getFileStatus, isDirectory, isRegularFile)
import System.Posix.IO (OpenFileFlags (..), OpenMode (ReadOnly), closeFd, defaultFileFlags, openFd)
import System.Posix.Types (Fd, UserID)
import System.Posix.User (getEffectiveUserID)
import System.Process (CreateProcess (..), StdStream (..), createProcess, proc, waitForProcess)
import System.Timeout (timeout)
import Text.Read (readMaybe)

gatewayGitBaseArgs :: GitHubGatewayConfig -> [String]
gatewayGitBaseArgs config =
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
  ]

gatewayRunGitCommand :: GitHubGatewayConfig -> FilePath -> [(String, String)] -> [String] -> IO (Either Text ())
gatewayRunGitCommand config workbookDirectory environment arguments =
  fmap (const ()) <$> gatewayRunGitProcess config workbookDirectory environment arguments

gatewayRunGitOutput :: GitHubGatewayConfig -> FilePath -> [(String, String)] -> [String] -> IO (Either Text BS.ByteString)
gatewayRunGitOutput config workbookDirectory environment arguments =
  gatewayRunGitProcessCapture config workbookDirectory environment arguments

gatewayRunGitProcess :: GitHubGatewayConfig -> FilePath -> [(String, String)] -> [String] -> IO (Either Text BS.ByteString)
gatewayRunGitProcess config workbookDirectory environment arguments =
  gatewayRunGitProcessInner config workbookDirectory environment arguments True

gatewayRunGitProcessCapture :: GitHubGatewayConfig -> FilePath -> [(String, String)] -> [String] -> IO (Either Text BS.ByteString)
gatewayRunGitProcessCapture config workbookDirectory environment arguments =
  gatewayRunGitProcessInner config workbookDirectory environment arguments False

gatewayRunGitProcessInner :: GitHubGatewayConfig -> FilePath -> [(String, String)] -> [String] -> Bool -> IO (Either Text BS.ByteString)
gatewayRunGitProcessInner config workbookDirectory environment arguments discardOutput = do
  result <-
    try
      ( bracket
        ( createProcess
            (proc "/bin/sh" (["-c", "umask 0007; exec \"$@\"", "home-agents-git", gatewayGitPath config] ++ arguments))
              { cwd = Just workbookDirectory
              , env = Just environment
              , std_in = NoStream
              , std_out = if discardOutput then NoStream else CreatePipe
              , std_err = NoStream
              , create_group = True
              , close_fds = True
              }
        )
        (\(_, _, _, processHandle) -> terminateProcessGroup processHandle)
        (\(_, stdoutHandle, _, processHandle) -> do
           waited <- timeout (120 * 1000000) $ do
             bytes <- case stdoutHandle of
               Just handle -> do
                 chunk <- BS.hGetContents handle
                 hClose handle
                 pure chunk
               Nothing -> pure BS.empty
             code <- waitForProcess processHandle
             pure (code, bytes)
           pure $ case waited of
             Nothing -> Left "github_checkout_failed"
             Just (ExitFailure _, _) -> Left "github_checkout_failed"
             Just (ExitSuccess, bytes) -> Right bytes
        )
      ) :: IO (Either IOException (Either Text BS.ByteString))
  pure $ case result of
    Left _ -> Left "github_checkout_failed"
    Right value -> value

runGatewayCurl :: GitHubGatewayConfig -> Text -> BS.ByteString -> IO (Either Text (Int, BS.ByteString))
runGatewayCurl config endpoint payload =
  runGatewayCurlWithTimeout config 30 endpoint payload

runGatewayCurlWithTimeout :: GitHubGatewayConfig -> Int -> Text -> BS.ByteString -> IO (Either Text (Int, BS.ByteString))
runGatewayCurlWithTimeout config timeoutSeconds endpoint payload = do
  environment <- gatewayCurlEnvironment
  let boundedTimeout = show (max 1 (min 600 timeoutSeconds))
      arguments =
        [ "--disable"
        , "--silent"
        , "--show-error"
        , "--max-time"
        , boundedTimeout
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
                  , close_fds = True
                  }
            )
            (\(_, _, _, processHandle) -> terminateProcessGroup processHandle)
            (\(stdinHandle, stdoutHandle, _, processHandle) ->
               case (stdinHandle, stdoutHandle) of
                 (Just inputHandle, Just outputHandle) -> do
                   waited <-
                     restore
                       ( timeout (boundedTimeoutSeconds * 1000000) $ do
                           BS.hPut inputHandle payload
                           hClose inputHandle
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
  where
    boundedTimeoutSeconds = max 1 (min 600 timeoutSeconds)

runGatewayGit :: GitHubGatewayConfig -> FilePath -> [(String, String)] -> [String] -> Maybe BS.ByteString -> IO (Either Text BS.ByteString)
runGatewayGit config directory environment arguments stdinBytes = do
  result <-
    try
      ( bracket
          ( createProcess
              (proc (gatewayGitPath config) arguments)
                { cwd = Just directory
                , env = Just environment
                , std_in = CreatePipe
                , std_out = CreatePipe
                , std_err = NoStream
                , create_group = True
                , close_fds = True
                }
          )
          (\(_, _, _, processHandle) -> terminateProcessGroup processHandle)
          (\(stdinHandle, stdoutHandle, _, processHandle) ->
             case (stdinHandle, stdoutHandle) of
               (Just inputHandle, Just outputHandle) -> do
                 waited <-
                   timeout (120 * 1000000) $ do
                     case stdinBytes of
                       Just bytes -> BS.hPut inputHandle bytes
                       Nothing -> pure ()
                     hClose inputHandle
                     bytes <- BS.hGetContents outputHandle
                     hClose outputHandle
                     code <- waitForProcess processHandle
                     pure (code, bytes)
                 pure $ case waited of
                   Nothing -> Left "git_fetch_failed"
                   Just (ExitFailure _, _) -> Left "git_fetch_failed"
                   Just (ExitSuccess, bytes) -> Right bytes
               _ -> pure (Left "git_fetch_failed")
          )
      ) :: IO (Either IOException (Either Text BS.ByteString))
  pure $ case result of
    Left _ -> Left "git_fetch_failed"
    Right value -> value

validateGatewayJsonPath :: Text -> Either Text ()
validateGatewayJsonPath path
  | not (T.isPrefixOf "/" path) = Left "invalid_request"
  | "//" `T.isPrefixOf` path = Left "invalid_request"
  | T.any invalid path = Left "invalid_request"
  | otherwise = Right ()
  where
    invalid c = isSpace c || isControl c || c == '?' || c == '#' || c == '\\' || c == '\NUL'

validGatewayBranch :: Text -> Bool
validGatewayBranch value =
  not (T.null value)
    && T.length value <= 255
    && T.all (\c -> not (isSpace c) && not (isControl c) && c `notElem` ("~^:?*[\\" :: String)) value
    && not (T.isPrefixOf "-" value)
    && not (".." `T.isInfixOf` value)
    && not (T.isPrefixOf "/" value)
    && not (T.isSuffixOf "/" value)

validGatewaySha40 :: Text -> Bool
validGatewaySha40 value =
  T.length value == 40 && T.all (\c -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')) value

gatewayCurlEnvironment :: IO [(String, String)]
gatewayCurlEnvironment = do
  current <- getEnvironment
  pure [("PATH", fromMaybe "/usr/bin:/bin" (lookup "PATH" current))]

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
    lastNewline = BS.elemIndexEnd 10
