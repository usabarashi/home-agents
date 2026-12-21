{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.GitHub.Checkout
  ( cloneRepositoryCheckout
  , checkoutHeadSha
  , terminateProcessGroup
  ) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, bracket, onException, try)
import GHC.Clock (getMonotonicTime)
import System.IO.Error (isAlreadyExistsError, isDoesNotExistError)
import System.Posix.Signals (nullSignal, sigKILL, sigTERM, signalProcess)
import System.Posix.Types (CPid, Fd)
import System.Process (getPid, terminateProcess, waitForProcess)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Data.Char (isControl, isSpace)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import HomeAgents.SafeDelete (deleteTreeAt)
import HomeAgents.Types (TaskId, taskIdText)
import System.Directory (createDirectory, createDirectoryIfMissing)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hClose)
import System.Posix.IO (OpenFileFlags (..), OpenMode (ReadOnly), closeFd, defaultFileFlags, openFd)
import System.Process (CreateProcess (..), ProcessHandle, StdStream (..), createProcess, proc)
import System.Timeout (timeout)

cloneRepositoryCheckout :: FilePath -> FilePath -> TaskId -> Text -> Maybe Text -> IO (Either Text ())
cloneRepositoryCheckout gitExecutable checkoutRoot tid repositoryUrl token =
  if not (httpsUrl repositoryUrl)
    then pure (Left "invalid_repository_url")
    else case token of
      Just value | invalidToken value -> pure (Left "invalid_checkout_token")
      _ -> do
        createDirectoryIfMissing True checkoutRoot
        let target = checkoutRoot </> T.unpack (taskIdText tid)
            targetText = T.pack target
        claimed <- try (createDirectory target) :: IO (Either IOException ())
        case claimed of
          Left err
            | isAlreadyExistsError err -> pure (Left "workspace_exists")
            | otherwise -> pure (Left "github_checkout_failed")
          Right () -> do
            environment <- checkoutEnvironment checkoutRoot token
            let taskName = T.unpack (taskIdText tid)
                cleanup = deleteCheckoutTree checkoutRoot taskName
            result <-
              ( try
                  ( bracket
                      ( createProcess
                          (proc "/bin/sh" (["-c", "umask 0002; exec \"$@\"", "home-agents-git", gitExecutable] ++ gitArguments repositoryUrl targetText))
                            { cwd = Just checkoutRoot
                            , env = Just environment
                            , std_in = NoStream
                            , std_out = NoStream
                            , std_err = NoStream
                            , create_group = True
                            , close_fds = True
                            }
                      )
                      (\(_, _, _, processHandle) -> terminateProcessGroup processHandle)
                      (\(_, _, _, processHandle) -> do
                         waited <- timeout (120 * 1000000) (waitForProcess processHandle)
                         pure (maybe (ExitFailure 124) id waited)
                      )
                  ) :: IO (Either IOException ExitCode)
              ) `onException` cleanup
            case result of
              Right ExitSuccess -> pure (Right ())
              _ -> cleanup >> pure (Left "github_checkout_failed")

deleteCheckoutTree :: FilePath -> FilePath -> IO ()
deleteCheckoutTree root name = do
  rootResult <- try (openFd root ReadOnly defaultFileFlags {directory = True, nofollow = True, cloexec = True}) :: IO (Either IOException Fd)
  case rootResult of
    Left _ -> pure ()
    Right rootFd -> bracket (pure rootFd) closeFd $ \directoryFd -> do
      _ <- try (deleteTreeAt directoryFd (BS8.pack name)) :: IO (Either IOException (Either String ()))
      pure ()

checkoutHeadSha :: FilePath -> FilePath -> TaskId -> IO (Either Text Text)
checkoutHeadSha gitExecutable checkoutRoot tid = do
  environment <- checkoutEnvironment checkoutRoot Nothing
  let target = checkoutRoot </> T.unpack (taskIdText tid)
  result <-
    try
      ( bracket
          ( createProcess
              (proc gitExecutable ["-C", target, "rev-parse", "--verify", "HEAD"])
                { env = Just environment
                , std_in = NoStream
                , std_out = CreatePipe
                , std_err = NoStream
                , create_group = True
                , close_fds = True
                }
          )
          (\(_, _, _, processHandle) -> terminateProcessGroup processHandle)
          (\(_, stdoutHandle, _, processHandle) ->
             case stdoutHandle of
               Just output -> do
                 bytes <- BS.hGetContents output
                 hClose output
                 code <- waitForProcess processHandle
                 pure (code, bytes)
               Nothing -> pure (ExitFailure 1, BS.empty)
          )
      ) :: IO (Either IOException (ExitCode, BS.ByteString))
  pure $ case result of
    Left _ -> Left "github_checkout_sha_failed"
    Right (ExitFailure _, _) -> Left "github_checkout_sha_failed"
    Right (ExitSuccess, bytes) ->
      let sha = T.strip (TE.decodeUtf8 bytes)
       in if T.length sha == 40 && T.all (\c -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')) sha
            then Right sha
            else Left "github_checkout_sha_failed"

gitArguments :: Text -> Text -> [String]
gitArguments url target =
  [ "-c"
  , "credential.helper="
  , "-c"
  , "http.followRedirects=false"
  , "-c"
  , "core.sharedRepository=group"
  , "clone"
  , "--depth=1"
  , "--no-recurse-submodules"
  , "--"
  , T.unpack url
  , T.unpack target
  ]

httpsUrl :: Text -> Bool
httpsUrl value =
  "https://" `T.isPrefixOf` value
    && not (T.any (\c -> isSpace c || isControl c || c == '@' || c == '?' || c == '#') value)

invalidToken :: Text -> Bool
invalidToken = T.any (\c -> isControl c || isSpace c || c == '\NUL')

checkoutEnvironment :: FilePath -> Maybe Text -> IO [(String, String)]
checkoutEnvironment checkoutRoot token = do
  current <- getEnvironment
  let inherited = filter (\(key, _) -> key `elem` allowedInherited) current
      base =
        inherited
          ++ [ ("HOME", checkoutRoot)
             , ("GIT_ALLOW_PROTOCOL", "https")
             , ("GIT_CONFIG_NOSYSTEM", "1")
             , ("GIT_CONFIG_GLOBAL", "/dev/null")
             , ("GIT_TERMINAL_PROMPT", "0")
             , ("GIT_ASKPASS", "/bin/false")
             , ("SSH_ASKPASS", "/bin/false")
             ]
      auth = case token of
        Nothing -> []
        Just value ->
          [ ("GIT_CONFIG_COUNT", "1")
          , ("GIT_CONFIG_KEY_0", "http.extraHeader")
          , ("GIT_CONFIG_VALUE_0", "Authorization: Basic " <> T.unpack (base64Encode (TE.encodeUtf8 ("x-access-token:" <> value))))
          ]
  pure (base ++ auth)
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

base64Encode :: BS.ByteString -> Text
base64Encode bytes = T.pack (encodeBytes (map fromIntegral (BS.unpack bytes)))
  where
    alphabet index = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/" !! index
    encodeBytes [] = []
    encodeBytes [a] =
      [ alphabet (a `shiftR` 2)
      , alphabet ((a .&. 3) `shiftL` 4)
      , '='
      , '='
      ]
    encodeBytes [a, b] =
      [ alphabet (a `shiftR` 2)
      , alphabet (((a .&. 3) `shiftL` 4) .|. (b `shiftR` 4))
      , alphabet ((b .&. 15) `shiftL` 2)
      , '='
      ]
    encodeBytes (a : b : c : rest) =
      alphabet (a `shiftR` 2)
        : alphabet (((a .&. 3) `shiftL` 4) .|. (b `shiftR` 4))
        : alphabet (((b .&. 15) `shiftL` 2) .|. (c `shiftR` 6))
        : alphabet (c .&. 63)
        : encodeBytes rest

terminateProcessGroup :: ProcessHandle -> IO ()
terminateProcessGroup processHandle = do
  groupResult <- try (getPid processHandle) :: IO (Either IOException (Maybe CPid))
  case groupResult of
    Left _ -> stopDirect
    Right Nothing -> stopDirect
    Right (Just groupId) -> do
      _ <- try (signalProcess sigTERM (negate groupId)) :: IO (Either IOException ())
      _ <- timeout 3000000 (waitForProcess processHandle)
      gone <- waitGroupGone groupId 2
      if gone
        then pure ()
        else do
          _ <- try (signalProcess sigKILL (negate groupId)) :: IO (Either IOException ())
          _ <- timeout 3000000 (waitForProcess processHandle)
          _ <- waitGroupGone groupId 2
          pure ()
  where
    stopDirect = do
      _ <- try (terminateProcess processHandle) :: IO (Either IOException ())
      _ <- timeout 3000000 (waitForProcess processHandle)
      pure ()

waitGroupGone :: CPid -> Int -> IO Bool
waitGroupGone groupId seconds = do
  deadline <- (+ fromIntegral seconds) <$> getMonotonicTime
  let loop = do
        state <- try (signalProcess nullSignal (negate groupId)) :: IO (Either IOException ())
        case state of
          Left err | isDoesNotExistError err -> pure True
          _ -> do
            now <- getMonotonicTime
            if now >= deadline then pure False else threadDelay 50000 >> loop
  loop
