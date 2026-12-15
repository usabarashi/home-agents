{-# LANGUAGE OverloadedStrings #-}

module InnerLoop.GitHub.Checkout
  ( cloneRepositoryCheckout
  , checkoutHeadSha
  ) where

import Control.Exception (IOException, bracket, try)
import Control.Monad (void)
import qualified Data.ByteString as BS
import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Data.Char (isControl, isSpace)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import InnerLoop.Types (TaskId, taskIdText)
import System.Directory (createDirectoryIfMissing, doesPathExist, removePathForcibly)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hClose)
import System.Posix.Files (setFileCreationMask)
import System.Process (CreateProcess (..), StdStream (..), createProcess, proc, terminateProcess, waitForProcess)
import System.Timeout (timeout)

cloneRepositoryCheckout :: FilePath -> FilePath -> TaskId -> Text -> Maybe Text -> IO (Either Text ())
cloneRepositoryCheckout gitExecutable checkoutRoot tid repositoryUrl token =
  if not (httpsUrl repositoryUrl)
    then pure (Left "invalid_repository_url")
    else case token of
      Just value | invalidToken value -> pure (Left "invalid_checkout_token")
      _ -> do
        createDirectoryIfMissing True checkoutRoot
        let root = T.pack checkoutRoot
            target = checkoutRoot </> T.unpack (taskIdText tid)
            targetText = T.pack target
        exists <- doesPathExist target
        if exists
          then pure (Left "workspace_exists")
          else do
            environment <- checkoutEnvironment checkoutRoot token
            result <-
              try
                ( bracket
                    (setFileCreationMask 0o002)
                    (\previousMask -> void (setFileCreationMask previousMask))
                    (\_ ->
                      bracket
                        ( createProcess
                            (proc gitExecutable (gitArguments repositoryUrl targetText))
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
                }
          )
          (\(_, _, _, processHandle) -> do
             _ <- try (terminateProcess processHandle) :: IO (Either IOException ())
             _ <- timeout 1000000 (waitForProcess processHandle)
             pure ()
          )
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
