{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.GitHub.Git
  ( CommitResult (..)
  , initCleanRepo
  , fetchParentCommit
  , buildSnapshotCommit
  , buildSnapshotCommitAt
  , pushCommit
  ) where

import Control.Exception (IOException, bracket, try)
import Control.Monad (unless, when)
import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Char (isControl, isSpace)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import HomeAgents.GitHub.Snapshot (Snapshot (..), SnapshotFile (..))
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hClose)
import System.Process (CreateProcess (..), StdStream (..), createProcess, proc, terminateProcess, waitForProcess)
import System.Timeout (timeout)

data CommitResult = CommitResult
  { commitSha :: Text
  , commitTreeSha :: Text
  }
  deriving stock (Eq, Show)

initCleanRepo :: FilePath -> FilePath -> IO (Either Text ())
initCleanRepo gitExecutable repoDirectory = do
  result <- runGit gitExecutable repoDirectory [] ["init", "--quiet"] Nothing
  pure (either (const (Left "git_init_failed")) (const (Right ())) result)

fetchParentCommit :: FilePath -> FilePath -> Text -> Text -> Text -> Maybe Text -> IO (Either Text ())
fetchParentCommit gitExecutable repoDirectory remoteUrl branchName expectedSha token
  | not (validCommitish expectedSha) || not (validBranch branchName) || not (validRemoteUrl remoteUrl) = pure (Left "invalid_fetch_request")
  | otherwise = do
      fetched <- runGit gitExecutable repoDirectory (authEnvironment token) ["fetch", "--quiet", "--depth=1", "--no-tags", T.unpack remoteUrl, "refs/heads/" <> T.unpack branchName] Nothing
      case fetched of
        Left err -> pure (Left err)
        Right _ -> do
          resolved <- runGit gitExecutable repoDirectory [] ["rev-parse", "FETCH_HEAD"] Nothing
          pure $ case resolved of
            Left err -> Left err
            Right bytes ->
              if T.strip (TE.decodeUtf8 bytes) == expectedSha
                then Right ()
                else Left "parent_mismatch"

buildSnapshotCommit :: FilePath -> FilePath -> Text -> Snapshot -> Text -> IO (Either Text CommitResult)
buildSnapshotCommit gitExecutable repoDirectory parentSha snapshot message =
  buildSnapshotCommitAt gitExecutable repoDirectory parentSha snapshot message Nothing

buildSnapshotCommitAt :: FilePath -> FilePath -> Text -> Snapshot -> Text -> Maybe Text -> IO (Either Text CommitResult)
buildSnapshotCommitAt gitExecutable repoDirectory parentSha snapshot message dateValue
  | not (validCommitish parentSha) || T.null (T.strip message) = pure (Left "invalid_commit_request")
  | otherwise = do
      parentVerified <- runGit gitExecutable repoDirectory [] ["cat-file", "-e", T.unpack parentSha <> "^{commit}"] Nothing
      case parentVerified of
        Left err -> pure (Left err)
        Right _ -> do
          indexFile <- pure (repoDirectory </> "publication-index")
          let gitEnv = [("GIT_INDEX_FILE", indexFile)]
          blobs <- writeBlobs gitExecutable repoDirectory gitEnv (snapshotFiles snapshot)
          case blobs of
            Left err -> pure (Left err)
            Right entries -> do
              indexed <- addEntries gitExecutable repoDirectory gitEnv entries
              case indexed of
                Left err -> pure (Left err)
                Right () -> do
                  tree <- runGit gitExecutable repoDirectory gitEnv ["write-tree"] Nothing
                  case tree of
                    Left err -> pure (Left err)
                    Right treeBytes -> do
                      let treeSha = T.strip (TE.decodeUtf8 treeBytes)
                      committed <- runGit gitExecutable repoDirectory (gitEnv ++ dateEnv dateValue) ["commit-tree", T.unpack treeSha, "-p", T.unpack parentSha, "-m", T.unpack message] Nothing
                      case committed of
                        Left err -> pure (Left err)
                        Right commitBytes -> do
                          let commit = T.strip (TE.decodeUtf8 commitBytes)
                          verified <- runGit gitExecutable repoDirectory [] ["rev-parse", T.unpack commit <> "^{tree}"] Nothing
                          case verified of
                            Left err -> pure (Left err)
                            Right verifiedTree ->
                              if T.strip (TE.decodeUtf8 verifiedTree) /= treeSha
                                then pure (Left "commit_tree_mismatch")
                                else pure (Right (CommitResult commit treeSha))
  where
    writeBlobs git dir env [] = pure (Right [])
    writeBlobs git dir env (file : rest) = do
      blob <- runGit git dir env ["hash-object", "-w", "--stdin"] (Just (snapshotContent file))
      case blob of
        Left err -> pure (Left err)
        Right blobBytes -> do
          let blobSha = T.strip (TE.decodeUtf8 blobBytes)
          remaining <- writeBlobs git dir env rest
          pure $ case remaining of
            Left err -> Left err
            Right entries -> Right ((snapshotPath file, blobSha, snapshotExecutable file) : entries)
    addEntries _ _ _ [] = pure (Right ())
    addEntries git dir env ((path, blob, executable) : rest) = do
      let mode = if executable then "100755" else "100644"
      added <- runGit git dir env ["update-index", "--add", "--cacheinfo", mode ++ "," ++ T.unpack blob ++ "," ++ T.unpack path] Nothing
      case added of
        Left err -> pure (Left err)
        Right _ -> addEntries git dir env rest

pushCommit :: FilePath -> FilePath -> Text -> Text -> Text -> Maybe Text -> IO (Either Text ())
pushCommit gitExecutable repoDirectory remoteUrl branchName commitSha token
  | not (validCommitish commitSha) || not (validBranch branchName) || not (validRemoteUrl remoteUrl) = pure (Left "invalid_push_request")
  | otherwise = do
      let pushRef = T.unpack commitSha <> ":refs/heads/" <> T.unpack branchName
      result <- runGit gitExecutable repoDirectory (authEnvironment token) ["push", "--porcelain", "--no-verify", T.unpack remoteUrl, pushRef] Nothing
      pure (either (const (Left "github_push_failed")) (const (Right ())) result)

dateEnv :: Maybe Text -> [(String, String)]
dateEnv Nothing = []
dateEnv (Just value) = [("GIT_AUTHOR_DATE", T.unpack value), ("GIT_COMMITTER_DATE", T.unpack value)]

validCommitish :: Text -> Bool
validCommitish value = not (T.null value) && T.length value <= 128 && T.all (\c -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')) value

validBranch :: Text -> Bool
validBranch value =
  not (T.null value)
    && T.length value <= 255
    && T.all (\c -> not (isSpace c) && not (isControl c) && c `notElem` ("~^:?*[\\" :: String)) value
    && not (T.isPrefixOf "-" value)
    && not (".." `T.isInfixOf` value)
    && not (T.isPrefixOf "/" value)
    && not (T.isSuffixOf "/" value)

validRemoteUrl :: Text -> Bool
validRemoteUrl value = "https://" `T.isPrefixOf` value && not (T.any (\c -> isSpace c || isControl c || c == '@') value)

authEnvironment :: Maybe Text -> [(String, String)]
authEnvironment Nothing = []
authEnvironment (Just token) =
  [ ("GIT_CONFIG_COUNT", "1")
  , ("GIT_CONFIG_KEY_0", "http.extraHeader")
  , ("GIT_CONFIG_VALUE_0", "Authorization: Basic " <> T.unpack (base64Encode (TE.encodeUtf8 ("x-access-token:" <> token))))
  ]

runGit :: FilePath -> FilePath -> [(String, String)] -> [String] -> Maybe BS.ByteString -> IO (Either Text BS.ByteString)
runGit executable directory extraEnvironment arguments stdinBytes = do
  environment <- gitEnvironment directory extraEnvironment
  result <-
    try
      ( bracket
          ( createProcess
              (proc executable arguments)
                { cwd = Just directory
                , env = Just environment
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
               (Just input, Just output) -> do
                 case stdinBytes of
                   Just bytes -> BS.hPut input bytes
                   Nothing -> pure ()
                 hClose input
                 bytes <- BS.hGetContents output
                 hClose output
                 code <- waitForProcess processHandle
                 pure (code, bytes)
               _ -> pure (ExitFailure 1, BS.empty)
          )
      ) :: IO (Either IOException (ExitCode, BS.ByteString))
  pure $ case result of
    Left _ -> Left "git_failed"
    Right (ExitFailure _, _) -> Left "git_failed"
    Right (ExitSuccess, output) -> Right output

gitEnvironment :: FilePath -> [(String, String)] -> IO [(String, String)]
gitEnvironment directory extra = do
  current <- getEnvironment
  let inherited = filter (\(key, _) -> key `elem` allowedInherited) current
      base =
        inherited
          ++ [ ("HOME", directory)
             , ("GIT_CONFIG_NOSYSTEM", "1")
             , ("GIT_CONFIG_GLOBAL", "/dev/null")
             , ("GIT_TERMINAL_PROMPT", "0")
             , ("GIT_ASKPASS", "/bin/false")
             , ("SSH_ASKPASS", "/bin/false")
             , ("GIT_ALLOW_PROTOCOL", "https")
             , ("GIT_AUTHOR_NAME", "home-agents")
             , ("GIT_AUTHOR_EMAIL", "home-agents@localhost")
             , ("GIT_COMMITTER_NAME", "home-agents")
             , ("GIT_COMMITTER_EMAIL", "home-agents@localhost")
             ]
  pure (base ++ extra)
  where
    allowedInherited = ["PATH", "TMPDIR", "LANG", "LC_ALL", "LC_CTYPE", "SSL_CERT_FILE", "SSL_CERT_DIR", "NIX_SSL_CERT_FILE"]

base64Encode :: BS.ByteString -> Text
base64Encode bytes = T.pack (encodeBytes (map fromIntegral (BS.unpack bytes)))
  where
    alphabet index = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/" !! index
    encodeBytes [] = []
    encodeBytes [a] = [alphabet (a `shiftR` 2), alphabet ((a .&. 3) `shiftL` 4), '=', '=']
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
