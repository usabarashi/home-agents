{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.GitHub.GatewayPullRequestUpdate
  ( preparePullRequestUpdate
  , executePullRequestUpdate
  , reconcilePullRequestUpdateViaGateway
  ) where

import Control.Exception (IOException, bracket, try)
import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.List (sort, sortOn)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (defaultTimeLocale, formatTime)
import HomeAgents.GitHub (RepositoryUrl, parseRepositoryUrl)
import HomeAgents.GitHub.BrokerStore
import HomeAgents.GitHub.Gateway
  ( GitHubGatewayConfig (..)
  , gatewayExecutePullRequestUpdate
  , gatewayFetchParentCommit
  , gatewayReconcilePullRequestUpdate
  , gatewayVerifyPullRequestUpdate
  , requireValidGatewayConfig
  )
import HomeAgents.GitHub.Git (CommitResult (..), buildSnapshotCommitAt, initCleanRepo)
import HomeAgents.GitHub.Snapshot (BaseFile (..), Snapshot (..), SnapshotFile (..), collectSnapshot, loadMaterializedSnapshot, materializeSnapshot, snapshotErrorText)
import HomeAgents.GitHub.WorkspaceState (BaseManifest (..), loadBaseManifest)
import HomeAgents.SafeDelete (deleteTreeAt)
import HomeAgents.Types (PullRequestUpdateExecutionResult, PullRequestUpdateReconciliationResult, PullRequestUpdateTarget (..), TaskPullRequestBinding (..), taskIdText)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>), takeDirectory, takeFileName)
import System.Posix.Files (setFileMode)
import System.Posix.IO (OpenFileFlags (..), OpenMode (ReadOnly), closeFd, defaultFileFlags, openFd)
import System.Posix.Types (Fd)

preparePullRequestUpdate ::
  GitHubGatewayConfig ->
  FilePath ->
  FilePath ->
  RepositoryBinding ->
  PullRequestUpdateRecord ->
  IO (Either Text (Text, Text, Text, Text))
preparePullRequestUpdate config stateRoot checkoutRoot binding record = do
  manifestResult <- loadBaseManifest stateRoot (pruTaskId record)
  case manifestResult of
    Left err -> pure (Left err)
    Right manifest
      | not (bindingMatchesUpdate record binding) -> pure (Left "pull_request_changed")
      | Left err <- validateManifest manifest record -> pure (Left err)
      | manifestBaseSha manifest /= pruExpectedHeadSha record -> pure (Left "base_manifest_mismatch")
      | otherwise -> do
          snapshotResult <- collectSnapshot (checkoutRoot </> T.unpack (taskIdText (pruTaskId record))) (manifestFiles manifest) Set.empty
          case snapshotResult of
            Left err -> pure (Left ("snapshot_failed:" <> snapshotErrorText err))
            Right snapshot -> case buildDelta snapshot manifest of
              Left err -> pure (Left err)
              Right (additions, deletions) -> do
                materialized <- materializeSnapshot (stateRoot </> "snapshots") snapshot
                case materialized of
                  Left err -> pure (Left ("snapshot_storage_failed:" <> snapshotErrorText err))
                  Right _ -> case parseRepositoryUrlBinding (bindingRepositoryUrl binding) of
                    Left err -> pure (Left err)
                    Right repositoryUrl -> do
                      treeResult <- computeExpectedTreeSha config stateRoot repositoryUrl record snapshot
                      case treeResult of
                        Left err -> pure (Left err)
                        Right treeSha -> do
                          let deltaDigest = pullRequestUpdateDeltaDigest additions deletions
                          verified <-
                            gatewayVerifyPullRequestUpdate
                              config
                              (recordTarget record treeSha)
                              additions
                              deletions
                          pure $ case verified of
                            Left err -> Left err
                            Right policyDigest -> Right (snapshotDigestValue snapshot, treeSha, deltaDigest, policyDigest)

executePullRequestUpdate ::
  BrokerStore ->
  GitHubGatewayConfig ->
  FilePath ->
  FilePath ->
  PullRequestUpdateRecord ->
  IO (Either Text PullRequestUpdateExecutionResult)
executePullRequestUpdate store config stateRoot _checkoutRoot record = do
  bindingResult <- getBinding store (pruTaskId record)
  case bindingResult of
    Left err -> pure (Left (brokerStoreErrorText err))
    Right Nothing -> pure (Left "pull_request_changed")
    Right (Just binding)
      | not (bindingMatchesUpdate record binding) -> pure (Left "pull_request_changed")
      | otherwise -> do
          manifestResult <- loadBaseManifest stateRoot (pruTaskId record)
          snapshotResult <- loadMaterializedSnapshot (stateRoot </> "snapshots") (pruSnapshotDigest record)
          case (manifestResult, snapshotResult) of
            (Left err, _) -> pure (Left err)
            (_, Left _) -> pure (Left "snapshot_load_failed")
            (Right manifest, Right snapshot)
              | Left err <- validateManifest manifest record -> pure (Left err)
              | manifestBaseSha manifest /= pruExpectedHeadSha record -> pure (Left "base_manifest_mismatch")
              | otherwise -> case buildDelta snapshot manifest of
                  Left err -> pure (Left err)
                  Right (additions, deletions)
                    | pullRequestUpdateDeltaDigest additions deletions /= pruDeltaDigest record ->
                        pure (Left "update_delta_changed")
                    | otherwise ->
                        gatewayExecutePullRequestUpdate
                          config
                          (recordTarget record (pruTreeSha record))
                          (pruPolicyDigest record)
                          additions
                          deletions

validateManifest :: BaseManifest -> PullRequestUpdateRecord -> Either Text ()
validateManifest manifest record
  | manifestRepositoryId manifest /= pruRepositoryId record = Left "base_manifest_repository_mismatch"
  | manifestPullRequest manifest /= Just (recordPullRequestBinding record) = Left "base_manifest_pull_request_mismatch"
  | otherwise = Right ()

recordPullRequestBinding :: PullRequestUpdateRecord -> TaskPullRequestBinding
recordPullRequestBinding record =
  TaskPullRequestBinding
    { taskPullRequestNumber = pruPullRequestNumber record
    , taskPullRequestId = pruPullRequestId record
    , taskPullRequestBaseRef = pruBaseRef record
    , taskPullRequestBaseSha = pruBaseSha record
    , taskPullRequestHeadRepositoryId = pruHeadRepositoryId record
    , taskPullRequestHeadRef = pruHeadRef record
    , taskPullRequestHeadSha = pruExpectedHeadSha record
    }

reconcilePullRequestUpdateViaGateway ::
  GitHubGatewayConfig ->
  PullRequestUpdateRecord ->
  IO (Either Text PullRequestUpdateReconciliationResult)
reconcilePullRequestUpdateViaGateway config record =
  gatewayReconcilePullRequestUpdate config (pruOperationId record) (pruRepositoryId record) (pruPullRequestNumber record)

recordTarget :: PullRequestUpdateRecord -> Text -> PullRequestUpdateTarget
recordTarget record treeSha =
  PullRequestUpdateTarget
    { updateOperationId = pruOperationId record
    , updateRepositoryId = pruRepositoryId record
    , updatePullRequestNumber = pruPullRequestNumber record
    , updateExpectedHeadSha = pruExpectedHeadSha record
    , updateTreeSha = treeSha
    , updateCommitMessage = pruCommitMessage record
    }

computeExpectedTreeSha ::
  GitHubGatewayConfig ->
  FilePath ->
  RepositoryUrl ->
  PullRequestUpdateRecord ->
  Snapshot ->
  IO (Either Text Text)
computeExpectedTreeSha config stateRoot repositoryUrl record snapshot =
  requireValidGatewayConfig config "git_fetch_failed" $
    computeExpectedTreeShaValidated config stateRoot repositoryUrl record snapshot

computeExpectedTreeShaValidated :: GitHubGatewayConfig -> FilePath -> RepositoryUrl -> PullRequestUpdateRecord -> Snapshot -> IO (Either Text Text)
computeExpectedTreeShaValidated config stateRoot repositoryUrl record snapshot = do
  let workDir = stateRoot </> "work" </> T.unpack (pruOperationId record)
      dateValue = T.pack (formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" (pruRequestedAt record))
  cleanupDir workDir
  created <- try (createDirectoryIfMissing True workDir) :: IO (Either IOException ())
  case created of
    Left _ -> pure (Left "update_workdir_failed")
    Right () -> do
      _ <- try (setFileMode workDir 0o700) :: IO (Either IOException ())
      initResult <- initCleanRepo (gatewayGitPath config) workDir
      case initResult of
        Left err -> cleanupDir workDir >> pure (Left err)
        Right () -> do
          fetched <- gatewayFetchParentCommit config workDir repositoryUrl (pruHeadRef record) (pruExpectedHeadSha record)
          case fetched of
            Left err -> cleanupDir workDir >> pure (Left err)
            Right () -> do
              committed <-
                buildSnapshotCommitAt
                  (gatewayGitPath config)
                  workDir
                  (pruExpectedHeadSha record)
                  snapshot
                  (pruCommitMessage record)
                  (Just dateValue)
              cleanupDir workDir
              pure (fmap commitTreeSha committed)

cleanupDir :: FilePath -> IO ()
cleanupDir path = do
  let parent = takeDirectory path
      name = takeFileName path
  opened <- try (openFd parent ReadOnly defaultFileFlags {directory = True, nofollow = True, cloexec = True}) :: IO (Either IOException Fd)
  case opened of
    Left _ -> pure ()
    Right parentFd -> bracket (pure parentFd) closeFd $ \directoryFd -> do
      _ <- try (deleteTreeAt directoryFd (BS8.pack name)) :: IO (Either IOException (Either String ()))
      pure ()

buildDelta :: Snapshot -> BaseManifest -> Either Text ([(Text, Text, Text)], [Text])
buildDelta snapshot manifest =
  let baseMap = manifestFiles manifest
      files = sortOn snapshotPath (snapshotFiles snapshot)
      snapshotPaths = Map.fromList [(snapshotPath file, ()) | file <- snapshotFiles snapshot]
      changed =
        [ file
        | file <- files
        , case Map.lookup (snapshotPath file) baseMap of
            Nothing -> True
            Just base ->
              baseExecutable base /= snapshotExecutable file
                || baseDigest base /= snapshotDigest file
        ]
      deleted = sort (Map.keys (Map.difference baseMap snapshotPaths))
   in if null changed && null deleted
        then Left "empty_update"
        else
          Right
            ( [ ( snapshotPath file
                , base64EncodeBytes (snapshotContent file)
                , if snapshotExecutable file then "100755" else "100644"
                )
              | file <- changed
              ]
            , deleted
            )

parseRepositoryUrlBinding :: Text -> Either Text RepositoryUrl
parseRepositoryUrlBinding raw = case parseRepositoryUrl raw of
  Left _ -> Left "invalid_repository_url"
  Right value -> Right value

base64EncodeBytes :: BS.ByteString -> Text
base64EncodeBytes bytes = T.pack (encodeBytes (map fromIntegral (BS.unpack bytes)))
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
      [ alphabet (a `shiftR` 2)
      , alphabet (((a .&. 3) `shiftL` 4) .|. (b `shiftR` 4))
      , alphabet (((b .&. 15) `shiftL` 2) .|. (c `shiftR` 6))
      , alphabet (c .&. 63)
      ]
        <> encodeBytes rest
