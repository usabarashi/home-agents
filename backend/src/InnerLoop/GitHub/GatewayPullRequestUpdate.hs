{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

module InnerLoop.GitHub.GatewayPullRequestUpdate
  ( preparePullRequestUpdate
  , executePullRequestUpdate
  , reconcilePullRequestUpdateViaGateway
  ) where

import Control.Exception (IOException, try)
import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import qualified Data.ByteString as BS
import Data.List (sort, sortOn)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (defaultTimeLocale, formatTime)
import InnerLoop.GitHub (RepositoryUrl, parseRepositoryUrl)
import InnerLoop.GitHub.BrokerStore
import InnerLoop.GitHub.Gateway
  ( GitHubGatewayConfig (..)
  , gatewayExecutePullRequestUpdate
  , gatewayFetchParentCommit
  , gatewayReconcilePullRequestUpdate
  , gatewayVerifyPullRequestUpdate
  )
import InnerLoop.GitHub.Git (CommitResult (..), buildSnapshotCommitAt, initCleanRepo)
import InnerLoop.GitHub.Snapshot (BaseFile (..), Snapshot (..), SnapshotFile (..), collectSnapshot, loadMaterializedSnapshot, materializeSnapshot, snapshotErrorText)
import InnerLoop.GitHub.WorkspaceState (BaseManifest (..), loadBaseManifest)
import InnerLoop.Types (PullRequestUpdateExecutionResult, PullRequestUpdateReconciliationResult, PullRequestUpdateTarget (..), taskIdText)
import System.Directory (createDirectoryIfMissing, removePathForcibly)
import System.FilePath ((</>))
import System.Posix.Files (setFileMode)

preparePullRequestUpdate ::
  GitHubGatewayConfig ->
  FilePath ->
  FilePath ->
  RepositoryBinding ->
  PullRequestUpdateRecord ->
  IO (Either Text (Text, Text, Text))
preparePullRequestUpdate config stateRoot checkoutRoot binding record = do
  manifestResult <- loadBaseManifest stateRoot (pruTaskId record)
  case manifestResult of
    Left err -> pure (Left err)
    Right manifest
      | manifestBaseSha manifest /= pruExpectedHeadSha record -> pure (Left "base_manifest_mismatch")
      | otherwise -> do
          snapshotResult <- collectSnapshot (checkoutRoot </> T.unpack (taskIdText (pruTaskId record))) (manifestFiles manifest) Set.empty
          case snapshotResult of
            Left err -> pure (Left ("snapshot_failed:" <> snapshotErrorText err))
            Right snapshot -> do
              case buildDelta snapshot manifest of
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
                            let target = recordTarget record treeSha
                            verified <- gatewayVerifyPullRequestUpdate config target additions deletions
                            pure $ case verified of
                              Left code -> Left code
                              Right policyDigest -> Right (snapshotDigestValue snapshot, treeSha, policyDigest)

executePullRequestUpdate ::
  GitHubGatewayConfig ->
  FilePath ->
  FilePath ->
  PullRequestUpdateRecord ->
  IO (Either Text PullRequestUpdateExecutionResult)
executePullRequestUpdate config stateRoot _checkoutRoot record = do
  manifestResult <- loadBaseManifest stateRoot (pruTaskId record)
  snapshotResult <- loadMaterializedSnapshot (stateRoot </> "snapshots") (pruSnapshotDigest record)
  case (manifestResult, snapshotResult) of
    (Left err, _) -> pure (Left err)
    (_, Left _) -> pure (Left "snapshot_load_failed")
    (Right manifest, Right snapshot) -> case buildDelta snapshot manifest of
      Left err -> pure (Left err)
      Right (additions, deletions) ->
        gatewayExecutePullRequestUpdate
          config
          (recordTarget record (pruTreeSha record))
          (pruPolicyDigest record)
          additions
          deletions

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
    , updatePullRequestId = pruPullRequestId record
    , updateHeadRepositoryId = pruHeadRepositoryId record
    , updateHeadRef = pruHeadRef record
    , updateExpectedHeadSha = pruExpectedHeadSha record
    , updateBaseRef = pruBaseRef record
    , updateBaseSha = pruBaseSha record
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
computeExpectedTreeSha config stateRoot repositoryUrl record snapshot = do
  let workDir = stateRoot </> "work" </> T.unpack (pruOperationId record)
      dateValue = T.pack (formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" (pruRequestedAt record))
  _ <- try (removePathForcibly workDir) :: IO (Either IOException ())
  created <- try (createDirectoryIfMissing True workDir) :: IO (Either IOException ())
  case created of
    Left _ -> pure (Left "update_workdir_failed")
    Right () -> do
      _ <- try (setFileMode workDir 0o700) :: IO (Either IOException ())
      initResult <- initCleanRepo "git" workDir
      case initResult of
        Left err -> cleanup workDir >> pure (Left err)
        Right () -> do
          fetched <- gatewayFetchParentCommit config workDir repositoryUrl (pruHeadRef record) (pruExpectedHeadSha record)
          case fetched of
            Left err -> cleanup workDir >> pure (Left err)
            Right () -> do
              committed <-
                buildSnapshotCommitAt
                  "git"
                  workDir
                  (pruExpectedHeadSha record)
                  snapshot
                  (pruCommitMessage record)
                  (Just dateValue)
              cleanup workDir
              pure (fmap commitTreeSha committed)
  where
    cleanup path = do
      _ <- try (removePathForcibly path) :: IO (Either IOException ())
      pure ()

buildDelta :: Snapshot -> BaseManifest -> Either Text ([(Text, Text)], [Text])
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
      modeUnsupported file =
        snapshotExecutable file
          || case Map.lookup (snapshotPath file) baseMap of
            Just base -> baseExecutable base /= snapshotExecutable file
            Nothing -> False
   in if any modeUnsupported changed
        then Left "executable_update_unsupported"
        else
          if null changed && null deleted
            then Left "empty_update"
            else
              Right
                ( [(snapshotPath file, base64EncodeBytes (snapshotContent file)) | file <- changed]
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
