{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.GitHub.SnapshotProvider
  ( prepareSnapshotProvider
  ) where

import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (UTCTime, addUTCTime)
import HomeAgents.GitHub (PublicationTemplate (..), publicationTemplate)
import HomeAgents.GitHub.BrokerStore
import HomeAgents.GitHub.Publication (SnapshotPreparation (..))
import HomeAgents.GitHub.Sha256 (sha256Hex)
import HomeAgents.GitHub.Snapshot (BaseFile (..), Snapshot (..), SnapshotFile (..), collectSnapshot, loadMaterializedSnapshot, materializeSnapshot, snapshotErrorText)
import HomeAgents.GitHub.WorkspaceState (BaseManifest (..), loadBaseManifest)
import HomeAgents.Types (TaskId, taskIdText)
import System.FilePath ((</>))

prepareSnapshotProvider ::
  BrokerStore ->
  FilePath ->
  FilePath ->
  FilePath ->
  Integer ->
  UTCTime ->
  PublicationRecord ->
  RepositoryBinding ->
  Set Text ->
  IO (Either Text SnapshotPreparation)
prepareSnapshotProvider store stateRoot checkoutRoot snapshotStoreRoot approvalTtlSeconds now record binding inclusionManifest = do
  manifestResult <- loadBaseManifest stateRoot (publicationTaskId record)
  case manifestResult of
    Left err -> pure (Left err)
    Right manifest
      | manifestRepositoryId manifest /= publicationRepositoryId record
          || manifestRepositoryId manifest /= bindingRepositoryId binding ->
          pure (Left "base_manifest_repository_mismatch")
      | manifestPullRequest manifest /= Nothing -> pure (Left "base_manifest_pull_request_mismatch")
      | otherwise -> do
          prior <- listPublicationsForTask store (publicationTaskId record)
          case prior of
            Left err -> pure (Left (brokerStoreErrorText err))
            Right earlier -> do
              let completed =
                    sortOn publicationRevision
                      [ item
                      | item <- earlier
                      , publicationRevision item < publicationRevision record
                      , publicationState item == PublicationCompleted
                      , publicationRepositoryId item == publicationRepositoryId record
                      , publicationInstallationId item == publicationInstallationId record
                      ]
                  workspace = checkoutRoot </> T.unpack (taskIdText (publicationTaskId record))
              updateBase <-
                case reverse completed of
                  [] -> pure (Right (manifestFiles manifest, manifestBaseSha manifest, Nothing))
                  previous : _ ->
                    case (publicationSnapshotDigest previous, publicationCommitSha previous) of
                      (Just previousDigest, Just previousCommit)
                        | publicationBaseSha previous == Just (manifestBaseSha manifest) -> do
                            loaded <- loadMaterializedSnapshot snapshotStoreRoot previousDigest
                            pure $ case loaded of
                              Left _ -> Left "previous_snapshot_unavailable"
                              Right previousSnapshot ->
                                Right
                                  ( Map.fromList
                                      [ (snapshotPath file, BaseFile (snapshotExecutable file) (snapshotDigest file))
                                      | file <- snapshotFiles previousSnapshot
                                      ]
                                  , manifestBaseSha manifest
                                  , Just previousCommit
                                  )
                      _ -> pure (Left "publication_base_changed")
              case updateBase of
                Left err -> pure (Left err)
                Right (baseFiles, baseSha, previousCommit) -> do
                  snapshotResult <- collectSnapshot workspace baseFiles inclusionManifest
                  case snapshotResult of
                    Left err -> pure (Left ("snapshot_failed:" <> snapshotErrorText err))
                    Right snapshot ->
                      case publicationTemplate (publicationTaskId record) (publicationRevision record) of
                        Left err -> pure (Left (T.pack (show err)))
                        Right template -> do
                          materialized <- materializeSnapshot snapshotStoreRoot snapshot
                          case materialized of
                            Left err -> pure (Left ("snapshot_storage_failed:" <> snapshotErrorText err))
                            Right _ -> do
                              let payloadText =
                                    publicationCommitMessage template
                                      <> "\n"
                                      <> publicationPullRequestTitle template
                                      <> "\n"
                                      <> publicationPullRequestBody template
                                  payloadDigest = T.pack (sha256Hex (TE.encodeUtf8 payloadText))
                                  parentSha = maybe baseSha id previousCommit
                              pure
                                ( Right
                                    SnapshotPreparation
                                      { prepareBaseSha = baseSha
                                      , prepareParentSha = Just parentSha
                                      , prepareMergeBaseSha = Just baseSha
                                      , prepareExpectedOldSha = previousCommit
                                      , prepareSnapshotDigest = snapshotDigestValue snapshot
                                      , preparePayloadDigest = payloadDigest
                                      , prepareExpiresAt = addUTCTime (fromIntegral approvalTtlSeconds) now
                                      }
                                )
