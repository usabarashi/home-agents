{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.GitHub.SnapshotProvider
  ( prepareSnapshotProvider
  ) where

import Control.Monad (when)
import Control.Monad.Except (ExceptT (..), runExceptT, throwError)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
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
import HomeAgents.Types (taskIdText)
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
prepareSnapshotProvider store stateRoot checkoutRoot snapshotStoreRoot approvalTtlSeconds now record binding inclusionManifest =
  runExceptT $ do
    manifest <- ExceptT (loadBaseManifest stateRoot (publicationTaskId record))
    when
      ( manifestRepositoryId manifest /= publicationRepositoryId record
          || manifestRepositoryId manifest /= bindingRepositoryId binding
      )
      (throwError "base_manifest_repository_mismatch")
    when (manifestPullRequestMismatch manifest) (throwError "base_manifest_pull_request_mismatch")
    earlier <-
      ExceptT $
        fmap (either (Left . brokerStoreErrorText) Right) $
          listPublicationsForTask store (publicationTaskId record)
    let completed = completedPublications record earlier
        workspace = checkoutRoot </> T.unpack (taskIdText (publicationTaskId record))
    (baseFiles, baseSha, previousCommit) <- ExceptT (resolveUpdateBase snapshotStoreRoot manifest completed)
    ExceptT $
      prepareWithBase
        store
        snapshotStoreRoot
        approvalTtlSeconds
        now
        record
        inclusionManifest
        workspace
        baseFiles
        baseSha
        previousCommit

manifestPullRequestMismatch :: BaseManifest -> Bool
manifestPullRequestMismatch manifest = manifestPullRequest manifest /= Nothing

completedPublications :: PublicationRecord -> [PublicationRecord] -> [PublicationRecord]
completedPublications record earlier =
  reverse
    ( sortOn publicationRevision
        [ item
        | item <- earlier
        , publicationRevision item < publicationRevision record
        , publicationState item == PublicationCompleted
        , publicationRepositoryId item == publicationRepositoryId record
        , publicationInstallationId item == publicationInstallationId record
        ]
    )

resolveUpdateBase :: FilePath -> BaseManifest -> [PublicationRecord] -> IO (Either Text (Map.Map Text BaseFile, Text, Maybe Text))
resolveUpdateBase snapshotStoreRoot manifest completed =
  case completed of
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

prepareWithBase ::
  BrokerStore ->
  FilePath ->
  Integer ->
  UTCTime ->
  PublicationRecord ->
  Set Text ->
  FilePath ->
  Map.Map Text BaseFile ->
  Text ->
  Maybe Text ->
  IO (Either Text SnapshotPreparation)
prepareWithBase store snapshotStoreRoot approvalTtlSeconds now record inclusionManifest workspace baseFiles baseSha previousCommit =
  runExceptT $ do
    snapshot <-
      ExceptT $
        fmap (either (Left . ("snapshot_failed:" <>) . snapshotErrorText) Right) $
          collectSnapshot workspace baseFiles inclusionManifest
    template <- ExceptT (loadTemplate record)
    ExceptT $
      fmap (either (Left . ("snapshot_storage_failed:" <>) . snapshotErrorText) Right) $
        materializeSnapshot snapshotStoreRoot snapshot
    pure (buildPreparation approvalTtlSeconds now template baseSha previousCommit snapshot)

loadTemplate :: PublicationRecord -> IO (Either Text PublicationTemplate)
loadTemplate record =
  pure $ either (Left . T.pack . show) Right (publicationTemplate (publicationTaskId record) (publicationRevision record))

buildPreparation ::
  Integer ->
  UTCTime ->
  PublicationTemplate ->
  Text ->
  Maybe Text ->
  Snapshot ->
  SnapshotPreparation
buildPreparation approvalTtlSeconds now template baseSha previousCommit snapshot =
  let payloadText =
        publicationCommitMessage template
          <> "\n"
          <> publicationPullRequestTitle template
          <> "\n"
          <> publicationPullRequestBody template
      payloadDigest = T.pack (sha256Hex (TE.encodeUtf8 payloadText))
      parentSha = maybe baseSha id previousCommit
   in SnapshotPreparation
        { prepareBaseSha = baseSha
        , prepareParentSha = Just parentSha
        , prepareMergeBaseSha = Just baseSha
        , prepareExpectedOldSha = previousCommit
        , prepareSnapshotDigest = snapshotDigestValue snapshot
        , preparePayloadDigest = payloadDigest
        , prepareExpiresAt = addUTCTime (fromIntegral approvalTtlSeconds) now
        }
