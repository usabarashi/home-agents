{-# LANGUAGE OverloadedStrings #-}

module InnerLoop.GitHub.BrokerRuntime
  ( prepareProductionCommit
  , productionPublicationOps
  , productionRecoveryOps
  ) where

import Control.Exception (IOException, try)
import Control.Monad (unless)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List (sortOn)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (defaultTimeLocale, formatTime)
import Data.Time.Clock (getCurrentTime)
import InnerLoop.GitHub (PublicationTemplate (..), TokenPurpose (..), publicationTemplate)
import InnerLoop.GitHub.Audit (BrokerAuditEvent (..), appendBrokerAudit)
import InnerLoop.GitHub.BrokerStore
import InnerLoop.GitHub.Client
import InnerLoop.GitHub.Git (CommitResult (..), buildSnapshotCommitAt, fetchParentCommit, initCleanRepo, pushCommit)
import InnerLoop.GitHub.Policy (PolicyTarget (..), verifyPublicationPolicy)
import InnerLoop.GitHub.Publication (PublicationOps (..), RecoveryOps (..), RecoveryResult (..))
import InnerLoop.GitHub.Sha256 (sha256Hex)
import InnerLoop.GitHub.Snapshot (Snapshot (..), loadMaterializedSnapshot)
import InnerLoop.Types (TaskId, taskIdText)
import System.Directory (createDirectoryIfMissing, removePathForcibly)
import System.FilePath ((</>))
import System.Posix.Files (setFileMode)

prepareProductionCommit :: BrokerStore -> GitHubClient -> FilePath -> PublicationRecord -> RepositoryBinding -> IO (Either Text ())
prepareProductionCommit store client stateRoot record binding
  | publicationState record /= PublicationCommitPending = pure (Left "publication_not_commit_pending")
  | bindingRepositoryId binding /= publicationRepositoryId record
      || bindingInstallationId binding /= Just (publicationInstallationId record) =
      pure (Left "repository_identity_mismatch")
  | otherwise = do
  let installation = fromMaybe 0 (bindingInstallationId binding)
      owner = bindingOwnerLogin binding
      repositoryNameValue = bindingRepositoryName binding
      workDir = stateRoot </> "work" </> T.unpack (publicationOperationId record)
      dateValue = T.pack (formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" (publicationRequestedAt record))
  snapshotLoaded <-
    case publicationSnapshotDigest record of
      Nothing -> pure (Left "snapshot_missing")
      Just digest -> do
        result <- loadMaterializedSnapshot (stateRoot </> "snapshots") digest
        pure (either (const (Left "snapshot_load_failed")) Right result)
  case snapshotLoaded of
    Left err -> pure (Left err)
    Right snapshot -> do
      template <-
        case publicationTemplate (publicationTaskId record) (publicationRevision record) of
          Left err -> pure (Left (T.pack (show err)))
          Right value -> pure (Right value)
      case template of
        Left err -> pure (Left err)
        Right templateValue -> do
          let payloadDigest = T.pack (sha256Hex (TE.encodeUtf8 (publicationCommitMessage templateValue <> "\n" <> publicationPullRequestTitle templateValue <> "\n" <> publicationPullRequestBody templateValue)))
          if publicationPayloadDigest record /= Just payloadDigest
            then pure (Left "payload_digest_mismatch")
            else do
              readTokenResult <- mintRepositoryTokenFor client TokenCloneRead installation repositoryNameValue
              case readTokenResult of
                Left err -> pure (Left (githubClientErrorCode err))
                Right readToken -> do
                  let parentSha = fromMaybe "" (publicationParentSha record)
                      fetchRef = if publicationRevision record <= 1 then publicationBaseRef record else publicationBranch record
                  _ <- try (removePathForcibly workDir) :: IO (Either IOException ())
                  createDirectoryIfMissing True workDir
                  _ <- try (setFileMode workDir 0o700) :: IO (Either IOException ())
                  initResult <- initCleanRepo "git" workDir
                  case initResult of
                    Left err -> cleanupWorkDir workDir >> pure (Left err)
                    Right () -> do
                      fetched <- fetchParentCommit "git" workDir (bindingRepositoryUrl binding) fetchRef parentSha (Just readToken)
                      case fetched of
                        Left err -> cleanupWorkDir workDir >> pure (Left err)
                        Right () -> do
                          committed <- buildSnapshotCommitAt "git" workDir parentSha snapshot (publicationCommitMessage templateValue) (Just dateValue)
                          cleanupWorkDir workDir
                          case committed of
                            Left err -> pure (Left err)
                            Right commit -> do
                              now <- getCurrentTime
                              recorded <-
                                completePublicationCommit
                                  store
                                  now
                                  (publicationOperationId record)
                                  (publicationPreparationGeneration record)
                                  (commitSha commit)
                                  (commitTreeSha commit)
                              pure (either (Left . brokerStoreErrorText) (const (Right ())) recorded)
  where
    cleanupWorkDir path = do
      _ <- try (removePathForcibly path) :: IO (Either IOException ())
      pure ()

previousPullRequestId :: BrokerStore -> TaskId -> Integer -> IO (Either Text (Maybe (Integer, Integer)))
previousPullRequestId store tid revision = do
  loaded <- listAllPublications store
  case loaded of
    Left err -> pure (Left (brokerStoreErrorText err))
    Right records ->
      let prior =
            reverse
              ( sortOn
                  publicationRevision
                  [ item
                  | item <- records
                  , publicationTaskId item == tid
                  , publicationRevision item < revision
                  , publicationState item == PublicationCompleted
                  , publicationPullRequestId item /= Nothing
                  , publicationPullRequestNumber item /= Nothing
                  ]
              )
       in case prior of
            previous : _ -> pure (Right (Just (fromMaybe 0 (publicationPullRequestId previous), fromMaybe 0 (publicationPullRequestNumber previous))))
            [] -> pure (Right Nothing)

productionRecoveryOps :: GitHubClient -> FilePath -> IO RecoveryOps
productionRecoveryOps client stateRoot =
  pure
    RecoveryOps
      { recoveryNow = getCurrentTime
      , recoveryCheck = \binding record -> do
          case publicationCommitSha record of
            Nothing -> pure (Right (RecoveryPending "commit_missing"))
            Just expectedCommit -> do
              let installation = fromMaybe 0 (bindingInstallationId binding)
                  owner = bindingOwnerLogin binding
                  repositoryNameValue = bindingRepositoryName binding
              remote <- getBranchSha client installation owner repositoryNameValue (publicationBranch record)
              case remote of
                Left _ -> pure (Right (RecoveryPending "github_unavailable"))
                Right Nothing -> pure (Right (RecoveryPending "remote_branch_missing"))
                Right (Just remoteSha)
                  | remoteSha /= expectedCommit -> pure (Right (RecoveryConflict "remote_sha_mismatch"))
                  | otherwise -> do
                      base <- getBranchSha client installation owner repositoryNameValue (publicationBaseRef record)
                      case base of
                        Left _ -> pure (Right (RecoveryPending "github_unavailable"))
                        Right Nothing -> pure (Right (RecoveryConflict "base_missing"))
                        Right (Just baseSha)
                          | publicationBaseSha record /= Just baseSha -> pure (Right (RecoveryConflict "base_changed"))
                          | publicationState record == PublicationPushedPendingApproval ->
                              pure (Right (RecoveryPending "pr_approval_required"))
                          | otherwise -> do
                              found <- lookupPullRequests client installation owner repositoryNameValue (publicationBranch record) (publicationBaseRef record)
                              pure $ case found of
                                Left _ -> Right (RecoveryPending "github_unavailable")
                                Right identities ->
                                  let matched =
                                        filter
                                          (\identity ->
                                             pullRequestId identity == fromMaybe (-1) (publicationPullRequestId record)
                                               && pullRequestNumber identity == fromMaybe (-1) (publicationPullRequestNumber record)
                                               && pullRequestState identity == "open"
                                               && pullRequestHeadSha identity == Just expectedCommit
                                               && pullRequestHeadRepoId identity == publicationRepositoryId record
                                               && pullRequestBaseRepoId identity == publicationRepositoryId record)
                                          identities
                                   in Right
                                        ( if length matched == 1
                                            then RecoveryCompleted
                                            else if null matched
                                              then RecoveryPending "pull_request_missing"
                                              else RecoveryConflict "pull_request_mismatch"
                                        )
      , recoveryAudit = appendBrokerAudit (stateRoot </> "audit" </> "audit.jsonl")
      }

productionPublicationOps :: BrokerStore -> GitHubClient -> FilePath -> Integer -> IO PublicationOps
productionPublicationOps store client stateRoot appId = do
  commitRef <- newIORef Nothing
  pure
    PublicationOps
      { opsStore = store
      , opsNow = getCurrentTime
      , opsVerifyPolicy = \binding record -> do
          result <-
            verifyPublicationPolicy client
              PolicyTarget
                { policyInstallationId = fromMaybe 0 (bindingInstallationId binding)
                , policyOwner = bindingOwnerLogin binding
                , policyRepository = bindingRepositoryName binding
                , policyDefaultBranch = bindingDefaultBranch binding
                , policyTaskBranchSample = publicationBranch record
                , policyAppId = appId
                }
          pure (either (Left . githubClientErrorCode) (const (Right ())) result)
      , opsPush = \binding record -> pushPublication commitRef binding record
      , opsVerifyPush = \binding record -> verifyPush binding record commitRef
      , opsCreatePullRequest = \binding record -> createPublicationPullRequest binding record commitRef
      , opsVerifyPullRequest = \binding record -> verifyPublicationPullRequest binding record commitRef
      , opsAudit = \event ->
          case auditPath stateRoot of
            path -> appendBrokerAudit path event
      }
  where
    auditPath root = root </> "audit" </> "audit.jsonl"

    pushPublication commitRef binding record = do
      let installation = fromMaybe 0 (bindingInstallationId binding)
          owner = bindingOwnerLogin binding
          repositoryNameValue = bindingRepositoryName binding
      snapshotLoaded <-
        case publicationSnapshotDigest record of
          Nothing -> pure (Left "snapshot_missing")
          Just digest -> do
            result <- loadMaterializedSnapshot (stateRoot </> "snapshots") digest
            pure (either (const (Left "snapshot_load_failed")) Right result)
      case snapshotLoaded of
        Left err -> pure (Left err)
        Right snapshot -> do
          templateResult <- case publicationTemplate (publicationTaskId record) (publicationRevision record) of
            Left err -> pure (Left (T.pack (show err)))
            Right template -> pure (Right template)
          case templateResult of
            Left err -> pure (Left err)
            Right template -> do
              let payloadDigest = T.pack (sha256Hex (TE.encodeUtf8 (publicationCommitMessage template <> "\n" <> publicationPullRequestTitle template <> "\n" <> publicationPullRequestBody template)))
              if publicationPayloadDigest record /= Just payloadDigest
                then pure (Left "payload_digest_mismatch")
                else do
                  remoteBefore <- getBranchSha client installation owner repositoryNameValue (publicationBranch record)
                  let expectedOld = publicationExpectedOldSha record
                      remoteMatches =
                        case (expectedOld, remoteBefore) of
                          (Nothing, Right Nothing) -> True
                          (Just expected, Right (Just observed)) -> expected == observed
                          _ -> False
                  baseBefore <- getBranchSha client installation owner repositoryNameValue (publicationBaseRef record)
                  let baseMatches = case (publicationBaseSha record, baseBefore) of
                        (Just expectedBase, Right (Just observedBase)) -> expectedBase == observedBase
                        _ -> False
                  if not remoteMatches
                    then pure (Left "branch_conflict")
                    else if not baseMatches
                      then pure (Left "base_changed")
                      else do
                      readTokenResult <- mintRepositoryTokenFor client TokenCloneRead installation repositoryNameValue
                      case readTokenResult of
                        Left err -> pure (Left (githubClientErrorCode err))
                        Right readToken -> do
                          let parentSha = fromMaybe "" (publicationParentSha record)
                              fetchRef = if publicationRevision record <= 1 then publicationBaseRef record else publicationBranch record
                              workDir = stateRoot </> "work" </> T.unpack (publicationOperationId record)
                          _ <- try (removePathForcibly workDir) :: IO (Either IOException ())
                          createDirectoryIfMissing True workDir
                          _ <- try (setFileMode workDir 0o700) :: IO (Either IOException ())
                          initResult <- initCleanRepo "git" workDir
                          case initResult of
                            Left err -> pure (Left err)
                            Right () -> do
                              fetched <- fetchParentCommit "git" workDir (bindingRepositoryUrl binding) fetchRef parentSha (Just readToken)
                              case fetched of
                                Left err -> pure (Left err)
                                Right () -> do
                                  let dateValue = T.pack (formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" (publicationRequestedAt record))
                                  commitResult <- buildSnapshotCommitAt "git" workDir parentSha snapshot (publicationCommitMessage template) (Just dateValue)
                                  case commitResult of
                                    Left err -> pure (Left err)
                                    Right commit
                                      | publicationCommitSha record /= Just (commitSha commit) || publicationTreeSha record /= Just (commitTreeSha commit) ->
                                          pure (Left "approved_commit_mismatch")
                                      | otherwise -> do
                                          writeTokenResult <- mintRepositoryTokenFor client TokenPushWrite installation repositoryNameValue
                                          case writeTokenResult of
                                            Left err -> pure (Left (githubClientErrorCode err))
                                            Right writeToken -> do
                                              pushed <- pushCommit "git" workDir (bindingRepositoryUrl binding) (publicationBranch record) (commitSha commit) (Just writeToken)
                                              case pushed of
                                                Left err -> pure (Left err)
                                                Right () -> do
                                                  writeIORef commitRef (Just (commitSha commit))
                                                  pure (Right ())

    verifyPush binding record commitRef = do
      commit <- readIORef commitRef
      case commit of
        Nothing -> pure (Left "commit_missing")
        Just expectedCommit -> do
          let installation = fromMaybe 0 (bindingInstallationId binding)
              owner = bindingOwnerLogin binding
              repositoryNameValue = bindingRepositoryName binding
          branch <- getBranchSha client installation owner repositoryNameValue (publicationBranch record)
          case branch of
            Left err -> pure (Left (githubClientErrorCode err))
            Right (Just remoteSha) ->
              if remoteSha /= expectedCommit
                then pure (Left "remote_sha_mismatch")
                else do
                  base <- getBranchSha client installation owner repositoryNameValue (publicationBaseRef record)
                  pure $ case base of
                    Left err -> Left (githubClientErrorCode err)
                    Right (Just baseSha)
                      | publicationBaseSha record == Just baseSha -> Right ()
                      | otherwise -> Left "base_changed"
                    Right Nothing -> Left "base_missing"

    createPublicationPullRequest binding record commitRef = do
      commit <- readIORef commitRef
      case commit of
        Nothing -> pure (Left "commit_missing")
        Just expectedCommit -> do
          let installation = fromMaybe 0 (bindingInstallationId binding)
          template <- case publicationTemplate (publicationTaskId record) (publicationRevision record) of
            Left err -> pure (Left (T.pack (show err)))
            Right value -> pure (Right value)
          case template of
            Left err -> pure (Left err)
            Right templateValue -> do
              priorPrResult <- previousPullRequestId store (publicationTaskId record) (publicationRevision record)
              case priorPrResult of
                Left err -> pure (Left err)
                Right (Just (priorId, priorNumber)) -> do
                  found <- lookupPullRequests client installation (bindingOwnerLogin binding) (bindingRepositoryName binding) (publicationBranch record) (publicationBaseRef record)
                  pure $ case found of
                    Left err -> Left (githubClientErrorCode err)
                    Right identities ->
                      case filter (\identity -> pullRequestId identity == priorId && pullRequestNumber identity == priorNumber && pullRequestState identity == "open" && pullRequestHeadRepoId identity == publicationRepositoryId record && pullRequestBaseRepoId identity == publicationRepositoryId record) identities of
                        [identity] -> Right (pullRequestId identity, pullRequestNumber identity)
                        _ -> Left "pull_request_missing"
                Right Nothing -> do
                  created <-
                    createPullRequest client
                      PullRequestInput
                        { pullRequestInputInstallationId = installation
                        , pullRequestInputOwner = bindingOwnerLogin binding
                        , pullRequestInputRepository = bindingRepositoryName binding
                        , pullRequestInputHead = publicationBranch record
                        , pullRequestInputBase = publicationBaseRef record
                        , pullRequestInputTitle = publicationPullRequestTitle templateValue
                        , pullRequestInputBody = publicationPullRequestBody templateValue
                        , pullRequestInputDraft = True
                        }
                  pure $ case created of
                    Left err -> Left (githubClientErrorCode err)
                    Right identity
                      | pullRequestHeadSha identity /= Just expectedCommit -> Left "pull_request_head_mismatch"
                      | otherwise -> Right (pullRequestId identity, pullRequestNumber identity)

    verifyPublicationPullRequest binding record commitRef = do
      commit <- readIORef commitRef
      case commit of
        Nothing -> pure (Left "commit_missing")
        Just expectedCommit -> do
          let installation = fromMaybe 0 (bindingInstallationId binding)
          found <-
            lookupPullRequests
              client
              installation
              (bindingOwnerLogin binding)
              (bindingRepositoryName binding)
              (publicationBranch record)
              (publicationBaseRef record)
          pure $ case found of
            Left err -> Left (githubClientErrorCode err)
            Right identities ->
              let matched = filter (\identity -> pullRequestId identity == fromMaybe (-1) (publicationPullRequestId record) && pullRequestNumber identity == fromMaybe (-1) (publicationPullRequestNumber record)) identities
               in case matched of
                    [identity]
                      | pullRequestState identity == "open"
                      , pullRequestHeadRef identity == publicationBranch record
                      , pullRequestBaseRef identity == publicationBaseRef record
                      , pullRequestHeadRepoId identity == publicationRepositoryId record
                      , pullRequestBaseRepoId identity == publicationRepositoryId record
                      , pullRequestHeadSha identity == Just expectedCommit -> Right ()
                    _ -> Left "pull_request_mismatch"
      where
        _ = commitRef
