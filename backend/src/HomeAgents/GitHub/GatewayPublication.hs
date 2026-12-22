{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.GitHub.GatewayPublication
  ( gatewayPrepareCommit
  , gatewayPublicationOps
  , gatewayRecoveryOps
  ) where

import Control.Exception (IOException, bracket, try)
import Control.Monad (when)
import Control.Monad.Except (ExceptT (..), runExceptT, throwError)
import Data.Aeson (Value (..), eitherDecodeStrict', encode, object, withObject, (.:), (.=))
import Data.Aeson.Types (Parser, parseEither)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BL
import Data.List (sortOn)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (defaultTimeLocale, formatTime)
import Data.Time.Clock (getCurrentTime)
import HomeAgents.Base64 (base64Encode)
import HomeAgents.GitHub (PublicationTemplate (..), RepositoryUrl, parseRepositoryUrl, publicationTemplate)
import HomeAgents.GitHub.Audit (appendBrokerAudit)
import HomeAgents.GitHub.BrokerStore
import HomeAgents.GitHub.Gateway
  ( GitHubGatewayConfig (..)
  , gatewayFetchParentCommit
  , gatewayPostJson
  , requireValidGatewayConfig
  )
import HomeAgents.GitHub.Git (CommitResult (..), buildSnapshotCommitAt, initCleanRepo)
import HomeAgents.GitHub.Publication (PublicationOps (..), RecoveryOps (..), RecoveryResult (..))
import HomeAgents.GitHub.Sha256 (sha256Hex)
import HomeAgents.GitHub.Snapshot (Snapshot (..), SnapshotFile (..), loadMaterializedSnapshot)
import HomeAgents.SafeDelete (deleteTreeAt)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>), takeDirectory, takeFileName)
import System.Posix.Files (setFileMode)
import System.Posix.IO (OpenFileFlags (..), OpenMode (ReadOnly), closeFd, defaultFileFlags, openFd)
import System.Posix.Types (Fd)

gatewayPrepareCommit :: BrokerStore -> GitHubGatewayConfig -> FilePath -> PublicationRecord -> RepositoryBinding -> IO (Either Text ())
gatewayPrepareCommit store gatewayConfig stateRoot record _binding =
  runExceptT $ do
    when (publicationState record /= PublicationCommitPending) $
      throwError "publication_not_commit_pending"
    bindingMaybe <-
      ExceptT $
        fmap (either (Left . brokerStoreErrorText) Right) $
          getBinding store (publicationTaskId record)
    binding <- maybe (throwError "binding_missing") pure bindingMaybe
    when (not (bindingMatchesPublication binding record)) $
      throwError "repository_identity_mismatch"
    ExceptT $
      requireValidGatewayConfig gatewayConfig "git_fetch_failed" $
        runExceptT $
          gatewayPrepareCommitValidated store gatewayConfig stateRoot record binding

gatewayPrepareCommitValidated :: BrokerStore -> GitHubGatewayConfig -> FilePath -> PublicationRecord -> RepositoryBinding -> ExceptT Text IO ()
gatewayPrepareCommitValidated store gatewayConfig stateRoot record binding = do
  let workDir = stateRoot </> "work" </> T.unpack (publicationOperationId record)
      dateValue = T.pack (formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" (publicationRequestedAt record))
  snapshot <- ExceptT (loadSnapshotFor store stateRoot record)
  template <- ExceptT (loadPublicationTemplate record)
  ExceptT (verifyPayloadDigest record template)
  prepareGatewayCommit store gatewayConfig workDir dateValue record binding snapshot template

loadPublicationTemplate :: PublicationRecord -> IO (Either Text PublicationTemplate)
loadPublicationTemplate record =
  pure $ either (Left . T.pack . show) Right (publicationTemplate (publicationTaskId record) (publicationRevision record))

prepareGatewayCommit ::
  BrokerStore ->
  GitHubGatewayConfig ->
  FilePath ->
  Text ->
  PublicationRecord ->
  RepositoryBinding ->
  Snapshot ->
  PublicationTemplate ->
  ExceptT Text IO ()
prepareGatewayCommit store gatewayConfig workDir dateValue record binding snapshot template = do
  (repositoryUrl, parentSha) <-
    case (parseRepositoryUrlBinding (bindingRepositoryUrl binding), publicationParentSha record, publicationBaseSha record) of
      (Left err, _, _) -> throwError err
      (_, Nothing, _) -> throwError "parent_missing"
      (_, _, Nothing) -> throwError "base_missing"
      (Right url, Just sha, Just _) -> pure (url, sha)
  refName <- ExceptT (gatewayFetchRef store record)
  ExceptT $
    commitSnapshotWithRef
      store
      gatewayConfig
      workDir
      dateValue
      record
      binding
      snapshot
      template
      repositoryUrl
      parentSha
      refName

commitSnapshotWithRef ::
  BrokerStore ->
  GitHubGatewayConfig ->
  FilePath ->
  Text ->
  PublicationRecord ->
  RepositoryBinding ->
  Snapshot ->
  PublicationTemplate ->
  RepositoryUrl ->
  Text ->
  Text ->
  IO (Either Text ())
commitSnapshotWithRef store gatewayConfig workDir dateValue record _binding snapshot template repositoryUrl parentSha refName = do
  cleanupDir workDir
  createDirectoryIfMissing True workDir
  _ <- try (setFileMode workDir 0o700) :: IO (Either IOException ())
  initResult <- initCleanRepo (gatewayGitPath gatewayConfig) workDir
  case initResult of
    Left err -> cleanupDir workDir >> pure (Left err)
    Right () -> do
      fetched <- gatewayFetchParentCommit gatewayConfig workDir repositoryUrl refName parentSha
      case fetched of
        Left err -> cleanupDir workDir >> pure (Left err)
        Right () -> do
          committed <-
            buildSnapshotCommitAt
              (gatewayGitPath gatewayConfig)
              workDir
              parentSha
              snapshot
              (publicationCommitMessage template)
              (Just dateValue)
          cleanupDir workDir
          case committed of
            Left err -> pure (Left err)
            Right commit -> recordGatewayCommit store record commit

recordGatewayCommit :: BrokerStore -> PublicationRecord -> CommitResult -> IO (Either Text ())
recordGatewayCommit store record commit = do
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

parseRepositoryUrlBinding :: Text -> Either Text RepositoryUrl
parseRepositoryUrlBinding raw = case parseRepositoryUrl raw of
  Left _ -> Left "invalid_repository_url"
  Right value -> Right value

gatewayFetchRef :: BrokerStore -> PublicationRecord -> IO (Either Text Text)
gatewayFetchRef store record
  | publicationRevision record <= 1 = pure (Right (publicationBaseRef record))
  | otherwise = do
      loaded <- listPublicationsForTask store (publicationTaskId record)
      case loaded of
        Left err -> pure (Left (brokerStoreErrorText err))
        Right records ->
          let earlier =
                reverse
                  ( sortOn
                      publicationRevision
                      [ item
                      | item <- records
                      , publicationRevision item < publicationRevision record
                      , publicationState item == PublicationCompleted
                      ]
                  )
           in case earlier of
                previous : _ -> pure (Right (publicationBranch previous))
                [] -> pure (Right (publicationBaseRef record))

verifyPayloadDigest :: PublicationRecord -> PublicationTemplate -> IO (Either Text ())
verifyPayloadDigest record template =
  pure $
    let payloadDigest =
          T.pack
            ( sha256Hex
                ( TE.encodeUtf8
                    ( publicationCommitMessage template
                        <> "\n"
                        <> publicationPullRequestTitle template
                        <> "\n"
                        <> publicationPullRequestBody template
                    )
                )
            )
     in if publicationPayloadDigest record /= Just payloadDigest
          then Left "payload_digest_mismatch"
          else Right ()

loadSnapshotFor :: BrokerStore -> FilePath -> PublicationRecord -> IO (Either Text Snapshot)
loadSnapshotFor _ stateRoot record =
  case publicationSnapshotDigest record of
    Nothing -> pure (Left "snapshot_missing")
    Just digest -> do
      loaded <- loadMaterializedSnapshot (stateRoot </> "snapshots") digest
      pure (either (const (Left "snapshot_load_failed")) Right loaded)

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

gatewayPublicationOps :: BrokerStore -> GitHubGatewayConfig -> FilePath -> IO PublicationOps
gatewayPublicationOps store gatewayConfig stateRoot =
  pure
    PublicationOps
      { opsStore = store
      , opsNow = getCurrentTime
      , opsVerifyPolicy = \_ record -> do
          bindingCheck <- revalidateBindingFor record
          case bindingCheck of
            Left err -> pure (Left err)
            Right () -> do
              result <-
                gatewayPostValue
                  gatewayConfig
                  30
                  "/v1/publications/verify"
                  ( object
                      [ "publication_id" .= publicationOperationId record
                      , "repository_id" .= publicationRepositoryId record
                      , "base_ref" .= publicationBaseRef record
                      , "branch" .= publicationBranch record
                      ]
                  )
              pure (either Left (const (Right ())) result)
      , opsPush = \_ record -> do
          bindingCheck <- revalidateBindingFor record
          case bindingCheck of
            Left err -> pure (Left err)
            Right () -> pushViaGateway record
      , opsVerifyPush = \_ record -> do
          bindingCheck <- revalidateBindingFor record
          case bindingCheck of
            Left err -> pure (Left err)
            Right () -> verifyBranchViaGateway record
      , opsCreatePullRequest = \_ record -> do
          bindingCheck <- revalidateBindingFor record
          case bindingCheck of
            Left err -> pure (Left err)
            Right () -> createPullRequestViaGateway record
      , opsVerifyPullRequest = \_ record -> do
          bindingCheck <- revalidateBindingFor record
          case bindingCheck of
            Left err -> pure (Left err)
            Right () -> verifyPullRequestViaGateway record
      , opsAudit = \event -> appendBrokerAudit (stateRoot </> "audit" </> "audit.jsonl") event
      }
  where
    revalidateBindingFor record = do
      loaded <- getBinding store (publicationTaskId record)
      case loaded of
        Left err -> pure (Left (brokerStoreErrorText err))
        Right Nothing -> pure (Left "binding_missing")
        Right (Just binding) -> verifyBindingIdentity binding record

    verifyBindingIdentity binding record
      | not (bindingMatchesPublication binding record) = pure (Left "repository_identity_mismatch")
      | publicationState record == PublicationPreparationFailed = pure (Left "publication_preparation_failed")
      | otherwise = pure (Right ())

    pushViaGateway record = do
      snapshotLoaded <- loadSnapshotFor store stateRoot record
      case snapshotLoaded of
        Left err -> pure (Left err)
        Right snapshot -> do
          templateResult <- case publicationTemplate (publicationTaskId record) (publicationRevision record) of
            Left err -> pure (Left (T.pack (show err)))
            Right template -> pure (Right template)
          case templateResult of
            Left err -> pure (Left err)
            Right template -> do
              payloadCheck <- verifyPayloadDigest record template
              case payloadCheck of
                Left err -> pure (Left err)
                Right () ->
                  case (publicationCommitSha record, publicationTreeSha record, publicationParentSha record, publicationBaseSha record) of
                    (Just commitShaValue, Just treeShaValue, Just parentShaValue, Just baseShaValue) -> do
                      let dateText = T.pack (formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" (publicationRequestedAt record))
                          identity = object ["name" .= ("home-agents" :: Text), "email" .= ("home-agents@localhost" :: Text), "date" .= dateText]
                          files = map snapshotFileJson (snapshotFiles snapshot)
                          request =
                            object
                              [ "publication_id" .= publicationOperationId record
                              , "repository_id" .= publicationRepositoryId record
                              , "branch" .= publicationBranch record
                              , "base_ref" .= publicationBaseRef record
                              , "base_sha" .= baseShaValue
                              , "parent_sha" .= parentShaValue
                              , "commit_sha" .= commitShaValue
                              , "tree_sha" .= treeShaValue
                              , "message" .= (publicationCommitMessage template <> "\n")
                              , "author" .= identity
                              , "committer" .= identity
                              , "files" .= files
                              ]
                      result <- gatewayPostValue gatewayConfig 120 "/v1/publications/push" request
                      pure (either Left (const (Right ())) result)
                    _ -> pure (Left "commit_missing")

    verifyBranchViaGateway record =
      case (publicationBaseSha record, publicationCommitSha record) of
        (Just baseShaValue, Just commitShaValue) -> do
          result <-
            gatewayPostValue
              gatewayConfig
              30
              "/v1/publications/branch-status"
              ( object
                  [ "publication_id" .= publicationOperationId record
                  , "repository_id" .= publicationRepositoryId record
                  , "branch" .= publicationBranch record
                  , "base_ref" .= publicationBaseRef record
                  , "base_sha" .= baseShaValue
                  , "commit_sha" .= commitShaValue
                  ]
              )
          pure $ case result of
            Left "branch_missing" -> Left "remote_sha_mismatch"
            Left code -> Left code
            Right _ -> Right ()
        _ -> pure (Left "commit_missing")

    createPullRequestViaGateway record = do
      templateResult <- case publicationTemplate (publicationTaskId record) (publicationRevision record) of
        Left err -> pure (Left (T.pack (show err)))
        Right template -> pure (Right template)
      case templateResult of
        Left err -> pure (Left err)
        Right template ->
          case (publicationBaseSha record, publicationCommitSha record) of
            (Just baseShaValue, Just commitShaValue) -> do
              result <-
                gatewayPostValue
                  gatewayConfig
                  120
                  "/v1/publications/pull-request"
                  ( object
                      [ "publication_id" .= publicationOperationId record
                      , "repository_id" .= publicationRepositoryId record
                      , "branch" .= publicationBranch record
                      , "base_ref" .= publicationBaseRef record
                      , "base_sha" .= baseShaValue
                      , "commit_sha" .= commitShaValue
                      , "title" .= publicationPullRequestTitle template
                      , "body" .= publicationPullRequestBody template
                      ]
                  )
              pure $ case result of
                Left code -> Left code
                Right bodyValue ->
                  case parseEither parsePullRequestResponse bodyValue of
                    Left _ -> Left "github_invalid_response"
                    Right (prId, prNumber)
                      | prId > 0 && prNumber > 0 -> Right (prId, prNumber)
                      | otherwise -> Left "github_invalid_response"
            _ -> pure (Left "commit_missing")

    verifyPullRequestViaGateway record =
      case (publicationBaseSha record, publicationCommitSha record, publicationPullRequestId record, publicationPullRequestNumber record) of
        (Just baseShaValue, Just commitShaValue, Just prId, Just prNumber) -> do
          result <-
            gatewayPostValue
              gatewayConfig
              30
              "/v1/publications/pull-request-status"
              ( object
                  [ "publication_id" .= publicationOperationId record
                  , "repository_id" .= publicationRepositoryId record
                  , "branch" .= publicationBranch record
                  , "base_ref" .= publicationBaseRef record
                  , "base_sha" .= baseShaValue
                  , "commit_sha" .= commitShaValue
                  , "pr_id" .= prId
                  , "pr_number" .= prNumber
                  ]
              )
          pure (either Left (const (Right ())) result)
        _ -> pure (Left "pull_request_missing")

parsePullRequestResponse :: Value -> Parser (Integer, Integer)
parsePullRequestResponse = withObject "publication pull request response" $ \objectValue -> do
  prId <- objectValue .: "pr_id"
  prNumber <- objectValue .: "pr_number"
  pure (prId, prNumber)

snapshotFileJson :: SnapshotFile -> Value
snapshotFileJson file =
  object
    [ "path" .= snapshotPath file
    , "mode" .= (if snapshotExecutable file then ("100755" :: Text) else "100644")
    , "content" .= base64Encode (snapshotContent file)
    ]

gatewayPostValue :: GitHubGatewayConfig -> Int -> Text -> Value -> IO (Either Text Value)
gatewayPostValue config timeoutSeconds path requestBody = do
  response <- gatewayPostJson config timeoutSeconds path (BL.toStrict (encode requestBody))
  pure $
    case response of
      Left err -> Left err
      Right (status, body)
        | status == 200 ->
            case eitherDecodeStrict' body of
              Left _ -> Left "github_invalid_response"
              Right value -> Right value
        | otherwise -> Left (decodeGatewayError status body)

decodeGatewayError :: Int -> BS.ByteString -> Text
decodeGatewayError status body =
  case eitherDecodeStrict' body of
    Right value ->
      case parseEither parseErrorCode value of
        Right code | validErrorCode code -> code
        _ -> fallback
    Left _ -> fallback
  where
    parseErrorCode = withObject "gateway error" $ \objectValue -> do
      errorObject <- objectValue .: "error"
      errorObject .: "code"
    fallback
      | status == 403 = "publication_policy_denied"
      | status == 409 = "publication_conflict"
      | status >= 500 || status == 429 = "github_unavailable"
      | otherwise = "github_invalid_response"
    validErrorCode code =
      not (T.null code)
        && T.length code <= 128
        && T.all (\c -> (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c == '_' || c == '-') code

gatewayRecoveryOps :: GitHubGatewayConfig -> FilePath -> IO RecoveryOps
gatewayRecoveryOps gatewayConfig stateRoot =
  pure
    RecoveryOps
      { recoveryNow = getCurrentTime
      , recoveryCheck = checkPublicationRecovery gatewayConfig
      , recoveryAudit = appendBrokerAudit (stateRoot </> "audit" </> "audit.jsonl")
      }

checkPublicationRecovery :: GitHubGatewayConfig -> RepositoryBinding -> PublicationRecord -> IO (Either Text RecoveryResult)
checkPublicationRecovery gatewayConfig binding record
  | not (bindingMatchesPublication binding record) =
      pure (Right (RecoveryConflict "repository_identity_mismatch"))
  | otherwise =
      case (publicationBaseSha record, publicationCommitSha record) of
        (Just baseShaValue, Just commitShaValue) -> do
          branchResult <- gatewayPostValue gatewayConfig 30 "/v1/publications/branch-status" (recoveryStatusPayload record baseShaValue commitShaValue Nothing)
          handleRecoveryBranch gatewayConfig record baseShaValue commitShaValue branchResult
        _ -> pure (Right (RecoveryPending "commit_missing"))

recoveryStatusPayload :: PublicationRecord -> Text -> Text -> Maybe (Integer, Integer) -> Value
recoveryStatusPayload record baseShaValue commitShaValue pullRequest =
  object
    ( [ "publication_id" .= publicationOperationId record
      , "repository_id" .= publicationRepositoryId record
      , "branch" .= publicationBranch record
      , "base_ref" .= publicationBaseRef record
      , "base_sha" .= baseShaValue
      , "commit_sha" .= commitShaValue
      ]
        <> case pullRequest of
          Nothing -> []
          Just (prId, prNumber) ->
            [ "pr_id" .= prId
            , "pr_number" .= prNumber
            ]
    )

handleRecoveryBranch :: GitHubGatewayConfig -> PublicationRecord -> Text -> Text -> Either Text Value -> IO (Either Text RecoveryResult)
handleRecoveryBranch gatewayConfig record baseShaValue commitShaValue branchResult =
  case branchResult of
    Left code -> pure (Right (recoveryBranchFailure code))
    Right _ ->
      if publicationState record == PublicationPushedPendingApproval
        then pure (Right (RecoveryPending "pr_approval_required"))
        else checkRecoveryPullRequest gatewayConfig record baseShaValue commitShaValue

recoveryBranchFailure :: Text -> RecoveryResult
recoveryBranchFailure code =
  case code of
    "branch_missing" -> RecoveryPending "remote_branch_missing"
    "base_missing" -> RecoveryConflict "base_missing"
    "base_changed" -> RecoveryConflict "base_changed"
    "remote_sha_mismatch" -> RecoveryConflict "remote_sha_mismatch"
    "publication_conflict" -> RecoveryConflict "publication_conflict"
    _ -> RecoveryPending "github_unavailable"

checkRecoveryPullRequest :: GitHubGatewayConfig -> PublicationRecord -> Text -> Text -> IO (Either Text RecoveryResult)
checkRecoveryPullRequest gatewayConfig record baseShaValue commitShaValue =
  case (publicationPullRequestId record, publicationPullRequestNumber record) of
    (Just prId, Just prNumber) -> do
      prResult <-
        gatewayPostValue
          gatewayConfig
          30
          "/v1/publications/pull-request-status"
          (recoveryStatusPayload record baseShaValue commitShaValue (Just (prId, prNumber)))
      pure (Right (recoveryPullRequestOutcome prResult))
    _ -> pure (Right (RecoveryPending "pull_request_missing"))

recoveryPullRequestOutcome :: Either Text Value -> RecoveryResult
recoveryPullRequestOutcome result =
  case result of
    Right _ -> RecoveryCompleted
    Left "pull_request_missing" -> RecoveryPending "pull_request_missing"
    Left "pull_request_mismatch" -> RecoveryConflict "pull_request_mismatch"
    Left "pull_request_head_mismatch" -> RecoveryConflict "pull_request_head_mismatch"
    Left "publication_conflict" -> RecoveryConflict "publication_conflict"
    Left _ -> RecoveryPending "github_unavailable"
