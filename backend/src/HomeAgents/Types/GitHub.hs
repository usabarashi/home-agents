{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.Types.GitHub
  ( TaskRepositoryCapability (..)
  , TaskPullRequestBinding (..)
  , PullRequestCheckRun (..)
  , PullRequestCommitStatus (..)
  , PullRequestCiEvidence (..)
  , PullRequestMergeTarget (..)
  , MergeExecutionResult (..)
  , MergeReconciliationResult (..)
  , PullRequestUpdateTarget (..)
  , PullRequestUpdateExecutionResult (..)
  , PullRequestUpdateReconciliationResult (..)
  , TaskRepositoryBinding (..)
  , capabilityText
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, (.:), (.:?), (.=))
import Data.Text (Text)

data TaskRepositoryCapability = TaskRepositoryReadOnly | TaskRepositoryEditable
  deriving stock (Eq, Show)

data PullRequestCheckRun = PullRequestCheckRun
  { pullRequestCheckRunId :: Integer
  , pullRequestCheckRunName :: Text
  , pullRequestCheckRunStatus :: Text
  , pullRequestCheckRunConclusion :: Maybe Text
  , pullRequestCheckRunHeadSha :: Text
  , pullRequestCheckRunAppId :: Maybe Integer
  , pullRequestCheckRunAppSlug :: Maybe Text
  }
  deriving stock (Eq, Show)

instance ToJSON PullRequestCheckRun where
  toJSON run =
    object
      [ "id" .= pullRequestCheckRunId run
      , "name" .= pullRequestCheckRunName run
      , "status" .= pullRequestCheckRunStatus run
      , "conclusion" .= pullRequestCheckRunConclusion run
      , "head_sha" .= pullRequestCheckRunHeadSha run
      , "app_id" .= pullRequestCheckRunAppId run
      , "app_slug" .= pullRequestCheckRunAppSlug run
      ]

instance FromJSON PullRequestCheckRun where
  parseJSON = withObject "PullRequestCheckRun" $ \objectValue ->
    PullRequestCheckRun
      <$> objectValue .: "id"
      <*> objectValue .: "name"
      <*> objectValue .: "status"
      <*> objectValue .:? "conclusion"
      <*> objectValue .: "head_sha"
      <*> objectValue .:? "app_id"
      <*> objectValue .:? "app_slug"

data PullRequestCommitStatus = PullRequestCommitStatus
  { pullRequestStatusContext :: Text
  , pullRequestStatusState :: Text
  , pullRequestStatusHeadSha :: Text
  , pullRequestStatusCreatorId :: Maybe Integer
  , pullRequestStatusCreatorLogin :: Maybe Text
  }
  deriving stock (Eq, Show)

instance ToJSON PullRequestCommitStatus where
  toJSON status =
    object
      [ "context" .= pullRequestStatusContext status
      , "state" .= pullRequestStatusState status
      , "head_sha" .= pullRequestStatusHeadSha status
      , "creator_id" .= pullRequestStatusCreatorId status
      , "creator_login" .= pullRequestStatusCreatorLogin status
      ]

instance FromJSON PullRequestCommitStatus where
  parseJSON = withObject "PullRequestCommitStatus" $ \objectValue ->
    PullRequestCommitStatus
      <$> objectValue .: "context"
      <*> objectValue .: "state"
      <*> objectValue .: "head_sha"
      <*> objectValue .:? "creator_id"
      <*> objectValue .:? "creator_login"

data PullRequestCiEvidence = PullRequestCiEvidence
  { ciRepositoryId :: Integer
  , ciPullRequestNumber :: Integer
  , ciHeadSha :: Text
  , ciComplete :: Bool
  , ciState :: Text
  , ciReason :: Maybe Text
  , ciCheckRuns :: [PullRequestCheckRun]
  , ciStatuses :: [PullRequestCommitStatus]
  }
  deriving stock (Eq, Show)

instance ToJSON PullRequestCiEvidence where
  toJSON evidence =
    object
      [ "repository_id" .= ciRepositoryId evidence
      , "pull_request_number" .= ciPullRequestNumber evidence
      , "head_sha" .= ciHeadSha evidence
      , "complete" .= ciComplete evidence
      , "state" .= ciState evidence
      , "reason" .= ciReason evidence
      , "check_runs" .= ciCheckRuns evidence
      , "statuses" .= ciStatuses evidence
      ]

instance FromJSON PullRequestCiEvidence where
  parseJSON = withObject "PullRequestCiEvidence" $ \objectValue ->
    PullRequestCiEvidence
      <$> objectValue .: "repository_id"
      <*> objectValue .: "pull_request_number"
      <*> objectValue .: "head_sha"
      <*> objectValue .: "complete"
      <*> objectValue .: "state"
      <*> objectValue .:? "reason"
      <*> objectValue .: "check_runs"
      <*> objectValue .: "statuses"

data TaskPullRequestBinding = TaskPullRequestBinding
  { taskPullRequestNumber :: Integer
  , taskPullRequestId :: Integer
  , taskPullRequestBaseRef :: Text
  , taskPullRequestBaseSha :: Text
  , taskPullRequestHeadRepositoryId :: Integer
  , taskPullRequestHeadRef :: Text
  , taskPullRequestHeadSha :: Text
  }
  deriving stock (Eq, Show)

instance ToJSON TaskPullRequestBinding where
  toJSON binding =
    object
      [ "pull_request_number" .= taskPullRequestNumber binding
      , "pull_request_id" .= taskPullRequestId binding
      , "base_ref" .= taskPullRequestBaseRef binding
      , "base_sha" .= taskPullRequestBaseSha binding
      , "head_repository_id" .= taskPullRequestHeadRepositoryId binding
      , "head_ref" .= taskPullRequestHeadRef binding
      , "head_sha" .= taskPullRequestHeadSha binding
      ]

instance FromJSON TaskPullRequestBinding where
  parseJSON = withObject "TaskPullRequestBinding" $ \objectValue ->
    TaskPullRequestBinding
      <$> objectValue .: "pull_request_number"
      <*> objectValue .: "pull_request_id"
      <*> objectValue .: "base_ref"
      <*> objectValue .: "base_sha"
      <*> objectValue .: "head_repository_id"
      <*> objectValue .: "head_ref"
      <*> objectValue .: "head_sha"

data PullRequestMergeTarget = PullRequestMergeTarget
  { mergeTargetRepositoryId :: Integer
  , mergeTargetPullRequestNumber :: Integer
  , mergeTargetPullRequestId :: Integer
  , mergeTargetHeadRepositoryId :: Integer
  , mergeTargetHeadSha :: Text
  , mergeTargetBaseRef :: Text
  , mergeTargetBaseSha :: Text
  , mergeTargetMethod :: Text
  }
  deriving stock (Eq, Show)

data MergeExecutionResult
  = MergeExecutionMerged Text
  | MergeExecutionOutcomeUnknown
  | MergeExecutionDenied Text
  deriving stock (Eq, Show)

data MergeReconciliationResult
  = MergeReconciledMerged (Maybe Text)
  | MergeReconciledOpen
  | MergeReconciledClosed
  deriving stock (Eq, Show)

data PullRequestUpdateTarget = PullRequestUpdateTarget
  { updateOperationId :: Text
  , updateRepositoryId :: Integer
  , updatePullRequestNumber :: Integer
  , updateExpectedHeadSha :: Text
  , updateTreeSha :: Text
  , updateCommitMessage :: Text
  }
  deriving stock (Eq, Show)

data PullRequestUpdateExecutionResult
  = PullRequestUpdateCompleted Text
  | PullRequestUpdateOutcomeUnknown
  | PullRequestUpdateDenied Text
  deriving stock (Eq, Show)

data PullRequestUpdateReconciliationResult
  = UpdateReconciledSucceeded Text
  | UpdateReconciledNotApplied
  | UpdateReconciledConflict
  deriving stock (Eq, Show)

data TaskRepositoryBinding = TaskRepositoryBinding
  { taskBindingRepositoryUrl :: Text
  , taskBindingRepositoryId :: Integer
  , taskBindingOwnerId :: Integer
  , taskBindingOwnerLogin :: Text
  , taskBindingRepositoryName :: Text
  , taskBindingInstallationId :: Maybe Integer
  , taskBindingCapability :: TaskRepositoryCapability
  , taskBindingDefaultBranch :: Text
  , taskBindingPullRequest :: Maybe TaskPullRequestBinding
  , taskBindingPublicationMode :: Maybe Text
  }
  deriving stock (Eq, Show)

instance ToJSON TaskRepositoryBinding where
  toJSON binding =
    object
      [ "repository_url" .= taskBindingRepositoryUrl binding
      , "repository_id" .= taskBindingRepositoryId binding
      , "owner_id" .= taskBindingOwnerId binding
      , "owner_login" .= taskBindingOwnerLogin binding
      , "repository_name" .= taskBindingRepositoryName binding
      , "installation_id" .= taskBindingInstallationId binding
      , "capability" .= capabilityText (taskBindingCapability binding)
      , "default_branch" .= taskBindingDefaultBranch binding
      , "pull_request" .= taskBindingPullRequest binding
      , "publication_mode" .= taskBindingPublicationMode binding
      ]

instance FromJSON TaskRepositoryBinding where
  parseJSON = withObject "TaskRepositoryBinding" $ \objectValue -> do
    capability <- objectValue .: "capability"
    parsedCapability <- case (capability :: Text) of
      "editable" -> pure TaskRepositoryEditable
      "read_only" -> pure TaskRepositoryReadOnly
      _ -> fail "unknown repository capability"
    TaskRepositoryBinding
      <$> objectValue .: "repository_url"
      <*> objectValue .: "repository_id"
      <*> objectValue .: "owner_id"
      <*> objectValue .: "owner_login"
      <*> objectValue .: "repository_name"
      <*> objectValue .:? "installation_id"
      <*> pure parsedCapability
      <*> objectValue .: "default_branch"
      <*> objectValue .:? "pull_request"
      <*> objectValue .:? "publication_mode"

capabilityText :: TaskRepositoryCapability -> Text
capabilityText capability = case capability of
  TaskRepositoryEditable -> "editable"
  TaskRepositoryReadOnly -> "read_only"
