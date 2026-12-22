{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.Types
  ( TaskId
  , taskIdText
  , mkTaskId
  , AttemptId
  , attemptIdText
  , mkAttemptId
  , ClientLabel
  , clientLabelText
  , mkClientLabel
  , TaskState (..)
  , initialState
  , isTerminal
  , stateToText
  , parseState
  , FailureReason (..)
  , failureReasonToText
  , parseFailureReason
  , TaskSpec (..)
  , Attachment (..)
  , Resources (..)
  , resourcePolicyError
  , LogStream (..)
  , LogLevel (..)
  , LogEntry (..)
  , Attempt (..)
  , TaskRepositoryCapability (..)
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
  , Task (..)
  , newTask
  , currentAttempt
  , findAttempt
  , TaskStatus (..)
  , taskStatus
  , SessionAttempt (..)
  , SessionSummary (..)
  , SessionInfo (..)
  , SessionDetail (..)
  , taskSessionAttempt
  , taskSessionSummary
  , taskSessionInfo
  , taskSessionDetail
  , sessionPromptExcerpt
  , TaskError (..)
  , taskErrorText
  ) where

import HomeAgents.Types.Attachment
import HomeAgents.Types.Core
import HomeAgents.Types.GitHub
import HomeAgents.Types.Session
