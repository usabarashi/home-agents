{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.GitHub
  ( GitHubError (..)
  , githubErrorText
  , RepositoryUrl (..)
  , parseRepositoryUrl
  , repositoryUrlText
  , repositoryUrlKey
  , RepositoryCapability (..)
  , RepositoryResolution (..)
  , taskBranchName
  , PublicationTemplate (..)
  , publicationTemplate
  ) where

import Data.Char (isAsciiLower, isAsciiUpper, isControl, isDigit, isSpace)
import Data.Text (Text)
import qualified Data.Text as T
import HomeAgents.Types (TaskId, taskIdText)

data GitHubError
  = GitHubInvalidRepositoryUrl
  | GitHubRepositoryIdentityMismatch
  | GitHubRepositoryPrivate
  | GitHubInvalidDefaultBranch
  | GitHubInvalidRevision
  deriving stock (Eq, Show)

githubErrorText :: GitHubError -> Text
githubErrorText err = case err of
  GitHubInvalidRepositoryUrl -> "repository must be a canonical GitHub URL"
  GitHubRepositoryIdentityMismatch -> "GitHub repository identity does not match the request"
  GitHubRepositoryPrivate -> "private repository requires the GitHub gateway"
  GitHubInvalidDefaultBranch -> "repository default branch is invalid"
  GitHubInvalidRevision -> "publication revision must be positive"

data RepositoryUrl = RepositoryUrl
  { repositoryOwner :: Text
  , repositoryName :: Text
  }
  deriving stock (Eq, Ord, Show)

parseRepositoryUrl :: Text -> Either GitHubError RepositoryUrl
parseRepositoryUrl raw
  | not ("https://github.com/" `T.isPrefixOf` raw) = Left GitHubInvalidRepositoryUrl
  | T.any (\c -> isSpace c || isControl c || c == '?' || c == '#' || c == '@') raw = Left GitHubInvalidRepositoryUrl
  | otherwise =
      case T.splitOn "/" (T.drop (T.length "https://github.com/") raw) of
        [owner, name]
          | validOwner owner && validRepositoryName name -> Right (RepositoryUrl owner name)
        _ -> Left GitHubInvalidRepositoryUrl
  where
    validOwner owner =
      not (T.null owner)
        && T.length owner <= 39
        && T.all isOwnerChar owner
        && not (T.isPrefixOf "-" owner)
        && not (T.isSuffixOf "-" owner)
    validRepositoryName name =
      not (T.null name)
        && T.length name <= 100
        && name /= "."
        && name /= ".."
        && T.all isRepositoryChar name
        && not (T.isSuffixOf ".git" name)
    isOwnerChar c = isAsciiLower c || isAsciiUpper c || isDigit c || c == '-'
    isRepositoryChar c = isAsciiLower c || isAsciiUpper c || isDigit c || c == '-' || c == '_' || c == '.'

repositoryUrlText :: RepositoryUrl -> Text
repositoryUrlText repository =
  "https://github.com/" <> repositoryOwner repository <> "/" <> repositoryName repository

repositoryUrlKey :: RepositoryUrl -> (Text, Text)
repositoryUrlKey repository =
  (T.toLower (repositoryOwner repository), T.toLower (repositoryName repository))

data RepositoryCapability
  = RepositoryEditable
  | RepositoryReadOnly
  deriving stock (Eq, Show)

data RepositoryResolution = RepositoryResolution
  { resolvedRepositoryId :: Integer
  , resolvedRepositoryOwnerId :: Integer
  , resolvedRepositoryOwnerLogin :: Text
  , resolvedRepositoryName :: Text
  , resolvedRepositoryInstallationId :: Maybe Integer
  , resolvedRepositoryCapability :: RepositoryCapability
  , resolvedRepositoryDefaultBranch :: Text
  }
  deriving stock (Eq, Show)

taskBranchName :: TaskId -> Text
taskBranchName tid = "home-agents/" <> encodeBranchSegment (taskIdText tid)

encodeBranchSegment :: Text -> Text
encodeBranchSegment raw
  | validSegment raw = raw
  | otherwise = "%" <> T.concatMap encodeChar raw
  where
    validSegment value =
      not (T.null value)
        && value /= "."
        && value /= ".."
        && not (T.isPrefixOf "." value)
        && not (T.isSuffixOf "." value)
        && not (T.isSuffixOf ".lock" (T.toLower value))
        && not ("@{" `T.isInfixOf` value)
        && not (".." `T.isInfixOf` value)
        && not (T.any (\c -> c == ' ' || c == '~' || c == '^' || c == ':' || c == '?' || c == '*' || c == '[' || c == '\\' || fromEnum c < 32 || fromEnum c == 127) value)
    encodeChar c = T.pack [hexDigit (fromEnum c `div` 16), hexDigit (fromEnum c `mod` 16)]
    hexDigit n
      | n < 10 = toEnum (fromEnum '0' + n)
      | otherwise = toEnum (fromEnum 'a' + n - 10)

data PublicationTemplate = PublicationTemplate
  { publicationCommitMessage :: Text
  , publicationPullRequestTitle :: Text
  , publicationPullRequestBody :: Text
  }
  deriving stock (Eq, Show)

publicationTemplate :: TaskId -> Integer -> Either GitHubError PublicationTemplate
publicationTemplate tid revision
  | revision <= 0 = Left GitHubInvalidRevision
  | otherwise =
      Right
        PublicationTemplate
          { publicationCommitMessage =
              "home-agents: publish task " <> taskIdText tid <> " revision " <> T.pack (show revision)
          , publicationPullRequestTitle = "home-agents: task " <> taskIdText tid
          , publicationPullRequestBody =
              T.unlines
                [ "Changes submitted through home-agents."
                , "Task: " <> taskIdText tid
                , "Review the changes before merging."
                ]
          }
