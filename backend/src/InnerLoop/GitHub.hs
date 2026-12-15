{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

module InnerLoop.GitHub
  ( GitHubError (..)
  , githubErrorText
  , RepositoryUrl (..)
  , parseRepositoryUrl
  , repositoryUrlText
  , repositoryUrlKey
  , RepositoryVisibility (..)
  , RepositorySelection (..)
  , GitHubInstallation (..)
  , GitHubRepository (..)
  , AllowedInstallation (..)
  , RepositoryCapability (..)
  , RepositoryResolution (..)
  , resolveRepositoryAccess
  , TokenPurpose (..)
  , TokenRequest (..)
  , tokenPermissions
  , tokenRequestFor
  , taskBranchName
  , PublicationTemplate (..)
  , publicationTemplate
  ) where

import Data.Char (isAsciiLower, isAsciiUpper, isControl, isDigit, isSpace)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import InnerLoop.Types (TaskId, taskIdText)

data GitHubError
  = GitHubInvalidRepositoryUrl
  | GitHubRepositoryIdentityMismatch
  | GitHubRepositoryPrivate
  | GitHubInstallationSuspended
  | GitHubInstallationScopeAll
  | GitHubInstallationNotAllowed
  | GitHubInvalidDefaultBranch
  | GitHubInvalidRevision
  deriving stock (Eq, Show)

githubErrorText :: GitHubError -> Text
githubErrorText err = case err of
  GitHubInvalidRepositoryUrl -> "repository must be a canonical GitHub URL"
  GitHubRepositoryIdentityMismatch -> "GitHub repository identity does not match the request"
  GitHubRepositoryPrivate -> "private repository requires an authorized GitHub App installation"
  GitHubInstallationSuspended -> "GitHub App installation is suspended"
  GitHubInstallationScopeAll -> "GitHub App installations must use selected repositories only"
  GitHubInstallationNotAllowed -> "GitHub App installation is not authorized for this deployment"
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

data RepositoryVisibility = PublicRepository | PrivateRepository
  deriving stock (Eq, Show)

data RepositorySelection = SelectedRepositories | AllRepositories
  deriving stock (Eq, Show)

data GitHubInstallation = GitHubInstallation
  { installationId :: Integer
  , installationAccountId :: Integer
  , installationAccountLogin :: Text
  , installationSelection :: RepositorySelection
  , installationSuspended :: Bool
  }
  deriving stock (Eq, Show)

data GitHubRepository = GitHubRepository
  { gitHubRepositoryId :: Integer
  , gitHubRepositoryOwnerId :: Integer
  , gitHubRepositoryOwnerLogin :: Text
  , gitHubRepositoryName :: Text
  , gitHubRepositoryVisibility :: RepositoryVisibility
  , gitHubRepositoryDefaultBranch :: Text
  , gitHubRepositoryInstallation :: Maybe GitHubInstallation
  }
  deriving stock (Eq, Show)

data AllowedInstallation = AllowedInstallation
  { allowedInstallationId :: Integer
  , allowedInstallationAccountId :: Integer
  , allowedInstallationAccountLogin :: Text
  }
  deriving stock (Eq, Ord, Show)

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

resolveRepositoryAccess :: Set AllowedInstallation -> RepositoryUrl -> GitHubRepository -> Either GitHubError RepositoryResolution
resolveRepositoryAccess allowed requested repository
  | repositoryUrlKey requested /= (T.toLower (gitHubRepositoryOwnerLogin repository), T.toLower (gitHubRepositoryName repository)) =
      Left GitHubRepositoryIdentityMismatch
  | not (validBranchName (gitHubRepositoryDefaultBranch repository)) =
      Left GitHubInvalidDefaultBranch
  | otherwise =
      case gitHubRepositoryInstallation repository of
        Nothing ->
          case gitHubRepositoryVisibility repository of
            PublicRepository ->
              Right (resolution RepositoryReadOnly Nothing)
            PrivateRepository ->
              Left GitHubRepositoryPrivate
        Just installation
          | installationSuspended installation ->
              Left GitHubInstallationSuspended
          | installationSelection installation /= SelectedRepositories ->
              Left GitHubInstallationScopeAll
          | installationAccountId installation /= gitHubRepositoryOwnerId repository ->
              Left GitHubRepositoryIdentityMismatch
          | not (installationAllowed allowed installation) ->
              Left GitHubInstallationNotAllowed
          | otherwise ->
              Right (resolution RepositoryEditable (Just (installationId installation)))
  where
    resolution capability selectedInstallation =
      RepositoryResolution
        { resolvedRepositoryId = gitHubRepositoryId repository
        , resolvedRepositoryOwnerId = gitHubRepositoryOwnerId repository
        , resolvedRepositoryOwnerLogin = gitHubRepositoryOwnerLogin repository
        , resolvedRepositoryName = gitHubRepositoryName repository
        , resolvedRepositoryInstallationId = selectedInstallation
        , resolvedRepositoryCapability = capability
        , resolvedRepositoryDefaultBranch = gitHubRepositoryDefaultBranch repository
        }

installationAllowed :: Set AllowedInstallation -> GitHubInstallation -> Bool
installationAllowed allowed installation =
  any matches (Set.toList allowed)
  where
    matches entry =
      allowedInstallationId entry == installationId installation
        && allowedInstallationAccountId entry == installationAccountId installation
        && T.toLower (allowedInstallationAccountLogin entry) == T.toLower (installationAccountLogin installation)

validBranchName :: Text -> Bool
validBranchName branch =
  not (T.null branch)
    && T.length branch <= 255
    && branch /= "."
    && branch /= ".."
    && branch /= "HEAD"
    && not (T.isPrefixOf "/" branch)
    && not (T.isSuffixOf "/" branch)
    && not (T.isPrefixOf "." branch)
    && not (T.isSuffixOf "." branch)
    && not (T.isPrefixOf "-" branch)
    && not ("@{" `T.isInfixOf` branch)
    && not (".." `T.isInfixOf` branch)
    && not (T.any forbidden branch)
  where
    forbidden c = isSpace c || isControl c || c `elem` ("~^:?*[\\" :: String)

data TokenPurpose
  = TokenCloneRead
  | TokenPushWrite
  | TokenPullRequestWrite
  | TokenPullRequestRead
  | TokenPolicyVerify
  deriving stock (Eq, Ord, Show)

data TokenRequest = TokenRequest
  { tokenRepositoryIds :: [Integer]
  , tokenRequestPermissions :: Map Text Text
  }
  deriving stock (Eq, Show)

tokenPermissions :: TokenPurpose -> Map Text Text
tokenPermissions purpose = case purpose of
  TokenCloneRead -> Map.singleton "contents" "read"
  TokenPushWrite -> Map.singleton "contents" "write"
  TokenPullRequestWrite -> Map.singleton "pull_requests" "write"
  TokenPullRequestRead -> Map.singleton "pull_requests" "read"
  TokenPolicyVerify -> Map.singleton "administration" "read"

tokenRequestFor :: TokenPurpose -> Integer -> Either GitHubError TokenRequest
tokenRequestFor purpose repositoryId
  | repositoryId <= 0 = Left GitHubRepositoryIdentityMismatch
  | otherwise =
      Right
        TokenRequest
          { tokenRepositoryIds = [repositoryId]
          , tokenRequestPermissions = tokenPermissions purpose
          }

taskBranchName :: TaskId -> Text
taskBranchName tid = "inner-loop/" <> taskIdText tid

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
              "inner-loop: publish task " <> taskIdText tid <> " revision " <> T.pack (show revision)
          , publicationPullRequestTitle = "inner-loop: task " <> taskIdText tid
          , publicationPullRequestBody =
              T.unlines
                [ "Changes submitted through inner-loop."
                , "Task: " <> taskIdText tid
                , "Review the changes before merging."
                ]
          }
