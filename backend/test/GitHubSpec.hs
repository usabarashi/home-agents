{-# LANGUAGE OverloadedStrings #-}

module GitHubSpec (spec) where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import InnerLoop.GitHub
import InnerLoop.Types (mkTaskId)
import Test.Hspec

spec :: Spec
spec = describe "GitHub App repository policy" $ do
  describe "canonical repository URL" $ do
    it "accepts a canonical GitHub URL" $ do
      parseRepositoryUrl "https://github.com/usabarashi/inner-loop"
        `shouldBe` Right (RepositoryUrl "usabarashi" "inner-loop")

    it "rejects non-canonical and unsafe URLs" $ do
      mapM_
        (\url -> parseRepositoryUrl url `shouldSatisfy` isLeftError)
        [ "http://github.com/usabarashi/inner-loop"
        , "https://github.com/usabarashi/inner-loop/"
        , "https://github.com/usabarashi/inner-loop?tab=readme"
        , "https://github.com/usabarashi/inner-loop#readme"
        , "https://user@github.com/usabarashi/inner-loop"
        , "https://github.com:443/usabarashi/inner-loop"
        , "https://github.com/usabarashi/inner-loop.git"
        , "https://github.com/usabarashi/inner-loop/extra"
        , "https://github.com/usabarashi/.."
        , "https://github.com/-owner/repo"
        , "https://github.com/owner/repo name"
        , "https://github.com/owner/repo\n"
        ]

    it "renders the canonical URL and case-insensitive key" $ do
      repository <- either (error . show) pure (parseRepositoryUrl "https://github.com/UsaBarashi/Inner-Loop")
      repositoryUrlText repository `shouldBe` "https://github.com/UsaBarashi/Inner-Loop"
      repositoryUrlKey repository `shouldBe` ("usabarashi", "inner-loop")

  describe "repository access resolution" $ do
    let allowed =
          Set.singleton
            AllowedInstallation
              { allowedInstallationId = 70
              , allowedInstallationAccountId = 100
              , allowedInstallationAccountLogin = "ExampleOrg"
              }
        requested = RepositoryUrl "ExampleOrg" "Project"
        installation selection suspended =
          Just
            GitHubInstallation
              { installationId = 70
              , installationAccountId = 100
              , installationAccountLogin = "exampleorg"
              , installationSelection = selection
              , installationSuspended = suspended
              }
        publicRepository =
          GitHubRepository
            { gitHubRepositoryId = 9001
            , gitHubRepositoryOwnerId = 100
            , gitHubRepositoryOwnerLogin = "ExampleOrg"
            , gitHubRepositoryName = "Project"
            , gitHubRepositoryVisibility = PublicRepository
            , gitHubRepositoryDefaultBranch = "main"
            , gitHubRepositoryInstallation = Nothing
            }
        privateRepository = publicRepository {gitHubRepositoryVisibility = PrivateRepository}

    it "makes selected installed public and private repositories editable" $ do
      mapM_
        (\repo ->
          case resolveRepositoryAccess allowed requested (repo {gitHubRepositoryInstallation = installation SelectedRepositories False}) of
            Left err -> expectationFailure (show err)
            Right resolution -> do
              resolvedRepositoryCapability resolution `shouldBe` RepositoryEditable
              resolvedRepositoryInstallationId resolution `shouldBe` Just 70
              resolvedRepositoryId resolution `shouldBe` 9001
              resolvedRepositoryDefaultBranch resolution `shouldBe` "main"
        )
        [publicRepository, privateRepository]

    it "makes unselected public repositories read-only and rejects unselected private repositories" $ do
      case resolveRepositoryAccess allowed requested publicRepository of
        Left err -> expectationFailure (show err)
        Right resolution -> do
          resolvedRepositoryCapability resolution `shouldBe` RepositoryReadOnly
          resolvedRepositoryInstallationId resolution `shouldBe` Nothing
      resolveRepositoryAccess allowed requested privateRepository
        `shouldBe` Left GitHubRepositoryPrivate

    it "fails closed for denied or unsafe installations even on public repositories" $ do
      let withInstallation value repository = repository {gitHubRepositoryInstallation = value}
      resolveRepositoryAccess allowed requested (withInstallation (installation AllRepositories False) publicRepository)
        `shouldBe` Left GitHubInstallationScopeAll
      resolveRepositoryAccess allowed requested (withInstallation (installation SelectedRepositories True) publicRepository)
        `shouldBe` Left GitHubInstallationSuspended
      resolveRepositoryAccess Set.empty requested (withInstallation (installation SelectedRepositories False) publicRepository)
        `shouldBe` Left GitHubInstallationNotAllowed
      let wrongAccount = fmap (\value -> value {installationAccountId = 101}) (installation SelectedRepositories False)
      resolveRepositoryAccess allowed requested (withInstallation wrongAccount publicRepository)
        `shouldBe` Left GitHubRepositoryIdentityMismatch

    it "rejects repository identity and default branch mismatches" $ do
      let wrongOwner = publicRepository {gitHubRepositoryOwnerLogin = "OtherOrg"}
      resolveRepositoryAccess allowed requested wrongOwner `shouldBe` Left GitHubRepositoryIdentityMismatch
      let invalidBranch = publicRepository {gitHubRepositoryDefaultBranch = "bad branch"}
      resolveRepositoryAccess allowed requested invalidBranch `shouldBe` Left GitHubInvalidDefaultBranch

  describe "GitHub App token requests" $ do
    it "scopes every operation to one repository and minimal permissions" $ do
      let cases =
            [ (TokenCloneRead, Map.singleton "contents" "read")
            , (TokenPushWrite, Map.singleton "contents" "write")
            , (TokenPullRequestWrite, Map.singleton "pull_requests" "write")
            , (TokenPullRequestRead, Map.singleton "pull_requests" "read")
            , (TokenPolicyVerify, Map.singleton "administration" "read")
            ]
      mapM_
        (\(purpose, expected) ->
          tokenRequestFor purpose 9001
            `shouldBe` Right TokenRequest {tokenRepositoryIds = [9001], tokenRequestPermissions = expected}
        )
        cases

    it "never puts policy verification permission in clone, push, or PR tokens" $ do
      mapM_
        (\purpose -> Map.lookup "administration" (tokenPermissions purpose) `shouldBe` Nothing)
        [TokenCloneRead, TokenPushWrite, TokenPullRequestWrite, TokenPullRequestRead]
      Map.lookup "contents" (tokenPermissions TokenPolicyVerify) `shouldBe` Nothing

    it "rejects non-positive repository identities" $ do
      tokenRequestFor TokenCloneRead 0 `shouldBe` Left GitHubRepositoryIdentityMismatch
      tokenRequestFor TokenPushWrite (-1) `shouldBe` Left GitHubRepositoryIdentityMismatch

  describe "publication templates" $ do
    it "uses the fixed commit and pull-request templates" $ do
      tid <- either (error . show) pure (mkTaskId "task-123")
      let template = either (error . show) id (publicationTemplate tid 2)
      taskBranchName tid `shouldBe` "inner-loop/task-123"
      publicationCommitMessage template `shouldBe` "inner-loop: publish task task-123 revision 2"
      publicationPullRequestTitle template `shouldBe` "inner-loop: task task-123"
      publicationPullRequestBody template
        `shouldBe` T.unlines
          [ "Changes submitted through inner-loop."
          , "Task: task-123"
          , "Review the changes before merging."
          ]

    it "rejects a non-positive revision" $ do
      tid <- either (error . show) pure (mkTaskId "task-123")
      publicationTemplate tid 0 `shouldBe` Left GitHubInvalidRevision

isLeftError :: Either GitHubError a -> Bool
isLeftError value = case value of
  Left _ -> True
  Right _ -> False
