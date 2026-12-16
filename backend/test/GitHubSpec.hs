{-# LANGUAGE OverloadedStrings #-}

module GitHubSpec (spec) where

import HomeAgents.GitHub
import HomeAgents.Types (mkTaskId)
import Test.Hspec

spec :: Spec
spec = describe "GitHub repository URL and publication template" $ do
  describe "canonical repository URL" $ do
    it "accepts a canonical GitHub URL" $ do
      parseRepositoryUrl "https://github.com/example/repo"
        `shouldBe` Right (RepositoryUrl "example" "repo")

    it "rejects non-canonical and unsafe URLs" $ do
      mapM_
        (\url -> parseRepositoryUrl url `shouldSatisfy` isLeftError)
        [ "http://github.com/example/repo"
        , "https://github.com/example/repo/"
        , "https://github.com/example/repo?tab=readme"
        , "https://github.com/example/repo#readme"
        , "https://user@github.com/example/repo"
        , "https://github.com:443/example/repo"
        , "https://github.com/example/repo.git"
        , "https://github.com/example/repo/extra"
        , "https://github.com/example/.."
        , "https://github.com/-owner/repo"
        , "https://github.com/owner/repo name"
        , "https://github.com/owner/repo\n"
        ]

    it "renders the canonical URL and case-insensitive key" $ do
      repository <- either (error . show) pure (parseRepositoryUrl "https://github.com/Example/Repo-Name")
      repositoryUrlText repository `shouldBe` "https://github.com/Example/Repo-Name"
      repositoryUrlKey repository `shouldBe` ("example", "repo-name")

  describe "publication template" $ do
    it "builds deterministic commit and pull request text" $ do
      tid <- either (error . show) pure (mkTaskId "task-123")
      let template = either (error . show) id (publicationTemplate tid 2)
      publicationCommitMessage template `shouldBe` "home-agents: publish task task-123 revision 2"
      publicationPullRequestTitle template `shouldBe` "home-agents: task task-123"
      taskBranchName tid `shouldBe` "home-agents/task-123"

    it "rejects non-positive revisions" $ do
      tid <- either (error . show) pure (mkTaskId "task-123")
      publicationTemplate tid 0 `shouldBe` Left GitHubInvalidRevision

isLeftError :: Either GitHubError a -> Bool
isLeftError value = case value of
  Left _ -> True
  Right _ -> False
