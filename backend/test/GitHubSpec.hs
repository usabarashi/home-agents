{-# LANGUAGE OverloadedStrings #-}

module GitHubSpec (spec) where

import InnerLoop.GitHub
import InnerLoop.Types (mkTaskId)
import Test.Hspec

spec :: Spec
spec = describe "GitHub repository URL and publication template" $ do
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

  describe "publication template" $ do
    it "builds deterministic commit and pull request text" $ do
      tid <- either (error . show) pure (mkTaskId "task-123")
      let template = either (error . show) id (publicationTemplate tid 2)
      publicationCommitMessage template `shouldBe` "inner-loop: publish task task-123 revision 2"
      publicationPullRequestTitle template `shouldBe` "inner-loop: task task-123"
      taskBranchName tid `shouldBe` "inner-loop/task-123"

    it "rejects non-positive revisions" $ do
      tid <- either (error . show) pure (mkTaskId "task-123")
      publicationTemplate tid 0 `shouldBe` Left GitHubInvalidRevision

isLeftError :: Either GitHubError a -> Bool
isLeftError value = case value of
  Left _ -> True
  Right _ -> False
