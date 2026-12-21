{-# LANGUAGE OverloadedStrings #-}

module GitHubSnapshotSpec (spec) where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Bits ((.&.))
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import HomeAgents.GitHub.Sha256 (sha256Hex)
import HomeAgents.GitHub.Snapshot
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (createLink, createNamedPipe, createSymbolicLink, fileMode, getFileStatus)
import Test.Hspec

spec :: Spec
spec = describe "GitHub publication snapshot" $ do
  it "collects tracked files, explicit new files, and deletions" $ withSystemTempDirectory "home-agents-snapshot" $ \root -> do
    createDirectoryIfMissing True (root </> ".github" </> "workflows")
    createDirectoryIfMissing True (root </> "src")
    writeFile (root </> "keep.txt") "keep"
    writeFile (root </> ".github" </> "workflows" </> "ci.yml") "ci"
    writeFile (root </> "src" </> "Main.hs") "main"
    writeFile (root </> "new.txt") "new"
    writeFile (root </> "untracked.txt") "ignored"
    let base =
          Map.fromList
            [ ("keep.txt", baseFile False "keep")
            , (".github/workflows/ci.yml", baseFile False "ci")
            , ("src/Main.hs", baseFile False "old")
            , ("deleted.txt", baseFile False "gone")
            ]
    result <- collectSnapshot root base (Set.singleton "new.txt")
    case result of
      Left err -> expectationFailure (T.unpack (snapshotErrorText err))
      Right snapshot -> do
        map snapshotPath (snapshotFiles snapshot) `shouldMatchList` ["keep.txt", ".github/workflows/ci.yml", "src/Main.hs", "new.txt"]
        snapshotDeletions snapshot `shouldBe` ["deleted.txt"]
        snapshotChanges snapshot `shouldMatchList`
          [ SnapshotModified "src/Main.hs"
          , SnapshotAdded "new.txt"
          , SnapshotDeleted "deleted.txt"
          ]
        snapshotDigestValue snapshot `shouldSatisfy` (not . T.null)
        snapshotDigestValue snapshot `shouldBe` snapshotDigestValue snapshot

  it "collects workflow changes for gateway policy enforcement and validates inclusion paths" $ withSystemTempDirectory "home-agents-snapshot" $ \root -> do
    createDirectoryIfMissing True (root </> ".github" </> "workflows")
    writeFile (root </> ".github" </> "workflows" </> "ci.yml") "changed"
    let base = Map.singleton ".github/workflows/ci.yml" (baseFile False "ci")
    collected <- collectSnapshot root base Set.empty
    case collected of
      Left err -> expectationFailure (T.unpack (snapshotErrorText err))
      Right snapshot -> snapshotChanges snapshot `shouldBe` [SnapshotModified ".github/workflows/ci.yml"]
    writeFile (root </> ".github" </> "workflows" </> "new.yml") "new"
    added <- collectSnapshot root base (Set.singleton ".github/workflows/new.yml")
    case added of
      Left err -> expectationFailure (T.unpack (snapshotErrorText err))
      Right snapshot -> map snapshotPath (snapshotFiles snapshot) `shouldMatchList` [".github/workflows/ci.yml", ".github/workflows/new.yml"]
    writeFile (root </> "new.yml") "new"
    collectSnapshot root base (Set.singleton ".github/workflows/missing.yml")
      `shouldReturn` Left (SnapshotMissingIncludedFile ".github/workflows/missing.yml")

  it "rejects symlinks, hardlinks, special files, and nested repositories" $ do
    withSystemTempDirectory "home-agents-snapshot-symlink" $ \root -> do
      writeFile (root </> "file.txt") "file"
      createSymbolicLink (root </> "file.txt") (root </> "link.txt")
      collectSnapshot root Map.empty Set.empty `shouldReturn` Left (SnapshotUnsupportedEntry "link.txt")
    withSystemTempDirectory "home-agents-snapshot-hardlink" $ \root -> do
      writeFile (root </> "file.txt") "file"
      createLink (root </> "file.txt") (root </> "hard.txt")
      collectSnapshot root Map.empty Set.empty `shouldReturn` Left (SnapshotUnsupportedEntry "file.txt")
    withSystemTempDirectory "home-agents-snapshot-pipe" $ \root -> do
      createNamedPipe (root </> "pipe") 0o600
      collectSnapshot root Map.empty Set.empty `shouldReturn` Left (SnapshotUnsupportedEntry "pipe")
    withSystemTempDirectory "home-agents-snapshot-nested" $ \root -> do
      createDirectoryIfMissing True (root </> "nested" </> ".git")
      collectSnapshot root Map.empty Set.empty `shouldReturn` Left (SnapshotUnsupportedEntry "nested/.git")

  it "rejects paths deeper than the component limit" $ withSystemTempDirectory "home-agents-snapshot-depth" $ \root -> do
    let components = replicate (maxSnapshotPathComponents + 1) ("d" :: Text)
        deepPath = foldl (</>) root (map T.unpack components)
    createDirectoryIfMissing True deepPath
    collectSnapshot root Map.empty Set.empty
      `shouldReturn` Left (SnapshotUnsafePath (T.intercalate "/" components))

  it "counts empty directories toward the traversal limit" $ withSystemTempDirectory "home-agents-snapshot-dirs" $ \root -> do
    mapM_ (\index -> createDirectoryIfMissing True (root </> ("dir-" <> show index))) [1 .. maxSnapshotFiles + 1]
    collectSnapshot root Map.empty Set.empty `shouldReturn` Left SnapshotTooManyFiles

  it "materializes an immutable digest-addressed snapshot" $ withSystemTempDirectory "home-agents-snapshot" $ \root -> do
    createDirectoryIfMissing True (root </> "workspace" </> "src")
    writeFile (root </> "workspace" </> "src" </> "Main.hs") "main"
    let base = Map.singleton "src/Main.hs" (baseFile False "old")
    snapshot <- collectSnapshot (root </> "workspace") base Set.empty >>= either (fail . T.unpack . snapshotErrorText) pure
    first <- materializeSnapshot (root </> "store") snapshot >>= either (fail . T.unpack . snapshotErrorText) pure
    first `shouldBe` (root </> "store" </> T.unpack (snapshotDigestValue snapshot))
    readFile (first </> "files" </> "src" </> "Main.hs") `shouldReturn` "main"
    doesFileExist (first </> "manifest.json") `shouldReturn` True
    mode <- fileMode <$> getFileStatus (first </> "files" </> "src" </> "Main.hs")
    (mode .&. 0o777) `shouldBe` 0o400
    manifestMode <- fileMode <$> getFileStatus (first </> "manifest.json")
    (manifestMode .&. 0o777) `shouldBe` 0o400
    second <- materializeSnapshot (root </> "store") snapshot >>= either (fail . T.unpack . snapshotErrorText) pure
    second `shouldBe` first

  it "rejects symlinked stored snapshot files" $ withSystemTempDirectory "home-agents-snapshot-symlink-load" $ \root -> do
    createDirectoryIfMissing True (root </> "workspace")
    writeFile (root </> "workspace" </> "a.txt") "data"
    snapshot <- collectSnapshot (root </> "workspace") Map.empty (Set.singleton "a.txt") >>= either (fail . T.unpack . snapshotErrorText) pure
    target <- materializeSnapshot (root </> "store") snapshot >>= either (fail . T.unpack . snapshotErrorText) pure
    let storedFile = target </> "files" </> "a.txt"
        outside = root </> "outside"
    writeFile outside "outside"
    removeFile storedFile
    createSymbolicLink outside storedFile
    loadMaterializedSnapshot (root </> "store") (snapshotDigestValue snapshot) >>= (`shouldSatisfy` isLeft)

  it "rejects a symlinked snapshot target directory" $ withSystemTempDirectory "home-agents-snapshot-symlink-target" $ \root -> do
    createDirectoryIfMissing True (root </> "workspace")
    writeFile (root </> "workspace" </> "a.txt") "data"
    snapshot <- collectSnapshot (root </> "workspace") Map.empty (Set.singleton "a.txt") >>= either (fail . T.unpack . snapshotErrorText) pure
    let store = root </> "store"
        target = store </> T.unpack (snapshotDigestValue snapshot)
    createDirectoryIfMissing True store
    createSymbolicLink (root </> "workspace") target
    materializeSnapshot store snapshot >>= (`shouldSatisfy` isLeft)
    loadMaterializedSnapshot store (snapshotDigestValue snapshot) >>= (`shouldSatisfy` isLeft)

  it "encodes snapshot digests injectively and rejects control characters in paths" $ do
    let first = snapshotManifestDigest [("A\t100644\tB", False, "C")] []
        second = snapshotManifestDigest [("A", False, "B\t100644\tC")] []
        withNewline = snapshotManifestDigest [("A\nB", False, "C")] []
        withDeletion = snapshotManifestDigest [("A", False, "C")] ["B"]
    first `shouldNotBe` second
    withNewline `shouldNotBe` withDeletion
    withSystemTempDirectory "home-agents-snapshot-control" $ \root -> do
      writeFile (root </> "bad\tname") "tab"
      collectSnapshot root Map.empty Set.empty `shouldReturn` Left (SnapshotUnsafePath "bad\tname")
      removeFile (root </> "bad\tname")
      writeFile (root </> "bad\nname") "newline"
      collectSnapshot root Map.empty Set.empty `shouldReturn` Left (SnapshotUnsafePath "bad\nname")

  it "collects a trusted base file map without reading .git" $ withSystemTempDirectory "home-agents-snapshot" $ \root -> do
    createDirectoryIfMissing True (root </> ".git")
    writeFile (root </> ".git" </> "config") "secret"
    createDirectoryIfMissing True (root </> "src")
    writeFile (root </> "src" </> "Main.hs") "main"
    result <- collectBaseFiles root
    case result of
      Left err -> expectationFailure (T.unpack (snapshotErrorText err))
      Right files -> do
        Map.keys files `shouldBe` ["src/Main.hs"]
        baseExecutable (files Map.! "src/Main.hs") `shouldBe` False
        baseDigest (files Map.! "src/Main.hs") `shouldBe` T.pack (sha256Hex "main")

  it "rejects forbidden tracked files even when they are not newly included" $ withSystemTempDirectory "home-agents-snapshot-tracked-secret" $ \root -> do
    writeFile (root </> ".env") "SECRET=1"
    let base = Map.singleton ".env" (baseFile False "OLD=1")
    collectSnapshot root base Set.empty `shouldReturn` Left (SnapshotForbiddenFile ".env")

  it "rejects secret-looking explicit new files" $ withSystemTempDirectory "home-agents-snapshot" $ \root -> do
    writeFile (root </> ".env") "SECRET=1"
    collectSnapshot root Map.empty (Set.singleton ".env") `shouldReturn` Left (SnapshotForbiddenFile ".env")

  it "allows publishing deletion of a forbidden tracked file" $ withSystemTempDirectory "home-agents-snapshot" $ \root -> do
    let base = Map.singleton ".env" (baseFile False "OLD=1")
    result <- collectSnapshot root base Set.empty
    case result of
      Left err -> expectationFailure (T.unpack (snapshotErrorText err))
      Right snapshot -> do
        snapshotDeletions snapshot `shouldBe` [".env"]
        map snapshotPath (snapshotFiles snapshot) `shouldBe` []

baseFile :: Bool -> Text -> BaseFile
baseFile executable content = BaseFile executable (T.pack (sha256Hex (TE.encodeUtf8 content)))

isLeft :: Either a b -> Bool
isLeft value = case value of
  Left _ -> True
  Right _ -> False

expectLeft :: (Show a, Show b) => IO (Either a b) -> Expectation
expectLeft action = action >>= \value -> value `shouldSatisfy` isLeft
