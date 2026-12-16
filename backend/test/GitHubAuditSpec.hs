{-# LANGUAGE OverloadedStrings #-}

module GitHubAuditSpec (spec) where

import Data.Bits ((.&.))
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import HomeAgents.GitHub.Audit
import HomeAgents.GitHub.Sha256
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (createSymbolicLink, fileMode, getFileStatus, setFileMode)
import Test.Hspec

spec :: Spec
spec = describe "GitHub broker audit" $ do
  it "computes standard SHA-256 digests" $ do
    sha256Hex "" `shouldBe` "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
    sha256Hex "abc" `shouldBe` "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
    sha256Hex "hello world" `shouldBe` "b94d27b9934d3e08a52e52d7da7dabfac484efe37a5380ee9088f7ace2efcde9"
  it "appends and reads audit events without secrets" $ withSystemTempDirectory "home-agents-audit" $ \directory -> do
    let path = directory </> "audit.jsonl"
        event = BrokerAuditEvent "evt-1" t0 "publication.request" "requested" (Just "task-1") (Just "publication-task-1-1") (Just 9001) (Just 70) (Just "requester") Nothing (Just "aa") (Just "ok")
    appendBrokerAudit path event `shouldReturn` Right ()
    appendBrokerAudit path event {auditEventId = "evt-2"} `shouldReturn` Right ()
    readBrokerAudit path `shouldReturn` Right [event, event {auditEventId = "evt-2"}]
    mode <- fileMode <$> getFileStatus path
    (mode .&. 0o777) `shouldBe` 0o600
  it "rejects a symlink audit path" $ withSystemTempDirectory "home-agents-audit" $ \directory -> do
    let real = directory </> "real.jsonl"
        link = directory </> "audit.jsonl"
    writeFile real ""
    createSymbolicLink real link
    let event = BrokerAuditEvent "evt-1" t0 "op" "result" Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing
    appendBrokerAudit link event `shouldReturn` Left "audit_path_unsafe"
  it "rejects an unsafe directory" $ withSystemTempDirectory "home-agents-audit" $ \directory -> do
    let path = directory </> "audit.jsonl"
        event = BrokerAuditEvent "evt-1" t0 "op" "result" Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing
    setFileMode directory 0o777
    appendBrokerAudit path event `shouldReturn` Left "audit_directory_unsafe"

t0 :: UTCTime
t0 = UTCTime (fromGregorian 2026 12 15) 0
