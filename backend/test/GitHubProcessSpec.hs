{-# LANGUAGE OverloadedStrings #-}

module GitHubProcessSpec (spec) where

import Control.Exception (SomeException, try)
import Data.Aeson (Value, eitherDecodeStrict')
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BL
import Data.Char (ord)
import qualified Data.Text as T
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import InnerLoop.GitHub.Client (GitHubHttpMethod (..), GitHubHttpRequest (..), GitHubHttpResponse)
import InnerLoop.GitHub.Process
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (callProcess, proc, readProcessWithExitCode)
import Test.Hspec

spec :: Spec
spec = describe "GitHub process transport" $ do
  it "encodes base64url without padding" $ do
    base64UrlEncode BS.empty `shouldBe` ""
    base64UrlEncode "f" `shouldBe` "Zg"
    base64UrlEncode "fo" `shouldBe` "Zm8"
    base64UrlEncode "foo" `shouldBe` "Zm9v"
    base64UrlEncode "hello" `shouldBe` "aGVsbG8"

  it "signs a verifiable RS256 App JWT with a bounded lifetime" $ withSystemTempDirectory "inner-loop-jwt" $ \directory -> do
    let privateKey = directory </> "app.pem"
        publicKey = directory </> "app.pub"
    callProcess "openssl" ["genpkey", "-algorithm", "RSA", "-pkeyopt", "rsa_keygen_bits:2048", "-out", privateKey]
    callProcess "openssl" ["pkey", "-in", privateKey, "-pubout", "-out", publicKey]
    let now = UTCTime (fromGregorian 2026 12 15) 0
    signed <- signAppJwt "openssl" privateKey 42 now
    token <- case signed of
      Left err -> expectationFailure (T.unpack err) >> fail "unreachable"
      Right value -> pure value
    let parts = T.splitOn "." token
    length parts `shouldBe` 3
    case parts of
      [headerPart, payloadPart, signaturePart] -> do
        header <- decodeJsonPart headerPart
        payload <- decodeJsonPart payloadPart
        headerObject <- asObject header
        payloadObject <- asObject payload
        KM.lookup "alg" headerObject `shouldBe` Just (Aeson.String "RS256")
        KM.lookup "typ" headerObject `shouldBe` Just (Aeson.String "JWT")
        KM.lookup "iss" payloadObject `shouldBe` Just (Aeson.Number 42)
        issuedAt <- numberField payloadObject "iat"
        expiresAt <- numberField payloadObject "exp"
        expiresAt - issuedAt `shouldBe` 600
        let signingInput = BS8.pack (T.unpack (headerPart <> "." <> payloadPart))
            signature = base64UrlDecode signaturePart
        BS.writeFile (directory </> "signing-input") signingInput
        BS.writeFile (directory </> "signature") signature
        (exitCode, output, errorOutput) <-
          readProcessWithExitCode
            "openssl"
            [ "dgst"
            , "-sha256"
            , "-verify"
            , publicKey
            , "-signature"
            , directory </> "signature"
            , directory </> "signing-input"
            ]
            ""
        (exitCode, output ++ errorOutput) `shouldSatisfy` (\(code, text) -> code == ExitSuccess && "Verified OK" `isInfix` text)
      _ -> expectationFailure "JWT must have three segments"

  it "fails closed when openssl cannot sign" $ do
    result <- signAppJwt "openssl" "/nonexistent/private-key.pem" 42 (UTCTime (fromGregorian 2026 12 15) 0)
    result `shouldBe` Left "github_jwt_failed"

  it "rejects unsafe API base URLs and headers before spawning curl" $ do
    let request = GitHubHttpRequest GitHubGet "/repos/example/repo" Nothing Nothing
    curlTransport "/nonexistent/curl" "http://api.github.com" request `shouldReturn` Left "invalid_api_base"
    curlTransport "/nonexistent/curl" "https://user@api.github.com" request `shouldReturn` Left "invalid_api_base"
    let badAuth = request {httpAuthorization = Just "Bearer bad\nheader"}
    curlTransport "/nonexistent/curl" "https://api.github.com" badAuth `shouldReturn` Left "invalid_authorization"
    let badPath = request {httpPath = "repos/example/repo"}
    curlTransport "/nonexistent/curl" "https://api.github.com" badPath `shouldReturn` Left "invalid_request"

  it "fails closed when the curl executable is unavailable" $ do
    let request = GitHubHttpRequest GitHubGet "/repos/example/repo" Nothing Nothing
    result <- try (curlTransport "/nonexistent/curl" "https://api.github.com" request) :: IO (Either SomeException (Either T.Text GitHubHttpResponse))
    case result of
      Left _ -> pure ()
      Right (Left _) -> pure ()
      Right (Right _) -> expectationFailure "unexpected success without curl"

decodeJsonPart :: T.Text -> IO Value
decodeJsonPart part =
  case eitherDecodeStrict' (base64UrlDecode part) of
    Left err -> expectationFailure ("invalid JSON part: " ++ err) >> fail "unreachable"
    Right value -> pure value

asObject :: Value -> IO (KM.KeyMap Value)
asObject (Aeson.Object value) = pure value
asObject _ = expectationFailure "expected JSON object" >> fail "unreachable"

numberField :: KM.KeyMap Value -> T.Text -> IO Integer
numberField objectValue key = case KM.lookup (Key.fromText key) objectValue of
  Just (Aeson.Number value) -> pure (round value)
  _ -> expectationFailure ("missing numeric field " ++ T.unpack key) >> fail "unreachable"

base64UrlDecode :: T.Text -> BS.ByteString
base64UrlDecode text = BS.pack (go (map decodeChar (T.unpack text)))
  where
    alphabet = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_"
    decodeChar c = maybe (error "invalid base64url") id (lookup c (zip alphabet [0 ..]))
    go [] = []
    go [a] = [fromIntegral (a `div` 4)]
    go [a, b] = [fromIntegral ((a * 4) + (b `div` 16))]
    go (a : b : c : d : rest) =
      [ fromIntegral ((a * 4) + (b `div` 16))
      , fromIntegral (((b `mod` 16) * 16) + (c `div` 4))
      , fromIntegral (((c `mod` 4) * 64) + d)
      ]
        ++ go rest
    go [a, b, c] =
      [ fromIntegral ((a * 4) + (b `div` 16))
      , fromIntegral (((b `mod` 16) * 16) + (c `div` 4))
      ]
    go _ = []

isInfix :: String -> String -> Bool
isInfix needle haystack = any (isPrefix needle) (tails haystack)
  where
    isPrefix [] _ = True
    isPrefix _ [] = False
    isPrefix (x : xs) (y : ys) = x == y && isPrefix xs ys
    tails [] = [[]]
    tails value@(_ : rest) = value : tails rest
