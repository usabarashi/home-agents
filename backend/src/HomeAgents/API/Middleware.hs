{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.API.Middleware
  ( hostGuard
  , bodyLimitGuard
  , withAdmissionSlot
  , readRequestBody
  ) where

import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newMVar)
import Control.Exception (finally, mask)
import Data.Aeson (Value (..), eitherDecodeStrict', encode, object)
import qualified Data.Aeson.KeyMap as KM
import Data.Foldable (toList)
import qualified Data.ByteString as BS
import Data.IORef (atomicModifyIORef', newIORef)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import HomeAgents.API.JSON (validateJsonDocument)
import HomeAgents.API.Types (ApiConfig (..), ErrorResponse (..), maxAttachmentRequestBodyBytes, maxRequestBodyBytes, maxWorkspaceRequestBodyBytes)
import HomeAgents.Config (isLoopbackHost)
import Network.HTTP.Types (Status, hContentLength, hContentType, hHost, status400, status408, status413, status415, status503)
import Network.Wai (Application, Request (..), RequestBodyLength (KnownLength), Response, getRequestBodyChunk, requestHeaders, requestMethod, responseLBS, setRequestBodyChunks)
import System.Timeout (timeout)
import Text.Read (readMaybe)

hostGuard :: ApiConfig -> Application -> Application
hostGuard config app requestValue sendResponse
  | allowedHost config (lookup hHost (requestHeaders requestValue)) = app requestValue sendResponse
  | otherwise =
      sendResponse (jsonErrorResponse status400 "invalid_host" "invalid Host header")

jsonErrorResponse :: Status -> Text -> Text -> Response
jsonErrorResponse status code message =
  responseLBS status [(hContentType, "application/json")] (encode (ErrorResponse code message (object [])))

allowedHost :: ApiConfig -> Maybe BS.ByteString -> Bool
allowedHost config host =
  case host of
    Nothing -> False
    Just value -> case TE.decodeUtf8' value of
      Left _ -> False
      Right decoded -> T.toLower decoded `elem` configured
  where
    port = T.pack (show (apiPort config))
    loopbackHosts =
      if isLoopbackHost (apiBindHost config)
        then
          [ "127.0.0.1:" <> port
          , "localhost:" <> port
          , "[::1]:" <> port
          ]
        else []
    configured =
      loopbackHosts
        <> map (T.toLower . TE.decodeUtf8With lenientDecode) (apiAllowedHosts config)

bodyLimitGuardInner :: Application -> Application
bodyLimitGuardInner app requestValue sendResponse
  | badContentEncoding requestValue =
      sendResponse (jsonErrorResponse status415 "unsupported_content_encoding" "unsupported Content-Encoding")
  | badTransferEncoding requestValue =
      sendResponse (jsonErrorResponse status400 "invalid_request" "invalid Transfer-Encoding")
  | contentLengthExceedsLimit requestValue =
      reject
  | otherwise = do
      bodyResult <- timeout maxBodyReadMicros (readRequestBody limit requestValue)
      case bodyResult of
        Nothing -> sendResponse (jsonErrorResponse status408 "request_timeout" "request body read timed out")
        Just (Left ()) -> reject
        Just (Right bytes) -> dispatchBody bytes
  where
    limit = requestBodyLimit requestValue
    reject = sendResponse (jsonErrorResponse status413 "payload_too_large" "request body is too large")
    dispatchBody bytes
      | BS.null bytes = app requestValue sendResponse
      | otherwise =
          case validateJsonDocument bytes of
            Left message -> sendResponse (jsonErrorResponse status400 "invalid_json" message)
            Right ()
              | isOversizedAttachmentBody requestValue bytes -> reject
              | otherwise -> do
                  requestWithBody <- cacheRequestBody bytes requestValue
                  app requestWithBody sendResponse

requestBodyLimit :: Request -> Int
requestBodyLimit requestValue
  | requestMethod requestValue == "PUT" && isWorkspaceSavePath (pathInfo requestValue) = maxWorkspaceRequestBodyBytes
  | requestMethod requestValue == "POST" && isAttachmentRoute (pathInfo requestValue) = maxAttachmentRequestBodyBytes
  | otherwise = maxRequestBodyBytes

contentLengthExceedsLimit :: Request -> Bool
contentLengthExceedsLimit requestValue =
  case lookup hContentLength (requestHeaders requestValue) >>= readMaybe . T.unpack . TE.decodeUtf8With lenientDecode of
    Just lengthValue -> lengthValue > requestBodyLimit requestValue
    Nothing -> False

isOversizedAttachmentBody :: Request -> BS.ByteString -> Bool
isOversizedAttachmentBody requestValue bytes =
  isAttachmentRoute (pathInfo requestValue)
    && BS.length bytes > maxRequestBodyBytes
    && not (attachmentBodyWithinLimit bytes)

cacheRequestBody :: BS.ByteString -> Request -> IO Request
cacheRequestBody bytes requestValue = do
  bodyRef <- newIORef (Just bytes)
  let nextChunk =
        atomicModifyIORef' bodyRef $ \value ->
          case value of
            Nothing -> (Nothing, BS.empty)
            Just chunk -> (Nothing, chunk)
  pure
    ( (setRequestBodyChunks nextChunk requestValue)
        { requestBodyLength = KnownLength (fromIntegral (BS.length bytes))
        }
    )

maxBodyReadMicros :: Int
maxBodyReadMicros = 30000000

maxConcurrentLargeBodies :: Int
maxConcurrentLargeBodies = 4

withAdmissionSlot :: MVar Int -> Int -> IO a -> IO a -> IO a
withAdmissionSlot slots limit onRejected action =
  mask $ \restore -> do
    acquired <- modifyMVar slots $ \count ->
      if count >= limit
        then pure (count, False)
        else pure (count + 1, True)
    if acquired
      then restore action `finally` modifyMVar_ slots (\count -> pure (max 0 (count - 1)))
      else restore onRejected

bodyLimitGuard :: MVar Int -> Application -> Application
bodyLimitGuard slots app requestValue sendResponse
  | needsLargeBodyAdmission requestValue =
      withAdmissionSlot
        slots
        maxConcurrentLargeBodies
        ( sendResponse
            (responseLBS status503 [(hContentType, "application/json")] (encode (ErrorResponse "overloaded" "server is busy" (object []))))
        )
        (bodyLimitGuardInner app requestValue sendResponse)
  | otherwise = bodyLimitGuardInner app requestValue sendResponse

needsLargeBodyAdmission :: Request -> Bool
needsLargeBodyAdmission requestValue =
  (requestMethod requestValue == "POST" && isAttachmentRoute (pathInfo requestValue))
    || lookup "Transfer-Encoding" (requestHeaders requestValue) /= Nothing
    || maybe False (> maxRequestBodyBytes) (lookup hContentLength (requestHeaders requestValue) >>= readMaybe . T.unpack . TE.decodeUtf8With lenientDecode)

badContentEncoding :: Request -> Bool
badContentEncoding requestValue =
  case lookup "Content-Encoding" (requestHeaders requestValue) of
    Nothing -> False
    Just value ->
      let normalized = T.toLower (T.strip (TE.decodeUtf8With lenientDecode value))
       in normalized /= "" && normalized /= "identity"

badTransferEncoding :: Request -> Bool
badTransferEncoding requestValue =
  let transfer = lookup "Transfer-Encoding" (requestHeaders requestValue)
      hasLength = lookup hContentLength (requestHeaders requestValue) /= Nothing
      invalidTransfer = case transfer of
        Nothing -> False
        Just value ->
          let normalized = T.toLower (T.strip (TE.decodeUtf8With lenientDecode value))
           in normalized /= "" && normalized /= "chunked" && normalized /= "identity"
   in (transfer /= Nothing && hasLength) || invalidTransfer

isWorkspaceSavePath :: [Text] -> Bool
isWorkspaceSavePath segments =
  case segments of
    ["v1", "tasks", _, "file"] -> True
    _ -> False

isAttachmentRoute :: [Text] -> Bool
isAttachmentRoute segments =
  case segments of
    ["v1", "tasks"] -> True
    ["v1", "tasks", _, "messages"] -> True
    _ -> False

attachmentBodyWithinLimit :: BS.ByteString -> Bool
attachmentBodyWithinLimit bytes =
  case eitherDecodeStrict' bytes of
    Right (Object objectValue) ->
      case KM.lookup "attachments" objectValue of
        Just (Array values) | not (null (toList values)) ->
          case traverse attachmentDataLength (toList values) of
            Just lengths -> BS.length bytes - sum lengths <= maxRequestBodyBytes
            Nothing -> False
        _ -> False
    _ -> False
  where
    attachmentDataLength value =
      case value of
        Object attachment -> case KM.lookup "data" attachment of
          Just (String text) -> Just (T.length text)
          _ -> Nothing
        _ -> Nothing

readRequestBody :: Int -> Request -> IO (Either () BS.ByteString)
readRequestBody limit requestValue = go 0 []
  where
    go total chunks = do
      chunk <- getRequestBodyChunk requestValue
      if BS.null chunk
        then pure (Right (BS.concat (reverse chunks)))
        else
          let total' = total + BS.length chunk
           in if total' > limit
                then pure (Left ())
                else go total' (chunk : chunks)

