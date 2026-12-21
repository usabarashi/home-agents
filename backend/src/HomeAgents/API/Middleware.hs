{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.API.Middleware
  ( hostGuard
  , bodyLimitGuard
  , readRequestBody
  ) where

import Data.Aeson (encode, object)
import qualified Data.ByteString as BS
import Data.IORef (atomicModifyIORef', newIORef)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import HomeAgents.API.Types (ApiConfig (..), ErrorResponse (..), maxRequestBodyBytes, maxWorkspaceRequestBodyBytes)
import HomeAgents.Config (isLoopbackHost)
import Network.HTTP.Types (hContentLength, hContentType, hHost, status400, status413)
import Network.Wai (Application, Request (..), RequestBodyLength (KnownLength), getRequestBodyChunk, requestHeaders, requestMethod, responseLBS, setRequestBodyChunks)
import Text.Read (readMaybe)

hostGuard :: ApiConfig -> Application -> Application
hostGuard config app requestValue sendResponse
  | allowedHost config (lookup hHost (requestHeaders requestValue)) = app requestValue sendResponse
  | otherwise =
      sendResponse $
        responseLBS
          status400
          [(hContentType, "application/json")]
          (encode (ErrorResponse "invalid_host" "invalid Host header" (object [])))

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

bodyLimitGuard :: Application -> Application
bodyLimitGuard app requestValue sendResponse =
  case lookup hContentLength (requestHeaders requestValue) >>= readMaybe . T.unpack . TE.decodeUtf8With lenientDecode of
    Just lengthValue
      | lengthValue > limit -> reject
    _ -> do
      body <- readRequestBody limit requestValue
      case body of
        Left () -> reject
        Right bytes -> do
          bodyRef <- newIORef (Just bytes)
          let nextChunk =
                atomicModifyIORef' bodyRef $ \value ->
                  case value of
                    Nothing -> (Nothing, BS.empty)
                    Just chunk -> (Nothing, chunk)
              requestWithBody =
                (setRequestBodyChunks nextChunk requestValue)
                  { requestBodyLength = KnownLength (fromIntegral (BS.length bytes))
                  }
          app requestWithBody sendResponse
  where
    limit =
      if requestMethod requestValue == "PUT" && isWorkspaceSavePath (pathInfo requestValue)
        then maxWorkspaceRequestBodyBytes
        else maxRequestBodyBytes
    reject =
      sendResponse $
        responseLBS
          status413
          [(hContentType, "application/json")]
          (encode (ErrorResponse "payload_too_large" "request body is too large" (object [])))

isWorkspaceSavePath :: [Text] -> Bool
isWorkspaceSavePath segments =
  case segments of
    ["v1", "tasks", _, "file"] -> True
    _ -> False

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

