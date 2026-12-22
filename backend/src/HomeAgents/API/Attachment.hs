{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.API.Attachment
  ( attachmentHandler
  ) where

import Control.Concurrent.STM (readTVarIO)
import Data.Aeson (encode, object)
import qualified Data.ByteString.Lazy as BL
import qualified Data.List.NonEmpty as NE
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import HomeAgents.API.Middleware (withAdmissionSlot)
import HomeAgents.API.Types
import HomeAgents.Attachment
  ( attachmentErrorCode
  , attachmentErrorStatus
  , attachmentErrorText
  , loadAttachment
  )
import HomeAgents.Store (getTask)
import HomeAgents.Types
import Network.HTTP.Types (Status, hContentType, methodGet, status200, status400, status404, status405, status503)
import Network.Wai (Application, Response, requestMethod, responseLBS)
import Servant (Handler, Tagged (..))

attachmentHandler :: AppEnv -> Text -> Text -> Tagged Handler Application
attachmentHandler env rawTaskId rawAttachmentId = Tagged $ \request respond ->
  if requestMethod request /= methodGet
    then respond (attachmentErrorResponse status405 "method_not_allowed" "method not allowed")
    else case mkTaskId rawTaskId of
      Left _ -> respond (attachmentErrorResponse status400 "invalid_request" "invalid task_id")
      Right tid -> do
        store <- readTVarIO (envStore env)
        case getTask tid store of
          Left _ -> respond (attachmentErrorResponse status404 "task_not_found" "task not found")
          Right task ->
            case findAttachment (NE.toList (taskAttempts task)) rawAttachmentId of
              Nothing -> respond (attachmentErrorResponse status404 "attachment_not_found" "attachment not found")
              Just (aid, attachment) -> do
                loaded <- loadAttachment (envAttachmentStore env) tid aid attachment
                case loaded of
                  Left err -> respond (attachmentErrorResponse (attachmentErrorStatus err) (attachmentErrorCode err) (attachmentErrorText err))
                  Right (mediaType, bytes) ->
                    withAdmissionSlot
                      (envAttachmentDownloadSlots env)
                      maxConcurrentAttachmentDownloads
                      (respond (attachmentErrorResponse status503 "overloaded" "attachment download capacity is exhausted"))
                      ( respond
                          ( responseLBS
                              status200
                              [ (hContentType, TE.encodeUtf8 mediaType)
                              , ("X-Content-Type-Options", "nosniff")
                              , ("Cache-Control", "private, no-store")
                              ]
                              (BL.fromStrict bytes)
                          )
                      )

maxConcurrentAttachmentDownloads :: Int
maxConcurrentAttachmentDownloads = 8

attachmentErrorResponse :: Status -> Text -> Text -> Response
attachmentErrorResponse status code message =
  responseLBS status [(hContentType, "application/json")] (encode (ErrorResponse code message (object [])))

findAttachment :: [Attempt] -> Text -> Maybe (AttemptId, Attachment)
findAttachment attempts wanted =
  case [ (attemptId attempt, attachment)
       | attempt <- attempts
       , attachment <- attemptAttachments attempt
       , attachmentId attachment == wanted
       ] of
    found : _ -> Just found
    [] -> Nothing

