{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.API.Common where

import Control.Concurrent (ThreadId, myThreadId)
import Control.Concurrent.MVar (newEmptyMVar, putMVar)
import Control.Concurrent.STM (atomically, modifyTVar', readTVar, readTVarIO, writeTVar)
import Control.Exception (finally, mask)
import qualified Data.Map.Strict as Map
import Data.Aeson.Types (parseEither)
import Control.Monad (unless, when)
import Data.Aeson (Value (..), eitherDecode, encode, object, withObject, (.:), (.=))
import Data.IORef (atomicModifyIORef')
import Data.List (foldl')
import qualified Data.ByteString.Lazy as BL
import qualified Data.List.NonEmpty as NE
import Data.Char (isControl, isSpace)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock.POSIX (getPOSIXTime)
import HomeAgents.API.Types
import HomeAgents.API.Publication (brokerFailureResult, sendBrokerOrFailure)
import HomeAgents.Attachment (deleteAttachments, unmarkTaskImages)
import HomeAgents.GitHub.Broker (BrokerRequest (..), BrokerResponse (..))
import HomeAgents.Persistence (withMetadata)
import HomeAgents.Repository (RepositoryError (..))
import HomeAgents.Store
import HomeAgents.Types
import Network.HTTP.Types (Status, hContentType, status400, status409, status500, status502, status503, statusCode, statusMessage)
import Servant
import Text.Read (readMaybe)

cleanupUnusedAttachments :: AppEnv -> TaskId -> AttemptId -> [Attachment] -> IO ()
cleanupUnusedAttachments env tid aid attachments = do
  store <- readTVarIO (envStore env)
  let taskResult = getTask tid store
      taskExists = case taskResult of
        Left _ -> False
        Right _ -> True
      attemptExists = case taskResult of
        Left _ -> False
        Right task -> any ((== aid) . attemptId) (NE.toList (taskAttempts task))
  unless attemptExists $
    unless (null attachments) (deleteAttachments (envAttachmentStore env) tid aid attachments)
  unless taskExists (unmarkTaskImages (envAttachmentStore env) tid)

parseClientHeader :: Maybe Text -> Handler ClientLabel
parseClientHeader clientHeader =
  case mkClientLabel (maybe "unknown" id clientHeader) of
    Left _ -> throwApiError status400 "invalid_request" "invalid client label"
    Right label -> pure label

applyStoreTransition :: AppEnv -> (Store -> Either StoreError (Store, TaskId)) -> IO (Either StoreError ())
applyStoreTransition env transition =
  case envPersistence env of
    Nothing -> atomically $ do
      store <- readTVar (envStore env)
      case transition store of
        Left err -> pure (Left err)
        Right (updated, _) -> writeTVar (envStore env) updated >> pure (Right ())
    Just persistence -> withMetadata persistence (envStore env) transition

repositoryErrorStatus :: RepositoryError -> Status
repositoryErrorStatus RepositoryNotAllowed = status400
repositoryErrorStatus RepositoryProvisioningUnavailable = status400
repositoryErrorStatus RepositoryCloneFailed = status500
repositoryErrorStatus RepositoryBusy = status503

repositoryErrorCode :: RepositoryError -> Text
repositoryErrorCode RepositoryNotAllowed = "repository_not_allowed"
repositoryErrorCode RepositoryProvisioningUnavailable = "repository_unavailable"
repositoryErrorCode RepositoryCloneFailed = "repository_clone_failed"
repositoryErrorCode RepositoryBusy = "repository_busy"

parseTaskId :: Text -> Handler TaskId
parseTaskId raw =
  case mkTaskId raw of
    Left _ -> throwApiError status400 "invalid_request" "invalid task_id"
    Right tid -> pure tid

parseSessionId :: Text -> Handler TaskId
parseSessionId raw =
  case mkTaskId raw of
    Left _ -> throwApiError status400 "invalid_request" "invalid session_id"
    Right tid -> pure tid

parseSessionCursor :: Maybe Text -> Handler (Maybe SessionCursor)
parseSessionCursor Nothing = pure Nothing
parseSessionCursor (Just raw) =
  case eitherDecode (BL.fromStrict (TE.encodeUtf8 raw)) of
    Left _ -> throwApiError status400 "invalid_cursor" "invalid session cursor"
    Right cursor -> pure (Just cursor)

parseLogCursor :: Maybe Text -> Handler (Maybe Int)
parseLogCursor Nothing = pure Nothing
parseLogCursor (Just raw) =
  case readMaybe (T.unpack raw) of
    Just cursor | cursor >= 0 -> pure (Just cursor)
    _ -> throwApiError status400 "invalid_request" "invalid log cursor"

cancelConflictDetails :: TaskId -> AttemptId -> TaskState -> Value
cancelConflictDetails tid attempt state =
  object
    [ "task_id" .= tid
    , "attempt_id" .= attempt
    , "state" .= state
    ]

newAttemptId :: AppEnv -> IO AttemptId
newAttemptId env = do
  suffix <- nextGeneratedSuffix env
  case mkAttemptId ("attempt-" <> suffix) of
    Right aid -> pure aid
    Left _ -> ioError (userError "generated invalid attempt identifier")

newIds :: AppEnv -> IO (TaskId, AttemptId)
newIds env = do
  suffix <- nextGeneratedSuffix env
  case (mkTaskId ("task-" <> suffix), mkAttemptId ("attempt-" <> suffix)) of
    (Right tid, Right aid) -> pure (tid, aid)
    _ -> ioError (userError "generated invalid task identifier")

nextGeneratedSuffix :: AppEnv -> IO Text
nextGeneratedSuffix env = do
  counter <- atomicModifyIORef' (envIdCounter env) $ \value -> (value + 1, value + 1)
  timestamp <- floor . (* 1000000) <$> getPOSIXTime :: IO Integer
  pure (T.pack (show timestamp <> "-" <> show counter))

boundedLogsResponse :: Int -> Maybe Int -> [LogEntry] -> Either () LogsResponse
boundedLogsResponse count since entries =
  let page = take count (filter (\entry -> maybe True (logSeq entry >) since) entries)
      limited = limitEntriesByBytes maxLogPayloadBytes page
      initialCursor = fromMaybe 0 since
      cursor = maybe initialCursor logSeq (lastMay limited)
   in if null page
        then Right (LogsResponse [] (T.pack (show initialCursor)))
        else if null limited
          then Left ()
          else Right (LogsResponse limited (T.pack (show cursor)))

maxLogPayloadBytes :: Int
maxLogPayloadBytes = maxResponseBytes - 2048

recentLogs :: [LogEntry] -> [LogEntry]
recentLogs entries =
  reverse (limitEntriesByBytes maxLogPayloadBytes (reverse (drop (max 0 (length entries - 50)) entries)))

limitEntriesByBytes :: Int -> [LogEntry] -> [LogEntry]
limitEntriesByBytes limit = go 0 []
  where
    go _ kept [] = reverse kept
    go total kept (entry : rest)
      | total + size > limit = reverse kept
      | otherwise = go (total + size) (entry : kept) rest
      where
        size = fromIntegral (BL.length (encode entry))

validModel :: Text -> Bool
validModel model =
  not (T.null (T.strip model))
    && T.length model <= 128
    && not (T.isPrefixOf "-" model)
    && not (T.any (\character -> isControl character || isSpace character) model)


lastMay :: [a] -> Maybe a
lastMay = foldl' (\_ value -> Just value) Nothing

throwApiError :: Status -> Text -> Text -> Handler a
throwApiError status code message = throwApiErrorWithDetails status code message (object [])

throwApiErrorWithDetails :: Status -> Text -> Text -> Value -> Handler a
throwApiErrorWithDetails status code message details =
  throwError
    err400
      { errHTTPCode = statusCode status
      , errReasonPhrase = T.unpack (TE.decodeUtf8 (statusMessage status))
      , errBody = encode (ErrorResponse code message details)
      , errHeaders = [(hContentType, "application/json")]
      }

withCheckout :: AppEnv -> TaskId -> IO a -> IO (Maybe a)
withCheckout env tid action = mask $ \restore -> do
  done <- newEmptyMVar
  worker <- myThreadId
  requestKey <- (,) tid <$> atomicModifyIORef' (envIdCounter env) (\value -> (value + 1, value + 1))
  accepted <- atomically $ do
    accepting <- readTVar (envAccepting env)
    if accepting
      then do
        modifyTVar' (envCheckouts env) (Map.insert requestKey (worker, done))
        pure True
      else pure False
  if not accepted
    then pure Nothing
    else Just <$> restore action `finally` do
      atomically $ modifyTVar' (envCheckouts env) (Map.delete requestKey)
      putMVar done ()


ensurePublicationCaptureComplete :: AppEnv -> Task -> IO (Either (Status, Text, Text) ())
ensurePublicationCaptureComplete env task =
  case (apiGitHubAccess (envApiConfig env), taskRepositoryBinding task) of
    (GitHubAccessBroker socketPath, Just _) -> do
      response <- sendBrokerOrFailure socketPath (BrokerGetLatestPublication (taskId task))
      pure $ case response of
        Left err -> Left err
        Right (BrokerFailure code _) -> Left (brokerFailureResult code)
        Right (BrokerSuccess value) ->
          case parseEither (withObject "latest publication" (\objectValue -> objectValue .: "publication")) value :: Either String Value of
            Left _ -> Left (status502, "github_invalid_response", "GitHub broker returned an invalid publication")
            Right Null -> Right ()
            Right publicationValue' ->
              case parseEither (withObject "publication" (\objectValue -> objectValue .: "state")) publicationValue' :: Either String Text of
                Left _ -> Left (status502, "github_invalid_response", "GitHub broker returned an invalid publication")
                Right "snapshot_pending" -> Left (status409, "publication_preparing", "publication snapshot capture is in progress")
                Right _ -> Right ()
    _ -> pure (Right ())

