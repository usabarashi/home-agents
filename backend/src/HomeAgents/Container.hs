{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.Container
  ( ContainerRequest (..)
  , ContainerResponse (..)
  , encodeContainerRequest
  , decodeContainerRequest
  , encodeContainerResponse
  , decodeContainerResponse
  , validContainerId
  , validSignal
  ) where

import Data.Aeson (Value, object, withObject, (.:), (.:?), (.=))
import Data.Aeson.Key (toText)
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (Parser, parseEither)
import Control.Monad (unless)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import HomeAgents.Types (AttemptId, Attachment, TaskId)

data ContainerRequest
  = StartContainer TaskId Text [Attachment]
  | WaitContainer TaskId
  | StopContainer TaskId
  | DestroyContainer TaskId
  | ClaimResume TaskId AttemptId Integer
  | StartResume TaskId AttemptId Integer Text [Attachment]
  | ResumeStatus TaskId
  | FenceResume TaskId AttemptId
  deriving (Eq, Show)

data ContainerResponse
  = ContainerStarted String
  | ContainerExited Int (Maybe Int)
  | ContainerStopped
  | ContainerDestroyed
  | ContainerResumeClaimed
  | ContainerResumeStarted
  | ContainerResumeStatus (Maybe Integer)
  | ContainerFenced
  | ContainerFailed String
  deriving (Eq, Show)

encodeContainerRequest :: ContainerRequest -> Either String Value
encodeContainerRequest request =
  case request of
    StartContainer tid prompt attachments -> Right (object ["op" .= ("start" :: Text), "task_id" .= tid, "prompt" .= prompt, "attachments" .= attachments])
    WaitContainer tid -> Right (object ["op" .= ("wait" :: Text), "task_id" .= tid])
    StopContainer tid -> Right (object ["op" .= ("stop" :: Text), "task_id" .= tid])
    DestroyContainer tid -> Right (object ["op" .= ("destroy" :: Text), "task_id" .= tid])
    ClaimResume tid aid expected
      | expected < 1 -> Left "invalid expected generation"
      | otherwise -> Right (object ["op" .= ("claim_resume" :: Text), "task_id" .= tid, "attempt_id" .= aid, "expected_generation" .= expected])
    StartResume tid aid expected prompt attachments
      | expected < 1 -> Left "invalid expected generation"
      | otherwise -> Right (object ["op" .= ("start_resume" :: Text), "task_id" .= tid, "attempt_id" .= aid, "expected_generation" .= expected, "prompt" .= prompt, "attachments" .= attachments])
    ResumeStatus tid -> Right (object ["op" .= ("resume_status" :: Text), "task_id" .= tid])
    FenceResume tid aid -> Right (object ["op" .= ("fence_resume" :: Text), "task_id" .= tid, "attempt_id" .= aid])

decodeContainerRequest :: Value -> Either String ContainerRequest
decodeContainerRequest = parseEither parse
  where
    parse = withObject "ContainerRequest" $ \value -> do
      operation <- value .: "op" :: Parser Text
      tid <- value .: "task_id"
      case operation of
        "start" -> do
          onlyKeys "request" ["op", "task_id", "prompt", "attachments"] value
          prompt <- value .: "prompt"
          attachments <- fromMaybe [] <$> value .:? "attachments"
          pure (StartContainer tid prompt attachments)
        "wait" -> onlyKeys "request" ["op", "task_id"] value >> pure (WaitContainer tid)
        "stop" -> onlyKeys "request" ["op", "task_id"] value >> pure (StopContainer tid)
        "destroy" -> onlyKeys "request" ["op", "task_id"] value >> pure (DestroyContainer tid)
        "claim_resume" -> do
          onlyKeys "request" ["op", "task_id", "attempt_id", "expected_generation"] value
          aid <- value .: "attempt_id"
          expected <- value .: "expected_generation"
          unless (expected >= 1) (fail "invalid expected generation")
          pure (ClaimResume tid aid expected)
        "start_resume" -> do
          onlyKeys "request" ["op", "task_id", "attempt_id", "expected_generation", "prompt", "attachments"] value
          aid <- value .: "attempt_id"
          expected <- value .: "expected_generation"
          prompt <- value .: "prompt"
          attachments <- fromMaybe [] <$> value .:? "attachments"
          unless (expected >= 1) (fail "invalid expected generation")
          pure (StartResume tid aid expected prompt attachments)
        "resume_status" -> onlyKeys "request" ["op", "task_id"] value >> pure (ResumeStatus tid)
        "fence_resume" -> do
          onlyKeys "request" ["op", "task_id", "attempt_id"] value
          aid <- value .: "attempt_id"
          pure (FenceResume tid aid)
        _ -> fail "unknown container operation"

onlyKeys :: String -> [Text] -> KM.KeyMap Value -> Parser ()
onlyKeys label allowed value =
  unless (all (\key -> toText key `elem` allowed) (KM.keys value)) (fail ("unexpected container " <> label <> " field"))

encodeContainerResponse :: ContainerResponse -> Either String Value
encodeContainerResponse response =
  case response of
    ContainerStarted containerId -> do
      validContainerId containerId
      Right (object ["op" .= ("started" :: Text), "container_id" .= containerId])
    ContainerExited code signal -> do
      mapM_ validSignal signal
      Right (object ["op" .= ("exited" :: Text), "exit_code" .= code, "exit_signal" .= signal])
    ContainerStopped -> Right (object ["op" .= ("stopped" :: Text)])
    ContainerDestroyed -> Right (object ["op" .= ("destroyed" :: Text)])
    ContainerResumeClaimed -> Right (object ["op" .= ("resume_claimed" :: Text)])
    ContainerResumeStarted -> Right (object ["op" .= ("resume_started" :: Text)])
    ContainerResumeStatus generation -> do
      case generation of
        Just value | value < 1 -> Left "invalid stopped generation"
        _ -> Right ()
      Right (object ["op" .= ("resume_status" :: Text), "stopped_generation" .= generation])
    ContainerFenced -> Right (object ["op" .= ("fenced" :: Text)])
    ContainerFailed message -> do
      validMessage message
      Right (object ["op" .= ("failed" :: Text), "message" .= message])

validContainerId :: String -> Either String ()
validContainerId value
  | not (null value) && length value <= 128 && all valid value = Right ()
  | otherwise = Left "invalid container id"
  where
    valid c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c == '-' || c == '_' || c == '.'

validMessage :: String -> Either String ()
validMessage value
  | not (null value) && length value <= 64 && all valid value = Right ()
  | otherwise = Left "invalid container message"
  where
    valid c = (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c == '_' || c == '-'

validSignal :: Int -> Either String ()
validSignal signal
  | signal >= 1 && signal <= 64 = Right ()
  | otherwise = Left "invalid exit signal"

decodeContainerResponse :: Value -> Either String ContainerResponse
decodeContainerResponse = parseEither parse
  where
    parse = withObject "ContainerResponse" $ \value -> do
      operation <- value .: "op" :: Parser Text
      case operation of
        "started" -> do
          onlyKeys "response" ["op", "container_id"] value
          containerId <- value .: "container_id"
          either fail pure (validContainerId containerId)
          pure (ContainerStarted containerId)
        "exited" -> do
          onlyKeys "response" ["op", "exit_code", "exit_signal"] value
          code <- value .: "exit_code"
          signal <- value .:? "exit_signal"
          either fail pure (mapM_ validSignal signal)
          pure (ContainerExited code signal)
        "stopped" -> onlyKeys "response" ["op"] value >> pure ContainerStopped
        "destroyed" -> onlyKeys "response" ["op"] value >> pure ContainerDestroyed
        "resume_claimed" -> onlyKeys "response" ["op"] value >> pure ContainerResumeClaimed
        "resume_started" -> onlyKeys "response" ["op"] value >> pure ContainerResumeStarted
        "resume_status" -> do
          onlyKeys "response" ["op", "stopped_generation"] value
          generation <- value .:? "stopped_generation"
          case generation of
            Just value' | value' < 1 -> fail "invalid stopped generation"
            _ -> pure (ContainerResumeStatus generation)
        "fenced" -> onlyKeys "response" ["op"] value >> pure ContainerFenced
        "failed" -> do
          onlyKeys "response" ["op", "message"] value
          message <- value .: "message"
          either fail pure (validMessage message)
          pure (ContainerFailed message)
        _ -> fail "unknown container response"
