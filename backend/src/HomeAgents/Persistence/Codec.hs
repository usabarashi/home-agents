{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.Persistence.Codec
  ( PersistenceError (..)
  , persistenceErrorText
  , encodeTime
  , decodeTime
  , encodeMaybeJson
  , encodeJson
  , decodeJson
  ) where

import qualified Data.Aeson as Aeson
import Data.ByteString.Lazy as BL
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (UTCTime, defaultTimeLocale, formatTime, parseTimeM)

data PersistenceError
  = PersistenceOpenError String
  | PersistenceQueryError String
  | PersistenceDecodeError String
  deriving stock (Eq, Show)

persistenceErrorText :: PersistenceError -> Text
persistenceErrorText err = case err of
  PersistenceOpenError message -> "cannot open database: " <> T.pack message
  PersistenceQueryError message -> "database error: " <> T.pack message
  PersistenceDecodeError message -> "invalid persisted metadata: " <> T.pack message

encodeTime :: UTCTime -> Text
encodeTime = T.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S%QZ"

decodeTime :: String -> Text -> Either PersistenceError UTCTime
decodeTime fieldName value =
  case parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M:%S%QZ" (T.unpack value) of
    Just timestamp -> Right timestamp
    Nothing -> Left (PersistenceDecodeError ("invalid timestamp in " <> fieldName <> ": " <> T.unpack value))

encodeMaybeJson :: Aeson.ToJSON a => Maybe a -> Maybe Text
encodeMaybeJson = fmap encodeJson

encodeJson :: Aeson.ToJSON a => a -> Text
encodeJson = TE.decodeUtf8 . BL.toStrict . Aeson.encode

decodeJson :: Aeson.FromJSON a => String -> Text -> Either PersistenceError a
decodeJson fieldName value =
  case Aeson.eitherDecodeStrict' (TE.encodeUtf8 value) of
    Left message -> Left (PersistenceDecodeError ("invalid JSON in " <> fieldName <> ": " <> message))
    Right parsed -> Right parsed
