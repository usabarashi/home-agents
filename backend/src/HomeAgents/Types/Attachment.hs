{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.Types.Attachment
  ( Attachment (..)
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, (.:), (.:?), (.=))
import Data.Text (Text)

data Attachment = Attachment
  { attachmentId :: Text
  , attachmentName :: Maybe Text
  , attachmentMediaType :: Text
  , attachmentSize :: Int
  , attachmentSha256 :: Text
  }
  deriving stock (Eq, Show)

instance ToJSON Attachment where
  toJSON attachment =
    object
      [ "id" .= attachmentId attachment
      , "name" .= attachmentName attachment
      , "media_type" .= attachmentMediaType attachment
      , "size" .= attachmentSize attachment
      , "sha256" .= attachmentSha256 attachment
      ]

instance FromJSON Attachment where
  parseJSON = withObject "Attachment" $ \objectValue ->
    Attachment
      <$> objectValue .: "id"
      <*> objectValue .:? "name"
      <*> objectValue .: "media_type"
      <*> objectValue .: "size"
      <*> objectValue .: "sha256"
