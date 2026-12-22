{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.Attachment.Types
  ( AttachmentUpload (..)
  , AttachmentConfig (..)
  , Usage (..)
  , usageOrOverQuota
  , AttachmentError (..)
  , attachmentErrorStatus
  , attachmentErrorCode
  , attachmentErrorText
  , defaultAttachmentConfig
  , supportedMediaTypes
  , attachmentExtension
  , validAttachmentComponent
  , attachmentAttemptIdText
  , extensionFor
  , maxBase64Length
  , maxAttachmentsPerRequest
  , maxAttachmentBytes
  , maxAttachmentTotalBytes
  , maxAttachmentDimension
  , maxAttachmentPixels
  , defaultAttachmentQuotaBytes
  , defaultAttachmentTaskQuotaBytes
  , defaultAttachmentQuotaEntries
  ) where

import Control.Monad (unless)
import Data.Aeson (FromJSON (..), Value, withObject, (.:), (.:?), (.=))
import Data.Aeson.Key (toText)
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (Parser)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import HomeAgents.Types.Attachment (Attachment (..))
import Network.HTTP.Types (Status, mkStatus, status400, status404, status409, status413, status415, status500)
import System.FilePath ((</>))

maxAttachmentsPerRequest :: Int
maxAttachmentsPerRequest = 4

maxAttachmentBytes :: Int
maxAttachmentBytes = 4 * 1024 * 1024

maxAttachmentTotalBytes :: Int
maxAttachmentTotalBytes = 8 * 1024 * 1024

maxAttachmentDimension :: Int
maxAttachmentDimension = 8192

maxAttachmentPixels :: Int
maxAttachmentPixels = 33 * 1000 * 1000

defaultAttachmentQuotaBytes :: Int
defaultAttachmentQuotaBytes = 512 * 1024 * 1024

defaultAttachmentTaskQuotaBytes :: Int
defaultAttachmentTaskQuotaBytes = 128 * 1024 * 1024

defaultAttachmentQuotaEntries :: Int
defaultAttachmentQuotaEntries = 4096

data AttachmentUpload = AttachmentUpload
  { uploadName :: Maybe Text
  , uploadMediaType :: Text
  , uploadData :: Text
  }
  deriving stock (Eq, Show)

instance FromJSON AttachmentUpload where
  parseJSON = withObject "AttachmentUpload" $ \objectValue -> do
    rejectCaseVariants objectValue
    name <- objectValue .:? "name"
    mediaType <- objectValue .: "media_type"
    dataValue <- objectValue .: "data"
    pure (AttachmentUpload name mediaType dataValue)

rejectCaseVariants :: KM.KeyMap Value -> Parser ()
rejectCaseVariants objectValue =
  let fields = ["name", "media_type", "data"]
      badKeys =
        [ toText key
        | (key, _) <- KM.toList objectValue
        , let lower = T.toLower (toText key)
        , lower `elem` fields && toText key /= lower
        ]
   in unless (null badKeys) (fail "invalid attachment field")

data AttachmentConfig = AttachmentConfig
  { attachmentEnabled :: Bool
  , attachmentRoot :: FilePath
  , attachmentQuotaBytes :: Int
  , attachmentTaskQuotaBytes :: Int
  , attachmentQuotaEntries :: Int
  , attachmentImageModels :: [Text]
  , attachmentDefaultModel :: Text
  }
  deriving stock (Eq, Show)

data Usage = Usage
  { usageBytes :: Int
  , usageEntries :: Int
  }
  deriving stock (Eq, Show)

usageOrOverQuota :: AttachmentConfig -> Maybe Usage -> Usage
usageOrOverQuota config =
  fromMaybe
    ( Usage
        (attachmentQuotaBytes config + 1)
        (attachmentQuotaEntries config + 1)
    )

data AttachmentError
  = AttachmentsUnavailable
  | InvalidAttachment Text
  | UnsupportedAttachmentType Text
  | AttachmentTooLarge Text
  | TooManyAttachments
  | InsufficientStorage
  | AttachmentNotFound
  | AttachmentStorageError Text
  deriving stock (Eq, Show)

attachmentErrorStatus :: AttachmentError -> Status
attachmentErrorStatus err = case err of
  AttachmentsUnavailable -> status409
  InvalidAttachment _ -> status400
  UnsupportedAttachmentType _ -> status415
  AttachmentTooLarge _ -> status413
  TooManyAttachments -> status400
  InsufficientStorage -> mkStatus 507 "Insufficient Storage"
  AttachmentNotFound -> status404
  AttachmentStorageError _ -> status500

attachmentErrorCode :: AttachmentError -> Text
attachmentErrorCode err = case err of
  AttachmentsUnavailable -> "attachments_unavailable"
  InvalidAttachment _ -> "invalid_attachment"
  UnsupportedAttachmentType _ -> "unsupported_attachment_type"
  AttachmentTooLarge _ -> "attachment_too_large"
  TooManyAttachments -> "too_many_attachments"
  InsufficientStorage -> "insufficient_storage"
  AttachmentNotFound -> "attachment_not_found"
  AttachmentStorageError _ -> "attachment_storage_error"

attachmentErrorText :: AttachmentError -> Text
attachmentErrorText err = case err of
  AttachmentsUnavailable -> "attachments are not enabled"
  InvalidAttachment message -> message
  UnsupportedAttachmentType mediaType -> "unsupported attachment media type: " <> mediaType
  AttachmentTooLarge message -> message
  TooManyAttachments -> "too many attachments"
  InsufficientStorage -> "insufficient attachment storage"
  AttachmentNotFound -> "attachment not found"
  AttachmentStorageError message -> message

defaultAttachmentConfig :: FilePath -> AttachmentConfig
defaultAttachmentConfig logRoot =
  AttachmentConfig
    { attachmentEnabled = False
    , attachmentRoot = logRoot </> "attachments"
    , attachmentQuotaBytes = defaultAttachmentQuotaBytes
    , attachmentTaskQuotaBytes = defaultAttachmentTaskQuotaBytes
    , attachmentQuotaEntries = defaultAttachmentQuotaEntries
    , attachmentImageModels = []
    , attachmentDefaultModel = ""
    }

supportedMediaTypes :: [Text]
supportedMediaTypes = ["image/png", "image/jpeg", "image/webp"]

attachmentExtension :: Attachment -> String
attachmentExtension attachment = extensionFor (attachmentMediaType attachment)

validAttachmentComponent :: Text -> Bool
validAttachmentComponent value =
  not (T.null value)
    && T.length value <= 255
    && value /= "."
    && value /= ".."
    && T.all (\c -> c /= '/' && c /= '\\' && c /= '\0') value

attachmentAttemptIdText :: Attachment -> Text
attachmentAttemptIdText attachment =
  let raw = T.drop 4 (attachmentId attachment)
      (prefix, suffix) = T.breakOnEnd "_" raw
   in if T.null suffix then raw else T.dropEnd 1 prefix

extensionFor :: Text -> String
extensionFor mediaType = case mediaType of
  "image/png" -> "png"
  "image/jpeg" -> "jpg"
  "image/webp" -> "webp"
  _ -> "bin"

maxBase64Length :: Int -> Int
maxBase64Length decodedBytes = ((decodedBytes + 2) `div` 3) * 4
