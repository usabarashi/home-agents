{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.Attachment.Validation
  ( ValidatedAttachment (..)
  , validateUploads
  ) where

import Control.Monad (unless, when)
import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Internal as BSI
import qualified Data.ByteString.Char8 as BS8
import Data.Char (isControl)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word32, Word8)
import Foreign.Ptr (Ptr)
import Foreign.Storable (pokeByteOff)
import HomeAgents.Attachment.Types
import HomeAgents.GitHub.Sha256 (sha256Hex)

data ValidatedAttachment = ValidatedAttachment
  { validatedName :: Maybe Text
  , validatedMediaType :: Text
  , validatedBytes :: BS.ByteString
  , validatedExtension :: String
  , validatedSha256 :: Text
  }

validateUploads :: [AttachmentUpload] -> Either AttachmentError [ValidatedAttachment]
validateUploads uploads = do
  validated <- traverse validateOne uploads
  let totalBytes = sum (map (BS.length . validatedBytes) validated)
  when (totalBytes > maxAttachmentTotalBytes) $
    Left (AttachmentTooLarge "attachments total size exceeds limit")
  pure validated
  where
    validateOne upload = do
      let mediaType = uploadMediaType upload
          raw = uploadData upload
      unless (mediaType `elem` supportedMediaTypes) $
        Left (UnsupportedAttachmentType mediaType)
      case uploadName upload of
        Nothing -> pure ()
        Just name
          | T.null name || T.length name > 255 || T.any (\c -> isControl c || c == '/' || c == '\\') name ->
              Left (InvalidAttachment "invalid attachment name")
          | otherwise -> pure ()
      when (T.length raw > maxBase64Length maxAttachmentBytes) $
        Left (AttachmentTooLarge "attachment is too large")
      bytes <- case decodeBase64Strict (TE.encodeUtf8 raw) of
        Left message -> Left (InvalidAttachment message)
        Right value -> Right value
      when (BS.null bytes) $ Left (InvalidAttachment "attachment is empty")
      when (BS.length bytes > maxAttachmentBytes) $
        Left (AttachmentTooLarge "attachment is too large")
      let extension = extensionFor mediaType
      case validateImage mediaType bytes of
        Left err -> Left err
        Right () -> pure ()
      pure
        ValidatedAttachment
          { validatedName = uploadName upload
          , validatedMediaType = mediaType
          , validatedBytes = bytes
          , validatedExtension = extension
          , validatedSha256 = T.pack (sha256Hex bytes)
          }

decodeBase64Strict :: BS.ByteString -> Either Text BS.ByteString
decodeBase64Strict raw
  | BS.null raw = Right BS.empty
  | BS.length raw `mod` 4 /= 0 = Left "attachment data is not valid Base64"
  | otherwise = do
      let (prefix, padding) = BS.span (/= 61) raw
          paddingLength = BS.length padding
          expectedLength = (BS.length raw * 3) `div` 4 - paddingLength
      when (paddingLength > 2) $ Left "attachment data is not valid Base64"
      when (not (BS.all (== 61) padding)) $ Left "attachment data is not valid Base64"
      when (BS.length prefix `mod` 4 == 1) $ Left "attachment data is not valid Base64"
      when (expectedLength < 0) $ Left "attachment data is not valid Base64"
      validateBase64Prefix prefix paddingLength
      pure (BSI.unsafeCreate expectedLength (fillBase64 prefix expectedLength))

validateBase64Prefix :: BS.ByteString -> Int -> Either Text ()
validateBase64Prefix prefix paddingLength = go 0 Nothing
  where
    lengthValue = BS.length prefix
    go index lastValue
      | index >= lengthValue =
          case (paddingLength, lastValue) of
            (0, _) -> Right ()
            (1, Just value) | value .&. 0x03 == 0 -> Right ()
            (2, Just value) | value .&. 0x0F == 0 -> Right ()
            _ -> Left "attachment data is not valid Base64"
      | otherwise =
          case decodeBase64Value (BS.index prefix index) of
            Nothing -> Left "attachment data is not valid Base64"
            Just value -> go (index + 1) (Just value)

fillBase64 :: BS.ByteString -> Int -> Ptr Word8 -> IO ()
fillBase64 prefix expectedLength ptr = go 0 0
  where
    lengthValue = BS.length prefix
    go inputOffset outputOffset
      | outputOffset >= expectedLength = pure ()
      | inputOffset + 4 <= lengthValue = do
          let a = valueAt inputOffset
              b = valueAt (inputOffset + 1)
              c = valueAt (inputOffset + 2)
              d = valueAt (inputOffset + 3)
              combined =
                (fromIntegral a `shiftL` 18)
                  .|. (fromIntegral b `shiftL` 12)
                  .|. (fromIntegral c `shiftL` 6)
                  .|. fromIntegral d :: Word32
          pokeByteOff ptr outputOffset (fromIntegral ((combined `shiftR` 16) .&. 0xFF) :: Word8)
          pokeByteOff ptr (outputOffset + 1) (fromIntegral ((combined `shiftR` 8) .&. 0xFF) :: Word8)
          pokeByteOff ptr (outputOffset + 2) (fromIntegral (combined .&. 0xFF) :: Word8)
          go (inputOffset + 4) (outputOffset + 3)
      | otherwise = do
          let a = valueAt inputOffset
              b = valueAt (inputOffset + 1)
          pokeByteOff ptr outputOffset (fromIntegral ((a `shiftL` 2) .|. (b `shiftR` 4)) :: Word8)
          when (inputOffset + 2 < lengthValue) $ do
            let c = valueAt (inputOffset + 2)
            pokeByteOff ptr (outputOffset + 1) (fromIntegral (((b .&. 0x0F) `shiftL` 4) .|. (c `shiftR` 2)) :: Word8)
    valueAt index = fromMaybe 0 (decodeBase64Value (BS.index prefix index))

decodeBase64Value :: Word8 -> Maybe Word8
decodeBase64Value byte
  | byte >= 65 && byte <= 90 = Just (byte - 65)
  | byte >= 97 && byte <= 122 = Just (byte - 71)
  | byte >= 48 && byte <= 57 = Just (byte + 4)
  | byte == 43 = Just 62
  | byte == 47 = Just 63
  | otherwise = Nothing


validateImage :: Text -> BS.ByteString -> Either AttachmentError ()
validateImage mediaType bytes = case mediaType of
  "image/png" -> validatePng bytes
  "image/jpeg" -> validateJpeg bytes
  "image/webp" -> validateWebp bytes
  _ -> Left (UnsupportedAttachmentType mediaType)

checkDimensions :: Int -> Int -> Either AttachmentError ()
checkDimensions width height
  | width <= 0 || height <= 0 = Left (InvalidAttachment "invalid image dimensions")
  | width > maxAttachmentDimension || height > maxAttachmentDimension = Left (AttachmentTooLarge "image dimensions exceed limit")
  | width * height > maxAttachmentPixels = Left (AttachmentTooLarge "image pixel count exceeds limit")
  | otherwise = Right ()

validatePng :: BS.ByteString -> Either AttachmentError ()
validatePng bytes
  | BS.length bytes < 33 || BS.take 8 bytes /= BS.pack [137, 80, 78, 71, 13, 10, 26, 10] =
      Left (InvalidAttachment "invalid PNG data")
  | beWord32At bytes 8 /= 13 || BS.take 4 (BS.drop 12 bytes) /= "IHDR" =
      Left (InvalidAttachment "PNG does not start with IHDR")
  | otherwise = do
      let (width, height) = (fromIntegral (beWord32At bytes 16), fromIntegral (beWord32At bytes 20)) :: (Int, Int)
      checkDimensions width height
      scanChunks False (BS.drop 8 bytes)
  where
    scanChunks sawIdat remaining
      | BS.length remaining < 12 = Left (InvalidAttachment "truncated PNG chunk")
      | otherwise =
          let chunkLength = fromIntegral (beWord32At remaining 0) :: Int
              chunkType = BS.take 4 (BS.drop 4 remaining)
              total = 12 + chunkLength
           in if chunkLength < 0 || BS.length remaining < total
                then Left (InvalidAttachment "truncated PNG chunk")
                else if chunkType == "acTL"
                  then Left (InvalidAttachment "animated PNG is not supported")
                  else if chunkType == "IDAT"
                    then if chunkLength <= 0
                      then scanChunks sawIdat (BS.drop total remaining)
                      else scanChunks True (BS.drop total remaining)
                  else if chunkType == "IEND"
                    then if sawIdat then Right () else Left (InvalidAttachment "PNG has no image data")
                    else scanChunks sawIdat (BS.drop total remaining)

validateJpeg :: BS.ByteString -> Either AttachmentError ()
validateJpeg bytes
  | BS.length bytes < 4 || BS.take 2 bytes /= BS.pack [0xFF, 0xD8] =
      Left (InvalidAttachment "invalid JPEG data")
  | otherwise = scanJpeg 2 Nothing
  where
    lengthValue = BS.length bytes

    scanJpeg offset found
      | offset + 1 >= lengthValue = Left (InvalidAttachment "truncated JPEG data")
      | BS.index bytes offset /= 0xFF = Left (InvalidAttachment "invalid JPEG marker")
      | otherwise = handleMarker offset (BS.index bytes (offset + 1)) found

    handleMarker offset marker found
      | marker == 0xD9 = requireFrame found
      | marker == 0x01 || (marker >= 0xD0 && marker <= 0xD8) = scanJpeg (offset + 2) found
      | offset + 3 >= lengthValue = Left (InvalidAttachment "truncated JPEG segment")
      | otherwise = handleSegment offset marker found

    requireFrame found =
      case found of
        Just () -> Right ()
        Nothing -> Left (InvalidAttachment "JPEG has no frame header")

    handleSegment offset marker found =
      let segmentLength = fromIntegral (beWord16At bytes (offset + 2)) :: Int
       in if segmentLength < 2 || offset + 2 + segmentLength > lengthValue
            then Left (InvalidAttachment "invalid JPEG segment length")
            else handleSegmentKind offset marker segmentLength found

    handleSegmentKind offset marker segmentLength found
      | marker == 0xE2 && BS.isInfixOf (BS8.pack "MPF\0") (BS.take segmentLength (BS.drop (offset + 4) bytes)) =
          Left (InvalidAttachment "multi-picture JPEG is not supported")
      | marker == 0xDA = handleStartOfScan offset segmentLength found
      | isJpegFrameMarker marker = handleFrameHeader offset segmentLength found
      | otherwise = scanJpeg (offset + 2 + segmentLength) found

    handleStartOfScan offset segmentLength found =
      case found of
        Nothing -> Left (InvalidAttachment "JPEG has no frame header")
        Just () ->
          if BS.isInfixOf (BS.pack [0xFF, 0xD9]) (BS.drop (offset + 2 + segmentLength) bytes)
            then Right ()
            else Left (InvalidAttachment "truncated JPEG data")

    handleFrameHeader offset segmentLength found = do
      when (segmentLength < 7) $ Left (InvalidAttachment "invalid JPEG frame header")
      let height = fromIntegral (beWord16At bytes (offset + 5)) :: Int
          width = fromIntegral (beWord16At bytes (offset + 7)) :: Int
      checkDimensions width height
      case found of
        Just () -> Left (InvalidAttachment "multiple JPEG frames are not supported")
        Nothing -> scanJpeg (offset + 2 + segmentLength) (Just ())

isJpegFrameMarker :: Word8 -> Bool
isJpegFrameMarker marker =
  marker `elem` [0xC0, 0xC1, 0xC2, 0xC3, 0xC5, 0xC6, 0xC7, 0xC9, 0xCA, 0xCB, 0xCD, 0xCE, 0xCF]

validateWebp :: BS.ByteString -> Either AttachmentError ()
validateWebp bytes
  | BS.length bytes < 20 || BS.take 4 bytes /= "RIFF" || BS.take 4 (BS.drop 8 bytes) /= "WEBP" =
      Left (InvalidAttachment "invalid WebP data")
  | otherwise = do
      let declared = fromIntegral (leWord32At bytes 4) :: Int
      when (declared + 8 > BS.length bytes) $ Left (InvalidAttachment "truncated WebP data")
      scan 12 Nothing Nothing
  where
    scan offset found animationFlag
      | offset + 8 > BS.length bytes = case found of
          Just () -> Right ()
          Nothing -> Left (InvalidAttachment "WebP has no image data")
      | otherwise =
          let chunkType = BS.take 4 (BS.drop offset bytes)
              chunkSize = fromIntegral (leWord32At bytes (offset + 4)) :: Int
              payloadOffset = offset + 8
              nextOffset = payloadOffset + chunkSize + (chunkSize `mod` 2)
           in if chunkSize < 0 || payloadOffset + chunkSize > BS.length bytes
                then Left (InvalidAttachment "truncated WebP chunk")
                else case chunkType of
                  "ANIM" -> Left (InvalidAttachment "animated WebP is not supported")
                  "ANMF" -> Left (InvalidAttachment "animated WebP is not supported")
                  "VP8X" -> do
                    when (chunkSize < 10) $ Left (InvalidAttachment "invalid WebP VP8X chunk")
                    let flags = BS.index bytes payloadOffset
                    when ((flags .&. 0x02) /= 0) $ Left (InvalidAttachment "animated WebP is not supported")
                    let width = 1 + threeByteLe bytes (payloadOffset + 4)
                        height = 1 + threeByteLe bytes (payloadOffset + 7)
                    checkDimensions width height
                    scan nextOffset (Just ()) animationFlag
                  "VP8 " -> do
                    when (chunkSize < 10) $ Left (InvalidAttachment "invalid WebP VP8 chunk")
                    let width = fromIntegral (leWord16At bytes (payloadOffset + 6)) .&. 0x3FFF
                        height = fromIntegral (leWord16At bytes (payloadOffset + 8)) .&. 0x3FFF
                    checkDimensions width height
                    scan nextOffset (Just ()) animationFlag
                  "VP8L" -> do
                    when (chunkSize < 5) $ Left (InvalidAttachment "invalid WebP VP8L chunk")
                    let bits = leWord32At bytes (payloadOffset + 1)
                        width = fromIntegral ((bits .&. 0x3FFF) + 1)
                        height = fromIntegral (((bits `shiftR` 14) .&. 0x3FFF) + 1)
                    checkDimensions width height
                    scan nextOffset (Just ()) animationFlag
                  _ -> scan nextOffset found animationFlag

beWord16At :: BS.ByteString -> Int -> Word32
beWord16At bytes offset =
  (fromIntegral (BS.index bytes offset) `shiftL` 8) .|. fromIntegral (BS.index bytes (offset + 1))

beWord32At :: BS.ByteString -> Int -> Word32
beWord32At bytes offset =
  (fromIntegral (BS.index bytes offset) `shiftL` 24)
    .|. (fromIntegral (BS.index bytes (offset + 1)) `shiftL` 16)
    .|. (fromIntegral (BS.index bytes (offset + 2)) `shiftL` 8)
    .|. fromIntegral (BS.index bytes (offset + 3))

leWord16At :: BS.ByteString -> Int -> Word32
leWord16At bytes offset =
  fromIntegral (BS.index bytes offset) .|. (fromIntegral (BS.index bytes (offset + 1)) `shiftL` 8)

leWord32At :: BS.ByteString -> Int -> Word32
leWord32At bytes offset =
  fromIntegral (BS.index bytes offset)
    .|. (fromIntegral (BS.index bytes (offset + 1)) `shiftL` 8)
    .|. (fromIntegral (BS.index bytes (offset + 2)) `shiftL` 16)
    .|. (fromIntegral (BS.index bytes (offset + 3)) `shiftL` 24)

threeByteLe :: BS.ByteString -> Int -> Int
threeByteLe bytes offset =
  fromIntegral (BS.index bytes offset)
    + fromIntegral (BS.index bytes (offset + 1)) * 256
    + fromIntegral (BS.index bytes (offset + 2)) * 65536
