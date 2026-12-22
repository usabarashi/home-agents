{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.API.JSON
  ( validateJsonDocument
  , maxJsonDepth
  , maxJsonTokens
  ) where

import Data.Bits ((.&.), (.|.), shiftL)
import Data.Char (chr, isHexDigit, ord)
import qualified Data.ByteString as BS
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word8)

maxJsonDepth :: Int
maxJsonDepth = 64

maxJsonTokens :: Int
maxJsonTokens = 200000

validateJsonDocument :: BS.ByteString -> Either Text ()
validateJsonDocument bytes = do
  _ <- either (const (Left "request body is not valid UTF-8")) Right (TE.decodeUtf8' bytes)
  let lengthValue = BS.length bytes
  offset <- skipWs bytes 0 lengthValue
  (tokens, afterValue) <- parseValue bytes lengthValue 0 0 offset
  afterWs <- skipWs bytes afterValue lengthValue
  if afterWs /= lengthValue
    then Left "request body must contain a single JSON document"
    else if tokens > maxJsonTokens
      then Left "JSON document has too many tokens"
      else Right ()

skipWs :: BS.ByteString -> Int -> Int -> Either Text Int
skipWs bytes offset limit
  | offset >= limit = Right offset
  | isWhitespace (BS.index bytes offset) = skipWs bytes (offset + 1) limit
  | otherwise = Right offset

isWhitespace :: Word8 -> Bool
isWhitespace byte = byte == 0x20 || byte == 0x09 || byte == 0x0a || byte == 0x0d

parseValue :: BS.ByteString -> Int -> Int -> Int -> Int -> Either Text (Int, Int)
parseValue = parseValueWith False Normal

data JsonContext = Normal | Attachments | Attachment
  deriving (Eq)

parseValueWith :: Bool -> JsonContext -> BS.ByteString -> Int -> Int -> Int -> Int -> Either Text (Int, Int)
parseValueWith rejectUnicode context bytes limit depth tokens offset = do
  whenTooDeep depth
  whenTooMany tokens
  if offset >= limit
    then Left "unexpected end of JSON document"
    else case BS.index bytes offset of
      0x7b -> parseObject context bytes limit depth (tokens + 1) offset
      0x5b -> parseArray context bytes limit depth (tokens + 1) offset
      0x22 -> do
        next <- scanStringWith rejectUnicode bytes limit offset
        pure (tokens + 1, next)
      0x74 -> literal bytes limit offset "true" (tokens + 1)
      0x66 -> literal bytes limit offset "false" (tokens + 1)
      0x6e -> literal bytes limit offset "null" (tokens + 1)
      byte
        | byte == 0x2d || isDigitByte byte -> do
            next <- scanNumber bytes limit offset
            pure (tokens + 1, next)
        | otherwise -> Left "invalid JSON value"

whenTooDeep :: Int -> Either Text ()
whenTooDeep depth = if depth > maxJsonDepth then Left "JSON document is nested too deeply" else Right ()

whenTooMany :: Int -> Either Text ()
whenTooMany tokens = if tokens > maxJsonTokens then Left "JSON document has too many tokens" else Right ()

literal :: BS.ByteString -> Int -> Int -> BS.ByteString -> Int -> Either Text (Int, Int)
literal bytes limit offset expected tokens =
  let size = BS.length expected
   in if offset + size > limit || BS.take size (BS.drop offset bytes) /= expected
        then Left "invalid JSON literal"
        else Right (tokens, offset + size)

parseObject :: JsonContext -> BS.ByteString -> Int -> Int -> Int -> Int -> Either Text (Int, Int)
parseObject context bytes limit depth tokens start = do
  afterOpen <- skipWs bytes (start + 1) limit
  if afterOpen >= limit
    then Left "unterminated JSON object"
    else if BS.index bytes afterOpen == 0x7d
      then Right (tokens, afterOpen + 1)
      else loop (afterOpen) Set.empty tokens
  where
    loop offset seen currentTokens = do
      keyStart <- skipWs bytes offset limit
      (key, afterKey) <- parseKey bytes limit keyStart
      if Set.member key seen
        then Left "duplicate JSON object key"
        else do
          afterKeyWs <- skipWs bytes afterKey limit
          if afterKeyWs >= limit || BS.index bytes afterKeyWs /= 0x3a
            then Left "expected ':' after JSON object key"
            else do
              valueStart <- skipWs bytes (afterKeyWs + 1) limit
              let childContext = if key == "attachments" then Attachments else if context == Attachments then Attachment else Normal
                  rejectUnicode = context == Attachment && key == "data"
              (nextTokens, afterValue) <- parseValueWith rejectUnicode childContext bytes limit (depth + 1) (currentTokens + 1) valueStart
              afterValueWs <- skipWs bytes afterValue limit
              if afterValueWs >= limit
                then Left "unterminated JSON object"
                else case BS.index bytes afterValueWs of
                  0x2c -> loop (afterValueWs + 1) (Set.insert key seen) nextTokens
                  0x7d -> Right (nextTokens, afterValueWs + 1)
                  _ -> Left "expected ',' or '}' in JSON object"

parseArray :: JsonContext -> BS.ByteString -> Int -> Int -> Int -> Int -> Either Text (Int, Int)
parseArray context bytes limit depth tokens start = do
  afterOpen <- skipWs bytes (start + 1) limit
  if afterOpen >= limit
    then Left "unterminated JSON array"
    else if BS.index bytes afterOpen == 0x5d
      then Right (tokens, afterOpen + 1)
      else loop afterOpen tokens
  where
    loop offset currentTokens = do
      valueStart <- skipWs bytes offset limit
      (nextTokens, afterValue) <- parseValueWith False (if context == Attachments then Attachment else Normal) bytes limit (depth + 1) (currentTokens + 1) valueStart
      afterValueWs <- skipWs bytes afterValue limit
      if afterValueWs >= limit
        then Left "unterminated JSON array"
        else case BS.index bytes afterValueWs of
          0x2c -> loop (afterValueWs + 1) nextTokens
          0x5d -> Right (nextTokens, afterValueWs + 1)
          _ -> Left "expected ',' or ']' in JSON array"

parseKey :: BS.ByteString -> Int -> Int -> Either Text (Text, Int)
parseKey bytes limit offset =
  if offset >= limit || BS.index bytes offset /= 0x22
    then Left "expected JSON object key string"
    else decodeKey bytes limit offset

decodeKey :: BS.ByteString -> Int -> Int -> Either Text (Text, Int)
decodeKey bytes limit start = go (start + 1) []
  where
    go offset chars
      | offset >= limit = Left "unterminated JSON string"
      | length chars > 1024 = Left "JSON object key is too large"
      | otherwise =
          let byte = BS.index bytes offset
           in if byte == 0x22
                then Right (T.pack (reverse chars), offset + 1)
                else if byte == 0x5c
                  then do
                    (decoded, next) <- decodeEscape bytes limit offset
                    go next (decoded : chars)
                  else if byte < 0x20
                    then Left "control character in JSON string"
                    else do
                      (decoded, next) <- decodeUtf8Char bytes limit offset
                      go next (decoded : chars)

scanStringWith :: Bool -> BS.ByteString -> Int -> Int -> Either Text Int
scanStringWith rejectUnicode bytes limit start = go (start + 1)
  where
    go offset
      | offset >= limit = Left "unterminated JSON string"
      | otherwise =
          let byte = BS.index bytes offset
           in if byte == 0x22
                then Right (offset + 1)
                else if byte == 0x5c
                  then
                    if rejectUnicode
                      then Left "attachment data must not use JSON escapes"
                      else do
                        next <- scanEscapeWith False bytes limit offset
                        go next
                  else if byte < 0x20
                    then Left "control character in JSON string"
                    else go (offset + 1)

decodeEscape :: BS.ByteString -> Int -> Int -> Either Text (Char, Int)
decodeEscape bytes limit offset =
  if offset + 1 >= limit
    then Left "unterminated JSON escape"
    else case BS.index bytes (offset + 1) of
      0x22 -> Right ('"', offset + 2)
      0x5c -> Right ('\\', offset + 2)
      0x2f -> Right ('/', offset + 2)
      0x62 -> Right ('\b', offset + 2)
      0x66 -> Right ('\f', offset + 2)
      0x6e -> Right ('\n', offset + 2)
      0x72 -> Right ('\r', offset + 2)
      0x74 -> Right ('\t', offset + 2)
      0x75 -> do
        (codepoint, next) <- parseHex4 bytes limit (offset + 2)
        if codepoint >= 0xD800 && codepoint <= 0xDBFF
          then if next + 1 < limit && BS.index bytes next == 0x5c && BS.index bytes (next + 1) == 0x75
            then do
              (low, afterLow) <- parseHex4 bytes limit (next + 2)
              if low >= 0xDC00 && low <= 0xDFFF
                then Right (chr (0x10000 + (codepoint - 0xD800) * 0x400 + (low - 0xDC00)), afterLow)
                else Left "invalid surrogate pair in JSON string"
            else Left "unpaired surrogate in JSON string"
          else if codepoint >= 0xDC00 && codepoint <= 0xDFFF
            then Left "unpaired surrogate in JSON string"
            else Right (chr codepoint, next)
      _ -> Left "invalid JSON escape"

scanEscapeWith :: Bool -> BS.ByteString -> Int -> Int -> Either Text Int
scanEscapeWith rejectUnicode bytes limit offset = do
  if rejectUnicode && offset + 1 < limit && BS.index bytes (offset + 1) == 0x75
    then Left "attachment data must not use unicode escapes"
    else do
      (_, next) <- decodeEscape bytes limit offset
      pure next

decodeUtf8Char :: BS.ByteString -> Int -> Int -> Either Text (Char, Int)
decodeUtf8Char bytes limit offset =
  let byte = BS.index bytes offset
      available = limit - offset
   in if byte < 0x80
        then Right (chr (fromIntegral byte), offset + 1)
        else if byte .&. 0xE0 == 0xC0 && available >= 2
          then let b1 = fromIntegral byte .&. 0x1F
                   b2 = fromIntegral (BS.index bytes (offset + 1)) .&. 0x3F
                in Right (chr (b1 `shiftL` 6 .|. b2), offset + 2)
          else if byte .&. 0xF0 == 0xE0 && available >= 3
            then let b1 = fromIntegral byte .&. 0x0F
                     b2 = fromIntegral (BS.index bytes (offset + 1)) .&. 0x3F
                     b3 = fromIntegral (BS.index bytes (offset + 2)) .&. 0x3F
                  in Right (chr (b1 `shiftL` 12 .|. b2 `shiftL` 6 .|. b3), offset + 3)
            else if byte .&. 0xF8 == 0xF0 && available >= 4
              then let b1 = fromIntegral byte .&. 0x07
                       b2 = fromIntegral (BS.index bytes (offset + 1)) .&. 0x3F
                       b3 = fromIntegral (BS.index bytes (offset + 2)) .&. 0x3F
                       b4 = fromIntegral (BS.index bytes (offset + 3)) .&. 0x3F
                    in Right (chr (b1 `shiftL` 18 .|. b2 `shiftL` 12 .|. b3 `shiftL` 6 .|. b4), offset + 4)
              else Left "invalid UTF-8 in JSON string"

parseHex4 :: BS.ByteString -> Int -> Int -> Either Text (Int, Int)
parseHex4 bytes limit offset =
  if offset + 4 > limit
    then Left "truncated unicode escape"
    else do
      values <- traverse hexValue [0 .. 3]
      let value = foldl (\acc digit -> acc * 16 + digit) 0 values
      pure (value, offset + 4)
  where
    hexValue index =
      let byte = BS.index bytes (offset + index)
          char = chr (fromIntegral byte)
       in if isHexDigit char
            then Right (hexDigitValue char)
            else Left "invalid unicode escape"

hexDigitValue :: Char -> Int
hexDigitValue char
  | char >= '0' && char <= '9' = ord char - ord '0'
  | char >= 'a' && char <= 'f' = 10 + ord char - ord 'a'
  | char >= 'A' && char <= 'F' = 10 + ord char - ord 'A'
  | otherwise = 0

scanNumber :: BS.ByteString -> Int -> Int -> Either Text Int
scanNumber bytes limit start = do
  afterSign <- if start < limit && BS.index bytes start == 0x2d then pure (start + 1) else pure start
  afterInteger <- scanInteger afterSign
  afterFraction <- if afterInteger < limit && BS.index bytes afterInteger == 0x2e then scanFraction (afterInteger + 1) else pure afterInteger
  if afterFraction < limit && (BS.index bytes afterFraction == 0x65 || BS.index bytes afterFraction == 0x45)
    then scanExponent (afterFraction + 1)
    else pure afterFraction
  where
    scanInteger offset
      | offset < limit && BS.index bytes offset == 0x30 = pure (offset + 1)
      | offset < limit && isDigitByte (BS.index bytes offset) = scanDigits offset
      | otherwise = Left "invalid JSON number"
    scanDigits offset =
      let next = advanceDigits offset
       in if next == offset then Left "invalid JSON number" else pure next
    scanFraction offset = do
      next <- scanDigits offset
      pure next
    scanExponent offset = do
      let afterSign = if offset < limit && (BS.index bytes offset == 0x2b || BS.index bytes offset == 0x2d) then offset + 1 else offset
      scanDigits afterSign
    advanceDigits offset =
      if offset < limit && isDigitByte (BS.index bytes offset)
        then advanceDigits (offset + 1)
        else offset

isDigitByte :: Word8 -> Bool
isDigitByte byte = byte >= 0x30 && byte <= 0x39
