{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.Base64
  ( base64Encode
  ) where

import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import qualified Data.ByteString as BS
import Data.Char (chr)
import Data.Text (Text)
import qualified Data.Text as T

-- | Encode bytes as standard base64 text (RFC 4648 alphabet with padding).
base64Encode :: BS.ByteString -> Text
base64Encode = T.pack . encodeBytes . map fromIntegral . BS.unpack
  where
    encodeBytes :: [Int] -> String
    encodeBytes [] = []
    encodeBytes [a] =
      [ base64Char (a `shiftR` 2)
      , base64Char ((a .&. 3) `shiftL` 4)
      , '='
      , '='
      ]
    encodeBytes [a, b] =
      [ base64Char (a `shiftR` 2)
      , base64Char (((a .&. 3) `shiftL` 4) .|. (b `shiftR` 4))
      , base64Char ((b .&. 15) `shiftL` 2)
      , '='
      ]
    encodeBytes (a : b : c : rest) =
      base64Char (a `shiftR` 2)
        : base64Char (((a .&. 3) `shiftL` 4) .|. (b `shiftR` 4))
        : base64Char (((b .&. 15) `shiftL` 2) .|. (c `shiftR` 6))
        : base64Char (c .&. 63)
        : encodeBytes rest

    base64Char :: Int -> Char
    base64Char value
      | value < 26 = chr (65 + value)
      | value < 52 = chr (97 + value - 26)
      | value < 62 = chr (48 + value - 52)
      | value == 62 = '+'
      | otherwise = '/'
