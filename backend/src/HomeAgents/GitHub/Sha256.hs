{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.GitHub.Sha256
  ( sha256Bytes
  , sha256Hex
  ) where

import Data.Bits (Bits (complement, rotateR, shiftL, shiftR, xor), (.&.), (.|.))
import Data.Char (intToDigit)
import qualified Data.ByteString as BS
import Data.Word (Word32, Word64, Word8)

sha256Hex :: BS.ByteString -> String
sha256Hex = concatMap hexByte . BS.unpack . sha256Bytes
  where
    hexByte byte =
      [ intToDigit (fromIntegral (byte `shiftR` 4))
      , intToDigit (fromIntegral (byte .&. 15))
      ]

sha256Bytes :: BS.ByteString -> BS.ByteString
sha256Bytes input =
  let messageLength = BS.length input
      bitLength = fromIntegral messageLength * 8 :: Word64
      paddingLength = (56 - ((messageLength + 1) `mod` 64)) `mod` 64
      padded =
        input
          <> BS.singleton 0x80
          <> BS.replicate paddingLength 0
          <> BS.pack (map fromIntegral (word64Bytes bitLength))
      blocks = chunksOf 64 padded
      (h0, h1, h2, h3, h4, h5, h6, h7) = foldl compress initial blocks
   in BS.pack (concatMap (map fromIntegral . word32Bytes) [h0, h1, h2, h3, h4, h5, h6, h7])

initial :: (Word32, Word32, Word32, Word32, Word32, Word32, Word32, Word32)
initial =
  ( 0x6a09e667
  , 0xbb67ae85
  , 0x3c6ef372
  , 0xa54ff53a
  , 0x510e527f
  , 0x9b05688c
  , 0x1f83d9ab
  , 0x5be0cd19
  )

compress ::
  (Word32, Word32, Word32, Word32, Word32, Word32, Word32, Word32) ->
  BS.ByteString ->
  (Word32, Word32, Word32, Word32, Word32, Word32, Word32, Word32)
compress state block =
  let words0 = map (beWord32 . BS.unpack) (chunksOf 4 block)
      schedule = take 64 (words0 ++ drop 16 (expand 64 words0))
      (a, b, c, d, e, f, g, h) = foldl roundStep state (zip roundConstants schedule)
      (s0, s1, s2, s3, s4, s5, s6, s7) = state
   in (s0 + a, s1 + b, s2 + c, s3 + d, s4 + e, s5 + f, s6 + g, s7 + h)
  where
    expand count values
      | length values >= count = take count values
      | otherwise =
          let w = values
              i = length w
              value =
                let w15 = w !! (i - 15)
                    w2 = w !! (i - 2)
                    w16 = w !! (i - 16)
                    w7 = w !! (i - 7)
                 in smallSigma1 w2 + w7 + smallSigma0 w15 + w16
           in expand count (w ++ [value])
    roundStep (a, b, c, d, e, f, g, h) (constant, w) =
      let s1 = bigSigma1 e
          ch = (e .&. f) `xor` (complement e .&. g)
          temp1 = h + s1 + ch + constant + w
          s0 = bigSigma0 a
          maj = (a .&. b) `xor` (a .&. c) `xor` (b .&. c)
          temp2 = s0 + maj
       in (temp1 + temp2, a, b, c, d + temp1, e, f, g)
    smallSigma0 x = rotateR x 7 `xor` rotateR x 18 `xor` (x `shiftR` 3)
    smallSigma1 x = rotateR x 17 `xor` rotateR x 19 `xor` (x `shiftR` 10)
    bigSigma0 x = rotateR x 2 `xor` rotateR x 13 `xor` rotateR x 22
    bigSigma1 x = rotateR x 6 `xor` rotateR x 11 `xor` rotateR x 25

beWord32 :: [Word8] -> Word32
beWord32 values =
  case values of
    [a, b, c, d] ->
      fromIntegral a `shiftL` 24
        .|. fromIntegral b `shiftL` 16
        .|. fromIntegral c `shiftL` 8
        .|. fromIntegral d
    _ -> 0

word32Bytes :: Word32 -> [Word8]
word32Bytes value =
  [ fromIntegral (value `shiftR` 24)
  , fromIntegral (value `shiftR` 16)
  , fromIntegral (value `shiftR` 8)
  , fromIntegral value
  ]

word64Bytes :: Word64 -> [Word8]
word64Bytes value =
  [ fromIntegral (value `shiftR` 56)
  , fromIntegral (value `shiftR` 48)
  , fromIntegral (value `shiftR` 40)
  , fromIntegral (value `shiftR` 32)
  , fromIntegral (value `shiftR` 24)
  , fromIntegral (value `shiftR` 16)
  , fromIntegral (value `shiftR` 8)
  , fromIntegral value
  ]

chunksOf :: Int -> BS.ByteString -> [BS.ByteString]
chunksOf size bytes
  | BS.null bytes = []
  | otherwise =
      let (chunk, rest) = BS.splitAt size bytes
       in chunk : chunksOf size rest

roundConstants :: [Word32]
roundConstants =
  [ 0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5
  , 0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3, 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174
  , 0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc, 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da
  , 0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7, 0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967
  , 0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13, 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85
  , 0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3, 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070
  , 0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3
  , 0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208, 0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2
  ]
