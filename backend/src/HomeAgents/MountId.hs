{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.MountId
  ( MountId (..)
  , mountIdAt
  , parseMountId
  , sameMount
  ) where

import Control.Exception (IOException, try)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Word (Word8)
import System.Info (os)
import System.Posix.Types (Fd (..))

newtype MountId = MountId BS.ByteString
  deriving (Eq, Show)

mountIdAt :: Fd -> IO (Either String (Maybe MountId))
mountIdAt fd
  | os /= "linux" = pure (Right Nothing)
  | otherwise = do
      result <- try (BS.readFile (fdInfoPath fd)) :: IO (Either IOException BS.ByteString)
      pure $ case result of
        Left _ -> Left "delete_failed"
        Right content -> maybe (Left "delete_failed") (Right . Just) (parseMountId content)

parseMountId :: BS.ByteString -> Maybe MountId
parseMountId content =
  case [value | line <- BS8.lines content, Just value <- [stripPrefix "mnt_id:" line]] of
    (value : _) | not (BS.null value) && BS.all isAsciiDigit value -> Just (MountId value)
    _ -> Nothing

sameMount :: Maybe MountId -> Maybe MountId -> Bool
sameMount (Just left) (Just right) = left == right
sameMount Nothing Nothing = os /= "linux"
sameMount _ _ = False

stripPrefix :: BS.ByteString -> BS.ByteString -> Maybe BS.ByteString
stripPrefix prefix value
  | prefix `BS.isPrefixOf` value = Just (BS8.dropWhile isSpace (BS.drop (BS.length prefix) value))
  | otherwise = Nothing
  where
    isSpace c = c == ' ' || c == '\t'

isAsciiDigit :: Word8 -> Bool
isAsciiDigit c = c >= 48 && c <= 57

fdInfoPath :: Fd -> FilePath
fdInfoPath (Fd fd) = "/proc/self/fdinfo/" <> show fd
