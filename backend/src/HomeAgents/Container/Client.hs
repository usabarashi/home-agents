{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.Container.Client
  ( sendContainerRequest
  ) where

import Control.Exception (IOException, bracket, try)
import Data.Aeson (eitherDecodeStrict', encode)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import HomeAgents.Container
import Network.Socket
import qualified Network.Socket.ByteString as NSB

sendContainerRequest :: FilePath -> ContainerRequest -> IO (Either String ContainerResponse)
sendContainerRequest path request =
  case encodeContainerRequest request of
    Left err -> pure (Left err)
    Right value -> do
      result <- try (bracket (socket AF_UNIX Stream defaultProtocol) close $ \connection -> do
        connect connection (SockAddrUnix path)
        NSB.sendAll connection (BL.toStrict (encode value) <> "\n")
        collect connection BS.empty) :: IO (Either IOException BS.ByteString)
      pure $ case result of
        Left err -> Left (show err)
        Right body -> eitherDecodeStrict' body >>= decodeContainerResponse

collect :: Socket -> BS.ByteString -> IO BS.ByteString
collect connection accumulated
  | BS.length accumulated > 65536 = ioError (userError "container helper response too large")
  | otherwise = do
      chunk <- NSB.recv connection 4096
      if BS.null chunk
        then pure accumulated
        else
          let combined = accumulated <> chunk
           in case BS.elemIndex 10 combined of
                Just index -> pure (BS.take index combined)
                Nothing -> collect connection combined
