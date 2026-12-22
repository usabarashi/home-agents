{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.SafeDelete
  ( deleteTreeAt
  , deleteFileAt
  ) where

import Control.Exception (IOException, bracket, mask, onException, try)
import qualified Data.ByteString as BS
import Foreign.C (CInt (..), CString)
import Foreign.C.Error (Errno (..), eLOOP, eNOENT, eNOTDIR, throwErrnoIfMinus1_)
import System.Info (os)
import GHC.IO.Exception (ioe_errno)
import HomeAgents.MountId (MountId, mountIdAt, sameMount)
import System.IO.Error (isDoesNotExistError)
import System.Posix.ByteString.FilePath (RawFilePath)
import System.Posix.Directory.ByteString (DirStream, closeDirStream, readDirStreamMaybe)
import System.Posix.Directory.Fd (unsafeOpenDirStreamFd)
import System.Posix.Files (FileStatus, deviceID, getFdStatus, isDirectory)
import System.Posix.IO.ByteString (OpenFileFlags (cloexec, directory, nofollow, nonBlock), OpenMode (ReadOnly), closeFd, defaultFileFlags, openFdAt)
import System.Posix.Types (DeviceID, Fd (..))

foreign import ccall unsafe "unlinkat" c_unlinkat :: CInt -> CString -> CInt -> IO CInt

deleteTreeAt :: Fd -> RawFilePath -> IO (Either String ())
deleteTreeAt parent name
  | not (validEntryName name) = pure (Left "unsafe_path")
  | otherwise = deleteTreeEntry parent name

deleteFileAt :: Fd -> RawFilePath -> IO (Either String ())
deleteFileAt parent name
  | not (validEntryName name) = pure (Left "unsafe_path")
  | otherwise = unlinkAt parent name 0

deleteTreeEntry :: Fd -> RawFilePath -> IO (Either String ())
deleteTreeEntry parent name = mask $ \restore -> do
  parentStatus <- try (getFdStatus parent) :: IO (Either IOException FileStatus)
  case parentStatus of
    Left _ -> pure (Left "delete_failed")
    Right parentInfo -> do
      opened <- try (openFdAt (Just parent) name ReadOnly fileFlags) :: IO (Either IOException Fd)
      case opened of
        Left err
          | isDoesNotExistError err -> pure (Right ())
          | otherwise -> pure (Left "delete_failed")
        Right targetFd -> do
          targetStatus <- try (getFdStatus targetFd) :: IO (Either IOException FileStatus)
          case targetStatus of
            Left _ -> closeFd targetFd >> pure (Left "delete_failed")
            Right info
              | not (isDirectory info) -> closeFd targetFd >> pure (Left "unsafe_file_type")
              | deviceID info /= deviceID parentInfo -> closeFd targetFd >> pure (Left "mount_boundary")
              | otherwise -> do
                  parentMount <- mountIdAt parent `onException` closeFd targetFd
                  targetMount <- mountIdAt targetFd `onException` closeFd targetFd
                  case (parentMount, targetMount) of
                    (Left _, _) -> closeFd targetFd >> pure (Left "delete_failed")
                    (_, Left _) -> closeFd targetFd >> pure (Left "delete_failed")
                    (Right parentId, Right targetId)
                      | not (sameMount parentId targetId) -> closeFd targetFd >> pure (Left "mount_boundary")
                      | otherwise -> do
                          result <- try (withDirectoryStream restore targetFd (deleteContents targetFd (deviceID info) targetId)) :: IO (Either IOException (Either String ()))
                          case result of
                            Left _ -> pure (Left "delete_failed")
                            Right (Left reason) -> pure (Left reason)
                            Right (Right ()) -> unlinkAt parent name removeDirectoryFlag

withDirectoryStream :: (IO a -> IO a) -> Fd -> (DirStream -> IO a) -> IO a
withDirectoryStream restore fd action =
  bracket
    (unsafeOpenDirStreamFd fd)
    closeDirStream
    (restore . action)

deleteContents :: Fd -> DeviceID -> Maybe MountId -> DirStream -> IO (Either String ())
deleteContents parent device mount stream = do
  names <- readNames stream []
  go names
  where
    go [] = pure (Right ())
    go (name : rest) = do
      deleted <- deleteEntryAt parent device mount name
      case deleted of
        Left reason -> pure (Left reason)
        Right () -> go rest

readNames :: DirStream -> [RawFilePath] -> IO [RawFilePath]
readNames stream names = do
  entry <- readDirStreamMaybe stream
  case entry of
    Nothing -> pure (reverse names)
    Just name
      | name == "." || name == ".." -> readNames stream names
      | otherwise -> readNames stream (name : names)

deleteEntryAt :: Fd -> DeviceID -> Maybe MountId -> RawFilePath -> IO (Either String ())
deleteEntryAt parent device mount name = mask $ \restore -> do
  opened <- try (openFdAt (Just parent) name ReadOnly directoryFlags) :: IO (Either IOException Fd)
  case opened of
    Left err
      | errnoIs eNOENT err -> pure (Right ())
      | nonDirectoryEntry err -> removeFileAt parent name
      | otherwise -> pure (Left "delete_failed")
    Right fd -> do
      statusResult <- try (getFdStatus fd) :: IO (Either IOException FileStatus)
      case statusResult of
        Left _ -> closeFd fd >> pure (Left "delete_failed")
        Right status
          | deviceID status /= device -> closeFd fd >> pure (Left "mount_boundary")
          | otherwise -> do
              childMount <- mountIdAt fd `onException` closeFd fd
              case childMount of
                Left _ -> closeFd fd >> pure (Left "delete_failed")
                Right childId
                  | not (sameMount mount childId) -> closeFd fd >> pure (Left "mount_boundary")
                  | otherwise -> do
                      contents <- withDirectoryStream restore fd (deleteContents fd device childId)
                      case contents of
                        Left reason -> pure (Left reason)
                        Right () -> removeDirectoryAt parent name


nonDirectoryEntry :: IOException -> Bool
nonDirectoryEntry err = errnoIs eNOTDIR err || errnoIs eLOOP err

errnoIs :: Errno -> IOException -> Bool
errnoIs expected err =
  case ioe_errno err of
    Just code -> code == errnoCode expected
    Nothing -> False

errnoCode :: Errno -> CInt
errnoCode (Errno code) = code

removeFileAt :: Fd -> RawFilePath -> IO (Either String ())
removeFileAt parent name = unlinkAt parent name 0

removeDirectoryAt :: Fd -> RawFilePath -> IO (Either String ())
removeDirectoryAt parent name = unlinkAt parent name removeDirectoryFlag

unlinkAt :: Fd -> RawFilePath -> CInt -> IO (Either String ())
unlinkAt parent name flags = do
  result <- try (BS.useAsCString name (\path -> throwErrnoIfMinus1_ "unlinkat" (c_unlinkat (fdNumber parent) path flags))) :: IO (Either IOException ())
  pure $ case result of
    Right () -> Right ()
    Left err
      | isDoesNotExistError err -> Right ()
      | otherwise -> Left "delete_failed"

validEntryName :: RawFilePath -> Bool
validEntryName name =
  not (BS.null name)
    && name /= "."
    && name /= ".."
    && not (BS.elem 47 name)
    && not (BS.elem 0 name)

removeDirectoryFlag :: CInt
removeDirectoryFlag = if os == "darwin" then 0x80 else 0x200

fdNumber :: Fd -> CInt
fdNumber (Fd fd) = fd

fileFlags :: OpenFileFlags
fileFlags = defaultFileFlags {nofollow = True, cloexec = True, nonBlock = True}

directoryFlags :: OpenFileFlags
directoryFlags = defaultFileFlags {directory = True, nofollow = True, cloexec = True, nonBlock = True}
