module PrivateSocket
  ( ensurePrivate, privateDirectory, withPrivateSocket
  ) where

import Control.Exception (bracket, onException)
import Control.Monad (unless)
import qualified Network.Socket as Socket
import System.Directory (canonicalizePath, removeFile)
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.IO.Error (catchIOError, isDoesNotExistError)
import qualified System.Posix.Files as Posix
import System.Posix.Types (UserID)
import System.Posix.User (getEffectiveUserID)

ensurePrivate :: String -> (Posix.FileStatus -> Bool) -> Posix.FileStatus -> IO ()
ensurePrivate label kind info = do
  owner <- getEffectiveUserID
  unless (kind info && Posix.fileOwner info == owner &&
    Posix.intersectFileModes (Posix.fileMode info)
      (Posix.unionFileModes Posix.groupModes Posix.otherModes) == Posix.nullFileMode) $
    fail (label <> " must belong to the server user and disallow group and other access")

privateDirectory :: FilePath -> IO FilePath
privateDirectory path = do
  directory <- canonicalizePath path
  Posix.getFileStatus directory >>= ensurePrivate "Private directory" Posix.isDirectory
  owner <- getEffectiveUserID
  checkAncestors owner (takeDirectory directory)
  pure directory

withPrivateSocket :: FilePath -> (Socket.Socket -> IO a) -> IO a
withPrivateSocket path run = do
  directory <- privateDirectory (takeDirectory path)
  let socketPath = directory </> takeFileName path
      bind = do
        socket <- Socket.socket Socket.AF_UNIX Socket.Stream Socket.defaultProtocol
        (do
            Socket.bind socket (Socket.SockAddrUnix socketPath)
            info <- Posix.getSymbolicLinkStatus socketPath
            pure (socket, fileIdentity info)
          ) `onException` Socket.close socket
      release (socket, identity) = do
        Socket.close socket
        catchIOError
          (do
              info <- Posix.getSymbolicLinkStatus socketPath
              if fileIdentity info == identity then removeFile socketPath else pure ()
          ) $ \err -> unless (isDoesNotExistError err) (ioError err)
  bracket bind release $ \(socket, _) -> do
    Posix.setFileMode socketPath (Posix.unionFileModes Posix.ownerReadMode Posix.ownerWriteMode)
    Socket.listen socket 32
    run socket
  where
    fileIdentity info = (Posix.deviceID info, Posix.fileID info)

checkAncestors :: UserID -> FilePath -> IO ()
checkAncestors owner directory = do
  info <- Posix.getFileStatus directory
  let mode = Posix.fileMode info
      sharedWrite = Posix.intersectFileModes mode
        (Posix.unionFileModes Posix.groupWriteMode Posix.otherWriteMode)
      sticky = Posix.intersectFileModes mode 0o1000 /= Posix.nullFileMode
  unless (Posix.fileOwner info `elem` [0, owner] && (sharedWrite == Posix.nullFileMode || sticky)) $
    fail "Directory ancestors must prevent other users from replacing the private directory"
  let parent = takeDirectory directory
  unless (parent == directory) (checkAncestors owner parent)
