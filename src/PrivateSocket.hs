module PrivateSocket
  ( ensurePrivate, privateDirectory, privateSocketPath, webhookSocket, existingWebhookSocket, withPrivateSocket
  ) where

import Control.Exception (bracket, onException)
import Control.Monad (unless)
import Data.Char (isAlphaNum, isAscii)
import qualified Network.Socket as Socket
import System.Directory (canonicalizePath, removeFile)
import System.FilePath (isAbsolute, takeDirectory, takeFileName, (</>))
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

newtype SocketPath = SocketPath FilePath

privateDirectory :: FilePath -> IO FilePath
privateDirectory path = do
  directory <- canonicalizePath path
  Posix.getFileStatus directory >>= ensurePrivate "Private directory" Posix.isDirectory
  owner <- getEffectiveUserID
  checkAncestors owner (takeDirectory directory)
  pure directory

privateSocketPath :: FilePath -> IO SocketPath
privateSocketPath path = do
  directory <- privateDirectory (takeDirectory path)
  pure (SocketPath (directory </> takeFileName path))

-- A webhook socket also has to survive curl's proxy URL parser unchanged.
webhookSocket :: FilePath -> IO SocketPath
webhookSocket path = do
  unless (isAbsolute path && length path < 104 && all safe path) (fail "Invalid webhook socket path")
  checked@(SocketPath canonical) <- privateSocketPath path
  unless (canonical == path) (fail "Non-canonical webhook socket path")
  pure checked
  where safe c = isAscii c && (isAlphaNum c || c `elem` ("/._-" :: String))

existingWebhookSocket :: FilePath -> IO FilePath
existingWebhookSocket path = do
  SocketPath name <- webhookSocket path
  Posix.getSymbolicLinkStatus name >>= ensurePrivate "Webhook egress socket" Posix.isSocket
  pure name

withPrivateSocket :: SocketPath -> (Socket.Socket -> IO a) -> IO a
withPrivateSocket (SocketPath socketPath) run = do
  let bind = do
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
