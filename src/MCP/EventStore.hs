module MCP.EventStore (withStore, writeStore, stateIO) where

import Control.Exception (IOException, bracket, catch, mask_, onException, try)
import Control.Monad (unless)
import Data.Aeson
import qualified Data.ByteString.Lazy as BL
import McpHttp (checkAncestors, ensurePrivate)
import System.Directory (canonicalizePath, removeFile, renameFile)
import System.FilePath ((</>), takeDirectory)
import System.IO (SeekMode (AbsoluteSeek), hClose, hFlush)
import System.IO.Error (catchIOError, isDoesNotExistError)
import System.IO.Temp (openBinaryTempFile)
import qualified System.Posix.Files as Files
import System.Posix.IO
import System.Posix.Unistd (fileSynchronise)
import System.Posix.User (getEffectiveUserID)

withStore :: FromJSON a => FilePath -> a -> (FilePath -> a -> IO b) -> IO b
-- Filesystem exceptions can carry paths or other implementation details.
stateIO :: IO a -> IO a
stateIO action = action `catch` \(_ :: IOException) -> fail "Events persistence failed"

withStore path empty use = do
  directory <- stateIO $ do
    directory <- canonicalizePath path
    Files.getFileStatus directory >>= ensurePrivate "Event state directory" Files.isDirectory
    owner <- getEffectiveUserID
    checkAncestors owner (takeDirectory directory)
    pure directory
  let lockPath = directory </> "events.lock"
      statePath = directory </> "events.json"
  bracket (stateIO (openFd lockPath ReadWrite defaultFileFlags {creat = Just 0o600, nofollow = True})) (stateIO . closeFd) $ \fd -> do
    state <- stateIO $ do
      Files.getFdStatus fd >>= ensurePrivate "Event state lock" Files.isRegularFile
      setLock fd (WriteLock, AbsoluteSeek, 0, 0)
      catchIOError
        (do
            info <- Files.getSymbolicLinkStatus statePath
            ensurePrivate "Event state" Files.isRegularFile info
            unless (Files.fileSize info <= 8388608) (fail "Events state exceeds the storage limit")
            bytes <- BL.readFile statePath
            either (const (fail "Unable to decode event state file")) pure (eitherDecode bytes)
        ) $ \e -> if isDoesNotExistError e then pure empty else ioError e
    use statePath state

writeStore :: ToJSON a => FilePath -> a -> IO (Either IOException ())
writeStore path state = mask_ $ do
  let directory = takeDirectory path
  (temp, handle) <- openBinaryTempFile directory ".events.tmp"
  (do
      Files.setFileMode temp 0o600
      BL.hPut handle (encode state)
      hFlush handle
      fd <- handleToFd handle
      bracket (pure fd) closeFd fileSynchronise
      bracket (openFd directory ReadOnly defaultFileFlags) closeFd $ \directoryFd -> do
        renameFile temp path
        -- Report a failed sync after the caller has accounted for the rename.
        try (fileSynchronise directoryFd)
    ) `onException` (catchIOError (hClose handle) (const (pure ())) >> catchIOError (removeFile temp) (const (pure ())))
