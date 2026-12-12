module MCP.EventStore (withStore, writeStore, stateIO, captureOriginOnce) where

import Control.Exception (IOException, bracket, catch, mask_, onException, try)
import Control.Monad (unless)
import Data.Aeson
import qualified Data.ByteString.Lazy as BL
import Data.Time.Clock.POSIX (getPOSIXTime)
import PrivateSocket (ensurePrivate, privateDirectory)
import System.Directory (removeFile, renameFile)
import System.FilePath ((</>), takeDirectory)
import System.IO (SeekMode (AbsoluteSeek), hClose, hFlush)
import System.IO.Error (catchIOError, isDoesNotExistError)
import System.IO.Temp (openBinaryTempFile)
import qualified System.Posix.Files as Files
import System.Posix.IO
import System.Posix.Unistd (fileSynchronise)

-- Filesystem exceptions can carry paths or other implementation details.
stateIO :: IO a -> IO a
stateIO action = action `catch` \(_ :: IOException) -> fail "Events persistence failed"

withStore :: FromJSON a => FilePath -> a -> (FilePath -> a -> IO b) -> IO b
withStore "" _ _ = fail "Events state directory must not be empty"
withStore path empty use = do
  directory <- stateIO (privateDirectory path)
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

-- The operator creates an empty, private file. Under the store's writer
-- lock, atomically replace it with the origin alone. Never follow links.
captureOriginOnce :: FilePath -> String -> IO Bool
captureOriginOnce path host = do
  let marker = takeDirectory path </> "callback-origin.once"
  info <- catchIOError (Just <$> Files.getSymbolicLinkStatus marker) $ \err ->
    if isDoesNotExistError err then pure Nothing else ioError err
  case info of
    Nothing -> pure False
    Just st -> do
      ensurePrivate "Callback diagnostic" Files.isRegularFile st
      unless (Files.linkCount st == 1) (fail "Unsafe callback diagnostic")
      age <- subtract (Files.modificationTimeHiRes st) <$> getPOSIXTime
      if Files.fileSize st /= 0 || age >= 90 then pure False else do
        unless (age >= 0) (fail "Invalid callback diagnostic time")
        writeStore marker ("https://" ++ host ++ ":443") >>= either ioError pure
        pure True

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
