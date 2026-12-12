module McpHttp (Http (..), HttpEndpoint (..), runHttp, ensurePrivate, checkAncestors, privateSocketPath, withPrivateSocket) where

import Config (Loopback, Port, bindAddress, portNumber)
import Control.Concurrent.STM
import Control.Exception (bracket, onException)
import Control.Monad (guard, unless, void)
import Crypto.Hash (Digest, SHA256, hash)
import qualified Data.ByteArray as BA
import qualified Data.ByteArray.Encoding as BE
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as B8
import qualified Data.ByteString.Lazy as BL
import Data.Char (isAlphaNum, isAscii)
import Data.String (fromString)
import Data.Text (Text)
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import MCP.Runtime (Owner (..))
import Network.HTTP.Types
import qualified Network.Socket as Socket
import qualified Network.Wai as Wai
import qualified Network.Wai.Handler.Warp as Warp
import Network.Wai.Middleware.RequestSizeLimit
  (defaultRequestSizeLimitSettings, requestSizeLimitMiddleware, setMaxLengthForRequest, setOnLengthExceeded)
import System.Directory (canonicalizePath, removeFile)
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.IO (hClose)
import System.IO.Error (catchIOError, isDoesNotExistError)
import qualified System.Posix.Files as Posix
import qualified System.Posix.IO as PosixIO
import System.Posix.Signals (Handler (CatchOnce), installHandler, sigTERM)
import System.Posix.Types (UserID)
import System.Posix.User (getEffectiveUserID)

data HttpEndpoint = Unix FilePath | LoopbackTCP Loopback Port FilePath
data Http = Http HttpEndpoint [Text]

runHttp :: Http -> (Owner -> (Wai.Request -> Maybe Owner) -> (Wai.Application -> IO ()) -> IO ()) -> IO ()
runHttp (Http endpoint origins) build = do
  active <- newTVarIO (0 :: Int)
  let warp = Warp.setInstallShutdownHandler (\stop -> void (installHandler sigTERM (CatchOnce stop) Nothing))
           $ Warp.setGracefulShutdownTimeout (Just 5)
           $ Warp.setMaximumBodyFlush (Just 0) Warp.defaultSettings
      bodyLimit = requestSizeLimitMiddleware $
        setOnLengthExceeded (\_ _ _ reply -> sendError reply status413 "MCP request exceeds the body limit") $
        setMaxLengthForRequest (const (pure (Just (1024 * 1024)))) defaultRequestSizeLimitSettings
      serve owner auth hosts run = build owner auth $ \app ->
        run (checkHost hosts (checkOrigin origins (bodyLimit (admit active app))))
  case endpoint of
    Unix path ->
      let owner = Owner "unix-owner" in serve owner (const (Just owner)) ["localhost"] (\app ->
        withPrivateSocket path (\socket -> Warp.runSettingsSocket warp socket app))
    LoopbackTCP address listenPort tokenFile -> do
      (owner, auth) <- tokenAuth <$> readToken tokenFile
      let n = portNumber listenPort
          host = bindAddress address
          listener = Warp.setPort n (Warp.setHost (fromString host) warp)
          suffix = B8.pack (':' : show n)
          accepted = ["localhost", "127.0.0.1", "[::1]"]
      serve owner auth (accepted ++ map (<> suffix) accepted) (Warp.runSettings listener)

readToken :: FilePath -> IO BS.ByteString
readToken path = bracket open hClose $ \handle -> do
  raw <- BS.hGet handle 4097
  let secret = B8.dropWhileEnd (`elem` ['\n','\r']) raw
      valid c = isAscii c && (isAlphaNum c || c `elem` ("-._~+/" :: String))
  unless (BS.length raw <= 4096 && BS.length secret >= 32 && B8.all valid secret) $
    fail "Expected a random bearer token of at least 32 characters in the token file"
  pure secret
  where
    open = do
      fd <- PosixIO.openFd path PosixIO.ReadOnly PosixIO.defaultFileFlags {PosixIO.nonBlock = True}
      (do
          info <- Posix.getFdStatus fd
          ensurePrivate "Bearer token file" Posix.isRegularFile info
          PosixIO.fdToHandle fd
        ) `onException` PosixIO.closeFd fd

tokenAuth :: BS.ByteString -> (Owner, Wai.Request -> Maybe Owner)
tokenAuth secret = (owner, authorize)
  where
    expected = hash secret :: Digest SHA256
    owner = Owner ("bearer:" <> decodeUtf8 (BE.convertToBase BE.Base16 expected))
    authorize req = do
      [authorization] <- pure [v | (k, v) <- Wai.requestHeaders req, k == hAuthorization]
      presented <- BS.stripPrefix "Bearer " authorization
      guard (BA.constEq expected (hash presented :: Digest SHA256))
      pure owner

checkOrigin :: [Text] -> Wai.Middleware
checkOrigin origins app req reply =
  case [v | (k, v) <- Wai.requestHeaders req, k == "Origin"] of
    [] -> app req reply
    [origin] | origin `elem` map encodeUtf8 origins -> app req reply
    _ -> sendError reply status403 "Invalid Origin"

ensurePrivate :: String -> (Posix.FileStatus -> Bool) -> Posix.FileStatus -> IO ()
ensurePrivate label kind info = do
  owner <- getEffectiveUserID
  unless (kind info && Posix.fileOwner info == owner &&
    Posix.intersectFileModes (Posix.fileMode info)
      (Posix.unionFileModes Posix.groupModes Posix.otherModes) == Posix.nullFileMode) $
    fail (label <> " must belong to the server user and disallow group and other access")

privateSocketPath :: FilePath -> IO FilePath
privateSocketPath path = do
  directory <- canonicalizePath (takeDirectory path)
  Posix.getFileStatus directory >>= ensurePrivate "Socket directory" Posix.isDirectory
  owner <- getEffectiveUserID
  checkAncestors owner (takeDirectory directory)
  pure (directory </> takeFileName path)

withPrivateSocket :: FilePath -> (Socket.Socket -> IO a) -> IO a
withPrivateSocket path run = do
  socketPath <- privateSocketPath path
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
    fail "MCP socket ancestors must prevent other users from replacing the private directory"
  let parent = takeDirectory directory
  unless (parent == directory) (checkAncestors owner parent)

checkHost :: [BS.ByteString] -> Wai.Middleware
checkHost accepted app req reply
  | [value] <- [v | (k, v) <- Wai.requestHeaders req, k == hHost], value `elem` accepted = app req reply
  | otherwise = sendError reply status400 "Invalid Host header"

-- QSem waits when full. Ingress needs an atomic, nonblocking admission
-- decision so it never queues unbounded waiting HTTP handlers.
admit :: TVar Int -> Wai.Middleware
admit active app req reply =
  bracket acquire release $ \admitted ->
    if admitted then app req reply else sendError reply status503 "Too many HTTP requests"
  where
    acquire = atomically $ do
      n <- readTVar active
      if n >= 64 then pure False else writeTVar active (n + 1) >> pure True
    release admitted = if admitted then atomically (modifyTVar' active (subtract 1)) else pure ()

sendError :: (Wai.Response -> IO a) -> Status -> BL.ByteString -> IO a
sendError reply status message =
  reply (Wai.responseLBS status [(hContentType,"text/plain")] message)
