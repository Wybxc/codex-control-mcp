module Mcp (Http (..), HttpEndpoint (..), serveStdio, serveHttp) where

import Config
import Control.Concurrent.STM
import Control.Exception (Exception, bracket, catch, onException, throwIO)
import Control.Monad (guard, unless, void)
import Crypto.Hash (Digest, SHA256, hash)
import Data.Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteArray as BA
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as B8
import qualified Data.ByteString.Lazy as BL
import Data.IORef
import qualified Data.Map.Strict as Map
import Data.String (fromString)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import qualified Bridge
import Daemon (Discovery)
import qualified MCP.Server as MCP
import Network.HTTP.Types
import qualified Network.Socket as Socket
import qualified Network.Wai as Wai
import qualified Network.Wai.Handler.Warp as Warp
import Rpc (Delivery (..), RpcFailure (..))
import Schema (Tool (..), inputSchema)
import System.Directory (canonicalizePath, removeFile)
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.IO (hClose)
import qualified System.Posix.Files as Posix
import qualified System.Posix.IO as PosixIO
import System.Posix.User (getEffectiveUserID)
import System.Posix.Signals (Handler (CatchOnce), installHandler, sigTERM)
import System.IO.Error (catchIOError, isDoesNotExistError)
import ToolPolicy (Policy)

data HttpEndpoint = Unix FilePath | LoopbackTCP Loopback Port FilePath
data Http = Http HttpEndpoint [Text]

serveStdio :: Discovery -> Policy -> Duration -> IO ()
serveStdio settings policy duration = do
  (notifier, source) <- MCP.newMcpNotifier
  Bridge.withBridge settings policy (MCP.notifyToolsListChanged notifier) $ \bridge ->
    MCP.runMcpServerStdioWithConfig
      MCP.defaultStdioConfig { MCP.stdioNotifications = Just source }
      serverInfo (handlers duration bridge)

serveHttp :: Discovery -> Policy -> Duration -> Http -> IO ()
serveHttp settings policy duration (Http endpoint origins) = do
  (notifier, source) <- MCP.newMcpNotifier
  limit <- newTVarIO (0 :: Int)
  let config = MCP.defaultHttpConfig
        { MCP.httpAllowedOrigins = Just origins
        , MCP.httpNotifications = Just source
        }
      warp = Warp.setInstallShutdownHandler (\stop -> void (installHandler sigTERM (CatchOnce stop) Nothing))
           $ Warp.setGracefulShutdownTimeout (Just 5)
           $ Warp.setMaximumBodyFlush (Just 0) Warp.defaultSettings
      serveWith opts hosts run =
        Bridge.withBridge settings policy (MCP.notifyToolsListChanged notifier) $ \bridge -> do
          app <- MCP.mcpApplication opts serverInfo (handlers duration bridge)
          run (checkHost hosts (boundedHttp limit app))
  case endpoint of
    Unix path ->
      serveWith config ["localhost"] (\app ->
        withHttpSocket path (\socket -> Warp.runSettingsSocket warp socket app))
    LoopbackTCP address listenPort tokenFile -> do
      auth <- tokenAuth <$> readToken tokenFile
      let n = portNumber listenPort
          host = bindAddress address
          listener = Warp.setPort n (Warp.setHost (fromString host) warp)
          suffix = B8.pack (':' : show n)
          accepted = ["localhost", "127.0.0.1", "[::1]"]
      serveWith config {MCP.httpAuthorize = Just auth}
        (accepted ++ map (<> suffix) accepted) (Warp.runSettings listener)

readToken :: FilePath -> IO BS.ByteString
readToken path = bracket open hClose $ \handle -> do
  raw <- BS.hGet handle 4097
  let secret = B8.dropWhileEnd (`elem` ['\n','\r']) raw
      valid c = c >= 'a' && c <= 'z' || c >= 'A' && c <= 'Z' || c >= '0' && c <= '9' || c `elem` ("-._~+/" :: String)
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

tokenAuth :: BS.ByteString -> Maybe Text -> IO (Maybe Value)
tokenAuth secret = authenticate
  where
    expected = hash secret :: Digest SHA256
    authenticate candidate = pure $ do
      presented <- candidate
      let received = hash (encodeUtf8 presented) :: Digest SHA256
      guard (BA.constEq expected received)
      pure (String "bridge-owner")

ensurePrivate :: String -> (Posix.FileStatus -> Bool) -> Posix.FileStatus -> IO ()
ensurePrivate label kind info = do
  owner <- getEffectiveUserID
  unless (kind info && Posix.fileOwner info == owner &&
    Posix.intersectFileModes (Posix.fileMode info)
      (Posix.unionFileModes Posix.groupModes Posix.otherModes) == Posix.nullFileMode) $
    fail (label <> " must belong to the server user and disallow group and other access")

withHttpSocket :: FilePath -> (Socket.Socket -> IO a) -> IO a
withHttpSocket path run = do
  directory <- canonicalizePath (takeDirectory path)
  Posix.getFileStatus directory >>= ensurePrivate "MCP socket directory" Posix.isDirectory
  owner <- getEffectiveUserID
  checkAncestors owner (takeDirectory directory)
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
  | Wai.requestHeaderHost req `elem` map Just accepted = app req reply
  | otherwise = sendError reply status400 "Invalid Host header"

data BodyLimit = BodyLimit deriving (Show)
instance Exception BodyLimit

boundedHttp :: TVar Int -> Wai.Middleware
boundedHttp active app req reply
  | Wai.KnownLength n <- Wai.requestBodyLength req
  , n > fromIntegral bodyLimit = tooLarge BodyLimit
  | otherwise = bracket acquire release $ \admitted ->
      if not admitted then sendError reply status503 "Too many HTTP requests" else do
        remaining <- newIORef bodyLimit
        let chunk = do
              bytes <- Wai.getRequestBodyChunk req
              space <- atomicModifyIORef' remaining $ \n -> let m = n - BS.length bytes in (m, m)
              if space < 0 then throwIO BodyLimit else pure bytes
        app (Wai.setRequestBodyChunks chunk req) reply `catch` tooLarge
  where
    bodyLimit = 1024 * 1024 :: Int
    tooLarge BodyLimit = sendError reply status413 "MCP request exceeds the body limit"
    acquire = atomically $ do
      n <- readTVar active
      if n >= 64 then pure False else writeTVar active (n + 1) >> pure True
    release admitted = if admitted then atomically (modifyTVar' active (subtract 1)) else pure ()

sendError :: (Wai.Response -> IO a) -> Status -> BL.ByteString -> IO a
sendError reply status message =
  reply (Wai.responseLBS status [(hContentType,"text/plain")] message)

serverInfo :: MCP.McpServerInfo
serverInfo = MCP.McpServerInfo "codex-mcp" version $
  "Controls threads on the local Codex Managed Daemon. Check the thread for turn progress. "
  <> "Respond to approvals and input prompts in an official Codex client."

handlers :: Duration -> Bridge.Bridge -> MCP.McpServerHandlers
handlers duration bridge = MCP.noHandlers { MCP.tools = Just (list, call) }
  where
    list _ = map definition <$> Bridge.listTools bridge
    call _ name arguments = do
      result <- Bridge.callTool (microseconds duration) bridge name $
        KM.fromList [(Key.fromText key, value) | (key, value) <- Map.toList arguments]
      pure $ case result of
        Right value -> Right (MCP.Complete (resultValue value))
        Left (Bridge.UnknownTool unknown) -> Left (MCP.UnknownTool unknown)
        Left (Bridge.InvalidArguments message) -> Left (MCP.InvalidParams message)
        Left (Bridge.RpcError (Rejected err)) ->
          Right (MCP.Complete ((resultValue (toJSON err)) { MCP.toolResultIsError = True }))
        Left e -> Right (MCP.Complete (MCP.toolError (failureMessage e)))
    definition tool = MCP.mkToolDefinition (toolName tool) (toolDescription tool)
      (MCP.schema (MCP.SchemaRaw (inputSchema (toolCodec tool))))

resultValue :: Value -> MCP.ToolResult
resultValue value = (MCP.toolResult [MCP.ContentText (decodeUtf8 (BL.toStrict (encode value)))])
  { MCP.toolResultStructured = case value of
      Object _ -> Just value
      _ -> Just (object ["result" .= value])
  }

failureMessage :: Bridge.BridgeError -> Text
failureMessage Bridge.Unavailable = "Codex is disconnected. This request was not sent."
failureMessage (Bridge.RpcError Saturated) = "Too many pending Codex RPCs. This request was not sent."
failureMessage (Bridge.RpcError (TimedOut sent)) = "Codex RPC timed out. " <> delivery sent
failureMessage (Bridge.RpcError (Disconnected sent)) = "The Codex connection closed. " <> delivery sent
failureMessage other = T.pack (show other)

delivery :: Delivery -> Text
delivery PossiblySent = "Execution outcome is unknown. Check the thread before issuing another request."
delivery DefinitelyNotSent = "This request was not sent."
