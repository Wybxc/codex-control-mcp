module Mcp (Http (..), serveStdio, serveHttp) where

import Auth (HttpAuth (..), authorizeToken, mcpPath, oauthMiddleware)
import qualified Bridge
import Data.Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as B8
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as Map
import Data.String (fromString)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8)
import Daemon (Discovery)
import qualified MCP.Server as MCP
import Network.HTTP.Types (status400)
import qualified Network.Wai as Wai
import qualified Network.Wai.Handler.Warp as Warp
import Rpc (RpcFailure (..))
import Schema (Policy, Tool (..))

data Http = Http
  { host :: String
  , port :: Int
  , auth :: HttpAuth
  , origins :: [Text]
  }

serveStdio :: Discovery -> Policy -> Int -> IO ()
serveStdio settings policy duration = do
  (notifier, source) <- MCP.newMcpNotifier
  Bridge.withBridge settings policy (MCP.notifyToolsListChanged notifier) $ \bridge ->
    MCP.runMcpServerStdioWithConfig
      MCP.defaultStdioConfig { MCP.stdioNotifications = Just source }
      serverInfo (handlers duration bridge)

serveHttp :: Discovery -> Policy -> Int -> Http -> IO ()
serveHttp settings policy duration http = do
  (notifier, source) <- MCP.newMcpNotifier
  let hostHeader = B8.pack (host http)
      allowedHosts = [hostHeader, "localhost", "127.0.0.1", "[::1]"]
      config = MCP.defaultHttpConfig
        { MCP.httpHost = host http
        , MCP.httpPort = port http
        , MCP.httpEndpoint = B8.unpack mcpPath
        , MCP.httpAuthorize = case auth http of
            SharedToken secret -> Just (authorizeToken secret)
            OAuth {} -> Nothing
        , MCP.httpAllowedOrigins = Just (origins http)
        , MCP.httpNotifications = Just source
        }
      warp = Warp.setHost (fromString (host http)) $
        Warp.setPort (port http) Warp.defaultSettings
  protect <- case auth http of
    SharedToken _ -> pure id
    OAuth oauth secret -> oauthMiddleware oauth secret (origins http)
  Bridge.withBridge settings policy (MCP.notifyToolsListChanged notifier) $ \bridge -> do
    app <- MCP.mcpApplication config serverInfo (handlers duration bridge)
    Warp.runSettings warp (validateHost allowedHosts (port http) (protect app))

validateHost :: [BS.ByteString] -> Int -> Wai.Middleware
validateHost allowed portNumber app request respond
  | Wai.requestHeaderHost request `elem` map Just accepted = app request respond
  | otherwise = respond (Wai.responseLBS status400 [("Content-Type", "text/plain")] "Invalid Host header")
  where
    suffix = B8.pack (':' : show portNumber)
    accepted = allowed ++ map (<> suffix) allowed

serverInfo :: MCP.McpServerInfo
serverInfo = MCP.McpServerInfo "codex-mcp" "0.1.0" $
  "Controls threads on the local Codex Managed Daemon. RPC success means the request was accepted. "
  <> "Check the thread for turn progress. Respond to approvals and input prompts in an official Codex client."

handlers :: Int -> Bridge.Bridge -> MCP.McpServerHandlers
handlers duration bridge = MCP.noHandlers { MCP.tools = Just (list, call) }
  where
    list _ = map definition <$> Bridge.listTools bridge
    call _ name arguments = do
      result <- Bridge.callTool duration bridge name $
        KM.fromList [(Key.fromText key, value) | (key, value) <- Map.toList arguments]
      pure $ case result of
        Right value -> Right (MCP.Complete (resultValue value))
        Left (Bridge.UnknownTool unknown) -> Left (MCP.UnknownTool unknown)
        Left (Bridge.InvalidArguments message) -> Left (MCP.InvalidParams message)
        Left (Bridge.RpcError (Rejected err)) ->
          Right (MCP.Complete ((resultValue (toJSON err)) { MCP.toolResultIsError = True }))
        Left e -> Right (MCP.Complete (MCP.toolError (failureMessage e)))
    definition tool = MCP.mkToolDefinition (toolName tool) (toolDescription tool)
      (MCP.schema (MCP.SchemaRaw (toolSchema tool)))

resultValue :: Value -> MCP.ToolResult
resultValue value = (MCP.toolResult [MCP.ContentText (decodeUtf8 (BL.toStrict (encode value)))])
  { MCP.toolResultStructured = case value of
      Object _ -> Just value
      _ -> Just (object ["result" .= value])
  }

failureMessage :: Bridge.BridgeError -> Text
failureMessage Bridge.Unavailable = "Codex is disconnected. The bridge is reconnecting. This request was not sent."
failureMessage (Bridge.RpcError (TimedOut sent)) = "Codex RPC timed out. " <> delivery sent
failureMessage (Bridge.RpcError (Disconnected sent)) = "The Codex connection closed. " <> delivery sent
failureMessage other = T.pack (show other)

delivery :: Bool -> Text
delivery True = "Execution outcome is unknown. Check the thread before issuing another request."
delivery False = "This request was not sent."
