module Mcp (Http (..), HttpEndpoint (..), serveStdio, serveHttp) where

import Config (Duration, version)
import Data.Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Data.Text.Encoding (decodeUtf8)
import qualified Bridge
import Daemon (Discovery)
import qualified MCP.Server as MCP
import McpHttp
import Bridge (Outcome (..), FailureReason (..))
import Schema
import ToolPolicy (Policy)

serveStdio :: Discovery -> Policy -> Duration -> IO ()
serveStdio settings policy duration = do
  (notifier, source) <- MCP.newMcpNotifier
  Bridge.withBridge settings policy (MCP.notifyToolsListChanged notifier) $ \bridge ->
    MCP.runMcpServerStdioWithConfig
      MCP.defaultStdioConfig { MCP.stdioNotifications = Just source }
      serverInfo (handlers duration bridge)

serveHttp :: Discovery -> Policy -> Duration -> Http -> IO ()
serveHttp settings policy duration http = do
  (notifier, source) <- MCP.newMcpNotifier
  Bridge.withBridge settings policy (MCP.notifyToolsListChanged notifier) $ \bridge ->
    runHttp http $ \origins auth ->
      MCP.mcpApplication
        MCP.defaultHttpConfig { MCP.httpAllowedOrigins = Just origins
                              , MCP.httpNotifications = Just source
                              , MCP.httpAuthorize = auth }
        serverInfo (handlers duration bridge)

serverInfo :: MCP.McpServerInfo
serverInfo = MCP.McpServerInfo "codex-mcp" version $
  "Controls threads on the local Codex Managed Daemon. Check the thread for turn progress. "
  <> "Respond to approvals and input prompts in an official Codex client."

handlers :: Duration -> Bridge.Bridge -> MCP.McpServerHandlers
handlers duration bridge = MCP.noHandlers { MCP.tools = Just (list, call) }
  where
    list _ = map definition <$> Bridge.listTools bridge
    call _ name arguments = do
      result <- Bridge.callTool duration bridge name $
        KM.fromList [(Key.fromText key, value) | (key, value) <- Map.toList arguments]
      pure $ case result of
        Left Bridge.Unavailable -> succeeded (MCP.toolError "Codex is disconnected. This request was not sent.")
        Left (Bridge.AuthorizationFailed (UnknownTool unknown)) -> Left (MCP.UnknownTool unknown)
        Left (Bridge.AuthorizationFailed (InvalidArguments message)) -> Left (MCP.InvalidParams message)
        Left (Bridge.AuthorizationFailed ValidationExhausted) -> Left (MCP.InvalidParams "Schema validation exceeded its work limit.")
        Right (Responded value) -> succeeded (resultValue value)
        Right (Rejected err) -> succeeded ((resultValue (toJSON err)) { MCP.toolResultIsError = True })
        Right (NotDispatched reason) -> succeeded $ MCP.toolError $
          failureMessage reason <> " This request was not sent."
        Right (Indeterminate reason) -> succeeded $ MCP.toolError $
          failureMessage reason <> " Execution outcome is unknown. Check the thread before issuing another request."
    succeeded = Right . MCP.Complete
    definition tool = MCP.mkToolDefinition (toolName tool) (toolDescription tool)
      (MCP.schema (MCP.SchemaRaw (inputSchema (toolCodec tool))))

resultValue :: Value -> MCP.ToolResult
resultValue value = (MCP.toolResult [MCP.ContentText (decodeUtf8 (BL.toStrict (encode value)))])
  { MCP.toolResultStructured = case value of
      Object _ -> Just value
      _ -> Just (object ["result" .= value])
  }

failureMessage :: FailureReason -> Text
failureMessage TimedOut = "Codex RPC timed out."
failureMessage Disconnected = "The Codex connection closed."
failureMessage Saturated = "Too many pending Codex RPCs."
