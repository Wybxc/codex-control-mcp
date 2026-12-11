module Mcp (Http (..), HttpEndpoint (..), serveStdio, serveHttp) where

import Config (Duration, version)
import Data.Aeson
import Data.Aeson.Types (Pair)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as BL
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8)
import qualified Bridge
import Daemon (Discovery, experimental)
import qualified Documentation as Docs
import qualified MCP.Server as MCP
import MCP.Server.JsonRpc (JsonRpcError, errorCode, errorMessage)
import McpHttp
import Bridge (Outcome (..), FailureReason (..))
import Schema
import qualified TurnControl as Turn

serveStdio :: Discovery -> Duration -> IO ()
serveStdio settings duration = do
  (notifier, source) <- MCP.newMcpNotifier
  Bridge.withBridge settings (MCP.notifyToolsListChanged notifier) $ \bridge ->
    MCP.runMcpServerStdioWithConfig
      MCP.defaultStdioConfig { MCP.stdioNotifications = Just source }
      serverInfo (handlers settings duration bridge)

serveHttp :: Discovery -> Duration -> Http -> IO ()
serveHttp settings duration http = do
  (notifier, source) <- MCP.newMcpNotifier
  Bridge.withBridge settings (MCP.notifyToolsListChanged notifier) $ \bridge ->
    runHttp http $ \origins auth ->
      MCP.mcpApplication
        MCP.defaultHttpConfig { MCP.httpAllowedOrigins = Just origins
                              , MCP.httpNotifications = Just source
                              , MCP.httpAuthorize = auth }
        serverInfo (handlers settings duration bridge)

serverInfo :: MCP.McpServerInfo
serverInfo = MCP.McpServerInfo "codex-mcp" version Docs.instructions

handlers :: Discovery -> Duration -> Bridge.Bridge -> MCP.McpServerHandlers
handlers settings duration bridge = MCP.noHandlers { MCP.tools = Just (list, call) }
  where
    list _ = sortOn MCP.toolDefinitionName . ([Docs.helpTool, waitTool] ++) . map definition <$> Bridge.listTools bridge
    call _ name input
      | name == Docs.helpName = do
          snapshot <- Bridge.bridgeSnapshot bridge
          pure $ case Docs.help (experimental settings) snapshot arguments of
            Left reason -> Left (MCP.InvalidParams reason)
            Right content -> succeeded (MCP.toolResult [MCP.ContentText content])
      | otherwise = remote name arguments
      where
        arguments = KM.fromList [(Key.fromText key, value) | (key, value) <- Map.toList input]
    remote name arguments = do
      result <- Bridge.callTool duration bridge name arguments
      pure $ case result of
        Left Bridge.Unavailable -> succeeded (MCP.toolError "Codex is disconnected. This request was not sent.")
        Left (Bridge.ObservationCapacity thread) -> succeeded (failureResult (Just thread)
          "The active observation capacity is full. This turn was not submitted." [])
        Left (Bridge.UnexpectedReply thread message) -> succeeded (failureResult thread message [])
        Left (Bridge.AdmissionFailed (UnknownTool unknown)) -> Left (MCP.UnknownTool unknown)
        Left (Bridge.AdmissionFailed (IncompatibleControl message)) -> succeeded (MCP.toolError message)
        Left (Bridge.AdmissionFailed (InvalidArguments message)) -> Left (MCP.InvalidParams message)
        Left (Bridge.AdmissionFailed ValidationExhausted) -> Left (MCP.InvalidParams "Schema validation exceeded its work limit.")
        Right (Bridge.CallResult _ (Responded value)) -> succeeded (resultValue value)
        Right (Bridge.CallResult thread (Rejected err)) -> succeeded $
          failureResult thread (errorMessage err)
            (["hint" .= rejectionHint name err] ++ case toJSON err of
              Object fields -> KM.toList (KM.delete "message" fields)
              _ -> [])
        Right (Bridge.CallResult thread (NotDispatched reason)) -> succeeded $
          failureResult thread (failureMessage reason <> " This request was not sent.") []
        Right (Bridge.CallResult thread (Indeterminate reason)) -> succeeded $
          failureResult thread
            (failureMessage reason <> " Execution outcome is unknown. Check the thread before issuing another request.") []
    succeeded = Right . MCP.Complete
    waitTool = MCP.mkToolDefinition Turn.waitName Turn.waitDescription (MCP.schema (MCP.SchemaRaw Turn.waitInputSchema))
    definition tool = MCP.mkToolDefinition (toolName tool) (toolDescription tool) (MCP.schema (MCP.SchemaRaw fields))
      where
        fields | toolName tool == "codex_turn_start" = Turn.startInputSchema tool
               | otherwise = inputSchema (toolCodec tool)

failureResult :: ToJSON a => Maybe a -> Text -> [Pair] -> MCP.ToolResult
failureResult thread message detail =
  (resultValue (object (["message" .= message] ++ ["threadId" .= ident | Just ident <- [thread]] ++ detail)))
    { MCP.toolResultIsError = True }

rejectionHint :: Text -> JsonRpcError -> Maybe Text
rejectionHint tool err
  | errorCode err == -32601 && tool `elem` ["codex_thread_items_list", "codex_thread_items_read"] =
      Just "This Codex backend rejected item pagination. Use codex_turn_wait for the answer or codex_thread_turns_list for stored turns."
  | errorCode err == -32601 = Just "This backend reports the method is unsupported. Check codex_help for alternatives."
  | errorCode err == -32600 && "ephemeral" `T.isInfixOf` T.toCaseFold (errorMessage err) =
      Just "Ephemeral threads do not have recoverable history. Use codex_turn_wait on the original bridge connection."
  | otherwise = Nothing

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
