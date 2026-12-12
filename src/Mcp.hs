module Mcp
  ( Http (..), HttpEndpoint (..), EventsConfig (..)
  , serveStdio, serveHttp, serveStdioWithEvents, serveHttpWithEvents
  , serveStdioConfigured, serveHttpConfigured, runWebhookEgress
  ) where

import Config (Duration, version)
import Data.Aeson
import Data.Aeson.Types (Pair)
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as BL
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8)
import qualified Bridge
import Daemon (Discovery, experimental)
import qualified Documentation as Docs
import qualified MCP.Events as Events
import MCP.Egress (loadWebhookPost)
import qualified MCP.Http as Http
import qualified MCP.Stdio as Stdio
import MCP.TrustedEgress (runWebhookEgress)
import MCP.Runtime
import MCP.Tools
import JsonRpc (JsonRpcError, errorCode, errorMessage)
import McpHttp
import Bridge (Outcome (..), FailureReason (..))
import Schema
import qualified TurnControl as Turn

data EventsConfig = EventsConfig !FilePath !(Maybe FilePath)

serveStdio :: Discovery -> Duration -> IO ()
serveStdio settings duration = serveStdioConfigured settings duration Nothing

serveStdioWithEvents :: Discovery -> Duration -> Maybe FilePath -> IO ()
serveStdioWithEvents settings duration path = serveStdioConfigured settings duration (fmap (`EventsConfig` Nothing) path)

serveStdioConfigured :: Discovery -> Duration -> Maybe EventsConfig -> IO ()
serveStdioConfigured settings duration config =
  let principal = Owner "stdio-owner" in withRuntime settings duration config principal $ \runtime ->
    Stdio.serve runtime principal

serveHttp :: Discovery -> Duration -> Http -> IO ()
serveHttp settings duration = serveHttpConfigured settings duration Nothing

serveHttpWithEvents :: Discovery -> Duration -> Maybe FilePath -> Http -> IO ()
serveHttpWithEvents settings duration path = serveHttpConfigured settings duration (fmap (`EventsConfig` Nothing) path)

serveHttpConfigured :: Discovery -> Duration -> Maybe EventsConfig -> Http -> IO ()
serveHttpConfigured settings duration config http = runHttp http $ \principal authorize run ->
  withRuntime settings duration config principal $ \runtime ->
    Http.application runtime authorize >>= run

withRuntime :: Discovery -> Duration -> Maybe EventsConfig -> Owner -> (Runtime -> IO ()) -> IO ()
withRuntime settings duration config principal run = case config of
  Nothing -> start Nothing
  Just (EventsConfig path egress) -> do
    post <- loadWebhookPost egress
    Events.withEvents path principal post (start . Just)
  where
    start events = do
      signal <- newChanges
      Bridge.withBridgeEvents settings (Events.capture <$> events) (markChanged signal) $ \bridge ->
        newRuntime "codex-mcp" version Docs.instructions signal
          (tools settings duration bridge events : maybe [] (pure . Events.feature) events) >>= run

tools :: Discovery -> Duration -> Bridge.Bridge -> Maybe Events.Events -> Feature
tools settings duration bridge events = toolFeature list call
  where
    list = ([Docs.helpTool, waitTool] ++) . map definition <$> Bridge.listTools bridge
    call name arguments
      | name == Docs.helpName = do
          snapshot <- Bridge.bridgeSnapshot bridge
          eventInfo <- traverse Events.diagnostics events
          pure $ case Docs.help (experimental settings) snapshot arguments of
            Left reason -> Left (invalidParams reason)
            Right content -> succeeded (textResult (content <> maybe "" ("\n\n" <>) eventInfo))
      | otherwise = remote name arguments
    remote name arguments = do
      result <- Bridge.callTool duration bridge name arguments
      pure $ case result of
        Left Bridge.Unavailable -> succeeded (toolError "Codex is disconnected. This request was not sent.")
        Left (Bridge.ObservationCapacity thread) -> succeeded (failureResult (Just thread)
          "The active observation capacity is full. This turn was not submitted." [])
        Left (Bridge.UnexpectedReply thread message) -> succeeded (failureResult thread message [])
        Left (Bridge.AdmissionFailed (UnknownTool unknown)) -> Left (invalidParams ("Unknown tool: " <> unknown))
        Left (Bridge.AdmissionFailed (IncompatibleControl message)) -> succeeded (toolError message)
        Left (Bridge.AdmissionFailed (InvalidArguments message)) -> Left (invalidParams message)
        Left (Bridge.AdmissionFailed ValidationExhausted) -> Left (invalidParams "Schema validation exceeded its work limit.")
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
    succeeded = Right
    waitTool = Tool Turn.waitName Turn.waitDescription Turn.waitInputSchema
    definition tool = Tool (toolName tool) (toolDescription tool) fields
      where
        fields | toolName tool == "codex_turn_start" = Turn.startInputSchema tool
               | otherwise = inputSchema (toolCodec tool)

failureResult :: ToJSON a => Maybe a -> Text -> [Pair] -> ToolResult
failureResult thread message detail =
  (resultValue (object (["message" .= message] ++ ["threadId" .= ident | Just ident <- [thread]] ++ detail)))
    { isError = True }

rejectionHint :: Text -> JsonRpcError -> Maybe Text
rejectionHint tool err
  | errorCode err == -32601 && tool `elem` ["codex_thread_items_list", "codex_thread_items_read"] =
      Just "This Codex backend rejected item pagination. Use codex_turn_wait for the answer or codex_thread_turns_list for stored turns."
  | errorCode err == -32601 = Just "This backend reports the method is unsupported. Check codex_help for alternatives."
  | errorCode err == -32600 && "ephemeral" `T.isInfixOf` T.toCaseFold (errorMessage err) =
      Just "Ephemeral threads do not have recoverable history. Use codex_turn_wait on the original bridge connection."
  | otherwise = Nothing

resultValue :: Value -> ToolResult
resultValue value = (textResult (decodeUtf8 (BL.toStrict (encode value))))
  { structuredContent = case value of
      Object _ -> Just value
      _ -> Just (object ["result" .= value])
  }

failureMessage :: FailureReason -> Text
failureMessage TimedOut = "Codex RPC timed out."
failureMessage Disconnected = "The Codex connection closed."
failureMessage Saturated = "Too many pending Codex RPCs."
