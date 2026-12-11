module Documentation (instructions, helpTool, helpName, help) where

import Bridge (BridgeSnapshot (..), MethodAvailability (..))
import Config (version)
import Data.Aeson
import qualified Data.Aeson.KeyMap as KM
import Data.List (find)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified MCP.Server as MCP
import Schema (Selection (..), controlSelection, executableRegistry, registryTools)
import ToolPolicy
import qualified TurnControl as Turn

helpName, helpDescription :: Text
helpName = "codex_help"
helpDescription = "Show Bridge and Codex versions, connection status, and upstream docs. Pass exact MCP tool names or native RPC names to check multiple controls and their availability in one call."

helpTool :: MCP.ToolDefinition
helpTool = MCP.mkToolDefinition helpName helpDescription (MCP.schema (MCP.SchemaRaw fields))
  where
    fields = KM.fromList
      [ "type" .= String "object"
      , "properties" .= object ["tools" .= object ["type" .= String "array", "items" .= object ["type" .= String "string"]]]
      , "additionalProperties" .= False
      ]

instructions :: Text
instructions = T.unlines
  [ "This bridge shares Codex threads, turns, and Goals with official Codex clients through the native App Server."
  , "Read the [App Server protocol](" <> appServerMarkdown <> ") for native semantics. Use the published MCP input schemas for accepted arguments. Codex retains its configured execution settings."
  , "Submit a task with codex_turn_start. Set waitMs up to 15000 to get a short task's answer in the same call. Supply a threadId or omit it when the input schema permits automatic creation of a normal thread."
  , "Save threadId and turnId. Use codex_turn_wait for completion, the final message, and any visible human-attention request. Waiting does not interrupt a turn. Use codex_turn_steer to send additional input or codex_turn_interrupt to request interruption."
  , "Ephemeral answers require the bridge connection that observed them. Open the thread in an official Codex client for approvals and interactive input. If submission is indeterminate, inspect the thread before retrying."
  , "Use codex_help for connection status, version references, or guidance on several controls in one call."
  ]

help :: Bool -> BridgeSnapshot -> Object -> Either Text Text
help experimental snapshot args = do
  names <- case KM.toList args of
    [] -> Right []
    [("tools", Array names)] -> traverse exactName (foldr (:) [] names)
    _ -> Left "Provide an optional tools array of exact MCP tool names or native RPC names."
  let (sections, anchors, _) = foldl' add ([], Set.empty, Set.empty) (zip [1 :: Int ..] names)
  pure $ T.intercalate "\n\n" $ [summary] ++
    (if null sections then [usage] else reverse sections) ++ [references anchors]
  where
    exactName (String name) = Right name
    exactName _ = Left "Each item in tools must be a string."

    (state, actualVersion, catalog, online, runtime) = case snapshot of
      StartingSnapshot -> ("Starting", Nothing, Nothing, False, Map.empty)
      OfflineSnapshot cached -> ("Offline", fst <$> cached, snd <$> cached, False, Map.empty)
      OnlineSnapshot actual compilation observed -> ("Online", Just actual, Just compilation, True, observed)
    count = maybe 0 (length . registryTools . executableRegistry) catalog
    active = if online then count else 0
    summary = T.intercalate "\n"
      [ "**Codex documentation**"
      , "Bridge " <> version <> " · " <> state <> " · " <> (if experimental then "Experimental" else "Stable")
      , (if online then "Codex " else "Last verified Codex ") <> maybe "unavailable" (T.unwords . T.words) actualVersion
      , showCount active <> (if active == 1 then " executable remote control" else " executable remote controls")
          <> (if not online && count > 0 then " (" <> showCount count <> " in the last verified catalog)" else "")
      ]
    showCount = T.pack . show
    usage = "Use the published input schemas for accepted arguments. Codex retains its execution settings. "
      <> "Use codex_turn_start with waitMs for short tasks and codex_turn_wait to check a turn again. Handle approvals and interactive input in an official Codex client. "
      <> "Pass tools, for example [\"thread/start\", \"codex_turn_start\"], for focused help."

    add result@(sections, anchors, seen) (index, name)
      | name == helpName = if Set.member helpName seen then result else
          (section helpName "Available locally" helpDescription : sections, anchors, Set.insert helpName seen)
      | name == Turn.waitName = if Set.member name seen then result else
          (section name "Available locally" Turn.waitDescription : sections, anchors, Set.insert name seen)
      | Just (method, control) <- find (matches name . fst) (Map.toList controlMethods) =
          let mcpName = toolNameFor method
              anchor = controlAnchor control
              guide = controlGuide control <> " [App Server][" <> maybe "app-server" id anchor <> "]."
              detail = section (methodText method <> " · " <> mcpName) (availability method) guide
          in if Set.member mcpName seen then result else
              (detail : sections, maybe anchors (`Set.insert` anchors) anchor, Set.insert mcpName seen)
      | Set.member name seen = result
      | otherwise = ("Unknown tool at tools[" <> showCount (index - 1) <> "]. Use an exact MCP tool or RPC name." : sections,
                     anchors, Set.insert name seen)
    matches name method = name == toolNameFor method || name == methodText method
    section title status guide = "**" <> title <> "**\n\n" <> status <> ". " <> guide
    availability method = case controlSelection method <$> catalog of
      Just (Executable _)
        | online -> "Declared and exposed. " <> case Map.lookup (methodText method) runtime of
            Just Confirmed -> "Available (confirmed by a successful native response)"
            Just (MethodUnsupported reason) -> "Unsupported in the latest definitive native response (-32601): "
              <> T.take 200 (T.unwords (T.words reason))
            Nothing -> "Backend availability unknown"
        | otherwise -> "Offline (exposed in the last verified catalog; backend availability unknown)"
      Just (Unsupported reason) -> basis <> "declared but unexposed due to schema incompatibility. "
        <> T.unwords (T.words (T.pack reason))
      Just Missing -> basis <> "absent from the Codex schema"
      _ -> state <> " (schema and backend availability unknown)"
    basis = if online then "Unavailable, " else "Offline, previously "

    references anchors = T.unlines $
      [ "**References**"
      , "- [Official App Server Markdown](" <> appServerMarkdown <> ")"
      , "- [Official App Server reference][app-server]"
      , "- [Codex releases](" <> codexReleases <> ")"
      ] ++ ["- [Candidate release reference](" <> url <> ")" | Just url <- [actualVersion >>= versionedDocs]] ++
      ["", "[app-server]: " <> appServerDocs] ++
      ["[" <> anchor <> "]: " <> appServerDocs <> "#" <> anchor | anchor <- Set.toAscList anchors]

versionedDocs :: Text -> Maybe Text
versionedDocs actual = case T.breakOn "-" actual of
  (release, suffix)
    | [major, minor, patch] <- T.splitOn "." release
    , all number [major, minor, patch]
    , T.null suffix || prerelease suffix ->
        Just ("https://github.com/openai/codex/blob/rust-v" <> actual <> "/codex-rs/app-server/README.md")
  _ -> Nothing
  where
    number part = case T.uncons part of
      Just (first, rest) -> T.all (\c -> c >= '0' && c <= '9') part && (first /= '0' || T.null rest)
      Nothing -> False
    prerelease suffix = case T.splitOn "." suffix of
      [channel, serial] -> channel `elem` ["-alpha", "-beta", "-rc"] && number serial
      _ -> False
