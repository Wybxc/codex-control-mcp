module CodexEvents
  ( EventType (..), eventName, eventDefinitions, declared, compatible, compileEvents, EventCatalog
  , Capture (..), Signal (..), project, historyTurn, statusSignal
  , Observation (..), observation, eventKey, eventFields
  , Filter, filterFor, accepts, safeId
  ) where

import Control.Concurrent.STM (STM)
import Control.Monad (guard, unless)
import Data.Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (Pair, Parser, parseMaybe)
import Data.Char (isAscii, isAlphaNum)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import qualified Data.Text as T
import qualified Data.Vector as V
import JsonRpc
import Schema (discoverServerParams)
import SchemaDocument

data EventType = Started | Finished | NeedsAttention | Progress | NativeItemStarted
  deriving (Eq, Ord, Show, Enum, Bounded)

eventName :: EventType -> Text
eventName Started = "codex.turn.started"
eventName Finished = "codex.turn.finished"
eventName NeedsAttention = "codex.turn.needs_attention"
eventName Progress = "codex.turn.progress"
eventName NativeItemStarted = "codex.native.item.started"

instance ToJSON EventType where toJSON = String . eventName
instance FromJSON EventType where
  parseJSON = withText "event name" $ \name ->
    maybe (fail "Unknown event") pure (lookup name [(eventName e, e) | e <- [minBound .. maxBound]])

data Rule = Rule !ClosedSchema !(Object -> Parser Signal) ![EventType]
data EventCatalog = EventCatalog !(Set.Set EventType) !(Map.Map (Bool, Text) Rule)

declared :: EventCatalog -> Set.Set EventType
declared (EventCatalog names _) = names

compatible :: EventCatalog -> Set.Set EventType
compatible (EventCatalog _ rules) = Set.filter available projected
  where
    projected = Set.fromList [event | Rule _ _ events <- Map.elems rules, event <- events]
    available Progress = all (\m -> Map.member (False, m) rules) ["item/completed", "turn/plan/updated"]
    available NeedsAttention = Map.member (False, "thread/status/changed") rules
    available _ = True

data Capture = Capture
  { setCatalog :: Maybe EventCatalog -> STM ()
  , pushSignal :: UTCTime -> Signal -> STM ()
  }
data Signal
  = Turn !Text !Text !Text
  | Item !EventType !Text !Text !Text !Text
  | Plan !Text !Text !Int !Int !Int
  | Flags !Text ![Text] !Bool
  | Callback !Text !(Maybe Text) !Text !RequestId
  | Resolved !Text !RequestId
  deriving (Eq, Show)

-- Paths are checked before publication, including the fields inside the native
-- tagged unions. Values still have to pass the closed upstream schema at ingress.
compileEvents :: Documents -> (EventCatalog, [Text])
compileEvents docs = (EventCatalog sourceEvents rules, problems)
  where
    sources = [(request, file, discoverServerParams docs file) | (request, file) <-
      [(False, "ServerNotification.json"), (True, "ServerRequest.json")]]
    compile request declared (method, pathSamples, parser, eventTypes) =
      case [entry | (name, entry) <- declared, name == method] of
        [] -> Left (method <> " absent")
        [(location, raw)] -> case closeSchema docs location raw of
          Right schema | all (\(path, sample) -> fieldCompatible 24 location raw path sample) pathSamples ->
            Right ((request, method), Rule schema parser eventTypes)
          _ -> Left (method <> " is incompatible with the event projection")
        _ -> Left (method <> " has duplicate declarations")
    fieldCompatible :: Int -> FilePath -> Value -> [Key.Key] -> Value -> Bool
    fieldCompatible n location raw path sample
      | n <= 0 = False
      | otherwise = case resolve docs location raw of
          Right (file, value@(Object o)) -> case path of
            [] -> case closeSchema docs file value of
              Right c -> case validateSchema c sample of Valid _ -> True; _ -> False
              Left _ -> False
            key : rest -> any (\node -> fieldCompatible (n - 1) file node rest sample) (field key o)
              || any (\node -> fieldCompatible (n - 1) file node path sample) (alternatives o)
          _ -> False
    field "[]" o = maybe [] pure (KM.lookup "items" o)
    field key o = case KM.lookup "properties" o of
      Just (Object fields) -> maybe [] pure (KM.lookup key fields)
      _ -> []
    alternatives o = [branch | key <- ["oneOf", "anyOf", "allOf"], Just (Array xs) <- [KM.lookup key o],
                            branch <- V.toList xs]
    results = concatMap (\(request, file, declarations) -> case declarations of
      Left _ -> [Left (T.pack file <> " unavailable or incompatible")]
      Right declared -> map (compile request declared) (if request then requestPolicy else notificationPolicy)) sources
    sourceEvents = Set.fromList [event | (request, _, Right methods) <- sources,
      (method, _, _, events) <- if request then requestPolicy else notificationPolicy,
      any ((== method) . fst) methods, event <- events]
    rules = Map.fromList [r | Right r <- results]
    problems = [p | Left p <- results]

type Policy = (Text, [([Key.Key], Value)], Object -> Parser Signal, [EventType])

notificationPolicy :: [Policy]
notificationPolicy =
  [ ("turn/started", turnShape "inProgress", turnSignal ["inProgress"], [Started])
  , ("turn/completed", concatMap turnShape terminal, turnSignal terminal, [Finished])
  , ("item/started", itemShape, itemSignal NativeItemStarted, [NativeItemStarted])
  , ("item/completed", itemShape, itemSignal Progress, [Progress])
  , ("turn/plan/updated", keys ++ [(["plan", "[]", "status"], String label) | label <- planStates], parsePlan, [Progress])
  , ("thread/status/changed", threadKey ++ [(["status","type"], String "active"),
        (["status","activeFlags","[]"], String "waitingOnApproval"),
        (["status","activeFlags","[]"], String "waitingOnUserInput")], parseStatus, [NeedsAttention])
  , ("serverRequest/resolved", threadKey, \o -> Resolved <$> ident o "threadId" <*> (o .: "requestId" >>= boundedRequestId), [])
  ]
  where
    turnShape label = threadKey ++ [(["turn", "id"], String "example"), (["turn", "status"], String label)]
    itemShape = keys ++ [(["item","id"], String "example")]
      ++ [(["item", "type"], String kind) | kind <- itemTypes]

requestPolicy :: [Policy]
requestPolicy =
  [ (method, threadKey, pending kind, [NeedsAttention])
  | (method, kind) <-
      [ ("item/commandExecution/requestApproval", "approval"), ("item/fileChange/requestApproval", "approval")
      , ("item/permissions/requestApproval", "approval"), ("item/tool/requestUserInput", "user_input")
      , ("mcpServer/elicitation/request", "user_input")
      ]
  ]
  where
    pending kind o = do
      thread <- ident o "threadId"
      turn <- o .:? "turnId" >>= traverse safeId
      pure (Callback thread turn kind RequestIdNull)

threadKey, keys :: [([Key.Key], Value)]
threadKey = [(["threadId"], String "example")]
keys = threadKey ++ [(["turnId"], String "example")]

terminal, planStates, itemTypes, progressKinds, attentionKinds :: [Text]
terminal = ["completed", "failed", "interrupted"]
planStates = ["pending", "inProgress", "completed"]
itemTypes = ["agentMessage", "commandExecution", "fileChange", "mcpToolCall", "dynamicToolCall",
             "collabAgentToolCall", "plan", "webSearch", "contextCompaction"]
progressKinds = ["plan_updated", "item_completed"]
attentionKinds = ["approval", "user_input"]

boundedRequestId :: RequestId -> Parser RequestId
boundedRequestId (RequestIdText r) = RequestIdText <$> safeId r
boundedRequestId r = pure r

safeId :: Text -> Parser Text
safeId t = do
  unless (not (T.null t) && T.length t <= 128 && T.all valid t) (fail "Invalid event identifier")
  pure t
  where valid c = isAscii c && (isAlphaNum c || c `elem` ("-_.:" :: String))

ident :: Object -> Key.Key -> Parser Text
ident o key = o .: key >>= safeId

oneOf :: [Text] -> Text -> Parser Text
oneOf values value = if value `elem` values then pure value else fail "Unrecognized event enum"

turnSignal :: [Text] -> Object -> Parser Signal
turnSignal statuses o = do
  thread <- ident o "threadId"
  value <- o .: "turn"
  parseTurn thread statuses value

parseTurn :: Text -> [Text] -> Object -> Parser Signal
parseTurn thread statuses turn = Turn thread <$> ident turn "id" <*> (turn .: "status" >>= oneOf statuses)

historyTurn :: Text -> Value -> Maybe Signal
historyTurn thread = parseMaybe (withObject "turn" (parseTurn thread ("inProgress" : terminal)))

itemSignal :: EventType -> Object -> Parser Signal
itemSignal event o = do
  thread <- ident o "threadId"
  turn <- ident o "turnId"
  item <- o .: "item"
  Item event thread turn <$> ident item "id" <*> (item .: "type" >>= oneOf itemTypes)

parsePlan :: Object -> Parser Signal
parsePlan o = do
  thread <- ident o "threadId"
  turn <- ident o "turnId"
  steps <- o .: "plan"
  guard (V.length steps <= 1000)
  statuses <- traverse (withObject "plan step" (\p -> p .: "status" >>= oneOf planStates)) steps
  pure (Plan thread turn (count "completed" statuses) (count "inProgress" statuses) (V.length steps))
  where count label = V.length . V.filter (== label)

parseStatus :: Object -> Parser Signal
parseStatus o = do
  thread <- ident o "threadId"
  o .: "status" >>= withObject "thread status" (readFlags thread)

readFlags :: Text -> Object -> Parser Signal
readFlags thread status = do
  tag <- status .: "type" >>= oneOf ["active", "idle", "notLoaded", "systemError"]
  flags <- status .:? "activeFlags" .!= ([] :: [Text])
  pure (Flags thread (mapMaybe (\k -> lookup k [("waitingOnApproval", "approval"), ("waitingOnUserInput", "user_input")]) flags) (tag == "active"))

statusSignal :: Text -> Value -> Maybe Signal
statusSignal thread = parseMaybe (withObject "status" (readFlags thread))

project :: EventCatalog -> JsonRpcMessage -> Maybe Signal
project (EventCatalog _ rules) message = do
  (request, method, params, rid) <- case message of
    JsonRpcMessageNotification n -> Just (False, notificationMethod n, notificationParams n, RequestIdNull)
    JsonRpcMessageRequest r -> Just (True, requestMethod r, requestParams r, requestId r)
    _ -> Nothing
  Rule schema parser _ <- Map.lookup (request, method) rules
  raw@(Object fields) <- params
  value <- parseMaybe parser fields
  actualId <- parseMaybe boundedRequestId rid
  case validateSchema schema raw of
    Valid _ -> pure $ case value of
      Callback thread turn kind _ -> Callback thread turn kind actualId
      _ -> value
    _ -> Nothing

data Observation = Observation !EventType !Text !Object deriving (Eq, Show)

observation :: Signal -> Maybe Observation
observation signal = case signal of
  Turn thread turn status -> Just $ build (if status == "inProgress" then Started else Finished)
    (eventIdentity [thread, turn]) (base thread (Just turn) ++ ["status" .= status])
  Item event thread turn item kind -> Just $ build event (eventIdentity [thread, turn, item])
    (base thread (Just turn) ++ ["kind" .= String (if event == Progress then "item_completed" else "item_started"),
      "itemId" .= item, "itemType" .= kind])
  Plan thread turn done active total -> Just $ build Progress (eventIdentity [thread, turn, "plan"])
    (base thread (Just turn) ++ ["kind" .= String "plan_updated", "planStepsCompleted" .= done,
      "planStepsInProgress" .= active, "planStepsTotal" .= total])
  _ -> Nothing
  where build event key = Observation event key . KM.fromList

eventIdentity :: [Text] -> Text
eventIdentity = T.intercalate "\US"

base :: Text -> Maybe Text -> [Pair]
base thread turn = ["threadId" .= thread] ++ ["turnId" .= t | Just t <- [turn]]

eventKey :: Observation -> (EventType, Text)
eventKey (Observation name key _) = (name, key)

eventFields :: Observation -> Object
eventFields (Observation _ _ fields) = fields

data Filter = Filter !(Maybe Text) ![Text] ![Text] ![Text]

filterFor :: EventType -> Object -> Parser Filter
filterFor event o = do
  unless (all (`elem` allowed event) (KM.keys o)) (fail "Unknown event filter")
  thread <- o .:! "threadId" >>= traverse safeId
  statuses <- choices "statuses" terminal
  kinds <- choices "kinds" (if event == NeedsAttention then attentionKinds else progressKinds)
  items <- choices "itemTypes" itemTypes
  pure (Filter thread statuses kinds items)
  where
    choices key values = do
      tags <- o .:! key .!= []
      guard (length tags <= length values)
      traverse (oneOf values) tags

allowed :: EventType -> [Key.Key]
allowed event = "threadId" : case event of
  Finished -> ["statuses"]
  NeedsAttention -> ["kinds"]
  Progress -> ["kinds", "itemTypes"]
  NativeItemStarted -> ["itemTypes"]
  Started -> []

accepts :: Filter -> Observation -> Bool
accepts (Filter thread statuses kinds items) observed =
  matches "threadId" (maybe [] pure thread) && matches "status" statuses &&
  matches "kind" kinds && (KM.lookup "kind" fields == Just (String "plan_updated") || matches "itemType" items)
  where
    fields = eventFields observed
    matches key values = null values || maybe False (`elem` map String values) (KM.lookup key fields)

eventDefinitions :: Set.Set EventType -> [Value]
eventDefinitions available = [definition e | e <- Set.toAscList available]
  where
    definition event = object
      [ "name" .= eventName event, "description" .= description event, "delivery" .= [String "webhook"]
      , "inputSchema" .= shape [] [(key, filterSchema event key) | key <- allowed event]
      , "payloadSchema" .= shape (required event) (payloadFields event)
      ]
    description Started = String "A visible Codex turn began."
    description Finished = String "A visible Codex turn ended. Filter by conversation or terminal state."
    description NeedsAttention = String "Codex signaled a new approval or input episode. Inspect the conversation in an official client."
    description Progress = String "Opt in to plan count changes or completed items. Item-type filters apply to item events."
    description NativeItemStarted = String "Opt in to observed native item starts. Includes only identifiers and item type."
    filterSchema _ "threadId" = string
    filterSchema _ "statuses" = many terminal
    filterSchema NeedsAttention "kinds" = many attentionKinds
    filterSchema _ "kinds" = many progressKinds
    filterSchema _ _ = many itemTypes
    payloadFields event = [("threadId", string), ("turnId", string)] ++ case event of
      Started -> [("status", enum ["inProgress"])]
      Finished -> [("status", enum terminal)]
      NeedsAttention -> [("kind", enum attentionKinds), ("source", enum ["thread_status", "server_request"])]
      Progress -> [("kind", enum progressKinds), ("itemId", string), ("itemType", enum itemTypes),
        ("planStepsCompleted", count), ("planStepsInProgress", count), ("planStepsTotal", count)]
      NativeItemStarted -> [("kind", enum ["item_started"]), ("itemId", string), ("itemType", enum itemTypes)]
    required event = ["threadId" :: Text] ++ case event of
      NeedsAttention -> ["kind", "source"]
      Started -> ["turnId", "status"]
      Finished -> ["turnId", "status"]
      Progress -> ["turnId", "kind"]
      NativeItemStarted -> ["turnId", "kind", "itemId", "itemType"]
    shape :: [Text] -> [Pair] -> Value
    shape req props = object ["type" .= String "object", "required" .= req,
      "properties" .= Object (KM.fromList props), "additionalProperties" .= False]
    string = object ["type" .= String "string", "maxLength" .= (128 :: Int)]
    count = object ["type" .= String "integer", "minimum" .= (0 :: Int)]
    enum values = object ["type" .= String "string", "enum" .= (values :: [Text])]
    many values = object ["type" .= String "array", "items" .= enum values, "maxItems" .= length values]
