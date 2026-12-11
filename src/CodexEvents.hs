{-# LANGUAGE DeriveAnyClass #-}
module CodexEvents
  ( EventType (..), eventName, eventDefinitions, declared, compatible, capabilities, Support, supports, legacySupport, grant, allows, compileEvents, EventCatalog
  , Capture (..), Ingress, Signal (..), project, historyTurn, statusSignal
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
import Data.Time.Clock (UTCTime, addUTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import qualified Data.Text as T
import qualified Data.Vector as V
import GHC.Generics (Generic)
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

data Support = Support
  { statuses :: ![Text], kinds :: ![Text], items :: ![Text] }
  deriving (Eq, Show, Generic, FromJSON, ToJSON)

supports :: Support -> Support -> Bool
supports candidate required = and
  [ all (`elem` statuses candidate) (statuses required), all (`elem` kinds candidate) (kinds required)
  , all (`elem` items candidate) (items required) ]

data Rule = Rule !(Object -> Parser Signal) ![EventType] ![Text]
data EventCatalog = EventCatalog !(Set.Set EventType) !(Map.Map (Bool, Text) Rule)

declared :: EventCatalog -> Set.Set EventType
declared (EventCatalog names _) = names

compatible :: EventCatalog -> Set.Set EventType
compatible = Map.keysSet . capabilities

capabilities :: EventCatalog -> Map.Map EventType Support
capabilities (EventCatalog _ rules) = Map.fromList $
  [(Started, legacySupport Started) | Map.member (False, "turn/started") rules] ++
  [(Finished, Support ending [] []) | not (null ending)] ++
  [(NeedsAttention, Support [] attention []) | not (null attention)] ++
  [(Progress, Support [] progress itemCompleted) | not (null progress)] ++
  [(NativeItemStarted, Support [] ["item_started"] itemStarted) | not (null itemStarted)]
  where
    values method = case Map.lookup (False, method) rules of
      Just (Rule _ _ permitted) -> permitted
      Nothing -> []
    ending = values "turn/completed"
    itemStarted = values "item/started"
    itemCompleted = values "item/completed"
    progress = ["plan_updated" | Map.member (False, "turn/plan/updated") rules] ++
               ["item_completed" | not (null itemCompleted)]
    kindsDeclared = values "thread/status/changed" ++
      [kind | ((True,_), Rule _ events permitted) <- Map.toList rules,
              NeedsAttention `elem` events, kind <- permitted]
    attention = filter (`elem` kindsDeclared) attentionKinds

-- Observation time controls queue age, occurrence time controls subscription eligibility.
type Ingress = UTCTime -> UTCTime -> Signal -> STM ()
data Capture = Capture
  { beginCapture :: EventCatalog -> STM (Ingress, STM ())
  , reconciliationDrop :: STM ()
  }

data Signal
  = Turn !Text !Text !Text
  | Item !EventType !Text !Text !Text !Text
  | Plan !Text !Text !Int !Int !Int
  | Flags !Text ![Text] !Bool
  | Callback !Text !(Maybe Text) !Text !RequestId
  | Resolved !Text !RequestId
  deriving (Eq, Show)

-- Validate only the fields the projections read. Each item type must have
-- its own declared tag and string ID in the same upstream variant.
compileEvents :: Documents -> (EventCatalog, [Text])
compileEvents docs = (EventCatalog sourceEvents rules, problems)
  where
    sources = [(request, file, discoverServerParams docs file) | (request, file) <-
      [(False, "ServerNotification.json"), (True, "ServerRequest.json")]]
    compile request declaredMethods (method, pathSamples, parser, eventTypes) =
      case [entry | (name, entry) <- declaredMethods, name == method] of
        [] -> Left (method <> " absent")
        [(location, raw)] ->
          let checks samples = all (\(path, sample) -> fieldCompatible location raw path sample) samples
              permitted = case method of
                "item/started" -> itemVariants location raw
                "item/completed" -> itemVariants location raw
                "turn/completed" -> filter (\label -> checks [(["turn","status"], String label)]) terminal
                "thread/status/changed" -> [kind | (flag, kind) <- flags, checks [(["status","activeFlags","[]"], String flag)]]
                _ -> maybe [] pure (lookup method callbacks)
              partial = method `elem` ["item/started", "item/completed", "turn/completed", "thread/status/changed"]
          in if checks pathSamples && (not partial || not (null permitted))
            then Right ((request, method), Rule parser eventTypes permitted)
            else Left (method <> " is incompatible with the event projection")
        _ -> Left (method <> " has duplicate declarations")
    fieldCompatible location raw path sample =
      any (\(file, value) -> case closeSchema docs file value of
        Right c -> case validateSchema c sample of Valid _ -> True; _ -> False
        Left _ -> False) (fieldNodes 24 location raw path)
    itemVariants location raw = filter (\kind -> any (candidate kind) variants) itemTypes
      where
        variants = concatMap (uncurry (variantsOf 16)) (fieldNodes 24 location raw ["item"])
        candidate kind (file, value) =
          fieldCompatible file value ["id"] (String "example") &&
          fieldCompatible file value ["type"] (String kind) && tagged file value
        tagged file value = any tagLeaf (fieldNodes 12 file value ["type"])
        tagLeaf (file, rawTag) = case resolve docs file rawTag of
          Right (_, Object o) -> KM.member "const" o || KM.member "enum" o
          _ -> False
    fieldNodes :: Int -> FilePath -> Value -> [Key.Key] -> [(FilePath, Value)]
    fieldNodes n location raw path
      | n <= 0 = []
      | otherwise = case resolve docs location raw of
          Right (file, value) | null path -> [(file, value)]
          Right (file, Object o) | key : rest <- path ->
            concatMap (\node -> fieldNodes (n - 1) file node rest) (field key o)
              ++ concatMap (\node -> fieldNodes (n - 1) file node path) (alternatives o)
          _ -> []
    variantsOf :: Int -> FilePath -> Value -> [(FilePath, Value)]
    variantsOf n location raw = case resolve docs location raw of
      Right (file, value@(Object o)) | n > 0 -> case alternatives o of
        [] -> [(file, value)]
        branches -> concatMap (variantsOf (n - 1) file) branches
      _ -> []
    field "[]" o = maybe [] pure (KM.lookup "items" o)
    field key o = case KM.lookup "properties" o of
      Just (Object fields) -> maybe [] pure (KM.lookup key fields)
      _ -> []
    alternatives o = [branch | key <- ["oneOf", "anyOf"], Just (Array xs) <- [KM.lookup key o],
                            branch <- V.toList xs]
    results = concatMap (\(request, file, declarations) -> case declarations of
      Left _ -> [Left (T.pack file <> " unavailable or incompatible")]
      Right native -> map (compile request native) (if request then requestPolicy else notificationPolicy)) sources
    sourceEvents = Set.fromList [event | (request, _, Right methods) <- sources,
      (method, _, _, events) <- if request then requestPolicy else notificationPolicy,
      any ((== method) . fst) methods, event <- events]
    rules = Map.fromList [r | Right r <- results]
    problems = [p | Left p <- results]

type Policy = (Text, [([Key.Key], Value)], Object -> Parser Signal, [EventType])

notificationPolicy :: [Policy]
notificationPolicy =
  [ ("turn/started", turnShape "inProgress", turnSignal ["inProgress"], [Started])
  , ("turn/completed", threadKey ++ [(["turn", "id"], String "example")], turnSignal terminal, [Finished])
  , ("item/started", itemShape, itemSignal NativeItemStarted, [NativeItemStarted])
  , ("item/completed", itemShape, itemSignal Progress, [Progress])
  , ("turn/plan/updated", keys ++ [(["plan", "[]", "status"], String label) | label <- planStates], parsePlan, [Progress])
  , ("thread/status/changed", threadKey ++ [(["status","type"], String "active")], parseStatus, [NeedsAttention])
  , ("serverRequest/resolved", threadKey, \o -> Resolved <$> ident o "threadId" <*> (o .: "requestId" >>= boundedRequestId), [])
  ]
  where
    turnShape label = threadKey ++ [(["turn", "id"], String "example"), (["turn", "status"], String label)]
    itemShape = keys

requestPolicy :: [Policy]
requestPolicy =
  [ (method, threadKey, pending kind, [NeedsAttention])
  | (method, kind) <- callbacks
  ]
  where
    pending kind o = do
      thread <- ident o "threadId"
      turn <- o .:? "turnId" >>= traverse safeId
      pure (Callback thread turn kind RequestIdNull)

callbacks, flags :: [(Text, Text)]
callbacks =
  [ ("item/commandExecution/requestApproval", "approval"), ("item/fileChange/requestApproval", "approval")
  , ("item/permissions/requestApproval", "approval"), ("item/tool/requestUserInput", "user_input")
  , ("mcpServer/elicitation/request", "user_input")
  ]
flags = [("waitingOnApproval", "approval"), ("waitingOnUserInput", "user_input")]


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

historyTurn :: UTCTime -> UTCTime -> Text -> Value -> Maybe (UTCTime, Signal)
historyTurn since observedAt thread = parseMaybe $ withObject "turn" $ \fields -> do
  signal <- parseTurn thread ("inProgress" : terminal) fields
  occurred <- case signal of
    Turn _ _ "inProgress" -> pure observedAt
    _ -> do
      seconds <- fields .: "completedAt" :: Parser Integer
      let time = posixSecondsToUTCTime (fromIntegral seconds)
      -- Old terminal rows can appear on a new activity signal for the same thread.
      guard (seconds > 0 && time >= max since (addUTCTime (-45) observedAt) && time <= observedAt)
      pure time
  pure (occurred, signal)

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
  active <- status .:? "activeFlags" .!= ([] :: [Text])
  pure (Flags thread (mapMaybe (`lookup` flags) active) (tag == "active"))

statusSignal :: Text -> Value -> Maybe Signal
statusSignal thread = parseMaybe (withObject "status" (readFlags thread))

project :: EventCatalog -> JsonRpcMessage -> Maybe Signal
project (EventCatalog _ rules) message = do
  (request, method, params, rid) <- case message of
    JsonRpcMessageNotification n -> Just (False, notificationMethod n, notificationParams n, RequestIdNull)
    JsonRpcMessageRequest r -> Just (True, requestMethod r, requestParams r, requestId r)
    _ -> Nothing
  Rule parser _ permitted <- Map.lookup (request, method) rules
  Object fields <- params
  value <- parseMaybe parser fields
  actualId <- parseMaybe boundedRequestId rid
  case value of
    Item _ _ _ _ kind -> value <$ guard (kind `elem` permitted)
    Turn _ _ status | method == "turn/completed" -> value <$ guard (status `elem` permitted)
    Flags thread active running -> pure (Flags thread (filter (`elem` permitted) active) running)
    Callback thread turn kind _ -> pure (Callback thread turn kind actualId)
    _ -> pure value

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

legacySupport :: EventType -> Support
legacySupport Started = Support ["inProgress"] [] []
legacySupport Finished = Support terminal [] []
legacySupport NeedsAttention = Support [] attentionKinds []
legacySupport Progress = Support [] progressKinds itemTypes
legacySupport NativeItemStarted = Support [] ["item_started"] itemTypes

grant :: EventType -> Support -> Object -> Maybe Support
grant event available args = do
  Filter _ requestedStatuses requestedKinds requestedItems <- parseMaybe (filterFor event) args
  let includeOr use defaults = if null use then defaults else use
      acceptedKinds = includeOr requestedKinds (kinds available)
      picksItems = any (`elem` ["item_completed", "item_started"]) acceptedKinds
      acceptedItems = if picksItems then includeOr requestedItems (items available) else []
      requested = Support (includeOr requestedStatuses (statuses available)) acceptedKinds acceptedItems
  guard (supports available requested && (null requestedItems || all (`elem` items available) requestedItems))
  pure requested

allows :: Support -> Observation -> Bool
allows scope event = matches "status" (statuses scope) && matches "kind" (kinds scope) && matches "itemType" (items scope)
  where
    matches key permitted = case KM.lookup key (eventFields event) of
      Nothing -> True
      Just (String value) -> value `elem` permitted
      _ -> False

eventDefinitions :: Map.Map EventType Support -> [Value]
eventDefinitions available = [definition e scope | (e, scope) <- Map.toAscList available]
  where
    definition event scope = object
      [ "name" .= eventName event, "description" .= description event, "delivery" .= [String "webhook"]
      , "inputSchema" .= shape [] [(key, filterSchema scope key) | key <- allowed event, key /= "itemTypes" || not (null (items scope))]
      , "payloadSchema" .= shape (required event) (payloadFields event scope)
      ]
    description Started = String "A visible Codex turn began."
    description Finished = String "A visible Codex turn ended. Filter by conversation or terminal state."
    description NeedsAttention = String "Codex signaled a new approval or input episode. Inspect the conversation in an official client."
    description Progress = String "Opt in to plan count changes or completed items. Item-type filters apply to item events."
    description NativeItemStarted = String "Opt in to observed native item starts. Includes only identifiers and item type."
    filterSchema _ "threadId" = string
    filterSchema scope "statuses" = many (statuses scope)
    filterSchema scope "kinds" = many (kinds scope)
    filterSchema scope _ = many (items scope)
    payloadFields event scope = [("threadId", string), ("turnId", string)] ++ case event of
      Started -> [("status", enum ["inProgress"])]
      Finished -> [("status", enum (statuses scope))]
      NeedsAttention -> [("kind", enum (kinds scope)), ("source", enum ["thread_status", "server_request"])]
      Progress -> [("kind", enum (kinds scope))]
        ++ [p | "item_completed" `elem` kinds scope, p <- [("itemId", string), ("itemType", enum (items scope))]]
        ++ [p | "plan_updated" `elem` kinds scope, p <- [("planStepsCompleted", count), ("planStepsInProgress", count), ("planStepsTotal", count)]]
      NativeItemStarted -> [("kind", enum ["item_started"]), ("itemId", string), ("itemType", enum (items scope))]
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
