module ToolPolicy
  ( MethodName, methodName, methodText
  , ControlBoundary (..), Control (..), controlMethods, controlDescription
  , appServerDocs, appServerMarkdown, codexReleases, toolNameFor
  ) where

import Data.Aeson (Value (..), ToJSON (..))
import qualified Data.Aeson.KeyMap as KM
import Data.Char (isAsciiLower, isAsciiUpper, isDigit, isSpace, isControl, toLower)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import SchemaDocument
  (LocalSchema, anyValue, literal, stringValue, integerValue, booleanValue, nullable, arrayOf, closedObject)

newtype MethodName = MethodName Text
  deriving (Eq, Ord, Show)

methodText :: MethodName -> Text
methodText (MethodName name) = name

instance ToJSON MethodName where
  toJSON = toJSON . methodText

methodName :: Text -> Either String MethodName
methodName name
  | T.null name || name == "*" || T.any (\c -> isSpace c || isControl c) name =
      Left "Expected an exact RPC method name"
  | otherwise = Right (MethodName name)

data ControlBoundary = NativeControl | RestrictedObject LocalSchema

data Control = Control
  { controlBoundary :: ControlBoundary
  , controlGuide :: Text
  , controlAnchor :: Maybe Text
  }

appServerDocs, appServerMarkdown, codexReleases :: Text
appServerDocs = "https://learn.chatgpt.com/docs/app-server"
appServerMarkdown = appServerDocs <> ".md"
codexReleases = "https://github.com/openai/codex/releases"

toolNameFor :: MethodName -> Text
toolNameFor method = "codex_" <> T.map sanitize (methodText method)
  where
    sanitize c | isAsciiLower c || isAsciiUpper c || isDigit c = toLower c
               | otherwise = '_'

controlDescription :: MethodName -> Control -> Text
controlDescription method control = controlGuide control <> " App Server (" <> methodText method <> "): "
  <> appServerDocs <> maybe "" ("#" <>) (controlAnchor control)

-- This table follows the native Codex control contracts. Keep execution
-- settings, history, callbacks and identity management outside the bridge.
controlMethods :: Map MethodName Control
controlMethods = Map.fromList
  [ native "thread/list" (Just "list-threads-with-pagination--filters")
      "Find stored threads. Use data[].id as threadId and pass nextCursor as cursor for more results. Set archived to true to find archived threads."
  , native "thread/read" (Just "read-a-stored-thread-without-resuming")
      "Read a stored thread by threadId without resuming it. Check thread.status. Use codex_turn_wait for a specific turn, or includeTurns on legacy stored threads. Ephemeral history is unavailable."
  , native "thread/loaded/list" (Just "list-loaded-threads")
      "List thread IDs currently loaded by Codex. Use codex_thread_list to find stored threads outside the loaded set."
  , native "thread/turns/list" (Just "list-thread-turns")
      "Page stored turn history by threadId. Pass nextCursor as cursor for older turns. Use codex_turn_wait for a specific turn, including ephemeral turns observed by this bridge."
  , native "thread/items/list" (Just "list-thread-items")
      "Page stored thread items where supported. Use codex_thread_turns_list for stored turns or codex_turn_wait for the final answer."
  , native "thread/items/read" (Just "list-thread-items")
      "Read specific stored items by threadId, turnId, and itemIds. Use codex_thread_items_list to find item IDs."
  , native "project/list" Nothing
      "List known projects. Use a project ID with codex_project_read or associate it with a new thread using codex_thread_start."
  , native "project/read" Nothing
      "Read a known project by projectId. Use codex_project_list to find project IDs."
  , native "model/list" (Just "list-models-modellist")
      "List models from the configured provider. Use a returned model identifier when selecting a model for a new thread or turn."
  , native "thread/name/set" Nothing
      "Set the display name of a loaded or stored thread by threadId. Its ID remains the same."
  , native "thread/archive" (Just "archive-a-thread")
      "Archive a stored thread by threadId. It may also archive descendants. Find archived threads with codex_thread_list and archived set to true."
  , native "thread/unarchive" (Just "unarchive-a-thread")
      "Restore an archived thread by threadId. Resume it before submitting a new task if it is not loaded."
  , native "thread/goal/get" goal
      "Read the persistent Goal for a threadId. Use thread or turn state to monitor an individual task."
  , native "turn/interrupt" (Just "interrupt-a-turn")
      "Request interruption using threadId and the active turnId. Check codex_turn_wait for the final status. Interruption does not undo effects."
  -- Explicit cwd can persist project trust on the native start path.
  -- projectId associates an existing project; model uses the native provider.
  , restricted "thread/start" thread
      "Create a thread. Use thread.id as threadId with codex_turn_start to submit a task. projectId associates an existing project; execution settings come from Codex."
      (fields
      [("ephemeral", nullable booleanValue), ("projectId", nullable stringValue), ("model", nullable stringValue)])
  , restricted "thread/resume" thread
      "Resume a stored thread by threadId. Use thread.id with codex_turn_start to submit a task when no turn is active."
      (fields
      [threadId, ("excludeTurns", nullable booleanValue), ("initialTurnsPage", nullable initialTurnsPage)])
  , restricted "turn/start" (Just "start-a-turn")
      "Submit text input to an existing threadId, or omit threadId on compatible schemas to create a normal thread. Set waitMs up to 15000 to also wait for the answer. Save threadId and turnId for codex_turn_wait."
      (fields
      [ threadId, clientMessage, ("model", nullable stringValue), ("effort", nullable stringValue)
      , ("outputSchema", anyValue), ("input", textInput)
      ])
  , restricted "turn/steer" (Just "steer-an-active-turn")
      "Send additional text input to an active turn. Supply threadId and set expectedTurnId to the active turn ID. Use codex_turn_wait for the returned turnId."
      (fields [threadId, ("expectedTurnId", stringValue), clientMessage, ("input", textInput)])
  -- The native user origin records explicit human action. Forward only
  -- automatic provenance (or absence) through this shared endpoint.
  , restricted "thread/goal/set" goal
      "Create or update the persistent Goal for threadId. Supply an objective to create it. Omit origin or use automatic if exposed. Use codex_turn_start to submit an individual task."
      (fields
      [threadId, ("objective", nullable stringValue), ("status", nullable stringValue),
       ("tokenBudget", nullable integerValue), ("origin", automatic)])
  , restricted "thread/goal/clear" goal
      "Clear the persistent Goal for threadId. Omit origin or use automatic if exposed. Use codex_turn_interrupt to request interruption of an active turn."
      (fields [threadId, ("origin", automatic)])
  ]
  where
    native name anchor guide = (MethodName name, Control NativeControl guide anchor)
    restricted name anchor guide boundary = (MethodName name, Control (RestrictedObject boundary) guide anchor)
    goal = Just "manage-a-thread-goal"
    thread = Just "start-or-resume-a-thread"
    fields entries = closedObject (KM.fromList entries) []
    threadId = ("threadId", stringValue)
    clientMessage = ("clientUserMessageId", nullable stringValue)
    automatic = literal (String "automatic")
    initialTurnsPage = fields
      [("itemsView", nullable stringValue), ("limit", nullable integerValue), ("sortDirection", nullable stringValue)]
    textInput = arrayOf $ closedObject
      (KM.fromList [("type", literal (String "text")), ("text", stringValue), ("text_elements", arrayOf textElement)])
      ["type"]
    textElement = closedObject (KM.fromList [("byteRange", byteRange), ("placeholder", nullable stringValue)]) ["byteRange"]
    byteRange = closedObject (KM.fromList [("start", integerValue), ("end", integerValue)]) ["start", "end"]
