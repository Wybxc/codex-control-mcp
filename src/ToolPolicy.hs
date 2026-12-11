module ToolPolicy
  ( MethodName, methodName, methodText
  , ControlBoundary (..), controlMethods
  ) where

import Data.Aeson (Value (..), ToJSON (..))
import qualified Data.Aeson.KeyMap as KM
import Data.Char (isSpace, isControl)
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

-- This table follows the native Codex control contracts. Keep execution
-- settings, history, callbacks and identity management outside the bridge.
controlMethods :: Map MethodName ControlBoundary
controlMethods = Map.fromList $ map (\name -> (MethodName name, NativeControl))
  [ "thread/list", "thread/read", "thread/loaded/list"
  , "thread/turns/list", "thread/items/list", "thread/items/read"
  , "project/list", "project/read", "model/list"
  , "thread/name/set", "thread/archive", "thread/unarchive"
  , "thread/goal/get", "turn/interrupt"
  ] ++ map (\(name, boundary) -> (MethodName name, RestrictedObject boundary))
  -- Explicit cwd can persist project trust on the native start path.
  -- projectId associates an existing project; model uses the native provider.
  [ ("thread/start", fields
      [("ephemeral", nullable booleanValue), ("projectId", nullable stringValue), ("model", nullable stringValue)])
  , ("thread/resume", fields
      [threadId, ("excludeTurns", nullable booleanValue), ("initialTurnsPage", nullable initialTurnsPage)])
  , ("turn/start", fields
      [ threadId, clientMessage, ("model", nullable stringValue), ("effort", nullable stringValue)
      , ("outputSchema", anyValue), ("input", textInput)
      ])
  , ("turn/steer", fields [threadId, ("expectedTurnId", stringValue), clientMessage, ("input", textInput)])
  -- The native user origin records explicit human action. Forward only
  -- automatic provenance (or absence) through this shared endpoint.
  , ("thread/goal/set", fields
      [threadId, ("objective", nullable stringValue), ("status", nullable stringValue),
       ("tokenBudget", nullable integerValue), ("origin", automatic)])
  , ("thread/goal/clear", fields [threadId, ("origin", automatic)])
  ]
  where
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
