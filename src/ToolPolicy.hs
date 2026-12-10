module ToolPolicy
  ( MethodName, methodName, methodText
  , AllowPolicy (..), Policy (..), authorizedMethod, parameterPolicy
  ) where

import Data.Aeson (Value (..), ToJSON (..))
import qualified Data.Aeson.KeyMap as KM
import Data.Char (isSpace, isControl)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import SchemaDocument (LocalSchema, anyValue, literal, arrayOf, closedObject)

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

data AllowPolicy = DefaultMethods | ExplicitMethods (Set MethodName) | AllEligibleMethods
  deriving (Eq, Show)

data Policy = Policy
  { allow :: AllowPolicy
  , deny :: Set MethodName
  } deriving (Eq, Show)

authorizedMethod :: Policy -> MethodName -> Bool
authorizedMethod policy name =
  Set.member name eligible && Set.notMember name (deny policy) && case allow policy of
    DefaultMethods -> Set.member name defaultMethods
    ExplicitMethods selection -> Set.member name selection
    AllEligibleMethods -> True

defaultMethods :: Set MethodName
defaultMethods = methods
  [ "thread/list", "thread/read", "thread/start", "thread/resume"
  , "thread/goal/get", "thread/goal/set", "thread/goal/clear"
  , "thread/turns/list", "turn/start", "turn/steer", "turn/interrupt"
  ]

-- Each method's capability must be reviewed before it can be exposed. Direct
-- shell, filesystem, config, identity, and approval endpoints remain outside
-- the bridge regardless of which tools the current Codex binary describes.
eligible :: Set MethodName
eligible = defaultMethods <> methods
  [ "thread/name/set", "thread/archive", "thread/unarchive"
  , "thread/loaded/list", "thread/items/list", "thread/items/read"
  , "project/list", "project/read", "model/list"
  ]

methods :: [Text] -> Set MethodName
methods = Set.fromList . map MethodName

-- Unlisted fields can change the daemon's execution context. The compiler
-- intersects these restrictions with the Codex schema for both clients.
parameterPolicy :: MethodName -> Maybe LocalSchema
parameterPolicy (MethodName name) = case name of
  "thread/start" -> fields ["ephemeral"] []
  "thread/resume" -> fields ["threadId", "excludeTurns", "initialTurnsPage"] []
  "turn/start" -> fields ["threadId", "clientUserMessageId", "effort", "outputSchema"] [("input", textInput)]
  "turn/steer" -> fields ["threadId", "expectedTurnId", "clientUserMessageId"] [("input", textInput)]
  _ -> Nothing
  where
    fields names constrained =
      Just (closedObject (KM.fromList ([(key, anyValue) | key <- names] ++ constrained)) [])
    textInput = arrayOf $ closedObject
      (KM.fromList [("type", literal (String "text")), ("text", anyValue), ("text_elements", anyValue)])
      ["type"]
