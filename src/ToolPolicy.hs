module ToolPolicy
  ( MethodName, methodName, methodText
  , AllowPolicy (..), Policy (..), authorizedMethod, permittedFields
  ) where

import Data.Aeson (Object, Value (..), ToJSON (..), object, (.=))
import qualified Data.Aeson.KeyMap as KM
import Data.Char (isSpace, isControl)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T

newtype MethodName = MethodName { methodText :: Text }
  deriving (Eq, Ord, Show)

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
permittedFields :: MethodName -> Maybe Object
permittedFields (MethodName name) = case name of
  "thread/start" -> fields ["ephemeral"] []
  "thread/resume" -> fields ["threadId", "excludeTurns", "initialTurnsPage"] []
  "turn/start" -> fields ["threadId", "clientUserMessageId", "effort", "outputSchema"] ["input" .= textInput]
  "turn/steer" -> fields ["threadId", "expectedTurnId", "clientUserMessageId"] ["input" .= textInput]
  _ -> Nothing
  where
    fields names constrained = Just (KM.fromList ([(key, Bool True) | key <- names] ++ constrained))
    textInput = object
      [ "type" .= String "array"
      , "description" .= String "Text input. Local file references and other input types are excluded."
      , "items" .= object
          [ "type" .= String "object"
          , "properties" .= object
              [ "type" .= object ["const" .= String "text"]
              , "text" .= Bool True
              , "text_elements" .= Bool True
              ]
          , "required" .= [String "type"]
          , "additionalProperties" .= False
          ]
      ]
