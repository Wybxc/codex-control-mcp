module MCP.Tools (Tool (..), ToolResult (..), toolFeature, textResult, toolError) where

import Data.Aeson
import qualified Data.Aeson.KeyMap as KM
import Data.List (sortOn)
import Data.Text (Text)
import JsonRpc (JsonRpcError)
import MCP.Runtime

data Tool = Tool Text Text Object

instance ToJSON Tool where
  toJSON (Tool name description schema) =
    object ["name" .= name, "description" .= description, "inputSchema" .= schema]

data ToolResult = ToolResult
  { resultText :: Text
  , structuredContent :: Maybe Value
  , isError :: Bool
  }

textResult :: Text -> ToolResult
textResult content = ToolResult content Nothing False

toolError :: Text -> ToolResult
toolError content = ToolResult content Nothing True

toolFeature :: IO [Tool] -> (Text -> Object -> IO (Either JsonRpcError ToolResult)) -> Feature
toolFeature list call = Feature "tools" (KM.singleton "listChanged" (Bool True))
  [ Method "tools/list" Immediate unpaged (\_ () -> Right . sortOn name <$> list)
      (\context tools -> complete context ["tools" .= tools])
  , Method "tools/call" Cancellable parseCall (\_ (tool, args) -> call tool args) render
  ]
  where
    name (Tool n _ _) = n
    parseCall p = (,) <$> p .: "name" <*> p .:! "arguments" .!= KM.empty
    render context (ToolResult text structured err) = complete context $
      ["content" .= [object ["type" .= String "text", "text" .= text]], "isError" .= err] ++
      ["structuredContent" .= value | Just value <- [structured]]
