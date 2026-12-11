module JsonRpc
  ( RequestId (..), JsonRpcRequest (..), JsonRpcNotification (..)
  , JsonRpcResponse (..), JsonRpcError (..), JsonRpcMessage (..)
  , makeSuccessResponse, makeErrorResponse, makeNotification
  , parseMessage, wireValue
  ) where

import Control.Monad (unless, when)
import Data.Aeson
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (Parser)
import Data.Scientific (toBoundedInteger)
import Data.Text (Text)

data RequestId = RequestIdText Text | RequestIdNumber Int | RequestIdNull
  deriving (Eq, Ord, Show)

instance ToJSON RequestId where
  toJSON (RequestIdText t) = toJSON t
  toJSON (RequestIdNumber n) = toJSON n
  toJSON RequestIdNull = Null

instance FromJSON RequestId where
  parseJSON (String t) = pure (RequestIdText t)
  parseJSON (Number n) = maybe (fail "Expected integral request ID") (pure . RequestIdNumber) (toBoundedInteger n)
  parseJSON Null = pure RequestIdNull
  parseJSON _ = fail "Invalid request ID"

data JsonRpcRequest = JsonRpcRequest
  { requestId :: RequestId, requestMethod :: Text, requestParams :: Maybe Value }
  deriving (Eq, Show)

data JsonRpcNotification = JsonRpcNotification
  { notificationMethod :: Text, notificationParams :: Maybe Value }
  deriving (Eq, Show)

data JsonRpcError = JsonRpcError
  { errorCode :: Int, errorMessage :: Text, errorData :: Maybe Value }
  deriving (Eq, Show)

instance ToJSON JsonRpcError where
  toJSON (JsonRpcError code message details) =
    object (["code" .= code, "message" .= message] ++ ["data" .= d | Just d <- [details]])

data JsonRpcResponse = JsonRpcResponse
  { responseId :: RequestId, responseOutcome :: Either JsonRpcError Value }
  deriving (Eq, Show)

data JsonRpcMessage = JsonRpcMessageRequest JsonRpcRequest
                    | JsonRpcMessageNotification JsonRpcNotification
                    | JsonRpcMessageResponse JsonRpcResponse
  deriving (Eq, Show)

makeNotification :: Text -> Maybe Value -> JsonRpcNotification
makeNotification = JsonRpcNotification

makeSuccessResponse :: RequestId -> Value -> JsonRpcResponse
makeSuccessResponse i = JsonRpcResponse i . Right

makeErrorResponse :: RequestId -> JsonRpcError -> JsonRpcResponse
makeErrorResponse i = JsonRpcResponse i . Left

wireValue :: Bool -> JsonRpcMessage -> Value
wireValue mcp message = object (["jsonrpc" .= String "2.0" | mcp] ++ fields)
  where
    fields = case message of
      JsonRpcMessageRequest req -> ["id" .= requestId req] ++ method (requestMethod req) (requestParams req)
      JsonRpcMessageNotification note -> method (notificationMethod note) (notificationParams note)
      JsonRpcMessageResponse (JsonRpcResponse i result) ->
        ["id" .= i, either ("error" .=) ("result" .=) result]
    method name params = ["method" .= name] ++ ["params" .= p | Just p <- [params]]

parseMessage :: Bool -> Value -> Parser JsonRpcMessage
parseMessage mcp = withObject "JSON-RPC message" $ \fields -> do
  case KM.lookup "jsonrpc" fields of
    Just (String "2.0") -> pure ()
    Nothing | not mcp -> pure ()
    _ -> fail "Unexpected JSON-RPC version"
  let params = KM.lookup "params" fields
      result = KM.lookup "result" fields
      err = KM.lookup "error" fields
      identifier = do
        i <- fields .: "id"
        when (i == RequestIdNull) (fail "Null request ID")
        pure i
  case (KM.member "method" fields, KM.member "id" fields) of
    (True, hasId) -> do
      unless (result == Nothing && err == Nothing) (fail "Method message carries response fields")
      name <- fields .: "method"
      if hasId
        then JsonRpcMessageRequest . (\i -> JsonRpcRequest i name params) <$> identifier
        else pure (JsonRpcMessageNotification (makeNotification name params))
    (False, True) -> do
      unless (params == Nothing) (fail "Response carries parameters")
      i <- identifier
      outcome <- case (result, err) of
        (Just value, Nothing) -> pure (Right value)
        (Nothing, Just errorObject) -> Left <$> withObject "JSON-RPC error"
          (\o -> JsonRpcError <$> o .: "code" <*> o .: "message" <*> pure (KM.lookup "data" o)) errorObject
        _ -> fail "Expected exactly one result or error"
      pure (JsonRpcMessageResponse (JsonRpcResponse i outcome))
    _ -> fail "Expected a method or response ID"
