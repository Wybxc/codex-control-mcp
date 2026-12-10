{-# LANGUAGE NoPolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RoleAnnotations #-}
module Schema
  ( Tool, toolName, toolMethod, toolDescription, toolCodec
  , Registry, SomeProtocol, withRegistry, registryTools, lookupTool, loadRegistry, compileRegistry
  , ParamCodec, inputSchema, decodeArguments, encodeArguments
  , AuthorizedRequest, CallError (..), authorize, requestParts
  ) where

import Control.Applicative ((<|>))
import Control.Monad (foldM, forM_, unless, when)
import Data.Aeson
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (Parser, parseEither)
import Data.Char (isAsciiLower, isAsciiUpper, isDigit, toLower)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import SchemaDocument
import ToolPolicy

type role Tool nominal
data Tool protocol = Tool Text MethodName Text ParamCodec deriving (Eq, Show)

toolName :: Tool protocol -> Text
toolName (Tool name _ _ _) = name

toolMethod :: Tool protocol -> MethodName
toolMethod (Tool _ method _ _) = method

toolDescription :: Tool protocol -> Text
toolDescription (Tool _ _ description _) = description

toolCodec :: Tool protocol -> ParamCodec
toolCodec (Tool _ _ _ codec) = codec

type role Registry nominal
newtype Registry protocol = Registry (Map Text (Tool protocol))
data SomeProtocol = forall protocol. SomeProtocol (Registry protocol)

instance Eq SomeProtocol where
  SomeProtocol left == SomeProtocol right = signature left == signature right
    where
      signature = map (\t -> (toolName t, toolMethod t, toolDescription t, toolCodec t)) . registryTools

withRegistry :: SomeProtocol -> (forall protocol. Registry protocol -> a) -> a
withRegistry (SomeProtocol registry) run = run registry

registryTools :: Registry protocol -> [Tool protocol]
registryTools (Registry tools) = Map.elems tools

lookupTool :: Text -> Registry protocol -> Maybe (Tool protocol)
lookupTool name (Registry tools) = Map.lookup name tools

data RequestSpec = RequestSpec MethodName (Maybe Text) ParameterSpec
data ParameterSpec = Absent | Required FilePath Value | Optional FilePath Value

data ParamCodec = EmptyCodec | ObjectCodec ObjectSchema | RequiredCodec ClosedSchema | OptionalCodec ClosedSchema
  deriving (Eq, Show)

codecSchema :: ParamCodec -> ObjectSchema
codecSchema EmptyCodec = emptyObject
codecSchema (ObjectCodec witness) = witness
codecSchema (RequiredCodec schema) = wrappedObject True schema
codecSchema (OptionalCodec schema) = wrappedObject False schema

inputSchema :: ParamCodec -> Object
inputSchema = objectValue . codecSchema

decodeArguments :: ParamCodec -> Object -> Validation (Maybe Value)
decodeArguments codec arguments = extract <$> validateObject (codecSchema codec) arguments
  where
    extract fields = case codec of
      EmptyCodec -> Nothing
      ObjectCodec _ -> Just (Object fields)
      RequiredCodec _ -> KM.lookup "params" fields
      OptionalCodec _ -> KM.lookup "params" fields

-- Inverse representation map. Validate through the same object witness before
-- exposing fields. The runtime path only needs decodeArguments.
encodeArguments :: ParamCodec -> Maybe Value -> Validation Object
encodeArguments codec params = case (codec, params) of
  (EmptyCodec, Nothing) -> check KM.empty
  (ObjectCodec _, Just (Object fields)) -> check fields
  (RequiredCodec _, Just field) -> check (KM.singleton "params" field)
  (OptionalCodec _, Just field) -> check (KM.singleton "params" field)
  (OptionalCodec _, Nothing) -> check KM.empty
  _ -> Invalid "Parameter representation does not match the codec."
  where
    check = validateObject (codecSchema codec)

type role AuthorizedRequest nominal
data AuthorizedRequest protocol = AuthorizedRequest !MethodName !(Maybe Value)

data CallError = UnknownTool Text | InvalidArguments Text | ValidationExhausted deriving (Eq, Show)

authorize :: Policy -> Registry protocol -> Text -> Object -> Either CallError (AuthorizedRequest protocol)
authorize policy registry name arguments =
  case lookupTool name registry of
    Just tool | authorizedMethod policy (toolMethod tool) ->
      case decodeArguments (toolCodec tool) arguments of
        Valid params -> Right (AuthorizedRequest (toolMethod tool) params)
        Invalid reason -> Left (InvalidArguments reason)
        ResourceExhausted -> Left ValidationExhausted
    _ -> Left (UnknownTool name)

requestParts :: AuthorizedRequest protocol -> (Text, Maybe Value)
requestParts (AuthorizedRequest method params) = (methodText method, params)

loadRegistry :: FilePath -> IO SomeProtocol
loadRegistry directory =
  loadDocuments directory >>= either (ioError . userError) pure . compileRegistry

compileRegistry :: Documents -> Either String SomeProtocol
compileRegistry documents = do
  let file = "ClientRequest.json"
  root <- lookupTarget documents (file, [])
  (variantFile, union) <- resolve documents file root
  variants <- parseEither (withObject file requestVariants) union
  SomeProtocol . Registry <$> foldM (addTool variantFile) Map.empty variants
  where
    addTool file registry variant = do
      RequestSpec method description params <- elaborate documents file variant
      let rpc = methodText method
          name = "codex_" <> T.map sanitize rpc
          failMethod message = Left (T.unpack rpc <> ": " <> message)
      when (T.length name > 128) (failMethod "Invalid MCP tool name")
      case Map.lookup name registry of
        Just previous -> failMethod ("Tool name collides with " <> T.unpack (methodText (toolMethod previous)))
        Nothing -> do
          (codec, paramDescription) <- either failMethod Right (compileParams documents (parameterPolicy method) params)
          let fallback = "Call the Codex App Server method " <> rpc <> "."
              summary = fromMaybe fallback (nonblank description <|> nonblank paramDescription)
          pure (Map.insert name (Tool name method summary codec) registry)
    sanitize c | isAsciiLower c || isAsciiUpper c || isDigit c = toLower c
               | otherwise = '_'
    nonblank = (>>= \t -> if T.null (T.strip t) then Nothing else Just t)

requestVariants :: Object -> Parser [Value]
requestVariants o = do
  onlyFields ["$schema", "definitions", "title", "description", "$comment", "oneOf", "anyOf"] o
  variants <- case (KM.lookup "oneOf" o, KM.lookup "anyOf" o) of
    (Just variants, Nothing) -> parseJSON variants
    (Nothing, Just variants) -> parseJSON variants
    _ -> fail "Expected one RPC variant union (oneOf or anyOf)"
  when (null variants) (fail "Expected at least one RPC variant")
  pure variants

elaborate :: Documents -> FilePath -> Value -> Either String RequestSpec
elaborate docs file raw = do
  (location, value) <- resolve docs file raw
  (methodSchema, description, identifierSchema, params) <- parseEither (withObject "RPC envelope" (requestShape location)) value
  (_, methodValue) <- resolve docs location methodSchema
  method <- parseEither (withObject "RPC method" parseMethod) methodValue >>= methodName
  forM_ identifierSchema $ \schema -> do
    closed <- closeSchema docs location schema
    unless (acceptsIntegerIds closed) $
      Left ("Unsupported Codex request ID schema for " <> T.unpack (methodText method))
  pure (RequestSpec method description params)

requestShape :: FilePath -> Object -> Parser (Value, Maybe Text, Maybe Value, ParameterSpec)
requestShape file o = do
  onlyFields ["$schema", "definitions", "title", "description", "$comment", "type",
    "properties", "required", "additionalProperties"] o
  expectType "object" o
  properties <- o .: "properties"
  onlyFields ["method", "id", "params"] properties
  method <- properties .: "method"
  required <- o .:? "required" .!= []
  unless (all (`elem` ["method", "id", "params" :: Text]) required) $
    fail "Unsupported required RPC envelope field"
  noExtras <- not <$> (o .:? "additionalProperties" .!= True)
  let identifier = KM.lookup "id" properties
      hasParams = "params" `elem` required
  when ((noExtras || "id" `elem` required) && identifier == Nothing) $
    fail "RPC envelope requires an ID schema"
  params <- case KM.lookup "params" properties of
    Just raw -> pure (if hasParams then Required file raw else Optional file raw)
    Nothing | hasParams -> fail "Required RPC params have no schema"
            | otherwise -> pure Absent
  (method,,identifier,params) <$> o .:? "description"

expectType :: Text -> Object -> Parser ()
expectType expected o = forM_ (KM.lookup "type" o) $ \declared ->
  unless (declared == String expected) (fail ("Expected schema type " <> T.unpack expected))

parseMethod :: Object -> Parser Text
parseMethod o = do
  onlyFields ["type", "title", "description", "$comment", "const", "enum"] o
  expectType "string" o
  case (KM.lookup "const" o, KM.lookup "enum" o) of
    (Just value, Nothing) -> parseJSON value
    (Nothing, Just values) -> do
      methods <- parseJSON values
      case methods of
        [name] -> pure name
        _ -> fail "Expected one RPC method per variant"
    _ -> fail "Expected exactly one method const or enum"
compileParams :: Documents -> Maybe LocalSchema -> ParameterSpec -> Either String (ParamCodec, Maybe Text)
compileParams _ _ Absent = pure (EmptyCodec, Nothing)
compileParams docs policy (Optional file schema) = compile docs policy file schema False
compileParams docs policy (Required file schema) = compile docs policy file schema True

compile :: Documents -> Maybe LocalSchema -> FilePath -> Value -> Bool -> Either String (ParamCodec, Maybe Text)
compile docs policy file schema required = do
  upstream <- closeSchema docs file schema
  let effective = maybe upstream (intersectPolicy upstream) policy
      codec | required = maybe (RequiredCodec effective) ObjectCodec (objectOnly effective)
            | otherwise = OptionalCodec effective
  pure (codec, schemaDescription upstream)
