module Schema
  ( ExecutableTool, toolName, toolDescription, toolCodec
  , Registry, registryTools, lookupTool, compileRegistry, catalogReport
  , ParamCodec, inputSchema, decodeArguments
  , AuthorizedRequest, CallError (..), authorize, requestParts
  ) where

import Control.Applicative ((<|>))
import Control.Monad (foldM, forM, forM_, unless, when)
import Data.Aeson
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (Parser, parseEither)
import Data.Char (isAsciiLower, isAsciiUpper, isDigit, toLower)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import SchemaDocument
import ToolPolicy

data ExecutableTool = ExecutableTool Text MethodName Text ParamCodec deriving (Eq, Show)

toolName :: ExecutableTool -> Text
toolName (ExecutableTool name _ _ _) = name

toolDescription :: ExecutableTool -> Text
toolDescription (ExecutableTool _ _ description _) = description

toolCodec :: ExecutableTool -> ParamCodec
toolCodec (ExecutableTool _ _ _ codec) = codec

newtype Registry = Registry (Map Text ExecutableTool) deriving (Eq, Show)

registryTools :: Registry -> [ExecutableTool]
registryTools (Registry tools) = Map.elems tools

lookupTool :: Text -> Registry -> Maybe ExecutableTool
lookupTool name (Registry tools) = Map.lookup name tools

data ParamCodec = NoParams | DirectObject ObjectSchema | RequiredParams ClosedSchema | OptionalParams ClosedSchema
  deriving (Eq, Show)

codecSchema :: ParamCodec -> ObjectSchema
codecSchema NoParams = emptyObject
codecSchema (DirectObject schema) = schema
codecSchema (RequiredParams schema) = wrappedObject True schema
codecSchema (OptionalParams schema) = wrappedObject False schema

inputSchema :: ParamCodec -> Object
inputSchema = objectValue . codecSchema

decodeArguments :: ParamCodec -> Object -> Validation (Maybe Value)
decodeArguments codec arguments = extract <$> validateObject (codecSchema codec) arguments
  where
    extract fields = case codec of
      NoParams -> Nothing
      DirectObject _ -> Just (Object fields)
      RequiredParams _ -> KM.lookup "params" fields
      OptionalParams _ -> KM.lookup "params" fields

data AuthorizedRequest = AuthorizedRequest !MethodName !(Maybe Value)

data CallError = UnknownTool Text | InvalidArguments Text | ValidationExhausted deriving (Eq, Show)

authorize :: ExecutableTool -> Object -> Either CallError AuthorizedRequest
authorize (ExecutableTool _ method _ codec) arguments = case decodeArguments codec arguments of
  Valid params -> Right (AuthorizedRequest method params)
  Invalid reason -> Left (InvalidArguments reason)
  ResourceExhausted -> Left ValidationExhausted

requestParts :: AuthorizedRequest -> (Text, Maybe Value)
requestParts (AuthorizedRequest method params) = (methodText method, params)

data DiscoveredMethod = DiscoveredMethod MethodName Text (Maybe Text) FilePath Object
data Selection = Excluded | Unsupported String | Executable ExecutableTool

compileRegistry :: Policy -> Documents -> Either String Registry
compileRegistry policy docs = do
  methods <- selectMethods policy docs
  Registry <$> foldM add Map.empty methods
  where
    add tools (_, Excluded) = Right tools
    add _ (DiscoveredMethod method _ _ _ _, Unsupported reason) =
      Left (T.unpack (methodText method) <> ": " <> reason)
    add tools (_, Executable tool) = Right (Map.insert (toolName tool) tool tools)

catalogReport :: Policy -> Documents -> Either String [Value]
catalogReport policy docs = map entry . sortOn name <$> selectMethods policy docs
  where
    name (DiscoveredMethod _ tool _ _ _, _) = tool
    entry (DiscoveredMethod method tool description _ _, outcome) =
      let (status, summary, detail) = case outcome of
            Excluded -> ("excluded", fallback, [])
            Unsupported reason -> ("unsupported", fallback, ["reason" .= reason])
            Executable compiled -> ("executable", toolDescription compiled, [])
          fallback = describe method description Nothing
      in object (["name" .= tool, "method" .= method, "description" .= summary,
                   "status" .= (status :: Text), "exposed" .= (status == "executable")] ++ detail)

selectMethods :: Policy -> Documents -> Either String [(DiscoveredMethod, Selection)]
selectMethods policy docs = do
  methods <- discoverMethods docs
  let candidates = [(method, authorizedMethod policy rpc) | method@(DiscoveredMethod rpc _ _ _ _) <- methods]
      names = Map.fromListWith (+) [(name, 1 :: Int) | (DiscoveredMethod _ name _ _ _, True) <- candidates]
      select (_, False) = Excluded
      select (candidate@(DiscoveredMethod _ name _ _ _), True)
        | T.length name > 128 = Unsupported "Invalid MCP tool name"
        | Map.lookup name names /= Just 1 = Unsupported ("Tool name collides with another selected method: " <> T.unpack name)
        | otherwise = either Unsupported Executable (compileTool docs candidate)
  pure [(method, select candidate) | candidate@(method, _) <- candidates]

discoverMethods :: Documents -> Either String [DiscoveredMethod]
discoverMethods docs = do
  let file = "ClientRequest.json"
  root <- lookupTarget docs (file, [])
  (variantFile, union) <- resolve docs file root
  variants <- parseEither (withObject file requestVariants) union
  forM variants $ \variant -> do
    (location, value) <- resolve docs variantFile variant
    envelope <- parseEither (withObject "RPC envelope" pure) value
    (methodSchema, description) <- parseEither discover envelope
    (_, methodValue) <- resolve docs location methodSchema
    method <- parseEither (withObject "RPC method" parseMethod) methodValue >>= methodName
    let name = "codex_" <> T.map sanitize (methodText method)
    pure (DiscoveredMethod method name description location envelope)
  where
    discover o = (,) <$> ((o .: "properties") >>= (.: "method")) <*> o .:! "description"
    sanitize c | isAsciiLower c || isAsciiUpper c || isDigit c = toLower c
               | otherwise = '_'

requestVariants :: Object -> Parser [Value]
requestVariants o = do
  onlyFields ["$schema", "definitions", "title", "description", "$comment", "oneOf", "anyOf"] o
  variants <- case (KM.lookup "oneOf" o, KM.lookup "anyOf" o) of
    (Just variants, Nothing) -> parseJSON variants
    (Nothing, Just variants) -> parseJSON variants
    _ -> fail "Expected one RPC variant union (oneOf or anyOf)"
  when (null variants) (fail "Expected at least one RPC variant")
  pure variants

compileTool :: Documents -> DiscoveredMethod -> Either String ExecutableTool
compileTool docs (DiscoveredMethod method name description file envelope) = do
  (identifier, params) <- parseEither requestShape envelope
  forM_ identifier $ \schema -> do
    closed <- closeSchema docs file schema
    unless (acceptsIntegerIds closed) (Left "Unsupported Codex request ID schema")
  (codec, paramDescription) <- case params of
    Nothing -> pure (NoParams, Nothing)
    Just (required, raw) -> do
      upstream <- closeSchema docs file raw
      let policy = parameterPolicy method
          effective = maybe upstream (intersectPolicy upstream) policy
          direct schema = DirectObject (maybe schema (restrictObject schema) policy)
          codec
            | required = maybe (RequiredParams effective) direct (asExplicitObject upstream)
            | otherwise = OptionalParams effective
      pure (codec, schemaDescription upstream)
  pure (ExecutableTool name method (describe method description paramDescription) codec)

describe :: MethodName -> Maybe Text -> Maybe Text -> Text
describe method description params =
  fromMaybe ("Call the Codex App Server method " <> methodText method <> ".")
    (nonblank description <|> nonblank params)
  where
    nonblank = (>>= \t -> if T.null (T.strip t) then Nothing else Just t)

requestShape :: Object -> Parser (Maybe Value, Maybe (Bool, Value))
requestShape o = do
  onlyFields ["$schema", "definitions", "title", "description", "$comment", "type",
    "properties", "required", "additionalProperties"] o
  expectType "object" o
  properties <- o .: "properties"
  onlyFields ["method", "id", "params"] properties
  required <- o .:! "required" .!= []
  unless (all (`elem` ["method", "id", "params" :: Text]) required && length required == Set.size (Set.fromList required)) $
    fail "Unsupported required RPC envelope fields"
  noExtras <- not <$> (o .:! "additionalProperties" .!= True)
  let identifier = KM.lookup "id" properties
      params = KM.lookup "params" properties
      hasParams = "params" `elem` required
  when ((noExtras || "id" `elem` required) && identifier == Nothing) $
    fail "RPC envelope requires an ID schema"
  when (hasParams && params == Nothing) (fail "Required RPC params have no schema")
  pure (identifier, (hasParams,) <$> params)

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
