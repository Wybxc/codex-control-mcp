module Schema
  ( ExecutableTool, toolName, toolDescription, toolCodec
  , Registry, registryTools, lookupTool, sameToolInterface
  , Compilation, compileCatalog, executableRegistry, catalogReport, catalogDiagnostics
  , Selection (..), controlSelection
  , ParamCodec, inputSchema, decodeArguments, directObjectCodec
  , discoverServerParams
  , AdmittedRequest, CallError (..), admit, admitObject, requestParts
  ) where

import Control.Monad (forM, forM_, unless, when)
import Data.Aeson
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (Parser, parseEither)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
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

directObjectCodec :: ParamCodec -> Bool
directObjectCodec (DirectObject _) = True
directObjectCodec _ = False

decodeArguments :: ParamCodec -> Object -> Validation (Maybe Value)
decodeArguments codec arguments = case validateObject (codecSchema codec) arguments of
  Invalid reason | wrapped codec && KM.keys arguments /= ["params"] ->
    Invalid (reason <> " Provide native arguments under params.")
  result -> extract <$> result
  where
    wrapped (RequiredParams _) = True
    wrapped (OptionalParams _) = True
    wrapped _ = False
    extract fields = case codec of
      NoParams -> Nothing
      DirectObject _ -> Just (Object fields)
      RequiredParams _ -> KM.lookup "params" fields
      OptionalParams _ -> KM.lookup "params" fields

data AdmittedRequest = AdmittedRequest !MethodName !(Maybe Value)

data CallError = UnknownTool Text | IncompatibleControl Text | InvalidArguments Text | ValidationExhausted
  deriving (Eq, Show)

admit :: ExecutableTool -> Object -> Either CallError AdmittedRequest
admit (ExecutableTool _ method _ codec) arguments = case decodeArguments codec arguments of
  Valid params -> Right (AdmittedRequest method params)
  Invalid reason -> Left (InvalidArguments reason)
  ResourceExhausted -> Left ValidationExhausted

-- Internal controls still pass the same compiled upstream and policy checks.
admitObject :: ExecutableTool -> Object -> Either CallError AdmittedRequest
admitObject tool fields = admit tool $ case toolCodec tool of
  RequiredParams _ -> wrapped
  OptionalParams _ -> wrapped
  _ -> fields
  where wrapped = KM.singleton "params" (Object fields)

requestParts :: AdmittedRequest -> (Text, Maybe Value)
requestParts (AdmittedRequest method params) = (methodText method, params)

data DiscoveredMethod = DiscoveredMethod
  { rpcMethod :: MethodName
  , discoveredName :: Text
  , rpcLocation :: FilePath
  , rpcEnvelope :: Object
  , methodSchemaCheck :: Either String ()
  }

data Selection = Excluded | Missing | Unsupported String | Executable ExecutableTool
data CatalogEntry = CatalogEntry !MethodName !Text !Text !Selection
data Compilation = Compilation !Registry [CatalogEntry]

executableRegistry :: Compilation -> Registry
executableRegistry (Compilation registry _) = registry

controlSelection :: MethodName -> Compilation -> Selection
controlSelection name (Compilation _ entries) = case [outcome | CatalogEntry method _ _ outcome <- entries, name == method] of
  outcome : _ -> outcome
  [] -> Missing

-- Compare the interface actually published by MCP. Diagnostic-only changes
-- do not invalidate a client's tool list.
sameToolInterface :: Registry -> Registry -> Bool
sameToolInterface left right = describeTools left == describeTools right
  where
    describeTools = map (\tool -> (toolName tool, toolDescription tool, inputSchema (toolCodec tool))) . registryTools

compileCatalog :: Documents -> Either String Compilation
compileCatalog docs = do
  methods <- discoverMethods docs
  let candidates = [(method, Map.lookup (rpcMethod method) controlMethods) | method <- methods]
      names = Map.fromListWith (+) [(discoveredName method, 1 :: Int) | (method, Just _) <- candidates]
      select (_, Nothing) = Excluded
      select (candidate, Just control)
        | T.length name > 128 = Unsupported "Invalid MCP tool name"
        | Map.lookup name names /= Just 1 = Unsupported ("Tool name collides with another control method: " <> T.unpack name)
        | otherwise = either Unsupported Executable (compileTool docs control candidate)
        where
          name = discoveredName candidate
      discovered =
        [CatalogEntry (rpcMethod method) (discoveredName method)
          (maybe (describe method) (controlDescription (rpcMethod method)) control) (select candidate)
        | candidate@(method, control) <- candidates]
      missing = Map.keysSet controlMethods `Set.difference` Set.fromList (map rpcMethod methods)
      entries = discovered ++ [CatalogEntry method (toolNameFor method) (controlDescription method control) Missing
                              | (method, control) <- Map.toList (Map.restrictKeys controlMethods missing)]
      tools = Map.fromList [(toolName tool, tool) | CatalogEntry _ _ _ (Executable tool) <- entries]
  tools `seq` pure (Compilation (Registry tools) entries)

catalogReport :: Compilation -> [Value]
catalogReport (Compilation _ entries) = map entry (sortOn entryName entries)
  where
    entryName (CatalogEntry _ name _ _) = name
    entry (CatalogEntry method name fallback outcome) =
      let (status, summary, detail) = case outcome of
            Excluded -> ("excluded", fallback, [])
            Missing -> ("missing", fallback, [])
            Unsupported reason -> ("unsupported", fallback, ["reason" .= reason])
            Executable compiled -> ("executable", toolDescription compiled, [])
      in object (["name" .= name, "method" .= method, "description" .= summary,
                  "status" .= (status :: Text), "exposed" .= (status == "executable")] ++ detail)

catalogDiagnostics :: Compilation -> [Text]
catalogDiagnostics (Compilation (Registry tools) entries) =
  [ count available <> " controls exposed, " <> count (Map.size disabled) <> " incompatible, "
      <> count missing <> " missing"
  ]
  ++ ["connected, but no compatible control tools are available" | available == 0]
  ++ [methodText method <> " disabled: " <> T.unwords (T.words (T.pack reason))
     | (method, reason) <- Map.toList disabled]
  where
    available = Map.size tools
    disabled = Map.fromList [(method, reason) | CatalogEntry method _ _ (Unsupported reason) <- entries]
    missing = length [() | CatalogEntry _ _ _ Missing <- entries]
    count = T.pack . show

discoverMethods :: Documents -> Either String [DiscoveredMethod]
discoverMethods docs = discoverWireMethods docs "ClientRequest.json"

discoverWireMethods :: Documents -> FilePath -> Either String [DiscoveredMethod]
discoverWireMethods docs file = do
  root <- lookupTarget docs (file, [])
  (variantFile, union) <- resolve docs file root
  variants <- parseEither (withObject file (requestVariants . envelopeMetadata)) union
  forM variants $ \variant -> do
    (location, value) <- resolve docs variantFile variant
    envelope <- parseEither (withObject "RPC envelope" pure) value
    methodNode <- parseEither (\o -> o .: "properties" >>= (.: "method")) envelope
    (_, methodValue) <- resolve docs location methodNode
    method <- parseEither (withObject "RPC method" methodLiteral) methodValue >>= methodName
    let name = toolNameFor method
        checkMethod = parseEither (withObject "RPC method" checkMethodShape) methodValue
    pure (DiscoveredMethod method name location envelope checkMethod)
  where
    -- Codex annotates the notification union with common timestamp properties.
    envelopeMetadata | file == "ServerNotification.json" = KM.delete "properties"
                     | otherwise = id

discoverServerParams :: Documents -> FilePath -> Either String [(Text, (FilePath, Value))]
discoverServerParams docs file = do
  methods <- discoverWireMethods docs file
  fmap concat $ forM methods $ \method -> do
    methodSchemaCheck method
    properties <- parseEither (.: "properties") (rpcEnvelope method)
    pure [(methodText (rpcMethod method), (rpcLocation method, raw)) | Just raw <- [KM.lookup "params" properties]]

requestVariants :: Object -> Parser [Value]
requestVariants o = do
  onlyFields ["$schema", "definitions", "title", "description", "$comment", "oneOf", "anyOf"] o
  variants <- case (KM.lookup "oneOf" o, KM.lookup "anyOf" o) of
    (Just variants, Nothing) -> parseJSON variants
    (Nothing, Just variants) -> parseJSON variants
    _ -> fail "Expected one RPC variant union (oneOf or anyOf)"
  when (null variants) (fail "Expected at least one RPC variant")
  pure variants

compileTool :: Documents -> Control -> DiscoveredMethod -> Either String ExecutableTool
compileTool docs control method = do
  methodSchemaCheck method
  (identifier, params) <- parseEither requestShape (rpcEnvelope method)
  let close = closeSchema docs (rpcLocation method)
  forM_ identifier $ \schema -> do
    closed <- close schema
    unless (acceptsIntegerIds closed) (Left "Unsupported Codex request ID schema")
  codec <- case params of
    Nothing -> case boundary of
      NativeControl -> pure NoParams
      RestrictedObject _ -> Left "Restricted method has no upstream parameter schema"
    Just (required, raw) -> do
      upstream <- close raw
      case boundary of
        NativeControl
          | required -> pure (maybe (RequiredParams upstream) DirectObject (asExplicitObject upstream))
          | otherwise -> pure (OptionalParams upstream)
        RestrictedObject boundarySchema -> do
          let limit = limitToDeclaredFields upstream boundarySchema
          checkObjectBoundary limit upstream
          let wrapped = RequiredParams (intersectBoundary upstream limit)
          pure $ case asExplicitObject upstream of
            Just objectSchema | required -> DirectObject (restrictObject objectSchema limit)
            _ -> wrapped
  pure (ExecutableTool (discoveredName method) (rpcMethod method) (controlDescription (rpcMethod method) control) codec)
  where
    boundary = controlBoundary control

describe :: DiscoveredMethod -> Text
describe method = case KM.lookup "description" (rpcEnvelope method) of
  Just (String description) | not (T.null (T.strip description)) -> description
  _ -> "Call the Codex App Server method " <> methodText (rpcMethod method) <> "."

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

checkMethodShape :: Object -> Parser ()
checkMethodShape o = do
  onlyFields ["type", "title", "description", "$comment", "const", "enum"] o
  expectType "string" o

methodLiteral :: Object -> Parser Text
methodLiteral o =
  case (KM.lookup "const" o, KM.lookup "enum" o) of
    (Just value, Nothing) -> parseJSON value
    (Nothing, Just values) -> do
      methods <- parseJSON values
      case methods of
        [name] -> pure name
        _ -> fail "Expected one RPC method per variant"
    _ -> fail "Expected exactly one method const or enum"
