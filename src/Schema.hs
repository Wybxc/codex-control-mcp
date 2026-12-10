module Schema
  ( Tool (..), Registry, ParamCodec, inputSchema, decodeArguments
  , loadRegistry, compileRegistry
  ) where

import Control.Applicative ((<|>))
import Control.Monad (foldM, forM_, unless, when)
import Data.Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (Parser, parseEither)
import Data.Char (isAsciiLower, isAsciiUpper, isDigit, toLower)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import SchemaDocument
import ToolPolicy

data Tool = Tool
  { toolName :: Text
  , toolMethod :: MethodName
  , toolDescription :: Text
  , toolCodec :: ParamCodec
  } deriving (Eq, Show)

type Registry = Map Text Tool

data RequestSpec = RequestSpec MethodName (Maybe Text) ParameterSpec
data ParameterSpec = Absent | Required FilePath Value | Optional FilePath Value

data Closed = Closed Value Object deriving (Eq, Show)
data ParamCodec = NoParams | DirectObject Closed | RequiredField Closed | OptionalField Closed
  deriving (Eq, Show)

inputSchema :: ParamCodec -> Object
inputSchema codec = KM.insert "$schema" (String draft) $ case codec of
  NoParams -> wrapper [] []
  DirectObject (Closed (Object fields) defs) -> withDefinitions defs (KM.insert "type" (String "object") fields)
  DirectObject (Closed rule defs) ->
    withDefinitions defs (KM.fromList ["type" .= String "object", "allOf" .= [rule]])
  RequiredField (Closed rule defs) -> withDefinitions defs (wrapper ["params" .= rule] ["params"])
  OptionalField (Closed rule defs) -> withDefinitions defs (wrapper ["params" .= rule] [])
  where
    withDefinitions defs fields
      | KM.null defs = fields
      | otherwise = KM.insert "definitions" (Object defs) fields
    wrapper properties required = KM.fromList
      [ "type" .= String "object", "properties" .= object properties, "required" .= (required :: [Text])
      , "additionalProperties" .= False
      ]

decodeArguments :: ParamCodec -> Object -> Either Text (Maybe Value)
decodeArguments codec arguments = do
  validateSchema (inputSchema codec) (Object arguments)
  pure $ case codec of
    NoParams -> Nothing
    DirectObject _ -> Just (Object arguments)
    RequiredField _ -> KM.lookup "params" arguments
    OptionalField _ -> KM.lookup "params" arguments

loadRegistry :: FilePath -> IO Registry
loadRegistry directory =
  loadDocuments directory >>= either (ioError . userError) pure . compileRegistry

compileRegistry :: Documents -> Either String Registry
compileRegistry documents = do
  let file = "ClientRequest.json"
  root <- lookupTarget documents (file, [])
  (variantFile, union) <- resolve documents file root
  variants <- parseEither (withObject file requestVariants) union
  foldM (addTool variantFile) Map.empty variants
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
          (codec, paramDescription) <- either failMethod Right (compileParams documents (permittedFields method) params)
          let fallback = "Call the Codex App Server method " <> rpc <> "."
              summary = fromMaybe fallback (nonblank description <|> nonblank paramDescription)
          pure (Map.insert name (Tool name method summary codec) registry)
    sanitize c | isAsciiLower c || isAsciiUpper c || isDigit c = toLower c
               | otherwise = '_'
    nonblank = (>>= \t -> if T.null (T.strip t) then Nothing else Just t)

requestVariants :: Object -> Parser [Value]
requestVariants o = do
  onlyFields ["$schema", "definitions", "title", "description", "$comment", "oneOf", "anyOf"] o
  case (KM.lookup "oneOf" o, KM.lookup "anyOf" o) of
    (Just variants, Nothing) -> parseJSON variants
    (Nothing, Just variants) -> parseJSON variants
    _ -> fail "Expected one RPC variant union (oneOf or anyOf)"

elaborate :: Documents -> FilePath -> Value -> Either String RequestSpec
elaborate docs file raw = do
  (location, value) <- resolve docs file raw
  (methodSchema, description, identifierSchema, params) <- parseEither (withObject "RPC envelope" (requestShape location)) value
  (_, methodValue) <- resolve docs location methodSchema
  method <- parseEither (withObject "RPC method" parseMethod) methodValue >>= methodName
  forM_ identifierSchema $ \schema -> do
    (body, definitions) <- closeSchema docs location schema
    let allowsEveryNumber = acceptsIds definitions Set.empty body
    unless allowsEveryNumber (Left ("Unsupported Codex request ID schema for " <> T.unpack (methodText method)))
  pure (RequestSpec method description params)
  where
    acceptsIds defs visited (Object o)
      | Just (String ref) <- KM.lookup "$ref" o
      , Just label <- T.stripPrefix "#/definitions/" ref
      , Set.notMember label visited
      , Just target <- KM.lookup (Key.fromText label) defs =
          acceptsIds defs (Set.insert label visited) target
      | all (`elem` ["type","format","title","description"]) (KM.keys o) =
          KM.lookup "type" o `elem` [Nothing, Just (String "integer"), Just (String "number")]
      | Just (Array choices) <- KM.lookup "anyOf" o
      , KM.size o == 1 = any (acceptsIds defs visited) choices
      -- Draft 7 oneOf only admits an integer if no other choice admits it.
      | Just (Array choices) <- KM.lookup "oneOf" o
      , KM.size o == 1 = case foldr (:) [] choices of
          [a,b] -> stringOnly a && acceptsIds defs visited b || stringOnly b && acceptsIds defs visited a
          _ -> False
    acceptsIds _ _ (Bool True) = True
    acceptsIds _ _ _ = False
    stringOnly (Object o) = KM.lookup "type" o == Just (String "string")
    stringOnly _ = False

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

compileParams :: Documents -> Maybe Object -> ParameterSpec -> Either String (ParamCodec, Maybe Text)
compileParams _ _ Absent = pure (NoParams, Nothing)
compileParams docs policy (Optional file schema) = compile docs policy file schema False
compileParams docs policy (Required file schema) = compile docs policy file schema True

compile :: Documents -> Maybe Object -> FilePath -> Value -> Bool -> Either String (ParamCodec, Maybe Text)
compile docs policy file schema required = do
  (location, resolved) <- resolve docs file schema
  let description = case resolved of
        Object fields | Just (String desc) <- KM.lookup "description" fields -> Just desc
        _ -> Nothing
  direct <- if required then objectOnly docs Set.empty file schema else pure False
  (body, definitions) <- if direct then closeSchema docs location resolved else closeSchema docs file schema
  let closed = Closed (maybe body (restrictParameters body) policy) definitions
      codec | direct = DirectObject closed
            | required = RequiredField closed
            | otherwise = OptionalField closed
  pure (codec, description)

-- Replace only the object's property and additional-property rules. For a
-- permitted field missing from the original properties, its original rule
-- comes from additionalProperties. All other constraints remain in place.
restrictParameters :: Value -> Object -> Value
restrictParameters body permitted = case body of
  Object original
    | not (KM.member "$ref" original)
    , KM.lookup "type" original `elem` [Nothing, Just (String "object")] ->
        let properties = case KM.lookup "properties" original of
              Just (Object entries) -> entries
              _ -> KM.empty
            fallback = fromMaybe (Bool True) (KM.lookup "additionalProperties" original)
            rules = KM.fromList
              [ (key, narrowed)
              | (key, rule) <- KM.toList permitted
              , let narrowed = intersect (fromMaybe fallback (KM.lookup key properties)) rule
              , narrowed /= Bool False
              ]
        in Object (KM.union (restriction rules) original)
  _ -> Object (KM.insert "allOf" (toJSON [body]) (restriction permitted))
  where
    restriction rules = KM.fromList
      [ "type" .= String "object", "properties" .= Object rules, "additionalProperties" .= False ]
    intersect (Bool False) _ = Bool False
    intersect _ (Bool False) = Bool False
    intersect (Bool True) b = b
    intersect a (Bool True) = a
    intersect a b = object ["allOf" .= [a, b]]
