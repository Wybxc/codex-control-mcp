module Schema
  ( Tool (..), Registry, ParamMode (..), loadRegistry, compileRegistry
  , rpcArguments, visibleTools, Policy (..), defaultMethods
  ) where

import Control.Applicative ((<|>))
import Control.Monad (foldM, forM, forM_, unless, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict
import Data.Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (Parser, parseEither)
import Data.Char (isAsciiLower, isAsciiUpper, isDigit, toLower)
import Data.Foldable (toList)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8', encodeUtf8)
import qualified Data.Vector as V
import Network.HTTP.Types.URI (urlDecode)
import Network.URI (URI (..), parseURIReference)
import System.Directory (doesDirectoryExist, listDirectory)
import System.FilePath.Posix (isAbsolute, joinPath, splitDirectories, takeDirectory, takeExtension, (</>))
import Text.Read (readMaybe)

data Tool = Tool
  { toolName :: Text
  , toolMethod :: Text
  , toolDescription :: Text
  , toolSchema :: Object
  , toolParamMode :: ParamMode
  } deriving (Eq, Show)

data ParamMode = NoParams | ObjectParams | WrappedParams Bool
  deriving (Eq, Show)

type Registry = Map Text Tool

data Policy = Policy
  { allowedMethods :: Set Text
  , deniedMethods :: Set Text
  } deriving (Eq, Show)

defaultMethods :: Set Text
defaultMethods = Set.fromList
  [ "thread/list", "thread/read", "thread/start", "thread/resume"
  , "thread/goal/get", "thread/goal/set", "thread/goal/clear"
  , "thread/turns/list", "turn/start", "turn/steer", "turn/interrupt"
  ]

visibleTools :: Policy -> Registry -> Registry
visibleTools policy = Map.filter $ \tool ->
  let method = toolMethod tool
  in not (reserved method) &&
     ("*" `Set.member` allowedMethods policy || method `Set.member` allowedMethods policy) &&
     method `Set.notMember` deniedMethods policy
  where
    reserved method = method `elem` ["initialize", "initialized", "thread/approveGuardianDeniedAction"]
      || any (`T.isPrefixOf` method) ["remoteControl/", "mock/"]

rpcArguments :: Tool -> Object -> Either Text (Maybe Value)
rpcArguments tool args = case toolParamMode tool of
  ObjectParams -> Right (Just (Object args))
  NoParams | KM.null args -> Right Nothing
           | otherwise -> Left "This RPC takes no arguments."
  WrappedParams required -> case KM.toList args of
    [("params", value)] -> Right (Just value)
    [] | not required -> Right Nothing
    _ -> Left "Supply the RPC parameters under the single 'params' key."

type Documents = Map FilePath Value
type Target = (FilePath, [Text])

loadRegistry :: FilePath -> IO Registry
loadRegistry directory = do
  documents <- Map.fromList <$> load ""
  either (ioError . userError) pure (compileRegistry documents)
  where
    load relative = do
      names <- listDirectory (directory </> relative)
      fmap concat $ forM names $ \name -> do
        let path = relative </> name
        subdir <- doesDirectoryExist (directory </> path)
        if subdir then load path else
          if takeExtension name == ".json"
            then do
              result <- eitherDecodeFileStrict' (directory </> path)
              value <- either (ioError . userError . ((path <> ": ") <>)) pure result
              pure [(path, value)]
            else pure []

compileRegistry :: Documents -> Either String Registry
compileRegistry documents = do
  let file = "ClientRequest.json"
  root <- lookupTarget documents (file, [])
  dialect <- parseEither schemaDialect root
  (variantFile, union) <- dereference documents Set.empty file root
  variants <- parseEither (withObject file requestVariants) union
  foldM (addTool dialect variantFile) Map.empty variants
  where
    addTool dialect file registry value = do
      (variantFile, variant) <- dereference documents Set.empty file value
      (methodSchema, description, required, params) <- parseEither requestShape variant
      (_, methodValue) <- dereference documents Set.empty variantFile methodSchema
      method <- parseEither (withObject "RPC method" methodName) methodValue
      let name = "codex_" <> T.map sanitize method
          sanitize c | isAsciiLower c || isAsciiUpper c || isDigit c = toLower c
                     | otherwise = '_'
          failMethod message = Left (T.unpack method <> ": " <> message)
      when (T.null method || T.length name > 128) (failMethod "Invalid MCP tool name")
      case Map.lookup name registry of
        Just previous -> failMethod ("Tool name collides with " <> T.unpack (toolMethod previous))
        Nothing -> do
          (schema, mode, paramDescription) <- either failMethod Right $
            inputSchema documents dialect variantFile required params
          let fallback = "Call the Codex App Server method " <> method <> "."
              summary = fromMaybe fallback (nonblank description <|> nonblank paramDescription)
          pure (Map.insert name (Tool name method summary schema mode) registry)

nonblank :: Maybe Text -> Maybe Text
nonblank = (>>= \t -> if T.null (T.strip t) then Nothing else Just t)

schemaDialect :: Value -> Parser Text
schemaDialect (Bool _) = pure "http://json-schema.org/draft-07/schema#"
schemaDialect value = flip (withObject "schema document") value $ \o -> do
  dialect <- o .:? "$schema" .!= "http://json-schema.org/draft-07/schema#"
  unless (dialect == ("http://json-schema.org/draft-07/schema#" :: Text)) $
    fail ("Unsupported JSON Schema dialect: " <> T.unpack dialect)
  checkScope o
  pure dialect

checkScope :: Object -> Parser ()
checkScope o =
  forM_ ["$id", "$anchor", "$dynamicAnchor", "$recursiveAnchor", "$dynamicRef", "$recursiveRef"] $ \key ->
    when (KM.member key o) (fail ("Unsupported scope-changing keyword " <> Key.toString key))

requestVariants :: Object -> Parser [Value]
requestVariants o = do
  checkScope o
  rejectEnvelopeConstraints o
  case (KM.lookup "oneOf" o, KM.lookup "anyOf" o) of
    (Just variants, Nothing) -> parseJSON variants
    (Nothing, Just variants) -> parseJSON variants
    _ -> fail "Expected one RPC variant union (oneOf or anyOf)"

requestShape :: Value -> Parser (Value, Maybe Text, Bool, Maybe Value)
requestShape = withObject "request variant" $ \o -> do
  checkScope o
  rejectEnvelopeConstraints o
  when (KM.member "oneOf" o || KM.member "anyOf" o) $
    fail "Nested RPC variant unions are unsupported"
  properties <- o .: "properties"
  method <- properties .: "method"
  required <- o .:? "required" .!= []
  let needsParams = ("params" :: Text) `elem` required
      params = KM.lookup "params" properties
  when (needsParams && params == Nothing) (fail "Required params schema is missing")
  (method,,needsParams,params) <$> o .:? "description"

-- These envelope constraints could change which params a method accepts.
-- A tool only controls the params field, so it cannot preserve them.
rejectEnvelopeConstraints :: Object -> Parser ()
rejectEnvelopeConstraints o =
  forM_ ["allOf", "not", "if", "then", "else", "dependencies", "patternProperties",
         "propertyNames", "minProperties", "maxProperties"] $ \key ->
    when (KM.member key o) (fail ("Unsupported RPC envelope keyword " <> Key.toString key))

methodName :: Object -> Parser Text
methodName o = case KM.lookup "const" o of
  Just value -> parseJSON value
  Nothing -> do
    methods <- o .: "enum"
    case methods of
      [name] -> pure name
      _ -> fail "Expected one RPC method per variant"

inputSchema :: Documents -> Text -> FilePath -> Bool -> Maybe Value -> Either String (Object, ParamMode, Maybe Text)
inputSchema documents dialect file required params = do
  let emptyObject = KM.fromList ["type" .= String "object", "additionalProperties" .= False]
      decorate o defs =
        KM.insert "$schema" (String dialect) $
          if KM.null defs then o else KM.insert "definitions" (Object defs) o
  case params of
    Nothing -> pure (decorate emptyObject KM.empty, NoParams, Nothing)
    Just original -> do
      (resolvedFile, resolved) <- dereference documents Set.empty file original
      let description = case resolved of
            Object o -> case KM.lookup "description" o of
              Just (String desc) -> Just desc
              _ -> Nothing
            _ -> Nothing
      isObject <- objectOnly documents Set.empty file original
      let direct = required && isObject
          empty = not required && resolved == object ["type" .= String "null"]
          selected = if direct then bundle documents resolvedFile resolved else bundle documents file original
      (bundled, (_, defs)) <- runStateT selected (Map.empty, KM.empty)
      let (schema, mode) = case bundled of
            _ | empty -> (emptyObject, NoParams)
            Object fields | direct -> (KM.insert "type" (String "object") fields, ObjectParams)
            _ -> (KM.fromList
              [ "type" .= String "object"
              , "properties" .= object ["params" .= bundled]
              , "required" .= ["params" :: Text | required]
              , "additionalProperties" .= False
              ], WrappedParams required)
      pure (decorate schema defs, mode, description)

-- Prove object-only for the common shapes. Uncertain shapes retain their full
-- constraints inside the params wrapper.
objectOnly :: Documents -> Set Target -> FilePath -> Value -> Either String Bool
objectOnly docs seen file (Object o) = case KM.lookup "$ref" o of
  Just (String ref) -> do
    target@(next, _) <- reference file ref
    if target `Set.member` seen then pure False else
      lookupTarget docs target >>= objectOnly docs (Set.insert target seen) next
  _ | KM.lookup "type" o `elem` [Just (String "object"), Just (toJSON ["object" :: Text])] -> pure True
    | otherwise -> do
        let variants key = case KM.lookup key o of
              Just (Array values) -> traverse (objectOnly docs seen file) (toList values)
              _ -> pure []
        allOf <- variants "allOf"
        anyOf <- variants "anyOf"
        oneOf <- variants "oneOf"
        pure (or allOf || any (\xs -> not (null xs) && and xs) [anyOf, oneOf])
objectOnly _ _ _ _ = pure False

dereference :: Documents -> Set Target -> FilePath -> Value -> Either String (FilePath, Value)
dereference docs seen file value@(Object o)
  | Just (String ref) <- KM.lookup "$ref" o = do
      parseEither checkScope o
      target@(next, _) <- reference file ref
      if target `Set.member` seen then pure (file, value) else
        lookupTarget docs target >>= dereference docs (Set.insert target seen) next
dereference _ _ file value = pure (file, value)

reference :: FilePath -> Text -> Either String Target
reference file ref = do
  uri <- maybe invalid Right (parseURIReference (T.unpack ref))
  when (not (null (uriScheme uri)) || uriAuthority uri /= Nothing || not (null (uriQuery uri))) $
    Left ("Only bundle-local schema references are supported: " <> T.unpack ref)
  path <- T.unpack <$> decodePart (uriPath uri)
  let escapes = Left ("Schema reference escapes the bundle: " <> T.unpack ref)
      component segments "." = Right segments
      component [] ".." = escapes
      component (_ : segments) ".." = Right segments
      component segments segment = Right (segment : segments)
  when (isAbsolute path) escapes
  target <- if null path then pure file else
    joinPath . reverse <$> foldM component [] (splitDirectories (takeDirectory file </> path))
  fragment <- decodePart (drop 1 (uriFragment uri))
  pointer <- case T.stripPrefix "/" fragment of
    Just parts -> traverse unescape (T.splitOn "/" parts)
    Nothing | T.null fragment -> pure []
            | otherwise -> Left ("Unsupported schema anchor: " <> T.unpack ref)
  pure (target, pointer)
  where
    invalid = Left ("Invalid JSON Schema reference: " <> T.unpack ref)
    decodePart = either (const invalid) Right . decodeUtf8' . urlDecode False . encodeUtf8 . T.pack
    unescape part = case T.breakOn "~" part of
      (prefix, rest) | T.null rest -> Right prefix
      (prefix, rest) -> case T.uncons (T.drop 1 rest) of
        Just ('0', suffix) -> ((prefix <> "~") <>) <$> unescape suffix
        Just ('1', suffix) -> ((prefix <> "/") <>) <$> unescape suffix
        _ -> invalid

lookupTarget :: Documents -> Target -> Either String Value
lookupTarget docs (file, pointer) = do
  root <- maybe missing Right (Map.lookup file docs)
  _ <- parseEither schemaDialect root
  foldM step root pointer
  where
    missing = Left ("Unresolved schema reference " <> file <> "#" <> T.unpack (T.intercalate "/" pointer))
    step (Object o) key = maybe missing Right (KM.lookup (Key.fromText key) o)
    step (Array a) key = case readMaybe (T.unpack key) of
      Just index | T.pack (show (index :: Int)) == key -> maybe missing Right (a V.!? index)
      _ -> missing
    step _ _ = missing

type Bundle = StateT (Map Target Text, Object) (Either String)

bundle :: Documents -> FilePath -> Value -> Bundle Value
bundle docs file (Object o) = do
  lift (parseEither checkScope o)
  when (KM.member "$schema" o) $ do
    _ <- lift (parseEither schemaDialect (Object o))
    pure ()
  Object . KM.fromList <$> traverse rewrite
    (KM.toList (foldr KM.delete o ["definitions", "$defs", "$schema"]))
  where
    rewrite ("$ref", String ref) = do
      target@(next, _) <- lift (reference file ref)
      (known, _) <- get
      label <- case Map.lookup target known of
        Just previous -> pure previous
        Nothing -> do
          let fresh = "s" <> T.pack (show (Map.size known))
          -- Register before walking children so recursive references close.
          modify' (\(keys, defs) -> (Map.insert target fresh keys, defs))
          body <- lift (lookupTarget docs target) >>= bundle docs next
          modify' (\(keys, defs) -> (keys, KM.insert (Key.fromText fresh) body defs))
          pure fresh
      pure ("$ref", String ("#/definitions/" <> label))
    rewrite ("$ref", _) = lift (Left "Expected a string $ref")
    rewrite (key, Object fields)
      | key `elem` ["properties", "patternProperties", "dependencies"] =
          (key,) . Object <$> traverse (dependency key) fields
    rewrite (key, Array values)
      | key `elem` ["allOf", "anyOf", "oneOf", "items"] =
          (key,) . Array <$> traverse (bundle docs file) values
    rewrite (key, value)
      | key `elem` ["additionalProperties", "additionalItems", "items", "contains",
                    "propertyNames", "not", "if", "then", "else"] =
          (key,) <$> bundle docs file value
      | otherwise = pure (key, value)
    dependency "dependencies" value@(Array _) = pure value
    dependency _ value = bundle docs file value
bundle _ _ value@(Bool _) = pure value
bundle _ _ _ = lift (Left "Expected a JSON Schema object or boolean")
