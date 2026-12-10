module SchemaDocument
  ( Documents, loadDocuments, lookupTarget, resolve, closeSchema, objectOnly
  , draft, checkDialect, onlyFields, validateSchema
  ) where

import Control.Monad (foldM, forM, forM_, unless, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict
import Data.Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (Parser, parseEither)
import Data.Foldable (toList)
import Data.List (stripPrefix)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Scientific (isInteger)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8', encodeUtf8)
import qualified Data.Vector as V
import Network.HTTP.Types.URI (urlDecode)
import Network.URI (URI (..), parseURIReference, relativeTo)
import System.Directory (doesDirectoryExist, listDirectory, pathIsSymbolicLink)
import System.FilePath.Posix (isAbsolute, takeExtension, (</>))
import Text.Read (readMaybe)

draft :: Text
draft = "http://json-schema.org/draft-07/schema#"

onlyFields :: [Key] -> Object -> Parser ()
onlyFields fields o = forM_ (KM.keys o) $ \key ->
  unless (key `elem` fields) (fail ("Unsupported schema keyword " <> Key.toString key))

type Documents = Map FilePath Value
type Target = (FilePath, [Text])

loadDocuments :: FilePath -> IO Documents
loadDocuments directory = Map.fromList <$> load ""
  where
    load relative = do
      names <- listDirectory (directory </> relative)
      fmap concat $ forM names $ \name -> do
        let path = relative </> name
        symlink <- pathIsSymbolicLink (directory </> path)
        subdir <- doesDirectoryExist (directory </> path)
        if symlink then pure [] else if subdir then load path else
          if takeExtension name == ".json"
            then do
              result <- eitherDecodeFileStrict' (directory </> path)
              value <- either (ioError . userError . ((path <> ": ") <>)) pure result
              pure [(path, value)]
            else pure []

checkDialect :: Value -> Parser ()
checkDialect (Bool _) = pure ()
checkDialect value = flip (withObject "schema document") value $ \o -> do
  dialect <- o .:? "$schema" .!= draft
  unless (dialect == draft) $
    fail ("Unsupported JSON Schema dialect: " <> T.unpack dialect)
  checkScope o
  pure ()

checkScope :: Object -> Parser ()
checkScope o =
  forM_ ["$id", "$anchor", "$dynamicAnchor", "$recursiveAnchor", "$dynamicRef", "$recursiveRef"] $ \key ->
    when (KM.member key o) (fail ("Unsupported scope-changing keyword " <> Key.toString key))

resolve :: Documents -> FilePath -> Value -> Either String (FilePath, Value)
resolve docs = dereference docs Set.empty

closeSchema :: Documents -> FilePath -> Value -> Either String (Value, Object)
closeSchema docs file schema = do
  (body, (_, definitions)) <- runStateT (bundle docs file schema) (Map.empty, KM.empty)
  pure (body, definitions)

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
      root = "/__codex_bundle__/"
      base = URI "file:" Nothing (root <> file) "" ""
      resolved = (uri {uriPath = path}) `relativeTo` base
  when (isAbsolute path) escapes
  target <- maybe escapes Right (stripPrefix root (uriPath resolved))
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
  parseEither checkDialect root
  foldM step root pointer
  where
    missing = Left ("Unresolved schema reference " <> file <> "#" <> T.unpack (T.intercalate "/" pointer))
    step (Object o) key = do
      parseEither checkScope o
      maybe missing Right (KM.lookup (Key.fromText key) o)
    step (Array a) key = case readMaybe (T.unpack key) of
      Just index | T.pack (show (index :: Int)) == key -> maybe missing Right (a V.!? index)
      _ -> missing
    step _ _ = missing

type Bundle = StateT (Map Target Text, Object) (Either String)

bundle :: Documents -> FilePath -> Value -> Bundle Value
bundle docs file (Object o) = do
  lift (parseEither checkProfile o)
  let fields = case KM.lookup "$ref" o of
        Just ref -> [("$ref", ref)]
        Nothing -> KM.toList (foldr KM.delete o ["definitions", "$schema"])
  Object . KM.fromList <$> traverse rewrite fields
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
    rewrite ("properties", Object properties) =
      ("properties",) . Object <$> traverse (bundle docs file) properties
    rewrite (key, Array values) | key `elem` ["allOf", "anyOf", "oneOf"] =
      (key,) . Array <$> traverse (bundle docs file) values
    rewrite (key, value) | key `elem` ["additionalProperties", "items", "not"] =
      (key,) <$> bundle docs file value
    rewrite pair = pure pair
bundle _ _ value@(Bool _) = pure value
bundle _ _ _ = lift (Left "Expected a JSON Schema object or boolean")

-- The Codex-generated profile uses structural constraints, local references,
-- and boolean schemas. Formats are annotations in this Draft 7 profile.
checkProfile :: Object -> Parser ()
checkProfile o = do
  checkDialect (Object o)
  case KM.lookup "$ref" o of
    Just value -> voidParse (parseJSON value :: Parser Text)
    Nothing -> do
      onlyFields
        [ "$schema", "definitions", "$comment", "title", "description", "default", "examples"
        , "format", "readOnly", "writeOnly", "type", "properties", "required"
        , "additionalProperties", "items", "enum", "const", "allOf", "anyOf", "oneOf", "not"
        , "minimum", "maximum", "exclusiveMinimum", "exclusiveMaximum"
        , "minLength", "maxLength", "minItems", "maxItems", "minProperties", "maxProperties"
        ] o
      forM_ (KM.lookup "type" o) $ \value -> do
        types <- case value of
          String name -> pure [name]
          _ -> parseJSON value
        unless (not (null types) && all (`elem` primitiveTypes) types) (fail "Unsupported schema type")
      forM_ ["required"] $ \k -> forM_ (KM.lookup k o) $ \v -> voidParse (parseJSON v :: Parser [Text])
      forM_ (KM.lookup "properties" o) $ \v -> voidParse (parseJSON v :: Parser Object)
      forM_ ["allOf", "anyOf", "oneOf", "enum"] $ \k -> forM_ (KM.lookup k o) $ \v -> do
        values <- parseJSON v :: Parser [Value]
        when (null values) (fail "Expected a nonempty schema list")
      forM_ ["minimum", "maximum", "exclusiveMinimum", "exclusiveMaximum"] $ \k ->
        forM_ (KM.lookup k o) $ withScientific "numeric bound" (const (pure ()))
      forM_ ["minLength", "maxLength", "minProperties", "maxProperties", "minItems", "maxItems"] $ \k ->
        forM_ (KM.lookup k o) $ \v -> do
          n <- parseJSON v :: Parser Int
          when (n < 0) (fail "Expected a nonnegative schema bound")
  where
    voidParse = fmap (const ())

primitiveTypes :: [Text]
primitiveTypes = ["object","array","string","number","integer","boolean","null"]

-- Evaluate the published, closed schema. A budget also bounds pathological
-- recursion on the same value and branching on untrusted input.
validateSchema :: Object -> Value -> Either Text ()
validateSchema schema value = do
  valid <- evalStateT (matches (Object schema) value) (50000 :: Int)
  unless valid (Left "Arguments do not match the current tool schema.")
  where
    definitions = case KM.lookup "definitions" schema of
      Just (Object fields) -> fields
      _ -> KM.empty

    charge = do
      n <- get
      when (n <= 0) (lift (Left "Schema validation exceeded its work limit."))
      put $! n - 1

    matches rule input = do
      charge
      case rule of
        Bool b -> pure b
        Object o
          | Just (String ref) <- KM.lookup "$ref" o
          , Just label <- T.stripPrefix "#/definitions/" ref
          , Just target <- KM.lookup (Key.fromText label) definitions ->
              matches target input
          | otherwise -> allM (evaluate input o) (KM.toList o)
        _ -> pure False

    evaluate input fields (keyword, rule) = case (keyword, rule, input) of
      ("type", String t, _) -> pure (hasType t input)
      ("type", Array ts, _) -> pure (any (\t -> case t of String name -> hasType name input; _ -> False) ts)
      ("const", expected, _) -> pure (expected == input)
      ("enum", Array values, _) -> pure (input `elem` values)
      ("allOf", Array rules, _) -> allM (`matches` input) rules
      ("anyOf", Array rules, _) -> anyM (`matches` input) rules
      ("oneOf", Array rules, _) -> exactlyOne (`matches` input) (toList rules)
      ("not", nested, _) -> not <$> matches nested input
      ("required", Array keys, Object obj) -> pure (all (present obj) keys)
      ("properties", Object props, Object obj) ->
        allM (\(k, nested) -> maybe (pure True) (matches nested) (KM.lookup k obj)) (KM.toList props)
      ("additionalProperties", nested, Object obj) ->
        let known = case KM.lookup "properties" fields of Just (Object props) -> props; _ -> KM.empty
        in allM (matches nested . snd) (filter (not . (`KM.member` known) . fst) (KM.toList obj))
      ("items", nested, Array items) -> allM (matches nested) items
      (_, Number bound, Number n) -> pure (numericBound keyword bound n)
      (_, Number bound, String str) -> pure (sizeBound "minLength" "maxLength" keyword bound (T.length str))
      (_, Number bound, Array arr) -> pure (sizeBound "minItems" "maxItems" keyword bound (V.length arr))
      (_, Number bound, Object obj) -> pure (sizeBound "minProperties" "maxProperties" keyword bound (KM.size obj))
      _ -> pure True

    present obj (String k) = KM.member (Key.fromText k) obj
    present _ _ = False
    hasType "object" (Object _) = True
    hasType "array" (Array _) = True
    hasType "string" (String _) = True
    hasType "number" (Number _) = True
    hasType "integer" (Number n) = isInteger n
    hasType "boolean" (Bool _) = True
    hasType "null" Null = True
    hasType _ _ = False

    numericBound "minimum" b n = n >= b
    numericBound "maximum" b n = n <= b
    numericBound "exclusiveMinimum" b n = n > b
    numericBound "exclusiveMaximum" b n = n < b
    numericBound _ _ _ = True
    sizeBound lo hi name bound size
      | name == lo = fromIntegral size >= bound
      | name == hi = fromIntegral size <= bound
      | otherwise = True

    allM f = foldr (\a rest -> f a >>= \ok -> if ok then rest else pure False) (pure True)
    anyM f = fmap not . allM (fmap not . f)
    exactlyOne f = go False
      where
        go seen [] = pure seen
        go seen (a:as) = f a >>= \ok ->
          if ok && seen then pure False else go (ok || seen) as
