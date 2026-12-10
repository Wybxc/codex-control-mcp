{-# LANGUAGE DeriveFoldable #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE RoleAnnotations #-}
module SchemaDocument
  ( Documents, loadDocuments, lookupTarget, resolve, onlyFields, closeSchema
  , ClosedSchema, ObjectSchema, LocalSchema, Kind (..), Validation (..)
  , schemaValue, objectValue, schemaDescription, possibleKinds, acceptsIntegerIds
  , objectOnly, emptyObject, wrappedObject, intersectPolicy
  , anyValue, literal, arrayOf, closedObject, validateSchema, validateObject
  ) where

import Control.Monad ((>=>), forM, forM_, unless, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict
import Data.Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (Parser, parseEither)
import Data.Foldable (toList)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import Data.List (stripPrefix)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes)
import Data.Scientific (Scientific, isInteger)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8', encodeUtf8)
import qualified Data.Vector as V
import Data.Void (Void, absurd)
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
  dialect <- maybe (pure draft) parseJSON (KM.lookup "$schema" o)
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

dereference :: Documents -> Set Target -> FilePath -> Value -> Either String (FilePath, Value)
dereference docs seen file value@(Object o)
  | Just rawRef <- KM.lookup "$ref" o = do
      parseEither checkDialect value
      ref <- parseEither parseJSON rawRef
      target@(next, _) <- reference file ref
      if target `Set.member` seen then pure (file, value) else
        lookupTarget docs target >>= dereference docs (Set.insert target seen) next
dereference _ _ file value = (file, value) <$ parseEither checkDialect value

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
  walk root pointer
  where
    missing = Left ("Unresolved schema reference " <> file <> "#" <> T.unpack (T.intercalate "/" pointer))
    walk value [] = Right value
    walk (Object o) (key : rest) = do
      parseEither checkScope o
      child <- maybe missing Right (KM.lookup (Key.fromText key) o)
      case (key, child, rest) of
        ("definitions", Object entries, name : more) -> selectEntry entries name more
        ("properties", Object entries, name : more) -> selectEntry entries name more
        _ -> walk child rest
    walk (Array a) (key : rest) = case readMaybe (T.unpack key) of
      Just index | T.pack (show (index :: Int)) == key ->
        maybe missing (`walk` rest) (a V.!? index)
      _ -> missing
    walk _ _ = missing
    selectEntry entries name rest = maybe missing (`walk` rest) (KM.lookup (Key.fromText name) entries)

data Schema ref = BooleanSchema Bool | Reference ref | Constraints Annotations [Rule ref]
  deriving (Eq, Show, Functor, Foldable, Traversable)

data Annotations = Annotations
  { annotationComment :: Maybe Text
  , annotationTitle :: Maybe Text
  , annotationDescription :: Maybe Text
  , annotationDefault :: Maybe Value
  , annotationExamples :: Maybe [Value]
  , annotationFormat :: Maybe Text
  , annotationReadOnly :: Maybe Bool
  , annotationWriteOnly :: Maybe Bool
  } deriving (Eq, Show)

noAnnotations :: Annotations
noAnnotations = Annotations Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing

data Rule ref
  = Types (NonEmpty Primitive)
  | Constant Value
  | Enumeration (NonEmpty Value)
  | AllOf (NonEmpty (Schema ref))
  | AnyOf (NonEmpty (Schema ref))
  | OneOf (NonEmpty (Schema ref))
  | Not (Schema ref)
  | ObjectFields (Maybe (KM.KeyMap (Schema ref))) (Maybe [Key]) (Maybe (Schema ref))
  | Items (Schema ref)
  | Numeric Ordering Bool Scientific
  | Size Sized Ordering Int
  deriving (Eq, Show, Functor, Foldable, Traversable)

data Sized = StringSize | ArraySize | ObjectSize deriving (Eq, Show)
data Kind = ObjectKind | ArrayKind | StringKind | NumberKind | BooleanKind | NullKind
  deriving (Eq, Ord, Show, Enum, Bounded)
data Primitive = Primitive Kind | IntegerType deriving (Eq, Ord, Show)

type LocalSchema = Schema Void

type role Ref nominal
newtype Ref scope = Ref Int deriving (Eq, Show)

data ClosedSchema = forall scope. ClosedSchema (V.Vector (Schema (Ref scope))) (Schema (Ref scope))
data ObjectSchema = forall scope. ObjectSchema
  (V.Vector (Schema (Ref scope))) Annotations [Rule (Ref scope)]

instance Eq ClosedSchema where
  ClosedSchema left a == ClosedSchema right b =
    fmap index a == fmap index b && fmap (fmap index) left == fmap (fmap index) right
    where
      index (Ref i) = i

instance Eq ObjectSchema where
  a == b = asClosed a == asClosed b

instance Show ClosedSchema where show = show . schemaValue
instance Show ObjectSchema where show = show . objectValue

closeSchema :: Documents -> FilePath -> Value -> Either String ClosedSchema
closeSchema docs file raw = do
  (root, (allocated, finished)) <- runStateT (at file raw) (Map.empty, IntMap.empty)
  when (Map.size allocated /= IntMap.size finished) (Left "Schema closure left an unfinished definition")
  pure (ClosedSchema (V.fromList (IntMap.elems finished)) root)
  where
    at location value = lift (parseEither (parseSchema location) value) >>= traverse bind
    bind target@(location, _) = do
      (allocated, _) <- get
      case Map.lookup target allocated of
        Just shared -> pure shared
        Nothing -> do
          -- Allocate before visiting the body, so a back edge closes over the
          -- same index. No vector is published until all bodies exist.
          let i = Map.size allocated
              ref = Ref i
          modify' (\(refs, defs) -> (Map.insert target ref refs, defs))
          body <- lift (lookupTarget docs target) >>= at location
          modify' (\(refs, defs) -> (refs, IntMap.insert i body defs))
          pure ref

parseSchema :: FilePath -> Value -> Parser (Schema Target)
parseSchema _ (Bool value) = pure (BooleanSchema value)
parseSchema file value = flip (withObject "Draft 7 schema") value $ \o -> do
  checkDialect value
  case KM.lookup "$ref" o of
    Just ref -> do
      uri <- parseJSON ref
      Reference <$> either fail pure (reference file uri)
    Nothing -> do
      onlyFields (annotationNames ++ ["$schema", "definitions"] ++ names) o
      forM_ (KM.lookup "definitions" o) (withObject "definitions" (const (pure ())))
      let at key parser = traverse parser (KM.lookup key o)
          child = parseSchema file
          multiple key constructor parser = fmap (fmap constructor) (at key (nonemptyList parser))
          scalar key constructor parser = fmap (fmap constructor) (at key parser)
      props <- at "properties" (withObject "properties" (traverse child))
      required <- at "required" (parseJSON >=> unique)
      extra <- at "additionalProperties" child
      rest <- sequence $
        [ scalar "type" Types parseTypes
        , pure (Constant <$> KM.lookup "const" o)
        , multiple "enum" Enumeration pure
        , multiple "allOf" AllOf child
        , multiple "anyOf" AnyOf child
        , multiple "oneOf" OneOf child
        , scalar "not" Not child
        , scalar "items" Items child
        ] ++
        [scalar key (Numeric order exclusive) parseJSON | (key, order, exclusive) <- numericKeywords] ++
        [scalar key (Size sized order) natural | (key, sized, order) <- sizeKeywords]
      let objectRules = [ObjectFields props required extra | props /= Nothing || required /= Nothing || extra /= Nothing]
      notes <- parseAnnotations o
      pure (Constraints notes (objectRules ++ catMaybes rest))
  where
    names = ["type","const","enum","allOf","anyOf","oneOf","not","items","properties","required","additionalProperties"]
         ++ [key | (key, _, _) <- numericKeywords] ++ [key | (key, _, _) <- sizeKeywords]
    natural item = do
      n <- parseJSON item
      when (n < 0) (fail "Expected a nonnegative size bound")
      pure n
    parseTypes (String name) = (:| []) <$> primitive name
    parseTypes many = do
      types <- nonemptyList (parseJSON >=> primitive) many
      _ <- unique (toList types)
      pure types
    primitive "integer" = pure IntegerType
    primitive name = maybe (fail "Unknown JSON type") (pure . Primitive)
      (lookup name [(kindName kind, kind) | kind <- Set.toList allKinds])

annotationNames :: [Key]
annotationNames = ["$comment","title","description","default","examples","format","readOnly","writeOnly"]

parseAnnotations :: Object -> Parser Annotations
parseAnnotations o = Annotations
  <$> optional "$comment"
  <*> optional "title"
  <*> optional "description"
  <*> pure (KM.lookup "default" o)
  <*> optional "examples"
  <*> optional "format"
  <*> optional "readOnly"
  <*> optional "writeOnly"
  where
    optional key = traverse parseJSON (KM.lookup key o)

unique :: Ord a => [a] -> Parser [a]
unique values = values <$ unless (Set.size (Set.fromList values) == length values) (fail "Expected unique entries")

nonemptyList :: (Value -> Parser a) -> Value -> Parser (NonEmpty a)
nonemptyList f = withArray "nonempty array" $ \xs ->
  maybe (fail "Expected a nonempty array") (traverse f) (nonEmpty (toList xs))

numericKeywords :: [(Key, Ordering, Bool)]
numericKeywords =
  [("minimum",LT,False),("maximum",GT,False),("exclusiveMinimum",LT,True),("exclusiveMaximum",GT,True)]

sizeKeywords :: [(Key, Sized, Ordering)]
sizeKeywords =
  [ ("minLength",StringSize,LT),("maxLength",StringSize,GT)
  , ("minItems",ArraySize,LT),("maxItems",ArraySize,GT)
  , ("minProperties",ObjectSize,LT),("maxProperties",ObjectSize,GT)
  ]

kindName :: Kind -> Text
kindName ObjectKind = "object"
kindName ArrayKind = "array"
kindName StringKind = "string"
kindName NumberKind = "number"
kindName BooleanKind = "boolean"
kindName NullKind = "null"

render :: (ref -> Text) -> Schema ref -> Value
render _ (BooleanSchema b) = Bool b
render refName (Reference ref) = object ["$ref" .= refName ref]
render refName (Constraints annotations rules) = Object (renderRules refName annotations rules)

renderRules :: (ref -> Text) -> Annotations -> [Rule ref] -> Object
renderRules refName annotations rules =
  KM.fromList (concatMap fields rules ++ notes)
  where
    notes = catMaybes
      [ ("$comment" .=) <$> annotationComment annotations
      , ("title" .=) <$> annotationTitle annotations
      , ("description" .=) <$> annotationDescription annotations
      , ("default" .=) <$> annotationDefault annotations
      , ("examples" .=) <$> annotationExamples annotations
      , ("format" .=) <$> annotationFormat annotations
      , ("readOnly" .=) <$> annotationReadOnly annotations
      , ("writeOnly" .=) <$> annotationWriteOnly annotations
      ]
    child = render refName
    fields (Types (t :| [])) = ["type" .= primitiveName t]
    fields (Types ts) = ["type" .= fmap primitiveName ts]
    fields (Constant value) = ["const" .= value]
    fields (Enumeration values) = ["enum" .= values]
    fields (AllOf schemas) = ["allOf" .= fmap child schemas]
    fields (AnyOf schemas) = ["anyOf" .= fmap child schemas]
    fields (OneOf schemas) = ["oneOf" .= fmap child schemas]
    fields (Not schema) = ["not" .= child schema]
    fields (ObjectFields props required extra) =
      catMaybes [("properties" .=) . fmap child <$> props, ("required" .=) <$> required, ("additionalProperties" .=) . child <$> extra]
    fields (Items schema) = ["items" .= child schema]
    fields (Numeric order exclusive bound) =
      [key .= bound | (key, o, x) <- numericKeywords, order == o, x == exclusive]
    fields (Size sized order bound) =
      [key .= bound | (key, s, o) <- sizeKeywords, s == sized, o == order]
    primitiveName (Primitive kind) = kindName kind
    primitiveName IntegerType = "integer"

schemaValue :: ClosedSchema -> Value
schemaValue (ClosedSchema definitions root) = case render namedRef root of
  Object fields -> Object (addDefinitions definitions fields)
  value -> value

addDefinitions :: V.Vector (Schema (Ref scope)) -> Object -> Object
addDefinitions definitions fields = KM.insert "$schema" (String draft) $
  if V.null definitions then fields
  else KM.insert "definitions" (Object $ KM.fromList $
    V.toList (V.imap (\i schema -> (Key.fromText (label i), render namedRef schema)) definitions)) fields

label :: Int -> Text
label i = "s" <> T.pack (show i)

namedRef :: Ref scope -> Text
namedRef (Ref i) = "#/definitions/" <> label i

schemaDescription :: ClosedSchema -> Maybe Text
schemaDescription (ClosedSchema definitions root) = go IntSet.empty root
  where
    go seen (Reference (Ref i))
      | IntSet.notMember i seen = go (IntSet.insert i seen) (definitions V.! i)
    go _ (Constraints annotations _) = annotationDescription annotations
    go _ _ = Nothing

anyValue :: LocalSchema
anyValue = BooleanSchema True

literal :: Value -> LocalSchema
literal value = Constraints noAnnotations [Constant value]

arrayOf :: LocalSchema -> LocalSchema
arrayOf value = Constraints noAnnotations [Types (Primitive ArrayKind :| []), Items value]

closedObject :: KM.KeyMap LocalSchema -> [Key] -> LocalSchema
closedObject = objectWith

objectWith :: KM.KeyMap (Schema ref) -> [Key] -> Schema ref
objectWith props = Constraints noAnnotations . closedFields props

closedFields :: KM.KeyMap (Schema ref) -> [Key] -> [Rule ref]
closedFields props required =
  [Types (Primitive ObjectKind :| []), ObjectFields (Just props) (Just required) (Just (BooleanSchema False))]

intersectPolicy :: ClosedSchema -> LocalSchema -> ClosedSchema
intersectPolicy (ClosedSchema definitions body) policy =
  ClosedSchema definitions (Constraints noAnnotations [AllOf (body :| [fmap absurd policy])])

objectOnly :: ClosedSchema -> Maybe ObjectSchema
objectOnly schema@(ClosedSchema definitions body)
  | possibleKinds schema `Set.isSubsetOf` Set.singleton ObjectKind = case body of
      Constraints notes rules -> Just (ObjectSchema definitions notes (objectType : filter (not . typeRule) rules))
      rule -> Just (ObjectSchema definitions noAnnotations [objectType, AllOf (rule :| [])])
  | otherwise = Nothing
  where
    objectType = Types (Primitive ObjectKind :| [])
    typeRule (Types _) = True
    typeRule _ = False

emptyObject :: ObjectSchema
emptyObject = ObjectSchema V.empty noAnnotations (closedFields KM.empty [])

wrappedObject :: Bool -> ClosedSchema -> ObjectSchema
wrappedObject required (ClosedSchema definitions body) =
  ObjectSchema definitions noAnnotations (closedFields (KM.singleton "params" body) ["params" | required])

objectValue :: ObjectSchema -> Object
objectValue (ObjectSchema definitions notes rules) =
  addDefinitions definitions (renderRules namedRef notes rules)

asClosed :: ObjectSchema -> ClosedSchema
asClosed (ObjectSchema definitions notes rules) = ClosedSchema definitions (Constraints notes rules)

possibleKinds :: ClosedSchema -> Set Kind
possibleKinds (ClosedSchema definitions root) = kinds definitions IntSet.empty (128 :: Int) root

allKinds :: Set Kind
allKinds = Set.fromList [minBound .. maxBound]

kindOf :: Value -> Kind
kindOf (Object _) = ObjectKind
kindOf (Array _) = ArrayKind
kindOf (String _) = StringKind
kindOf (Number _) = NumberKind
kindOf (Bool _) = BooleanKind
kindOf Null = NullKind

kinds :: V.Vector (Schema (Ref scope)) -> IntSet.IntSet -> Int -> Schema (Ref scope) -> Set Kind
kinds definitions seen depth root
  | depth <= 0 = allKinds
  | otherwise = case root of
      BooleanSchema True -> allKinds
      BooleanSchema False -> Set.empty
      Reference (Ref i)
        | IntSet.member i seen -> allKinds
        | otherwise -> kinds definitions (IntSet.insert i seen) (depth - 1) (definitions V.! i)
      Constraints _ rules -> foldr (Set.intersection . infer) allKinds rules
  where
    child = kinds definitions seen (depth - 1)
    infer (Types ts) = Set.fromList (toList (fmap primitiveKind ts))
    infer (Constant value) = Set.singleton (kindOf value)
    infer (Enumeration entries) = Set.fromList (toList (fmap kindOf entries))
    infer (AllOf schemas) = foldr (Set.intersection . child) allKinds schemas
    infer (AnyOf schemas) = foldMap child schemas
    infer (OneOf schemas) = foldMap child schemas
    infer _ = allKinds
    primitiveKind (Primitive kind) = kind
    primitiveKind IntegerType = NumberKind

acceptsIntegerIds :: ClosedSchema -> Bool
acceptsIntegerIds (ClosedSchema definitions root) = accepts IntSet.empty root
  where
    accepts _ (BooleanSchema b) = b
    accepts seen (Reference (Ref i)) =
      IntSet.notMember i seen && accepts (IntSet.insert i seen) (definitions V.! i)
    accepts seen (Constraints _ rules) = all supported rules
      where
        supported (Types ts) = any (`elem` [IntegerType, Primitive NumberKind]) ts
        supported (AllOf schemas) = all (accepts seen) schemas
        supported (AnyOf schemas) = any (accepts seen) schemas
        supported (OneOf schemas) =
          case filter (Set.member NumberKind . kinds definitions seen 128) (toList schemas) of
            [unambiguous] -> accepts seen unambiguous
            _ -> False
        supported _ = False

data Validation a = Valid a | Invalid Text | ResourceExhausted deriving (Eq, Show, Functor)

validateObject :: ObjectSchema -> Object -> Validation Object
validateObject schema fields = fields <$ validateSchema (asClosed schema) (Object fields)

validateSchema :: ClosedSchema -> Value -> Validation Value
validateSchema (ClosedSchema definitions root) value =
  case evalStateT (matches (512 :: Int) root value) (50000 :: Int) of
    Left () -> ResourceExhausted
    Right False -> Invalid "Arguments do not match the current tool schema."
    Right True -> Valid value
  where
    matches depth rule input = do
      n <- get
      when (n <= 0 || depth <= 0) (lift (Left ()))
      put $! n - 1
      let sub = matches (depth - 1)
      case rule of
        BooleanSchema b -> pure b
        Reference (Ref i) -> sub (definitions V.! i) input
        Constraints _ constraints -> allM (evaluate sub input) constraints

    evaluate sub input constraint = case constraint of
      Types ts -> pure (any (hasType input) ts)
      Constant expected -> pure (expected == input)
      Enumeration values -> pure (input `elem` values)
      AllOf rules -> allM (`sub` input) rules
      AnyOf rules -> anyM (`sub` input) rules
      OneOf rules -> exactlyOne (`sub` input) (toList rules)
      Not rule -> not <$> sub rule input
      ObjectFields props required extra -> case input of
        Object fields
          | maybe True (all (`KM.member` fields)) required ->
              allM (checkProperty sub props extra) (KM.toList fields)
          | otherwise -> pure False
        _ -> pure True
      Items rule -> case input of
        Array elements -> allM (sub rule) elements
        _ -> pure True
      Numeric ordering exclusive bound -> pure $ case input of
        Number n -> compare n bound /= ordering && (not exclusive || n /= bound)
        _ -> True
      Size sized ordering bound -> pure (maybe True ((/= ordering) . (`compare` bound)) (sizeOf sized input))

    checkProperty sub props extra (key, field) =
      case (props >>= KM.lookup key, extra) of
        (Just rule, _) -> sub rule field
        (_, Just rule) -> sub rule field
        _ -> pure True

    hasType input (Primitive kind) = kindOf input == kind
    hasType (Number n) IntegerType = isInteger n
    hasType _ IntegerType = False

    sizeOf StringSize (String s) = Just (T.length s)
    sizeOf ArraySize (Array a) = Just (V.length a)
    sizeOf ObjectSize (Object o) = Just (KM.size o)
    sizeOf _ _ = Nothing

allM :: (Foldable t, Monad m) => (a -> m Bool) -> t a -> m Bool
allM f = foldr (\a rest -> f a >>= \ok -> if ok then rest else pure False) (pure True)

anyM :: (Foldable t, Monad m) => (a -> m Bool) -> t a -> m Bool
anyM f = fmap not . allM (fmap not . f)

exactlyOne :: Monad m => (a -> m Bool) -> [a] -> m Bool
exactlyOne f = go False
  where
    go seen [] = pure seen
    go seen (a:as) = f a >>= \ok -> if ok && seen then pure False else go (ok || seen) as
