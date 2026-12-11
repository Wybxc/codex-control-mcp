{-# LANGUAGE DeriveFoldable #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DeriveTraversable #-}
module SchemaDocument
  ( Documents, loadDocuments, lookupTarget, resolve, onlyFields, closeSchema
  , ClosedSchema, ObjectSchema, LocalSchema, Validation (..)
  , schemaValue, objectValue, schemaDescription, acceptsIntegerIds
  , asExplicitObject, emptyObject, wrappedObject, intersectBoundary, restrictObject
  , limitToDeclaredFields, checkObjectBoundary
  , anyValue, literal, stringValue, integerValue, booleanValue, nullable
  , arrayOf, closedObject, validateSchema, validateObject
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

dereference :: Documents -> Set.Set Target -> FilePath -> Value -> Either String (FilePath, Value)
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
data Primitive = ObjectType | ArrayType | StringType | NumberType | BooleanType | NullType | IntegerType
  deriving (Eq, Ord, Show, Enum, Bounded)

type LocalSchema = Schema Void

newtype Ref = Ref Int deriving (Eq, Show)

-- Constructors and references stay private. Only closure creates Ref values,
-- and the builders below preserve the vector those references address.
data ClosedSchema = ClosedSchema (V.Vector (Schema Ref)) (Schema Ref) deriving (Eq)
data ObjectSchema = ObjectSchema (V.Vector (Schema Ref)) Annotations [Rule Ref] deriving (Eq)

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
    primitive name = maybe (fail "Unknown JSON type") pure
      (lookup name [(primitiveName kind, kind) | kind <- [minBound .. maxBound]])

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

primitiveName :: Primitive -> Text
primitiveName ObjectType = "object"
primitiveName ArrayType = "array"
primitiveName StringType = "string"
primitiveName NumberType = "number"
primitiveName BooleanType = "boolean"
primitiveName NullType = "null"
primitiveName IntegerType = "integer"

render :: (ref -> Text) -> Schema ref -> Value
render _ (BooleanSchema b) = Bool b
render refName (Reference ref) = object ["$ref" .= refName ref]
render refName (Constraints annotations rules) = Object (renderRules refName annotations rules)

renderRules :: (ref -> Text) -> Annotations -> [Rule ref] -> Object
renderRules refName annotations rules
  | KM.size flat == length entries = flat
  | otherwise = KM.fromList (("allOf" .= map (Object . KM.fromList) groups) : notes)
  where
    -- Each rule has unique fields. If construction repeats a keyword across
    -- rules, serialize them as separate conjuncts so no rule gets overwritten.
    groups = map fields rules
    entries = concat groups ++ notes
    flat = KM.fromList entries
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

schemaValue :: ClosedSchema -> Value
schemaValue (ClosedSchema definitions root) = case render namedRef root of
  Object fields -> Object (addDefinitions definitions fields)
  value -> value

addDefinitions :: V.Vector (Schema Ref) -> Object -> Object
addDefinitions definitions fields = KM.insert "$schema" (String draft) $
  if V.null definitions then fields
  else KM.insert "definitions" (Object $ KM.fromList $
    V.toList (V.imap (\i schema -> (Key.fromText (label i), render namedRef schema)) definitions)) fields

label :: Int -> Text
label i = "s" <> T.pack (show i)

namedRef :: Ref -> Text
namedRef (Ref i) = "#/definitions/" <> label i

schemaDescription :: ClosedSchema -> Maybe Text
schemaDescription (ClosedSchema definitions root) = do
  Constraints annotations _ <- rootSchema definitions root
  annotationDescription annotations

-- Follow only root references. A cycle or long chain can use the wrapped
-- representation without preventing the validator from interpreting the bundle.
rootSchema :: V.Vector (Schema Ref) -> Schema Ref -> Maybe (Schema Ref)
rootSchema definitions = follow (64 :: Int)
  where
    follow 0 _ = Nothing
    follow remaining (Reference (Ref i)) = follow (remaining - 1) (definitions V.! i)
    follow _ schema = Just schema

anyValue :: LocalSchema
anyValue = BooleanSchema True

literal :: Value -> LocalSchema
literal value = Constraints noAnnotations [Constant value]

stringValue, integerValue, booleanValue :: LocalSchema
stringValue = Constraints noAnnotations [Types (StringType :| [])]
integerValue = Constraints noAnnotations [Types (IntegerType :| [])]
booleanValue = Constraints noAnnotations [Types (BooleanType :| [])]

nullable :: LocalSchema -> LocalSchema
nullable schema = Constraints noAnnotations [AnyOf (literal Null :| [schema])]

arrayOf :: LocalSchema -> LocalSchema
arrayOf value = Constraints noAnnotations [Types (ArrayType :| []), Items value]

closedObject :: KM.KeyMap LocalSchema -> [Key] -> LocalSchema
closedObject props = Constraints noAnnotations . closedFields props

closedFields :: KM.KeyMap (Schema ref) -> [Key] -> [Rule ref]
closedFields props required =
  [Types (ObjectType :| []), ObjectFields (Just props) (Just required) (Just (BooleanSchema False))]

intersectBoundary :: ClosedSchema -> LocalSchema -> ClosedSchema
intersectBoundary (ClosedSchema definitions body) policy =
  ClosedSchema definitions (Constraints noAnnotations [AllOf (body :| [fmap absurd policy])])

asExplicitObject :: ClosedSchema -> Maybe ObjectSchema
asExplicitObject (ClosedSchema definitions root) = do
  Constraints notes rules <- rootSchema definitions root
  if Types (ObjectType :| []) `elem` rules
    then Just (ObjectSchema definitions notes rules)
    else Nothing

-- Each rule is a conjunct. Keep every upstream rule and add the policy
-- independently, including when the upstream already uses allOf.
restrictObject :: ObjectSchema -> LocalSchema -> ObjectSchema
restrictObject (ObjectSchema definitions notes rules) policy =
  ObjectSchema definitions notes (rules ++ [AllOf (fmap absurd policy :| [])])

-- Codex can omit experimental fields from a generated record without closing
-- additionalProperties. For a plain record, use its declarations as the
-- advertised interface. Leave composed schemas to the existing intersection.
limitToDeclaredFields :: ClosedSchema -> LocalSchema -> LocalSchema
limitToDeclaredFields (ClosedSchema definitions root) boundary
  | Just (Constraints _ rules) <- rootSchema definitions root
  , not (any composed rules)
  , [declared] <- [fields | ObjectFields (Just fields) _ _ <- rules]
  , Constraints notes [objectType, ObjectFields (Just fields) required extra] <- boundary =
      Constraints notes [objectType, ObjectFields (Just (KM.filterWithKey (\key _ -> KM.member key declared) fields)) required extra]
  | otherwise = boundary
  where
    composed (AllOf _) = True
    composed (AnyOf _) = True
    composed (OneOf _) = True
    composed (Not _) = True
    composed _ = False

-- Identify only unconditional contradictions. A successful check says
-- nothing about satisfiability; all constraints still apply at admission.
checkObjectBoundary :: LocalSchema -> ClosedSchema -> Either String ()
checkObjectBoundary boundary (ClosedSchema definitions root) =
  case boundary of
    Constraints _ [Types (ObjectType :| []), ObjectFields (Just fields) _ (Just (BooleanSchema False))] ->
      evalStateT (visit fields root) IntSet.empty
    _ -> Left "Expected a closed object for the control boundary"
  where
    visit :: KM.KeyMap LocalSchema -> Schema Ref -> StateT IntSet.IntSet (Either String) ()
    visit fields schema = case schema of
      Reference (Ref i) -> do
        seen <- get
        unless (IntSet.member i seen) $ do
          modify' (IntSet.insert i)
          visit fields (definitions V.! i)
      Constraints _ rules -> forM_ rules $ \rule -> case rule of
        Types types | ObjectType `notElem` types -> incompatible
        AllOf schemas -> mapM_ (visit fields) schemas
        ObjectFields props (Just required) _ -> mapM_ (checkRequired fields props) required
        Constant value | outside boundary value -> incompatible
        Enumeration values | all (outside boundary) values -> incompatible
        _ -> pure ()
      BooleanSchema False -> incompatible
      BooleanSchema True -> pure ()
    incompatible = lift (Left "Upstream parameters cannot satisfy the object control boundary")
    checkRequired fields props key = case KM.lookup key fields of
      Nothing -> lift (Left ("Required parameter " <> Key.toString key <> " is outside the control boundary"))
      Just (BooleanSchema True) -> pure ()
      Just limit -> forM_ (props >>= KM.lookup key >>= rootSchema definitions) $ \source ->
        case source of
          Constraints _ [Constant value] | outside limit value -> impossibleField key
          Constraints _ [Enumeration values] | all (outside limit) values -> impossibleField key
          _ -> pure ()
    impossibleField key =
      lift (Left ("Required parameter " <> Key.toString key <> " has no permitted literal value"))
    outside schema value = case validateSchema (ClosedSchema V.empty (fmap absurd schema)) value of
      Invalid _ -> True
      _ -> False

emptyObject :: ObjectSchema
emptyObject = ObjectSchema V.empty noAnnotations (closedFields KM.empty [])

wrappedObject :: Bool -> ClosedSchema -> ObjectSchema
wrappedObject required (ClosedSchema definitions body) =
  ObjectSchema definitions noAnnotations (closedFields (KM.singleton "params" body) ["params" | required])

objectValue :: ObjectSchema -> Object
objectValue (ObjectSchema definitions notes rules) =
  addDefinitions definitions (KM.insert "type" (String "object") (renderRules namedRef notes rules))

acceptsIntegerIds :: ClosedSchema -> Bool
acceptsIntegerIds (ClosedSchema definitions root) =
  case rootSchema definitions root of
    Just (Constraints _ [Types types]) -> isNumeric types || isTypeUnion types
    Just (Constraints _ [AnyOf (left :| [right])]) -> compatiblePair left right
    Just (Constraints _ [OneOf (left :| [right])]) -> compatiblePair left right
    _ -> False
  where
    isNumeric (t :| []) = t == IntegerType || t == NumberType
    isNumeric _ = False
    isTypeUnion (a :| [b]) =
      (a == StringType && isNumeric (b :| [])) || (b == StringType && isNumeric (a :| []))
    isTypeUnion _ = False
    compatiblePair left right =
      case (rootSchema definitions left, rootSchema definitions right) of
        (Just (Constraints _ [Types a]), Just (Constraints _ [Types b])) ->
          (a == StringType :| [] && isNumeric b) || (b == StringType :| [] && isNumeric a)
        _ -> False

data Validation a = Valid a | Invalid Text | ResourceExhausted deriving (Eq, Show, Functor)

validateObject :: ObjectSchema -> Object -> Validation Object
validateObject (ObjectSchema definitions notes rules) fields =
  fields <$ validateSchema (ClosedSchema definitions (Constraints notes rules)) (Object fields)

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

    hasType (Object _) ObjectType = True
    hasType (Array _) ArrayType = True
    hasType (String _) StringType = True
    hasType (Number _) NumberType = True
    hasType (Bool _) BooleanType = True
    hasType Null NullType = True
    hasType (Number n) IntegerType = isInteger n
    hasType _ _ = False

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
