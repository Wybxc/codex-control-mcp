{-# LANGUAGE RankNTypes #-}
module Main (main) where

import Control.Concurrent (yield)
import Control.Concurrent.Async (Async, asyncThreadId, cancel, mapConcurrently, wait, waitCatch, withAsync)
import Control.Concurrent.STM hiding (check)
import Control.Monad (forM_, replicateM)
import Data.Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as BL
import Data.Either (isLeft)
import Data.List (nub)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Conc (BlockReason (BlockedOnSTM), ThreadStatus (ThreadBlocked), threadStatus)
import MCP.Server.JsonRpc
import Rpc
import Schema
import SchemaDocument
import System.Timeout (timeout)
import Test.Tasty hiding (after)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))
import qualified Test.Tasty.QuickCheck as QC
import ToolPolicy

main :: IO ()
main = defaultMain $ testGroup "bridge"
  [ testGroup "schema and codec"
      [ testCase "closed local, cross-file and mutually recursive references" testReferences
      , testCase "reject malformed constraints, unresolved references and name collisions" testFailures
      , testCase "recursive validation reports resource exhaustion" testBudget
      , testCase "wildcard policy stays inside the eligible set" testWildcard
      , QC.testProperty "serialized constraints and kind inference agree with an independent oracle" propertySchema
      , QC.testProperty "all codec modes preserve valid inputs in both directions" propertyCodecs
      , QC.testProperty "authorization is the intersection of policy and upstream constraints" propertyPolicy
      ]
  , testGroup "RPC"
      [ testCase "Codex wire shape and absent versus null" testDialect
      , localTest "out-of-order replies, late replies and callback deferral" testConcurrent
      , localTest "pre-claim withdrawal prevents a write" testWithdrawal
      , localTest "disconnect cleanup, new session and no replay" testDisconnect
      , localTest "pending admissions are bounded" testCapacity
      ]
  ]
  where
    localTest name run = testCase name $
      timeout 8000000 run >>= assertBool "RPC fixture timed out" . (== Just ())

expectRight :: Show a => Either a b -> IO b
expectRight = either (fail . show) pure

objectType, stringType, integerType :: Value
objectType = object ["type" .= String "object"]
stringType = object ["type" .= String "string"]
integerType = object ["type" .= String "integer"]

ref :: Text -> Value
ref destination = object ["$ref" .= destination]

request :: Text -> Bool -> Maybe Value -> Value
request name required schema = object
  [ "properties" .= object
      (["method" .= object ["const" .= String name]] ++ ["params" .= value | Just value <- [schema]])
  , "required" .= ([String "method"] ++ [String "params" | required])
  ]

bundle :: [Value] -> Documents
bundle variants = Map.singleton "ClientRequest.json" (object ["oneOf" .= variants])

codecFor :: Text -> Bool -> Maybe Value -> Either String ParamCodec
codecFor name required schema = do
  protocol <- compileRegistry (bundle [request name required schema])
  withRegistry protocol $ \registry ->
    case registryTools registry of
      [tool] -> pure (toolCodec tool)
      _ -> Left "Expected one tool"

defaultPolicy :: Policy
defaultPolicy = Policy DefaultMethods Set.empty

testReferences :: IO ()
testReferences = do
  let entry = ref "schemas/request.json"
      description = String "Read a tree."
      property = ref "../common.json#/definitions/a~1b~0%20c"
      constant = object ["const" .= ref "#keep-as-data"]
      docs = Map.union (bundle [entry]) $ Map.fromList
        [ ("schemas/request.json", request "thread/read" True (Just (ref "a.json")))
        , ("schemas/a.json", object
            [ "type" .= String "object", "description" .= description
            , "properties" .= object ["name" .= property, "next" .= ref "b.json", "literal" .= constant]
            , "required" .= [String "name"], "additionalProperties" .= False
            ])
        , ("schemas/b.json", object
            [ "type" .= String "object", "properties" .= object ["back" .= ref "a.json"]
            , "required" .= [String "back"]
            ])
        , ("common.json", object ["definitions" .= object
            ["a/b~ c" .= object ["type" .= String "string", "minLength" .= (2 :: Int)]]])
        ]
      good = KM.fromList ["name" .= String "root", "next" .= object ["back" .= object ["name" .= String "leaf"]]]
  protocol <- expectRight (compileRegistry docs)
  withRegistry protocol $ \registry -> do
    tool <- maybe (fail "Missing tree tool") pure (lookupTool "codex_thread_read" registry)
    let codec = toolCodec tool
        fields = inputSchema codec
    toolDescription tool @?= "Read a tree."
    KM.lookup "type" fields @?= Just (String "object")
    decodeArguments codec good @?= Valid (Just (Object good))
    assertBool "Nested constraints were not retained" (invalid (decodeArguments codec (KM.insert "name" (String "x") good)))
    case KM.lookup "definitions" fields of
      Just (Object defs) -> do
        KM.size defs @?= 3
        let lookupPath path = case localReferenceKey path of
              Just key -> KM.member key defs
              Nothing -> False
            objectProperty key node = case node of
              Object o | Just (Object p) <- KM.lookup "properties" o -> KM.lookup key p
              _ -> Nothing
            edges = [path | node <- KM.elems defs, key <- ["name","next","back"],
                            Just (Object link) <- [objectProperty key node],
                            Just (String path) <- [KM.lookup "$ref" link]]
        length edges @?= 3
        assertBool "Emitted references are closed" (all lookupPath edges)
        assertBool "A reference inside a literal must stay literal"
          (Just constant `elem` map (objectProperty "literal") (KM.elems defs))
      _ -> fail "Missing closed definitions"
  -- In Draft 7 a ref's siblings have no effect, even if they would reject.
  let siblingDoc = Map.singleton "root.json" (object ["definitions" .= object ["$id" .= stringType]])
  sibling <- expectRight $ closeSchema siblingDoc "root.json"
    (object ["$ref" .= String "#/definitions/$id", "not" .= Bool True])
  validateSchema sibling (String "accepted") @?= Valid (String "accepted")

-- Parse a reference in the golden fixtures independently of the compiler.
localReferenceKey :: Text -> Maybe Key
localReferenceKey = fmap Key.fromText . T.stripPrefix "#/definitions/"

testFailures :: IO ()
testFailures = do
  let rejected values = assertBool "Malformed schema accepted" (isLeft (compileRegistry (bundle values)))
      single schema = rejected [request "thread/read" True (Just schema)]
  single (ref "missing.json")
  single (object ["type" .= ([String "object", String "object"])])
  single (object ["anyOf" .= ([] :: [Value])])
  single (object ["maxItems" .= (-1 :: Int)])
  single (object ["pattern" .= String "unsupported"])
  single (object ["minLength" .= Null])
  single (object ["description" .= Null])
  single (object ["readOnly" .= String "true"])
  single (object ["examples" .= Bool False])
  rejected []
  rejected [request "thread/read" False Nothing, request "Thread.Read" False Nothing]

testBudget :: IO ()
testBudget = do
  let loop = ref "#"
  closed <- expectRight (closeSchema (Map.singleton "loop.json" loop) "loop.json" loop)
  validateSchema closed Null @?= ResourceExhausted
  possibleKinds closed @?= Set.fromList [minBound .. maxBound]

testWildcard :: IO ()
testWildcard = do
  protocol <- expectRight $ compileRegistry $ bundle
    [request "thread/read" False Nothing, request "command/exec" False Nothing]
  withRegistry protocol $ \registry -> do
    let policy = Policy AllEligibleMethods Set.empty
    assertBool "Eligible method was rejected" $
      not (isLeft (authorize policy registry "codex_thread_read" KM.empty))
    assertBool "Ineligible method crossed the wildcard policy" $
      isLeft (authorize policy registry "codex_command_exec" KM.empty)

propertySchema :: Int -> QC.Property
propertySchema bound =
  QC.forAll sample $ \(candidate, expectedKind, shouldAccept) ->
    let rule = object ["anyOf" .=
          [object ["type" .= String "integer", "minimum" .= bound],
           object ["type" .= String "string", "minLength" .= (2 :: Int)]]]
    in case closeSchema Map.empty "root.json" rule of
      Left err -> QC.counterexample err False
      Right closed -> QC.conjoin
        [ accepted (validateSchema closed candidate) QC.=== shouldAccept
        , QC.property (not shouldAccept || Set.member expectedKind (possibleKinds closed))
        , schemaValue closed QC.=== object
            ["$schema" .= String "http://json-schema.org/draft-07/schema#", "anyOf" .=
              [object ["type" .= String "integer", "minimum" .= bound],
               object ["type" .= String "string", "minLength" .= (2 :: Int)]]]
        ]
  where
    sample = QC.oneof
      [ (\n -> (toJSON n, NumberKind, n >= bound)) <$> QC.chooseInt (-100,100)
      , (\count -> (String (T.replicate count "文"), StringKind, count >= 2)) <$> QC.chooseInt (0,5)
      , pure (Null, NullKind, False)
      , pure (object [], ObjectKind, False)
      ]

propertyCodecs :: [Int] -> QC.Property
propertyCodecs numbers = QC.conjoin
  [ check (codecFor "thread/list" False Nothing) Nothing KM.empty
  , check (codecFor "thread/list" False (Just (object ["type" .= String "null"]))) Nothing KM.empty
  , check (codecFor "thread/list" False (Just (object ["type" .= String "null"]))) (Just Null) (KM.singleton "params" Null)
  , check (codecFor "thread/read" True (Just objectType)) (Just (Object fields)) fields
  , check (codecFor "thread/read" True (Just arrayRule)) (Just values) (KM.singleton "params" values)
  , case codecFor "thread/read" True (Just arrayRule) of
      Right codec -> QC.property (invalid (decodeArguments codec (KM.singleton "params" (toJSON [String "not an integer"]))))
      Left err -> QC.counterexample err False
  ]
  where
    values = toJSON numbers
    fields = KM.singleton "numbers" values
    arrayRule = object ["type" .= String "array", "items" .= integerType]
    check (Left err) _ _ = QC.counterexample err False
    check (Right codec) params arguments = QC.conjoin
      [ encodeArguments codec params QC.=== Valid arguments
      , decodeArguments codec arguments QC.=== Valid params
      , (decodeArguments codec <$> encodeArguments codec params) QC.=== Valid (Valid params)
      ]

propertyPolicy :: Bool -> Bool -> Bool -> Bool -> QC.Property
propertyPolicy textInput addOverride nonempty allowed =
  case compileRegistry (bundle [request "turn/start" True (Just upstream)]) of
    Left err -> QC.counterexample err False
    Right protocol -> withRegistry protocol $ \registry ->
      let policy = if allowed then defaultPolicy else Policy (ExplicitMethods Set.empty) Set.empty
          outcome = authorize policy registry "codex_turn_start" args
          expected = textInput && not addOverride && nonempty && allowed
      in case outcome of
        Right authorized -> QC.conjoin
          [ QC.property expected, requestParts authorized QC.=== ("turn/start", Just (Object args)) ]
        Left _ -> QC.property (not expected)
  where
    upstream = object
      [ "type" .= String "object"
      , "properties" .= object
        [ "threadId" .= stringType
        , "permissions" .= Bool True
        , "input" .= object ["type" .= String "array", "minItems" .= (1 :: Int)]
        ]
      , "required" .= [String "threadId", String "input"]
      , "additionalProperties" .= False
      ]
    item = object ["type" .= String (if textInput then "text" else "localImage")]
    args = KM.fromList $ ["threadId" .= String "test", "input" .= [item | nonempty]]
                       ++ ["permissions" .= Null | addOverride]

accepted :: Validation a -> Bool
accepted (Valid _) = True
accepted _ = False

invalid :: Validation a -> Bool
invalid (Invalid _) = True
invalid _ = False

testDialect :: IO ()
testDialect = do
  let method params = JsonRpcMessageRequest (JsonRpcRequest "2.0" (RequestIdNumber 5) "turn/start" params)
  forM_ [Nothing, Just Null] $ \params ->
    decodeCodex (encodeCodex (method params)) @?= Right (method params)
  eitherDecode (encodeCodex (method (Just Null))) @?= Right
    (object ["method" .= String "turn/start", "id" .= (5 :: Int), "params" .= Null])
  decodeCodex "{\"id\":5,\"result\":null}" @?=
    Right (JsonRpcMessageResponse (makeSuccessResponse (RequestIdNumber 5) Null))
  forM_ ["{\"id\":5,\"result\":null,\"error\":null}", "{\"jsonrpc\":\"1.0\",\"method\":\"turn/started\"}"] $
    assertBool "Malformed RPC message accepted" . isLeft . decodeCodex

withRequests :: (forall p. Registry p -> AuthorizedRequest p -> AuthorizedRequest p -> IO a) -> IO a
withRequests run = do
  protocol <- expectRight (compileRegistry (bundle [request "thread/list" False Nothing, request "thread/read" False Nothing]))
  withRegistry protocol $ \registry -> do
    first <- expectRight (authorize defaultPolicy registry "codex_thread_list" KM.empty)
    second <- expectRight (authorize defaultPolicy registry "codex_thread_read" KM.empty)
    run registry first second

data Running p = forall c. Running (Session p c)

withTestSession :: Registry p -> RpcWire -> (RpcEvent -> IO ())
                -> (forall c. Session p c -> Async () -> IO a) -> IO a
withTestSession registry wire report test = do
  ready <- newEmptyTMVarIO
  let serve = withConnection wire report $ \connection -> do
        atomically (putTMVar ready (Running (bindSession registry connection)))
        atomically retry
  withAsync serve $ \worker -> do
    Running session <- atomically (takeTMVar ready)
    test session worker

data WireFixture = WireFixture RpcWire (TQueue (Either String BL.ByteString)) (TQueue BL.ByteString)

newWireFixture :: IO WireFixture
newWireFixture = do
  rx <- newTQueueIO
  tx <- newTQueueIO
  pure (WireFixture (RpcWire (atomically (readTQueue rx) >>= either fail pure) (atomically . writeTQueue tx)) rx tx)

respond :: TQueue (Either String BL.ByteString) -> RequestId -> Value -> IO ()
respond rx i value = atomically (writeTQueue rx (Right (encodeCodex (JsonRpcMessageResponse (makeSuccessResponse i value)))))

nextRequest :: TQueue BL.ByteString -> IO JsonRpcRequest
nextRequest tx = do
  sent <- atomically (readTQueue tx) >>= expectRight . decodeCodex
  case sent of
    JsonRpcMessageRequest out -> pure out
    _ -> fail "Expected an outgoing request"

testConcurrent :: IO ()
testConcurrent = withRequests $ \registry first second -> do
  WireFixture wire rx tx <- newWireFixture
  events <- newTQueueIO
  withTestSession registry wire (atomically . writeTQueue events) $ \session _ -> do
    withAsync (dispatch 4 session first) $ \a -> do
      i <- requestId <$> nextRequest tx
      withAsync (dispatch 4 session second) $ \b -> do
        j <- requestId <$> nextRequest tx
        respond rx j (String "second")
        respond rx i (String "first")
        wait a >>= (@?= Responded (String "first"))
        wait b >>= (@?= Responded (String "second"))
    atomically (writeTQueue rx (Right "{\"id\":\"new\",\"method\":\"future/userDecision\"}"))
    atomically (readTQueue events) >>= (@?= DeferredServerRequest)
    atomically (isEmptyTQueue tx) >>= assertBool "A shared callback received a response"
    withAsync (dispatch 0.25 session first) $ \late -> do
      i <- requestId <$> nextRequest tx
      wait late >>= (@?= Indeterminate TimedOut)
      respond rx i (String "too late")
      withAsync (dispatch 4 session second) $ \current -> do
        j <- requestId <$> nextRequest tx
        assertBool "An expired ID was reused" (j /= i)
        respond rx j Null
        wait current >>= (@?= Responded Null)

testWithdrawal :: IO ()
testWithdrawal = withRequests $ \registry first second -> do
  WireFixture base rx tx <- newWireFixture
  release <- newEmptyTMVarIO
  let wire = base { send = \frame -> send base frame >> atomically (readTMVar release) }
  withTestSession registry wire (const (pure ())) $ \session _ ->
    withAsync (dispatch 4 session first) $ \inFlight -> do
      initial <- nextRequest tx
      withAsync (dispatch 4 session second) $ \queued -> do
        let waitUntilRegistered = do
              status <- threadStatus (asyncThreadId queued)
              case status of
                ThreadBlocked BlockedOnSTM -> pure ()
                _ -> yield >> waitUntilRegistered
        waitUntilRegistered
        cancel queued
      dispatch 0.05 session second >>= (@?= NotDispatched TimedOut)
      atomically (putTMVar release ())
      respond rx (requestId initial) Null
      wait inFlight >>= (@?= Responded Null)
      withAsync (dispatch 4 session first) $ \after -> do
        out <- nextRequest tx
        requestMethod out @?= "thread/list"
        respond rx (requestId out) Null
        wait after >>= (@?= Responded Null)

testDisconnect :: IO ()
testDisconnect = withRequests $ \registry first second -> do
  WireFixture wire rx tx <- newWireFixture
  withTestSession registry wire (const (pure ())) $ \session worker ->
    withAsync (dispatch 4 session first) $ \pending -> do
      _ <- nextRequest tx
      atomically (writeTQueue rx (Left "fixture disconnected"))
      wait pending >>= (@?= Indeterminate Disconnected)
      _ <- waitCatch worker
      dispatch 4 session second >>= (@?= NotDispatched Disconnected)
  WireFixture fresh freshRx freshTx <- newWireFixture
  withTestSession registry fresh (const (pure ())) $ \session _ ->
    withAsync (dispatch 4 session second) $ \requested -> do
      out <- nextRequest freshTx
      requestMethod out @?= "thread/read"
      respond freshRx (requestId out) Null
      wait requested >>= (@?= Responded Null)
      atomically (isEmptyTQueue freshTx) >>= assertBool "A dispatched request was replayed"

testCapacity :: IO ()
testCapacity = withRequests $ \registry first second -> do
  WireFixture wire rx tx <- newWireFixture
  withTestSession registry wire (const (pure ())) $ \session _ ->
    withAsync (mapConcurrently (const (dispatch 4 session first)) [1..32 :: Int]) $ \batch -> do
      ids <- map requestId <$> replicateM 32 (nextRequest tx)
      length (nub ids) @?= 32
      dispatch 4 session second >>= (@?= NotDispatched Saturated)
      atomically (writeTQueue rx (Left "fixture disconnected"))
      results <- wait batch
      assertBool "Disconnect left pending calls" (all (== Indeterminate Disconnected) results)
