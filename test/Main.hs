module Main (main) where

import Control.Concurrent.Async (cancel, mapConcurrently, wait, waitCatch, withAsync)
import Control.Concurrent.STM
import Control.Monad (replicateM)
import Data.Aeson
import Data.Either (isLeft)
import Data.List (nub)
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import MCP.Server.JsonRpc
import Rpc
import Schema
import System.Timeout (timeout)
import Test.Tasty
import Test.Tasty.HUnit (assertBool, testCase)
import qualified Test.Tasty.QuickCheck as QC
import ToolPolicy

main :: IO ()
main = defaultMain $ testGroup "bridge"
  [ testCase "JSON-RPC dialect" testDialect
  , testCase "Cross-file recursive schemas and envelope errors" testSchema
  , testCase "Tool policy and parameter restrictions" testPolicy
  , testCase "Concurrent requests, cancellation and disconnect" $
      timeout 5000000 testConcurrent >>= assertBool "RPC test timed out" . (== Just ())
  , testCase "Pending requests are bounded" $
      timeout 5000000 testCapacity >>= assertBool "Capacity test timed out" . (== Just ())
  , QC.testProperty "Required array codec keeps every valid array" propertyArrayCodec
  ]

assert :: Bool -> String -> IO ()
assert value label = assertBool label value

expectRight :: Show a => Either a b -> IO b
expectRight = either (fail . show) pure

testPolicy :: IO ()
testPolicy = do
  start <- expectRight (methodName "turn/start")
  raw <- expectRight (methodName "command/exec")
  other <- expectRight (methodName "thread/name/set")
  let defaults = Policy DefaultMethods Set.empty
      wildcard = Policy AllEligibleMethods (Set.singleton other)
      request = object
        [ "properties" .= object
          [ "method" .= object ["const" .= String "turn/start"]
          , "params" .= object
            [ "type" .= String "object"
            , "properties" .= object
              [ "threadId" .= object ["type" .= String "string"]
              , "input" .= object ["type" .= String "array", "minItems" .= (1 :: Int)]
              , "permissions" .= Bool True
              ]
            , "required" .= [String "threadId", String "input"]
            , "additionalProperties" .= False
            ]
          ]
        , "required" .= [String "method", String "params"]
        ]
      bundle = Map.singleton "ClientRequest.json" (object ["oneOf" .= [request]])
      args item = KM.fromList ["threadId" .= String "id", "input" .= [item]]
      text = object ["type" .= String "text", "text" .= String "hello"]
  assert (authorizedMethod defaults start && not (authorizedMethod defaults other)) "Default method selection failed"
  assert (not (authorizedMethod wildcard raw || authorizedMethod wildcard other)) "Reserved or denied method was exposed"
  registry <- expectRight (compileRegistry bundle)
  tool <- maybe (fail "Missing turn/start tool") pure (Map.lookup "codex_turn_start" registry)
  let codec = toolCodec tool
  case KM.lookup "properties" (inputSchema codec) of
    Just (Object published) ->
      assert (Set.fromList (KM.keys published) == Set.fromList ["input", "threadId"])
        "The published schema included unavailable parameters"
    _ -> fail "Missing published argument properties"
  assert (decodeArguments codec (args text) == Right (Just (Object (args text)))) "Text turn was denied"
  assert (isLeft (decodeArguments codec (KM.insert "permissions" Null (args text)))) "Execution override was accepted"
  assert (isLeft (decodeArguments codec (args (object ["type" .= String "localImage"])))) "Local-file input was accepted"
  assert (isLeft (decodeArguments codec (KM.insert "input" (toJSON ([] :: [Value])) (args text)))) "Upstream minimum length was lost"

propertyArrayCodec :: [Int] -> QC.Property
propertyArrayCodec numbers =
  let values = toJSON numbers
      request = object
        [ "properties" .= object
          [ "method" .= object ["const" .= String "thread/read"]
          , "params" .= object ["type" .= String "array", "items" .= object ["type" .= String "integer"]]
          ]
        , "required" .= [String "method", String "params"]
        ]
      bundle = Map.singleton "ClientRequest.json" (object ["oneOf" .= [request]])
  in case compileRegistry bundle of
    Right registry | Just tool <- Map.lookup "codex_thread_read" registry ->
      decodeArguments (toolCodec tool) (KM.singleton "params" values) QC.=== Right (Just values)
    other -> QC.counterexample (show other) False

testDialect :: IO ()
testDialect = do
  let method = JsonRpcMessageRequest (JsonRpcRequest "2.0" (RequestIdNumber 5) "turn/start" (Just Null))
  assert (decodeCodex (encodeCodex method) == Right method) "Explicit null parameters were lost"
  assert (eitherDecode (encodeCodex method) == Right
    (object ["method" .= String "turn/start", "id" .= (5 :: Int), "params" .= Null]))
    "Codex outbound dialect differs"
  assert (decodeCodex "{\"id\":5,\"result\":null}" ==
    Right (JsonRpcMessageResponse (makeSuccessResponse (RequestIdNumber 5) Null)))
    "Null result did not survive decoding"
  assert (isLeft (decodeCodex "{\"id\":5,\"result\":null,\"error\":null}"))
    "Accepted response with conflicting result and error"
  assert (isLeft (decodeCodex "{\"jsonrpc\":\"1.0\",\"method\":\"turn/started\"}"))
    "Accepted the wrong JSON-RPC version"

testSchema :: IO ()
testSchema = do
  let ref target = object ["$ref" .= String target]
      request :: Text -> Bool -> [Value] -> Value
      request name required params = object
        [ "properties" .= object
            (["method" .= object ["const" .= String name]] ++ ["params" .= value | value <- params])
        , "required" .= (["method" :: Text] ++ ["params" | required])
        ]
      bundle requests = Map.fromList
        [ ("ClientRequest.json", object ["oneOf" .= requests])
        , ("schemas/request.json", request "thread/read" True [ref "node.json"])
        , ("schemas/node.json", object
            [ "type" .= String "object", "description" .= String "Read a tree."
            , "required" .= [String "name"], "additionalProperties" .= False
            , "properties" .= object
              [ "next" .= ref "#", "name" .= ref "../common.json#/definitions/a~1b~0%20c"
              , "literal" .= object ["const" .= ref "#keep-as-data"]
              ]
            ])
        , ("common.json", object ["definitions" .= object
            ["a/b~ c" .= object ["type" .= String "string", "minLength" .= (2 :: Int)]]])
        ]
      variants =
        [ ref "schemas/request.json"
        , request "model/list" True [object ["type" .= String "array", "minItems" .= (1 :: Int)]]
        , request "thread/list" False [object ["type" .= String "null"]]
        , request "turn/interrupt" False [object ["type" .= [String "integer", String "null"]]]
        , request "initialize" False [], request "remoteControl/enable" False []
        ]
  tools <- expectRight (compileRegistry (bundle variants))
  let tree = tools Map.! "codex_thread_read"
      fields = inputSchema (toolCodec tree)
      wrapped = tools Map.! "codex_model_list"
      optional = tools Map.! "codex_turn_interrupt"
      nullable = tools Map.! "codex_thread_list"
      empty = tools Map.! "codex_initialize"
  assert (toolDescription tree == "Read a tree." && KM.lookup "type" fields == Just (String "object")) "Lost object parameters or description"
  assert (KM.lookup "additionalProperties" fields == Just (Bool False)) "Lost root constraint"
  case (KM.lookup "properties" fields, KM.lookup "definitions" fields) of
    (Just (Object props), Just (Object defs)) -> do
      let self = KM.lookup "next" props
      assert (any (hasRecursiveChild self) (KM.elems defs)) "Did not preserve recursion"
      assert (object ["type" .= String "string", "minLength" .= (2 :: Int)] `elem` KM.elems defs)
        "Failed to resolve a percent-encoded cross-file pointer"
      assert (KM.lookup "literal" props == Just (object ["const" .= ref "#keep-as-data"]))
        "Rewrote a literal as a schema"
    _ -> fail "Missing schema properties or definitions"
  assert (decodeArguments (toolCodec wrapped) (KM.singleton "params" (toJSON [1 :: Int])) == Right (Just (toJSON [1 :: Int])))
    "Non-object arguments were not unwrapped"
  assert (decodeArguments (toolCodec wrapped) KM.empty /= Right Nothing) "Accepted missing required wrapped params"
  assert (decodeArguments (toolCodec optional) (KM.singleton "params" Null) == Right (Just Null)
       && decodeArguments (toolCodec optional) KM.empty == Right Nothing) "Conflated absent and null parameters"
  assert (decodeArguments (toolCodec empty) KM.empty == Right Nothing) "No-arg tool expected params"
  assert (decodeArguments (toolCodec nullable) KM.empty == Right Nothing
       && decodeArguments (toolCodec nullable) (KM.singleton "params" Null) == Right (Just Null))
    "An optional null-only parameter was erased"
  let valid = KM.fromList ["name" .= String "root", "next" .= object ["name" .= String "child"]]
      invalidTree = KM.insert "next" (object ["name" .= String "x"]) valid
  assert (decodeArguments (toolCodec tree) valid == Right (Just (Object valid))) "Recursive arguments were rejected"
  assert (isLeft (decodeArguments (toolCodec tree) invalidTree)) "Nested current schema constraint was ignored"
  let invalid = request "thread/read" True [ref "missing.json"]
      collision = request "Thread.Read" False []
  assert (either (const True) (const False) (compileRegistry (bundle [invalid]))) "Missing reference was accepted"
  assert (either (const True) (const False) (compileRegistry (bundle (collision : variants)))) "Tool name collision was accepted"
  where
    hasRecursiveChild self (Object node) = case KM.lookup "properties" node of
      Just (Object props) -> KM.lookup "next" props == self
      _ -> False
    hasRecursiveChild _ _ = False

testConcurrent :: IO ()
testConcurrent = do
  rx <- newTQueueIO
  tx <- newTQueueIO
  event <- newTQueueIO
  ready <- newEmptyTMVarIO
  let feed = atomically . writeTQueue rx . Right
      readSent = atomically (readTQueue tx)
      response idValue value = feed (encodeCodex (JsonRpcMessageResponse (makeSuccessResponse idValue value)))
      wire = RpcWire (atomically (readTQueue rx) >>= either fail pure) (atomically . writeTQueue tx)
  withAsync (withRpc wire (atomically . writeTQueue event) $ \rpc -> do
    atomically (putTMVar ready rpc)
    atomically retry) $ \worker -> do
    rpc <- atomically (takeTMVar ready)
    let call = rpcCall 1000000 rpc
    withAsync (call "first" Nothing) $ \first -> do
      firstId <- outgoingId readSent
      withAsync (call "second" Nothing) $ \second -> do
        secondId <- outgoingId readSent
        feed "{\"id\":\"approval-1\",\"method\":\"item/commandExecution/requestApproval\"}"
        response secondId (String "second")
        response firstId (String "first")
        resultFirst <- wait first
        resultSecond <- wait second
        assert (resultFirst == Right (String "first") && resultSecond == Right (String "second")) "Out-of-order replies mismatched"
        report <- atomically (readTQueue event)
        case report of
          ServerRequest SharedDecision req -> assert (requestId req == RequestIdText "approval-1") "Unexpected approval event"
          _ -> fail "Did not dispatch approval"
        empty <- atomically (isEmptyTQueue tx)
        assert empty "Sent a decision on a shared approval"
        feed "{\"id\":\"new-callback\",\"method\":\"future/userDecision\"}"
        unknown <- atomically (readTQueue event)
        case unknown of
          ServerRequest UnknownCallback _ -> pure ()
          _ -> fail "A new callback was classified without a protocol rule"
        stillEmpty <- atomically (isEmptyTQueue tx)
        assert stillEmpty "Answered an unknown callback"
    withAsync (rpcCall 250000 rpc "timeout" Nothing) $ \timed -> do
      timedId <- outgoingId readSent
      result <- wait timed
      assert (result == Left (TimedOut PossiblySent)) "Failed to report unknown execution after timeout"
      response timedId Null
    withAsync (call "cancelled" Nothing) $ \cancelled -> do
      cancelledId <- outgoingId readSent
      cancel cancelled
      response cancelledId Null
    withAsync (call "pending" Nothing) $ \pendingCall -> do
      _ <- outgoingId readSent
      atomically (writeTQueue rx (Left "fixture disconnected"))
      result <- wait pendingCall
      assert (result == Left (Disconnected PossiblySent)) "Pending call did not terminate on disconnect"
    _ <- waitCatch worker
    result <- call "too late" Nothing
    assert (result == Left (Disconnected DefinitelyNotSent)) "A closed RPC accepted a new request"

testCapacity :: IO ()
testCapacity = do
  rx <- newEmptyTMVarIO
  tx <- newTQueueIO
  ready <- newEmptyTMVarIO
  let wire = RpcWire (atomically (takeTMVar rx) >> fail "fixture closed") (atomically . writeTQueue tx)
  withAsync (withRpc wire (const (pure ())) (\rpc -> atomically (putTMVar ready rpc) >> atomically retry)) $ \worker -> do
    rpc <- atomically (takeTMVar ready)
    let call = rpcCall 4000000 rpc "capacity-test" Nothing
    withAsync (mapConcurrently (const call) [1..32 :: Int]) $ \batch -> do
      ids <- replicateM 32 (outgoingId (atomically (readTQueue tx)))
      assert (length ids == length (nub ids)) "Concurrent IDs were not unique"
      rejected <- call
      assert (rejected == Left Saturated) "Request admission failed to bound pending calls"
      atomically (putTMVar rx ())
      results <- wait batch
      assert (all (== Left (Disconnected PossiblySent)) results) "Disconnect left a pending caller waiting"
      _ <- waitCatch worker
      pure ()

outgoingId :: IO BL.ByteString -> IO RequestId
outgoingId next = do
  message <- next >>= expectRight . decodeCodex
  case message of
    JsonRpcMessageRequest request -> pure (requestId request)
    _ -> fail ("Expected an outgoing request, received " <> show message)
