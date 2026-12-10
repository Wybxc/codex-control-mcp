module Main (main) where

import Auth
import Control.Concurrent.Async (cancel, wait, waitCatch, withAsync)
import Control.Concurrent.STM
import Control.Monad (unless)
import Data.Aeson
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import MCP.Server.JsonRpc
import Rpc
import Schema
import System.Timeout (timeout)

main :: IO ()
main = do
  part "OAuth resource and identity checks" testOAuth
  part "JSON-RPC dialect" testDialect
  part "Schema references and method policy" testSchema
  part "Concurrent RPCs, approvals, timeouts, cancellation and disconnect" testConcurrent
  where
    part label test = do
      putStrLn label
      result <- timeout 5000000 test
      assert (result == Just ()) (label <> " timed out")

assert :: Bool -> String -> IO ()
assert result label = unless result (fail label)

expectRight :: Show a => Either a b -> IO b
expectRight = either (fail . show) pure

testOAuth :: IO ()
testOAuth = do
  let resourceUrl = "https://mcp.example.com/mcp"
      issuerUrl = "https://login.example.com/oauth"
      config uri = object
        [ "resource" .= String uri, "issuer" .= String issuerUrl
        , "introspectionEndpoint" .= String "https://login.example.com/oauth/introspect"
        , "introspectionClientId" .= String "mcp-resource"
        , "scope" .= String "codex:control", "subjects" .= [String "owner"]
        ]
      token audience member scopes = object
        [ "active" .= True, "iss" .= String issuerUrl, "aud" .= audience
        , "sub" .= String member, "scope" .= String scopes, "token_type" .= String "Bearer"
        ]
  oauth <- expectRight (eitherDecode (encode (config resourceUrl)))
  assert (validateIntrospection oauth (token (String resourceUrl) "owner" "codex:control another") == Granted)
    "The intended bearer token was denied"
  assert (validateIntrospection oauth (token (toJSON [resourceUrl, "other"]) "owner" "codex:control") == Granted)
    "Array-valued audiences were rejected"
  assert (validateIntrospection oauth (token (String "https://other.example.com/mcp") "owner" "codex:control") == InvalidToken)
    "A token for another resource was accepted"
  assert (validateIntrospection oauth (token (String resourceUrl) "guest" "codex:control") == WrongSubject)
    "A token for a different account was accepted"
  assert (validateIntrospection oauth (token (String resourceUrl) "owner" "codex:control-extra") == InsufficientScope)
    "A token with a similar scope was accepted"
  assert (validateIntrospection oauth (object ["active" .= False]) == InvalidToken)
    "An inactive token was accepted"
  assert (case eitherDecode (encode (config "http://mcp.example.com/mcp")) :: Either String OAuthConfig of
    Left _ -> True
    Right _ -> False)
    "OAuth accepted a cleartext resource URL"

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
  where
    isLeft = either (const True) (const False)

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
        , request "turn/steer" True [object ["type" .= String "array", "minItems" .= (1 :: Int)]]
        , request "thread/list" False [object ["type" .= String "null"]]
        , request "turn/interrupt" False [object ["type" .= [String "integer", String "null"]]]
        , request "initialize" False [], request "remoteControl/enable" False []
        ]
  tools <- expectRight (compileRegistry (bundle variants))
  let tree = tools Map.! "codex_thread_read"
      fields = toolSchema tree
      wrapped = tools Map.! "codex_turn_steer"
      optional = tools Map.! "codex_turn_interrupt"
      empty = tools Map.! "codex_thread_list"
  assert (toolDescription tree == "Read a tree." && toolParamMode tree == ObjectParams) "Lost object parameters or description"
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
  assert (rpcArguments wrapped (KM.singleton "params" (toJSON [1 :: Int])) == Right (Just (toJSON [1 :: Int])))
    "Non-object arguments were not unwrapped"
  assert (rpcArguments wrapped KM.empty /= Right Nothing) "Accepted missing required wrapped params"
  assert (rpcArguments optional (KM.singleton "params" Null) == Right (Just Null)
       && rpcArguments optional KM.empty == Right Nothing) "Conflated absent and null parameters"
  assert (toolParamMode empty == NoParams && rpcArguments empty KM.empty == Right Nothing) "No-arg tool expected params"
  let policy = Policy (Set.singleton "*") (Set.singleton "thread/read")
  assert (Map.keysSet (visibleTools policy tools) == Set.fromList
    ["codex_thread_list", "codex_turn_interrupt", "codex_turn_steer"]) "Exposure policy was not applied"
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
          ServerRequest req -> assert (requestId req == RequestIdText "approval-1") "Unexpected approval event"
          _ -> fail "Did not dispatch approval"
        empty <- atomically (isEmptyTQueue tx)
        assert empty "Sent a decision on a shared approval"
    withAsync (rpcCall 50000 rpc "timeout" Nothing) $ \timed -> do
      timedId <- outgoingId readSent
      result <- wait timed
      assert (result == Left (TimedOut True)) "Failed to report unknown execution after timeout"
      response timedId Null
    withAsync (call "cancelled" Nothing) $ \cancelled -> do
      cancelledId <- outgoingId readSent
      cancel cancelled
      response cancelledId Null
    withAsync (call "pending" Nothing) $ \pendingCall -> do
      _ <- outgoingId readSent
      atomically (writeTQueue rx (Left "fixture disconnected"))
      result <- wait pendingCall
      assert (result == Left (Disconnected True)) "Pending call did not terminate on disconnect"
    _ <- waitCatch worker
    result <- call "too late" Nothing
    assert (result == Left (Disconnected False)) "A closed RPC accepted a new request"

outgoingId :: IO BL.ByteString -> IO RequestId
outgoingId next = do
  message <- next >>= expectRight . decodeCodex
  case message of
    JsonRpcMessageRequest request -> pure (requestId request)
    _ -> fail ("Expected an outgoing request, received " <> show message)
