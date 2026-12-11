module EventsTests (tests) where

import qualified CodexEvents as Codex
import Control.Concurrent.Async (withAsync, wait)
import Control.Concurrent.STM
import Control.Monad (forM_, replicateM)
import Data.Aeson
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import Data.Time.Clock (getCurrentTime)
import qualified Rpc
import JsonRpc
import qualified MCP.Events as Events
import qualified MCP.Runtime as MCP
import qualified MCP.Webhook as Webhook
import Network.Socket
import SchemaDocument (loadDocuments)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

tests :: TestTree
tests = testGroup "events"
  [ testCase "FIFO overflow keeps the newest events in order" fifo
  , testCase "native schemas gate explicit projections and nested fields never leak" projection
  , testCase "attention reenters after an edge clears or a new request arrives" attention
  , testCase "signed verification, idempotence, filtering, retry and restart" lifecycle
  , testCase "Standard Webhooks signature and callback address policy" webhook
  ]

fifo :: IO ()
fifo = atomically (do
  queue <- newTBQueue 2
  dropped <- newTVar (0 :: Int)
  mapM_ (Events.enqueueLatest queue dropped) ([1,2,3,4] :: [Int])
  kept <- replicateM 2 (readTBQueue queue)
  (kept,) <$> readTVar dropped
  ) >>= (@?= ([3,4], 2))

fixture :: Value
fixture = object ["oneOf" .= [variant "turn/completed" validTurn, variant "turn/started" validTurn,
                             variant "private/tokenDelta" (object ["type" .= String "object"])]]
  where
    variant name schema = object ["properties" .= object ["method" .= object ["const" .= (name :: Text)], "params" .= schema]]
    required names properties = object ["type" .= String "object", "required" .= (names :: [Text]), "properties" .= object properties]
    string = object ["type" .= String "string"]
    validTurn = required ["threadId", "turn"] ["threadId" .= string, "turn" .= required ["id", "status"]
      ["id" .= string, "status" .= object ["enum" .= (["inProgress", "completed", "interrupted", "failed"] :: [Text])]]]

withCatalog :: (FilePath -> Codex.EventCatalog -> IO a) -> IO a
withCatalog run = withSystemTempDirectory "codex-events-test" $ \dir -> do
  BL.writeFile (dir </> "ServerNotification.json") (encode fixture)
  docs <- loadDocuments dir
  run dir (fst (Codex.compileEvents docs))

projection :: IO ()
projection = withCatalog $ \dir catalog -> do
  Codex.compatible catalog @?= Set.fromList [Codex.Started, Codex.Finished]
  let payload = object ["threadId" .= String "thread-1", "turn" .= object
        ["id" .= String "turn-1", "status" .= String "completed", "items" .= [String "TOPSECRET"],
         "error" .= object ["message" .= String "TOPSECRET"]], "prompt" .= String "TOPSECRET"]
      message method p = JsonRpcMessageNotification (makeNotification method (Just p))
  (Codex.eventFields <$> (Codex.project catalog (message "turn/completed" payload) >>= Codex.observation)) @?=
    Just (KM.fromList ["threadId" .= String "thread-1", "turnId" .= String "turn-1", "status" .= String "completed"])
  Codex.project catalog (message "private/tokenDelta" payload) @?= Nothing
  Codex.project catalog (message "turn/completed" (object ["threadId" .= String "thread-1", "turn" .= Null])) @?= Nothing
  let invalid = object ["oneOf" .= [object ["properties" .= object ["method" .= object ["const" .= String "turn/completed"],
            "params" .= object ["type" .= String "string"]]]]]
  BL.writeFile (dir </> "ServerNotification.json") (encode invalid)
  incompatible <- fst . Codex.compileEvents <$> loadDocuments dir
  assertBool "The incompatible source is unavailable" (Set.notMember Codex.Finished (Codex.compatible incompatible))

attention :: IO ()
attention = do
  let flags = Codex.Flags "thread-1" ["approval"] True
      clear = Codex.Flags "thread-1" [] True
      callback n = Codex.Callback "thread-1" (Just "turn-1") "approval" (RequestIdNumber n)
      (a, first) = Events.reduce Events.emptyEpisode flags
      (b, duplicate) = Events.reduce a flags
      (c, related) = Events.reduce b (callback 1)
      (d, later) = Events.reduce c (callback 2)
      (e, _) = Events.reduce d (Codex.Resolved "thread-1" (RequestIdNumber 1))
      (f, _) = Events.reduce e (Codex.Resolved "thread-1" (RequestIdNumber 2))
      (g, _) = Events.reduce f clear
      (_, reentry) = Events.reduce g flags
  map length [first, duplicate, related, later, reentry] @?= [1,0,0,1,1]

lifecycle :: IO ()
lifecycle = withCatalog $ \dir catalog -> do
  requests <- newTQueueIO
  challenges <- newTVarIO (0 :: Int)
  blocking <- newEmptyTMVarIO
  let ctx = MCP.Context MCP.Legacy (MCP.Owner "fixture-owner")
      receiver status _ sid wid keys raw =
        case decodeStrict' raw :: Maybe Object of
          Just body | KM.lookup "type" body == Just (String "verification") -> do
            atomically (modifyTVar' challenges (+1))
            let echo = object ["challenge" .= KM.lookup "challenge" body]
            pure (Right (200, BL.toStrict (encode echo)))
          Just body -> do
            atomically (writeTQueue requests (sid, wid, map Webhook.encodedKey keys, body))
            if status == 503 then atomically (readTMVar blocking) else pure ()
            pure (Right (status, ""))
          _ -> pure (Left Webhook.ConnectionFailed)
      subscribeArgs = ["name" .= Codex.Finished, "arguments" .= object
        ["threadId" .= String "thread-1", "statuses" .= [String "completed"]]]
      destination = ["mode" .= String "webhook", "url" .= String "https://callback.example.com/callback"]
      addArgs = object (subscribeArgs ++ ["delivery" .= object (destination ++ ["secret" .= keyText])])
      removeArgs = object (subscribeArgs ++ ["delivery" .= object destination])
      output method args runtime = MCP.dispatch runtime ctx (JsonRpcRequest (RequestIdNumber 1) method (Just args))
      activate active = do
        signal <- MCP.newChanges
        let sink = Events.capture active
        atomically (Codex.setCatalog sink (Just catalog))
        runtime <- MCP.newRuntime "event-test" "0" "" signal [Events.feature active]
        pure (sink, runtime)
      pop = timeout 4000000 (atomically (readTQueue requests)) >>= maybe (fail "Expected a delivery") pure
      terminal thread turn status = Codex.Turn thread turn status
      publish sink messages = getCurrentTime >>= \now -> atomically (mapM_ (Codex.pushSignal sink now) messages)
  subscribed <- Events.withEvents dir (MCP.owner ctx) (receiver 503) $ \active -> do
    (sink, runtime) <- activate active
    r1 <- output "events/subscribe" addArgs runtime
    r2 <- output "events/subscribe" addArgs runtime
    let subId (Right (Object obj)) = KM.lookup "id" obj
        subId _ = Nothing
    subId r1 @?= subId r2
    assertBool "subscription created" (subId r1 /= Nothing)
    publish sink [terminal "thread-2" "turn-1" "completed", terminal "thread-1" "turn-1" "failed",
      terminal "thread-1" "turn-2" "completed"]
    first@(_, wid, _, body) <- pop
    KM.lookup "eventId" body @?= Just (String wid)
    KM.lookup "data" body @?= Just (object ["threadId" .= String "thread-1", "turnId" .= String "turn-2",
      "status" .= String "completed"])
    output "ping" (object []) runtime >>= (@?= Right (object []))
    respondsWhileBlocked sink catalog
    atomically (putTMVar blocking ())
    replicateM 2 pop >>= (@?= [first, first])
    timeout 300000 (atomically (readTQueue requests)) >>= (@?= Nothing)
    -- Restart starts with an empty queue even if a delivery was in flight.
    atomically (takeTMVar blocking)
    publish sink [terminal "thread-1" "uncommitted-turn" "completed"]
    _ <- pop
    pure (subId r1)
  Events.withEvents dir (MCP.owner ctx) (receiver 200) $ \active -> do
    (sink, runtime) <- activate active
    timeout 250000 (atomically (readTQueue requests)) >>= (@?= Nothing)
    publish sink [terminal "thread-1" "new-turn" "completed"]
    (sid, _, _, _) <- pop
    Just (String sid) @?= subscribed
    publish sink [terminal "thread-1" "new-turn" "completed"]
    timeout 250000 (atomically (readTQueue requests)) >>= (@?= Nothing)
    output "events/unsubscribe" removeArgs runtime >>= (@?= Right (object []))
    output "events/unsubscribe" removeArgs runtime >>= (@?= Right (object []))
    publish sink [terminal "thread-1" "newer-turn" "completed"]
    timeout 250000 (atomically (readTQueue requests)) >>= (@?= Nothing)
  readTVarIO challenges >>= (@?= 1)
  where keyText = String "whsec_AAECAwQFBgcICQoLDA0ODxAREhMUFRYX"

respondsWhileBlocked :: Codex.Capture -> Codex.EventCatalog -> IO ()
respondsWhileBlocked sink catalog = do
  incoming <- newTQueueIO
  outgoing <- newTQueueIO
  let wire = Rpc.RpcWire (atomically (readTQueue incoming)) (atomically . writeTQueue outgoing)
  completed <- timeout 1000000 $ Rpc.withConnection wire (const (pure ())) $ \connection -> do
    atomically $ Rpc.setIngress connection $ \message ->
      forM_ (Codex.project catalog message) $ \signal -> do
        now <- getCurrentTime
        atomically (Codex.pushSignal sink now signal)
    -- Native notifications arrive while a webhook holds its network worker.
    let finished = object ["threadId" .= String "unmatched", "turn" .= object
          ["id" .= String "turn-1", "status" .= String "completed"]]
        recv message = writeTQueue incoming (Rpc.encodeCodex message)
    atomically $ recv (JsonRpcMessageNotification (makeNotification "turn/completed" (Just finished)))
    withAsync (Rpc.initialize connection False) $ \hello -> do
      sent <- atomically (readTQueue outgoing)
      case Rpc.decodeCodex sent of
        Right (JsonRpcMessageRequest req) -> atomically $
          recv (JsonRpcMessageResponse (makeSuccessResponse (requestId req) (object [])))
        _ -> fail "Expected the native request"
      wait hello >>= (@?= Rpc.Responded (object []))
  completed @?= Just ()

webhook :: IO ()
webhook = do
  let key = fromMaybe (error "invalid fixed key") (Webhook.signingKey "whsec_AAECAwQFBgcICQoLDA0ODxAREhMUFRYX")
      url = fromMaybe (error "invalid fixed URL") (Webhook.callbackUrl "https://callback.example.com/v1")
      iphone = SockAddrInet6 443 0 (tupleToHostAddress6 (0,0,0,0,0,0xffff,0x7f00,1)) 0
  Webhook.signature key "evt_test" 1730000000 "{\"data\":42}" @?=
    "v1,C3IwD1cAD9K36y9lG7hcqrzBPHI7wnbboGzdTflvjNA="
  forM_ [(0,0,0,0), (127,0,0,1), (10,0,0,1), (169,254,169,254), (100,100,100,200), (192,168,1,1)] $ \address ->
    Webhook.publicAddress (SockAddrInet 443 (tupleToHostAddress address)) @?= False
  Webhook.publicAddress iphone @?= False
  Webhook.publicAddress (SockAddrInet 443 (tupleToHostAddress (8,8,8,8))) @?= True
  forM_ ["http://example.com/", "https://example.com@localhost/", "https://127.0.0.1/", "https://example.com:444/",
         "https://[::1]/", "https://example.com/#fragment", "https://example.com/\nurl = bad"] $ \bad ->
    fmap Webhook.urlText (Webhook.callbackUrl bad) @?= Nothing
  Webhook.verify (\_ _ _ _ _ -> pure (Right (200, "{\"challenge\":\"wrong\"}"))) url "sub-test" key
    >>= (@?= Left Webhook.ChallengeFailed)
  BS.length (Webhook.signature key "new" 1730000000 "") @?= 47
