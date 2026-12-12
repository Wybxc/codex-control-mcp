module EventsTests (tests, withCatalog, subscribe, eventRuntime, testOwner) where

import qualified CodexEvents as Codex
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (cancel, mapConcurrently, replicateConcurrently_, withAsync, wait)
import Control.Concurrent.STM
import Control.Exception (IOException, finally, try, uninterruptibleMask_)
import Control.Monad (forM_, replicateM)
import Data.Aeson
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Foldable (toList)
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (UTCTime, addUTCTime, getCurrentTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import qualified Rpc
import JsonRpc
import qualified MCP.Callback as Callback
import qualified MCP.Egress as Egress
import qualified MCP.Events as Events
import qualified MCP.Runtime as MCP
import qualified MCP.Webhook as Webhook
import Network.Socket
import SchemaDocument (loadDocuments)
import System.Directory (createDirectory, createFileLink, doesFileExist, listDirectory, removeDirectory, removeFile, renameFile, setModificationTime)
import System.FilePath ((</>))
import System.IO (hClose, openBinaryTempFile)
import System.IO.Error (ioeGetErrorString)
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
  , testCase "queued losses preserve attention edges and connection generations" generationEdges
  , testCase "a slow callback receives the latest pending event after other subscriptions advance" callbackIsolation
  , testCase "replacing the connection clears a busy subscription's pending event" deferredRetirement
  , testCase "reconciled completions deliver occurrence time without waking later subscriptions" historyTiming
  , testCase "observation dedup reclaims expired and oldest timestamps" dedupPressure
  , testCase "partial item and plan catalogs retain only compatible selectors" partialCatalog
  , testCase "Standard Webhooks signature, callback and operator policy" webhook
  , testCase "private HTTPS origins are exact and share curl's authority" originPolicy
  , testCase "one local origin sample rejects before verification and cached renewal" originOnce
  , testCase "private renewals, restoration and revocation honor only the active operator grant" privateLifecycle
  , testCase "cancelling a lookup does not wait for libc or release a busy slot" cancelLookup
  , testCase "restored deliveries, retries and refresh use the active egress policy" egressLifecycle
  , testCase "state failures are redacted and invalid subscription IDs fail before delivery" persistence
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
                             variant "private/tokenDelta" (object ["type" .= String "object"]),
                             variant "thread/status/changed" status,
                             variant "item/completed" item]]
  where
    variant name schema = object ["properties" .= object ["method" .= object ["const" .= (name :: Text)], "params" .= schema]]
    required names properties = object ["type" .= String "object", "required" .= (names :: [Text]), "properties" .= object properties]
    string = object ["type" .= String "string"]
    enum values = object ["enum" .= (values :: [Text])]
    status = required ["threadId", "status"] ["threadId" .= string, "status" .= required ["type"]
      ["type" .= enum ["active","idle"], "activeFlags" .= object
        ["type" .= String "array", "items" .= enum ["waitingOnApproval","waitingOnUserInput"]]]]
    item = required ["threadId", "turnId", "item"] ["threadId" .= string, "turnId" .= string, "item" .=
      object ["oneOf" .= [variantItem "commandExecution" string, variantItem "fileChange" (object ["type" .= String "number"])]]]
    variantItem label ident = required ["type", "id"] ["type" .= enum [label], "id" .= ident,
      "secret" .= object ["type" .= String "string", "pattern" .= String ".*"]]
    validTurn = required ["threadId", "turn"] ["threadId" .= string, "turn" .= required ["id", "status"]
      ["id" .= string, "status" .= object ["enum" .= (["inProgress", "completed", "interrupted", "failed"] :: [Text])]]]

withCatalog :: (FilePath -> Codex.EventCatalog -> IO a) -> IO a
withCatalog run = withSystemTempDirectory "codex-events-test" $ \dir -> do
  BL.writeFile (dir </> "ServerNotification.json") (encode fixture)
  docs <- loadDocuments dir
  run dir (fst (Codex.compileEvents docs))

projection :: IO ()
projection = withCatalog $ \dir catalog -> do
  Codex.compatible catalog @?= Set.fromList [Codex.Started, Codex.Finished, Codex.NeedsAttention, Codex.Progress]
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
        (push, _) <- atomically (Codex.beginCapture (Events.capture active) catalog)
        runtime <- eventRuntime active
        pure (push, runtime)
      pop = timeout 4000000 (atomically (readTQueue requests)) >>= maybe (fail "Expected a delivery") pure
      terminal thread turn status = Codex.Turn thread turn status
      publish sink messages = getCurrentTime >>= \now -> atomically (mapM_ (sink now now) messages)
  subscribed <- Events.withEvents dir (MCP.owner ctx) Callback.StrictPublic (receiver 503) $ \active -> do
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
  -- Version 0.3.0.0 saved the subscription without a capability grant.
  let path = dir </> "events.json"
  persisted <- eitherDecodeStrict' <$> BS.readFile path
  case persisted of
    Right (Object state) | Just (Object entries) <- KM.lookup "subscriptions" state -> do
      let previousVersion value = case value of
            Object fields -> Object (KM.delete "granted" fields)
            _ -> value
      BL.writeFile path (encode (Object (KM.insert "subscriptions" (Object (fmap previousVersion entries)) state)))
    _ -> fail "Expected a subscription file"
  Events.withEvents dir (MCP.owner ctx) Callback.StrictPublic (receiver 200) $ \active -> do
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

respondsWhileBlocked :: Codex.Ingress -> Codex.EventCatalog -> IO ()
respondsWhileBlocked sink catalog = do
  incoming <- newTQueueIO
  outgoing <- newTQueueIO
  let wire = Rpc.RpcWire (atomically (readTQueue incoming)) (atomically . writeTQueue outgoing)
  completed <- timeout 1000000 $ Rpc.withConnection wire (const (pure ())) $ \connection -> do
    atomically $ Rpc.setIngress connection $ \message ->
      forM_ (Codex.project catalog message) $ \signal -> do
        now <- getCurrentTime
        atomically (sink now now signal)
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

eventRuntime :: Events.Events -> IO MCP.Runtime
eventRuntime active = do
  changes <- MCP.newChanges
  MCP.newRuntime "event-test" "0" "" changes [Events.feature active]

testOwner :: MCP.Owner
testOwner = MCP.Owner "fixture-owner"

subscribe :: MCP.Runtime -> Codex.EventType -> Object -> Text -> IO ()
subscribe runtime event arguments url = do
  reply <- MCP.dispatch runtime (MCP.Context MCP.Legacy testOwner) (subscriptionRequest event arguments url)
  assertBool "subscription accepted" (either (const False) (const True) reply)

subscriptionRequest :: Codex.EventType -> Object -> Text -> JsonRpcRequest
subscriptionRequest event arguments url = JsonRpcRequest (RequestIdNumber 1) "events/subscribe" $
  Just (object ["name" .= event, "arguments" .= arguments, "delivery" .= object
    ["mode" .= String "webhook", "url" .= url, "secret" .= String "whsec_AAECAwQFBgcICQoLDA0ODxAREhMUFRYX"]])

fakePost :: (Text -> Object -> IO ()) -> Webhook.Post
fakePost receive target _ _ _ bytes = case decodeStrict' bytes :: Maybe Object of
  Just body | Just challenge <- KM.lookup "challenge" body ->
    pure (Right (200, BL.toStrict (encode (object ["challenge" .= challenge]))))
  Just body -> receive (Callback.requestUrl target) body >> pure (Right (200, ""))
  _ -> pure (Left Webhook.ConnectionFailed)

sendSignals :: Codex.Ingress -> [Codex.Signal] -> IO ()
sendSignals push signals = do
  now <- getCurrentTime
  atomically (mapM_ (push now now) signals)

takeTest :: TQueue a -> IO a
takeTest q = timeout 2000000 (atomically (readTQueue q)) >>= maybe (fail "Expected webhook delivery") pure

generationEdges :: IO ()
generationEdges = withCatalog $ \dir catalog -> do
  notices <- newTQueueIO
  let post = fakePost (\_ body -> atomically (writeTQueue notices body))
      approval = Codex.Callback "thread-1" Nothing "approval" (RequestIdNumber 42)
      flags = Codex.Flags "thread-1" ["approval"] True
      clear = Codex.Flags "thread-1" [] True
      fill = [Codex.Item Codex.Progress "unrelated" "turn-1" ("item-" <> T.pack (show n))
              "commandExecution" | n <- [1 .. 260 :: Int]]
  Events.withEvents dir testOwner Callback.StrictPublic post $ \active -> do
    (first, finish) <- atomically (Codex.beginCapture (Events.capture active) catalog)
    sendSignals first [approval, flags]
    runtime <- eventRuntime active
    subscribe runtime Codex.NeedsAttention KM.empty "https://callback.example.com/attention"
    sendSignals first ([Codex.Resolved "thread-1" (RequestIdNumber 42), clear] ++ fill ++ [flags])
    old <- takeTest notices
    diagnostics <- Events.diagnostics active
    assertBool "FIFO overflow was recorded" (not ("Event queue overflows since start: 0" `T.isInfixOf` diagnostics))
    sendSignals first [approval]
    atomically finish
    (next, _) <- atomically (Codex.beginCapture (Events.capture active) catalog)
    sendSignals first [Codex.Callback "stale" Nothing "approval" (RequestIdNumber 43)]
    sendSignals next [approval]
    fresh <- takeTest notices
    KM.lookup "data" fresh @?= Just (object ["threadId" .= String "thread-1",
      "kind" .= String "approval", "source" .= String "server_request"])
    assertBool "new episode has its own identity" (KM.lookup "eventId" old /= KM.lookup "eventId" fresh)
    timeout 150000 (atomically (readTQueue notices)) >>= (@?= Nothing)

callbackIsolation :: IO ()
callbackIsolation = withSlowCallback $ \active _ push _ slow fast unblock -> do
  let done turn = Codex.Turn "thread-1" turn "completed"
  sendSignals push [done "middle"]
  takeTest fast >>= assertTurn "middle"
  sendSignals push [done "latest"]
  takeTest fast >>= assertTurn "latest"
  timeout 100000 (atomically (readTQueue slow)) >>= (@?= Nothing)
  atomically (putTMVar unblock ())
  takeTest slow >>= assertTurn "latest"
  timeout 100000 (atomically (readTQueue slow)) >>= (@?= Nothing)
  info <- Events.diagnostics active
  assertBool "replacement counted" ("Busy subscription pending replacements: 1" `T.isInfixOf` info)

deferredRetirement :: IO ()
deferredRetirement = withSlowCallback $ \active catalog push finish slow fast unblock -> do
  let done turn = Codex.Turn "thread-1" turn "completed"
  sendSignals push [done "retired"]
  takeTest fast >>= assertTurn "retired"
  replacement <- atomically $ do
    finish
    fst <$> Codex.beginCapture (Events.capture active) catalog
  sendSignals replacement [done "new-connection"]
  takeTest fast >>= assertTurn "new-connection"
  atomically (putTMVar unblock ())
  takeTest slow >>= assertTurn "new-connection"
  timeout 100000 (atomically (readTQueue slow)) >>= (@?= Nothing)

withSlowCallback :: (Events.Events -> Codex.EventCatalog -> Codex.Ingress -> STM ()
                      -> TQueue Object -> TQueue Object -> TMVar () -> IO ()) -> IO ()
withSlowCallback run = withCatalog $ \dir catalog -> do
  slow <- newTQueueIO
  fast <- newTQueueIO
  unblock <- newEmptyTMVarIO
  let post = fakePost $ \url body -> if "slow" `T.isSuffixOf` url
        then atomically (writeTQueue slow body) >> atomically (readTMVar unblock)
        else atomically (writeTQueue fast body)
  Events.withEvents dir testOwner Callback.StrictPublic post $ \active -> do
    (push, finish) <- atomically (Codex.beginCapture (Events.capture active) catalog)
    runtime <- eventRuntime active
    let onlyThread = KM.singleton "threadId" (String "thread-1")
    subscribe runtime Codex.Finished onlyThread "https://callback.example.com/slow"
    subscribe runtime Codex.Finished onlyThread "https://callback.example.com/fast"
    sendSignals push [Codex.Turn "thread-1" "first" "completed"]
    takeTest slow >>= assertTurn "first"
    takeTest fast >>= assertTurn "first"
    respondsWhileBlocked push catalog
    run active catalog push finish slow fast unblock

assertTurn :: Text -> Object -> IO ()
assertTurn turn body = KM.lookup "data" body @?= Just (object
  ["threadId" .= String "thread-1", "turnId" .= String turn, "status" .= String "completed"])

historyTiming :: IO ()
historyTiming = withCatalog $ \dir catalog -> do
  received <- newTQueueIO
  now <- getCurrentTime
  let since = addUTCTime (-30) now
      post = fakePost (\_ body -> atomically (writeTQueue received body))
      history turn time = object (["id" .= (turn :: Text), "status" .= String "completed"]
        ++ ["completedAt" .= (seconds :: Integer) | Just seconds <- [time]])
      timestamp = floor . utcTimeToPOSIXSeconds
  Events.withEvents dir testOwner Callback.StrictPublic post $ \active -> do
    (push, _) <- atomically (Codex.beginCapture (Events.capture active) catalog)
    runtime <- eventRuntime active
    subscribe runtime Codex.Finished KM.empty "https://callback.example.com/history"
    threadDelay 1100000
    observedAt <- getCurrentTime
    let fromHistory = Codex.historyTurn since observedAt "thread-1"
    fromHistory (history "unknown" Nothing) @?= Nothing
    fromHistory (history "old" (Just (timestamp (addUTCTime (-60) now)))) @?= Nothing
    fromHistory (history "future" (Just (timestamp (addUTCTime 60 observedAt)))) @?= Nothing
    preSubscription <- maybe (fail "expected a recent older completion") pure
      (fromHistory (history "before-subscribe" (Just (timestamp now))))
    later <- maybe (fail "expected a fresh completion") pure
      (fromHistory (history "after-subscribe" (Just (timestamp observedAt))))
    atomically (mapM_ (uncurry (push observedAt)) [preSubscription, later])
    body <- takeTest received
    assertTurn "after-subscribe" body
    KM.lookup "timestamp" body @?= Just (toJSON (fst later))
    timeout 100000 (atomically (readTQueue received)) >>= (@?= Nothing)

dedupPressure :: IO ()
dedupPressure = do
  now <- getCurrentTime
  let stamp seconds = (addUTCTime seconds now, ())
      entries :: Map.Map Text (UTCTime, ())
      entries = Map.fromList [("a-new", stamp (-1)), ("b-new", stamp (-2)), ("z-expired", stamp (-3601))]
      afterExpiry = Events.rememberSeen 3 now "received" () entries
      afterOldest = Events.rememberSeen 3 now "next" () afterExpiry
  Map.keys afterExpiry @?= ["a-new", "b-new", "received"]
  Map.keys afterOldest @?= ["a-new", "next", "received"]

partialCatalog :: IO ()
partialCatalog = withCatalog $ \dir catalog -> do
  scope <- maybe (fail "missing progress scope") pure (Map.lookup Codex.Progress (Codex.capabilities catalog))
  let select kind item = KM.fromList ["kinds" .= [String kind], "itemTypes" .= [String item]]
      explicit = Codex.grant Codex.Progress scope
      native itemType itemId = JsonRpcMessageNotification (makeNotification "item/completed" (Just (object
        ["threadId" .= String "thread", "turnId" .= String "turn", "item" .= object
          ["type" .= String itemType, "id" .= itemId, "secret" .= String "private"],
          "unknown" .= String "private"])))
  assertBool "compatible item selector" (isJust (explicit (select "item_completed" "commandExecution")))
  explicit (select "item_completed" "fileChange") @?= Nothing
  explicit (KM.singleton "kinds" (toJSON [String "plan_updated"])) @?= Nothing
  Codex.project catalog (native "fileChange" (String "fake-string-id")) @?= Nothing
  fmap Codex.eventFields (Codex.project catalog (native "commandExecution" (String "item") ) >>= Codex.observation) @?=
    Just (KM.fromList ["threadId" .= String "thread", "turnId" .= String "turn", "itemId" .= String "item",
      "kind" .= String "item_completed", "itemType" .= String "commandExecution"])

  let string = object ["type" .= String "string"]
      plan = object ["type" .= String "object", "properties" .= object
        ["threadId" .= string, "turnId" .= string, "plan" .= object
           ["type" .= String "array", "items" .= object ["type" .= String "object", "properties" .=
              object ["status" .= object ["enum" .= [String "pending", String "inProgress", String "completed"]]]]]]]
      planOnly = object ["oneOf" .= [object ["properties" .= object
        ["method" .= object ["const" .= String "turn/plan/updated"], "params" .= plan]]]]
  BL.writeFile (dir </> "ServerNotification.json") (encode planOnly)
  planCatalog <- fst . Codex.compileEvents <$> loadDocuments dir
  planScope <- maybe (fail "missing plan scope") pure (Map.lookup Codex.Progress (Codex.capabilities planCatalog))
  assertBool "plan survives without item metadata" (isJust (Codex.grant Codex.Progress planScope KM.empty))
  assertBool "existing item scope does not silently become plan" (not (Codex.supports planScope scope))

webhook :: IO ()
webhook = do
  let key = fromMaybe (error "invalid fixed key") (Webhook.signingKey "whsec_AAECAwQFBgcICQoLDA0ODxAREhMUFRYX")
      url = fromMaybe (error "invalid fixed URL") (Callback.callbackUrl "https://callback.example.com/v1" >>= Callback.authorize Callback.StrictPublic)
      v4 = SockAddrInet 443 . tupleToHostAddress
      v6 address = SockAddrInet6 443 0 (tupleToHostAddress6 address) 0
      public = v4 (1,1,1,1)
      public6 = v6 (0x2606,0x4700,0,0,0,0,0,0x1111)
      dnsRejection = either Just (const Nothing) . Callback.validateAddresses
  Webhook.signature key "evt_test" 1730000000 "{\"data\":42}" @?=
    "v1,C3IwD1cAD9K36y9lG7hcqrzBPHI7wnbboGzdTflvjNA="
  dnsRejection [] @?= Just Callback.DnsEmpty
  dnsRejection [public, SockAddrInet 80 (tupleToHostAddress (1,1,1,1))] @?= Just Callback.DnsUnsupportedAddress
  forM_ [(0,0,0,0), (127,0,0,1), (10,0,0,1), (169,254,169,254), (100,100,100,200), (192,168,1,1), (198,18,0,1)] $ \address ->
    dnsRejection [public, v4 address] @?= Just Callback.DnsNonPublicIPv4
  forM_ [(0,0,0,0,0,0,0,1), (0,0,0,0,0,0xffff,0x7f00,1), (0x2001,0xdb8,0,0,0,0,0,1)] $ \address ->
    dnsRejection [public, v6 address] @?= Just Callback.DnsNonPublicIPv6
  let global6 = tupleToHostAddress6 (0x2606,0x4700,0,0,0,0,0,0x1111)
  dnsRejection [public6, SockAddrInet6 443 0 global6 1] @?= Just Callback.DnsNonPublicIPv6
  dnsRejection [public6, SockAddrInet6 443 1 global6 0] @?= Just Callback.DnsNonPublicIPv6
  Right approved <- pure (Callback.validateAddresses [public, public6, public])
  map Callback.numericAddress (toList approved) @?= ["1.1.1.1", "[2606:4700::1111]"]
  let local host = do
        host @?= "callback.example.com"
        pure [public, public6, public]
  Egress.connectionOptions local url >>= (@?= Right
    [("proxy",""), ("noproxy","*"), ("resolve","callback.example.com:443:1.1.1.1,[2606:4700::1111]")])
  forM_ ["http://example.com/", "https://example.com@localhost/", "https://127.0.0.1/", "https://example.com:444/",
         "https://[::1]/", "https://0x7f.0x1/", "https://example.com/#fragment", "https://example.com/\nurl = bad"] $ \bad ->
    fmap Callback.urlText (Callback.callbackUrl bad) @?= Nothing
  Webhook.verify (\_ _ _ _ _ -> pure (Right (200, "{\"challenge\":\"wrong\"}"))) url "sub-test" key
    >>= (@?= Left Webhook.ChallengeFailed)
  BS.length (Webhook.signature key "new" 1730000000 "") @?= 47

originPolicy :: IO ()
originPolicy = do
  Just Callback.StrictPublic <- pure (Callback.callbackPolicy [])
  let origin = "https://hooks.example.com"
      other = "https://other.test"
      malformed =
        [ "", "http://hooks.example.com", "https://127.0.0.1", "https://[::1]", "https://0x7f.1"
        , "https://*.example.com", "https://@hooks.example.com", "https://user@hooks.example.com"
        , "https://hooks.example.com@other.test", "https://hooks.example.com.", "https://hooks..example.com"
        , "https://hooks%2eexample.com", "https://hooks.example.com%2f.other.test", "https://hooks.example.com\\@other.test"
        , "https://hóoks.example.com", "https:////hooks.example.com", origin <> ":", origin <> ":0443"
        , origin <> ":8443", origin <> "#", origin <> "/#fragment", origin <> "\n", origin <> "/%zz" ]
  forM_ malformed $ \raw -> fmap Callback.urlText (Callback.callbackUrl raw) @?= Nothing
  forM_ (malformed ++ map (origin <>) ["/path", "?", "/?x", "//"]) $ \raw ->
    isJust (Callback.callbackPolicy [other, raw]) @?= False
  Just policy <- pure (Callback.callbackPolicy ["HTTPS://Hooks.EXAMPLE.com:443/", other])
  let allow raw = Callback.callbackUrl raw >>= Callback.authorize policy
  forM_ ["https://example.com", "https://sub.hooks.example.com", "https://other-hooks.example.com",
         origin <> ".other.test", "https://public.example.org/?next=" <> origin] $ \raw ->
    isJust (allow raw) @?= False
  forM_ [(origin, origin), ("HTTPS://HOOKS.example.com:443//p%2Fq?a=b", origin <> "//p%2Fq?a=b"),
         (other <> "/other", other <> "/other")] $ \(raw, actual) -> do
    Just target <- pure (allow raw)
    Callback.requestUrl target @?= actual
    Egress.connectionOptions (\_ -> fail "Private callback entered the public resolver") target >>= (@?= Right [])

originOnce :: IO ()
originOnce = withCatalog $ \dir catalog -> do
  calls <- newTVarIO (0 :: Int)
  let marker = dir </> "callback-origin.once"
      store = dir </> "events.json"
      arm = do
        (tmp, handle) <- openBinaryTempFile dir "arm"
        hClose handle
        renameFile tmp marker
      args = KM.singleton "threadId" (String "thread")
      url = "HTTPS://One.TEST:443/private-path?value=query-canary"
      post target sid wid keys raw = do
        atomically (modifyTVar' calls (+1))
        fakePost (\_ _ -> fail "Unexpected event") target sid wid keys raw
  Events.withEvents dir testOwner Callback.StrictPublic post $ \active -> do
    runtime <- eventRuntime active
    let request who raw = MCP.dispatch runtime (MCP.Context MCP.Legacy who)
          (subscriptionRequest Codex.Finished args raw)
        code who raw = either (Just . errorCode) (const Nothing) <$> request who raw
    arm
    code testOwner url >>= (@?= Just (-32602)) -- no catalog yet
    _ <- atomically (Codex.beginCapture (Events.capture active) catalog)
    code (MCP.Owner "other") url >>= (@?= Just (-32600))
    code testOwner "https://user@one.test/" >>= (@?= Just (-32602))
    BS.readFile marker >>= (@?= "")
    code testOwner url >>= (@?= Just (-32015))
    readTVarIO calls >>= (@?= 0)
    doesFileExist store >>= (@?= False)
    BS.readFile marker >>= (@?= "\"https://one.test:443\"")
    report <- Events.diagnostics active
    assertBool "no callback data in diagnostics" $
      not (any (flip T.isInfixOf report) ["one.test", "One.TEST", "private-path", "query-canary", "whsec_"])
    subscribe runtime Codex.Finished args url
    arm
    subscribe runtime Codex.Finished KM.empty url -- unfiltered, cached
    BS.readFile marker >>= (@?= "")
    saved <- BS.readFile store
    code testOwner url >>= (@?= Just (-32015))
    BS.readFile store >>= (@?= saved)
    readTVarIO calls >>= (@?= 1)
    arm
    setModificationTime marker . addUTCTime (-91) =<< getCurrentTime
    subscribe runtime Codex.Finished args "https://two.test/"
    BS.readFile marker >>= (@?= "")
    removeFile marker
    createFileLink store marker
    code testOwner "https://three.test/" >>= (@?= Just (-32603))
    readTVarIO calls >>= (@?= 2)
    arm
    results <- mapConcurrently (code testOwner) ["https://x.test/", "https://y.test/"]
    length (filter (== Just (-32015)) results) @?= 1
    readTVarIO calls >>= (@?= 3)

privateLifecycle :: IO ()
privateLifecycle = withCatalog $ \dir catalog -> do
  calls <- newTQueueIO
  let origin = "https://one.test"
      other = "https://two.test"
      first = origin <> "/private"
      second = other <> "/kept"
      path = dir </> "events.json"
      ctx = MCP.Context MCP.Legacy testOwner
      post target sid ident keys body = do
        atomically (writeTQueue calls (Callback.requestUrl target))
        fakePost (\_ _ -> pure ()) target sid ident keys body
      run policy use = Events.withEvents dir testOwner policy post $ \active -> do
        (emit, _) <- atomically (Codex.beginCapture (Events.capture active) catalog)
        runtime <- eventRuntime active
        use active runtime emit
      add runtime = subscribe runtime Codex.Finished KM.empty
      deny runtime url = do
        let request = subscriptionRequest Codex.Finished KM.empty url
            spoof (Object args) = Object (KM.insert "privateWebhookOrigin" (String url) args)
            spoof value = value
        reply <- MCP.dispatch runtime ctx request {requestParams = spoof <$> requestParams request}
        either (Just . errorCode) (const Nothing) reply @?= Just (-32015)
        either errorData (const Nothing) reply @?= Just (object ["reason" .= String "invalid_url"])
      drain expected = atomically (flushTQueue calls) >>= (@?= expected)
      onlyKept emit = do
        sendSignals emit [Codex.Turn "thread" "turn" "completed"]
        takeTest calls >>= (@?= second)
        timeout 250000 (atomically (readTQueue calls)) >>= (@?= Nothing)
  Just both <- pure (Callback.callbackPolicy [origin, other])
  Just reduced <- pure (Callback.callbackPolicy [other])
  run both $ \_ runtime _ -> do
    deny runtime "https://public.example.org/hook"
    deny runtime "https://one.test.other.test/hook"
    add runtime first
    add runtime first -- authorized cache hit
    add runtime second
    drain [first, second]
  saved <- BS.readFile path
  result <- try (run Callback.StrictPublic (\_ _ _ -> pure ()))
  case result of
    Left (_ :: IOException) -> pure ()
    Right () -> fail "Dropping the last private flag resumed a private store"
  BS.readFile path >>= (@?= saved)
  run reduced $ \active runtime emit -> do
    deny runtime first -- renewal cannot rely on the old verification
    drain []
    report <- Events.diagnostics active
    assertBool "revocation is visible without private data" $
      "Subscriptions removed by callback policy at startup: 1" `T.isInfixOf` report &&
      "origin not authorized" `T.isInfixOf` report && not ("one.test" `T.isInfixOf` report)
    onlyKept emit
    add runtime second -- renewal after restart requires a new challenge
    drain [second]
    stored <- BS.readFile path
    assertBool "revoked target removed before unsubscribe" (not (BS.isInfixOf "one.test" stored))
    let cleanup = (subscriptionRequest Codex.Finished KM.empty first) {requestMethod = "events/unsubscribe"}
    MCP.dispatch runtime ctx cleanup
      >>= (@?= Right (object []))
  run both $ \_ _ emit -> onlyKept emit -- restoring a grant cannot resurrect deleted state

cancelLookup :: IO ()
cancelLookup = do
  calls <- newTVarIO (0 :: Int)
  release <- newEmptyTMVarIO
  resolve <- Callback.boundedResolver $ \_ -> do
    atomically (modifyTVar' calls (+1))
    uninterruptibleMask_ (atomically (readTMVar release))
    pure []
  let lookupOne = resolve "blocked.test"
  withAsync (replicateConcurrently_ 8 lookupOne) $ \clients ->
    (do
      timeout 2000000 (atomically (readTVar calls >>= check . (== 8))) >>= (@?= Just ())
      timeout 500000 (cancel clients) >>= (@?= Just ())
      timeout 100000 lookupOne >>= (@?= Nothing)
      readTVarIO calls >>= (@?= 8)
    ) `finally` atomically (putTMVar release ())
  timeout 1000000 lookupOne >>= (@?= Just [])

egressLifecycle :: IO ()
egressLifecycle = withCatalog $ \dir catalog -> do
  lookups <- newTQueueIO
  answers <- newTQueueIO
  calls <- newTVarIO (0 :: Int)
  let prime target sid wid keys raw = do
        atomically (modifyTVar' calls (+ 1))
        fakePost (\_ _ -> pure ()) target sid wid keys raw
      owner = MCP.Context MCP.Legacy testOwner
      other = MCP.Context MCP.Legacy (MCP.Owner "untrusted-owner")
      url = "https://callback.test/path?redacted-fixture"
      local = SockAddrInet 443 (tupleToHostAddress (127,0,0,1))
      resolver host = do
        atomically (writeTQueue lookups host)
        answer <- atomically (readTQueue answers)
        maybe (fail "fixture DNS error") pure answer
      add runtime context raw = MCP.dispatch runtime context (subscriptionRequest Codex.Finished KM.empty raw)
      code reply = either (Just . errorCode) (const Nothing) reply
      lookupWithin = timeout 3000000 (atomically (readTQueue lookups))
  Events.withEvents dir testOwner Callback.StrictPublic prime $ \events -> do
    _ <- atomically (Codex.beginCapture (Events.capture events) catalog)
    runtime <- eventRuntime events
    code <$> add runtime other url >>= (@?= Just (-32600))
    code <$> add runtime owner "https://127.0.0.1/" >>= (@?= Just (-32602))
    readTVarIO calls >>= (@?= 0)
    assertBool "fixture subscription created" . isRightResult =<< add runtime owner url
  -- A previous public grant cannot silently switch to ordinary DNS, even
  -- when the operator names the same origin in a private configuration.
  Just private <- pure (Callback.callbackPolicy ["https://callback.test"])
  saved <- BS.readFile (dir </> "events.json")
  switched <- try (Events.withEvents dir testOwner private prime (const (pure ())))
  case switched of
    Left (_ :: IOException) -> pure ()
    Right () -> fail "Private mode accepted a populated strict store"
  BS.readFile (dir </> "events.json") >>= (@?= saved)
  atomically $ mapM_ (writeTQueue answers) [Nothing, Just [local], Just []]
  Events.withEvents dir testOwner Callback.StrictPublic (Egress.curlPostWith Nothing resolver) $ \events -> do
    (sink, _) <- atomically (Codex.beginCapture (Events.capture events) catalog)
    runtime <- eventRuntime events
    now <- getCurrentTime
    atomically (sink now now (Codex.Turn "thread-1" "turn-after-restart" "completed"))
    replicateM 2 lookupWithin >>= (@?= replicate 2 (Just "callback.test"))
    timeout 400000 (atomically (readTQueue lookups)) >>= (@?= Nothing)
    reply <- add runtime owner url
    code reply @?= Just (-32015)
    either errorData (const Nothing) reply @?= Just (object ["reason" .= String "invalid_url"])
    lookupWithin >>= (@?= Just "callback.test")
    report <- Events.diagnostics events
    forM_ ["Event delivery attempts failed (DNS lookup failed)", "Event delivery attempts failed (DNS included non-public IPv4)",
          "Callback verification failures (DNS returned no addresses)"] $ \label ->
      assertBool "Expected a categorized failure" (label `T.isInfixOf` report)
    assertBool "Diagnostic excludes callback details" (not ("callback.test" `T.isInfixOf` report))
  where
    isRightResult (Right _) = True
    isRightResult _ = False

persistence :: IO ()
persistence = withCatalog $ \dir catalog -> do
  let path = dir </> "events.json"
      url = "https://callback.test/fixture-private"
      post = fakePost (\_ _ -> fail "Unexpected delivery")
  Events.withEvents dir testOwner Callback.StrictPublic post $ \events -> do
    _ <- atomically (Codex.beginCapture (Events.capture events) catalog)
    runtime <- eventRuntime events
    createDirectory path -- fail the atomic rename after a valid challenge
    result <- MCP.dispatch runtime (MCP.Context MCP.Legacy testOwner) (subscriptionRequest Codex.Finished KM.empty url)
    result @?= Left (MCP.rpcError (-32603) "Internal error")
    report <- Events.diagnostics events
    assertBool "redacted persistence diagnostic" ("Event persistence failures: 1" `T.isInfixOf` report &&
      not (any (`T.isInfixOf` report) ["callback.test", "fixture-private", "whsec_", T.pack dir]))
    assertBool "temporary state is cleaned up" . all (not . T.isPrefixOf ".events.tmp" . T.pack) =<< listDirectory dir
    removeDirectory path
    subscribe runtime Codex.Finished KM.empty url
  -- Changing an ID in a version-1 file must not inject an HTTP header or
  -- an option into curl's config. A failed load leaves the file untouched.
  Right (Object state) <- eitherDecodeStrict' <$> BS.readFile path
  Just (Object entries) <- pure (KM.lookup "subscriptions" state)
  [entry] <- pure (KM.elems entries)
  let corrupt = BL.toStrict (encode (Object (KM.insert "subscriptions" (object ["bad\nfixture-private" .= entry]) state)))
  BS.writeFile path corrupt
  loaded <- try (Events.withEvents dir testOwner Callback.StrictPublic post (const (pure ())))
  case loaded of
    Left (err :: IOException) -> ioeGetErrorString err @?= "Events persistence: inconsistent subscription identity"
    Right () -> fail "Expected the invalid state to fail closed"
  BS.readFile path >>= (@?= corrupt)
