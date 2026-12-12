{-# LANGUAGE DeriveAnyClass #-}
module MCP.Events
  ( Events, withEvents, capture, feature, diagnostics, enqueueLatest
  , reduce, Episode, emptyEpisode, rememberSeen
  ) where

import CodexEvents
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (link, replicateConcurrently_, withAsync)
import Control.Concurrent.MVar
import Control.Concurrent.STM
import Control.Exception (IOException, bracket, catch, throwIO)
import Control.Monad (forM_, forever, guard, unless, void, when)
import Data.Aeson hiding (decode)
import Data.Aeson.Types (Parser, parseMaybe)
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as BL
import Data.List (sortOn)
import Control.Applicative ((<|>))
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Map.Strict as Map

import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock
import GHC.Generics (Generic)
import JsonRpc
import MCP.Callback (CallbackPolicy (..), CallbackUrl, authorize, callbackUrl, strictHost, urlText)
import MCP.EventStore
import MCP.Runtime hiding (release)
import MCP.Webhook
import System.IO (hPutStrLn, stderr)

data Identity = Identity
  { principal :: !Text, destination :: !Text, eventType :: !EventType, arguments :: !Object }
  deriving (Eq, Generic, FromJSON, ToJSON)

data Subscription = Subscription
  { identity :: !Identity, starts :: !UTCTime, expires :: !UTCTime, secret :: !Text
  , previous :: !(Maybe (Text, UTCTime)), granted :: !(Maybe Support)
  } deriving (Eq, Generic, FromJSON, ToJSON)

data State = State
  { format :: !Int, subscriptions :: !(Map.Map Text Subscription) }
  deriving (Eq, Generic, FromJSON, ToJSON)

data Queued = Queued !Integer !UTCTime !UTCTime !Observation

data Counters = Counters
  { retired :: !Int, expired :: !Int, limited :: !Int
  , busyReplaced :: !Int, failed :: !Int, reconcileDrops :: !Int
  }

data DeliveryStage = Verification | Delivery deriving (Eq, Ord)

data Diagnostic = UrlRejected | Revoked | WebhookFailure !DeliveryStage !DeliveryError | PersistenceFailure
  deriving (Eq, Ord)

data Events = Events
  { file :: !FilePath, state :: !(MVar State), live :: !(TVar State)
  , gates :: !(MVar (Map.Map Text (Int, MVar ())))
  , current :: !(TVar (Maybe (Integer, Map.Map EventType Support))), generation :: !(TVar Integer)
  , upstream :: !(TVar (Set.Set EventType))
  , queue :: !(TBQueue Queued), losses :: !(TVar Int)
  , fanout :: !(TVar [(Queued, Text)]), busy :: !(TVar (Set.Set Text))
  , deferred :: !(TVar (Map.Map Text Queued)), rate :: !(TVar (Map.Map Text UTCTime))
  , counters :: !(TVar Counters), observed :: !(TVar (Set.Set EventType)), currentOwner :: !Owner
  , checks :: !(TVar (Map.Map (Text, Text, Text) UTCTime))
  , failures :: !(TVar (Map.Map Diagnostic Int)), policy :: !CallbackPolicy, transport :: !Post
  }

withEvents :: FilePath -> Owner -> CallbackPolicy -> Post -> (Events -> IO a) -> IO a
withEvents directory ownerId selected post use = withStore directory (State 1 Map.empty) $ \path restored -> do
  -- A missing private flag must never resume private state as public. Keep
  -- version 1 for strict stores. Only an empty v1 store can become private.
  let version = case selected of
        StrictPublic -> 1
        PrivateAuthorized _ -> 2
  unless (format restored `elem` [1, 2] && Map.size (subscriptions restored) <= 64) $
    fail "Events persistence: unsupported state format or limits"
  unless (format restored == version || (format restored == 1 && Map.null (subscriptions restored))) $
    fail "Events state uses another callback policy. Restore its flags or use a fresh private state directory."
  now <- getCurrentTime
  let eligible = subscriptions (prune now ownerId restored)
  unless (all (\(sid, sub) -> sid == identityKey (identity sub)) (Map.toList eligible)) $
    fail "Events persistence: inconsistent subscription identity"
  -- Revocation drops the subscription and its keys before starting workers.
  -- Re-authorizing the origin later requires a new subscription.
  let allowed sub = isJust (callbackUrl (destination (identity sub)) >>= authorize selected)
      retained = case selected of
        StrictPublic -> eligible
        PrivateAuthorized _ -> Map.filter allowed eligible
      initial = State version retained
      removed = Map.size eligible - Map.size retained
  when (initial /= restored) (stateIO (writeStore path initial >>= either throwIO pure))
  events <- Events path <$> newMVar initial <*> newTVarIO initial <*> newMVar Map.empty
    <*> newTVarIO Nothing <*> newTVarIO 0 <*> newTVarIO Set.empty <*> newTBQueueIO 256 <*> newTVarIO 0
    <*> newTVarIO [] <*> newTVarIO Set.empty <*> newTVarIO Map.empty <*> newTVarIO Map.empty
    <*> newTVarIO (Counters 0 0 0 0 0 0) <*> newTVarIO Set.empty <*> pure ownerId <*> newTVarIO Map.empty
    <*> newTVarIO (Map.fromList [(Revoked, removed) | removed > 0]) <*> pure selected <*> pure post
  withAsync (expireSubscriptions events) $ \expiry ->
    withAsync (replicateConcurrently_ 4 (deliveryWorker events)) $ \workers -> do
      link expiry
      link workers
      use events

enqueueLatest :: TBQueue a -> TVar Int -> a -> STM ()
enqueueLatest fifo overflows entry = do
  full <- isFullTBQueue fifo
  when full (void (readTBQueue fifo) >> modifyTVar' overflows (+ 1))
  writeTBQueue fifo entry

capture :: Events -> Capture
capture events = Capture begin (count events (\c -> c {reconcileDrops = reconcileDrops c + 1}))
  where
    begin native = do
      ident <- stateTVar (generation events) (\n -> (n + 1, n + 1))
      let available = capabilities native
      discardQueued
      writeTVar (current events) (Just (ident, available))
      writeTVar (upstream events) (declared native)
      episode <- newTVar emptyEpisode
      seen <- newTVar Map.empty
      let publish observedAt occurred signal = do
            active <- isCurrent events ident
            when active $ do
              (next, values) <- reduce <$> readTVar episode <*> pure signal
              writeTVar episode $! next
              forM_ values $ \value -> do
                let (name, key) = eventKey value
                    fields = eventFields value
                    changeable = KM.lookup "kind" fields == Just (String "plan_updated")
                when (maybe False (`allows` value) (Map.lookup name available)) $ do
                  modifyTVar' (observed events) (Set.insert name)
                  memory <- readTVar seen
                  let duplicate = case Map.lookup (name, key) memory of
                        Just (recorded, previousFields) ->
                          diffUTCTime observedAt recorded < seenLifetime && (not changeable || previousFields == fields)
                        Nothing -> False
                  unless duplicate $ do
                    -- Native observation dedup runs before fan-out and tracks no deliveries.
                    when (name /= NeedsAttention) $
                      writeTVar seen $! rememberSeen 2048 observedAt (name, key) fields memory
                    enqueueLatest (queue events) (losses events) (Queued ident observedAt occurred value)
          finish = do
            active <- isCurrent events ident
            when active (writeTVar (current events) Nothing >> discardQueued)
      pure (publish, finish)
    discardQueued = do
      old <- flushTBQueue (queue events)
      rest <- stateTVar (fanout events) (, [])
      waiting <- stateTVar (deferred events) (, Map.empty)
      count events (\c -> c {retired = retired c + length old + length rest + Map.size waiting})

seenLifetime :: NominalDiffTime
seenLifetime = 3600

rememberSeen :: Ord k => Int -> UTCTime -> k -> a -> Map.Map k (UTCTime, a) -> Map.Map k (UTCTime, a)
rememberSeen capacity now key value entries = Map.insert key (now, value) retained
  where
    retained
      | Map.member key entries || Map.size entries < capacity = entries
      | otherwise =
          let fresh = Map.filter ((< seenLifetime) . diffUTCTime now . fst) entries
          in if Map.size fresh < capacity then fresh else
            maybe fresh (\(_, oldestKey) -> Map.delete oldestKey fresh)
              (Map.foldlWithKey' oldest Nothing fresh)
    oldest prior@(Just (earlier, _)) _ (time, _) | earlier <= time = prior
    oldest _ entryKey (time, _) = Just (time, entryKey)

isCurrent :: Events -> Integer -> STM Bool
isCurrent events ident = maybe False ((== ident) . fst) <$> readTVar (current events)

catalog :: Events -> STM (Map.Map EventType Support)
catalog events = maybe Map.empty snd <$> readTVar (current events)

count :: Events -> (Counters -> Counters) -> STM ()
count events = modifyTVar' (counters events)

note :: Events -> Diagnostic -> STM ()
note events problem = modifyTVar' (failures events) (Map.insertWith (+) problem 1)

diagnostics :: Events -> IO Text
diagnostics events = atomically $ do
  available <- catalog events
  seenEvents <- readTVar (observed events)
  definitions <- readTVar (upstream events)
  drops <- readTVar (losses events)
  stats <- readTVar (counters events)
  issues <- readTVar (failures events)
  active <- subscriptions <$> readTVar (live events)
  let mode = case policy events of
        StrictPublic -> "Strict Public"
        PrivateAuthorized _ -> "Private Authorized"
      names = T.intercalate ", " . map eventName . Set.toAscList
      report label number = label <> ": " <> T.pack (show number)
  pure $ T.intercalate "\n" $
    ["Webhook policy: " <> mode
    , "Events declared by Codex: " <> names definitions, "Compatible: " <> names (Map.keysSet available)
    , "Observed: " <> names seenEvents
    , report "Subscriptions paused for schema availability" (Map.size (Map.filter (not . subscriptionSupported available) active))
    , report "Event queue overflows since start" drops
    , report "Queued or pending event work discarded on connection change" (retired stats)
    , report "Expired event work" (expired stats), report "Progress rate limits" (limited stats)
    , report "Busy subscription pending replacements" (busyReplaced stats), report "Failed deliveries" (failed stats)
    , report "Reconciliation capacity drops or truncated bootstrap pages" (reconcileDrops stats)
    ] <> map (\(problem, total) -> report (diagnosticLabel problem) total) (Map.toAscList issues)

diagnosticLabel :: Diagnostic -> Text
diagnosticLabel UrlRejected = "Callback URL policy rejections"
diagnosticLabel Revoked = "Subscriptions removed by callback policy at startup"
diagnosticLabel PersistenceFailure = "Event persistence failures"
diagnosticLabel (WebhookFailure stage problem) = phase <> " (" <> deliveryIssue problem <> ")"
  where phase = case stage of
          Verification -> "Callback verification failures"
          Delivery -> "Event delivery attempts failed"

modifyState :: Events -> (State -> (State, a)) -> IO a
modifyState events change = stateIO (commitState events change `catch` \(err :: IOException) -> do
  atomically (note events PersistenceFailure)
  throwIO err)

commitState :: Events -> (State -> (State, a)) -> IO a
commitState events change = do
  (synced, result) <- modifyMVarMasked (state events) $ \old -> do
    let (new, result) = change old
    if old == new then pure (old, (Right (), result)) else do
      synced <- writeStore (file events) new
      -- The rename took effect even if the following directory sync failed.
      atomically $ do
        writeTVar (live events) new
        let active = subscriptions new
        modifyTVar' (deferred events) (`Map.intersection` active)
        modifyTVar' (rate events) (`Map.intersection` active)
        modifyTVar' (fanout events) (filter ((`Map.member` active) . snd))
      pure (new, (synced, result))
  either throwIO (const (pure result)) synced

-- The gate is keyed by the exact subscription and reclaimed when unused.
withSubscription :: Events -> Text -> IO a -> IO a
withSubscription events sid action = bracket acquire release (\gate -> withMVar gate (const action))
  where
    acquire = modifyMVarMasked (gates events) $ \table -> do
      (n, gate) <- maybe ((0,) <$> newMVar ()) pure (Map.lookup sid table)
      pure (Map.insert sid (n + 1, gate) table, gate)
    release _ = modifyMVarMasked_ (gates events) $ \table ->
      pure (Map.update (\(n, gate) -> if n == 1 then Nothing else Just (n - 1, gate)) sid table)

feature :: Events -> Feature
feature events = Feature "events" KM.empty
  [ Method "events/list" Immediate unpaged (\_ () -> Right . eventDefinitions <$> atomically (catalog events))
      (\context definitions -> complete context ["events" .= definitions])
  , Method "events/subscribe" Cancellable subscriptionParams (add events) (\_ x -> x)
  , Method "events/unsubscribe" Cancellable identityParams (remove events) (\_ () -> object [])
  ]

data Target = Target !EventType !Object !Text
data Incoming = Incoming !Target !SigningKey !(Maybe Int)

identityParams :: Object -> Parser Target
identityParams fields = do
  name <- fields .: "name"
  args <- fields .:? "arguments" .!= KM.empty
  _ <- filterFor name args
  delivery <- fields .: "delivery"
  mode <- delivery .: "mode"
  unless (mode == ("webhook" :: Text)) (fail "Only webhook delivery is supported")
  Target name args <$> delivery .: "url"

subscriptionParams :: Object -> Parser Incoming
subscriptionParams fields = do
  target <- identityParams fields
  delivery <- fields .: "delivery"
  key <- delivery .: "secret" >>= maybe (fail "Invalid signing secret") pure . signingKey
  cursor <- fields .:? "cursor" :: Parser (Maybe Text)
  unless (cursor == Nothing) (fail "Replay is unavailable")
  ttl <- fields .:? "ttlMs"
  unless (maybe True (> 0) ttl) (fail "Invalid subscription lifetime")
  pure (Incoming target key ttl)

ownerText :: Owner -> Text
ownerText (Owner value) = value

makeIdentity :: Context -> EventType -> Object -> CallbackUrl -> Identity
makeIdentity context name args target = Identity (ownerText (owner context)) (urlText target) name args

withTarget :: Events -> Context -> Text -> (CallbackUrl -> IO (Either JsonRpcError a)) -> IO (Either JsonRpcError a)
withTarget events context raw use
  | owner context /= currentOwner events = pure (Left (rpcError (-32600) "Event owner is not authorized"))
  | Just target <- callbackUrl raw = use target
  | otherwise = do
      atomically (note events UrlRejected)
      pure (Left (invalidParams "Invalid method parameters"))

identityKey :: Identity -> Text
identityKey value = "sub_" <> digestText (encode (principal value, destination value, eventType value,
  sortOn fst (KM.toList (arguments value))))

data Episode = Episode !(Map.Map Text [(Text, Bool)]) !(Map.Map (Text, RequestId) Text) !Integer
  deriving (Eq, Show)

emptyEpisode :: Episode
emptyEpisode = Episode Map.empty Map.empty 0

reduce :: Episode -> Signal -> (Episode, [Observation])
reduce (Episode flags callbacks episode) signal = case signal of
  Flags thread kinds active ->
    let prior = Map.findWithDefault [] thread flags
        fresh = filter (\kind -> all ((/= kind) . fst) prior && not (hasRequest thread kind)) kinds
        paired = [(kind, fromMaybe (hasRequest thread kind) (lookup kind prior)) | kind <- kinds]
        updated = if null kinds then Map.delete thread flags else boundedInsert thread paired flags
        pendingCallbacks = if active then callbacks else Map.filterWithKey (\(t, _) _ -> t /= thread) callbacks
    in (Episode updated pendingCallbacks (episode + 1),
        map (attention thread Nothing "thread_status" (T.pack (show episode))) fresh)
  Callback thread turn kind request ->
    let key = (thread, request)
        first = Map.notMember key callbacks
        attachedKinds = Map.findWithDefault [] thread flags
        flagAlready = lookup kind attachedKinds == Just False
        updatedFlags = if flagAlready
          then Map.insert thread (map (\entry@(k, _) -> if k == kind then (k, True) else entry) attachedKinds) flags
          else flags
        updated = boundedInsert key kind callbacks
    in (Episode updatedFlags updated (episode + 1),
          [attention thread turn "server_request" (T.pack (show episode)) kind | first && not flagAlready])
  Resolved thread request -> (Episode flags (Map.delete (thread, request) callbacks) episode, [])
  _ -> (Episode flags callbacks episode, maybe [] pure (observation signal))
  where
    hasRequest thread kind = any (\((t,_), k) -> thread == t && kind == k) (Map.toList callbacks)
    attention :: Text -> Maybe Text -> Text -> Text -> Text -> Observation
    attention thread turn source ordinal kind = Observation NeedsAttention (thread <> ":" <> kind <> ":" <> ordinal)
      (KM.fromList (["threadId" .= thread, "source" .= source, "kind" .= kind]
      ++ ["turnId" .= t | Just t <- [turn]]))
    boundedInsert :: Ord k => k -> v -> Map.Map k v -> Map.Map k v
    boundedInsert key value prior = Map.insert key value
      (if Map.size prior >= 512 && Map.notMember key prior then Map.deleteMin prior else prior)

add :: Events -> Context -> Incoming -> IO (Either JsonRpcError Value)
add events context (Incoming (Target name args raw) key ttl) = withTarget events context raw $ \url -> do
  let ident = makeIdentity context name args url
      sid = identityKey ident
  withSubscription events sid $ do
      now <- getCurrentTime
      before <- activeSubscription sid now
      available <- atomically (catalog events)
      case resolveGrant available before of
        Nothing -> pure unavailable
        Just scope -> do
          verification <- verifyEndpoint events now ident sid url key
          case verification of
            Left problem -> do
              atomically (note events (WebhookFailure Verification problem))
              pure (Left (JsonRpcError (-32015) "Callback verification failed"
                (Just (object ["reason" .= callbackReason problem]))))
            Right () -> do
              verifiedAt <- getCurrentTime
              currentCapabilities <- atomically (catalog events)
              if not (maybe False (`supports` scope) (Map.lookup name currentCapabilities))
                then pure unavailable
                else modifyState events $ \old ->
                  let valid = prune verifiedAt (owner context) old
                      lifetime = maybe 86400 (min 86400 . (/ 1000) . fromIntegral) ttl
                      expiry = addUTCTime lifetime verifiedAt
                      oldKey = case before of
                        Just prev | secret prev /= encodedKey key -> Just (secret prev, addUTCTime 300 verifiedAt)
                                  | otherwise -> previous prev
                        _ -> Nothing
                      next = Map.insert sid (Subscription ident (maybe verifiedAt starts before)
                        expiry (encodedKey key) oldKey (Just scope)) (subscriptions valid)
                      result = object ["id" .= sid, "refreshBefore" .= expiry, "cursor" .= Null, "truncated" .= False]
                  in if Map.size next > 64
                    then (valid, Left (rpcError (-32603) "Subscription capacity reached"))
                    else (valid {subscriptions = next}, Right result)
  where
    unavailable = Left (invalidParams "The event or its filter is incompatible with the connected Codex catalog")
    activeSubscription sid now = do
      entry <- Map.lookup sid . subscriptions <$> readTVarIO (live events)
      pure (entry >>= \sub -> sub <$ guard (expires sub > now))
    resolveGrant available before = do
      supported <- Map.lookup name available
      scope <- case before of
        Just sub -> subscriptionScope sub
        Nothing -> grant name supported args
      scope <$ guard (supports supported scope)

subscriptionScope :: Subscription -> Maybe Support
subscriptionScope sub = granted sub <|> grant name (legacySupport name) (arguments settings)
  where
    settings = identity sub
    name = eventType settings

subscriptionSupported :: Map.Map EventType Support -> Subscription -> Bool
subscriptionSupported available sub = fromMaybe False $ supports
  <$> Map.lookup (eventType (identity sub)) available <*> subscriptionScope sub


verifyEndpoint :: Events -> UTCTime -> Identity -> Text -> CallbackUrl -> SigningKey -> IO (Either DeliveryError ())
verifyEndpoint events now ident sid url key = case authorize (policy events) url of
  Nothing -> pure (Left OriginDenied)
  Just target -> do
    -- Serialize the one-shot claim across subscription IDs, before even
    -- a cached renewal. Never hold the state lock across a network call.
    captured <- case strictHost target of
      Just host | eventType ident == Finished, KM.member "threadId" (arguments ident) ->
        stateIO $ withMVar (state events) $ \_ -> captureOriginOnce (file events) host
      _ -> pure False
    if captured then pure (Left OriginDenied) else verifyUnlessCached target
  where
    verifyUnlessCached target = do
      let cacheKey = (principal ident, destination ident, digestText (encode (encodedKey key)))
      reuse <- maybe False (> now) . Map.lookup cacheKey <$> readTVarIO (checks events)
      if reuse then pure (Right ()) else do
        result <- verify (transport events) target sid key
        case result of
          Right () -> atomically $ modifyTVar' (checks events) $ \cache ->
            let valid = Map.filter (> now) cache
                bounded = if Map.size valid >= 128 then Map.deleteMin valid else valid
            in Map.insert cacheKey (addUTCTime 300 now) bounded
          Left _ -> pure ()
        pure result

remove :: Events -> Context -> Target -> IO (Either JsonRpcError ())
remove events context (Target name args raw) = withTarget events context raw $ \url -> do
  let sid = identityKey (makeIdentity context name args url)
  withSubscription events sid $
    modifyState events (\old -> (deleteSubscription sid old, Right ()))

deleteSubscription :: Text -> State -> State
deleteSubscription sid old = old {subscriptions = Map.delete sid (subscriptions old)}

prune :: UTCTime -> Owner -> State -> State
prune now ownerId old = old {subscriptions = Map.map trimKey (Map.filter valid (subscriptions old))}
  where
    valid sub = expires sub > now && principal (identity sub) == ownerText ownerId
    trimKey sub = sub {previous = case previous sub of
      oldKey@(Just (_, expiry)) | expiry > now -> oldKey
      _ -> Nothing}

expireSubscriptions :: Events -> IO ()
expireSubscriptions events = forever $ do
  now <- getCurrentTime
  let expire old = (prune now (currentOwner events) old, ())
  modifyState events expire `catch` \(_ :: IOException) ->
    hPutStrLn stderr "codex-mcp: could not persist expired subscription cleanup"
  threadDelay 60000000

-- Four workers share the FIFO. A busy subscription keeps one newer
-- observation, returned to the end of the current fan-out on release.
deliveryWorker :: Events -> IO ()
deliveryWorker events = forever $ do
  atomically (queueReady events)
  now <- getCurrentTime
  bracket (atomically (takeWork events now)) release $ \work ->
    forM_ work $ \(queued, sid) -> attempt events queued sid 0
  where
    release work = forM_ work $ \(_, sid) -> atomically $ do
      modifyTVar' (busy events) (Set.delete sid)
      waiting <- stateTVar (deferred events) (\values -> (Map.lookup sid values, Map.delete sid values))
      forM_ waiting $ \entry -> do
        entries <- readTVar (fanout events)
        -- A matching entry already in fan-out was taken from a later observation.
        if any ((== sid) . snd) entries
          then count events (\c -> c {busyReplaced = busyReplaced c + 1})
          else writeTVar (fanout events) (entries ++ [(entry, sid)])

queueReady :: Events -> STM ()
queueReady events =
  (readTVar (fanout events) >>= check . not . null)
    `orElse` (isEmptyTBQueue (queue events) >>= check . not)

takeWork :: Events -> UTCTime -> STM (Maybe (Queued, Text))
takeWork events now = do
  entries <- readTVar (fanout events)
  case entries of
    [] -> do
      next <- tryReadTBQueue (queue events)
      forM_ next $ \entry@(Queued epoch observedAt occurred value) -> do
        same <- isCurrent events epoch
        let (name, _) = eventKey value
        if not same then count events (\c -> c {retired = retired c + 1})
        else if diffUTCTime now observedAt >= maxEventAge then count events (\c -> c {expired = expired c + 1})
        else do
          available <- catalog events
          subs <- subscriptions <$> readTVar (live events)
          let matching sub = eventType (identity sub) == name && starts sub <= occurred && expires sub > now
                && subscriptionSupported available sub && maybe False (`allows` value) (subscriptionScope sub)
                && maybe False (`accepts` value) (parseMaybe (filterFor name) (arguments (identity sub)))
          writeTVar (fanout events) [(entry, sid) | (sid, sub) <- Map.toList subs, matching sub]
      pure Nothing
    (entry@(Queued _ observedAt _ value), sid) : rest -> do
      writeTVar (fanout events) rest
      active <- readTVar (busy events)
      rates <- Map.filter ((< 10) . diffUTCTime now) <$> readTVar (rate events)
      let (name, _) = eventKey value
          progress = name `elem` [Progress, NativeItemStarted]
      if diffUTCTime now observedAt >= maxEventAge then
        count events (\c -> c {expired = expired c + 1}) >> pure Nothing
      else if Set.member sid active then do
        replaced <- stateTVar (deferred events) (\values -> (Map.member sid values, Map.insert sid entry values))
        when replaced (count events (\c -> c {busyReplaced = busyReplaced c + 1}))
        pure Nothing
      else if progress && Map.member sid rates then
        count events (\c -> c {limited = limited c + 1}) >> pure Nothing
      else do
        writeTVar (busy events) (Set.insert sid active)
        writeTVar (rate events) (if progress
          then Map.insert sid now (if Map.size rates >= 128 then Map.deleteMin rates else rates)
          else rates)
        pure (Just (entry, sid))

data Attempt = Sent | Retry | Failed | Skipped

attempt :: Events -> Queued -> Text -> Int -> IO ()
attempt events queued@(Queued epoch observedAt occurred value) sid n = do
  outcome <- withSubscription events sid deliver `catch` \(_ :: IOException) -> pure Failed
  case outcome of
    Retry | n < 2 -> threadDelay (250000 * (2 ^ n)) >> attempt events queued sid (n + 1)
    Retry -> markFailed
    Failed -> markFailed
    _ -> pure ()
  where
    markFailed = atomically (count events (\c -> c {failed = failed c + 1}))
    (name, key) = eventKey value
    fields = eventFields value
    stable = digestText (encode (name, key))
    changeable = KM.lookup "kind" fields == Just (String "plan_updated")
    ident = "evt_" <> if changeable || name == NeedsAttention then digestText (encode (stable, occurred)) else stable
    body = BL.toStrict (encode (object ["eventId" .= ident, "name" .= name, "timestamp" .= occurred,
      "data" .= fields, "cursor" .= Null]))
    deliver = do
      now <- getCurrentTime
      candidate <- atomically $ do
        validGeneration <- isCurrent events epoch
        available <- catalog events
        snapshot <- readTVar (live events)
        if diffUTCTime now observedAt >= maxEventAge then
          count events (\c -> c {expired = expired c + 1}) >> pure Nothing
        else if not validGeneration then
          count events (\c -> c {retired = retired c + 1}) >> pure Nothing
        else pure $ do
          sub <- Map.lookup sid (subscriptions snapshot)
          guard (expires sub > now && starts sub <= occurred && subscriptionSupported available sub
            && maybe False (`allows` value) (subscriptionScope sub))
          pure sub
      case candidate of
        Nothing -> pure Skipped
        Just sub -> case (callbackUrl (destination (identity sub)) >>= authorize (policy events), signingKey (secret sub)) of
          (Nothing, _) -> atomically (note events UrlRejected) >> pure Failed
          (_, Nothing) -> pure Skipped
          (Just url, Just signing) -> send sub now url signing
    send sub now url signing = do
      let settings = identity sub
          oldKey = do (encoded, untilTime) <- previous sub; guard (untilTime > now); signingKey encoded
      result <- transport events url sid ident (signing : maybe [] pure oldKey) body
      case result of
        Right (410, _) -> do
          atomically $ modifyTVar' (checks events)
            (Map.filterWithKey (\(who, target, _) _ -> who /= principal settings || target /= destination settings))
          modifyState events (\old -> (deleteSubscription sid old, ()))
          pure Failed
        Right (status, _) | status >= 200 && status < 300 -> pure Sent
                          | status == 408 || status == 429 || (status >= 500 && status < 600) -> pure Retry
        Left problem -> do
          atomically (note events (WebhookFailure Delivery problem))
          pure $ if retryable problem then Retry else Failed
        _ -> pure Failed

maxEventAge :: NominalDiffTime
maxEventAge = 45
