{-# LANGUAGE DeriveAnyClass #-}
module MCP.Events
  ( Events, withEvents, capture, feature, diagnostics, enqueueLatest
  , reduce, Episode, emptyEpisode
  ) where

import CodexEvents
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (link, mapConcurrently_, withAsync)
import Control.Concurrent.MVar
import Control.Concurrent.STM
import Control.Exception (IOException, catch)
import Control.Monad (foldM, forM_, forever, guard, unless, void, when)
import Data.Aeson hiding (decode)
import Data.Aeson.Types (Parser, parseMaybe)
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as BL
import Data.Char (ord)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map

import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock
import qualified Data.Vector as V
import GHC.Generics (Generic)
import JsonRpc
import MCP.EventStore
import MCP.Runtime
import MCP.Webhook
import System.IO (hPutStrLn, stderr)

data Identity = Identity
  { principal :: !Text, destination :: !Text, eventType :: !EventType, arguments :: !Object }
  deriving (Eq, Generic, FromJSON, ToJSON)

data Subscription = Subscription
  { identity :: !Identity, starts :: !UTCTime, expires :: !UTCTime, secret :: !Text
  , previous :: !(Maybe (Text, UTCTime))
  } deriving (Eq, Generic, FromJSON, ToJSON)

data State = State
  { format :: !Int, subscriptions :: !(Map.Map Text Subscription) }
  deriving (Eq, Generic, FromJSON, ToJSON)

data Events = Events
  { file :: !FilePath, state :: !(MVar State), live :: !(TVar State)
  , gates :: !(V.Vector (MVar ()))
  , catalog :: !(TVar (Set.Set EventType)), upstream :: !(TVar (Set.Set EventType))
  , queue :: !(TBQueue (UTCTime, Signal)), losses :: !(TVar Int)
  , observed :: !(TVar (Set.Set EventType)), currentOwner :: !Owner
  , checks :: !(TVar (Map.Map (Text, Text, Text) UTCTime))
  , transport :: !Post
  }

withEvents :: FilePath -> Owner -> Post -> (Events -> IO a) -> IO a
withEvents directory ownerId post use = withStore directory (State 1 Map.empty) $ \path restored -> do
  unless (format restored == 1 && Map.size (subscriptions restored) <= 64) $
    fail "Unsupported event state format or limits"
  now <- getCurrentTime
  let initial = prune now ownerId restored
  when (initial /= restored) (writeStore path initial)
  events <- Events path <$> newMVar initial <*> newTVarIO initial <*> V.replicateM 16 (newMVar ())
    <*> newTVarIO Set.empty <*> newTVarIO Set.empty <*> newTBQueueIO 256 <*> newTVarIO 0
    <*> newTVarIO Set.empty <*> pure ownerId <*> newTVarIO Map.empty <*> pure post
  withAsync (expireSubscriptions events) $ \expiry ->
    withAsync (deliveryWorker events) $ \worker -> do
      link expiry
      link worker
      use events

enqueueLatest :: TBQueue a -> TVar Int -> a -> STM ()
enqueueLatest fifo overflows entry = do
  full <- isFullTBQueue fifo
  when full (void (readTBQueue fifo) >> modifyTVar' overflows (+ 1))
  writeTBQueue fifo entry

capture :: Events -> Capture
capture events = Capture update (\now signal -> enqueueLatest (queue events) (losses events) (now, signal))
  where
    update current = do
      writeTVar (catalog events) (maybe Set.empty compatible current)
      forM_ current (writeTVar (upstream events) . declared)

diagnostics :: Events -> IO Text
diagnostics events = atomically $ do
  available <- readTVar (catalog events)
  seenEvents <- readTVar (observed events)
  definitions <- readTVar (upstream events)
  dropped <- readTVar (losses events)
  let names = T.intercalate ", " . map eventName . Set.toAscList
  pure ("Events declared by Codex: " <> names definitions <> "\nCompatible: " <> names available
    <> "\nObserved: " <> names seenEvents <> "\nEvent queue overflows since start: " <> T.pack (show dropped))

modifyState :: Events -> (State -> (State, a)) -> IO a
modifyState events change = modifyMVarMasked (state events) $ \old -> do
  let (new, result) = change old
  when (old /= new) $ do
    writeStore (file events) new
    atomically (writeTVar (live events) new)
  pure (new, result)

-- Mutation and the start of each delivery share a lock for the subscription.
-- Different stripes can make progress while one callback is slow.
withSubscription :: Events -> Text -> IO a -> IO a
withSubscription events sid action = withMVar gate (const action)
  where
    stripe = maybe 0 (ord . snd) (T.unsnoc sid) `mod` V.length (gates events)
    gate = gates events V.! stripe

feature :: Events -> Feature
feature events = Feature "events" KM.empty
  [ Method "events/list" Immediate unpaged (\_ () -> Right . eventDefinitions <$> readTVarIO (catalog events))
      (\context definitions -> complete context ["events" .= definitions])
  , Method "events/subscribe" Cancellable subscriptionParams (add events) (\_ x -> x)
  , Method "events/unsubscribe" Cancellable identityParams (remove events) (\_ () -> object [])
  ]

data Target = Target !EventType !Object !CallbackUrl
data Incoming = Incoming !Target !SigningKey !(Maybe Int)

identityParams :: Object -> Parser Target
identityParams fields = do
  name <- fields .: "name"
  args <- fields .:? "arguments" .!= KM.empty
  _ <- filterFor name args
  delivery <- fields .: "delivery"
  mode <- delivery .: "mode"
  unless (mode == ("webhook" :: Text)) (fail "Only webhook delivery is supported")
  url <- delivery .: "url"
  target <- maybe (fail "Invalid HTTPS callback URL") pure (callbackUrl url)
  pure (Target name args target)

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

makeIdentity :: Context -> Target -> Identity
makeIdentity context (Target name args target) = Identity (ownerText (owner context)) (urlText target) name args

identityKey :: Identity -> Text
identityKey value = "sub_" <> digestText (encode (principal value, destination value, eventType value,
  sortOn fst (KM.toList (arguments value))))

data Episode = Episode !(Map.Map Text [Text]) !(Map.Map (Text, RequestId) Text) !Integer
  deriving (Eq, Show)

emptyEpisode :: Episode
emptyEpisode = Episode Map.empty Map.empty 0

reduce :: Episode -> Signal -> (Episode, [Observation])
reduce (Episode flags callbacks episode) signal = case signal of
  Flags thread kinds active ->
    let prior = Map.findWithDefault [] thread flags
        fresh = filter (\kind -> kind `notElem` prior && not (hasRequest thread kind)) kinds
        updated = if null kinds then Map.delete thread flags else boundedInsert thread kinds flags
        pendingCallbacks = if active then callbacks else Map.filterWithKey (\(t, _) _ -> t /= thread) callbacks
    in (Episode updated pendingCallbacks (episode + 1), map (attention thread Nothing "thread_status" (T.pack (show episode))) fresh)
  Callback thread turn kind request ->
    let key = (thread, request)
        first = Map.notMember key callbacks
        flagAlready = kind `elem` Map.findWithDefault [] thread flags && not (hasRequest thread kind)
        updated = boundedInsert key kind callbacks
    in (Episode flags updated (episode + 1),
          [attention thread turn "server_request" (T.pack (show episode)) kind | first && not flagAlready])
  Resolved thread request -> (Episode flags (Map.delete (thread, request) callbacks) episode, [])
  _ -> (Episode flags callbacks episode, maybe [] pure (observation signal))
  where
    hasRequest thread kind = any (\((t,_), k) -> thread == t && kind == k) (Map.toList callbacks)
    attention :: Text -> Maybe Text -> Text -> Text -> Text -> Observation
    attention thread turn source ordinal kind = Observation NeedsAttention (thread <> ":" <> kind <> ":" <> ordinal)
      (KM.fromList (["threadId" .= thread, "source" .= (source :: Text), "kind" .= kind]
      ++ ["turnId" .= t | Just t <- [turn]]))
    boundedInsert :: Ord k => k -> v -> Map.Map k v -> Map.Map k v
    boundedInsert key value prior = Map.insert key value
      (if Map.size prior >= 512 && Map.notMember key prior then Map.deleteMin prior else prior)

add :: Events -> Context -> Incoming -> IO (Either JsonRpcError Value)
add events context (Incoming target@(Target name _ url) key ttl)
  | owner context /= currentOwner events = pure (Left (rpcError (-32600) "Event owner is not authorized"))
  | otherwise = withSubscription events sid $ do
      supported <- Set.member name <$> readTVarIO (catalog events)
      if not supported then pure (Left (invalidParams "Event is unavailable for this Codex connection")) else do
        now <- getCurrentTime
        verification <- verifyEndpoint events now ident sid url key
        case verification of
          Left problem -> pure (Left (JsonRpcError (-32015) "Callback verification failed"
            (Just (object ["reason" .= reason problem]))))
          Right () -> do
            verifiedAt <- getCurrentTime
            stillSupported <- Set.member name <$> readTVarIO (catalog events)
            if not stillSupported then pure (Left (invalidParams "Event became unavailable")) else
              modifyState events $ \old ->
                let current = prune verifiedAt (owner context) old
                    lifetime = maybe 86400 (min 86400 . (/ 1000) . fromIntegral) ttl
                    expiry = addUTCTime lifetime verifiedAt
                    before = Map.lookup sid (subscriptions current)
                    oldKey = case before of
                      Just prev | secret prev /= encodedKey key -> Just (secret prev, addUTCTime 300 verifiedAt)
                                | otherwise -> previous prev
                      _ -> Nothing
                    next = Map.insert sid (Subscription ident (maybe verifiedAt starts before) expiry (encodedKey key) oldKey) (subscriptions current)
                    result = object ["id" .= sid, "refreshBefore" .= expiry, "cursor" .= Null, "truncated" .= False]
                in if Map.size next > 64
                  then (current, Left (rpcError (-32603) "Subscription capacity reached"))
                  else (current {subscriptions = next}, Right result)
  where
    ident = makeIdentity context target
    sid = identityKey ident
    reason CallbackTimeout = String "timeout"
    reason UnsafeDestination = String "invalid_url"
    reason ConnectionFailed = String "connection_failed"
    reason ChallengeFailed = String "challenge_failed"

verifyEndpoint :: Events -> UTCTime -> Identity -> Text -> CallbackUrl -> SigningKey -> IO (Either DeliveryError ())
verifyEndpoint events now ident sid url key = do
  let cacheKey = (principal ident, destination ident, digestText (encode (encodedKey key)))
  reuse <- maybe False (> now) . Map.lookup cacheKey <$> readTVarIO (checks events)
  if reuse then pure (Right ()) else do
    result <- verify (transport events) url sid key
    case result of
      Right () -> atomically $ modifyTVar' (checks events) $ \cache ->
        let valid = Map.filter (> now) cache
            bounded = if Map.size valid >= 128 then Map.deleteMin valid else valid
        in Map.insert cacheKey (addUTCTime 300 now) bounded
      Left _ -> pure ()
    pure result

remove :: Events -> Context -> Target -> IO (Either JsonRpcError ())
remove events context target
  | owner context /= currentOwner events = pure (Left (rpcError (-32600) "Event owner is not authorized"))
  | otherwise = withSubscription events sid $
      modifyState events (\old -> (deleteSubscription sid old, Right ()))
  where sid = identityKey (makeIdentity context target)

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

deliveryWorker :: Events -> IO ()
deliveryWorker events = loop emptyEpisode Map.empty Map.empty
  where
    loop episode seen rate = do
      (occurred, signal) <- atomically (readTBQueue (queue events))
      let (next, observations) = reduce episode signal
      now <- getCurrentTime
      available <- readTVarIO (catalog events)
      let active = filter ((`Set.member` available) . fst . eventKey) observations
      atomically (modifyTVar' (observed events) (Set.union (Set.fromList (map (fst . eventKey) active))))
      (recent, limited) <- foldM (deliverObservation occurred now) (seen, rate) active
      loop next recent limited

    deliverObservation occurred now (seen, rate) value = do
      let (name, key) = eventKey value
          fields = eventFields value
          dedupKey = (name, key)
          changeable = KM.lookup "kind" fields == Just (String "plan_updated")
          progress = name `elem` [Progress, NativeItemStarted]
          stale = diffUTCTime now occurred >= maxEventAge
          duplicate = case Map.lookup dedupKey seen of
            Just (_, previousFields) -> not changeable || previousFields == fields
            Nothing -> False
      if stale || duplicate then pure (seen, rate) else do
        snapshot <- readTVarIO (live events)
        let limited = Map.filter ((< 10) . diffUTCTime now) rate
            allowed (sid, sub) =
              let settings = identity sub
              in eventType settings == name && expires sub > now && occurred >= starts sub
                 && principal settings == ownerText (currentOwner events)
                 && (not progress || Map.notMember sid limited)
                 && maybe False (`accepts` value) (parseMaybe (filterFor name) (arguments settings))
            targets = map fst (filter allowed (Map.toList (subscriptions snapshot)))
            stable = digestText (encode dedupKey)
            ident = "evt_" <> if changeable || name == NeedsAttention
              then digestText (encode (stable, occurred)) else stable
            body = BL.toStrict (encode (object ["eventId" .= ident, "name" .= name,
              "timestamp" .= occurred, "data" .= fields, "cursor" .= Null]))
            window = Map.filter ((< 3600) . diffUTCTime now . fst) seen
            bounded = if Map.size window >= 2048 then Map.deleteMin window else window
            newSeen = case targets of [] -> bounded; _ -> Map.insert dedupKey (now, fields) bounded
            newRate = if progress then foldr (\sid -> Map.insert sid now) limited targets else limited
        sendInGroups (attempt name occurred ident body) targets
        pure (newSeen, newRate)

    attempt name occurred ident body sid = deliver (0 :: Int)
      where
        deliver n = do
          retryable <- withSubscription events sid $ do
            now <- getCurrentTime
            available <- readTVarIO (catalog events)
            snapshot <- readTVarIO (live events)
            let target = do
                  sub <- Map.lookup sid (subscriptions snapshot)
                  let settings = identity sub
                  guard (expires sub > now && occurred >= starts sub && diffUTCTime now occurred < maxEventAge
                    && eventType settings == name && principal settings == ownerText (currentOwner events)
                    && Set.member name available)
                  url <- callbackUrl (destination settings)
                  key <- signingKey (secret sub)
                  let oldKey = do (encoded, untilTime) <- previous sub; guard (untilTime > now); signingKey encoded
                  pure (url, key : maybe [] pure oldKey, settings)
            case target of
              Nothing -> pure False
              Just (url, keys, settings) -> do
                result <- transport events url sid ident keys body
                case result of
                  Right (410, _) -> do
                    atomically $ modifyTVar' (checks events)
                      (Map.filterWithKey (\(who, targetUrl, _) _ -> who /= principal settings || targetUrl /= destination settings))
                    modifyState events (\old -> (deleteSubscription sid old, ()))
                    pure False
                  Right (status, _) -> pure (status == 408 || status == 429 || (status >= 500 && status < 600))
                  Left CallbackTimeout -> pure True
                  Left ConnectionFailed -> pure True
                  Left _ -> pure False
            `catch` \(_ :: IOException) -> hPutStrLn stderr "codex-mcp: webhook attempt failed" >> pure False
          when (retryable && n < 2) (threadDelay (250000 * (2 ^ n)) >> deliver (n + 1))

maxEventAge :: NominalDiffTime
maxEventAge = 45

sendInGroups :: (a -> IO ()) -> [a] -> IO ()
sendInGroups _ [] = pure ()
sendInGroups send entries = do
  let (group, rest) = splitAt 4 entries
  mapConcurrently_ send group
  sendInGroups send rest
