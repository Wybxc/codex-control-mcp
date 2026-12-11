{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

module TurnObserver
  ( ThreadId, TurnId, TurnKey (..), NativeTurn, nativeTurnId, parseStartedTurn, parseCreatedThread
  , Observer, TurnView, newObserver, watchSubmission, watchTurn, readTurn
  , acknowledgeTurn, mergeSnapshot, observeMessage, observationReady, hasStatus, isFinished
  , nativeEventsSeen, hasAnswer, hasRealtimeAnswer, needsAnswer, renderTurn, WaitOutcome (..), Observation (..)
  ) where

import Control.Applicative ((<|>))
import Control.Concurrent.STM
import Control.Exception (finally, mask)
import Control.Monad (guard, when)
import Data.Aeson
import Data.Aeson.Types (Parser, parseMaybe)
import qualified Data.ByteString.Lazy as BL
import qualified Data.Foldable as Foldable
import qualified Data.Map.Strict as Map
import qualified Data.Sequence as Seq
import Data.Text (Text)
import qualified Data.Text as T
import MCP.Server.JsonRpc

newtype ThreadId = ThreadId Text deriving stock (Eq, Ord, Show)
  deriving newtype (FromJSON, ToJSON)
newtype TurnId = TurnId Text deriving stock (Eq, Ord, Show)
  deriving newtype (FromJSON, ToJSON)
data TurnKey = TurnKey !ThreadId !TurnId deriving (Eq, Ord, Show)

data Terminal = Completed | Failed | Interrupted deriving (Eq)
data Status = InProgress | Ended !Terminal deriving (Eq)
data Phase = Unclassified | FinalAnswer deriving (Eq, Ord)
data Answer = Answer !Text !Phase !Text !Bool
data Source = SnapshotItem | RealtimeItem deriving (Eq)
data ObservedAnswer = ObservedAnswer !Source !Answer
data AnswerAvailability = PendingAnswer | Observed !ObservedAnswer | NoAnswer | UnavailableAnswer
data Delta = Delta !Text !Int !(Seq.Seq Text)
data Attention = Approval | UserInput deriving (Eq, Ord)
data PendingRequest = PendingRequest !Text !(Maybe Text)

data NativeTurn = NativeTurn
  { nativeTurnId :: !TurnId
  , nativeStatus :: !Status
  , nativeError :: !(Maybe Value)
  , nativeAnswer :: !(Maybe Answer)
  , fullItems :: !Bool
  }

instance FromJSON NativeTurn where
  parseJSON = withObject "App Server Turn" $ \o -> do
    status <- o .: "status" >>= \label -> case (label :: Text) of
      "inProgress" -> pure InProgress
      "completed" -> pure (Ended Completed)
      "failed" -> pure (Ended Failed)
      "interrupted" -> pure (Ended Interrupted)
      _ -> fail "Unknown turn status"
    items <- o .: "items"
    itemView <- o .:? "itemsView" .!= ("full" :: Text)
    err <- fmap boundedError <$> o .:? "error"
    ident <- o .: "id"
    let bestAnswer = Foldable.foldl' pick Nothing (map (parseMaybe parseAnswer) items)
    pure (NativeTurn ident status err bestAnswer (itemView == "full"))
    where
      pick previous Nothing = previous
      pick (Just earlier) (Just later) | phaseOf earlier > phaseOf later = Just earlier
      pick _ next = next

phaseOf :: Answer -> Phase
phaseOf (Answer _ phase _ _) = phase

parseAnswer :: Value -> Parser Answer
parseAnswer = withObject "App Server agentMessage" $ \o -> do
  kind <- o .: "type"
  guard (kind == ("agentMessage" :: Text))
  phase <- o .:? "phase"
  answerPhase <- case (phase :: Maybe Text) of
    Just "final_answer" -> pure FinalAnswer
    Nothing -> pure Unclassified
    _ -> fail "Non-final message phase"
  text <- o .: "text"
  let (prefix, remainder) = T.splitAt 65536 text
  Answer <$> o .: "id" <*> pure answerPhase <*> pure (T.copy prefix) <*> pure (not (T.null remainder))

boundedError :: Value -> Value
boundedError value
  | BL.length (BL.take 16385 (encode value)) <= 16384 = value
  | otherwise = object ["message" .= String "Codex returned an error larger than the observation limit."]

parseStartedTurn :: Value -> Maybe NativeTurn
parseStartedTurn = parseMaybe (withObject "TurnStartResponse" (.: "turn"))

parseCreatedThread :: Value -> Maybe ThreadId
parseCreatedThread = parseMaybe (withObject "ThreadStartResponse" $ \o ->
  o .: "thread" >>= withObject "Thread" (.: "id"))

data Progress = Progress
  { progressError :: !(Maybe Value)
  , progressAnswer :: !(Maybe ObservedAnswer)
  , delta :: !(Maybe Delta)
  , requests :: ![(RequestId, PendingRequest)]
  , attention :: ![Attention]
  }

data FinishedTurn = FinishedTurn !Terminal !AnswerAvailability !(Maybe Value)
data TurnState = Unconfirmed !Progress | Running !Progress | Finished !FinishedTurn
data TurnView = TurnView
  { turnState :: !TurnState
  , nativeEventsSeen :: !Bool
  }

data Entry = Entry
  { submittedHere :: !Bool
  , waiterCount :: !Int
  , entryView :: !TurnView
  }
data ThreadSignal = ThreadSignal !(Maybe TurnId) ![Attention]
data Cache = Cache
  { submissions :: !(Map.Map ThreadId Int)
  , early :: !(Map.Map TurnKey TurnView)
  , active :: !(Map.Map TurnKey Entry)
  , finished :: !(Map.Map TurnKey (Integer, Bool, FinishedTurn))
  , signals :: !(Map.Map ThreadId ThreadSignal)
  , sequenceNumber :: !Integer
  }
newtype Observer = Observer (TVar Cache)

-- Only terminal results are evicted. Starts reserve space before dispatch.
-- The small pre-ACK buffer covers events whose turn ID is not yet known.
-- Cached answer text is capped at 64 Ki characters per entry.
activeLimit, resultLimit :: Int
activeLimit = 64
resultLimit = 128

newObserver :: STM Observer
newObserver = Observer <$> newTVar (Cache Map.empty Map.empty Map.empty Map.empty Map.empty 0)

emptyView :: TurnView
emptyView = TurnView (Unconfirmed (Progress Nothing Nothing Nothing [] [])) False

usedSlots :: Cache -> Int
usedSlots cache = Map.size (active cache) + sum (submissions cache)

data Submission = Submission !Observer !ThreadId

watchSubmission :: Observer -> ThreadId -> (Submission -> IO a) -> IO (Maybe a)
watchSubmission observer@(Observer state) thread run = mask $ \restore -> do
  admitted <- atomically $ do
    cache <- readTVar state
    if usedSlots cache >= activeLimit then pure False else do
      writeTVar state (cache { submissions = Map.insertWith (+) thread 1 (submissions cache) })
      pure True
  if admitted then Just <$> (restore (run (Submission observer thread)) `finally` atomically release) else pure Nothing
  where
    release = modifyTVar' state $ \cache ->
      let reserved = Map.update (\n -> if n == 1 then Nothing else Just (n - 1)) thread (submissions cache)
          buffered = if Map.member thread reserved then early cache else Map.filterWithKey (\k _ -> owner k /= thread) (early cache)
      in cleanSignal thread (cache { submissions = reserved, early = buffered })

-- Pin the observation while it can be returned to a waiter, including a
-- terminal state whose answer has not arrived. An external running turn with
-- no waiters is released when the wait ends.
watchTurn :: Observer -> TurnKey -> IO a -> IO (Maybe a)
watchTurn (Observer state) key run = mask $ \restore -> do
  admitted <- atomically $ do
    cache <- readTVar state
    case Map.lookup key (active cache) of
      Just entry -> do
        let pinned = entry { waiterCount = waiterCount entry + 1 }
        writeTVar state (cache { active = Map.insert key pinned (active cache) })
        pure True
      Nothing | usedSlots cache < activeLimit -> do
        let previous = Map.lookup key (early cache) <|> (cachedView <$> Map.lookup key (finished cache))
            updated = Map.insert key (Entry False 1 (maybe emptyView id previous)) (active cache)
        writeTVar state (cache { active = updated, early = Map.delete key (early cache)
                               , finished = Map.delete key (finished cache) })
        pure True
      _ -> pure False
  if admitted then Just <$> (restore run `finally` atomically release) else pure Nothing
  where
    release = modifyTVar' state $ \cache -> case Map.lookup key (active cache) of
      Just entry -> saveEntry key (entry { waiterCount = waiterCount entry - 1 }) cache
      _ -> cache

owner :: TurnKey -> ThreadId
owner (TurnKey thread _) = thread

cachedView :: (Integer, Bool, FinishedTurn) -> TurnView
cachedView (_, live, terminal) = TurnView (Finished terminal) live

readTurn :: Observer -> TurnKey -> STM (Maybe TurnView)
readTurn (Observer state) key@(TurnKey thread turn) = do
  cache <- readTVar state
  let entry = case Map.lookup key (active cache) of
        Just activeEntry -> Just (entryView activeEntry)
        Nothing -> (cachedView <$> Map.lookup key (finished cache)) <|> Map.lookup key (early cache)
      signal = case Map.lookup thread (signals cache) of
        Just (ThreadSignal (Just target) flags) | target == turn -> flags
        _ -> []
  pure (fmap (onProgress (\progress -> progress { attention = signal })) entry)

-- Called while the submission reservation still owns this thread's slot.
-- Return the acknowledged facts directly so a connection change cannot
-- erase them before the MCP response is constructed.
acknowledgeTurn :: Submission -> NativeTurn -> STM TurnView
acknowledgeTurn (Submission observer@(Observer state) thread) turn = do
  let key = TurnKey thread (nativeTurnId turn)
  fallback <- stateTVar state $ \cache ->
    let previous = Map.lookup key (active cache)
        buffered = Map.lookup key (early cache) <|> (cachedView <$> Map.lookup key (finished cache))
        (holders, prior) = case previous of
          Just entry -> (waiterCount entry, entryView entry)
          Nothing -> (0, maybe emptyView id buffered)
        merged = applySnapshot False turn prior
        clean = cache { early = Map.delete key (early cache), finished = Map.delete key (finished cache) }
        updated = saveEntry key (Entry True holders merged) (scopeTo False key merged clean)
    in (merged, updated)
  maybe fallback id <$> readTurn observer key

mergeSnapshot :: Observer -> TurnKey -> NativeTurn -> STM ()
mergeSnapshot (Observer state) key@(TurnKey thread ident) turn =
  when (nativeTurnId turn == ident) $ modifyTVar' state $ \cache ->
    case Map.lookup key (active cache) of
      Just entry ->
        let merged = applySnapshot True turn (entryView entry)
            scoped = if isFinished merged then scopeTo False key merged cache else cache
        in saveEntry key (entry { entryView = merged }) scoped
      Nothing -> case Map.lookup key (finished cache) of
        Just entry -> case turnState (applySnapshot True turn (cachedView entry)) of
          Finished terminal -> saveFinished key (nativeEventsSeen (cachedView entry)) terminal cache
          _ -> cache
        Nothing -> cleanSignal thread cache

saveEntry :: TurnKey -> Entry -> Cache -> Cache
saveEntry key entry cache =
  case turnState view of
    Finished terminal | waiterCount entry == 0 ->
      saveFinished key (nativeEventsSeen view) terminal removed
    _ | submittedHere entry || waiterCount entry > 0 ->
        cache { active = Map.insert key entry (active cache) }
      | Map.member (owner key) (submissions cache) && Map.size (early cache) < activeLimit ->
        removed { early = Map.insert key view (early cache) }
      | otherwise -> removed
  where
    view = entryView entry
    removed = cleanSignal (owner key) (cache { active = Map.delete key (active cache) })

saveFinished :: TurnKey -> Bool -> FinishedTurn -> Cache -> Cache
saveFinished key live terminal cache =
  let stamp = sequenceNumber cache + 1
      updated = Map.insert key (stamp, live, terminal) (finished cache)
      oldest = Map.foldlWithKey' (\best k (time, _, _) -> min best (time, k)) (stamp, key) updated
      bounded = if Map.size updated > resultLimit then Map.delete (snd oldest) updated else updated
  in cache { finished = bounded, sequenceNumber = stamp }

trackedThread :: ThreadId -> Cache -> Bool
trackedThread thread cache =
  Map.member thread (submissions cache) || any ((== thread) . owner) (Map.keys (active cache))

cleanSignal :: ThreadId -> Cache -> Cache
cleanSignal thread cache
  | trackedThread thread cache = cache
  | otherwise = cache { signals = Map.delete thread (signals cache) }

-- A thread flag is associated with one execution, and an early flag emitted
-- while a start is pending can be associated when the turn ID first arrives.
scopeTo :: Bool -> TurnKey -> TurnView -> Cache -> Cache
scopeTo native (TurnKey thread turn) view cache =
  case turnState view of
    Unconfirmed _ -> cache
    Running _ -> cache { signals = Map.alter bind thread (signals cache) }
    Finished _ -> cache { signals = Map.update clear thread (signals cache) }
  where
    bind (Just (ThreadSignal prior flags)) | prior == Nothing || prior == Just turn =
      Just (ThreadSignal (Just turn) flags)
    bind previous@(Just _) | not native = previous
    bind _ = Just (ThreadSignal (Just turn) [])
    clear (ThreadSignal (Just prior) _) | prior == turn = Nothing
    clear other = Just other

-- Only a complete native item can advance the realtime answer. Snapshots
-- fill gaps or improve the phase of the same item, regardless of arrival time.
mergeAnswer :: Source -> Maybe ObservedAnswer -> Answer -> Maybe ObservedAnswer
mergeAnswer source previous next = case previous of
  Nothing -> incoming
  Just (ObservedAnswer priorSource earlier@(Answer oldId _ _ _))
    | oldId == nextId && phaseOf earlier < phaseOf next ->
        if priorSource == RealtimeItem && source == SnapshotItem
          then Just (ObservedAnswer priorSource (promote earlier))
          else incoming
    | source == RealtimeItem && priorSource == SnapshotItem && phaseOf earlier <= phaseOf next -> incoming
    | source == RealtimeItem && oldId /= nextId && phaseOf earlier <= phaseOf next -> incoming
    | otherwise -> previous
  where
    incoming = Just (ObservedAnswer source next)
    Answer nextId nextPhase _ _ = next
    promote (Answer ident _ content truncated) = Answer ident nextPhase content truncated

applySnapshot :: Bool -> NativeTurn -> TurnView -> TurnView
applySnapshot fromHistory turn view = view { turnState = merge (turnState view) }
  where
    fill prior = maybe prior (mergeAnswer SnapshotItem prior) (nativeAnswer turn)
    completingAnswer prior@(Just (ObservedAnswer RealtimeItem _)) = fill prior
    completingAnswer prior = case nativeAnswer turn of
      Just result -> Just (ObservedAnswer SnapshotItem result)
      Nothing | fromHistory && fullItems turn -> Nothing
              | otherwise -> prior
    complete status err choice = Finished (FinishedTurn status choice err)
    missing status
      | fromHistory && fullItems turn = NoAnswer
      | status == Completed = PendingAnswer
      | otherwise = UnavailableAnswer
    merge (Finished (FinishedTurn prior choice err)) =
      case nativeStatus turn of
        Ended status | status == prior ->
          let healed = maybe choice Observed (terminalAnswer prior (fill (observed choice)))
          in complete prior (err <|> nativeError turn)
               (case healed of
                  PendingAnswer | fromHistory && fullItems turn -> NoAnswer
                  UnavailableAnswer | fromHistory && fullItems turn -> NoAnswer
                  _ -> healed)
        _ -> Finished (FinishedTurn prior choice err)
    merge (Unconfirmed progress) = advance progress
    merge (Running progress) = advance progress
    advance progress =
      let prior = fill (progressAnswer progress)
          err = nativeError turn <|> progressError progress
      in case nativeStatus turn of
           InProgress -> Running (progress { progressAnswer = prior, progressError = err })
           Ended status -> complete status err
             (maybe (missing status) Observed (terminalAnswer status (completingAnswer (progressAnswer progress))))
    observed (Observed result) = Just result
    observed _ = Nothing

terminalAnswer :: Terminal -> Maybe ObservedAnswer -> Maybe ObservedAnswer
terminalAnswer Completed answer = answer
terminalAnswer _ answer = do
  result@(ObservedAnswer _ item) <- answer
  guard (phaseOf item == FinalAnswer)
  pure result

data Update
  = TurnChanged !ThreadId !NativeTurn
  | AnswerCompleted !TurnKey !Answer
  | TextDelta !TurnKey !Text !Text
  | TurnError !TurnKey !Value
  | RequestPending !TurnKey !RequestId !PendingRequest
  | RequestResolved !ThreadId !RequestId
  | ThreadAttention !ThreadId ![Attention]

-- Typed projections of the versioned App Server notification and callback
-- schemas. Unknown methods and callback payloads stay outside the observer.
decodeUpdate :: JsonRpcMessage -> Maybe Update
decodeUpdate message = case message of
  JsonRpcMessageNotification n -> notificationParams n >>= parseMaybe (withObject "notification" (note (notificationMethod n)))
  JsonRpcMessageRequest r | requestMethod r `elem` turnRequests ->
    requestParams r >>= parseMaybe (withObject "server request" $ \o ->
      RequestPending <$> key o <*> pure (requestId r)
        <*> (PendingRequest (requestMethod r) <$> o .:? "itemId"))
  _ -> Nothing
  where
    key o = TurnKey <$> o .: "threadId" <*> o .: "turnId"
    note method o = case method of
      "turn/started" -> TurnChanged <$> o .: "threadId" <*> o .: "turn"
      "turn/completed" -> TurnChanged <$> o .: "threadId" <*> o .: "turn"
      "item/completed" -> AnswerCompleted <$> key o <*> (o .: "item" >>= parseAnswer)
      "item/agentMessage/delta" -> TextDelta <$> key o <*> o .: "itemId" <*> o .: "delta"
      "error" -> do
        willRetry <- o .: "willRetry"
        guard (not willRetry)
        TurnError <$> key o <*> (boundedError <$> o .: "error")
      "serverRequest/resolved" -> RequestResolved <$> o .: "threadId" <*> o .: "requestId"
      "thread/status/changed" -> ThreadAttention <$> o .: "threadId"
        <*> (o .: "status" >>= withObject "ThreadStatus" flags)
      _ -> fail "Unobserved method"
    flags o = do
      activeFlags <- o .:? "activeFlags" .!= []
      pure ([Approval | "waitingOnApproval" `elem` (activeFlags :: [Text])]
         ++ [UserInput | "waitingOnUserInput" `elem` activeFlags])
    turnRequests =
      [ "item/commandExecution/requestApproval", "item/fileChange/requestApproval"
      , "item/permissions/requestApproval", "item/tool/requestUserInput", "mcpServer/elicitation/request"
      ]

observeMessage :: Observer -> JsonRpcMessage -> STM ()
observeMessage (Observer state) message =
  case decodeUpdate message of
    Nothing -> pure ()
    Just event -> modifyTVar' state (observeEvent event)

observeEvent :: Update -> Cache -> Cache
observeEvent event cache = case event of
  TurnChanged thread turn ->
    update (TurnKey thread (nativeTurnId turn)) True (applySnapshot False turn)
  AnswerCompleted key completed -> update key False $ \view -> view { turnState = onAnswer (turnState view) completed }
  TextDelta key item text -> update key False (onProgress (\view -> view { delta = appendDelta item text (delta view) }))
  TurnError key err -> update key False (onProgress (\view -> view { progressError = Just err }))
  RequestPending key ident request -> update key False $ onProgress $ \view ->
    view { requests = take 16 ((ident, request) : filter ((/= ident) . fst) (requests view)) }
  RequestResolved thread ident ->
    let resolve = onProgress (\view -> view { requests = filter ((/= ident) . fst) (requests view) })
        matching key f value = if owner key == thread then f value else value
        resolveEntry entry = entry { entryView = resolve (entryView entry) }
    in cache { early = Map.mapWithKey (\key -> matching key resolve) (early cache)
             , active = Map.mapWithKey (\key -> matching key resolveEntry) (active cache) }
  ThreadAttention thread flags
    | trackedThread thread cache -> cache { signals = Map.alter (Just . putFlags) thread (signals cache) }
    | otherwise -> cache
    where
      putFlags (Just (ThreadSignal turn _)) = ThreadSignal turn flags
      putFlags Nothing = ThreadSignal Nothing flags
  where
    update key lifecycle f =
      let apply view = (f view) { nativeEventsSeen = True }
          scoped view = if lifecycle then scopeTo True key view cache else cache
      in case Map.lookup key (active cache) of
           Just entry ->
             let next = apply (entryView entry)
             in saveEntry key (entry { entryView = next }) (scoped next)
           Nothing -> case Map.lookup key (finished cache) of
             Just previous -> case turnState (apply (cachedView previous)) of
               Finished terminal -> saveFinished key True terminal cache
               _ -> cache
             Nothing | Map.member (owner key) (submissions cache)
                       && (Map.member key (early cache) || Map.size (early cache) < activeLimit) ->
               let next = apply (Map.findWithDefault emptyView key (early cache))
               in (scoped next) { early = Map.insert key next (early cache) }
             _ -> cache
    onAnswer (Finished (FinishedTurn status availability err)) completed =
      let prior = case availability of Observed answer -> Just answer; _ -> Nothing
      in Finished (FinishedTurn status (maybe availability Observed (terminalAnswer status (mergeAnswer RealtimeItem prior completed))) err)
    onAnswer (Unconfirmed progress) completed = Unconfirmed (recordAnswer completed progress)
    onAnswer (Running progress) completed = Running (recordAnswer completed progress)
    recordAnswer completed progress = progress
      { progressAnswer = mergeAnswer RealtimeItem (progressAnswer progress) completed, delta = Nothing }

onProgress :: (Progress -> Progress) -> TurnView -> TurnView
onProgress f view = view { turnState = case turnState view of
  Unconfirmed progress -> Unconfirmed (f progress)
  Running progress -> Running (f progress)
  terminal -> terminal }

appendDelta :: Text -> Text -> Maybe Delta -> Maybe Delta
appendDelta item text prior
  | T.null text = prior
  | otherwise =
      let (size, chunks) = case prior of
            Just (Delta old n buffered) | item == old -> (n, buffered)
            _ -> (0, Seq.empty)
          chunk = T.copy (T.take (16384 - size) text)
      in Just (Delta item (size + T.length chunk) (if T.null chunk then chunks else chunks Seq.|> chunk))

progressOf :: TurnView -> Maybe Progress
progressOf view = case turnState view of
  Unconfirmed progress -> Just progress
  Running progress -> Just progress
  Finished _ -> Nothing

blocked :: TurnView -> Bool
blocked view = case progressOf view of
  Just progress -> not (null (attention progress) && null (requests progress))
  Nothing -> False

observationReady :: TurnView -> Maybe WaitOutcome
observationReady view
  | needsAnswer view = Nothing
  | isFinished view = Just FinishedWaiting
  | blocked view = Just NeedsAttention
  | otherwise = Nothing

hasStatus :: TurnView -> Bool
hasStatus view = case turnState view of Unconfirmed _ -> False; _ -> True

isFinished :: TurnView -> Bool
isFinished view = case turnState view of Finished _ -> True; _ -> False

finalAnswerOf :: TurnView -> Maybe ObservedAnswer
finalAnswerOf view = case turnState view of
  Finished (FinishedTurn _ (Observed answer) _) -> Just answer
  _ -> Nothing

hasAnswer, hasRealtimeAnswer :: TurnView -> Bool
hasAnswer = maybe False (const True) . finalAnswerOf
hasRealtimeAnswer view = case finalAnswerOf view of
  Just (ObservedAnswer RealtimeItem _) -> True
  _ -> False

needsAnswer :: TurnView -> Bool
needsAnswer view = case turnState view of
  Finished (FinishedTurn _ PendingAnswer _) -> True
  _ -> False

data WaitOutcome = Snapshot | FinishedWaiting | NeedsAttention | WaitTimedOut | ObservationLost | CapacityReached
  deriving (Eq, Show)
data Observation = Observing | Lost deriving (Eq)

renderTurn :: TurnKey -> WaitOutcome -> Observation -> Maybe TurnView -> Maybe Text -> Value
renderTurn (TurnKey thread turn) outcome observation current diagnostic = object
  [ "threadId" .= thread, "turnId" .= turn
  , "status" .= maybe ("unknown" :: Text) (statusText . turnState) current
  , "terminal" .= maybe False isFinished current
  , "waitOutcome" .= outcomeText
  , "observation" .= (if observation == Observing then "observing" else "lost" :: Text)
  , "error" .= (getError =<< current)
  , "answerAvailability" .= availabilityText
  , "finalMessage" .= final
  , "finalMessageSource" .= source
  , "finalMessageTruncated" .= maybe False (\(Answer _ _ _ truncated) -> truncated) finalAnswer
  , "partialMessage" .= (partial =<< liveView)
  , "pendingRequests" .= maybe [] (map requestJSON . requests) (progressOf =<< liveView)
  , "threadAttention" .= maybe [] (map attentionText . attention) (progressOf =<< liveView)
  , "action" .= (if maybe False blocked liveView then Just ("Open this thread in an official Codex client to respond." :: Text) else Nothing)
  , "diagnostic" .= diagnostic
  ]
  where
    liveView = if observation == Observing then current else Nothing
    getError view = case turnState view of
      Finished (FinishedTurn _ _ err) -> err
      _ -> progressError =<< progressOf view
    statusText (Unconfirmed _) = "unknown"
    statusText (Running _) = "inProgress"
    statusText (Finished (FinishedTurn Completed _ _)) = "completed"
    statusText (Finished (FinishedTurn Failed _ _)) = "failed"
    statusText (Finished (FinishedTurn Interrupted _ _)) = "interrupted"
    outcomeText :: Text
    outcomeText = case outcome of
      Snapshot -> "snapshot"
      FinishedWaiting -> "terminal"
      NeedsAttention -> "needsAttention"
      WaitTimedOut -> "timedOut"
      ObservationLost -> "observationLost"
      CapacityReached -> "capacityReached"
    availability = case turnState <$> current of
      Just (Finished (FinishedTurn _ choice _)) -> choice
      _ -> PendingAnswer
    availabilityText = case availability of
      Observed _ -> "observed" :: Text
      NoAnswer -> "noAnswer"
      PendingAnswer | observation == Observing -> "notYetObserved"
      _ -> "unavailable"
    finalAnswer = (\(ObservedAnswer _ item) -> item) <$> (finalAnswerOf =<< current)
    final = (\(Answer _ _ content _) -> content) <$> finalAnswer
    source = (\item -> case phaseOf item of
      FinalAnswer -> "finalAnswer" :: Text
      Unclassified -> "lastUnclassifiedMessage") <$> finalAnswer
    partial view = do
      progress <- progressOf view
      (\(Delta _ _ chunks) -> T.concat (Foldable.toList chunks)) <$> delta progress
        <|> (\(ObservedAnswer _ (Answer _ _ content _)) -> content) <$> progressAnswer progress
    requestJSON (ident, PendingRequest method item) =
      object ["requestId" .= ident, "method" .= method, "itemId" .= item]
    attentionText Approval = "waitingOnApproval" :: Text
    attentionText UserInput = "waitingOnUserInput"
