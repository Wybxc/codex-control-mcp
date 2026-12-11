{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

module TurnObserver
  ( ThreadId, TurnId, TurnKey (..), NativeTurn, nativeTurnId, parseStartedTurn, parseCreatedThread
  , Observer, TurnView, Knowledge, emptyKnowledge, knowledgeOf, mergeKnowledge, newObserver
  , watchSubmission, watchTurn, readTurn, acknowledgeTurn, mergeSnapshot, observeMessage
  , observationReady, hasStatus, isFinished, nativeEventsSeen, needsAnswer
  , renderTurn, WaitOutcome (..), Observation (..)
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
import Data.Maybe (isJust)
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
data Status = Unknown | InProgress | Ended !Terminal deriving (Eq)
data Phase = Unclassified | FinalAnswer deriving (Eq, Ord)
data Answer = Answer !Text !Phase !Text !Bool

data Source = TerminalPayload | FullHistory | RealtimeItem deriving (Eq, Ord)
data Evidence = NoEvidence | NoFinalInHistory | AnswerEvidence !Source !Answer
data Knowledge = Knowledge !Status !(Maybe Value) !Evidence

emptyKnowledge :: Knowledge
emptyKnowledge = Knowledge Unknown Nothing NoEvidence

data NativeTurn = NativeTurn
  { nativeTurnId :: !TurnId
  , nativeFacts :: !Knowledge
  }

instance FromJSON NativeTurn where
  parseJSON = withObject "App Server Turn" $ \o -> do
    status <- o .: "status" >>= \label -> case (label :: Text) of
      "inProgress" -> pure InProgress
      "completed" -> pure (Ended Completed)
      "failed" -> pure (Ended Failed)
      "interrupted" -> pure (Ended Interrupted)
      _ -> fail "Unknown turn status"
    items <- o .:? "items"
    itemView <- o .:? "itemsView"
    err <- fmap boundedError <$> o .:? "error"
    ident <- o .: "id"
    let evidence = case status of
          Ended terminal -> answerEvidence terminal (itemView == Just ("full" :: Text)) items
          _ -> NoEvidence
    pure (NativeTurn ident (Knowledge status err evidence))

-- Explicit full items and a decidable classification are both required to
-- establish absence. A terminal notification normally has summary items or
-- no loaded items. A running snapshot carries no final-answer evidence.
answerEvidence :: Terminal -> Bool -> Maybe [Value] -> Evidence
answerEvidence status full items =
  case Foldable.foldl' inspect (True, Nothing) (maybe [] id items) of
    (known, Just answer) -> AnswerEvidence (if full && known then FullHistory else TerminalPayload) answer
    (True, Nothing) | full && isJust items -> NoFinalInHistory
    _ -> NoEvidence
  where
    inspect (known, best) value = case parseMaybe classifyItem value of
      Nothing -> (False, best)
      Just Nothing -> (known, best)
      Just (Just answer)
        | status /= Completed && phaseOf answer == Unclassified -> (False, best)
        | maybe False ((> phaseOf answer) . phaseOf) best -> (known, best)
        | otherwise -> (known, Just answer)

classifyItem :: Value -> Parser (Maybe Answer)
classifyItem = withObject "App Server ThreadItem" $ \o -> do
  kind <- o .: "type"
  case (kind :: Text) of
    "agentMessage" -> do
      phase <- o .:? "phase"
      case (phase :: Maybe Text) of
        Just "commentary" -> pure Nothing
        Just "partial_answer" -> pure Nothing
        Just "final_answer" -> Just <$> parseAnswer FinalAnswer o
        Nothing -> Just <$> parseAnswer Unclassified o
        _ -> fail "Unknown agent message phase"
    _ | kind `elem` nonAnswers -> pure Nothing
      | otherwise -> fail "Unknown thread item type"
  where
    nonAnswers =
      [ "userMessage", "hookPrompt", "functionCallOutput", "plan", "reasoning", "commandExecution"
      , "fileChange", "mcpToolCall", "dynamicToolCall", "collabAgentToolCall", "subAgentActivity"
      , "webSearch", "imageView", "sleep", "imageGeneration", "enteredReviewMode"
      , "exitedReviewMode", "contextCompaction"
      ]
    parseAnswer phase o = do
      ident <- o .: "id"
      text <- o .: "text"
      let (prefix, trailing) = T.splitAt 65536 text
      pure (Answer ident phase (T.copy prefix) (not (T.null trailing)))

phaseOf :: Answer -> Phase
phaseOf (Answer _ phase _ _) = phase

boundedError :: Value -> Value
boundedError value
  | BL.length (BL.take 16385 (encode value)) <= 16384 = value
  | otherwise = object ["message" .= String "Codex returned an error larger than the observation limit."]

parseStartedTurn :: Value -> Maybe NativeTurn
parseStartedTurn = parseMaybe (withObject "TurnStartResponse" (.: "turn"))

parseCreatedThread :: Value -> Maybe ThreadId
parseCreatedThread = parseMaybe (withObject "ThreadStartResponse" $ \o ->
  o .: "thread" >>= withObject "Thread" (.: "id"))

mergeKnowledge :: Knowledge -> Knowledge -> Knowledge
mergeKnowledge = mergeFacts False

-- Only complete items on the same wire are chronologically comparable.
-- Across generations an equally strong conflicting answer is left intact.
mergeFacts :: Bool -> Knowledge -> Knowledge -> Knowledge
mergeFacts sameWire (Knowledge prior priorError priorAnswer) (Knowledge next nextError nextAnswer) =
  Knowledge status err (choose priorAnswer nextAnswer)
  where
    status = case (prior, next) of
      (Ended _, _) -> prior
      (_, Unknown) -> prior
      _ -> next
    err = case (prior, next) of
      (Ended old, Ended new) | old /= new -> priorError
      (Ended _, _) -> priorError <|> nextError
      (_, Ended _) -> nextError <|> priorError
      _ -> priorError <|> nextError
    choose NoEvidence incoming = incoming
    choose NoFinalInHistory incoming@(AnswerEvidence _ _) = incoming
    choose old@(AnswerEvidence source1 item1) incoming@(AnswerEvidence source2 item2)
      | source1 == RealtimeItem && source2 /= RealtimeItem =
          if ident item1 == ident item2 && phaseOf item2 > phaseOf item1
            then AnswerEvidence RealtimeItem (promote item1 (phaseOf item2))
            else old
      | (phaseOf item2, source2) > (phaseOf item1, source1) = incoming
      | sameWire && source1 == RealtimeItem && source2 == RealtimeItem
          && phaseOf item1 == phaseOf item2 && ident item1 /= ident item2 = incoming
      | otherwise = old
    choose old _ = old
    ident (Answer key _ _ _) = key
    promote (Answer key _ content truncated) phase = Answer key phase content truncated

data Delta = Delta !Text !Int !(Seq.Seq Text)
data Attention = Approval | UserInput deriving (Eq)
data PendingRequest = PendingRequest !Text !(Maybe Text)
data Signals = Signals
  { hasEvents :: !Bool
  , delta :: !(Maybe Delta)
  , requests :: ![(RequestId, PendingRequest)]
  , attention :: ![Attention]
  }
data TurnView = TurnView !Knowledge !Signals

emptySignals :: Signals
emptySignals = Signals False Nothing [] []

emptyView :: TurnView
emptyView = TurnView emptyKnowledge emptySignals

knowledgeOf :: TurnView -> Knowledge
knowledgeOf (TurnView knowledge _) = knowledge

nativeEventsSeen :: TurnView -> Bool
nativeEventsSeen (TurnView _ signals) = hasEvents signals

data Holding = Retained | Buffered deriving (Eq)
data Entry = Entry
  { holding :: !Holding
  , waiters :: !Int
  , touched :: !Integer
  , view :: !TurnView
  }
data ThreadScope = ThreadScope { starting :: !Int, target :: !(Maybe TurnId), flags :: ![Attention] }
data Store = Store
  { entries :: !(Map.Map TurnKey Entry)
  , scopes :: !(Map.Map ThreadId ThreadScope)
  , clock :: !Integer
  }
newtype Observer = Observer (TVar Store)
data Submission = Submission !Observer !ThreadId !(TVar Bool)

-- Each reservation pays for one possible buffered key. A waiter on that
-- same key shares its slot. Other observations are reclaimable on demand.
capacity :: Int
capacity = 192

newObserver :: STM Observer
newObserver = Observer <$> newTVar (Store Map.empty Map.empty 0)

owner :: TurnKey -> ThreadId
owner (TurnKey thread _) = thread

scope :: ThreadId -> Store -> ThreadScope
scope thread = Map.findWithDefault (ThreadScope 0 Nothing []) thread . scopes

entryOrEmpty :: TurnKey -> Store -> Entry
entryOrEmpty key = Map.findWithDefault (Entry Retained 0 0 emptyView) key . entries

protected :: Entry -> Bool
protected slot = holding slot == Buffered || waiters slot > 0

reservedSlots :: Store -> Int
reservedSlots store = sum (Map.map starting (scopes store))
  + Map.size (Map.filter (\slot -> holding slot == Retained && waiters slot > 0) (entries store))

-- A real answer or a confirmed inability to return one is cheap to forget.
-- Live and unresolved terminal observations survive finished-result pressure.
evictionRank :: Entry -> (Int, Integer)
evictionRank slot = (priority, touched slot)
  where
    knowledge = knowledgeOf (view slot)
    priority | needsAnswer knowledge = 2
             | isFinished knowledge = 0
             | otherwise = 1

putEntry :: TurnKey -> Entry -> Store -> Store
putEntry key slot store
  | Map.member key previous || Map.size previous < capacity = save previous
  | otherwise = case Map.foldlWithKey' candidate Nothing previous of
      Just (_, obsolete) -> pruneScope (owner obsolete) (save (Map.delete obsolete previous))
      Nothing -> store
  where
    previous = entries store
    stamp = clock store + 1
    save table = store { entries = Map.insert key (slot { touched = stamp }) table, clock = stamp }
    candidate best k e
      | protected e = best
      | otherwise = let ranked = (evictionRank e, k) in Just (maybe ranked (min ranked) best)

-- Scopes for retained turn keys are bounded by the same table. Scopes with
-- a submission may outlive an eviction until the reservation is released.
pruneScope :: ThreadId -> Store -> Store
pruneScope thread store
  | starting (scope thread store) > 0 = store
  | maybe False ((== thread) . owner . fst) (Map.lookupGE (TurnKey thread (TurnId "")) (entries store)) = store
  | otherwise = store { scopes = Map.delete thread (scopes store) }

setScope :: ThreadId -> ThreadScope -> Store -> Store
setScope thread value store = store { scopes = Map.insert thread value (scopes store) }

watchSubmission :: Observer -> ThreadId -> (Submission -> IO a) -> IO (Maybe a)
watchSubmission observer@(Observer state) thread run = mask $ \restore -> do
  ticket <- atomically $ do
    store <- readTVar state
    if reservedSlots store >= capacity then pure Nothing else do
      let previous = scope thread store
          priorFlags = if starting previous == 0 && target previous == Nothing then [] else flags previous
      writeTVar state (setScope thread (previous { starting = starting previous + 1, flags = priorFlags }) store)
      Just . Submission observer thread <$> newTVar True
  traverse (\submission -> restore (run submission) `finally` atomically (releaseSubmission submission)) ticket

releaseSubmission :: Submission -> STM ()
releaseSubmission (Submission (Observer state) thread reserved) = do
  held <- readTVar reserved
  when held $ do
    writeTVar reserved False
    modifyTVar' state (pruneScope thread . releaseSlot thread)

releaseSlot :: ThreadId -> Store -> Store
releaseSlot thread store =
  let previous = scope thread store
      next = previous { starting = starting previous - 1 }
      buffered = bufferedEntries thread store
      -- One released reservation can leave at most one excess buffered key.
      table = if Map.size buffered > starting next
        then maybe (entries store) (\(key, _) -> Map.adjust (\e -> e { holding = Retained }) key (entries store))
          (Map.lookupMin buffered)
        else entries store
  in setScope thread next (store { entries = table })

acknowledgeTurn :: Submission -> NativeTurn -> STM Knowledge
acknowledgeTurn (Submission (Observer state) thread reserved) native = do
  store <- readTVar state
  held <- readTVar reserved
  when held (writeTVar reserved False)
  let key = TurnKey thread (nativeTurnId native)
      previous = entryOrEmpty key store
      updated = addFacts False (notificationFacts native) (view previous)
      converted = store { entries = Map.adjust (\e -> e { holding = Retained }) key (entries store) }
      released = if held then releaseSlot thread converted else converted
      saved = putEntry key (previous { holding = Retained, view = updated }) released
  writeTVar state (pruneScope thread (bindScope False key (knowledgeOf updated) saved))
  pure (knowledgeOf updated)

notificationFacts :: NativeTurn -> Knowledge
notificationFacts native = case nativeFacts native of
  Knowledge status err NoFinalInHistory -> Knowledge status err NoEvidence
  Knowledge status err (AnswerEvidence FullHistory answer) -> Knowledge status err (AnswerEvidence TerminalPayload answer)
  facts -> facts

watchTurn :: Observer -> TurnKey -> IO a -> IO (Maybe a)
watchTurn (Observer state) key run = mask $ \restore -> do
  admitted <- atomically $ do
    store <- readTVar state
    let previous = entryOrEmpty key store
    if protected previous || reservedSlots store < capacity
      then do
        let pinned = putEntry key (previous { waiters = waiters previous + 1 }) store
        writeTVar state pinned
        pure (Map.member key (entries pinned))
      else pure False
  if admitted then Just <$> (restore run `finally` atomically unpin) else pure Nothing
  where
    unpin = modifyTVar' state $ \store -> store
      { entries = Map.adjust (\e -> e { waiters = waiters e - 1 }) key (entries store) }

readTurn :: Observer -> TurnKey -> STM (Maybe TurnView)
readTurn (Observer state) key@(TurnKey thread turn) = do
  store <- readTVar state
  let current = scope thread store
      threadFlags = [flag | target current == Just turn, flag <- flags current]
  pure $ do
    TurnView knowledge signals <- view <$> Map.lookup key (entries store)
    pure (TurnView knowledge (signals { attention = threadFlags }))

mergeSnapshot :: Observer -> TurnKey -> NativeTurn -> STM ()
mergeSnapshot (Observer state) key@(TurnKey _ ident) native =
  when (nativeTurnId native == ident) $ modifyTVar' state $ \store ->
    let updated = updateKnown key (addFacts False (nativeFacts native)) store
    in case Map.lookup key (entries updated) of
         Just e | isFinished (knowledgeOf (view e)) -> bindScope False key (knowledgeOf (view e)) updated
         _ -> updated

updateKnown :: TurnKey -> (TurnView -> TurnView) -> Store -> Store
updateKnown key apply store =
  case Map.lookup key (entries store) of
    Nothing -> store
    Just previous -> putEntry key (previous { view = apply (view previous) }) store

bindScope :: Bool -> TurnKey -> Knowledge -> Store -> Store
bindScope fromEvent (TurnKey thread turn) knowledge store
  | isFinished knowledge && target previous == Just turn = setScope thread (previous { target = Nothing, flags = [] }) store
  | hasStatus knowledge && not (isFinished knowledge) =
      case target previous of
        Nothing -> setScope thread (previous { target = Just turn }) store
        Just other | other /= turn && fromEvent -> setScope thread (previous { target = Just turn, flags = [] }) store
        _ -> store
  | otherwise = store
  where previous = scope thread store

addFacts :: Bool -> Knowledge -> TurnView -> TurnView
addFacts onWire incoming (TurnView prior signals) =
  let known = mergeFacts onWire prior incoming
  in TurnView known (if isFinished known then emptySignals { hasEvents = hasEvents signals } else signals)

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
      "item/completed" -> do
        ident <- key o
        answer <- o .: "item" >>= classifyItem >>= maybe (fail "Non-answer item") pure
        pure (AnswerCompleted ident answer)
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
  Foldable.for_ (decodeUpdate message) (modifyTVar' state . observeEvent)

observeEvent :: Update -> Store -> Store
observeEvent event store = case event of
  TurnChanged thread native ->
    let key = TurnKey thread (nativeTurnId native)
        updated = update key (addFacts False (notificationFacts native))
    in maybe updated (\e -> bindScope True key (knowledgeOf (view e)) updated) (Map.lookup key (entries updated))
  AnswerCompleted key answer -> update key (addFacts True (Knowledge Unknown Nothing (AnswerEvidence RealtimeItem answer)))
  TextDelta key item text -> update key (onSignals (\s -> s { delta = appendDelta item text (delta s) }))
  TurnError key err -> update key (addFacts False (Knowledge Unknown (Just err) NoEvidence))
  RequestPending key ident request -> update key $ onSignals $ \s ->
    s { requests = take 16 ((ident, request) : filter ((/= ident) . fst) (requests s)) }
  RequestResolved thread ident -> store { entries = Map.mapWithKey clear (entries store) }
    where
      clear key entry
        | owner key == thread = entry { view = onSignals (\s -> s { requests = filter ((/= ident) . fst) (requests s) }) (view entry) }
        | otherwise = entry
  ThreadAttention thread newFlags
    | Map.member thread (scopes store) -> setScope thread ((scope thread store) { flags = newFlags }) store
    | otherwise -> store
  where
    mark (TurnView known s) = TurnView known (s { hasEvents = True })
    update key apply = case Map.lookup key (entries store) of
      Just _ -> updateKnown key (mark . apply) store
      Nothing
        | starting (scope (owner key) store) > bufferedFor (owner key) ->
            putEntry key (Entry Buffered 0 0 (mark (apply emptyView))) store
        | otherwise -> store
    bufferedFor thread = Map.size (bufferedEntries thread store)

bufferedEntries :: ThreadId -> Store -> Map.Map TurnKey Entry
bufferedEntries thread = Map.filterWithKey (\key slot -> owner key == thread && holding slot == Buffered) . entries

onSignals :: (Signals -> Signals) -> TurnView -> TurnView
onSignals f (TurnView known s)
  | isFinished known = TurnView known s
  | otherwise = TurnView known (f s)

appendDelta :: Text -> Text -> Maybe Delta -> Maybe Delta
appendDelta item text prior
  | T.null text = prior
  | otherwise =
      let (size, chunks) = case prior of
            Just (Delta old n buffered) | item == old -> (n, buffered)
            _ -> (0, Seq.empty)
          chunk = T.copy (T.take (16384 - size) text)
      in Just (Delta item (size + T.length chunk) (if T.null chunk then chunks else chunks Seq.|> chunk))

hasStatus :: Knowledge -> Bool
hasStatus (Knowledge status _ _) = status /= Unknown

isFinished :: Knowledge -> Bool
isFinished (Knowledge (Ended _) _ _) = True
isFinished _ = False

needsAnswer :: Knowledge -> Bool
needsAnswer (Knowledge (Ended Completed) _ NoEvidence) = True
needsAnswer _ = False

data WaitOutcome = Snapshot | FinishedWaiting | NeedsAttention | WaitTimedOut | ObservationLost | CapacityReached
  deriving (Eq, Show)
data Observation = Observing | Lost deriving (Eq)

liveSignals :: Knowledge -> Maybe TurnView -> Signals
liveSignals knowledge (Just (TurnView _ signals)) | not (isFinished knowledge) = signals
liveSignals _ _ = emptySignals

blocked :: Signals -> Bool
blocked signals = not (null (attention signals) && null (requests signals))

observationReady :: Knowledge -> Maybe TurnView -> Maybe WaitOutcome
observationReady knowledge current
  | needsAnswer knowledge = Nothing
  | isFinished knowledge = Just FinishedWaiting
  | blocked (liveSignals knowledge current) = Just NeedsAttention
  | otherwise = Nothing

renderTurn :: TurnKey -> WaitOutcome -> Observation -> Knowledge -> Maybe TurnView -> Maybe Text -> Value
renderTurn (TurnKey thread turn) outcome observation knowledge@(Knowledge status err evidence) current diagnostic = object
  [ "threadId" .= thread, "turnId" .= turn, "status" .= statusText, "terminal" .= isFinished knowledge
  , "waitOutcome" .= outcomeText, "observation" .= (if observation == Observing then "observing" else "lost" :: Text)
  , "error" .= err, "answerAvailability" .= availabilityText, "finalMessage" .= final
  , "finalMessageSource" .= source
  , "finalMessageTruncated" .= maybe False (\(Answer _ _ _ truncated) -> truncated) finalAnswer
  , "partialMessage" .= partial
  , "pendingRequests" .= map requestJSON (requests signals)
  , "threadAttention" .= map attentionText (attention signals)
  , "action" .= (if blocked signals then Just ("Open this thread in an official Codex client to respond." :: Text) else Nothing)
  , "diagnostic" .= diagnostic
  ]
  where
    signals = liveSignals knowledge (if observation == Observing then current else Nothing)
    statusText :: Text
    statusText = case status of
      Unknown -> "unknown"
      InProgress -> "inProgress"
      Ended Completed -> "completed"
      Ended Failed -> "failed"
      Ended Interrupted -> "interrupted"
    outcomeText :: Text
    outcomeText = case outcome of
      Snapshot -> "snapshot"
      FinishedWaiting -> "terminal"
      NeedsAttention -> "needsAttention"
      WaitTimedOut -> "timedOut"
      ObservationLost -> "observationLost"
      CapacityReached -> "capacityReached"
    availabilityText :: Text
    availabilityText
      | isJust finalAnswer = "observed"
      | isFinished knowledge, NoFinalInHistory <- evidence = "noAnswer"
      | observation == Observing, not (isFinished knowledge) || needsAnswer knowledge = "notYetObserved"
      | otherwise = "unavailable"
    answer = case evidence of AnswerEvidence _ item -> Just item; _ -> Nothing
    finalAnswer = do
      item <- answer
      Ended terminal <- pure status
      guard (terminal == Completed || phaseOf item == FinalAnswer)
      pure item
    final = (\(Answer _ _ content _) -> content) <$> finalAnswer
    source = (\item -> case phaseOf item of
      FinalAnswer -> "finalAnswer" :: Text
      Unclassified -> "lastUnclassifiedMessage") <$> finalAnswer
    partial = (\(Delta _ _ chunks) -> T.concat (Foldable.toList chunks)) <$> delta signals
      <|> (do
        guard (observation == Observing && not (isFinished knowledge))
        TurnView (Knowledge _ _ (AnswerEvidence RealtimeItem (Answer _ _ content _))) _ <- current
        pure content)
    requestJSON (ident, PendingRequest method item) = object ["requestId" .= ident, "method" .= method, "itemId" .= item]
    attentionText Approval = "waitingOnApproval" :: Text
    attentionText UserInput = "waitingOnUserInput"
