{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

module TurnObserver
  ( ThreadId, TurnId, TurnKey (..), NativeTurn, nativeTurnId, parseStartedTurn, parseCreatedThread
  , Observer, TurnView, newObserver, watchSubmission, rememberTurn, watchTurn, readTurn
  , observeMessage, observationReady, hasStatus, nativeEventsSeen, needsHistory, renderTurn, WaitOutcome (..)
  ) where

import Control.Applicative ((<|>))
import Control.Concurrent.STM
import Control.Exception (bracket_)
import Control.Monad (guard)
import Data.Aeson
import Data.Aeson.Types (Parser, parseMaybe)
import Data.Foldable (asum)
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
data Status = InProgress | Finished !Terminal deriving (Eq)
data Phase = Unclassified | FinalAnswer deriving (Eq, Ord)

-- Keep only answer text and bounded, coalesced progress. Full items take
-- precedence over deltas; explicit final answers outrank unphased messages.
data Answer = Answer !Phase !Text !Bool
data Delta = Delta !Text !Int !(Seq.Seq Text)
data Attention = Approval | UserInput deriving (Eq, Ord)
data PendingRequest = PendingRequest !Text !(Maybe Text)

data NativeTurn = NativeTurn
  { nativeTurnId :: !TurnId
  , nativeStatus :: !Status
  , nativeError :: !(Maybe Value)
  , nativeAnswer :: !(Maybe Answer)
  }

instance FromJSON NativeTurn where
  parseJSON = withObject "App Server Turn" $ \o -> do
    status <- o .: "status" >>= \caseStatus -> case (caseStatus :: Text) of
      "inProgress" -> pure InProgress
      "completed" -> pure (Finished Completed)
      "failed" -> pure (Finished Failed)
      "interrupted" -> pure (Finished Interrupted)
      _ -> fail "Unknown turn status"
    items <- o .: "items"
    NativeTurn <$> o .: "id" <*> pure status <*> o .:? "error"
      <*> pure (foldl' prefer Nothing (map (parseMaybe parseAnswer) items))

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
  let (prefix, remainder) = T.splitAt 262144 text
  pure (Answer answerPhase (T.copy prefix) (not (T.null remainder)))

prefer :: Maybe Answer -> Maybe Answer -> Maybe Answer
prefer old Nothing = old
prefer (Just prior@(Answer a _ _)) (Just next@(Answer b _ _))
  | a > b = Just prior
  | otherwise = Just next
prefer Nothing next = next

parseStartedTurn :: Value -> Maybe NativeTurn
parseStartedTurn = parseMaybe (withObject "TurnStartResponse" (.: "turn"))

parseCreatedThread :: Value -> Maybe ThreadId
parseCreatedThread = parseMaybe (withObject "ThreadStartResponse" $ \o ->
  o .: "thread" >>= withObject "Thread" (.: "id"))

data TurnView = TurnView
  { execution :: !(Maybe (Status, Maybe Value))
  , answer :: !(Maybe Answer)
  , delta :: !(Maybe Delta)
  , requests :: ![(RequestId, PendingRequest)]
  , attention :: ![Attention]
  , nativeEventsSeen :: !Bool
  }

data Cache = Cache
  { submissions :: !(Map.Map ThreadId Int)
  , turns :: !(Map.Map TurnKey (Integer, TurnView))
  , sequenceNumber :: !Integer
  }
newtype Observer = Observer (TVar Cache)

newObserver :: STM Observer
newObserver = Observer <$> newTVar (Cache Map.empty Map.empty 0)

emptyView :: TurnView
emptyView = TurnView Nothing Nothing Nothing [] [] False

watchSubmission :: Observer -> ThreadId -> IO a -> IO a
watchSubmission (Observer state) thread =
  bracket_ (atomically (adjust (Map.insertWith (+) thread 1)))
           (atomically (adjust (Map.update (\n -> if n == 1 then Nothing else Just (n - 1)) thread)))
  where
    adjust f = modifyTVar' state (\cache -> cache { submissions = f (submissions cache) })

watchTurn :: Observer -> TurnKey -> STM ()
watchTurn observer key = changeTurn observer True key id

readTurn :: Observer -> TurnKey -> STM (Maybe TurnView)
readTurn (Observer state) key = fmap snd . Map.lookup key . turns <$> readTVar state

rememberTurn :: Observer -> ThreadId -> NativeTurn -> STM ()
rememberTurn observer thread turn =
  changeTurn observer True (TurnKey thread (nativeTurnId turn)) (mergeTurn turn)

changeTurn :: Observer -> Bool -> TurnKey -> (TurnView -> TurnView) -> STM ()
changeTurn (Observer state) admitNew key@(TurnKey thread _) update = do
  cache <- readTVar state
  let entries = turns cache
      previous = Map.lookup key entries
  if admitNew || Map.member thread (submissions cache) || isJust previous
    then do
      let clock = sequenceNumber cache + 1
          updated = Map.insert key (clock, update (maybe emptyView snd previous)) entries
          -- A turn touched by an update stays recent. Idle and terminal
          -- observations share a bounded cache for the current connection.
          oldest = Map.foldlWithKey' (\best k (stamp, _) -> min best (stamp, k)) (clock, key) updated
          bounded = if Map.size updated > 128 then Map.delete (snd oldest) updated else updated
      writeTVar state (cache { turns = bounded, sequenceNumber = clock })
    else pure ()

terminal :: TurnView -> Bool
terminal view = case execution view of
  Just (Finished _, _) -> True
  _ -> False

mergeTurn :: NativeTurn -> TurnView -> TurnView
mergeTurn turn view
  | terminal view && nativeStatus turn == InProgress = view
  | terminal view = view { answer = prefer (answer view) (nativeAnswer turn) }
  | otherwise = case nativeStatus turn of
      InProgress -> merged
      Finished _ -> merged { requests = [], attention = [], delta = Nothing }
  where
    merged = view
      { execution = Just (nativeStatus turn, nativeError turn <|> (snd =<< execution view))
      , answer = prefer (answer view) (nativeAnswer turn)
      }

data Update
  = TurnChanged !ThreadId !NativeTurn
  | AnswerCompleted !TurnKey !Answer
  | TextDelta !TurnKey !Text !Text
  | TurnError !TurnKey !Value
  | RequestPending !TurnKey !RequestId !PendingRequest
  | RequestResolved !ThreadId !RequestId
  | ThreadAttention !ThreadId ![Attention]

-- A typed projection of the v2 ServerNotification and ServerRequest schemas.
-- Unrelated methods, future variants and callback payloads do not enter the cache.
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
        TurnError <$> key o <*> o .: "error"
      "serverRequest/resolved" -> RequestResolved <$> o .: "threadId" <*> o .: "requestId"
      "thread/status/changed" -> ThreadAttention <$> o .: "threadId"
        <*> (o .: "status" >>= withObject "ThreadStatus" flags)
      _ -> fail "Unobserved method"
    flags o = do
      active <- o .:? "activeFlags" .!= []
      pure ([Approval | "waitingOnApproval" `elem` (active :: [Text])]
         ++ [UserInput | "waitingOnUserInput" `elem` active])
    turnRequests =
      [ "item/commandExecution/requestApproval", "item/fileChange/requestApproval"
      , "item/permissions/requestApproval", "item/tool/requestUserInput", "mcpServer/elicitation/request"
      ]

observeMessage :: Observer -> JsonRpcMessage -> STM ()
observeMessage observer@(Observer state) message = case decodeUpdate message of
  Just (TurnChanged thread turn) ->
    changeTurn observer False (TurnKey thread (nativeTurnId turn)) (seen . mergeTurn turn)
  Just (AnswerCompleted key completed) -> changeTurn observer False key $ \view ->
    seen (view { answer = prefer (answer view) (Just completed), delta = Nothing })
  Just (TextDelta key item text) -> update key $ \view -> view { delta = appendDelta item text (delta view) }
  Just (TurnError key err) -> update key $ \view -> view { execution = Just (InProgress, Just err) }
  Just (RequestPending key ident request) -> update key $ \view ->
    view { requests = take 16 ((ident, request) : filter ((/= ident) . fst) (requests view)) }
  Just (RequestResolved thread ident) -> onThread thread $ \view -> view { requests = filter ((/= ident) . fst) (requests view) }
  Just (ThreadAttention thread flags) -> onThread thread $ \view ->
    case execution view of
      Just (InProgress, _) -> view { attention = flags }
      _ -> view
  Nothing -> pure ()
  where
    active f view = if terminal view then view else f view
    seen view = view { nativeEventsSeen = True }
    update key f = changeTurn observer False key (seen . active f)
    onThread thread f = modifyTVar' state $ \cache ->
      cache { turns = Map.mapWithKey (\(TurnKey owner _) (stamp, view) ->
                (stamp, if owner == thread then active f view else view)) (turns cache) }

appendDelta :: Text -> Text -> Maybe Delta -> Maybe Delta
appendDelta item text prior
  | T.null text = prior
  | otherwise =
      let (size, chunks) = case prior of
            Just (Delta old n buffered) | item == old -> (n, buffered)
            _ -> (0, Seq.empty)
          chunk = T.copy (T.take (16384 - size) text)
      in Just (Delta item (size + T.length chunk) (if T.null chunk then chunks else chunks Seq.|> chunk))

blocked :: TurnView -> Bool
blocked view = not (null (requests view) && null (attention view))

observationReady :: TurnView -> Maybe WaitOutcome
observationReady view
  | terminal view = Just FinishedWaiting
  | blocked view = Just NeedsAttention
  | otherwise = Nothing

hasStatus :: TurnView -> Bool
hasStatus = isJust . execution

needsHistory :: TurnView -> Bool
needsHistory view = case execution view of
  Just (Finished Completed, _) -> not (isJust (answer view))
  _ -> False

data WaitOutcome = Snapshot | FinishedWaiting | NeedsAttention | WaitTimedOut | ObservationLost
  deriving (Eq, Show)

renderTurn :: TurnKey -> WaitOutcome -> Maybe TurnView -> Maybe Text -> Value
renderTurn (TurnKey thread turn) outcome current diagnostic = object
  [ "threadId" .= thread, "turnId" .= turn
  , "status" .= maybe ("unknown" :: Text) (statusText . fst) (execution =<< current)
  , "terminal" .= maybe False terminal current
  , "waitOutcome" .= outcomeText
  , "error" .= (snd =<< execution =<< current)
  , "finalMessage" .= final
  , "finalMessageSource" .= source
  , "finalMessageTruncated" .= maybe False (\(Answer _ _ truncated) -> truncated) reliable
  , "partialMessage" .= (partial =<< current)
  , "pendingRequests" .= maybe [] (map requestJSON . requests) current
  , "threadAttention" .= maybe [] (map attentionText . attention) current
  , "action" .= (if maybe False blocked current then Just ("Open this thread in an official Codex client to respond." :: Text) else Nothing)
  , "diagnostic" .= diagnostic
  ]
  where
    statusText InProgress = "inProgress"
    statusText (Finished Completed) = "completed"
    statusText (Finished Failed) = "failed"
    statusText (Finished Interrupted) = "interrupted"
    outcomeText :: Text
    outcomeText = case outcome of
      Snapshot -> "snapshot"
      FinishedWaiting -> "terminal"
      NeedsAttention -> "needsAttention"
      WaitTimedOut -> "timedOut"
      ObservationLost -> "observationLost"
    reliable = do
      view <- current
      guard (terminal view)
      answer view
    final = (\(Answer _ content _) -> content) <$> reliable
    source = (\(Answer phase _ _) -> case phase of
      FinalAnswer -> "finalAnswer" :: Text
      Unclassified -> "lastUnclassifiedMessage") <$> reliable
    partial view = do
      guard (not (terminal view))
      asum [ (\(Delta _ _ chunks) -> T.concat (foldr (:) [] chunks)) <$> delta view
           , (\(Answer _ content _) -> content) <$> answer view ]
    requestJSON (ident, PendingRequest method item) =
      object ["requestId" .= ident, "method" .= method, "itemId" .= item]
    attentionText Approval = "waitingOnApproval" :: Text
    attentionText UserInput = "waitingOnUserInput"
