module TurnControl
  ( waitName, waitDescription, waitInputSchema, startInputSchema
  , WaitBudget, StartTarget (..), parseStart, parseWait, waitForTurn
  ) where

import Config (Duration)
import Control.Applicative ((<|>))
import Control.Concurrent.STM
import Control.Exception (finally)
import Control.Monad (unless, when)
import Data.Aeson
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (Parser, parseEither, parseMaybe)
import Data.List (find)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import MCP.Server.JsonRpc (errorCode, errorMessage)
import Rpc
import Schema
import System.Timeout (timeout)
import TurnObserver

waitName, waitDescription :: Text
waitName = "codex_turn_wait"
waitDescription = "Wait for a Codex turn by threadId and turnId. Returns the final answer, a request for human attention, or the current state. Waiting never interrupts the turn."

newtype WaitBudget = WaitBudget Int
maxWaitMs :: Int
maxWaitMs = 15000

budgetSchema :: Int -> Value
budgetSchema fallback = object
  [ "type" .= String "integer", "minimum" .= (0 :: Int), "maximum" .= maxWaitMs
  , "default" .= fallback, "description" .= String "Observation budget in milliseconds. Zero returns a cached snapshot."
  ]

waitInputSchema :: Object
waitInputSchema = KM.fromList
  [ "type" .= String "object"
  , "properties" .= object ["threadId" .= identifier, "turnId" .= identifier, "timeoutMs" .= budgetSchema 10000]
  , "required" .= (["threadId", "turnId"] :: [Text])
  , "additionalProperties" .= False
  ]
  where identifier = object ["type" .= String "string", "minLength" .= (1 :: Int)]

startInputSchema :: ExecutableTool -> Object
startInputSchema tool = edit "properties" addWait (if direct then edit "required" optionalThread schema else schema)
  where
    direct = directObjectCodec (toolCodec tool)
    schema = inputSchema (toolCodec tool)
    edit key f fields = maybe fields (\v -> KM.insert key (f v) fields) (KM.lookup key fields)
    addWait (Object properties) = Object (KM.insert "waitMs" (budgetSchema 0) properties)
    addWait other = other
    optionalThread (Array fields) = toJSON (filter (/= String "threadId") (foldr (:) [] fields))
    optionalThread other = other

data StartTarget = Existing ThreadId AdmittedRequest | NewThread Object

parseStart :: ExecutableTool -> Object -> Either CallError (WaitBudget, StartTarget)
parseStart tool arguments = do
  budget <- parseInput (parseBudget "waitMs" 0) arguments
  let args = KM.delete "waitMs" arguments
      auto = directObjectCodec (toolCodec tool) && not (KM.member "threadId" args)
  if auto
    then do
      -- Validate all caller arguments before creating a thread. The actual ID
      -- returned by Codex is checked again during admission.
      _ <- admit tool (KM.insert "threadId" (String "00000000-0000-7000-8000-000000000000") args)
      pure (budget, NewThread args)
    else do
      request <- admit tool args
      thread <- case requestParts request of
        (_, Just (Object fields)) -> parseInput (parseId "threadId") fields
        _ -> Left (InvalidArguments "A threadId is required by this native turn/start schema.")
      pure (budget, Existing thread request)

parseWait :: Object -> Either CallError (WaitBudget, TurnKey)
parseWait = parseInput $ \fields -> do
  unless (all (`elem` ["threadId", "turnId", "timeoutMs"]) (KM.keys fields)) $
    fail "Use threadId, turnId and optional timeoutMs."
  (,) <$> parseBudget "timeoutMs" 10000 fields <*> (TurnKey <$> parseId "threadId" fields <*> parseId "turnId" fields)

parseInput :: (Object -> Parser a) -> Object -> Either CallError a
parseInput parser = either (Left . InvalidArguments . T.pack) Right . parseEither parser

parseId :: FromJSON a => Key -> Object -> Parser a
parseId key fields = do
  ident <- fields .: key
  when (T.null ident) (fail "Thread and turn IDs must be non-empty.")
  parseJSON (String ident)

parseBudget :: Key -> Int -> Object -> Parser WaitBudget
parseBudget key fallback fields = do
  millis <- maybe (pure fallback) parseJSON (KM.lookup key fields)
  unless (millis >= 0 && millis <= maxWaitMs) $
    fail ("Wait must be an integer between 0 and " <> show maxWaitMs <> " milliseconds.")
  pure (WaitBudget millis)

type Live = (Connection, Registry)

data WaitStep = Delivered Value | Reconnect

-- The ACK and any observations retained while waiting are execution facts.
-- A closed generation loses its live signals, even when those facts survive.
waitForTurn :: Duration -> STM (Maybe Live) -> Maybe Live -> Maybe TurnView -> TurnKey -> WaitBudget -> IO Value
waitForTurn duration current initial acknowledged key (WaitBudget millis) = do
  retained <- newTVarIO acknowledged
  lastDiagnostic <- newTVarIO Nothing
  if millis == 0 || (acknowledged >>= observationReady) == Just FinishedWaiting
    then atomically $ do
      live <- maybe current (pure . Just) initial
      value <- snapshot retained live
      pure (renderSnapshot value)
    else do
      result <- timeout (millis * 1000) (maybe (reconnect retained lastDiagnostic) (observe retained lastDiagnostic) initial)
      case result of
        Just value -> pure value
        Nothing -> atomically $ do
          live <- current
          (observation, view) <- snapshot retained live
          detail <- readTVar lastDiagnostic
          let ready = view >>= observationReady
              (outcome, explanation) = case (observation, ready) of
                (_, Just FinishedWaiting) -> (FinishedWaiting, Nothing)
                (Observing, Just NeedsAttention) -> (NeedsAttention, Nothing)
                (Observing, _) | maybe False needsAnswer view ->
                  (WaitTimedOut, Just "Codex finished, and a final answer was not observed within the wait budget.")
                (Observing, _) -> (WaitTimedOut, Just "The turn may still be running. Wait again or open it in Codex.")
                _ -> (ObservationLost, detail <|> Just "The live observation or matching native history is unavailable.")
          pure (renderTurn key outcome observation view explanation)
  where
    TurnKey thread target = key
    stronger previous next = case (previous, next) of
      (Just prior, Just now)
        | isFinished prior && not (isFinished now) -> previous
        | hasAnswer prior && not (hasAnswer now) -> previous
        | hasRealtimeAnswer prior && not (hasRealtimeAnswer now) -> previous
        | isFinished prior && not (needsAnswer prior) && needsAnswer now -> previous
        | hasStatus prior && not (hasStatus now) -> previous
      _ -> next <|> previous

    snapshot retained live = do
      previous <- readTVar retained
      case live of
        Just (connection, _) -> do
          view <- readTurn (turnObserver connection) key
          open <- connectionOpen connection
          let currentObservation = open && maybe False (\v -> hasStatus v || nativeEventsSeen v) view
          pure (if currentObservation then Observing else Lost, stronger previous view)
        Nothing -> pure (Lost, previous)

    renderSnapshot (observation, view) =
      let ready = view >>= observationReady
          outcome = case (observation, ready) of
            (_, Just FinishedWaiting) -> FinishedWaiting
            (Observing, _) -> fromMaybe Snapshot ready
            (Lost, _) -> ObservationLost
          message = if observation == Lost
            then Just "Live observation is unavailable. A positive timeoutMs can look for native history."
            else Nothing
      in renderTurn key outcome observation view message

    reconnect retained diagnostic = do
      live <- atomically (current >>= maybe retry pure)
      observe retained diagnostic live

    observe retained diagnostic (connection, registry) = do
      let observer = turnObserver connection
          latest = readTurn observer key
          preserve = atomically $ do
            view <- latest
            modifyTVar' retained (\previous -> stronger previous view)
          disconnected = connectionOpen connection >>= check . not
          report status view = do
            open <- atomically (connectionOpen connection)
            let observation = if open then Observing else Lost
            let outcome = if not open && status == NeedsAttention then ObservationLost else status
            pure (Delivered (renderTurn key outcome observation (Just view) Nothing))
          ready = do
            view <- latest >>= maybe retry pure
            outcome <- maybe retry pure (observationReady view)
            pure (report outcome view)
          awaitNative = atomically (ready `orElse` (pure Reconnect <$ disconnected)) >>= id
          awaitOr delay continuation = do
            timer <- registerDelay delay
            atomically (ready `orElse` (pure Reconnect <$ disconnected)
                        `orElse` (continuation <$ (readTVar timer >>= check))) >>= id
          lost explanation = do
            (_, view) <- atomically (snapshot retained (Just (connection, registry)))
            pure (Delivered (renderTurn key ObservationLost Lost view (Just explanation)))
          savedHistory sweep = do
            open <- atomically (connectionOpen connection)
            if not open then pure Reconnect else do
              result <- fetchHistory duration connection registry thread target sweep
              case result of
                Found turn -> do
                  atomically (mergeSnapshot observer key turn)
                  view <- atomically latest
                  if maybe False needsAnswer view then awaitNative else again
                HistoryUnavailable why -> do
                  atomically (writeTVar diagnostic (Just why))
                  view <- atomically latest
                  if maybe False hasStatus view then awaitNative else lost why
                SearchMiss why -> do
                  atomically (writeTVar diagnostic (Just why))
                  view <- atomically latest
                  previous <- readTVarIO retained
                  if maybe False nativeEventsSeen view then awaitNative
                  else if sweep == RecentPages && not (maybe False hasStatus (stronger previous view))
                    then lost why
                    else again
                HorizonExceeded why -> do
                  atomically (writeTVar diagnostic (Just why))
                  view <- atomically latest
                  if maybe False nativeEventsSeen view then awaitNative else lost why
                TryHistoryAgain -> again
          again = do
            view <- atomically latest
            let pause = if maybe False nativeEventsSeen view then 4000000 else 1250000
            awaitOr pause (savedHistory FirstPage)
          run = do
            view <- atomically latest
            case view of
              Just prior | Just result <- observationReady prior -> report result prior
                         | needsAnswer prior -> awaitOr 200000 (savedHistory RecentPages)
                         | nativeEventsSeen prior -> awaitOr 4000000 (savedHistory RecentPages)
                         | hasStatus prior -> awaitOr 1250000 (savedHistory RecentPages)
              _ -> savedHistory RecentPages
      before <- atomically latest
      result <- case before of
        Just view | observationReady view == Just FinishedWaiting -> Just <$> report FinishedWaiting view
        _ -> watchTurn observer key (run `finally` preserve)
      case result of
        Just (Delivered value) -> pure value
        Just Reconnect -> reconnect retained diagnostic
        Nothing -> do
          (observation, view) <- atomically (snapshot retained (Just (connection, registry)))
          pure (renderTurn key CapacityReached observation view
            (Just "The bridge's active observation capacity is full. Wait again after an active observation ends."))

data Sweep = RecentPages | FirstPage deriving (Eq)
data History = Found NativeTurn | HistoryUnavailable Text | SearchMiss Text | HorizonExceeded Text | TryHistoryAgain

-- A wait searches at most three recent pages on a connection. Later checks
-- revisit only the newest page, where an ongoing turn can newly persist.
fetchHistory :: Duration -> Connection -> Registry -> ThreadId -> TurnId -> Sweep -> IO History
fetchHistory duration connection registry thread target sweep = pages pageBudget Nothing
  where
    pageBudget = case sweep of RecentPages -> 3; FirstPage -> 1
    pages :: Int -> Maybe Text -> IO History
    pages left cursor = do
      outcome <- invoke "codex_thread_turns_list" $
        ["limit" .= (16 :: Int), "itemsView" .= String "full", "sortDirection" .= String "desc"]
        ++ ["cursor" .= token | Just token <- [cursor]]
      case outcome of
        Just (Responded value) -> case parseMaybe decodePage value of
          Just (turns, next)
            | Just turn <- find wanted turns -> pure (Found turn)
            | Just token <- next, sweep == RecentPages ->
                if left > 1 && next /= cursor
                  then pages (left - 1) (Just token)
                  else pure (HorizonExceeded "The recent history search stopped after at most 48 turns or an unchanged cursor. Use codex_thread_turns_list to page further.")
            | otherwise -> pure missing
          _ -> pure TryHistoryAgain
        Just (Rejected err) | ephemeral err -> pure ephemeralHistory
                            | errorCode err `elem` [-32601, -32600] -> legacy
        Nothing -> legacy
        _ -> pure TryHistoryAgain
    legacy | sweep == FirstPage = pure (HistoryUnavailable "A repeated check requires live events or native turn pagination.")
           | otherwise = do
            outcome <- invoke "codex_thread_read" ["includeTurns" .= True]
            pure $ case outcome of
              Just (Responded value) -> maybe missing Found (find wanted =<< parseMaybe decodeThread value)
              Just (Rejected err) | ephemeral err -> ephemeralHistory
              Just (Rejected err) | errorCode err `elem` [-32601, -32600] ->
                HistoryUnavailable "Native history for this thread is unavailable. Open the thread in an official Codex client."
              Nothing -> HistoryUnavailable "The matching Codex schema offers no compatible turn history control."
              _ -> TryHistoryAgain
    wanted = (== target) . nativeTurnId
    missing = SearchMiss "No matching turn was found in the recent native history. Use codex_thread_turns_list to inspect stored turns."
    decodePage :: Value -> Parser ([NativeTurn], Maybe Text)
    decodePage = withObject "ThreadTurnsListResponse" $ \o ->
      (,) <$> (mapMaybe (parseMaybe parseJSON) <$> o .: "data") <*> o .:? "nextCursor"
    decodeThread :: Value -> Parser [NativeTurn]
    decodeThread = withObject "ThreadReadResponse" $ \o -> o .: "thread" >>= withObject "Thread" (\fields ->
      mapMaybe (parseMaybe parseJSON) <$> fields .: "turns")
    invoke name fields = traverse (dispatch (min duration 2) connection) $ do
      tool <- lookupTool name registry
      either (const Nothing) Just (admitObject tool (KM.fromList ("threadId" .= thread : fields)))
    ephemeral err = errorCode err == -32600 && "ephemeral" `T.isInfixOf` T.toCaseFold (errorMessage err)
    ephemeralHistory = HistoryUnavailable "Ephemeral turns cannot be recovered from Codex history. Their result requires the original bridge connection and cached native events."
