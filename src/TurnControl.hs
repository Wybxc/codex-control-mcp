module TurnControl
  ( waitName, waitDescription, waitInputSchema, startInputSchema
  , WaitBudget, StartTarget (..), parseStart, parseWait, waitForTurn
  ) where

import Config (Duration)
import Control.Concurrent.STM
import Control.Monad (unless, when)
import Data.Aeson
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (Parser, parseEither, parseMaybe)
import Data.List (find)
import Data.Maybe (fromMaybe)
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

-- The deadline covers observation, reconnect and bounded history reads. An
-- async cancellation only withdraws bridge RPCs and STM waits.
waitForTurn :: Duration -> STM (Maybe Live) -> Maybe Live -> TurnKey -> WaitBudget -> IO Value
waitForTurn duration current initial key@(TurnKey thread target) (WaitBudget millis)
  | millis == 0 = atomically $ do
      view <- activeView
      pure (renderTurn key (fromMaybe (if known view then Snapshot else ObservationLost) (view >>= observationReady))
        view (if known view then Nothing else Just "No cached observation. Use a positive timeoutMs to try native history."))
  | otherwise = do
      result <- timeout (millis * 1000) (maybe reconnect (uncurry observe) initial)
      case result of
        Just value -> pure value
        Nothing -> atomically $ do
          view <- activeView
          let outcome = fromMaybe (if known view then WaitTimedOut else ObservationLost) (view >>= observationReady)
              diagnostic = case outcome of
                WaitTimedOut -> Just "The turn may still be running. Wait again or open it in Codex."
                ObservationLost -> Just "No current event or matching native history within the observation budget."
                _ -> Nothing
          pure (renderTurn key outcome view diagnostic)
  where
    known = maybe False hasStatus
    activeView = do
      live <- current
      case live of
        Just (connection, _) -> readTurn (turnObserver connection) key
        Nothing -> pure Nothing
    reconnect = do
      live <- atomically (current >>= maybe retry pure)
      uncurry observe live
    observe connection registry = do
      let observer = turnObserver connection
          snapshot = readTurn observer key
          closed = connectionOpen connection >>= check . not
          ready = do
            view <- snapshot >>= maybe retry pure
            status <- maybe retry pure (observationReady view)
            pure (status, view)
          lost = renderTurn key ObservationLost Nothing . Just
          finish (status, view)
            | needsHistory view = do
                result <- fetchHistory duration connection registry thread target
                case result of
                  Found turn -> atomically (rememberTurn observer thread turn) >> renderCurrent status Nothing
                  NoHistory reason -> renderCurrent status (Just reason)
                  TryHistoryAgain -> renderCurrent status (Just "Codex completed the turn without a recoverable final message.")
            | otherwise = pure (renderTurn key status (Just view) Nothing)
          renderCurrent status message =
            atomically ((\view -> renderTurn key status view message) <$> snapshot)
          nativeOnly = do
            result <- atomically $ (Just <$> ready) `orElse` (Nothing <$ closed)
            maybe reconnect finish result
          observeFor delay continue = do
            timer <- registerDelay delay
            atomically ((finish <$> ready) `orElse` (reconnect <$ closed)
                     `orElse` (continue <$ (readTVar timer >>= check))) >>= id
          liveEvents = observeFor 4000000 poll
          poll = do
            open <- atomically (connectionOpen connection)
            if not open then reconnect else do
              result <- fetchHistory duration connection registry thread target
              case result of
                NoHistory reason -> do
                  view <- atomically snapshot
                  if known view then nativeOnly else pure (lost reason)
                Found turn -> atomically (rememberTurn observer thread turn) >> later
                TryHistoryAgain -> later
          later = observeFor 1250000 $ do
            view <- atomically snapshot
            if maybe False nativeEventsSeen view then liveEvents else poll
      before <- atomically $ do
        previous <- snapshot
        watchTurn observer key
        pure previous
      case before of
        Just view | Just status <- observationReady view -> finish (status, view)
        Just view | nativeEventsSeen view -> liveEvents
        Just view | hasStatus view -> later
        _ -> poll

data History = Found NativeTurn | NoHistory Text | TryHistoryAgain

-- Use the compiled native request schemas, including older wrapped parameter
-- shapes. Older backends may need thread/read with includeTurns.
fetchHistory :: Duration -> Connection -> Registry -> ThreadId -> TurnId -> IO History
fetchHistory duration connection registry thread target = pages 3 Nothing
  where
    pages :: Int -> Maybe Text -> IO History
    pages 0 _ = pure TryHistoryAgain
    pages left cursor = do
      outcome <- invoke "codex_thread_turns_list" $
        ["limit" .= (16 :: Int), "itemsView" .= String "full", "sortDirection" .= String "desc"]
        ++ ["cursor" .= token | Just token <- [cursor]]
      case outcome of
        Just (Responded value) -> case parseMaybe decodePage value of
          Just (turns, next) | Just turn <- find wanted turns -> pure (Found turn)
                            | Just token <- next, next /= cursor -> pages (left - 1) (Just token)
          _ -> pure TryHistoryAgain
        Just (Rejected err) | ephemeral err -> pure ephemeralHistory
                            | errorCode err `elem` [-32601, -32600] -> legacy
        Nothing -> legacy
        _ -> pure TryHistoryAgain
    legacy = do
      outcome <- invoke "codex_thread_read" ["includeTurns" .= True]
      pure $ case outcome of
        Just (Responded value) -> maybe TryHistoryAgain Found (find wanted =<< parseMaybe decodeThread value)
        Just (Rejected err) | ephemeral err -> ephemeralHistory
        Just (Rejected err) | errorCode err `elem` [-32601, -32600] ->
          NoHistory "Native history for this thread is unavailable. Open the thread in an official Codex client."
        Nothing -> NoHistory "The matching Codex schema offers no compatible turn history control."
        _ -> TryHistoryAgain
    wanted = (== target) . nativeTurnId
    decodePage :: Value -> Parser ([NativeTurn], Maybe Text)
    decodePage = withObject "ThreadTurnsListResponse" $ \o -> (,) <$> o .: "data" <*> o .:? "nextCursor"
    decodeThread :: Value -> Parser [NativeTurn]
    decodeThread = withObject "ThreadReadResponse" $ \o -> o .: "thread" >>= withObject "Thread" (.: "turns")
    invoke name fields = traverse (dispatch (min duration 2) connection) $ do
      tool <- lookupTool name registry
      either (const Nothing) Just (admitObject tool (KM.fromList ("threadId" .= thread : fields)))
    ephemeral err = errorCode err == -32600 && "ephemeral" `T.isInfixOf` T.toCaseFold (errorMessage err)
    ephemeralHistory = NoHistory "Ephemeral turns cannot be recovered from Codex history. Their result requires the original bridge connection and cached native events."
