module Rpc
  ( RpcWire (..), RpcEvent (..), Outcome (..), FailureReason (..)
  , Connection, withConnection, connectionOpen, turnObserver
  , MethodAvailability (..), methodAvailability
  , initialize, initialized, dispatch, encodeCodex, decodeCodex
  ) where

import Config (Duration, microseconds, version)
import Control.Concurrent.Async (race_, withAsync)
import Control.Concurrent.STM
import Control.Exception (finally, mask)
import Control.Monad (forM_, forever, when)
import Data.Aeson
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (parseEither)
import qualified Data.ByteString.Lazy as BL
import qualified Data.IntMap.Strict as Pending
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import MCP.Server.JsonRpc
import Schema (AdmittedRequest, requestParts)
import System.Timeout (timeout)
import TurnObserver (Observer, newObserver, observeMessage)

data RpcWire = RpcWire
  { receive :: IO BL.ByteString
  , send :: BL.ByteString -> IO ()
  }

data FailureReason = TimedOut | Disconnected | Saturated deriving (Eq, Show)
data Outcome a
  = Responded a
  | Rejected JsonRpcError
  | NotDispatched FailureReason
  | Indeterminate FailureReason
  deriving (Eq, Show)

data RpcEvent = Notification JsonRpcNotification | DeferredServerRequest deriving (Eq, Show)

data Connection = Connection
  { pending :: TVar (Maybe (Pending.IntMap Pending))
  , nextId :: TVar Int
  , outgoing :: TBQueue Outgoing
  , events :: TBQueue RpcEvent
  , turnObserver :: Observer
  , availability :: TVar (Map.Map Text MethodAvailability)
  }

data MethodAvailability = Confirmed | MethodUnsupported Text deriving (Eq, Show)

methodAvailability :: Connection -> STM (Map.Map Text MethodAvailability)
methodAvailability = readTVar . availability

type Reply = TMVar (Outcome Value)
data Pending = Queued Text (Maybe Value) Reply | Claimed Text Reply
data Outgoing = SendRequest Int | SendNotification JsonRpcNotification (TMVar ())

encodeCodex :: JsonRpcMessage -> BL.ByteString
encodeCodex = encode . wireValue
  where
    optional k = maybe [] (pure . (k .=))
    wireValue (JsonRpcMessageRequest req) = object $
      ["id" .= requestId req, "method" .= requestMethod req] ++ optional "params" (requestParams req)
    wireValue (JsonRpcMessageNotification note) = object $
      ["method" .= notificationMethod note] ++ optional "params" (notificationParams note)
    wireValue (JsonRpcMessageResponse response) = object $
      ["id" .= responseId response] ++ optional "result" (responseResult response)
        ++ optional "error" (responseError response)

decodeCodex :: BL.ByteString -> Either String JsonRpcMessage
decodeCodex bytes = eitherDecode bytes >>= parseEither (withObject "Codex JSON-RPC message" parseMessage)
  where
    parseMessage fields = do
      when (maybe False (/= String "2.0") (KM.lookup "jsonrpc" fields)) $
        fail "Unexpected JSON-RPC version"
      let params = KM.lookup "params" fields
          result = KM.lookup "result" fields
          err = KM.lookup "error" fields
          responseFields = result /= Nothing || err /= Nothing
          identifier = do
            i <- fields .: "id"
            when (i == RequestIdNull) (fail "Null Codex ID")
            pure i
      case (KM.member "method" fields, KM.member "id" fields) of
        (True, hasId) -> do
          when responseFields (fail "Method messages cannot carry a response")
          method <- fields .: "method"
          if hasId
            then JsonRpcMessageRequest . (\i -> JsonRpcRequest "2.0" i method params) <$> identifier
            else pure (JsonRpcMessageNotification (makeNotification method params))
        (False, True) -> do
          when (params /= Nothing) (fail "Responses cannot carry parameters")
          i <- identifier
          case (result, err) of
            (Just value, Nothing) -> pure (JsonRpcMessageResponse (makeSuccessResponse i value))
            (Nothing, Just errorObject) -> JsonRpcMessageResponse . makeErrorResponse i <$>
              withObject "Codex JSON-RPC error" (\o -> JsonRpcError <$> o .: "code" <*> o .: "message" <*> pure (KM.lookup "data" o)) errorObject
            _ -> fail "Expected exactly one result or error"
        _ -> fail "Expected a method or response ID"

-- Reconnects always allocate new queues and a new pending request table.
withConnection :: RpcWire -> (RpcEvent -> IO ()) -> (Connection -> IO ()) -> IO ()
withConnection wire report run = do
  connection <- atomically $ Connection <$> newTVar (Just Pending.empty) <*> newTVar 1
                         <*> newTBQueue 64 <*> newTBQueue 128 <*> newObserver <*> newTVar Map.empty
  let workers = race_ (reader wire connection) (writer wire connection) `finally` atomically (disconnectAll connection)
      reports = forever (atomically (readTBQueue (events connection)) >>= report)
  withAsync reports $ \_ -> race_ workers (run connection)

connectionOpen :: Connection -> STM Bool
connectionOpen connection = maybe False (const True) <$> readTVar (pending connection)

initialize :: Connection -> Bool -> IO (Outcome Value)
initialize connection experimental =
  call 5 connection "initialize" (Just (object
    [ "clientInfo" .= object ["name" .= String "codex_mcp_bridge", "version" .= version]
    , "capabilities" .= object ["experimentalApi" .= experimental]
    ]))

initialized :: Connection -> IO ()
initialized connection = do
  ack <- newEmptyTMVarIO
  atomically $ do
    ensureConnected connection
    writeTBQueue (outgoing connection) (SendNotification (makeNotification "initialized" Nothing) ack)
  atomically $ takeTMVar ack `orElse` (ensureConnected connection >> retry)

dispatch :: Duration -> Connection -> AdmittedRequest -> IO (Outcome Value)
dispatch duration connection admitted =
  uncurry (call duration connection) (requestParts admitted)

call :: Duration -> Connection -> Text -> Maybe Value -> IO (Outcome Value)
call duration connection method params = mask $ \restore -> do
  registered <- atomically (registerRequest connection method params)
  case registered of
    Left reason -> pure (NotDispatched reason)
    Right (i, reply) -> do
      let wait = do
            deadline <- registerDelay (microseconds duration)
            atomically $ takeTMVar reply `orElse` do
              readTVar deadline >>= check
              expireRequest connection i
      restore wait `finally` atomically (withdrawRequest connection i)

-- Admission owns both the ID and the writer slot or changes neither.
registerRequest :: Connection -> Text -> Maybe Value -> STM (Either FailureReason (Int, Reply))
registerRequest connection method params = do
  active <- readTVar (pending connection)
  full <- isFullTBQueue (outgoing connection)
  case active of
    Nothing -> pure (Left Disconnected)
    Just current
      | full || Pending.size current >= 32 -> pure (Left Saturated)
      | otherwise -> do
          i <- stateTVar (nextId connection) (\n -> (n, n + 1))
          reply <- newEmptyTMVar
          writeTVar (pending connection) (Just (Pending.insert i (Queued method params reply) current))
          writeTBQueue (outgoing connection) (SendRequest i)
          pure (Right (i, reply))

-- This is the writer's linearization point. Removing an entry before claim
-- prevents any write. After claim even a write failure leaves uncertainty.
claimRequest :: Connection -> Int -> STM (Maybe JsonRpcRequest)
claimRequest connection i = do
  active <- readTVar (pending connection)
  case active of
    Just current | Just (Queued method params reply) <- Pending.lookup i current -> do
      writeTVar (pending connection) (Just (Pending.insert i (Claimed method reply) current))
      pure (Just (JsonRpcRequest "2.0" (RequestIdNumber i) method params))
    _ -> pure Nothing

-- Only a claimed request may have a reply. Removing ownership and publishing
-- the result are one transaction, including races with timeout and close.
resolveRequest :: Connection -> Int -> Outcome Value -> STM ()
resolveRequest connection i result = do
  active <- readTVar (pending connection)
  forM_ active $ \current -> case Pending.lookup i current of
    Just (Claimed method reply) -> do
      writeTVar (pending connection) (Just (Pending.delete i current))
      case result of
        Responded _ -> record method Confirmed
        Rejected err | errorCode err == -32601 -> record method (MethodUnsupported (errorMessage err))
        _ -> pure ()
      putTMVar reply result
    _ -> pure ()
  where
    record method = modifyTVar' (availability connection) . Map.insert method

expireRequest :: Connection -> Int -> STM (Outcome Value)
expireRequest connection i = do
  active <- readTVar (pending connection)
  case active >>= Pending.lookup i of
    Just entry -> terminal entry TimedOut <$ withdrawRequest connection i
    -- The reply transaction won. The caller's left STM branch consumes it.
    Nothing -> retry

withdrawRequest :: Connection -> Int -> STM ()
withdrawRequest connection i = modifyTVar' (pending connection) (fmap (Pending.delete i))

disconnectAll :: Connection -> STM ()
disconnectAll connection = do
  active <- stateTVar (pending connection) (,Nothing)
  forM_ active $ mapM_ $ \entry -> case entry of
    Queued _ _ reply -> putTMVar reply (terminal entry Disconnected)
    Claimed _ reply -> putTMVar reply (terminal entry Disconnected)

terminal :: Pending -> FailureReason -> Outcome a
terminal (Queued _ _ _) = NotDispatched
terminal (Claimed _ _) = Indeterminate

ensureConnected :: Connection -> STM ()
ensureConnected connection =
  readTVar (pending connection) >>= maybe (throwSTM (userError "Codex disconnected while sending a notification")) (const (pure ()))

writer :: RpcWire -> Connection -> IO ()
writer wire connection = forever $ do
  job <- atomically $ do
    next <- readTBQueue (outgoing connection)
    case next of
      SendRequest i -> fmap (\request -> (JsonRpcMessageRequest request, Nothing)) <$> claimRequest connection i
      SendNotification message ack ->
        pure (Just (JsonRpcMessageNotification message, Just ack))
  forM_ job $ \(message, ack) -> do
    sent <- timeout (microseconds 10) (send wire (encodeCodex message))
    case sent of
      Nothing -> fail "Timed out writing to the Codex socket"
      Just () -> atomically (forM_ ack (`putTMVar` ()))

reader :: RpcWire -> Connection -> IO ()
reader wire connection = forever $ do
  decoded <- decodeCodex <$> receive wire
  message <- either (const (fail "Invalid Codex JSON-RPC message")) pure decoded
  atomically $ case message of
    JsonRpcMessageResponse response | RequestIdNumber i <- responseId response ->
      resolveRequest connection i (maybe (Responded (maybe Null id (responseResult response))) Rejected (responseError response))
    -- A response can resolve a callback for every client in a shared session.
    -- Leave approvals, credentials and unknown requests to the owning client.
    JsonRpcMessageRequest _ -> observeMessage (turnObserver connection) message >> publish DeferredServerRequest
    JsonRpcMessageNotification note -> observeMessage (turnObserver connection) message >> publish (Notification note)
    _ -> pure ()
  where
    publish event = writeTBQueue (events connection) event `orElse` pure ()
