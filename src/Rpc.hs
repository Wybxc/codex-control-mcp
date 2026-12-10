module Rpc
  ( Rpc, RpcFailure (..), RpcEvent (..), RpcWire (..), withRpc, rpcCall
  , rpcNotify, encodeCodex, decodeCodex
  ) where

import Control.Concurrent.Async (race_, withAsync)
import Control.Concurrent.STM
import Control.Exception (finally, mask)
import Control.Monad (forM_, forever, unless, void)
import Data.Aeson
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import Data.Text (Text)
import qualified Data.Text as T
import MCP.Server.JsonRpc
import System.Timeout (timeout)

data RpcWire = RpcWire
  { receive :: IO BL.ByteString
  , send :: BL.ByteString -> IO ()
  }

data RpcFailure
  = Rejected JsonRpcError
  | TimedOut Bool
  | Disconnected Bool
  deriving (Show, Eq)

data RpcEvent = Notification JsonRpcNotification | ServerRequest JsonRpcRequest
  deriving (Show, Eq)

data RequestState = Queued | Sending
  deriving (Eq)

data Pending = Pending RequestState (TMVar (Either RpcFailure Value))
data Outgoing = Outgoing (Maybe Int) JsonRpcMessage (Maybe (TMVar ()))

data Rpc = Rpc
  { pending :: TVar (Maybe (Map Int Pending))
  , nextId :: TVar Int
  , outgoing :: TQueue Outgoing
  , events :: TBQueue RpcEvent
  }

encodeCodex :: JsonRpcMessage -> BL.ByteString
encodeCodex message = encode $ case toJSON message of
  Object o -> Object (KM.delete "jsonrpc" o)
  value -> value

decodeCodex :: BL.ByteString -> Either String JsonRpcMessage
decodeCodex bytes = do
  value <- eitherDecode bytes
  case value of
    Object o -> do
      case KM.lookup "jsonrpc" o of
        Nothing -> pure ()
        Just (String "2.0") -> pure ()
        _ -> Left "Unexpected JSON-RPC version"
      message <- parseJsonRpcMessage (Object (KM.insert "jsonrpc" (String "2.0") o))
      case message of
        JsonRpcMessageResponse response
          | Just result <- KM.lookup "result" o, not (KM.member "error" o) ->
              pure (JsonRpcMessageResponse response { responseResult = Just result })
          | not (KM.member "result" o), Just _ <- responseError response -> pure message
          | otherwise -> Left "Expected exactly one result or error"
        JsonRpcMessageRequest req
          | requestId req == RequestIdNull -> Left "Null Codex request ID"
          | otherwise -> pure (JsonRpcMessageRequest req { requestParams = KM.lookup "params" o })
        JsonRpcMessageNotification note ->
          pure (JsonRpcMessageNotification note { notificationParams = KM.lookup "params" o })
    _ -> Left "Expected a JSON-RPC object"

withRpc :: RpcWire -> (RpcEvent -> IO ()) -> (Rpc -> IO ()) -> IO ()
withRpc wire report run = do
  rpc <- atomically $ Rpc <$> newTVar (Just Map.empty) <*> newTVar 1
                         <*> newTQueue <*> newTBQueue 128
  let workers = (race_ (reader wire rpc) (writer wire rpc)) `finally` disconnect rpc
      reports = forever (atomically (readTBQueue (events rpc)) >>= report)
  withAsync reports $ \_ -> race_ workers (run rpc)

rpcCall :: Int -> Rpc -> Text -> Maybe Value -> IO (Either RpcFailure Value)
rpcCall duration rpc method params = mask $ \restore -> do
  registered <- atomically $ do
    active <- readTVar (pending rpc)
    case active of
      Nothing -> pure Nothing
      Just current -> do
        i <- readTVar (nextId rpc)
        writeTVar (nextId rpc) (i + 1)
        reply <- newEmptyTMVar
        writeTVar (pending rpc) (Just (Map.insert i (Pending Queued reply) current))
        let request = JsonRpcRequest "2.0" (RequestIdNumber i) method params
        writeTQueue (outgoing rpc) (Outgoing (Just i) (JsonRpcMessageRequest request) Nothing)
        pure (Just (i, reply))
  case registered of
    Nothing -> pure (Left (Disconnected False))
    Just (i, reply) -> do
      let remove = modifyTVar' (pending rpc) (fmap (Map.delete i))
          wait = do
            deadline <- registerDelay duration
            atomically $ takeTMVar reply `orElse` do
              readTVar deadline >>= check
              active <- readTVar (pending rpc)
              let possiblySent = case active >>= Map.lookup i of
                    Just (Pending Sending _) -> True
                    _ -> False
              remove
              pure (Left (TimedOut possiblySent))
      restore wait `finally` atomically remove

rpcNotify :: Rpc -> Text -> Maybe Value -> IO ()
rpcNotify rpc method params = do
  ack <- newEmptyTMVarIO
  atomically $ writeTQueue (outgoing rpc) $
    Outgoing Nothing (JsonRpcMessageNotification (makeNotification method params)) (Just ack)
  atomically $ takeTMVar ack `orElse` do
    active <- readTVar (pending rpc)
    case active of
      Nothing -> throwSTM (userError "Codex disconnected while sending a notification")
      Just _ -> retry

disconnect :: Rpc -> IO ()
disconnect rpc = atomically $ do
  active <- readTVar (pending rpc)
  writeTVar (pending rpc) Nothing
  forM_ active $ mapM_ $ \(Pending status reply) ->
    putTMVar reply (Left (Disconnected (status == Sending)))

writer :: RpcWire -> Rpc -> IO ()
writer wire rpc = forever $ do
  message <- atomically $ do
    Outgoing request value ack <- readTQueue (outgoing rpc)
    active <- readTVar (pending rpc)
    case (active, request) of
      (Just current, Just i)
        | Just (Pending Queued reply) <- Map.lookup i current -> do
            writeTVar (pending rpc) (Just (Map.insert i (Pending Sending reply) current))
            pure (Just (value, ack))
      (Just _, Nothing) -> pure (Just (value, ack))
      _ -> pure Nothing
  forM_ message $ \(value, ack) -> do
    sent <- timeout 10000000 (send wire (encodeCodex value))
    case sent of
      Nothing -> fail "Timed out writing to the Codex socket"
      Just () -> atomically (forM_ ack (`putTMVar` ()))

reader :: RpcWire -> Rpc -> IO ()
reader wire rpc = forever $ do
  decoded <- decodeCodex <$> receive wire
  message <- either (fail . ("Invalid Codex message: " <>)) pure decoded
  atomically $ case message of
    JsonRpcMessageResponse response
      | RequestIdNumber i <- responseId response -> do
          active <- readTVar (pending rpc)
          forM_ active $ \current ->
            forM_ (Map.lookup i current) $ \(Pending _ reply) -> do
              let result = maybe (Right (maybe Null id (responseResult response))) (Left . Rejected) (responseError response)
              writeTVar (pending rpc) (Just (Map.delete i current))
              putTMVar reply result
    JsonRpcMessageRequest request -> do
      publish (ServerRequest request)
      unless (canDefer (requestMethod request)) $ do
        let response = makeErrorResponse (requestId request)
              (JsonRpcError (-32601) "Codex MCP does not handle this client callback" Nothing)
        writeTQueue (outgoing rpc) (Outgoing Nothing (JsonRpcMessageResponse response) Nothing)
    JsonRpcMessageNotification note -> publish (Notification note)
    _ -> pure ()
  where
    publish event = void ((writeTBQueue (events rpc) event >> pure True) `orElse` pure False)
    -- These requests may already be visible to another subscribed Codex client.
    -- An error/decline from this client can resolve the shared request first.
    canDefer method = "approval" `T.isInfixOf` T.toLower method
      || method `elem` ["item/tool/requestUserInput", "mcpServer/elicitation/request", "item/tool/call"]
