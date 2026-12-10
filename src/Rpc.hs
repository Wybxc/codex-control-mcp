module Rpc
  ( Rpc, RpcFailure (..), Delivery (..), RpcEvent (..), Callback (..), RpcWire (..)
  , withRpc, rpcOpen, rpcCall, rpcNotify, encodeCodex, decodeCodex
  ) where

import Control.Concurrent.Async (race_, withAsync)
import Control.Concurrent.STM
import Control.Exception (finally, mask)
import Control.Monad (forM_, forever, void, when)
import Data.Aeson
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (parseEither)
import qualified Data.ByteString.Lazy as BL
import qualified Data.IntMap.Strict as Pending
import Data.Text (Text)
import MCP.Server.JsonRpc
import System.Timeout (timeout)

data RpcWire = RpcWire
  { receive :: IO BL.ByteString
  , send :: BL.ByteString -> IO ()
  }

data Delivery = DefinitelyNotSent | PossiblySent deriving (Eq, Show)
data RpcFailure = Rejected JsonRpcError | TimedOut Delivery | Disconnected Delivery | Saturated
  deriving (Eq, Show)
data Callback = SharedDecision | ClientSpecific | UnknownCallback
  deriving (Eq, Show)
data RpcEvent = Notification JsonRpcNotification | ServerRequest Callback JsonRpcRequest
  deriving (Eq, Show)

type Reply = TMVar (Either RpcFailure Value)
data Pending = Pending Delivery Reply
data Outgoing = SendRequest Int Text (Maybe Value) | SendNotification Text (Maybe Value) (TMVar ())

data Rpc = Rpc
  { pending :: TVar (Maybe (Pending.IntMap Pending))
  , nextId :: TVar Int
  , outgoing :: TBQueue Outgoing
  , events :: TBQueue RpcEvent
  }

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

withRpc :: RpcWire -> (RpcEvent -> IO ()) -> (Rpc -> IO ()) -> IO ()
withRpc wire report run = do
  rpc <- atomically $ Rpc <$> newTVar (Just Pending.empty) <*> newTVar 1 <*> newTBQueue 64 <*> newTBQueue 128
  let workers = race_ (reader wire rpc) (writer wire rpc) `finally` disconnect rpc
      reports = forever (atomically (readTBQueue (events rpc)) >>= report)
  withAsync reports $ \_ -> race_ workers (run rpc)

rpcOpen :: Rpc -> STM Bool
rpcOpen rpc = maybe False (const True) <$> readTVar (pending rpc)

rpcCall :: Int -> Rpc -> Text -> Maybe Value -> IO (Either RpcFailure Value)
rpcCall duration rpc method params = mask $ \restore -> do
  registered <- atomically $ do
    active <- readTVar (pending rpc)
    full <- isFullTBQueue (outgoing rpc)
    case active of
      Nothing -> pure (Left (Disconnected DefinitelyNotSent))
      Just current
        | full || Pending.size current >= 32 -> pure (Left Saturated)
        | otherwise -> do
            i <- readTVar (nextId rpc)
            writeTVar (nextId rpc) (i + 1)
            reply <- newEmptyTMVar
            writeTVar (pending rpc) (Just (Pending.insert i (Pending DefinitelyNotSent reply) current))
            writeTBQueue (outgoing rpc) (SendRequest i method params)
            pure (Right (i, reply))
  case registered of
    Left failure -> pure (Left failure)
    Right (i, reply) -> do
      let remove = modifyTVar' (pending rpc) (fmap (Pending.delete i))
          wait = do
            deadline <- registerDelay duration
            atomically $ takeTMVar reply `orElse` do
              readTVar deadline >>= check
              active <- readTVar (pending rpc)
              let delivery = case active >>= Pending.lookup i of
                    Just (Pending sent _) -> sent
                    Nothing -> DefinitelyNotSent
              remove
              pure (Left (TimedOut delivery))
      restore wait `finally` atomically remove

rpcNotify :: Rpc -> Text -> Maybe Value -> IO ()
rpcNotify rpc method params = do
  ack <- newEmptyTMVarIO
  atomically $ do
    ensureConnected rpc
    writeTBQueue (outgoing rpc) (SendNotification method params ack)
  atomically $ takeTMVar ack `orElse` (ensureConnected rpc >> retry)

ensureConnected :: Rpc -> STM ()
ensureConnected rpc =
  readTVar (pending rpc) >>= maybe (throwSTM (userError "Codex disconnected while sending a notification")) (const (pure ()))

disconnect :: Rpc -> IO ()
disconnect rpc = atomically $ do
  active <- stateTVar (pending rpc) (,Nothing)
  forM_ active $ mapM_ $ \(Pending sent reply) -> putTMVar reply (Left (Disconnected sent))

writer :: RpcWire -> Rpc -> IO ()
writer wire rpc = forever $ do
  dispatch <- atomically $ do
    job <- readTBQueue (outgoing rpc)
    active <- readTVar (pending rpc)
    case (active, job) of
      (Just current, SendRequest i method params)
        | Just (Pending DefinitelyNotSent reply) <- Pending.lookup i current -> do
            -- A cancellation can withdraw a queued request. Once the writer
            -- claims it, a timeout or disconnect must report uncertainty.
            writeTVar (pending rpc) (Just (Pending.insert i (Pending PossiblySent reply) current))
            pure (Just (JsonRpcMessageRequest (JsonRpcRequest "2.0" (RequestIdNumber i) method params), Nothing))
      (Just _, SendNotification method params ack) ->
        pure (Just (JsonRpcMessageNotification (makeNotification method params), Just ack))
      _ -> pure Nothing
  forM_ dispatch $ \(message, ack) -> do
    sent <- timeout 10000000 (send wire (encodeCodex message))
    case sent of
      Nothing -> fail "Timed out writing to the Codex socket"
      Just () -> atomically (forM_ ack (`putTMVar` ()))

reader :: RpcWire -> Rpc -> IO ()
reader wire rpc = forever $ do
  decoded <- decodeCodex <$> receive wire
  message <- either (const (fail "Invalid Codex JSON-RPC message")) pure decoded
  atomically $ case message of
    JsonRpcMessageResponse response | RequestIdNumber i <- responseId response -> do
      active <- readTVar (pending rpc)
      forM_ active $ \current ->
        forM_ (Pending.lookup i current) $ \(Pending _ reply) -> do
          let result = maybe (Right (maybe Null id (responseResult response))) (Left . Rejected) (responseError response)
          writeTVar (pending rpc) (Just (Pending.delete i current))
          putTMVar reply result
    JsonRpcMessageRequest request -> publish (ServerRequest (callback (requestMethod request)) request)
    JsonRpcMessageNotification note -> publish (Notification note)
    _ -> pure ()
  where
    publish event = void (writeTBQueue (events rpc) event `orElse` pure ())

-- In a shared session a response can resolve a callback for every client.
-- This bridge owns neither approval UI nor credentials, so even unknown
-- callbacks are left pending for Codex or an official client to resolve.
callback :: Text -> Callback
callback method
  | method `elem`
    [ "item/commandExecution/requestApproval", "item/fileChange/requestApproval"
    , "item/permissions/requestApproval", "item/tool/requestUserInput"
    , "mcpServer/elicitation/request", "applyPatchApproval", "execCommandApproval"
    ] = SharedDecision
  | method `elem` ["item/tool/call", "account/chatgptAuthTokens/refresh", "attestation/generate"] = ClientSpecific
  | otherwise = UnknownCallback
