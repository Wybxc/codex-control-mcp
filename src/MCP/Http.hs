module MCP.Http (application) where

import Control.Concurrent.Async (race, waitSTM, withAsync)
import Control.Concurrent.MVar (newMVar, withMVar)
import Control.Concurrent.STM
import Control.Exception (bracket)
import Control.Monad (guard, void)
import Crypto.Random (getRandomBytes)
import Data.Aeson hiding (decode)
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteArray.Encoding as BA
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as Builder
import qualified Data.ByteString.Char8 as B8
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Data.Text.Encoding (decodeUtf8', encodeUtf8)
import Data.Time.Clock
import JsonRpc hiding (requestMethod)
import qualified JsonRpc as Rpc
import MCP.Runtime
import Network.HTTP.Types hiding (Method)
import Network.Wai

data Session = Session Owner BS.ByteString Peer (TVar Bool) (TVar Bool) (TVar UTCTime)

application :: Runtime -> (Request -> Maybe Owner) -> IO Application
application runtime authorize = do
  sessions <- newTVarIO Map.empty
  streams <- newTVarIO (0 :: Int)
  pure $ \req send -> do
    let headers = requestHeaders req
        header name = lookup name headers
        version = header "MCP-Protocol-Version"
        sessionKey = header "Mcp-Session-Id"
        accept = concatMap (B8.split ',' . snd) (filter ((== hAccept) . fst) headers)
        accepts t = any (\v -> mediaType v == t && acceptable v) accept
        jsonOK = accepts "application/json" || accepts "*/*"
        sseOK = accepts "text/event-stream"
        legacySession principal fn = do
          now <- getCurrentTime
          found <- atomically $ do
            table <- trimSessions sessions now
            case sessionKey >>= (`Map.lookup` table) of
              Just s@(Session who pv _ _ _ lastUsed) | who == principal -> do
                if maybe True (== pv) version
                  then writeTVar lastUsed now >> pure (Right s)
                  else pure (Left status400)
              _ -> pure (Left (if sessionKey == Nothing then status400 else status404))
          either (\status -> send (empty status [])) fn found
        respond status ident outcome = send (json status [] (response ident outcome))
        identify :: Text -> Maybe Value -> Bool
        identify method raw = KM.member versionKey (metadata raw)
          || method == "server/discover"
          || maybe False (\v -> decodeUtf8' v `notElem` map Right legacyVersions) version
        modernHeaders method raw = do
          let meta = metadata raw
              matches field value = guard (exactlyOne field headers == Just value)
          case KM.lookup versionKey meta of
            Just (String pv) -> matches "MCP-Protocol-Version" (encodeUtf8 pv)
            _ -> Nothing
          matches "Mcp-Method" (encodeUtf8 method)
          case (method, raw) of
            ("tools/call", Just (Object fields)) -> case KM.lookup "name" fields of
              Just (String name) -> guard ((exactlyOne "Mcp-Name" headers >>= headerText) == Just (encodeUtf8 name))
              _ -> pure ()
            _ -> pure ()
        modernValidation method raw =
          if modernHeaders method raw == Nothing
          then Left (rpcError (-32020) "MCP headers do not match request metadata")
          else validateModern raw
        post principal = do
          bytes <- strictRequestBody req
          case decode bytes of
            Left err -> respond status400 RequestIdNull (Left err)
            Right (JsonRpcMessageResponse _) -> respond status400 RequestIdNull (Left (rpcError (-32600) "Unexpected client response"))
            Right (JsonRpcMessageNotification note)
              | identify (notificationMethod note) (notificationParams note) ->
                  -- Modern Streamable HTTP cancels by closing the request's SSE stream.
                  if notificationMethod note == "notifications/cancelled"
                    then send (empty status400 [])
                    else case modernValidation (notificationMethod note) (notificationParams note) of
                      Left err -> respond status400 RequestIdNull (Left err)
                      Right () -> send (empty status202 [])
              | otherwise -> legacySession principal $ \(Session _ _ peer ready _ _) -> do
                  if notificationMethod note == "notifications/initialized" && not (initializedNote note)
                    then send (empty status400 [])
                    else do
                      atomically $ case notificationMethod note of
                        "notifications/initialized" -> writeTVar ready True
                        "notifications/cancelled" -> cancelRequest peer note
                        _ -> pure ()
                      send (empty status202 [])
            Right (JsonRpcMessageRequest rpc)
              | Rpc.requestMethod rpc == "initialize" && not (KM.member versionKey (metadata (requestParams rpc))) ->
                  if sessionKey /= Nothing then send (empty status400 []) else
                    case initializeResult runtime (requestParams rpc) of
                      Left err -> respond status200 (requestId rpc) (Left err)
                      Right (pv, reply) -> do
                        key <- BA.convertToBase BA.Base16 <$> (getRandomBytes 24 :: IO BS.ByteString)
                        now <- getCurrentTime
                        created <- atomically $ do
                          table <- trimSessions sessions now
                          if Map.size table >= 128 then pure False else do
                            s <- Session principal (encodeUtf8 pv) <$> newPeer <*> newTVar False <*> newTVar False <*> newTVar now
                            writeTVar sessions (Map.insert key s table)
                            pure True
                        if created
                          then send (json status200 [("Mcp-Session-Id", key)] (response (requestId rpc) (Right reply)))
                          else send (empty status503 [])
              | identify (Rpc.requestMethod rpc) (requestParams rpc) ->
                  let ident = requestId rpc
                      ctx = Context Modern principal
                  in case modernValidation (Rpc.requestMethod rpc) (requestParams rpc) of
                    Left err -> respond status400 ident (Left err)
                    Right () | Rpc.requestMethod rpc == "subscriptions/listen" ->
                      case listen runtime rpc of
                        Left err -> respond status200 ident (Left err)
                        Right sub | sseOK -> limitedStream streams send $ \write flush -> do
                          lock <- newMVar ()
                          let frame chunk = withMVar lock (\_ -> write chunk >> flush)
                          void (race (heartbeats frame) (runListen runtime sub (atomically retry) (frame . event)))
                        Right _ -> send (empty status406 [])
                    Right () | sseOK && canStream runtime rpc ->
                      limitedStream streams send (requestStream ident (dispatch runtime ctx rpc))
                    Right () -> do
                      outcome <- dispatch runtime ctx rpc
                      let status = case outcome of Left err | errorCode err == -32601 -> status404; _ -> status200
                      respond status ident outcome
              | otherwise -> legacySession principal $ \(Session _ _ peer ready _ _) -> do
                  initialized <- readTVarIO ready
                  let ident = requestId rpc
                  if initialized || Rpc.requestMethod rpc == "ping" then do
                    bracket (atomically (reserve peer ident)) (mapM_ (const (atomically (release peer ident)))) $ \slot ->
                      case slot of
                        Nothing -> respond status200 ident (Left (rpcError (-32600) "Duplicate request ID or too many active requests"))
                        Just cancelled -> do
                          result <- race (atomically (peerClosed peer `orElse` (readTVar cancelled >>= check)))
                                     (dispatch runtime (Context Legacy principal) rpc)
                          either (const (send (empty status202 []))) (respond status200 ident) result
                  else respond status200 ident (Left (rpcError (-32600) "Expected notifications/initialized"))
    case authorize req of
      Nothing -> send (empty status401 [(hWWWAuthenticate, "Bearer")])
      Just principal
        | pathInfo req /= ["mcp"] -> send (empty status404 [])
        | any (duplicated headers) ["Mcp-Session-Id", "MCP-Protocol-Version"] -> send (empty status400 [])
        | requestMethodHttp req == methodPost ->
            if fmap mediaType (exactlyOne hContentType headers) /= Just "application/json" then send (empty status415 [])
            else if not jsonOK then send (empty status406 [])
            else post principal
        | requestMethodHttp req == methodGet && sessionKey /= Nothing && version /= Just (encodeUtf8 modernVersion) ->
            if not sseOK then send (empty status406 [])
            else legacySession principal $ \(Session _ _ peer ready streaming _) ->
              bracket (atomically (acquire ready streaming)) (\ok -> if ok then atomically (writeTVar streaming False) else pure ()) $ \ok ->
                if not ok then send (empty status409 []) else limitedStream streams send $ \write flush -> do
                  lock <- newMVar ()
                  let frame chunk = withMVar lock (\_ -> write chunk >> flush)
                      loop old = do
                        next <- atomically $ do
                          current <- readTVar (changes runtime)
                          check (old /= current)
                          pure current
                        frame (event (listChange Nothing))
                        loop next
                  previous <- readTVarIO (changes runtime)
                  void (race (atomically (peerClosed peer)) (race (heartbeats frame) (loop previous)))
        | requestMethodHttp req == methodDelete && sessionKey /= Nothing && version /= Just (encodeUtf8 modernVersion) ->
            legacySession principal $ \(Session _ _ peer _ _ _) -> do
              atomically $ do
                stopPeer peer
                mapM_ (modifyTVar' sessions . Map.delete) sessionKey
              send (empty status204 [])
        | otherwise -> send (empty status405 [(hAllow, if sessionKey == Nothing then "POST" else "POST, GET, DELETE")])

requestMethodHttp :: Request -> BS.ByteString
requestMethodHttp = Network.Wai.requestMethod

exactlyOne :: HeaderName -> RequestHeaders -> Maybe BS.ByteString
exactlyOne name headers = case [v | (k, v) <- headers, k == name] of
  [value] -> Just value
  _ -> Nothing

headerText :: BS.ByteString -> Maybe BS.ByteString
headerText value = case BS.stripPrefix "=?base64?" value >>= BS.stripSuffix "?=" of
  Nothing -> Just value
  Just b64 -> either (const Nothing) Just (BA.convertFromBase BA.Base64 b64)

duplicated :: RequestHeaders -> HeaderName -> Bool
duplicated headers name = length (filter ((== name) . fst) headers) > 1

acceptable :: BS.ByteString -> Bool
acceptable token = case [q | p <- drop 1 (B8.split ';' token), Just q <- [B8.stripPrefix "q=" (B8.dropWhile (== ' ') p)]] of
  [] -> True
  [q] -> case reads (B8.unpack (B8.dropWhileEnd (== ' ') q)) :: [(Double, String)] of
    [(quality, "")] -> quality > 0 && quality <= 1
    _ -> False
  _ -> False

mediaType :: BS.ByteString -> BS.ByteString
mediaType = B8.map lower . B8.dropWhileEnd (== ' ') . B8.dropWhile (== ' ') . B8.takeWhile (/= ';')
  where lower c | c >= 'A' && c <= 'Z' = toEnum (fromEnum c + 32)
                | otherwise = c

trimSessions :: TVar (Map.Map BS.ByteString Session) -> UTCTime -> STM (Map.Map BS.ByteString Session)
trimSessions sessions now = do
  table <- readTVar sessions
  keep <- traverse current table
  let live = Map.mapMaybe id keep
  writeTVar sessions live
  pure live
  where
    current session@(Session _ _ peer _ streaming lastUsed) = do
      lastSeen <- readTVar lastUsed
      busy <- readTVar streaming
      active <- activeCount peer
      if not busy && active == 0 && diffUTCTime now lastSeen > 1800
        then stopPeer peer >> pure Nothing
        else pure (Just session)

acquire :: TVar Bool -> TVar Bool -> STM Bool
acquire ready streaming = do
  allowed <- readTVar ready
  exists <- readTVar streaming
  if allowed && not exists then writeTVar streaming True >> pure True else pure False

json :: Status -> ResponseHeaders -> Value -> Response
json status headers = responseLBS status ((hContentType, "application/json") : headers) . encode

empty :: Status -> ResponseHeaders -> Response
empty status headers = responseLBS status headers ""

limitedStream :: TVar Int -> (Response -> IO ResponseReceived) -> StreamingBody -> IO ResponseReceived
limitedStream slots respond body = bracket admit releaseSlot $ \ok -> if ok
  then respond (responseStream status200 [(hContentType, "text/event-stream"),
        (hCacheControl, "no-cache"), ("X-Accel-Buffering", "no")] body)
  else respond (empty status503 [])
  where
    admit = atomically $ do
      n <- readTVar slots
      if n >= 16 then pure False else writeTVar slots (n + 1) >> pure True
    releaseSlot ok = if ok then atomically (modifyTVar' slots (subtract 1)) else pure ()

event :: Value -> Builder.Builder
event value = "data: " <> Builder.lazyByteString (encode value) <> "\n\n"

heartbeats :: (Builder.Builder -> IO ()) -> IO ()
heartbeats frame = do
  frame ":\n\n"
  tick <- registerDelay 10000000
  atomically (readTVar tick >>= check)
  heartbeats frame

requestStream :: RequestId -> IO (Either JsonRpcError Value) -> StreamingBody
requestStream ident run write flush = do
  write ":\n\n"
  flush
  withAsync run (\job -> waitForReply job)
  where
    waitForReply job = do
      tick <- registerDelay 1000000
      ready <- atomically $ (Just <$> waitSTM job) `orElse` (readTVar tick >>= check >> pure Nothing)
      case ready of
        Just result -> write (event (response ident result)) >> flush
        Nothing -> write ":\n\n" >> flush >> waitForReply job
