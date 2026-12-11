{-# LANGUAGE GADTs #-}
module MCP.Runtime
  ( Runtime, Method (..), ResponseMode (..), canStream, Feature (..), Context (..), Era (..), Owner (..)
  , newRuntime, newChanges, markChanged, changes, initializeResult, legacyVersions
  , dispatch, modernVersion, metadata, validateModern, versionKey, complete
  , decode, paramsObject, initializedNote, noParams, unpaged, invalidParams, rpcError, response, notification
  , Listen, listen, listenAck, listChange, runListen
  , Peer, newPeer, reserve, release, stopPeer, cancelRequest, peerClosed, activeCount
  ) where

import Control.Concurrent.STM
import Control.Exception (SomeAsyncException, SomeException, fromException, tryJust)
import Control.Monad (unless, when)
import Data.Aeson hiding (decode)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (Pair, Parser, parseEither)
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import JsonRpc

data Era = Legacy | Modern deriving (Eq)
newtype Owner = Owner Text deriving (Eq, Ord, Show)
data Context = Context { era :: Era, owner :: Owner }

data ResponseMode = Immediate | Cancellable deriving (Eq)

data Method where
  Method :: Text -> ResponseMode -> (Object -> Parser p) -> (Context -> p -> IO (Either JsonRpcError r))
         -> (Context -> r -> Value) -> Method

data Feature = Feature Text Object [Method]
data Runtime = Runtime Object Text (Map.Map Text Method) Object (TVar Integer)

newChanges :: IO (TVar Integer)
newChanges = newTVarIO 0

markChanged :: TVar Integer -> IO ()
markChanged signal = atomically (modifyTVar' signal (+ 1))

changes :: Runtime -> TVar Integer
changes (Runtime _ _ _ _ signal) = signal

newRuntime :: Text -> Text -> Text -> TVar Integer -> [Feature] -> IO Runtime
newRuntime name version instructions signal features = do
  let capabilities = KM.fromList [(Key.fromText key, Object fields) | Feature key fields _ <- features]
      entries = [(method, handler) | Feature _ _ methods <- features, handler@(Method method _ _ _ _) <- methods]
      table = Map.fromList entries
      valid (Feature key _ methods) = not (null methods) &&
        all (\(Method method _ _ _ _) -> (key <> "/") `T.isPrefixOf` method) methods
  unless (length entries == Map.size table && length features == KM.size capabilities && all valid features) $
    fail "Conflicting MCP methods or capabilities"
  pure (Runtime (KM.fromList ["name" .= name, "version" .= version]) instructions table capabilities signal)

modernVersion :: Text
modernVersion = "2026-07-28"

legacyVersions :: [Text]
legacyVersions = currentLegacy : ["2025-06-18", "2025-03-26", "2024-11-05"]

currentLegacy :: Text
currentLegacy = "2025-11-25"

rpcError :: Int -> Text -> JsonRpcError
rpcError code message = JsonRpcError code message Nothing

invalidParams :: Text -> JsonRpcError
invalidParams = rpcError (-32602)

response :: RequestId -> Either JsonRpcError Value -> Value
response i = wireValue True . JsonRpcMessageResponse . JsonRpcResponse i

notification :: Text -> Maybe Value -> Value
notification name = wireValue True . JsonRpcMessageNotification . makeNotification name

decode :: BL.ByteString -> Either JsonRpcError JsonRpcMessage
decode bytes = do
  value <- either (const (Left (rpcError (-32700) "Parse error"))) Right (eitherDecode bytes)
  either (const (Left (rpcError (-32600) "Invalid request"))) Right (parseEither (parseMessage True) value)

paramsObject :: Maybe Value -> Either JsonRpcError Object
paramsObject Nothing = Right KM.empty
paramsObject (Just (Object fields)) = Right fields
paramsObject _ = Left (invalidParams "Expected object parameters")

initializedNote :: JsonRpcNotification -> Bool
initializedNote note = case paramsObject (notificationParams note) of
  Right fields -> KM.null (KM.delete "_meta" fields)
  Left _ -> False

noParams :: Object -> Parser ()
noParams fields = unless (KM.null fields) (fail "Unexpected parameters")

unpaged :: Object -> Parser ()
unpaged fields = do
  cursor <- fields .:? "cursor" :: Parser (Maybe Text)
  when (isJust cursor) (fail "Unknown pagination cursor")
  noParams (KM.delete "cursor" fields)

versionKey :: Key.Key
versionKey = "io.modelcontextprotocol/protocolVersion"

metadata :: Maybe Value -> Object
metadata (Just (Object fields)) = case KM.lookup "_meta" fields of
  Just (Object meta) -> meta
  _ -> KM.empty
metadata _ = KM.empty

validateModern :: Maybe Value -> Either JsonRpcError ()
validateModern raw = do
  let meta = metadata raw
  case KM.lookup versionKey meta of
    Just (String requested) | requested /= modernVersion ->
      Left (JsonRpcError (-32022) "Unsupported protocol version"
         (Just (object ["supported" .= (modernVersion : legacyVersions), "requested" .= requested])))
    Just (String _) -> pure ()
    _ -> Left (invalidParams "Missing protocol version metadata")
  either (const (Left (invalidParams "Invalid client metadata"))) Right $ flip parseEither meta $ \m -> do
    info <- m .: "io.modelcontextprotocol/clientInfo"
    validateInfo info
    _ <- m .: "io.modelcontextprotocol/clientCapabilities" :: Parser Object
    pure ()

validateInfo :: Object -> Parser ()
validateInfo info = do
  _ <- info .: "name" :: Parser Text
  _ <- info .: "version" :: Parser Text
  pure ()

initializeResult :: Runtime -> Maybe Value -> Either JsonRpcError (Text, Value)
initializeResult (Runtime serverInfo instructions _ caps _) raw = do
  fields <- paramsObject raw
  requested <- either (const (Left (invalidParams "Invalid initialize parameters"))) Right $
    flip parseEither fields $ \p -> do
      info <- p .: "clientInfo"
      validateInfo info
      _ <- p .: "capabilities" :: Parser Object
      p .: "protocolVersion"
  let version = if requested `elem` legacyVersions then requested else currentLegacy
  pure (version, object ["protocolVersion" .= version, "capabilities" .= caps, "serverInfo" .= serverInfo,
    "instructions" .= instructions])

complete :: Context -> [Pair] -> Value
complete context fields = object (["resultType" .= String "complete" | era context == Modern] ++ fields)

canStream :: Runtime -> JsonRpcRequest -> Bool
canStream (Runtime _ _ table _ _) request = case Map.lookup (requestMethod request) table of
  Just (Method _ mode _ _ _) -> mode == Cancellable
  Nothing -> False

dispatch :: Runtime -> Context -> JsonRpcRequest -> IO (Either JsonRpcError Value)
dispatch (Runtime serverInfo instructions table caps _) context request
  | name == "ping" = pure (object [] <$ parameters noParams)
  | name == "server/discover" && era context == Modern = pure $
      complete context ["supportedVersions" .= [modernVersion], "capabilities" .= caps,
        "_meta" .= object ["io.modelcontextprotocol/serverInfo" .= serverInfo], "instructions" .= instructions]
      <$ parameters noParams
  | otherwise = case Map.lookup name table of
      Nothing -> pure (Left (rpcError (-32601) "Method not found"))
      Just (Method _ _ parse run encodeResult) -> case parameters parse of
        Left err -> pure (Left err)
        Right input -> do
          result <- tryJust synchronous (run context input)
          pure $ either (const (Left (rpcError (-32603) "Internal error")))
            (fmap (encodeResult context)) result
  where
    name = requestMethod request
    parameters :: (Object -> Parser a) -> Either JsonRpcError a
    parameters parser = paramsObject (requestParams request) >>= \fields ->
      either (const (Left (invalidParams "Invalid method parameters"))) Right
        (parseEither parser (KM.delete "_meta" fields))
    synchronous :: SomeException -> Maybe ()
    synchronous err = case fromException err :: Maybe SomeAsyncException of
      Just _ -> Nothing
      Nothing -> Just ()

data Listen = Listen RequestId Bool

listen :: Runtime -> JsonRpcRequest -> Either JsonRpcError Listen
listen (Runtime _ _ _ caps _) req = do
  params <- paramsObject (requestParams req)
  either (const (Left (invalidParams "Invalid notification filter"))) Right $
    flip parseEither params $ \fields -> do
      f <- fields .: "notifications"
      wantsTools <- f .:? "toolsListChanged" .!= False
      pure (Listen (requestId req) (wantsTools && KM.member "tools" caps))

listenAck :: Listen -> Value
listenAck (Listen ident tools) = notification "notifications/subscriptions/acknowledged" $
  Just (Object (KM.insert "notifications" (object ["toolsListChanged" .= tools]) (listenMeta ident)))

listenMeta :: RequestId -> Object
listenMeta ident = KM.singleton "_meta" (object ["io.modelcontextprotocol/subscriptionId" .= ident])

listChange :: Maybe RequestId -> Value
listChange ident = notification "notifications/tools/list_changed" (Object . listenMeta <$> ident)

runListen :: Runtime -> Listen -> IO () -> (Value -> IO ()) -> IO ()
runListen runtime sub@(Listen ident tools) stop write = do
  previous <- readTVarIO (changes runtime)
  write (listenAck sub)
  if tools then loop previous else stop
  where
    loop old = do
      next <- atomically $ do
        current <- readTVar (changes runtime)
        check (current /= old)
        pure current
      write (listChange (Just ident))
      loop next

data Peer = Peer (TVar Bool) (TVar (Map.Map RequestId (TVar Bool)))
newPeer :: STM Peer
newPeer = Peer <$> newTVar False <*> newTVar Map.empty

reserve :: Peer -> RequestId -> STM (Maybe (TVar Bool))
reserve (Peer closed pending) ident = do
  done <- readTVar closed
  active <- readTVar pending
  if done || Map.size active >= 32 || Map.member ident active then pure Nothing else do
    cancelled <- newTVar False
    writeTVar pending (Map.insert ident cancelled active)
    pure (Just cancelled)

release :: Peer -> RequestId -> STM ()
release (Peer _ pending) ident = modifyTVar' pending (Map.delete ident)

peerClosed :: Peer -> STM ()
peerClosed (Peer closed _) = readTVar closed >>= check

activeCount :: Peer -> STM Int
activeCount (Peer _ pending) = Map.size <$> readTVar pending

stopPeer :: Peer -> STM ()
stopPeer (Peer closed _) = writeTVar closed True

cancelRequest :: Peer -> JsonRpcNotification -> STM ()
cancelRequest (Peer _ pending) note =
  case paramsObject (notificationParams note) >>= either (const (Left (invalidParams "Invalid cancellation"))) Right
       . parseEither (.: "requestId") of
    Right ident -> do
      active <- readTVar pending
      mapM_ (flip writeTVar True) (Map.lookup ident active)
    Left _ -> pure ()
