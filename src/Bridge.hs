module Bridge
  ( Bridge, BridgeError (..), withBridge, listTools, callTool, inspect
  ) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (link, withAsync)
import Control.Concurrent.STM
import Control.Exception (SomeAsyncException, SomeException, displayException, finally, fromException, mask_, tryJust)
import Control.Monad (when)
import Data.Aeson
import Data.Aeson.Types (parseEither)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import MCP.Server.JsonRpc (notificationMethod, requestMethod)
import qualified Network.WebSockets as WS
import System.IO (hPutStrLn, stderr)
import Daemon
import Rpc
import Schema
import Transport

newtype Bridge = Bridge (TVar BridgeState)

data BridgeState = BridgeState
  { generation :: Integer
  , active :: Maybe Connection
  , catalog :: Maybe (Binary, Registry)
  , starting :: Bool
  }

data Connection = Connection
  { rpc :: Rpc
  , version :: Text
  , registry :: Registry
  }

data BridgeError
  = Unavailable
  | UnknownTool Text
  | InvalidArguments Text
  | RpcError RpcFailure
  deriving (Show, Eq)

withBridge :: Discovery -> Policy -> IO () -> (Bridge -> IO a) -> IO a
withBridge settings policy publishChanged run = do
  state <- newTVarIO (BridgeState 0 Nothing Nothing True)
  withAsync (supervise state Nothing 1000000) $ \supervisor -> do
    link supervisor
    run (Bridge state)
  where
    supervise state previousError retryDelay = do
      lastGeneration <- generation <$> readTVarIO state
      attempt <- tryJust synchronous $ do
        daemon <- discover settings
        connect settings daemon $ \client actual -> do
          cached <- catalog <$> readTVarIO state
          tools <- case cached of
            Just (previous, tools) | previous == binary daemon -> pure tools
            _ -> visibleTools policy <$> generateRegistry settings daemon
          verifyBinary daemon
          let connection = Connection client actual tools
          announce state daemon connection $ atomically retry
      currentGeneration <- atomically $ do
        modifyTVar' state (\s -> s {starting = False})
        generation <$> readTVar state
      let problem = either (Just . formatProblem . displayException) (const Nothing) attempt
          reconnected = currentGeneration /= lastGeneration
          delay = if reconnected then 1000000 else retryDelay
          nextDelay = if reconnected then 1000000 else min 8000000 (retryDelay * 2)
      case problem of
        Just message | reconnected || problem /= previousError ->
          hPutStrLn stderr ("codex-mcp: " <> message)
        _ -> pure ()
      threadDelay delay
      supervise state problem nextDelay
    announce state daemon connection hold = mask_ $ do
      epoch <- atomically $ do
        previous <- readTVar state
        let epoch = generation previous + 1
            tools = registry connection
            changed = maybe Map.empty snd (catalog previous) /= tools
        writeTVar state (BridgeState epoch (Just connection) (Just (binary daemon, tools)) False)
        pure (epoch, changed)
      let (current, changed) = epoch
          offline s | generation s == current = s {active = Nothing}
                    | otherwise = s
      (when changed publishChanged >>
       hPutStrLn stderr ("codex-mcp: connected to " <> T.unpack (version connection)) >>
       hold) `finally` atomically (modifyTVar' state offline)

    formatProblem = unlines . takeWhile (/= "HasCallStack backtrace:") . lines

    synchronous :: SomeException -> Maybe SomeException
    synchronous e = case fromException e :: Maybe SomeAsyncException of
      Just _ -> Nothing
      Nothing -> Just e

listTools :: Bridge -> IO [Tool]
listTools (Bridge state) = atomically $ do
  current <- readTVar state
  check (not (starting current))
  pure (maybe [] (Map.elems . snd) (catalog current))

callTool :: Int -> Bridge -> Text -> Object -> IO (Either BridgeError Value)
callTool duration (Bridge state) name arguments = do
  current <- atomically $ do
    s <- readTVar state
    check (not (starting s))
    pure (active s)
  case current of
    Nothing -> pure (Left Unavailable)
    Just connection -> case Map.lookup name (registry connection) of
      Nothing -> pure (Left (UnknownTool name))
      Just tool -> case rpcArguments tool arguments of
        Left e -> pure (Left (InvalidArguments e))
        Right args -> either (Left . RpcError) Right <$>
          rpcCall duration (rpc connection) (toolMethod tool) args

inspect :: Discovery -> (Daemon -> Text -> IO ()) -> IO ()
inspect settings run = do
  daemon <- discover settings
  connect settings daemon (\_ actual -> run daemon actual)

connect :: Discovery -> Daemon -> (Rpc -> Text -> IO ()) -> IO ()
connect settings daemon run = withUnixWebSocket (socketPath daemon) $ \ws -> do
  let wire = RpcWire (WS.receiveData ws) (WS.sendTextData ws)
  withRpc wire report $ \client -> do
    reply <- rpcCall 5000000 client "initialize" (Just initialize)
    result <- either (fail . ("Codex initialize failed: " <>) . show) pure reply
    actual <- either fail pure (parseEither (serverVersion daemon) result)
    rpcNotify client "initialized" Nothing
    run client actual
  where
    initialize = object
      [ "clientInfo" .= object ["name" .= String "codex_mcp_bridge", "version" .= String "0.1.0"]
      , "capabilities" .= object ["experimentalApi" .= experimental settings]
      ]
    report (ServerRequest req) =
      hPutStrLn stderr ("codex-mcp: received Codex client callback " <> T.unpack (requestMethod req))
    report (Notification note) =
      when (notificationMethod note == "serverRequest/resolved") $
        hPutStrLn stderr "codex-mcp: Codex resolved a pending client callback"
