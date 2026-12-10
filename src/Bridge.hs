module Bridge
  ( Bridge, BridgeError (..), withBridge, listTools, callTool, inspect
  ) where

import Config (version)
import Control.Concurrent.Async (link, withAsync)
import Control.Concurrent.STM
import Control.Exception (SomeAsyncException, SomeException, displayException, finally, fromException, mask_, tryJust)
import Control.Monad (unless, when)
import Control.Retry (applyAndDelay, capDelay, defaultRetryStatus, exponentialBackoff)
import Data.Aeson
import Data.Aeson.Types (parseEither)
import qualified Data.Map.Strict as Map
import Data.IORef
import Data.Text (Text)
import qualified Data.Text as T
import MCP.Server.JsonRpc (notificationMethod)
import qualified Network.WebSockets as WS
import System.IO (hPutStrLn, stderr)
import Daemon
import Rpc
import Schema
import ToolPolicy
import Transport

data Bridge = Bridge Policy (TVar BridgeState)
data BridgeState = Starting | Offline (Maybe Catalog) | Online LiveConnection
data LiveConnection = LiveConnection Rpc Catalog
data Catalog = Catalog Binary Registry

data BridgeError
  = Unavailable
  | UnknownTool Text
  | InvalidArguments Text
  | RpcError RpcFailure
  deriving (Show, Eq)

withBridge :: Discovery -> Policy -> IO () -> (Bridge -> IO a) -> IO a
withBridge settings policy publishChanged run = do
  state <- newTVarIO Starting
  withAsync (supervise state Nothing defaultRetryStatus) $ \supervisor -> do
    link supervisor
    run (Bridge policy state)
  where
    supervise state previousError retryStatus = do
      previous <- cachedCatalog <$> readTVarIO state
      published <- newIORef False
      attempt <- tryJust synchronous $ withValidatedConnection settings previous $ \live actual ->
        mask_ $ do
          let LiveConnection client catalog = live
          atomically $ do
            open <- rpcOpen client
            unless open (throwSTM (userError "Codex disconnected before catalog publication"))
            writeTVar state (Online live)
          writeIORef published True
          (do
              when (registryOf catalog /= maybe Map.empty registryOf previous) publishChanged
              hPutStrLn stderr ("codex-mcp: connected to " <> T.unpack actual)
              atomically retry
            ) `finally` atomically (writeTVar state (Offline (Just catalog)))
      atomically $ do
        current <- readTVar state
        case current of
          Starting -> writeTVar state (Offline Nothing)
          _ -> pure ()
        -- The successful publish resets the backoff even when the catalog
        -- is reused. Reconnection after a socket failure starts at one second.
      connected <- readIORef published
      let problem = either (Just . formatProblem . displayException) (const Nothing) attempt
      case problem of
        Just message | problem /= previousError -> hPutStrLn stderr ("codex-mcp: " <> message)
        _ -> pure ()
      next <- applyAndDelay (capDelay 8000000 (exponentialBackoff 1000000))
        (if connected then defaultRetryStatus else retryStatus)
      case next of
        Just status -> supervise state problem status
        Nothing -> fail "Reconnect backoff policy ended"

    formatProblem = unlines . takeWhile (/= "HasCallStack backtrace:") . lines

    synchronous :: SomeException -> Maybe SomeException
    synchronous e = case fromException e :: Maybe SomeAsyncException of
      Just _ -> Nothing
      Nothing -> Just e

cachedCatalog :: BridgeState -> Maybe Catalog
cachedCatalog Starting = Nothing
cachedCatalog (Offline cache) = cache
cachedCatalog (Online (LiveConnection _ catalog)) = Just catalog

registryOf :: Catalog -> Registry
registryOf (Catalog _ registry) = registry

withValidatedConnection :: Discovery -> Maybe Catalog -> (LiveConnection -> Text -> IO ()) -> IO ()
withValidatedConnection settings cache use = do
  daemon <- discover settings
  connect settings daemon $ \client actual -> do
    let identity = binary daemon
    catalog <- case cache of
      Just previous@(Catalog cached _) | cached == identity -> pure previous
      _ -> Catalog identity <$> generateRegistry settings daemon
    verifyBinary daemon
    use (LiveConnection client catalog) actual

listTools :: Bridge -> IO [Tool]
listTools (Bridge policy state) = atomically $ do
  current <- readTVar state
  case current of
    Starting -> retry
    _ -> pure $ filter (authorizedMethod policy . toolMethod) $
      maybe [] (Map.elems . registryOf) (cachedCatalog current)

callTool :: Int -> Bridge -> Text -> Object -> IO (Either BridgeError Value)
callTool duration (Bridge policy state) name arguments = do
  current <- atomically $ readTVar state >>= \s -> case s of
    Starting -> retry
    _ -> pure s
  case current of
    Online (LiveConnection client catalog) ->
      case Map.lookup name (registryOf catalog) of
        Just tool | authorizedMethod policy (toolMethod tool) ->
          case decodeArguments (toolCodec tool) arguments of
            Left reason -> pure (Left (InvalidArguments reason))
            Right args -> either (Left . RpcError) Right <$>
              rpcCall duration client (methodText (toolMethod tool)) args
        _ -> pure (Left (UnknownTool name))
    _ -> pure (Left Unavailable)

inspect :: Discovery -> (Daemon -> Text -> IO ()) -> IO ()
inspect settings run = do
  daemon <- discover settings
  connect settings daemon $ \_ actual -> verifyBinary daemon >> run daemon actual

connect :: Discovery -> Daemon -> (Rpc -> Text -> IO ()) -> IO ()
connect settings daemon run = withUnixWebSocket (socketPath daemon) $ \ws -> do
  let wire = RpcWire (WS.receiveData ws) (WS.sendTextData ws)
  withRpc wire report $ \client -> do
    reply <- rpcCall 5000000 client "initialize" (Just initialize)
    result <- either (const (fail "Codex initialize failed")) pure reply
    actual <- either fail pure (parseEither (serverVersion daemon) result)
    rpcNotify client "initialized" Nothing
    run client actual
  where
    initialize = object
      [ "clientInfo" .= object ["name" .= String "codex_mcp_bridge", "version" .= version]
      , "capabilities" .= object ["experimentalApi" .= experimental settings]
      ]
    report (ServerRequest kind _) =
      hPutStrLn stderr ("codex-mcp: deferred Codex callback (" <> show kind <> ")")
    report (Notification note) =
      when (notificationMethod note == "serverRequest/resolved") $
        hPutStrLn stderr "codex-mcp: Codex resolved a pending client callback"
