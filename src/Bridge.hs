{-# LANGUAGE NoPolyKinds #-}
{-# LANGUAGE RankNTypes #-}
module Bridge
  ( Bridge, BridgeError (..), withBridge, listTools, callTool, inspect
  ) where

import Config (Duration)
import Control.Concurrent.Async (link, withAsync)
import Control.Concurrent.STM
import Control.Exception (SomeAsyncException, SomeException, displayException, finally, fromException, mask_, tryJust)
import Control.Monad (unless, when)
import Control.Retry (applyAndDelay, capDelay, defaultRetryStatus, exponentialBackoff)
import Data.Aeson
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
data Catalog = Catalog Binary SomeProtocol
data LiveConnection = forall protocol connection. LiveConnection
  (Registry protocol) (Session protocol connection) Catalog

data BridgeError = Unavailable | AuthorizationFailed CallError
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
      attempt <- tryJust synchronous $ withValidatedConnection settings previous $ \live@(LiveConnection _ session catalog) actual ->
        mask_ $ do
          atomically $ do
            open <- sessionOpen session
            unless open (throwSTM (userError "Codex disconnected before catalog publication"))
            writeTVar state (Online live)
          writeIORef published True
          (do
              when (maybe True ((/= protocolOf catalog) . protocolOf) previous) publishChanged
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
cachedCatalog (Online (LiveConnection _ _ catalog)) = Just catalog

protocolOf :: Catalog -> SomeProtocol
protocolOf (Catalog _ protocol) = protocol

withValidatedConnection :: Discovery -> Maybe Catalog -> (LiveConnection -> Text -> IO ()) -> IO ()
withValidatedConnection settings cache use = do
  daemon <- discover settings
  connect settings daemon $ \connection verified -> do
    let identity = daemonIdentity verified
    catalog <- case cache of
      Just previous@(Catalog cached _) | cached == identity -> pure previous
      _ -> Catalog identity <$> generateRegistry settings verified
    withRegistry (protocolOf catalog) $ \registry ->
      use (LiveConnection registry (bindSession registry connection) catalog) (daemonVersion verified)

listTools :: Bridge -> (forall protocol. Tool protocol -> a) -> IO [a]
listTools (Bridge policy state) describe = atomically $ do
  current <- readTVar state
  case current of
    Starting -> retry
    _ -> pure $ case cachedCatalog current of
      Nothing -> []
      Just catalog -> withRegistry (protocolOf catalog) $
        map describe . filter (authorizedMethod policy . toolMethod) . registryTools

callTool :: Duration -> Bridge -> Text -> Object -> IO (Either BridgeError (Outcome Value))
callTool duration (Bridge policy state) name arguments = do
  current <- atomically $ readTVar state >>= \s -> case s of
    Starting -> retry
    _ -> pure s
  case current of
    Online (LiveConnection registry session _) ->
      case authorize policy registry name arguments of
        Left reason -> pure (Left (AuthorizationFailed reason))
        Right request -> Right <$> dispatch duration session request
    _ -> pure (Left Unavailable)

inspect :: Discovery -> (VerifiedDaemon -> IO ()) -> IO ()
inspect settings run = do
  daemon <- discover settings
  connect settings daemon (const run)

connect :: Discovery -> Daemon -> (forall connection. Connection connection -> VerifiedDaemon -> IO ()) -> IO ()
connect settings daemon run = withUnixWebSocket (socketPath daemon) $ \ws -> do
  let wire = RpcWire (WS.receiveData ws) (WS.sendTextData ws)
  withConnection wire report $ \connection -> do
    reply <- initialize connection (experimental settings)
    result <- case reply of
      Responded value -> pure value
      _ -> fail "Codex initialize failed"
    verified <- verifyDaemon daemon result
    initialized connection
    run connection verified
  where
    report DeferredServerRequest =
      hPutStrLn stderr "codex-mcp: deferred Codex server request"
    report (Notification note) =
      when (notificationMethod note == "serverRequest/resolved") $
        hPutStrLn stderr "codex-mcp: Codex resolved a pending client callback"
