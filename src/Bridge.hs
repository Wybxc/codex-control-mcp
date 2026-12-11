module Bridge
  ( Bridge, BridgeError (..), Outcome (..), FailureReason (..), withBridge, listTools, callTool, inspect
  , BridgeSnapshot (..), bridgeSnapshot
  , schemaReportFromDirectory, inspectSchema
  ) where

import Config (Duration)
import Control.Concurrent.Async (link, withAsync)
import Control.Concurrent.STM
import Control.Exception (SomeAsyncException, SomeException, displayException, finally, fromException, mask_, tryJust)
import Control.Monad (forM_, unless, when)
import Control.Retry (applyAndDelay, capDelay, defaultRetryStatus, exponentialBackoff)
import Data.Aeson
import Data.IORef
import Data.List (find)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import MCP.Server.JsonRpc (errorCode, notificationMethod)
import qualified Network.WebSockets as WS
import System.IO (hPutStrLn, stderr)
import Daemon
import Rpc
import Schema
import SchemaDocument (loadDocuments)
import ToolPolicy (controlMethods, toolNameFor)
import Transport

newtype Bridge = Bridge (TVar BridgeState)
data BridgeState = Starting | Offline (Maybe Catalog) | Online LiveConnection
data Catalog = Catalog Binary Text Compilation
data LiveConnection = LiveConnection Connection Catalog

data BridgeSnapshot
  = StartingSnapshot
  | OfflineSnapshot (Maybe (Text, Compilation))
  | OnlineSnapshot Text Compilation

bridgeSnapshot :: Bridge -> IO BridgeSnapshot
bridgeSnapshot (Bridge state) = snapshot <$> readTVarIO state
  where
    snapshot Starting = StartingSnapshot
    snapshot (Offline cache) = OfflineSnapshot (summary <$> cache)
    snapshot (Online (LiveConnection _ (Catalog _ actual compilation))) = OnlineSnapshot actual compilation
    summary (Catalog _ actual compilation) = (actual, compilation)

data BridgeError = Unavailable | AdmissionFailed CallError
  deriving (Show, Eq)

withBridge :: Discovery -> IO () -> (Bridge -> IO a) -> IO a
withBridge settings publishChanged run = do
  state <- newTVarIO Starting
  withAsync (supervise state Nothing defaultRetryStatus) $ \supervisor -> do
    link supervisor
    run (Bridge state)
  where
    supervise state previousError retryStatus = do
      previous <- cachedCatalog <$> readTVarIO state
      published <- newIORef False
      attempt <- tryJust synchronous $ withValidatedConnection settings previous $ \live@(LiveConnection connection catalog) actual ->
        mask_ $ do
          atomically $ do
            open <- connectionOpen connection
            unless open (throwSTM (userError "Codex disconnected before catalog publication"))
            writeTVar state (Online live)
          writeIORef published True
          (do
              logLine ("connected to Codex " <> actual)
              forM_ (catalogDiagnostics (compilationOf catalog)) logLine
              when (interfaceChanged previous catalog) publishChanged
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
registryOf = executableRegistry . compilationOf

compilationOf :: Catalog -> Compilation
compilationOf (Catalog _ _ compilation) = compilation

interfaceChanged :: Maybe Catalog -> Catalog -> Bool
interfaceChanged Nothing catalog = not (null (registryTools (registryOf catalog)))
interfaceChanged (Just old@(Catalog oldBinary _ _)) new@(Catalog newBinary _ _) =
  oldBinary /= newBinary && not (sameToolInterface (registryOf old) (registryOf new))

logLine :: Text -> IO ()
logLine = TIO.hPutStrLn stderr . ("codex-mcp: " <>)

withValidatedConnection :: Discovery -> Maybe Catalog -> (LiveConnection -> Text -> IO ()) -> IO ()
withValidatedConnection settings cache use = do
  daemon <- discover settings
  connect settings daemon $ \connection verified -> do
    let identity = daemonIdentity verified
    catalog <- case cache of
      Just previous@(Catalog cached _ _) | cached == identity -> pure previous
      _ -> Catalog identity (daemonVersion verified) <$> withSchemaDocuments settings verified compileCatalog
    use (LiveConnection connection catalog) (daemonVersion verified)

awaitReady :: TVar BridgeState -> STM BridgeState
awaitReady state = do
  current <- readTVar state
  case current of
    Starting -> retry
    _ -> pure current

listTools :: Bridge -> IO [ExecutableTool]
listTools (Bridge state) =
  maybe [] (registryTools . registryOf) . cachedCatalog <$> readTVarIO state

callTool :: Duration -> Bridge -> Text -> Object -> IO (Either BridgeError (Outcome Value))
callTool duration (Bridge state) name arguments = do
  current <- atomically (awaitReady state)
  case current of
    Online live -> invoke duration live name arguments
    _ -> pure (Left Unavailable)

-- The only production path for ordinary requests uses the catalog paired
-- with this connection after its daemon handshake.
invoke :: Duration -> LiveConnection -> Text -> Object -> IO (Either BridgeError (Outcome Value))
invoke duration (LiveConnection connection catalog) name arguments =
  case lookupTool name (registryOf catalog) of
    Nothing -> pure (Left (AdmissionFailed unavailable))
    Just tool -> case admit tool arguments of
      Left reason -> pure (Left (AdmissionFailed reason))
      Right request -> Right <$> dispatch duration connection request
  where
    unavailable = case find ((== name) . toolNameFor) (Map.keys controlMethods) of
      Just method -> case controlSelection method (compilationOf catalog) of
        Unsupported reason -> IncompatibleControl ("This control is incompatible with the current Codex schema. " <> T.pack reason)
        Missing -> IncompatibleControl "This control is absent from the current Codex schema. Check codex_help for version and mode."
        _ -> UnknownTool name
      Nothing -> UnknownTool name

inspect :: Discovery -> (VerifiedDaemon -> IO ()) -> IO ()
inspect settings run = do
  daemon <- discover settings
  connect settings daemon (const run)

schemaReportFromDirectory :: FilePath -> IO [Value]
schemaReportFromDirectory directory = do
  documents <- loadDocuments directory
  either (ioError . userError) (pure . catalogReport) (compileCatalog documents)

inspectSchema :: Discovery -> ([Value] -> IO ()) -> IO ()
inspectSchema settings use = inspect settings $ \daemon ->
  withSchemaDocuments settings daemon (fmap catalogReport . compileCatalog) >>= use

connect :: Discovery -> Daemon -> (Connection -> VerifiedDaemon -> IO ()) -> IO ()
connect settings daemon run = withUnixWebSocket (socketPath daemon) $ \ws -> do
  let wire = RpcWire (WS.receiveData ws) (WS.sendTextData ws)
  withConnection wire report $ \connection -> do
    reply <- initialize connection (experimental settings)
    result <- case reply of
      Responded value -> pure value
      Rejected err -> fail ("Codex rejected initialization with RPC error " <> show (errorCode err))
      NotDispatched reason -> fail ("Codex initialization was not sent: " <> show reason)
      Indeterminate reason -> fail ("Codex initialization did not complete: " <> show reason)
    verified <- verifyDaemon daemon result
    initialized connection
    run connection verified
  where
    report DeferredServerRequest =
      hPutStrLn stderr "codex-mcp: deferred Codex server request"
    report (Notification note) =
      when (notificationMethod note == "serverRequest/resolved") $
        hPutStrLn stderr "codex-mcp: Codex resolved a pending client callback"
