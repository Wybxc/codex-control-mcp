module Bridge
  ( Bridge, BridgeError (..), CallResult (..), MethodAvailability (..), Outcome (..), FailureReason (..), withBridge, withBridgeEvents, listTools, callTool, inspect
  , BridgeSnapshot (..), bridgeSnapshot
  , schemaReportFromDirectory, inspectSchema
  ) where

import qualified CodexEvents as Events
import CodexReconcile (withReconciliation)
import Config (Duration)
import Control.Concurrent.Async (link, withAsync)
import Control.Concurrent.STM
import Control.Exception (SomeAsyncException, SomeException, bracket, displayException, finally, fromException, mask_, tryJust)
import Control.Monad (forM_, unless, when)
import Control.Retry (applyAndDelay, capDelay, defaultRetryStatus, exponentialBackoff)
import Data.Aeson
import qualified Data.Aeson.KeyMap as KM
import Data.IORef
import Data.List (find)
import Data.Foldable (for_)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Time.Clock (getCurrentTime)
import JsonRpc (errorCode, notificationMethod)
import qualified Network.WebSockets as WS
import System.IO (hPutStrLn, stderr)
import Daemon
import Rpc
import Schema
import SchemaDocument (loadDocuments)
import ToolPolicy (controlMethods, toolNameFor)
import Transport
import qualified TurnControl as Turn
import TurnObserver

newtype Bridge = Bridge (TVar BridgeState)
data BridgeState = Starting | Offline (Maybe Catalog) | Online LiveConnection
data Catalog = Catalog Binary Text Compilation (Maybe (Events.EventCatalog, [Text]))
data LiveConnection = LiveConnection Connection Catalog

data BridgeSnapshot
  = StartingSnapshot
  | OfflineSnapshot (Maybe (Text, Compilation))
  | OnlineSnapshot Text Compilation (Map.Map Text MethodAvailability)

bridgeSnapshot :: Bridge -> IO BridgeSnapshot
bridgeSnapshot (Bridge state) = atomically $ do
  current <- readTVar state
  case current of
    Starting -> pure StartingSnapshot
    Offline cache -> pure (OfflineSnapshot (summary <$> cache))
    Online (LiveConnection connection catalog@(Catalog _ actual compilation _)) -> do
      open <- connectionOpen connection
      if open then OnlineSnapshot actual compilation <$> methodAvailability connection
              else pure (OfflineSnapshot (Just (summary catalog)))
  where
    summary (Catalog _ actual compilation _) = (actual, compilation)

data BridgeError
  = Unavailable
  | AdmissionFailed CallError
  | ObservationCapacity ThreadId
  | UnexpectedReply (Maybe ThreadId) Text
  deriving (Show, Eq)

data CallResult = CallResult (Maybe ThreadId) (Outcome Value)

withBridge :: Discovery -> IO () -> (Bridge -> IO a) -> IO a
withBridge settings = withBridgeEvents settings Nothing

withBridgeEvents :: Discovery -> Maybe Events.Capture -> IO () -> (Bridge -> IO a) -> IO a
withBridgeEvents settings eventCapture publishChanged run = do
  state <- newTVarIO Starting
  withAsync (supervise state Nothing defaultRetryStatus) $ \supervisor -> do
    link supervisor
    run (Bridge state)
  where
    supervise state previousError retryStatus = do
      previous <- cachedCatalog <$> readTVarIO state
      published <- newIORef False
      attempt <- tryJust synchronous $ withValidatedConnection settings eventCapture previous $ \live@(LiveConnection connection catalog) actual ->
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
compilationOf (Catalog _ _ compilation _) = compilation

interfaceChanged :: Maybe Catalog -> Catalog -> Bool
interfaceChanged Nothing catalog = not (null (registryTools (registryOf catalog)))
interfaceChanged (Just old@(Catalog oldBinary _ _ _)) new@(Catalog newBinary _ _ _) =
  oldBinary /= newBinary && not (sameToolInterface (registryOf old) (registryOf new))

logLine :: Text -> IO ()
logLine = TIO.hPutStrLn stderr . ("codex-mcp: " <>)

withValidatedConnection :: Discovery -> Maybe Events.Capture -> Maybe Catalog -> (LiveConnection -> Text -> IO ()) -> IO ()
withValidatedConnection settings observer cache use = do
  daemon <- discover settings
  connect settings daemon $ \connection verified -> do
    let identity = daemonIdentity verified
    catalog <- case cache of
      Just previous@(Catalog cached _ _ _) | cached == identity -> pure previous
      _ -> withSchemaDocuments settings verified $ \documents -> do
        compilation <- compileCatalog documents
        pure (Catalog identity (daemonVersion verified) compilation (Events.compileEvents documents <$ observer))
    let run = use (LiveConnection connection catalog) (daemonVersion verified)
    case (observer, catalog) of
      (Just destination, Catalog _ _ _ (Just (eventCatalog, diagnostics))) -> do
        for_ diagnostics (logLine . ("event source: " <>))
        bracket (atomically (Events.beginCapture destination eventCatalog)) (atomically . snd) $ \(publish, _) ->
          withReconciliation connection (registryOf catalog) publish (Events.reconciliationDrop destination) $ \schedule -> do
            atomically $ setIngress connection $ \message -> for_ (Events.project eventCatalog message) $ \signal -> do
              now <- getCurrentTime
              atomically (publish now now signal >> schedule signal)
            run `finally` atomically (setIngress connection (const (pure ())))
      _ -> run

awaitReady :: TVar BridgeState -> STM BridgeState
awaitReady state = do
  current <- readTVar state
  case current of
    Starting -> retry
    _ -> pure current

listTools :: Bridge -> IO [ExecutableTool]
listTools (Bridge state) =
  maybe [] (registryTools . registryOf) . cachedCatalog <$> readTVarIO state

callTool :: Duration -> Bridge -> Text -> Object -> IO (Either BridgeError CallResult)
callTool duration (Bridge state) name arguments
  | name == Turn.waitName = case Turn.parseWait arguments of
      Left reason -> pure (Left (AdmissionFailed reason))
      Right (budget, key) -> do
        initial <- atomically currentConnection
        Right . CallResult Nothing . Responded <$> Turn.waitForTurn duration currentConnection initial emptyKnowledge key budget
  | otherwise = do
      current <- atomically (awaitReady state)
      case current of
        Online live -> invoke live
        _ -> pure (Left Unavailable)
  where
    currentConnection = do
      current <- readTVar state
      case current of
        Online (LiveConnection connection catalog) -> do
          open <- connectionOpen connection
          pure (if open then Just (connection, registryOf catalog) else Nothing)
        _ -> pure Nothing

    -- Compose only controls already admitted against this connection's catalog.
    invoke (LiveConnection connection catalog) =
      let registry = registryOf catalog
          native = dispatch duration connection
          observer = turnObserver connection
          submit budget thread request = do
            outcome <- watchSubmission observer thread $ \submission -> do
              result <- native request
              traverseSubmission thread submission result
            case outcome of
              Nothing -> pure (Left (ObservationCapacity thread))
              Just (Left err) -> pure (Left err)
              Just (Right (Left result)) -> pure (Right (CallResult (Just thread) result))
              Just (Right (Right (turn, acknowledged))) ->
                let key = TurnKey thread (nativeTurnId turn) in
                Right . CallResult Nothing . Responded <$>
                  Turn.waitForTurn duration currentConnection (Just (connection, registry)) acknowledged key budget
          traverseSubmission thread submission result = case result of
            Responded value -> case parseStartedTurn value of
              Nothing -> pure (Left (UnexpectedReply (Just thread)
                "Codex acknowledged submission but returned an unrecognized turn. Inspect the thread before submitting again."))
              Just turn -> do
                acknowledged <- atomically (acknowledgeTurn submission turn)
                pure (Right (Right (turn, acknowledged)))
            _ -> pure (Right (Left result))
          start tool = case Turn.parseStart tool arguments of
            Left reason -> pure (Left (AdmissionFailed reason))
            Right (budget, Turn.Existing thread request) -> submit budget thread request
            Right (budget, Turn.NewThread fields) ->
              case lookupTool "codex_thread_start" registry of
                Nothing -> pure (Left (AdmissionFailed (IncompatibleControl
                  "Automatic thread creation is unavailable. Supply an existing threadId.")))
                Just create -> case admitObject create KM.empty of
                  Left reason -> pure (Left (AdmissionFailed reason))
                  Right request -> do
                    result <- native request
                    case result of
                      Responded value -> case parseCreatedThread value of
                        Nothing -> pure (Left (UnexpectedReply Nothing
                          "Codex may have created a thread but returned an unrecognized ID. Inspect codex_thread_list."))
                        Just thread -> case admit tool (KM.insert "threadId" (toJSON thread) fields) of
                          Left _ -> pure (Left (UnexpectedReply (Just thread)
                            "Codex created the thread but its ID could not be admitted by turn/start."))
                          Right admitted -> submit budget thread admitted
                      _ -> pure (Right (CallResult Nothing result))
      in case lookupTool name registry of
           Nothing -> pure (Left (AdmissionFailed (unavailable catalog)))
           Just tool | name == "codex_turn_start" -> start tool
                     | otherwise -> case admit tool arguments of
                         Left reason -> pure (Left (AdmissionFailed reason))
                         Right request -> Right . CallResult Nothing <$> native request

    unavailable catalog = case find ((== name) . toolNameFor) (Map.keys controlMethods) of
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
