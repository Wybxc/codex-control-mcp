module WebhookEgressTests (fixtureTest) where

import qualified CodexEvents as Codex
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (cancel, link, withAsync)
import Control.Concurrent.STM
import Control.Exception (IOException, bracket, finally, try)
import Control.Monad (forM_)
import qualified Data.Aeson.KeyMap as KM
import Data.Char (toLower)
import Data.List (isInfixOf, isPrefixOf)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time.Clock (getCurrentTime)
import qualified EventsTests as Events
import MCP.Callback
import MCP.Egress
import qualified MCP.Events as Runtime
import WebhookEgress (relay, runEgressWith)
import MCP.Webhook
import Network.Socket
import Network.Socket.ByteString (recv, sendAll)
import System.Directory (canonicalizePath, createFileLink, findExecutable)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (ExitSuccess))
import System.FilePath ((</>))
import System.IO (hGetLine, hWaitForInput)
import System.IO.Temp (withTempDirectory)
import System.Process
import System.Timeout (timeout)
import Test.Tasty (TestTree)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

fixtureTest :: IO [TestTree]
fixtureTest = do
  enabled <- (== Just "1") <$> lookupEnv "CODEX_MCP_TEST_WEBHOOK_LOOPBACK"
  pure $ testCase "egress relay preserves a response after request EOF" halfClose :
    [testCase "system curl and trusted egress reach a separate TLS origin" fixture | enabled]

halfClose :: IO ()
halfClose = do
  let pair = bracket (socketPair AF_UNIX Stream defaultProtocol) (\(a,b) -> close a >> close b)
  pair $ \(client, incoming) -> pair $ \(outgoing, origin) ->
    withAsync (relay incoming outgoing) $ \_ -> do
      sendAll client "q"
      shutdown client ShutdownSend
      timeout 1000000 (recv origin 1) >>= (@?= Just "q")
      timeout 1000000 (recv origin 1) >>= (@?= Just "")
      sendAll origin "r"
      shutdown origin ShutdownSend
      timeout 1000000 (recv client 1) >>= (@?= Just "r")

fixture :: IO ()
fixture = do
  root <- canonicalizePath "/tmp"
  withTempDirectory root "cme" runFixture

runFixture :: FilePath -> IO ()
runFixture dir = do
  let script = (proc "python3" ["test/fixtures/webhook-egress.py", dir]) {std_out = CreatePipe}
  withCreateProcess script $ \_ out _ _ -> do
    logHandle <- maybe (fail "Expected fixture output") pure out
    let getLineWithin = timeout 5000000 (hGetLine logHandle) >>= maybe (fail "Missing fixture output") pure
        expectLine line = getLineWithin >>= (@?= line)
        quiet = hWaitForInput logHandle 150 >>= (@?= False)
    port4 <- getLineWithin
    port6 <- getLineWithin
    dials <- newTQueueIO
    replies <- newTQueueIO
    started <- newEmptyTMVarIO
    stopped <- newEmptyTMVarIO
    let v4 = SockAddrInet (read port4) (tupleToHostAddress (127,0,0,1))
        v6 = SockAddrInet6 (read port6) 0 (tupleToHostAddress6 (0,0,0,0,0,0,0,1)) 0
        refusedV6 = SockAddrInet6 (read port4) 0 (tupleToHostAddress6 (0,0,0,0,0,0,0,1)) 0
        fake = SockAddrInet 443 (tupleToHostAddress (198,18,0,1))
        public4 = SockAddrInet 443 (tupleToHostAddress (1,1,1,1))
        public6 n = SockAddrInet6 443 0 (tupleToHostAddress6 (0x2606,0x4700,0,0,0,0,0,n)) 0
        first6 = public6 1
        next6 = public6 2
        slow6 = public6 3
        ca = Just (dir </> "ca.pem")
        socketPath = dir </> "p.sock"
        -- Translate only the approved candidate passed to connect. Never
        -- allow even a failed test to dial a non-fixture Internet address.
        block = (atomically (putTMVar started ()) >> atomically retry)
          `finally` atomically (putTMVar stopped ())
        fixtureDial approved = do
          let chosen = publicSocketAddress approved
          atomically (writeTQueue dials chosen)
          if chosen == slow6 then block else maybe (assertFailure "Unexpected dial candidate") pure
            (lookup chosen [(public4, v4), (first6, refusedV6), (next6, v6)])
        expectDials expected = atomically (flushTQueue dials) >>= (@?= expected)
        resolve host = case host of
          "v6.test" -> pure [next6]
          "callback.test" -> fromMaybe [first6, next6, public4] <$> atomically (tryReadTQueue replies)
          "wrong.test" -> pure [public4]
          "empty.test" -> pure []
          "mixed.test" -> pure [public4, fake]
          "slow.test" -> block
          "dial.test" -> pure [slow6, public4]
          _ -> fail "fixture DNS error"
        want4 host = expectLine ("destination 127.0.0.1 " ++ port4) >> expectLine ("SNI " ++ host)
        expectCallback = want4 "callback.test" >> expectDials [first6, public4]
        loadReady = do
          loaded <- try (trustedSocket socketPath)
          case loaded of
            Right egress -> pure egress
            Left (_ :: IOException) -> threadDelay 20000 >> loadReady
    key <- maybe (fail "Expected fixture key") pure (signingKey "whsec_AAECAwQFBgcICQoLDA0ODxAREhMUFRYX")
    let verifyAt post url = getTarget url >>= \target -> verify post target "sub-test" key
    verifyAt (curlPostWith ca (Local (const (pure [fake])))) "https://callback.test/verify" >>= (@?= Left (DnsRejected DnsNonPublicIPv4))
    withAsync (runEgressWith resolve fixtureDial socketPath) $ \server -> do
      link server
      egress <- timeout 3000000 loadReady >>= maybe (fail "Egress did not start") pure
      binary <- findExecutable "codex-mcp" >>= maybe (fail "Expected test executable") pure
      let linked = dir </> "other.sock"
      createFileLink socketPath linked
      loadAlias <- try (trustedSocket linked)
      case loadAlias of
        Left (_ :: IOException) -> pure ()
        Right _ -> fail "Expected symlinked egress socket to be rejected"
      let startBridge = (proc binary ["serve", "stdio", "--codex", "/dev/null/codex", "--private-events-state", dir,
            "--trusted-webhook-egress-socket", socketPath]) {env = Just []}
          hello = "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{\"protocolVersion\":\"2025-11-25\","
            ++ "\"capabilities\":{},\"clientInfo\":{\"name\":\"fixture\",\"version\":\"1\"}}}\n"
      (cliStatus, response, _) <- readCreateProcessWithExitCode startBridge hello
      assertBool "Events enabled with explicit egress under env -i" (cliStatus == ExitSuccess && "\"events\":{}" `isInfixOf` response)
      let post = curlPostWith ca egress
          sendAt url = getTarget url >>= \target -> post target "sub-test" "evt-test" [key] "{}"
      verifyAt post "https://callback.test:443/verify" >>= (@?= Right ())
      expectCallback
      verifyAt post "https://v6.test/verify" >>= (@?= Right ())
      expectLine ("destination ::1 " ++ port6)
      expectLine "SNI v6.test"
      expectDials [next6]
      forM_ ["https://empty.test/verify", "https://mixed.test/verify", "https://lookup-failure.test/verify"] $ \url ->
        verifyAt post url >>= (@?= Left TrustedEgressFailed)
      expectDials []
      forM_ [("https://slow.test/verify", []), ("https://dial.test/verify", [slow6])] $ \(url, expected) ->
        withAsync (verifyAt post url) $ \pending -> do
          timeout 3000000 (atomically (takeTMVar started)) >>= (@?= Just ())
          timeout 600000 (cancel pending >> atomically (takeTMVar stopped)) >>= (@?= Just ())
          expectDials expected
      quiet
      target <- getTarget "https://callback.test/verify"
      post target "bad\nheader" "evt-fixture" [key] "{}" >>= (@?= Left ConnectionFailed)
      expectDials []
      verifyAt post "https://wrong.test/verify" >>= (@?= Left TlsFailed)
      want4 "wrong.test"
      expectDials [public4]
      verifyAt (curlPostWith Nothing egress) "https://callback.test/verify" >>= (@?= Left TlsFailed)
      expectCallback
      sendAt "https://callback.test/redirect" >>= (@?= Left RedirectRejected)
      expectCallback
      quiet
      large <- sendAt "https://callback.test/large"
      assertBool "oversized response body is discarded" (large `elem` [Left ResponseTooLarge, Right (200, "")])
      expectCallback
      verifyAt post "https://callback.test/oversized-echo" >>= (@?= Left ChallengeFailed)
      expectCallback
      sendAt "https://callback.test/gone" >>= (@?= Right (410, ""))
      expectCallback
      withAsync (sendAt "https://callback.test/stall") $ \attempt -> do
        expectCallback
        expectLine "waiting"
        timeout 2000000 (cancel attempt >> expectLine "closed") >>= (@?= Just ())
      sendAt "https://callback.test/stall" >>= (@?= Left CallbackTimeout)
      expectCallback
      expectLine "waiting"
      expectLine "closed"
      Events.withCatalog $ \state catalog -> do
        Runtime.withEvents state Events.testOwner post $ \events -> do
          _ <- atomically (Codex.beginCapture (Runtime.capture events) catalog)
          runtime <- Events.eventRuntime events
          Events.subscribe runtime Codex.Finished KM.empty "https://callback.test/event"
          expectCallback
        Runtime.withEvents state Events.testOwner post $ \events -> do
          (emit, _) <- atomically (Codex.beginCapture (Runtime.capture events) catalog)
          -- The first POST loses its reply. A fresh lookup on retry returns
          -- only IPv6. The tunnel must not replay onto the unused candidate.
          atomically (mapM_ (writeTQueue replies) [[public4, next6], [next6]])
          now <- getCurrentTime
          atomically (emit now now (Codex.Turn "thread" "t1" "completed"))
          want4 "callback.test"
          event <- getLineWithin
          assertBool "the TLS origin received a signed event" ("event evt_" `isPrefixOf` event)
          expectLine ("destination ::1 " ++ port6)
          expectLine "SNI callback.test"
          expectLine event
          expectDials [public4, next6]
          hWaitForInput logHandle 700 >>= (@?= False)
          atomically (writeTQueue replies [public4, fake])
          verifyAt post "https://callback.test/verify" >>= (@?= Left TrustedEgressFailed)
          expectDials []
      cancel server
      verifyAt post "https://callback.test/verify" >>= (@?= Left TrustedEgressFailed)
      quiet
    -- Calibrate the direct curl pin separately with loopback in place of the
    -- public answers. The production policy rejects these loopback addresses.
    readCreateProcessWithExitCode ((proc "/usr/bin/curl"
      ["--disable", "--silent", "--proxy", "", "--noproxy", "*", "--cacert", dir </> "ca.pem"
      ,"--resolve", "CALLBACK.test:" ++ port4 ++ ":[::1],127.0.0.1", "--max-time", "4"
      ,"https://CALLBACK.test:" ++ port4 ++ "/pin"]) {env = Just []}) "" >>= (@?= (ExitSuccess, "pinned", ""))
    expectLine ("destination 127.0.0.1 " ++ port4)
    map toLower <$> getLineWithin >>= (@?= "sni callback.test")
  where
    getTarget :: Text -> IO CallbackUrl
    getTarget url = maybe (fail "Expected fixture URL") pure (callbackUrl url)
