module WebhookEgressTests (fixtureTest) where

import qualified CodexEvents as Codex
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (cancel, link, withAsync)
import Control.Concurrent.STM (atomically)
import Control.Exception (IOException, try)
import Control.Monad (forM_)
import qualified Data.Aeson.KeyMap as KM
import Data.Char (toLower)
import Data.List (isPrefixOf)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Text (Text)
import Data.Time.Clock (getCurrentTime)
import qualified EventsTests as Events
import MCP.Callback
import MCP.Egress
import qualified MCP.Events as Runtime
import MCP.TrustedEgress (runEgressWith)
import MCP.Webhook
import Network.Socket
import System.Directory (canonicalizePath, createFileLink, findExecutable)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (ExitSuccess))
import System.FilePath ((</>))
import System.IO (hGetLine, hWaitForInput)
import System.IO.Temp (withTempDirectory)
import System.Process
import System.Timeout (timeout)
import Test.Tasty (TestTree)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

fixtureTest :: IO [TestTree]
fixtureTest = do
  enabled <- (== Just "1") <$> lookupEnv "CODEX_MCP_TEST_WEBHOOK_LOOPBACK"
  pure [testCase "system curl and trusted egress reach a separate TLS origin" fixture | enabled]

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
    refusedPort <- getLineWithin
    let v4 = SockAddrInet (read port4) (tupleToHostAddress (127,0,0,1))
        v6 = SockAddrInet6 (read port6) 0 (tupleToHostAddress6 (0,0,0,0,0,0,0,1)) 0
        refusedV6 = SockAddrInet6 (read refusedPort) 0 (tupleToHostAddress6 (0,0,0,0,0,0,0,1)) 0
        fake = SockAddrInet 443 (tupleToHostAddress (198,18,0,1))
        public = SockAddrInet 443 (tupleToHostAddress (1,1,1,1))
        ca = Just (dir </> "ca.pem")
        socketPath = dir </> "p.sock"
        rejectWith addrs host = do
          result <- resolvePublic (const (pure addrs)) host
          case result of
            Left err -> pure (Left err)
            Right _ -> fail "Refused to dial a non-fixture address"
        resolve host = case host of
          "v6.test" -> pure (Right (v6 :| []))
          "callback.test" -> pure (Right (refusedV6 :| [v4, v6]))
          "wrong.test" -> pure (Right (v4 :| []))
          "empty.test" -> rejectWith [] host
          "mixed.test" -> rejectWith [public, fake] host
          _ -> pure (Left DnsLookupFailed)
        want4 host = expectLine ("destination 127.0.0.1 " ++ port4) >> expectLine ("SNI " ++ host)
        loadReady = do
          loaded <- try (loadEgress (Just socketPath))
          case loaded of
            Right egress -> pure egress
            Left (_ :: IOException) -> threadDelay 20000 >> loadReady
    key <- maybe (fail "Expected fixture key") pure (signingKey "whsec_AAECAwQFBgcICQoLDA0ODxAREhMUFRYX")
    let localDNS = const (pure [fake])
        verifyAt post url = getTarget url >>= \target -> verify post target "sub-test" key
    strict <- loadEgress Nothing
    verifyAt (curlPostWith localDNS ca strict) "https://callback.test/verify" >>= (@?= Left (DnsRejected DnsNonPublicIPv4))
    withAsync (runEgressWith resolve id socketPath) $ \server -> do
      link server
      egress <- timeout 3000000 loadReady >>= maybe (fail "Egress did not start") pure
      binary <- findExecutable "codex-mcp" >>= maybe (fail "Expected test executable") pure
      let linked = dir </> "other.sock"
      createFileLink socketPath linked
      loadAlias <- try (loadEgress (Just linked))
      case loadAlias of
        Left (_ :: IOException) -> pure ()
        Right _ -> fail "Expected symlinked egress socket to be rejected"
      let startBridge = (proc binary ["serve", "stdio", "--codex", "/dev/null/codex", "--private-events-state", dir,
            "--trusted-webhook-egress-socket", socketPath]) {env = Just []}
      (cliStatus, _, cliError) <- readCreateProcessWithExitCode startBridge ""
      assertBool ("Explicit egress startup failed: " ++ cliError) (cliStatus == ExitSuccess)
      let post = curlPostWith localDNS ca egress
          sendAt url = getTarget url >>= \target -> post target "sub-test" "evt-test" [key] "{}"
      verifyAt post "https://callback.test:443/verify" >>= (@?= Right ())
      want4 "callback.test"
      verifyAt post "https://v6.test/verify" >>= (@?= Right ())
      expectLine ("destination ::1 " ++ port6)
      expectLine "SNI v6.test"
      forM_ ["https://empty.test/verify", "https://mixed.test/verify", "https://lookup-failure.test/verify"] $ \url ->
        verifyAt post url >>= (@?= Left TrustedEgressFailed)
      quiet
      verifyAt post "https://wrong.test/verify" >>= (@?= Left TlsFailed)
      want4 "wrong.test"
      verifyAt (curlPostWith localDNS Nothing egress) "https://callback.test/verify" >>= (@?= Left TlsFailed)
      want4 "callback.test"
      sendAt "https://callback.test/redirect" >>= (@?= Left RedirectRejected)
      want4 "callback.test"
      quiet
      large <- sendAt "https://callback.test/large"
      assertBool "oversized response body is discarded" (large `elem` [Left ResponseTooLarge, Right (200, "")])
      want4 "callback.test"
      withAsync (sendAt "https://callback.test/stall") $ \attempt -> do
        want4 "callback.test"
        expectLine "waiting"
        timeout 2000000 (cancel attempt >> expectLine "closed") >>= (@?= Just ())
      sendAt "https://callback.test/stall" >>= (@?= Left CallbackTimeout)
      want4 "callback.test"
      expectLine "waiting"
      expectLine "closed"
      Events.withCatalog $ \state catalog -> do
        Runtime.withEvents state Events.testOwner post $ \events -> do
          _ <- atomically (Codex.beginCapture (Runtime.capture events) catalog)
          runtime <- Events.eventRuntime events
          Events.subscribe runtime Codex.Finished KM.empty "https://callback.test/event"
          want4 "callback.test"
        Runtime.withEvents state Events.testOwner post $ \events -> do
          (emit, _) <- atomically (Codex.beginCapture (Runtime.capture events) catalog)
          now <- getCurrentTime
          atomically (emit now now (Codex.Turn "thread" "t1" "completed"))
          want4 "callback.test"
          event <- getLineWithin
          assertBool "the TLS origin received a signed event" ("event evt_" `isPrefixOf` event)
          want4 "callback.test"
          expectLine event
          quiet
      cancel server
      verifyAt post "https://callback.test/verify" >>= (@?= Left TrustedEgressFailed)
      quiet
    -- Calibrate the direct curl pin separately with loopback in place of the
    -- public answers. The production policy rejects these loopback addresses.
    readProcessWithExitCode "/usr/bin/curl"
      ["--disable", "--silent", "--proxy", "", "--noproxy", "*", "--cacert", dir </> "ca.pem"
      ,"--resolve", "CALLBACK.test:" ++ port4 ++ ":[::1],127.0.0.1", "--max-time", "4"
      ,"https://CALLBACK.test:" ++ port4 ++ "/pin"] "" >>= (@?= (ExitSuccess, "pinned", ""))
    expectLine ("destination 127.0.0.1 " ++ port4)
    map toLower <$> getLineWithin >>= (@?= "sni callback.test")
  where
    getTarget :: Text -> IO CallbackUrl
    getTarget url = maybe (fail "Expected fixture URL") pure (callbackUrl url)
