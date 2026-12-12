module WebhookHttpsTests (fixtureTest) where

import qualified CodexEvents as Codex
import Control.Concurrent.Async (cancel, withAsync)
import Control.Concurrent.STM (atomically)
import Control.Monad (forM_)
import qualified Data.Aeson.KeyMap as KM
import Data.Time.Clock (getCurrentTime)
import qualified EventsTests as Events
import MCP.Callback
import MCP.Egress
import qualified MCP.Events as Runtime
import MCP.Webhook
import Network.Socket (SockAddr (..), tupleToHostAddress)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (ExitSuccess))
import System.FilePath ((</>))
import System.IO (hGetLine, hWaitForInput)
import System.IO.Temp (withSystemTempDirectory)
import System.Process
import System.Timeout (timeout)
import Test.Tasty (TestTree)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

fixtureTest :: IO [TestTree]
fixtureTest = do
  enabled <- (== Just "1") <$> lookupEnv "CODEX_MCP_TEST_WEBHOOK_LOOPBACK"
  pure [testCase "system curl verifies private HTTPS and retries a restored event" fixture | enabled]

fixture :: IO ()
fixture = withSystemTempDirectory "webhook" $ \dir -> do
  let script = (proc "python3" ["-I", "test/fixtures/webhook-https.py", dir]) {std_out = CreatePipe}
  withCreateProcess script $ \_ output _ _ -> do
    Just logHandle <- pure output
    let line = timeout 5000000 (hGetLine logHandle) >>= maybe (fail "Missing fixture output") pure
        expect msg = line >>= (@?= msg)
        quiet = hWaitForInput logHandle 200 >>= (@?= False)
    port <- read <$> line
    Just policy <- pure (callbackPolicy ["HTTPS://CALLBACK.localhost:443", "https://wrong.localhost"])
    Just key <- pure (signingKey "whsec_AAECAwQFBgcICQoLDA0ODxAREhMUFRYX")
    let origin = "https://callback.localhost"
        ca = Just (dir </> "ca.pem")
        -- Only the port is mapped. Curl handles .localhost, SNI, Host and TLS.
        direct trust = curlPostWith (Just (port, trust)) (\_ -> fail "Unexpected strict DNS")
        post = direct ca
        target mode raw = maybe (fail "Expected authorized URL") pure (callbackUrl raw >>= authorize mode)
        check send raw = target policy raw >>= \url -> verify send url "sub-test" key
        sendAt path = target policy (origin <> path) >>= \url -> post url "sub-test" "evt-test" [key] "{}"
        sni = expect "SNI callback.localhost"
        loopback _ = pure [SockAddrInet 443 (tupleToHostAddress (127,0,0,1))]
    strict <- target StrictPublic (origin <> "/verify")
    verify (curlPostWith (Just (port, ca)) loopback) strict "sub-test" key >>= (@?= Left (DnsRejected DnsNonPublicIPv4))
    good <- target policy (origin <> "/verify")
    post good "bad\nheader" "evt-test" [key] "{}" >>= (@?= Left ConnectionFailed)
    quiet
    -- Calibrate curl's pin separately. Strict Public cannot admit loopback.
    forM_ [("127.0.0.1", "127.0.0.1"), ("[::1]", "::1")] $ \(pin, address) -> do
      let authority = "callback.localhost:" ++ show port
      readCreateProcessWithExitCode ((proc "/usr/bin/curl"
        ["--disable", "--silent", "--max-time", "4", "--cacert", dir </> "ca.pem"
        , "--resolve", authority ++ ":" ++ pin, "https://" ++ authority ++ "/pin"])
        {env = Just []}) "" >>= (@?= (ExitSuccess, address, ""))
      sni
    check post "HTTPS://Callback.LOCALHOST:443/verify?q=%2F" >>= (@?= Right ())
    sni
    expect "verified resource"
    check post "https://wrong.localhost/verify" >>= (@?= Left TlsFailed)
    expect "SNI wrong.localhost"
    check (direct Nothing) (origin <> "/verify") >>= (@?= Left TlsFailed)
    sni
    check post (origin <> "/redirect") >>= (@?= Left RedirectRejected)
    sni
    sendAt "/redirect" >>= (@?= Left RedirectRejected)
    sni
    quiet
    large <- sendAt "/large"
    assertBool "oversized response discarded" (large `elem` [Left ResponseTooLarge, Right (200, "")])
    sni
    check post (origin <> "/oversized-echo") >>= (@?= Left ChallengeFailed)
    sni
    sendAt "/gone" >>= (@?= Right (410, ""))
    sni
    withAsync (sendAt "/stall") $ \attempt -> do
      sni >> expect "waiting"
      timeout 2000000 (cancel attempt >> expect "closed") >>= (@?= Just ())
    sendAt "/stall" >>= (@?= Left CallbackTimeout)
    sni >> expect "waiting" >> expect "closed"
    Events.withCatalog $ \state catalog -> do
      let start = Runtime.withEvents state Events.testOwner policy post
      start $ \events -> do
        _ <- atomically (Codex.beginCapture (Runtime.capture events) catalog)
        runtime <- Events.eventRuntime events
        Events.subscribe runtime Codex.Finished KM.empty (origin <> "/event")
        sni
      start $ \events -> do
        (emit, _) <- atomically (Codex.beginCapture (Runtime.capture events) catalog)
        now <- getCurrentTime
        atomically (emit now now (Codex.Turn "thread" "t1" "completed"))
        sni >> expect "lost response"
        sni >> expect "same signed event"
        hWaitForInput logHandle 700 >>= (@?= False)
