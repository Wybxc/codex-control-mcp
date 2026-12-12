module WebhookEgressTests (fixtureTest) where

import Control.Monad (forM_)
import Data.Char (toLower)
import Data.Text (Text)
import MCP.Callback
import MCP.Egress
import MCP.Webhook
import Network.Socket
import System.Exit (ExitCode (ExitSuccess))
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.IO (hGetLine, hWaitForInput)
import System.IO.Temp (withSystemTempDirectory)
import System.Process
import System.Timeout (timeout)
import Test.Tasty (TestTree)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

-- Requires a loopback listener, Python 3 and openssl. Run explicitly on hosts
-- that let a test bind a socket, without changing their DNS or trust store.
fixtureTest :: IO [TestTree]
fixtureTest = do
  enabled <- (== Just "1") <$> lookupEnv "CODEX_MCP_TEST_WEBHOOK_LOOPBACK"
  pure [testCase "system curl pins CONNECT and preserves TLS" fixture | enabled]

fixture :: IO ()
fixture = withSystemTempDirectory "codex-egress-test" $ \dir -> do
  let script = (proc "python3" ["test/fixtures/webhook-egress.py", dir]) {std_out = CreatePipe}
  withCreateProcess script $ \_ out _ _ -> do
    logHandle <- maybe (fail "Expected fixture output") pure out
    let getLineWithin = timeout 5000000 (hGetLine logHandle) >>= maybe (fail "Missing fixture output") pure
        expectLine line = getLineWithin >>= (@?= line)
        quiet = hWaitForInput logHandle 150 >>= (@?= False)
    port <- getLineWithin
    directPort <- getLineWithin
    egress <- either fail pure (parseEgress (Just ("http://127.0.0.1:" ++ port)))
    key <- maybe (fail "Expected fixture key") pure (signingKey "whsec_AAECAwQFBgcICQoLDA0ODxAREhMUFRYX")
    let v4 = SockAddrInet 443 (tupleToHostAddress (1,1,1,1))
        v6 = SockAddrInet6 443 0 (tupleToHostAddress6 (0x2606,0x4700,0,0,0,0,0,0x1111)) 0
        local = SockAddrInet 443 (tupleToHostAddress (127,0,0,1))
        ca = Just (dir </> "ca.pem")
        post addresses trust = curlPostWith (const (pure addresses)) trust egress
        verifyAt addresses trust url = getTarget url >>= \target -> verify (post addresses trust) target "sub-test" key
        sendAt url = getTarget url >>= \target -> post [v4] ca target "sub-test" "evt-test" [key] "{}"
    forM_ [([v4,v6], "1.1.1.1:443"), ([v6,v4], "[2606:4700::1111]:443")] $ \(addresses, authority) -> do
      verifyAt addresses ca "https://callback.test:443/verify" >>= (@?= Right ())
      expectLine authority
      expectLine "SNI callback.test"
    verifyAt [] ca "https://callback.test/verify" >>= (@?= Left (DnsRejected DnsEmpty))
    verifyAt [v4, local] ca "https://callback.test/verify" >>= (@?= Left (DnsRejected DnsNonPublicIPv4))
    quiet
    verifyAt [v4] ca "https://wrong.test/verify" >>= (@?= Left TlsFailed)
    expectLine "1.1.1.1:443"
    expectLine "SNI wrong.test"
    verifyAt [v4] Nothing "https://callback.test/verify" >>= (@?= Left TlsFailed)
    expectLine "1.1.1.1:443"
    expectLine "SNI callback.test"
    sendAt "https://callback.test/redirect" >>= (@?= Left RedirectRejected)
    expectLine "1.1.1.1:443"
    expectLine "SNI callback.test"
    quiet
    large <- sendAt "https://callback.test/large"
    assertBool "oversized response body is discarded" (large `elem` [Left ResponseTooLarge, Right (200, "")])
    expectLine "1.1.1.1:443"
    expectLine "SNI callback.test"
    sendAt "https://callback.test/slow" >>= (@?= Left CallbackTimeout)
    expectLine "1.1.1.1:443"
    expectLine "SNI callback.test"
    quiet
    -- A rejected tunnel must stop after the first checked address, even when
    -- another address is available. The fixture forbids this synthetic target.
    let unserved = SockAddrInet 443 (tupleToHostAddress (1,0,0,1))
    verifyAt [unserved,v4] ca "https://callback.test/verify" >>= (@?= Left ConnectionFailed)
    expectLine "1.0.0.1:443"
    quiet
    -- Exercise the default curl pin with loopback substitutes on an ephemeral
    -- port. The public-address checker is tested separately without a dial.
    direct <- readProcessWithExitCode "/usr/bin/curl"
      ["--disable", "--silent", "--proxy", "", "--noproxy", "*", "--cacert", dir </> "ca.pem"
      ,"--resolve", "CALLBACK.test:" ++ directPort ++ ":[::1],127.0.0.1", "--max-time", "4"
      ,"https://CALLBACK.test:" ++ directPort ++ "/"] ""
    direct @?= (ExitSuccess, "pinned", "")
    map toLower <$> getLineWithin >>= (@?= "sni callback.test")
    -- Negative control on this curl version. A DNS cache entry alone still
    -- asks the proxy to connect by hostname, which the fixture rejects.
    (status, _, _) <- readProcessWithExitCode "/usr/bin/curl"
      ["--disable", "--silent", "--proxy", "http://127.0.0.1:" ++ port, "--noproxy", ""
      ,"--resolve", "callback.test:443:1.1.1.1", "--max-time", "4", "https://callback.test/"] ""
    assertBool "hostname CONNECT must fail the numeric contract" (status /= ExitSuccess)
    expectLine "callback.test:443"
    quiet
  where
    getTarget :: Text -> IO CallbackUrl
    getTarget url = maybe (fail "Expected fixture URL") pure (callbackUrl url)
