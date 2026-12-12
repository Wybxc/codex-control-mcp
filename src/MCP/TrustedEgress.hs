module MCP.TrustedEgress (runWebhookEgress, runEgressWith) where

import Control.Concurrent (myThreadId, throwTo)
import Control.Concurrent.Async (race, race_, replicateConcurrently_)
import Control.Exception (AsyncException (UserInterrupt), IOException, bracket, catch, try)
import Control.Monad (forever, guard, unless, void)
import qualified Data.ByteString as BS
import Data.List (partition)
import Data.List.NonEmpty (NonEmpty ((:|)))
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8')
import Data.Word (Word8)
import GHC.Clock (getMonotonicTimeNSec)
import MCP.Callback (PublicAddress, callbackHost, callbackUrl, publicSocketAddress)
import MCP.Egress (checkedSocketPath, resolvePublic, systemResolver)
import MCP.Webhook (deliveryIssue)
import McpHttp (withPrivateSocket)
import Network.Socket
import Network.Socket.ByteString (recv, sendAll)
import qualified Data.Text.IO as Text
import System.IO (stderr)
import System.Posix.Signals (Handler (CatchOnce), installHandler, sigTERM)
import System.Timeout (timeout)

-- Run at the actual egress boundary, where the system resolver and socket
-- dial both operate. The CLI has no alternative resolver or address policy.
runWebhookEgress :: FilePath -> IO ()
runWebhookEgress path = do
  mainThread <- myThreadId
  bracket (installHandler sigTERM (CatchOnce (throwTo mainThread UserInterrupt)) Nothing)
    (\handler -> void (installHandler sigTERM handler Nothing)) $ \_ ->
      runEgressWith systemResolver (pure . publicSocketAddress) path `catch` \(_ :: IOException) ->
        fail "Webhook egress could not serve its private Unix socket"

-- The internal fixture can substitute a loopback socket at the final dial.
-- Both paths validate the complete answer before considering any candidate.
runEgressWith :: (String -> IO [SockAddr]) -> (PublicAddress -> IO SockAddr) -> FilePath -> IO ()
runEgressWith resolve dialAddress path = do
  socketPath <- checkedSocketPath path False
  withPrivateSocket socketPath $ \listener ->
    replicateConcurrently_ 8 $ forever $
      bracket (fst <$> accept listener) close $ \peer ->
        void (timeout 12000000 (serve peer)) `catch` \(_ :: IOException) -> pure ()
  where
    serve peer = do
      host <- timeout 2000000 (requestedHost peer)
      case host of
        Just (Just name) -> do
          -- A SOCKS client waits for CONNECT success before starting TLS.
          -- Stop an outstanding lookup if the client cancels in the meantime.
          result <- race (recv peer 1) (timeout 1400000 (resolvePublic resolve name))
          case result of
            Left _ -> pure ()
            Right Nothing -> reject peer "DNS lookup timed out"
            Right (Just (Left problem)) -> reject peer (deliveryIssue problem)
            Right (Just (Right addresses)) -> do
              connected <- tryAddresses dialAddress addresses $ \upstream -> do
                reply peer 0
                race_ (copyBytes peer upstream) (copyBytes upstream peer)
              unless connected (reject peer "no checked address connected")
        _ -> pure ()
    reject peer reason = do
      Text.hPutStrLn stderr ("webhook-egress: " <> reason)
      reply peer 2

-- The only supported command is CONNECT to an original HTTPS DNS name on
-- port 443. Authentication is the private socket. There is no TCP listener.
requestedHost :: Socket -> IO (Maybe String)
requestedHost peer = do
  greeting <- readBytes peer 2
  case BS.unpack greeting of
    [5, count] -> do
      methods <- readBytes peer (fromIntegral count)
      if 0 `BS.elem` methods then do
        sendAll peer "\x05\x00"
        command <- readBytes peer 5
        case BS.unpack command of
          [5, 1, 0, 3, size] -> do
            name <- readBytes peer (fromIntegral size)
            port <- readBytes peer 2
            let host = do
                  guard (port == "\x01\xbb")
                  decoded <- either (const Nothing) Just (decodeUtf8' name)
                  target <- callbackUrl ("https://" <> decoded)
                  guard (callbackHost target == T.unpack decoded)
                  pure (callbackHost target)
            case host of
              Nothing -> reply peer 2
              Just _ -> pure ()
            pure host
          _ -> reply peer 7 >> pure Nothing
      else sendAll peer "\x05\xff" >> pure Nothing
    _ -> pure Nothing

reply :: Socket -> Word8 -> IO ()
reply peer status = sendAll peer (BS.pack [5, status, 0, 1, 0, 0, 0, 0, 0, 0])

readBytes :: Socket -> Int -> IO BS.ByteString
readBytes peer = collect []
  where
    collect chunks 0 = pure (BS.concat (reverse chunks))
    collect chunks remaining = do
      bytes <- recv peer remaining
      if BS.null bytes then fail "Proxy peer closed" else collect (bytes : chunks) (remaining - BS.length bytes)

copyBytes :: Socket -> Socket -> IO ()
copyBytes source sink = do
  bytes <- recv source 16384
  unless (BS.null bytes) (sendAll sink bytes >> copyBytes source sink)

-- Interleave families so an unusable IPv6 route cannot consume the whole
-- connection budget. Only TCP failures can advance to another candidate.
tryAddresses :: (PublicAddress -> IO SockAddr) -> NonEmpty PublicAddress -> (Socket -> IO ()) -> IO Bool
tryAddresses dialAddress (first :| rest) use = do
  started <- getMonotonicTimeNSec
  tryNext (started + 2800000000) (first : interleave other same)
  where
    (same, other) = partition ((== family first) . family) rest
    interleave [] tailAddresses = tailAddresses
    interleave (address : more) next = address : interleave next more
    tryNext _ [] = pure False
    tryNext deadline (candidate : more) = do
      now <- getMonotonicTimeNSec
      if now >= deadline then pure False else do
        let remaining = fromIntegral ((deadline - now) `div` 1000)
        connected <- bracket (try (socket (family candidate) Stream defaultProtocol)) (mapM_ close) $ \opened ->
          case opened of
            Left (_ :: IOException) -> pure False
            Right upstream -> do
              address <- dialAddress candidate
              tried <- try (timeout (min 950000 remaining) (connect upstream address))
              case tried of
                Left (_ :: IOException) -> pure False
                Right Nothing -> pure False
                Right (Just ()) -> do
                  -- Once connected, a peer mismatch or relay error aborts
                  -- this tunnel. Never retry the request on another address.
                  peer <- getPeerName upstream
                  unless (peer == address) $ do
                    Text.hPutStrLn stderr "webhook-egress: connected peer mismatch"
                    fail "Unexpected socket peer"
                  use upstream
                  pure True
        if connected then pure True else tryNext deadline more
    family candidate = case publicSocketAddress candidate of
      SockAddrInet6 {} -> AF_INET6
      _ -> AF_INET
