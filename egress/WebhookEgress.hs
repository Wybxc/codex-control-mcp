module WebhookEgress (runEgressWith, relay) where

import Control.Concurrent.Async (concurrently_, race, replicateConcurrently_)
import Control.Exception (IOException, bracket, catch, try)
import Control.Monad (forever, unless, void)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as B8
import Data.List (partition, transpose)
import Data.List.NonEmpty (NonEmpty ((:|)))
import qualified Data.Text.IO as Text
import Data.Word (Word8)
import GHC.Clock (getMonotonicTimeNSec)
import MCP.Callback
import PrivateSocket (webhookSocket, withPrivateSocket)
import Network.Socket
import Network.Socket.ByteString (recv, sendAll)
import System.IO (stderr)
import System.Timeout (timeout)

-- The exit is a separate build target. Tests substitute loopback only after
-- the shared whole-set policy has produced a PublicAddress.
runEgressWith :: Resolver -> (PublicAddress -> IO SockAddr) -> FilePath -> IO ()
runEgressWith resolve dialAddress path = do
  socketPath <- webhookSocket path
  withPrivateSocket socketPath $ \listener ->
    replicateConcurrently_ 8 $ forever $
      bracket (fst <$> accept listener) close $ \peer ->
        void (timeout 12000000 (serve peer)) `catch` \(_ :: IOException) -> pure ()
  where
    serve peer = do
      Just host <- timeout 2000000 (requestedHost peer)
      result <- pending peer (timeout 1400000 (resolvePublic resolve host))
      case result of
        Nothing -> reject peer "DNS lookup timed out"
        Just (Left problem) -> reject peer (dnsIssue problem)
        Just (Right addresses) -> tunnel peer dialAddress addresses
    reject peer reason = Text.hPutStrLn stderr ("webhook-egress: " <> reason) >> reply peer 2

-- A SOCKS client must wait for CONNECT success. A disconnect or premature
-- data terminates setup, including when trying an alternative TCP address.
pending :: Socket -> IO a -> IO a
pending peer step = race (recv peer 1) step >>= either (const (fail "Client closed")) pure

-- Only the SOCKS5 no-auth domain CONNECT used by curl, on the private socket.
requestedHost :: Socket -> IO String
requestedHost peer = do
  [5, count] <- BS.unpack <$> readBytes 2
  methods <- readBytes (fromIntegral count)
  unless (BS.elem 0 methods) (sendAll peer "\x05\xff" >> fail "Unsupported authentication")
  sendAll peer "\x05\x00"
  request <- BS.unpack <$> readBytes 5
  case request of
    [5, 1, 0, 3, size] -> do
      host <- B8.unpack <$> readBytes (fromIntegral size)
      port <- readBytes 2
      unless (port == "\x01\xbb" && validCallbackHost host) (reply peer 2 >> fail "Invalid target")
      pure host
    _ -> reply peer 7 >> fail "Unsupported command"
  where
    readBytes n = collect [] n
    collect chunks 0 = pure (BS.concat (reverse chunks))
    collect chunks remaining = do
      bytes <- recv peer remaining
      if BS.null bytes then fail "Client closed" else collect (bytes : chunks) (remaining - BS.length bytes)

reply :: Socket -> Word8 -> IO ()
reply peer status = sendAll peer (BS.pack [5, status, 0, 1, 0, 0, 0, 0, 0, 0])

relay :: Socket -> Socket -> IO ()
relay peer upstream = concurrently_ (copy peer upstream) (copy upstream peer)
  where
    copy source sink = do
      bytes <- recv source 16384
      if BS.null bytes then shutdown sink ShutdownSend else sendAll sink bytes >> copy source sink

-- Interleave families within one TCP budget. Never move to another address
-- on a peer mismatch, after the CONNECT reply, or on a relay error.
tunnel :: Socket -> (PublicAddress -> IO SockAddr) -> NonEmpty PublicAddress -> IO ()
tunnel peer dialAddress (first :| rest) = do
  started <- getMonotonicTimeNSec
  go (started + 2800000000) (concat (transpose [first : same, other]))
  where
    (same, other) = partition ((== family first) . family) rest
    family candidate = case publicSocketAddress candidate of
      SockAddrInet6 {} -> AF_INET6
      _ -> AF_INET
    unavailable = Text.hPutStrLn stderr "webhook-egress: no checked address connected" >> reply peer 5
    go _ [] = unavailable
    go deadline (candidate : more) = do
      now <- getMonotonicTimeNSec
      if now >= deadline then unavailable else do
        let budget = min 950000 (fromIntegral ((deadline - now) `div` 1000))
        connected <- bracket (try (socket (family candidate) Stream defaultProtocol)) (mapM_ close) $
          either (\(_ :: IOException) -> pure False) (establish candidate budget)
        unless connected (go deadline more)
    establish candidate budget upstream = do
      result <- pending peer $ try $ timeout budget $ do
        address <- dialAddress candidate
        connect upstream address
        pure address
      case result of
        Left (_ :: IOException) -> pure False
        Right Nothing -> pure False
        Right (Just address) -> do
          actual <- getPeerName upstream
          unless (actual == address) $ do
            Text.hPutStrLn stderr "webhook-egress: connected peer mismatch"
            fail "Unexpected socket peer"
          reply peer 0
          relay peer upstream
          pure True
