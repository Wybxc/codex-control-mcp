module MCP.Egress (Egress, loadEgress, loadWebhookPost, curlPostWith, supportsSocketProxy, checkedSocketPath, resolvePublic, systemResolver) where

import Control.Exception (IOException, catch, try)
import Control.Monad (unless, when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as B8
import Data.Char (isAlphaNum, isAscii)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8)
import MCP.Callback
import MCP.Webhook
import McpHttp (ensurePrivate, privateSocketPath)
import Network.Socket (SocketType (Stream), SockAddr, addrAddress, addrSocketType, defaultHints, getAddrInfo)
import System.Directory (executable, getPermissions)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath (isAbsolute, normalise)
import System.IO (hClose)
import System.Posix.Files (getSymbolicLinkStatus, isSocket)
import System.Process
import System.Timeout (timeout)
import Text.Read (readMaybe)

data Egress = Local | TrustedSocket !FilePath

-- Resolve the configured socket once under the same ownership boundary as the
-- local MCP socket. Proxy URLs, credentials and non-local listeners are absent.
loadEgress :: Maybe FilePath -> IO Egress
loadEgress Nothing = pure Local
loadEgress (Just path) = TrustedSocket <$> checkedSocketPath path True

checkedSocketPath :: FilePath -> Bool -> IO FilePath
checkedSocketPath path existing = validate `catch` \(_ :: IOException) ->
  fail "Webhook egress requires an absolute socket path in a private directory"
  where
    valid name = isAbsolute name && length name < 104 && all (\c ->
      isAscii c && (isAlphaNum c || c `elem` ("/._-" :: String))) name
    validate = do
      unless (valid path) (fail "Invalid socket path")
      resolved <- privateSocketPath path
      unless (valid resolved && normalise path == resolved) (fail "Invalid socket path")
      when existing $ getSymbolicLinkStatus resolved >>= ensurePrivate "Webhook egress socket" isSocket
      pure resolved

curlPath :: FilePath
curlPath = "/usr/bin/curl"

loadWebhookPost :: Maybe FilePath -> IO Post
loadWebhookPost path = do
  legacy <- lookupEnv "CODEX_MCP_WEBHOOK_CONNECT_PROXY"
  when (path == Nothing && legacy /= Nothing) $
    fail "CODEX_MCP_WEBHOOK_CONNECT_PROXY was replaced by --trusted-webhook-egress-socket"
  egress <- loadEgress path
  available <- try (executable <$> getPermissions curlPath) :: IO (Either IOException Bool)
  unless (either (const False) id available) $
    fail "Events require an executable /usr/bin/curl. Install the system curl package before enabling Events."
  case egress of
    Local -> pure ()
    TrustedSocket _ -> do
      result <- try (readCreateProcessWithExitCode ((proc curlPath ["--disable", "--version"]) {env = Just []}) "")
        :: IO (Either IOException (ExitCode, String, String))
      case result of
        Right (ExitSuccess, output, _) | supportsSocketProxy (B8.pack output) -> pure ()
        _ -> fail "Trusted webhook egress requires /usr/bin/curl with libcurl 7.84 or later and UnixSockets support"
  pure (curlPostWith systemResolver Nothing egress)

-- Earlier builds can interpret the proxy URL as a TCP listener on localhost.
supportsSocketProxy :: B8.ByteString -> Bool
supportsSocketProxy output = case B8.lines output of
  summary : rest ->
    let versions = [version | field <- B8.words summary, Just version <- [B8.stripPrefix "libcurl/" field]]
        versionSupported version = case B8.split '.' version of
          major : minor : _ -> case (readMaybe (B8.unpack major), readMaybe (B8.unpack minor)) of
            (Just majorNumber, Just minorNumber) -> (majorNumber :: Int, minorNumber :: Int) >= (7, 84)
            _ -> False
          _ -> False
    in any versionSupported versions && any (supportsFeature . B8.words) rest
  [] -> False
  where
    supportsFeature ("Features:" : features) = "UnixSockets" `elem` features
    supportsFeature _ = False

systemResolver :: String -> IO [SockAddr]
systemResolver host = map addrAddress <$> getAddrInfo (Just defaultHints {addrSocketType = Stream}) (Just host) (Just "443")

resolvePublic :: (String -> IO [SockAddr]) -> String -> IO (Either DeliveryError (NonEmpty PublicAddress))
resolvePublic resolve host = do
  resolved <- try (resolve host)
  pure $ case resolved of
    Left (_ :: IOException) -> Left DnsLookupFailed
    Right raw -> either (Left . DnsRejected) Right (validateAddresses raw)

-- The internal test suite supplies synthetic DNS and a fixture CA.
curlPostWith :: (String -> IO [SockAddr]) -> Maybe FilePath -> Egress -> Post
curlPostWith resolve caBundle egress = signedPost $ \target headers body -> do
  result <- timeout 9000000 (try (perform target headers body) :: IO (Either IOException (Either DeliveryError (Int, BS.ByteString))))
  pure $ case result of
    Nothing -> Left CallbackTimeout
    Just (Left _) -> Left ConnectionFailed
    Just (Right reply) -> reply
  where
    perform target headers body = case egress of
      Local -> do
        approved <- resolvePublic resolve (callbackHost target)
        case approved of
          Left problem -> pure (Left problem)
          Right addresses -> do
            rendered <- traverse numericAddress addresses
            case sequenceA rendered of
              Nothing -> pure (Left ConnectionFailed)
              Just numeric -> do
                let pin = B8.pack (callbackHost target) <> ":443:" <> B8.intercalate "," (toList numeric)
                sendCurl caBundle [("proxy", ""), ("noproxy", "*"), ("resolve", pin), ("connect-timeout", "4")] target headers body
      TrustedSocket path -> do
        available <- try (checkedSocketPath path True)
        case available of
          Left (_ :: IOException) -> pure (Left TrustedEgressFailed)
          Right socket -> do
            let proxy = "socks5h://localhost" <> B8.pack socket
            sendCurl caBundle [("proxy", proxy), ("noproxy", ""), ("connect-timeout", "5")] target headers body

sendCurl :: Maybe FilePath -> [(B8.ByteString, B8.ByteString)] -> CallbackUrl -> [BS.ByteString] -> BS.ByteString
  -> IO (Either DeliveryError (Int, BS.ByteString))
sendCurl caBundle routeOptions target headers body
  | any (BS.any control . snd) options = pure (Left ConnectionFailed)
  | otherwise = withCreateProcess curl $ \input output _ process -> case (input, output) of
      (Just request, Just reply) -> do
        BS.hPut request config
        hClose request
        bytes <- BS.hGet reply 4101
        if BS.length bytes > 4100
          then pure (Left ResponseTooLarge)
          else do
            exit <- waitForProcess process
            pure (decodeResponse exit bytes)
      _ -> pure (Left ConnectionFailed)
  where
    -- Compact JSON and signed headers stay on the private stdin pipe. No
    -- argument may introduce a new config line. data-raw never expands @file.
    options = routeOptions ++ [("url", encodeUtf8 (urlText target)), ("data-raw", body)]
      ++ map ("header",) headers ++ [("cacert", encodeUtf8 (T.pack ca)) | Just ca <- [caBundle]]
    control c = c < 32 || c == 127
    config = B8.unlines [k <> " = \"" <> escape v <> "\"" | (k, v) <- options]
    escape = BS.concatMap (\c -> if c == 34 || c == 92 then BS.pack [92, c] else BS.singleton c)
    curl = (proc curlPath
      [ "--disable", "--config", "-", "--silent", "--http1.1", "--globoff"
      , "--proto", "=https", "--proto-redir", "=https", "--no-location", "--max-redirs", "0"
      , "--max-time", "8", "--max-filesize", "4096", "--write-out", "\\n%{http_code}"
      ]) {env = Just [], std_in = CreatePipe, std_out = CreatePipe, std_err = NoStream, close_fds = True}

decodeResponse :: ExitCode -> BS.ByteString -> Either DeliveryError (Int, BS.ByteString)
decodeResponse exit bytes
  | exit == ExitFailure 28 = Left CallbackTimeout
  | exit == ExitFailure 97 = Left TrustedEgressFailed
  | ExitFailure code <- exit, code `elem` [35, 51, 53, 54, 58, 59, 60, 64, 66, 77, 82, 83, 90, 91, 98] = Left TlsFailed
  | Just status <- httpStatus, exit `elem` [ExitSuccess, ExitFailure 63] =
      if status >= 300 && status < 400 then Left RedirectRejected else
        -- Preserve the HTTP status on curl's size-limit exit for delivery
        -- decisions (e.g. 410). A verification without an echo will fail.
        Right (status, if exit == ExitSuccess then content else "")
  | exit == ExitFailure 63 = Left ResponseTooLarge
  | otherwise = Left ConnectionFailed
  where
    (content, trailer) = BS.splitAt (BS.length bytes - 4) bytes
    httpStatus = case B8.uncons trailer of
      Just ('\n', code) | Just (status, rest) <- B8.readInt code
        , BS.length code == 3, BS.null rest, status >= 100, status <= 599 -> Just status
      _ -> Nothing
