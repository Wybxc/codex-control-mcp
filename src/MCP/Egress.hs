module MCP.Egress (Egress (Local), trustedSocket, loadWebhookPost, connectionOptions, curlPostWith, supportsSocketProxy) where

import Control.Exception (IOException, catch, try)
import Control.Monad (unless, when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as B8
import Data.Foldable (toList)
import Data.List (stripPrefix)
import Data.Version (makeVersion, parseVersion)
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8)
import MCP.Callback
import MCP.Webhook
import PrivateSocket (existingWebhookSocket)
import System.Directory (executable, getPermissions)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.IO (hClose)
import System.Process
import System.Timeout (timeout)
import Text.ParserCombinators.ReadP (readP_to_S)

data Egress = Local Resolver | TrustedSocket !FilePath

curlPath :: FilePath
curlPath = "/usr/bin/curl"

loadWebhookPost :: Maybe FilePath -> IO Post
loadWebhookPost path = do
  legacy <- lookupEnv "CODEX_MCP_WEBHOOK_CONNECT_PROXY"
  when (path == Nothing && legacy /= Nothing) $
    fail "CODEX_MCP_WEBHOOK_CONNECT_PROXY was replaced by --trusted-webhook-egress-socket"
  available <- (executable <$> getPermissions curlPath) `catch` \(_ :: IOException) -> pure False
  unless available (fail "Events require an executable /usr/bin/curl")
  curlPostWith Nothing <$> maybe (Local <$> systemResolver) trustedSocket path

trustedSocket :: FilePath -> IO Egress
trustedSocket path = do
  checked <- existingWebhookSocket path `catch` \(_ :: IOException) ->
    fail "Webhook egress requires an absolute socket path in a private directory"
  result <- try (readCreateProcessWithExitCode ((proc curlPath ["--disable", "--version"]) {env = Just []}) "")
    :: IO (Either IOException (ExitCode, String, String))
  case result of
    Right (ExitSuccess, output, _) | supportsSocketProxy output -> pure (TrustedSocket checked)
    _ -> fail "Trusted webhook egress requires /usr/bin/curl with libcurl 7.84 or later and UnixSockets support"

-- Earlier builds can interpret the proxy URL as a TCP listener on localhost.
supportsSocketProxy :: String -> Bool
supportsSocketProxy output = case map words (lines output) of
  summary : rest -> any recent summary && any unixSockets rest
  [] -> False
  where
    recent field = or [v >= makeVersion [7,84] | Just version <- [stripPrefix "libcurl/" field],
                        (v, "") <- readP_to_S parseVersion version]
    unixSockets ("Features:" : features) = "UnixSockets" `elem` features
    unixSockets _ = False

type Options = [(BS.ByteString, BS.ByteString)]

-- The same target supplies the DNS name, curl cache key and TLS identity.
connectionOptions :: Egress -> CallbackUrl -> IO (Either DeliveryError Options)
connectionOptions (Local resolve) target = do
  let host = callbackHost target
  approved <- resolvePublic resolve host
  pure $ case approved of
    Left problem -> Left (DnsRejected problem)
    Right addresses ->
      let pin = B8.pack host <> ":443:" <> B8.intercalate "," (map numericAddress (toList addresses))
      in Right [("proxy", ""), ("noproxy", "*"), ("resolve", pin), ("connect-timeout", "4")]
connectionOptions (TrustedSocket path) _ = do
  available <- try (existingWebhookSocket path)
  pure $ case available of
    Left (_ :: IOException) -> Left TrustedEgressFailed
    Right socket -> Right [("proxy", "socks5h://localhost" <> B8.pack socket), ("noproxy", ""), ("connect-timeout", "5")]

-- The internal test suite supplies synthetic DNS and a fixture CA.
curlPostWith :: Maybe FilePath -> Egress -> Post
curlPostWith caBundle egress = signedPost $ \target headers body -> do
  let perform = connectionOptions egress target >>= either (pure . Left) (\opts -> sendCurl caBundle opts target headers body)
  result <- timeout 9000000 (perform `catch` \(_ :: IOException) -> pure (Left ConnectionFailed))
  pure (maybe (Left CallbackTimeout) id result)

sendCurl :: Maybe FilePath -> Options -> CallbackUrl -> [BS.ByteString] -> BS.ByteString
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
