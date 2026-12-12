module MCP.Egress (loadWebhook, connectionOptions, curlPostWith) where

import Control.Exception (IOException, catch)
import Control.Monad (unless, when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as B8
import Data.Foldable (toList)
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8)
import MCP.Callback
import MCP.Webhook
import Network.Socket (PortNumber)
import System.Directory (executable, getPermissions)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.IO (hClose)
import System.Process
import System.Timeout (timeout)

curlPath :: FilePath
curlPath = "/usr/bin/curl"

loadWebhook :: [T.Text] -> IO (CallbackPolicy, Post)
loadWebhook origins = do
  legacy <- lookupEnv "CODEX_MCP_WEBHOOK_CONNECT_PROXY"
  when (legacy /= Nothing) $
    fail "CODEX_MCP_WEBHOOK_CONNECT_PROXY is retired. Remove it and explicitly choose the webhook policy."
  policy <- maybe (fail "Invalid --private-webhook-origin. Expected an exact HTTPS DNS origin on port 443.") pure
    (callbackPolicy origins)
  available <- (executable <$> getPermissions curlPath) `catch` \(_ :: IOException) -> pure False
  unless available (fail "Events require an executable /usr/bin/curl")
  resolve <- systemResolver
  pure (policy, curlPostWith Nothing resolve)

type Options = [(BS.ByteString, BS.ByteString)]

-- Private Authorized uses curl's normal HTTPS resolution on the host network.
connectionOptions :: Resolver -> AuthorizedCallback -> IO (Either DeliveryError Options)
connectionOptions resolve target = case strictHost target of
  Nothing -> pure (Right [])
  Just host -> do
    approved <- resolvePublic resolve host
    pure $ case approved of
      Left problem -> Left (DnsRejected problem)
      Right addresses ->
        let pin = B8.pack host <> ":443:" <> B8.intercalate "," (map numericAddress (toList addresses))
        in Right [("proxy", ""), ("noproxy", "*"), ("resolve", pin)]

-- Only the internal loopback test selects a temporary port and test CA.
curlPostWith :: Maybe (PortNumber, Maybe FilePath) -> Resolver -> Post
curlPostWith fixture resolve = signedPost $ \target headers body -> do
  let perform = connectionOptions resolve target >>= either (pure . Left) (\opts -> sendCurl (opts ++ loopback) target headers body)
  result <- timeout 9000000 (perform `catch` \(_ :: IOException) -> pure (Left ConnectionFailed))
  pure (maybe (Left CallbackTimeout) id result)
  where
    loopback = case fixture of
      Nothing -> []
      Just (port, ca) -> ("connect-to", ":443::" <> B8.pack (show port)) :
        [("cacert", encodeUtf8 (T.pack file)) | Just file <- [ca]]

sendCurl :: Options -> AuthorizedCallback -> [BS.ByteString] -> BS.ByteString
  -> IO (Either DeliveryError (Int, BS.ByteString))
sendCurl routeOptions target headers body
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
    options = routeOptions ++ [("url", encodeUtf8 (requestUrl target)), ("data-raw", body)]
      ++ map ("header",) headers
    control c = c < 32 || c == 127
    config = B8.unlines [k <> " = \"" <> escape v <> "\"" | (k, v) <- options]
    escape = BS.concatMap (\c -> if c == 34 || c == 92 then BS.pack [92, c] else BS.singleton c)
    curl = (proc curlPath
      [ "--disable", "--config", "-", "--silent", "--http1.1", "--globoff"
      , "--proto", "=https", "--proto-redir", "=https", "--no-location", "--max-redirs", "0"
      , "--connect-timeout", "4", "--max-time", "8", "--max-filesize", "4096", "--write-out", "\\n%{http_code}"
      ]) {env = Just [], std_in = CreatePipe, std_out = CreatePipe, std_err = NoStream, close_fds = True}

decodeResponse :: ExitCode -> BS.ByteString -> Either DeliveryError (Int, BS.ByteString)
decodeResponse exit bytes
  | exit == ExitFailure 6 = Left (DnsRejected DnsLookupFailed)
  | exit == ExitFailure 28 = Left CallbackTimeout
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
