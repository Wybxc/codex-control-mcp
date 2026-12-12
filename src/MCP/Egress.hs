module MCP.Egress (Egress, parseEgress, loadWebhookPost, curlPostWith) where

import Control.Applicative ((<|>))
import Control.Exception (IOException, try)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as B8
import Data.Char (isDigit)
import Data.Foldable (toList)
import Data.List (stripPrefix)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Text.Encoding (encodeUtf8)
import MCP.Callback
import MCP.Webhook
import Network.Socket (SocketType (Stream), SockAddr, addrAddress, addrSocketType, defaultHints, getAddrInfo)
import System.Directory (findExecutable)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.IO (hClose, hFlush)
import System.IO.Temp (withSystemTempFile)
import System.Process
import System.Timeout (timeout)

data Egress = Direct | ConnectProxy !String

parseEgress :: Maybe String -> Either String Egress
parseEgress Nothing = Right Direct
parseEgress (Just value) = case stripPrefix "http://127.0.0.1:" value <|> stripPrefix "http://[::1]:" value of
  Just port | length port <= 5 && all isDigit port
    , [(number, "")] <- reads port :: [(Int, String)]
    , number >= 1 && number <= 65535 -> Right (ConnectProxy value)
  _ -> Left "CODEX_MCP_WEBHOOK_CONNECT_PROXY requires http://127.0.0.1:PORT or http://[::1]:PORT"

curlPath :: FilePath
curlPath = "/usr/bin/curl"

loadWebhookPost :: IO Post
loadWebhookPost = do
  egress <- lookupEnv "CODEX_MCP_WEBHOOK_CONNECT_PROXY" >>= either fail pure . parseEgress
  available <- findExecutable curlPath
  case available of
    Nothing -> fail "Events require an executable /usr/bin/curl. Install the system curl package before enabling Events."
    Just _ -> pure (curlPostWith resolve Nothing egress)
  where
    resolve host = map addrAddress <$> getAddrInfo (Just defaultHints {addrSocketType = Stream}) (Just host) (Just "443")

-- The internal test suite supplies synthetic DNS and a fixture CA. Production
-- always uses the system resolver and curl's default trust store.
curlPostWith :: (String -> IO [SockAddr]) -> Maybe FilePath -> Egress -> Post
curlPostWith resolve caBundle egress = signedPost $ \target headers body -> do
  result <- timeout 9000000 (try (perform target headers body) :: IO (Either IOException (Either DeliveryError (Int, BS.ByteString))))
  pure $ case result of
    Nothing -> Left CallbackTimeout
    Just (Left _) -> Left ConnectionFailed
    Just (Right reply) -> reply
  where
    perform target headers body = do
      resolved <- try (resolve (callbackHost target))
      case resolved of
        Left (_ :: IOException) -> pure (Left DnsLookupFailed)
        Right raw -> case validateAddresses raw of
          Left unsafe -> pure (Left (DnsRejected unsafe))
          Right approved -> do
            routed <- curlRoute egress target approved
            case routed of
              Nothing -> pure (Left ConnectionFailed)
              Just options -> sendCurl caBundle options target headers body

-- Direct curl can try the entire checked set. Through CONNECT, --resolve
-- would pin only curl's DNS cache. --connect-to replaces the tunnel authority
-- itself and leaves the URL and TLS name intact.
curlRoute :: Egress -> CallbackUrl -> NonEmpty PublicAddress -> IO (Maybe [(B8.ByteString, B8.ByteString)])
curlRoute Direct target approved = do
  rendered <- traverse numericAddress approved
  pure $ do
    addresses <- sequenceA rendered
    let pin = B8.pack (callbackHost target) <> ":443:" <> B8.intercalate "," (toList addresses)
    pure [("proxy", ""), ("noproxy", "*"), ("resolve", pin)]
curlRoute (ConnectProxy url) _ (first :| _) = do
  rendered <- numericAddress first
  pure $ fmap (\address -> [("proxy", B8.pack url), ("noproxy", ""), ("connect-to", "::" <> address <> ":443")]) rendered

sendCurl :: Maybe FilePath -> [(B8.ByteString, B8.ByteString)] -> CallbackUrl -> [BS.ByteString] -> BS.ByteString
  -> IO (Either DeliveryError (Int, BS.ByteString))
sendCurl caBundle routeOptions target headers body =
  withSystemTempFile "codex-mcp-event.body" $ \path file -> do
    BS.hPut file body
    hFlush file
    let options = routeOptions ++ [("url", encodeUtf8 (urlText target)), ("data-binary", B8.pack ('@' : path))]
          ++ map ("header",) headers ++ [("cacert", B8.pack ca) | Just ca <- [caBundle]]
        config = B8.unlines [k <> " = \"" <> escape v <> "\"" | (k, v) <- options]
        escape = BS.concatMap (\c -> if c == 34 || c == 92 then BS.pack [92, c] else BS.singleton c)
        curl = (proc curlPath
          [ "--disable", "--config", "-", "--silent", "--http1.1", "--globoff"
          , "--proto", "=https", "--proto-redir", "=https", "--no-location", "--max-redirs", "0"
          , "--connect-timeout", "4", "--max-time", "8", "--max-filesize", "4096", "--write-out", "\\n%{http_code}"
          ]) {env = Just [], std_in = CreatePipe, std_out = CreatePipe, std_err = NoStream, close_fds = True}
    withCreateProcess curl $ \input output _ process -> case (input, output) of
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

decodeResponse :: ExitCode -> BS.ByteString -> Either DeliveryError (Int, BS.ByteString)
decodeResponse exit bytes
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
