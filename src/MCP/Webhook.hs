module MCP.Webhook
  ( CallbackUrl, callbackUrl, urlText, SigningKey, signingKey, encodedKey
  , Post, checkCurl, curlPost, DeliveryError (..), signature, verify, digestText, publicAddress
  ) where

import Control.Exception (IOException, try)
import Control.Monad (guard)
import Crypto.Hash (Digest, SHA256, hash)
import Crypto.MAC.HMAC (HMAC, hmac)
import Crypto.Random (getRandomBytes)
import Data.Aeson
import Data.Bits
import qualified Data.ByteArray as BA
import qualified Data.ByteArray.Encoding as BE
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as B8
import qualified Data.ByteString.Lazy as BL
import Data.Char (isAscii, isAsciiLower, isAsciiUpper, isDigit)
import Data.List (nub)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word8, Word16, Word32)
import Network.Socket
import Network.URI (URI (..), URIAuth (..), parseURI)
import System.Directory (findExecutable)
import System.Exit (ExitCode (..))
import System.IO (hClose, hFlush)
import System.IO.Temp (withSystemTempFile)
import System.Process
import System.Timeout (timeout)

data CallbackUrl = CallbackUrl !Text !String

urlText :: CallbackUrl -> Text
urlText (CallbackUrl url _) = url

callbackUrl :: Text -> Maybe CallbackUrl
callbackUrl url = do
  guard (T.length url <= 2048 && T.all (\c -> isAscii c && c > ' ' && c < '\DEL') url)
  uri <- parseURI (T.unpack url)
  auth <- uriAuthority uri
  let host = uriRegName auth
      labels = T.splitOn "." (T.pack host)
  guard (uriScheme uri == "https:" && null (uriUserInfo auth) && null (uriFragment uri)
    && uriPort auth `elem` ["", ":443"])
  guard (length host <= 253 && length labels >= 2 && all validLabel labels)
  tld <- case reverse labels of label : _ -> Just label; _ -> Nothing
  guard (T.any letter tld)
  pure (CallbackUrl url host)
  where
    letter c = isAsciiLower c || isAsciiUpper c
    validLabel label = not (T.null label) && T.length label <= 63 &&
      not (T.isPrefixOf "-" label || T.isSuffixOf "-" label) &&
      T.all (\c -> letter c || isDigit c || c == '-') label

data SigningKey = SigningKey !Text !BS.ByteString deriving (Eq)

encodedKey :: SigningKey -> Text
encodedKey (SigningKey encoded _) = encoded

signingKey :: Text -> Maybe SigningKey
signingKey encoded = do
  secret <- T.stripPrefix "whsec_" encoded
  guard (T.length secret <= 88)
  bytes <- either (const Nothing) Just (BE.convertFromBase BE.Base64 (encodeUtf8 secret))
  guard (BS.length bytes >= 24 && BS.length bytes <= 64
      && decodeUtf8 (BE.convertToBase BE.Base64 bytes) == secret)
  pure (SigningKey encoded bytes)

digestText :: BL.ByteString -> Text
digestText bytes = decodeUtf8 (BE.convertToBase BE.Base16 (hash (BL.toStrict bytes) :: Digest SHA256))

signature :: SigningKey -> Text -> Integer -> BS.ByteString -> BS.ByteString
signature (SigningKey _ secret) ident timestamp body = "v1," <> BE.convertToBase BE.Base64 mac
  where mac = hmac secret (encodeUtf8 ident <> "." <> B8.pack (show timestamp) <> "." <> body) :: HMAC SHA256

data DeliveryError = UnsafeDestination | CallbackTimeout | ConnectionFailed | ChallengeFailed
  deriving (Eq, Show)
type Post = CallbackUrl -> Text -> Text -> [SigningKey] -> BS.ByteString -> IO (Either DeliveryError (Int, BS.ByteString))

verify :: Post -> CallbackUrl -> Text -> SigningKey -> IO (Either DeliveryError ())
verify post target subscription key = do
  nonce <- getRandomBytes 24 :: IO BS.ByteString
  let nonceBytes = BE.convertToBase BE.Base16 nonce
      challenge = decodeUtf8 nonceBytes
      body = BL.toStrict (encode (object ["type" .= String "verification", "challenge" .= challenge]))
  reply <- post target subscription ("msg_verification_" <> challenge) [key] body
  pure $ do
    (status, payload) <- reply
    let echo = decodeStrict' payload >>= parseEcho
        parseEcho (Object fields) = case fromJSON (Object fields) of
          Success (Echo t) -> Just t
          Error _ -> Nothing
        parseEcho _ = Nothing
    if status >= 200 && status < 300 && maybe False (BA.constEq nonceBytes . encodeUtf8) echo
      then Right () else Left ChallengeFailed

newtype Echo = Echo Text
instance FromJSON Echo where parseJSON = withObject "verification response" (fmap Echo . (.: "challenge"))

curlPath :: FilePath
curlPath = "/usr/bin/curl"

checkCurl :: IO ()
checkCurl = do
  available <- findExecutable curlPath
  case available of
    Nothing -> fail "Events require an executable /usr/bin/curl. Install the system curl package before enabling Events."
    Just _ -> pure ()

curlPost :: Post
curlPost (CallbackUrl target host) subscription ident keys body = do
  result <- timeout 9000000 (try perform :: IO (Either IOException (Either DeliveryError (Int, BS.ByteString))))
  pure $ case result of
    Nothing -> Left CallbackTimeout
    Just (Left _) -> Left ConnectionFailed
    Just (Right reply) -> reply
  where
    perform = do
      let hints = defaultHints {addrSocketType = Stream}
      addresses <- nub . map addrAddress <$> getAddrInfo (Just hints) (Just host) (Just "443")
      if null addresses || not (all publicAddress addresses) then pure (Left UnsafeDestination)
      else do
        connected <- traverse numeric addresses
        case sequence connected of
          Nothing -> pure (Left ConnectionFailed)
          Just validated -> sendTo (B8.intercalate "," validated)
    numeric address = do
      (ip, _) <- getNameInfo [NI_NUMERICHOST] True False address
      pure $ fmap (\selected -> B8.pack (case address of
        SockAddrInet6 {} -> "[" ++ selected ++ "]"
        _ -> selected)) ip
    sendTo resolveTo = do
          timestamp <- floor <$> getPOSIXTime
          let sign = B8.unwords (map (\key -> signature key ident timestamp body) keys)
          withSystemTempFile "codex-mcp-event.body" $ \path file -> do
            BS.hPut file body
            hFlush file
            let options =
                  [ ("url", encodeUtf8 target), ("resolve", B8.pack host <> ":443:" <> resolveTo)
                  , ("data-binary", B8.pack ('@' : path))
                  , ("header", "Content-Type: application/json")
                  , ("header", "X-MCP-Subscription-Id: " <> encodeUtf8 subscription)
                  , ("header", "webhook-id: " <> encodeUtf8 ident)
                  , ("header", "webhook-timestamp: " <> B8.pack (show timestamp))
                  , ("header", "webhook-signature: " <> sign)
                  ]
                config = B8.unlines [k <> " = \"" <> escape v <> "\"" | (k, v) <- options]
                escape = BS.concatMap (\c -> if c == 34 || c == 92 then BS.pack [92,c] else BS.singleton c)
                curl = (proc curlPath
                  [ "--disable", "--config", "-", "--silent", "--http1.1", "--globoff"
                  , "--proxy", "", "--noproxy", "*", "--proto", "=https", "--proto-redir", "=https"
                  , "--no-location", "--max-redirs", "0", "--connect-timeout", "4", "--max-time", "8"
                  , "--max-filesize", "4096", "--write-out", "\\n%{http_code}"
                  ]) {env = Just [], std_in = CreatePipe, std_out = CreatePipe, std_err = NoStream, close_fds = True}
            withCreateProcess curl $ \input output _ process -> case (input, output) of
              (Just request, Just reply) -> do
                BS.hPut request config
                hClose request
                bytes <- BS.hGet reply 4101
                if BS.length bytes > 4100
                  then pure (Left ConnectionFailed)
                  else do
                    exit <- waitForProcess process
                    pure (decodeResponse exit bytes)
              _ -> pure (Left ConnectionFailed)
    decodeResponse exit bytes =
      let (content, trailer) = BS.splitAt (BS.length bytes - 4) bytes in
      case (exit, B8.uncons trailer >>= \(separator, code) -> guard (separator == '\n') >> B8.readInt code) of
        (ExitSuccess, Just (status, rest)) | BS.null rest && status >= 100 -> Right (status, content)
        -- curl reports the status even when its response-size limit aborts the body.
        (ExitFailure 63, Just (status, rest)) | BS.null rest && status >= 100 -> Right (status, "")
        (ExitFailure 28, _) -> Left CallbackTimeout
        _ -> Left ConnectionFailed

publicAddress :: SockAddr -> Bool
publicAddress (SockAddrInet _ host) =
  not (any (contains (pack4 (hostAddressToTuple host))) ipv4Reserved)
publicAddress (SockAddrInet6 _ _ host scope) =
  let (first, second, _, _, _, _, _, _) = hostAddress6ToTuple host in
  scope == 0 && first .&. 0xe000 == 0x2000 &&
  not (any (contains (pack6 first second)) ipv6Reserved)
publicAddress _ = False

contains :: Word32 -> (Word32, Int) -> Bool
contains address (prefix, bits) =
  address `shiftR` (32 - bits) == prefix `shiftR` (32 - bits)

pack4 :: (Word8, Word8, Word8, Word8) -> Word32
pack4 (a,b,c,d) = foldl' (\acc v -> (acc `shiftL` 8) .|. fromIntegral v) 0 [a,b,c,d]

pack6 :: Word16 -> Word16 -> Word32
pack6 a b = (fromIntegral a `shiftL` 16) .|. fromIntegral b

ipv4Reserved, ipv6Reserved :: [(Word32, Int)]
ipv4Reserved = [(pack4 address, bits) | (address, bits) <-
  [ ((0,0,0,0),8), ((10,0,0,0),8), ((100,64,0,0),10), ((127,0,0,0),8)
  , ((169,254,0,0),16), ((172,16,0,0),12), ((192,0,0,0),24), ((192,0,2,0),24)
  , ((192,88,99,0),24), ((192,168,0,0),16), ((198,18,0,0),15)
  , ((198,51,100,0),24), ((203,0,113,0),24), ((224,0,0,0),3)
  ]]
ipv6Reserved = [(pack6 a b, bits) | (a,b,bits) <-
  [(0x2001,0,23), (0x2001,0xdb8,32), (0x2002,0,16), (0x3fff,0,20)]]
