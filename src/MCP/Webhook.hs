module MCP.Webhook
  ( SigningKey, signingKey, encodedKey
  , Post, signedPost, DeliveryError (..), callbackReason, deliveryIssue, retryable, signature, verify, digestText
  ) where

import Control.Monad (guard)
import Crypto.Hash (Digest, SHA256, hash)
import Crypto.MAC.HMAC (HMAC, hmac)
import Crypto.Random (getRandomBytes)
import Data.Aeson
import qualified Data.ByteArray as BA
import qualified Data.ByteArray.Encoding as BE
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as B8
import qualified Data.ByteString.Lazy as BL
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Data.Time.Clock.POSIX (getPOSIXTime)
import MCP.Callback (CallbackUrl, DnsRejection (..), dnsIssue)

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

data DeliveryError = DnsRejected !DnsRejection | CallbackTimeout
  | ConnectionFailed | TrustedEgressFailed | TlsFailed | RedirectRejected | ResponseTooLarge | ChallengeFailed
  deriving (Eq, Ord, Show)

callbackReason :: DeliveryError -> Text
callbackReason (DnsRejected DnsLookupFailed) = "connection_failed"
callbackReason (DnsRejected _) = "invalid_url"
callbackReason CallbackTimeout = "timeout"
callbackReason ChallengeFailed = "challenge_failed"
callbackReason RedirectRejected = "challenge_failed"
callbackReason _ = "connection_failed"

retryable :: DeliveryError -> Bool
retryable problem = problem `elem` [CallbackTimeout, ConnectionFailed, TrustedEgressFailed, DnsRejected DnsLookupFailed, TlsFailed]

deliveryIssue :: DeliveryError -> Text
deliveryIssue (DnsRejected reason) = dnsIssue reason
deliveryIssue CallbackTimeout = "timeout"
deliveryIssue ConnectionFailed = "egress or connection failed"
deliveryIssue TrustedEgressFailed = "trusted egress unavailable or refused the tunnel"
deliveryIssue TlsFailed = "TLS failed"
deliveryIssue RedirectRejected = "redirect rejected"
deliveryIssue ResponseTooLarge = "response limit exceeded"
deliveryIssue ChallengeFailed = "challenge rejected"

type Post = CallbackUrl -> Text -> Text -> [SigningKey] -> BS.ByteString -> IO (Either DeliveryError (Int, BS.ByteString))

signedPost :: (CallbackUrl -> [BS.ByteString] -> BS.ByteString -> IO (Either DeliveryError (Int, BS.ByteString))) -> Post
signedPost send target subscription ident keys body = do
  timestamp <- floor <$> getPOSIXTime
  let sign = B8.unwords (map (\key -> signature key ident timestamp body) keys)
  send target
    [ "Content-Type: application/json"
    , "X-MCP-Subscription-Id: " <> encodeUtf8 subscription
    , "webhook-id: " <> encodeUtf8 ident
    , "webhook-timestamp: " <> B8.pack (show timestamp)
    , "webhook-signature: " <> sign
    ] body

verify :: Post -> CallbackUrl -> Text -> SigningKey -> IO (Either DeliveryError ())
verify post target subscription key = do
  nonce <- getRandomBytes 24 :: IO BS.ByteString
  let nonceBytes = BE.convertToBase BE.Base16 nonce
      challenge = decodeUtf8 nonceBytes
      body = BL.toStrict (encode (object ["type" .= String "verification", "challenge" .= challenge]))
  reply <- post target subscription ("msg_verification_" <> challenge) [key] body
  pure $ do
    (status, payload) <- reply
    case decodeStrict' payload of
      Just (Echo echoed) | status >= 200 && status < 300 && BA.constEq nonceBytes (encodeUtf8 echoed) -> Right ()
      _ -> Left ChallengeFailed

newtype Echo = Echo Text
instance FromJSON Echo where parseJSON = withObject "verification response" (fmap Echo . (.: "challenge"))
