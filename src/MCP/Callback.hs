module MCP.Callback
  ( CallbackPolicy (..), callbackPolicy, CallbackUrl, callbackUrl, urlText
  , AuthorizedCallback, authorize, requestUrl, strictHost
  , DnsRejection (..), dnsIssue, PublicAddress, validateAddresses, numericAddress
  , Resolver, resolvePublic, systemResolver, boundedResolver
  ) where

import Control.Concurrent.Async (async, wait)
import Control.Concurrent.QSem (newQSem, signalQSem, waitQSem)
import Control.Exception (IOException, catch, finally, mask, onException)
import Control.Monad (guard)
import qualified Data.ByteString.Char8 as B8
import Data.Char (isAscii, isAsciiLower, isAsciiUpper, isDigit, isHexDigit, toLower)
import Data.IP (IP (..), fromHostAddress, fromHostAddress6, isMatchedTo)
import Data.List (nub)
import Data.List.NonEmpty (NonEmpty ((:|)), nonEmpty)
import Data.Text (Text)
import qualified Data.Text as T
import Network.Socket
import Network.URI (URI (..), URIAuth (..), parseURI)

-- With HTTPS and port 443 fixed, a canonical DNS name identifies one origin.
newtype Origin = Origin String deriving (Eq)
data CallbackPolicy = StrictPublic | PrivateAuthorized !(NonEmpty Origin)
data CallbackUrl = CallbackUrl !Text !Origin !String
data AuthorizedCallback = AuthorizedCallback !CallbackPolicy !CallbackUrl

callbackPolicy :: [Text] -> Maybe CallbackPolicy
callbackPolicy [] = Just StrictPublic
callbackPolicy (x:xs) = PrivateAuthorized <$> traverse parseOrigin (x :| xs)
  where
    parseOrigin raw = do
      CallbackUrl _ origin resource <- callbackUrl raw
      guard (resource == "" || resource == "/")
      pure origin

authorize :: CallbackPolicy -> CallbackUrl -> Maybe AuthorizedCallback
authorize policy target@(CallbackUrl _ origin _) = case policy of
  StrictPublic -> Just approved
  PrivateAuthorized origins -> approved <$ guard (origin `elem` origins)
  where approved = AuthorizedCallback policy target

-- Only the original spelling participates in subscription identity. Build
-- curl's authority from precisely the origin used for authorization.
urlText :: CallbackUrl -> Text
urlText (CallbackUrl url _ _) = url

requestUrl :: AuthorizedCallback -> Text
requestUrl (AuthorizedCallback _ (CallbackUrl _ (Origin host) resource)) =
  T.pack ("https://" ++ host ++ resource)

strictHost :: AuthorizedCallback -> Maybe String
strictHost (AuthorizedCallback StrictPublic (CallbackUrl _ (Origin host) _)) = Just host
strictHost (AuthorizedCallback (PrivateAuthorized _) _) = Nothing

callbackUrl :: Text -> Maybe CallbackUrl
callbackUrl url = do
  guard (T.length url <= 2048 && T.all (\c -> isAscii c && c > ' ' && c < '\DEL') url)
  uri <- parseURI (T.unpack url)
  auth <- uriAuthority uri
  let host = uriRegName auth
  guard (map toLower (uriScheme uri) == "https:" && null (uriUserInfo auth) && null (uriFragment uri)
    && uriPort auth `elem` ["", ":443"] && validCallbackHost host)
  pure (CallbackUrl url (Origin (map toLower host)) (uriPath uri ++ uriQuery uri))

validCallbackHost :: String -> Bool
validCallbackHost host = length host <= 253 && case reverse (T.splitOn "." (T.pack host)) of
  labels@(tld : _ : _) -> all validLabel labels && T.any letter tld &&
    -- Curl accepts alternate IPv4 spellings such as 0x7f.0x1.
    not (maybe False (T.all isHexDigit) (T.stripPrefix "0x" (T.toLower tld)))
  _ -> False
  where
    letter c = isAsciiLower c || isAsciiUpper c
    validLabel label = not (T.null label) && T.length label <= 63 &&
      not (T.isPrefixOf "-" label || T.isSuffixOf "-" label) &&
      T.all (\c -> letter c || isDigit c || c == '-') label

data DnsRejection = DnsLookupFailed | DnsEmpty | DnsNonPublicIPv4 | DnsNonPublicIPv6 | DnsUnsupportedAddress
  deriving (Eq, Ord, Show)

dnsIssue :: DnsRejection -> Text
dnsIssue DnsLookupFailed = "DNS lookup failed"
dnsIssue DnsEmpty = "DNS returned no addresses"
dnsIssue DnsNonPublicIPv4 = "DNS included non-public IPv4"
dnsIssue DnsNonPublicIPv6 = "DNS included non-public IPv6"
dnsIssue DnsUnsupportedAddress = "DNS included an unsupported address or port"

type Resolver = String -> IO [SockAddr]

systemResolver :: IO Resolver
systemResolver = boundedResolver $ \host ->
  map addrAddress <$> getAddrInfo (Just defaultHints {addrSocketType = Stream}) (Just host) (Just "443")

-- getAddrInfo can block in a non-interruptible C call. A cancelled caller
-- leaves only the lookup, never a dial. Hold its slot until libc returns.
boundedResolver :: Resolver -> IO Resolver
boundedResolver resolve = do
  slots <- newQSem 8
  pure $ \host -> mask $ \restore -> do
    waitQSem slots
    let release = signalQSem slots
    job <- async (restore (resolve host) `finally` release) `onException` release
    restore (wait job)

resolvePublic :: Resolver -> String -> IO (Either DnsRejection (NonEmpty PublicAddress))
resolvePublic resolve host = (validateAddresses <$> resolve host)
  `catch` \(_ :: IOException) -> pure (Left DnsLookupFailed)

-- Validate the entire answer before deduplication or any destination dial.
newtype PublicAddress = PublicAddress IP deriving (Eq)

validateAddresses :: [SockAddr] -> Either DnsRejection (NonEmpty PublicAddress)
validateAddresses addresses = do
  approved <- traverse approve addresses
  maybe (Left DnsEmpty) Right (nonEmpty (nub approved))
  where
    approve (SockAddrInet 443 raw)
      | any (isMatchedTo ip) reserved4 = Left DnsNonPublicIPv4
      | otherwise = Right (PublicAddress (IPv4 ip))
      where ip = fromHostAddress raw
    approve (SockAddrInet6 443 flow raw scope)
      | scope /= 0 || flow /= 0 || not (isMatchedTo ip "2000::/3") ||
        any (isMatchedTo ip) ["2001::/23", "2001:db8::/32", "2002::/16", "3fff::/20"] = Left DnsNonPublicIPv6
      | otherwise = Right (PublicAddress (IPv6 ip))
      where ip = fromHostAddress6 raw
    approve _ = Left DnsUnsupportedAddress
    reserved4 =
      [ "0.0.0.0/8", "10.0.0.0/8", "100.64.0.0/10", "127.0.0.0/8", "169.254.0.0/16"
      , "172.16.0.0/12", "192.0.0.0/24", "192.0.2.0/24", "192.88.99.0/24"
      , "192.168.0.0/16", "198.18.0.0/15", "198.51.100.0/24", "203.0.113.0/24", "224.0.0.0/3" ]

numericAddress :: PublicAddress -> B8.ByteString
numericAddress (PublicAddress (IPv4 ip)) = B8.pack (show ip)
numericAddress (PublicAddress (IPv6 ip)) = B8.pack ("[" ++ show ip ++ "]")
