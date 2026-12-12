module MCP.Callback
  ( CallbackUrl, callbackUrl, urlText, callbackHost
  , DnsRejection (..), PublicAddress, validateAddresses, numericAddress, publicSocketAddress
  ) where

import Control.Monad (guard)
import Data.Bits
import qualified Data.ByteString.Char8 as B8
import Data.Char (isAscii, isAsciiLower, isAsciiUpper, isDigit, isHexDigit)
import Data.List (nub)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word8, Word16, Word32)
import Network.Socket
import Network.URI (URI (..), URIAuth (..), parseURI)

data CallbackUrl = CallbackUrl !Text !String

callbackHost :: CallbackUrl -> String
callbackHost (CallbackUrl _ host) = host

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
  -- Curl accepts alternate IPv4 spellings such as 0x7f.0x1.
  let numericHex = maybe False (T.all isHexDigit) (T.stripPrefix "0x" (T.toLower tld))
  guard (T.any letter tld && not numericHex)
  pure (CallbackUrl url host)
  where
    letter c = isAsciiLower c || isAsciiUpper c
    validLabel label = not (T.null label) && T.length label <= 63 &&
      not (T.isPrefixOf "-" label || T.isSuffixOf "-" label) &&
      T.all (\c -> letter c || isDigit c || c == '-') label

data DnsRejection = DnsEmpty | DnsNonPublicIPv4 | DnsNonPublicIPv6 | DnsUnsupportedAddress
  deriving (Eq, Ord, Show)

-- Every address in the resolver result must pass before a destination dial.
-- The constructor stays here so the dialer cannot consume raw DNS results.
newtype PublicAddress = PublicAddress SockAddr

validateAddresses :: [SockAddr] -> Either DnsRejection (NonEmpty PublicAddress)
validateAddresses addresses = do
  candidates <- maybe (Left DnsEmpty) Right (nonEmpty (nub addresses))
  traverse approve candidates
  where
    approve address = case address of
      SockAddrInet 443 _ -> check DnsNonPublicIPv4
      SockAddrInet6 443 _ _ _ -> check DnsNonPublicIPv6
      _ -> Left DnsUnsupportedAddress
      where check reason = if publicAddress address then Right (PublicAddress address) else Left reason

publicSocketAddress :: PublicAddress -> SockAddr
publicSocketAddress (PublicAddress address) = address

numericAddress :: PublicAddress -> IO (Maybe B8.ByteString)
numericAddress (PublicAddress address) = do
  (host, _) <- getNameInfo [NI_NUMERICHOST] True False address
  pure $ fmap (B8.pack . bracketIPv6) host
  where
    bracketIPv6 name = case address of
      SockAddrInet6 {} -> "[" ++ name ++ "]"
      _ -> name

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
