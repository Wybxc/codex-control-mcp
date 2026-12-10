module Auth
  ( HttpAuth (..), OAuthConfig, Access (..), mcpPath
  , authorizeToken, oauthMiddleware, validateIntrospection
  ) where

import Control.Exception (try)
import Control.Monad (guard, unless)
import Crypto.Hash (Digest, SHA256, hash)
import Data.Aeson
import Data.Aeson.Types (parseMaybe)
import qualified Data.ByteArray as BA
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as B8
import qualified Data.ByteString.Lazy as BL
import Data.Char (toLower)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8)
import Network.HTTP.Client qualified as Client
import Network.HTTP.Client.TLS (tlsManagerSettings)
import Network.HTTP.Types
import Network.URI (URI (..), URIAuth (..), parseURI)
import qualified Network.Wai as Wai
import System.Timeout (timeout)

data HttpAuth
  = SharedToken BS.ByteString
  | OAuth OAuthConfig BS.ByteString

data OAuthConfig = OAuthConfig
  { resource :: URI
  , issuer :: URI
  , introspection :: URI
  , clientId :: Text
  , scope :: Text
  , subjects :: [Text]
  }

data Access = Granted | InvalidToken | WrongSubject | InsufficientScope | ProviderUnavailable
  deriving (Eq, Show)

mcpPath, metadataPath :: BS.ByteString
mcpPath = "/mcp"
metadataPath = "/.well-known/oauth-protected-resource" <> mcpPath

instance FromJSON OAuthConfig where
  parseJSON = withObject "OAuth config" $ \o -> do
    resourceUri <- o .: "resource" >>= httpsUri "resource"
    issuerUri <- o .: "issuer" >>= httpsUri "issuer"
    introspectionUri <- o .: "introspectionEndpoint" >>= httpsUri "introspectionEndpoint"
    oauthClientId <- o .: "introspectionClientId"
    requiredScope <- o .: "scope"
    allowedSubjects <- o .: "subjects"
    unless (uriPath resourceUri == B8.unpack mcpPath) $
      fail "OAuth resource must have the path /mcp"
    unless (not (T.null requiredScope) && T.all scopeChar requiredScope) $
      fail "OAuth scope must be a single nonempty scope token"
    unless (not (T.null oauthClientId) && not (null allowedSubjects) && all (not . T.null) allowedSubjects) $
      fail "OAuth introspectionClientId and allowed subjects are required"
    pure (OAuthConfig resourceUri issuerUri introspectionUri oauthClientId requiredScope allowedSubjects)
    where
      httpsUri field raw = case parseURI raw of
        Just uri
          | uriScheme uri == "https:"
          , Just authority <- uriAuthority uri
          , null (uriUserInfo authority)
          , not (null (uriRegName authority))
          , null (uriQuery uri)
          , null (uriFragment uri) -> pure uri
        _ -> fail (field <> " must be an absolute HTTPS URL without credentials, query or fragment")
      scopeChar c = c >= '!' && c <= '~' && c /= '"' && c /= '\\'

authorizeToken :: BS.ByteString -> Maybe Text -> IO (Maybe Value)
authorizeToken secret = authenticate
  where
    credentials = hash secret :: Digest SHA256
    authenticate candidate = pure $ do
      presented <- candidate
      let fingerprint = hash (encodeUtf8 presented) :: Digest SHA256
      guard (BA.constEq credentials fingerprint)
      pure (String "bridge-owner")

-- The middleware handles OAuth before the MCP SDK. Every path other than
-- the fixed MCP endpoint and public discovery metadata is rejected here.
oauthMiddleware :: OAuthConfig -> BS.ByteString -> [Text] -> IO Wai.Middleware
oauthMiddleware config secret allowedOrigins = do
  manager <- Client.newManager tlsManagerSettings
  endpoint <- Client.parseRequest (show (introspection config))
  let authenticate = checkToken manager endpoint config secret
  pure $ \app request respond -> do
    let path = Wai.rawPathInfo request
        method = Wai.requestMethod request
        origins = [origin | (name, origin) <- Wai.requestHeaders request, name == hOrigin]
        allowed = case origins of
          [] -> True
          [origin] -> origin `elem` map encodeUtf8 allowedOrigins
          _ -> False
        cors = case origins of
          [origin] | allowed ->
            [("Access-Control-Allow-Origin", origin), ("Access-Control-Expose-Headers", "WWW-Authenticate"), ("Vary", "Origin")]
          _ -> []
        reply status headers value = respond (Wai.responseLBS status
          (headers ++ [(hContentType, "application/json"), (hCacheControl, "no-store")])
          (if method == methodHead then "" else encode value))
        problem status headers message = reply status (headers ++ cors) (object ["error" .= (message :: Text)])
        challenge = [(hWWWAuthenticate, "Bearer resource_metadata=\"" <> metadataUrl config
            <> "\", scope=\"" <> encodeUtf8 (scope config) <> "\"")]
        insufficient = map (fmap (<> ", error=\"insufficient_scope\"")) challenge
    if path `elem` [metadataPath, "/.well-known/oauth-protected-resource"] then
      if method `elem` [methodGet, methodHead]
        then reply status200 [("Access-Control-Allow-Origin", "*")] (metadata config)
        else problem status405 [(hAllow, "GET, HEAD")] "Method not allowed"
    else if path /= mcpPath then
      problem status404 [] "Not found"
    else if not allowed then
      problem status403 [] "Origin not allowed"
    else if method == methodOptions then
      app request respond
    else do
      access <- maybe (pure InvalidToken) authenticate (requestToken request)
      case access of
        Granted -> app request respond
        InvalidToken -> problem status401 challenge "Unauthorized"
        WrongSubject -> problem status403 [] "Forbidden"
        InsufficientScope -> problem status403 insufficient "Insufficient scope"
        ProviderUnavailable -> problem status503 [] "OAuth token verification unavailable"

metadataUrl :: OAuthConfig -> BS.ByteString
metadataUrl config = B8.pack $ show ((resource config) { uriPath = B8.unpack metadataPath })

metadata :: OAuthConfig -> Value
metadata config = object
  [ "resource" .= show (resource config)
  , "authorization_servers" .= [show (issuer config)]
  , "scopes_supported" .= [scope config]
  , "bearer_methods_supported" .= [String "header"]
  ]

requestToken :: Wai.Request -> Maybe BS.ByteString
requestToken request = do
  [authorization] <- pure [value | (name, value) <- Wai.requestHeaders request, name == hAuthorization]
  [scheme, token] <- pure (B8.words authorization)
  guard (B8.map toLower scheme == "bearer" && BS.length token <= 8192)
  pure token

checkToken :: Client.Manager -> Client.Request -> OAuthConfig -> BS.ByteString -> BS.ByteString -> IO Access
checkToken manager endpoint config secret bearer = do
  let post = Client.urlEncodedBody [("token", bearer), ("token_type_hint", "access_token")] $
        Client.applyBasicAuth (urlEncode True (encodeUtf8 (clientId config))) (urlEncode True secret) $
        endpoint { Client.redirectCount = 0, Client.responseTimeout = Client.responseTimeoutMicro 5000000 }
      inspect response
        | Client.responseStatus response /= status200 = pure ProviderUnavailable
        | otherwise = do
            body <- Client.brReadSome (Client.responseBody response) 65537
            pure $ if BL.length body > 65536
              then ProviderUnavailable
              else either (const ProviderUnavailable) (validateIntrospection config) (eitherDecode body)
  result <- try (timeout 5000000 (Client.withResponse post manager inspect))
  pure $ case result of
    Right (Just access) -> access
    Right Nothing -> ProviderUnavailable
    Left (_ :: Client.HttpException) -> ProviderUnavailable

validateIntrospection :: OAuthConfig -> Value -> Access
validateIntrospection config = maybe InvalidToken id . parseMaybe (withObject "token introspection" inspect)
  where
    inspect o = do
      active <- o .: "active"
      if not active then pure InvalidToken else do
        tokenIssuer <- o .:? "iss"
        tokenType <- o .:? "token_type"
        member <- o .: "sub"
        aud <- o .: "aud"
        audience <- case aud of
          String uri -> pure [uri]
          values -> parseJSON values
        scopes <- T.words <$> (o .:? "scope" .!= "")
        pure $
          if T.pack (show (resource config)) `notElem` audience
            || maybe False (/= T.pack (show (issuer config))) tokenIssuer
            || maybe False ((/= "bearer") . T.toLower) tokenType
          then InvalidToken
          else if member `notElem` subjects config then WrongSubject
          else if scope config `notElem` scopes then InsufficientScope
          else Granted
