module Main (main) where

import Auth (HttpAuth (..))
import qualified Bridge
import Control.Exception (IOException, displayException, try)
import Control.Monad (unless, when)
import Data.Aeson
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as B8
import qualified Data.ByteString.Lazy.Char8 as BL
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Version (showVersion)
import Daemon
import Mcp
import Options.Applicative
import qualified Paths_codex_mcp as Paths
import Schema
import System.Environment (lookupEnv)
import System.Exit (die)
import Text.Read (readMaybe)

data Command
  = Serve Discovery Policy Transport Int
  | Status Discovery
  | ListSchema Discovery Policy (Maybe FilePath)

data Transport = Stdio | HttpOptions String Int (Maybe FilePath) (Maybe FilePath) [T.Text]

main :: IO ()
main = do
  cmd <- execParser $ info (helper <*> versionOption <*> commandParser)
    (fullDesc <> progDesc "Expose the existing Codex Managed Daemon as MCP tools")
  result <- try (run cmd) :: IO (Either IOException ())
  either (die . ("codex-mcp: " <>) . displayException) pure result

run :: Command -> IO ()
run (Status settings) =
  Bridge.inspect settings $ \daemon version -> BL.putStrLn (encode (daemonJson daemon version))
run (ListSchema settings policy source) = case source of
  Just directory -> loadRegistry directory >>= printCatalog policy
  Nothing -> Bridge.inspect settings $ \daemon _ -> do
    registry <- generateRegistry settings daemon
    verifyBinary daemon
    printCatalog policy registry
run (Serve settings policy transport seconds) = case transport of
  Stdio -> serveStdio settings policy duration
  HttpOptions bind portNumber secretFile oauthFile allowedOrigins -> do
    unless (bind `elem` ["127.0.0.1", "::1"]) $
      fail "HTTP requires an explicit loopback address. Use an authenticated HTTPS reverse proxy for remote access."
    authentication <- case oauthFile of
      Nothing -> SharedToken <$> loadToken secretFile
      Just path -> do
        when (secretFile /= Nothing) $
          fail "Use either --oauth-config or --token-file"
        config <- eitherDecodeFileStrict' path >>= either (fail . ("Invalid OAuth config: " <>)) pure
        secret <- lookupEnv "CODEX_MCP_OAUTH_SECRET" >>= maybe (fail "OAuth requires CODEX_MCP_OAUTH_SECRET") (pure . T.pack)
        when (T.null secret) (fail "OAuth requires a nonempty CODEX_MCP_OAUTH_SECRET")
        pure (OAuth config (TE.encodeUtf8 secret))
    serveHttp settings policy duration (Http bind portNumber authentication allowedOrigins)
  where
    duration = seconds * 1000000

loadToken :: Maybe FilePath -> IO BS.ByteString
loadToken secretFile = do
  secret <- case secretFile of
    Just path -> BS.readFile path
    Nothing -> maybe (fail "HTTP requires --token-file, CODEX_MCP_TOKEN, or --oauth-config") (pure . TE.encodeUtf8 . T.pack)
      =<< lookupEnv "CODEX_MCP_TOKEN"
  let credential = B8.dropWhileEnd (`elem` ['\r', '\n']) secret
      valid c = c >= 'a' && c <= 'z' || c >= 'A' && c <= 'Z' || c >= '0' && c <= '9'
                || c `elem` ("-._~+/" :: String)
  when (BS.length credential < 32 || not (B8.all valid credential)) $
    fail "Use a random bearer token of at least 32 characters (for example, openssl rand -hex 32)"
  pure credential

printCatalog :: Policy -> Registry -> IO ()
printCatalog policy registry = do
  let visible = visibleTools policy registry
      entry tool = object
        [ "name" .= toolName tool, "method" .= toolMethod tool
        , "description" .= toolDescription tool
        , "exposed" .= Map.member (toolName tool) visible
        ]
  BL.putStrLn (encode (map entry (Map.elems registry)))

commandParser :: Parser Command
commandParser = hsubparser
  ( command "serve" (info serveParser (progDesc "Serve the MCP protocol"))
 <> command "status" (info (Status <$> discovery) (progDesc "Discover and initialize a Codex connection"))
 <> command "schema" (info schemaParser (progDesc "Inspect generated client request schemas"))
  )

schemaParser :: Parser Command
schemaParser = hsubparser $ command "list" $ info
  (ListSchema <$> discovery <*> policyParser <*> optional (strOption
    (long "schema-dir" <> metavar "DIR" <> help "Inspect a previously generated bundle without connecting")))
  (progDesc "List discovered RPCs and exposure decisions as JSON")

serveParser :: Parser Command
serveParser = build <$> discovery <*> policyParser
  <*> option (eitherReader mode) (long "transport" <> metavar "stdio|http" <> value False <> help "MCP transport (default stdio)")
  <*> optional (strOption (long "host" <> metavar "ADDRESS" <> help "HTTP bind address (default 127.0.0.1)"))
  <*> optional (option (bounded 1 65535) (long "port" <> metavar "PORT" <> help "HTTP port (default 8765)"))
  <*> optional (strOption (long "token-file" <> metavar "PATH" <> help "File containing the HTTP bearer token"))
  <*> optional (strOption (long "oauth-config" <> metavar "JSON" <> help "Use an existing OAuth provider to authorize HTTP requests"))
  <*> many (strOption (long "allow-origin" <> metavar "ORIGIN" <> help "Allow an exact HTTP Origin (repeatable)"))
  <*> option (bounded 1 600) (long "rpc-timeout" <> metavar "SECONDS" <> value 30 <> showDefault <> help "Maximum wait for an RPC response")
  where
    mode "stdio" = Right False
    mode "http" = Right True
    mode _ = Left "Expected stdio or http"
    build settings policy http bind portNumber secretFile oauthFile allowedOrigins seconds =
      Serve settings policy
        (if http then HttpOptions (maybe "127.0.0.1" id bind) (maybe 8765 id portNumber) secretFile oauthFile allowedOrigins
         else Stdio) seconds

discovery :: Parser Discovery
discovery = Discovery
  <$> strOption (long "codex" <> metavar "PATH" <> value "codex" <> showDefault <> help "Codex CLI for daemon discovery")
  <*> optional (strOption (long "managed-codex" <> metavar "PATH" <> help "Override the schema generator binary"))
  <*> optional (strOption (long "socket" <> metavar "PATH" <> help "Connect directly to an existing Unix socket"))
  <*> switch (long "experimental" <> help "Enable Codex experimental RPCs and schemas")

policyParser :: Parser Policy
policyParser = build <$> many method <*> many deny
  where
    method = strOption (long "allow" <> metavar "METHOD" <> help "Replace the default allowlist (repeatable, '*' selects all eligible methods)")
    deny = strOption (long "deny" <> metavar "METHOD" <> help "Exclude an exact RPC method (repeatable)")
    build allowed denied = Policy (if null allowed then defaultMethods else Set.fromList allowed) (Set.fromList denied)

versionOption :: Parser (a -> a)
versionOption = infoOption ("codex-mcp " <> showVersion Paths.version) (long "version" <> help "Print the version")

bounded :: Int -> Int -> ReadM Int
bounded lo hi = eitherReader $ \raw -> case readMaybe raw of
  Just n | n >= lo && n <= hi -> Right n
  _ -> Left ("Expected an integer from " <> show lo <> " to " <> show hi)
