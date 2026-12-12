module Main (main) where

import Control.Exception (IOException, displayException, try)
import Control.Monad (when)
import Data.Aeson
import qualified Data.ByteString.Lazy.Char8 as BL
import Data.List (isPrefixOf)
import qualified Data.Text as T
import qualified Bridge
import Config
import Daemon
import qualified Mcp
import Options.Applicative
import System.Environment (getArgs)
import System.Exit (die)

data Command = Serve ServeConfig | Status Discovery | ListSchema SchemaSource
data ServeConfig = ServeConfig Discovery Transport Duration (Maybe Mcp.EventsConfig)
data Transport = Stdio | Http Mcp.Http
data SchemaSource = LocalBundle FilePath | LiveDaemon Discovery

main :: IO ()
main = do
  args <- getArgs
  let retired arg = arg == "--trusted-webhook-egress-socket" || "--trusted-webhook-egress-socket=" `isPrefixOf` arg
  when (take 1 args == ["webhook-egress"] || any retired args) $
    die "Dedicated webhook egress was removed. Review the network and select Strict Public or explicitly authorize each --private-webhook-origin."
  commandLine <- execParser $ info (helper <*> versionOption <*> commands)
    (fullDesc <> progDesc "Expose the existing Codex Managed Daemon as MCP tools")
  result <- try (run commandLine) :: IO (Either IOException ())
  either (die . ("codex-mcp: " <>) . displayException) pure result

run :: Command -> IO ()
run (Status settings) =
  Bridge.inspect settings (BL.putStrLn . encode . daemonJson)
run (ListSchema source) = case source of
  LocalBundle directory -> Bridge.schemaReportFromDirectory directory >>= BL.putStrLn . encode
  LiveDaemon settings -> Bridge.inspectSchema settings (BL.putStrLn . encode)
run (Serve (ServeConfig settings transport duration events)) = case transport of
  Stdio -> Mcp.serveStdioConfigured settings duration events
  Http http -> Mcp.serveHttpConfigured settings duration events http

commands :: Parser Command
commands = hsubparser
  ( command "serve" (info (helper <*> serve) (progDesc "Serve the MCP protocol"))
 <> command "status" (info (helper <*> (Status <$> discovery)) (progDesc "Discover and initialize a Codex connection"))
 <> command "schema" (info (helper <*> schema) (progDesc "Inspect generated client request schemas"))
  )

schema :: Parser Command
schema = hsubparser $ command "list" $ info
  (helper <*> (ListSchema <$> source))
  (progDesc "List RPCs and exposure decisions as JSON")
  where
    source = LocalBundle <$> path "schema-dir" "DIR" "Inspect an exported bundle without connecting"
         <|> LiveDaemon <$> discovery

serve :: Parser Command
serve = hsubparser
  ( command "stdio" (info (helper <*> withTransport (pure Stdio)) (progDesc "Serve MCP over stdio"))
 <> command "http" (info (helper <*> withTransport (Http <$> http)) (progDesc "Serve Streamable HTTP"))
  )
  where
    withTransport transport = Serve <$> (ServeConfig <$> discovery <*> transport <*> timeoutOption <*> eventsOption)
    eventsOption = optional $ Mcp.EventsConfig
      <$> path "private-events-state" "DIR" "Enable webhooks for this single trusted account, with state in an owner-only directory"
      <*> many (strOption (long "private-webhook-origin" <> metavar "HTTPS_ORIGIN"
          <> help "Select Private Authorized. Trust host DNS and routing for this exact HTTPS origin. Repeat for each origin."))
    timeoutOption = option (auto >>= either readerError pure . seconds)
      (long "rpc-timeout" <> metavar "SECONDS" <> value defaultTimeout <> help "RPC response deadline (default 30 seconds)")
    http = Mcp.Http <$> endpoint
      <*> many (strOption (long "allow-origin" <> metavar "ORIGIN" <> help "Allow an exact browser Origin"))
    endpoint = Mcp.Unix <$> path "socket" "PATH" "Create an MCP HTTP socket in an owner-only directory"
           <|> Mcp.LoopbackTCP
               <$> option (eitherReader loopback) (long "host" <> metavar "ADDRESS" <> value IPv4 <> help "Loopback address (default 127.0.0.1)")
               <*> option (auto >>= either readerError pure . port) (long "port" <> metavar "PORT" <> value defaultPort <> help "Loopback port (default 8765)")
               <*> path "token-file" "PATH" "Read the HTTP bearer token from an owner-only file"
    loopback "127.0.0.1" = Right IPv4
    loopback "::1" = Right IPv6
    loopback _ = Left "Expected 127.0.0.1 or ::1"

discovery :: Parser Discovery
discovery = Discovery
  <$> strOption (long "codex" <> metavar "PATH" <> value "codex" <> showDefault <> help "Codex CLI for daemon discovery")
  <*> optional (path "managed-codex" "PATH" "Override the schema generator binary")
  <*> optional (path "codex-socket" "PATH" "Connect to an existing Codex daemon socket")
  <*> switch (long "experimental" <> help "Include experimental Codex methods and fields")

path :: String -> String -> String -> Parser FilePath
path name label detail = strOption (long name <> metavar label <> help detail)

versionOption :: Parser (a -> a)
versionOption = infoOption ("codex-mcp " <> T.unpack version) (long "version" <> help "Print the version")
