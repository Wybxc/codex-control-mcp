module Main (main) where

import Control.Exception (IOException, displayException, try)
import Data.Aeson
import qualified Data.ByteString.Lazy.Char8 as BL
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Bridge
import Config
import Daemon
import qualified Mcp
import Options.Applicative
import Schema
import System.Exit (die)
import Text.Read (readMaybe)
import ToolPolicy

data Command = Serve ServeConfig | Status Discovery | ListSchema SchemaSource Policy
data ServeConfig = ServeConfig Discovery Policy Transport Duration
data Transport = Stdio | Http Mcp.Http
data SchemaSource = LocalBundle FilePath | LiveDaemon Discovery

main :: IO ()
main = do
  commandLine <- execParser $ info (helper <*> versionOption <*> commands)
    (fullDesc <> progDesc "Expose the existing Codex Managed Daemon as MCP tools")
  result <- try (run commandLine) :: IO (Either IOException ())
  either (die . ("codex-mcp: " <>) . displayException) pure result

run :: Command -> IO ()
run (Status settings) =
  Bridge.inspect settings $ \daemon running -> BL.putStrLn (encode (daemonJson daemon running))
run (ListSchema source policy) = case source of
  LocalBundle directory -> loadRegistry directory >>= printCatalog policy
  LiveDaemon settings -> Bridge.inspect settings $ \daemon _ -> do
    registry <- generateRegistry settings daemon
    verifyBinary daemon
    printCatalog policy registry
run (Serve (ServeConfig settings policy transport duration)) = case transport of
  Stdio -> Mcp.serveStdio settings policy duration
  Http http -> Mcp.serveHttp settings policy duration http

printCatalog :: Policy -> Registry -> IO ()
printCatalog policy registry = do
  let entry tool = object
        [ "name" .= toolName tool, "method" .= toolMethod tool
        , "description" .= toolDescription tool
        , "exposed" .= authorizedMethod policy (toolMethod tool)
        ]
  BL.putStrLn (encode (map entry (Map.elems registry)))

commands :: Parser Command
commands = hsubparser
  ( command "serve" (info (helper <*> serve) (progDesc "Serve the MCP protocol"))
 <> command "status" (info (helper <*> (Status <$> discovery)) (progDesc "Discover and initialize a Codex connection"))
 <> command "schema" (info (helper <*> schema) (progDesc "Inspect generated client request schemas"))
  )

schema :: Parser Command
schema = hsubparser $ command "list" $ info
  (helper <*> (ListSchema <$> source <*> policyParser))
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
    withTransport transport = Serve <$> (ServeConfig <$> discovery <*> policyParser <*> transport <*> timeoutOption)
    timeoutOption = option (integerOption seconds)
      (long "rpc-timeout" <> metavar "SECONDS" <> value defaultTimeout <> help "RPC response deadline (default 30 seconds)")
    http = Mcp.Http <$> endpoint
      <*> many (strOption (long "allow-origin" <> metavar "ORIGIN" <> help "Allow an exact browser Origin"))
    endpoint = Mcp.Unix <$> path "socket" "PATH" "Create an MCP HTTP socket in an owner-only directory"
           <|> Mcp.LoopbackTCP
               <$> option (eitherReader loopback) (long "host" <> metavar "ADDRESS" <> value IPv4 <> help "Loopback address (default 127.0.0.1)")
               <*> option (integerOption port) (long "port" <> metavar "PORT" <> value defaultPort <> help "Loopback port (default 8765)")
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

policyParser :: Parser Policy
policyParser = Policy <$> (buildAllow <$> many allowOption)
  <*> (Set.fromList <$> many (option readMethod (long "deny" <> metavar "RPC" <> help "Exclude an exact RPC method")))
  where
    allowOption = option (eitherReader readAllow)
      (long "allow" <> metavar "RPC" <> help "Replace the default allowlist, or use '*' for every eligible method")
    readAllow "*" = Right AllEligibleMethods
    readAllow raw = ExplicitMethods . Set.singleton <$> methodName (T.pack raw)
    buildAllow [] = DefaultMethods
    buildAllow methods = foldr merge DefaultMethods methods
    merge AllEligibleMethods _ = AllEligibleMethods
    merge _ AllEligibleMethods = AllEligibleMethods
    merge (ExplicitMethods a) (ExplicitMethods b) = ExplicitMethods (a <> b)
    merge a _ = a
    readMethod = eitherReader (methodName . T.pack)

path :: String -> String -> String -> Parser FilePath
path name label detail = strOption (long name <> metavar label <> help detail)

integerOption :: (Int -> Either String a) -> ReadM a
integerOption build = eitherReader $ maybe (Left "Expected an integer") build . readMaybe

versionOption :: Parser (a -> a)
versionOption = infoOption ("codex-mcp " <> T.unpack version) (long "version" <> help "Print the version")
