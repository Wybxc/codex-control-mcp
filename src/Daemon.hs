module Daemon
  ( Discovery (..), Daemon, VerifiedDaemon, Binary, discover, socketPath
  , verifyDaemon, daemonIdentity, daemonVersion, daemonJson, withSchemaDocuments
  ) where

import Control.Monad (unless, when)
import Config (Duration, microseconds)
import Data.Aeson
import Data.Aeson.Types (Parser, parseEither)
import qualified Data.ByteString.Lazy as BL
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import qualified Data.Text as T
import SchemaDocument (Documents, loadDocuments)
import System.Directory (canonicalizePath, findExecutable)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import qualified System.Posix.Files as Posix
import System.Posix.Types (DeviceID, FileID, FileOffset)
import System.IO.Temp (withSystemTempDirectory)
import System.Process (CreateProcess (env), proc, readCreateProcessWithExitCode)
import System.Timeout (timeout)

data Discovery = Discovery
  { cli :: FilePath
  , binaryOverride :: Maybe FilePath
  , socketOverride :: Maybe FilePath
  , experimental :: Bool
  } deriving (Eq, Show)

-- File identity also detects ordinary replacements that reuse a version string.
data Binary = Binary
  { binaryPath :: FilePath
  , binaryVersion :: Text
  , binaryIdentity :: (DeviceID, FileID, FileOffset, Rational)
  } deriving (Eq, Show)

data Daemon = Daemon
  { socketPath :: FilePath
  , binary :: Binary
  , discoveredVersion :: Maybe Text
  , installedVersion :: Maybe Text
  , managedPath :: Maybe FilePath
  } deriving (Eq, Show)

-- The daemon reports a version, while the local filesystem identifies the
-- generator. The upstream contract connects those two observations.
data VerifiedDaemon = VerifiedDaemon Daemon Text

daemonIdentity :: VerifiedDaemon -> Binary
daemonIdentity (VerifiedDaemon daemon _) = binary daemon

daemonVersion :: VerifiedDaemon -> Text
daemonVersion (VerifiedDaemon _ running) = running

discover :: Discovery -> IO Daemon
discover settings = case socketOverride settings of
  Just path -> do
    selected <- identify (maybe (cli settings) id (binaryOverride settings))
    pure (Daemon path selected Nothing Nothing Nothing)
  Nothing -> do
    stdout <- runCli 10 (cli settings) ["app-server", "daemon", "version"]
    value <- either fail pure (eitherDecode (BL.fromStrict (encodeUtf8 stdout)))
    (path, managed, installed, running) <- either fail pure (parseEither statusFields value)
    selected <- identify (maybe managed id (binaryOverride settings))
    unless (binaryVersion selected == running) $
      fail ("Schema generator version " <> T.unpack (binaryVersion selected)
        <> " does not match running app-server version " <> T.unpack running
        <> ". Supply a matching binary with --managed-codex.")
    pure (Daemon path selected (Just running) installed (Just managed))
  where
    statusFields = withObject "daemon version" $ \o -> do
      status <- o .: "status"
      unless (status == ("running" :: Text)) (fail ("Daemon status is " <> T.unpack status))
      (,,,) <$> o .: "socketPath" <*> o .: "managedCodexPath"
            <*> o .:? "managedCodexVersion" <*> o .: "appServerVersion"

verifyBinary :: Daemon -> IO ()
verifyBinary daemon = do
  let selected = binary daemon
  current <- identify (binaryPath selected)
  unless (current == selected) (fail "Codex binary changed while preparing this connection")

verifyDaemon :: Daemon -> Value -> IO VerifiedDaemon
verifyDaemon daemon result = do
  running <- either fail pure (parseEither (serverVersion daemon) result)
  verifyBinary daemon
  pure (VerifiedDaemon daemon running)

withSchemaDocuments :: Discovery -> VerifiedDaemon -> (Documents -> Either String a) -> IO a
withSchemaDocuments settings (VerifiedDaemon daemon _) elaborate = withSystemTempDirectory "codex-mcp-schema" $ \directory -> do
  _ <- runCli 60 (binaryPath (binary daemon)) $
    ["app-server", "generate-json-schema", "--out", directory] ++ ["--experimental" | experimental settings]
  documents <- loadDocuments directory
  result <- either (ioError . userError) pure (elaborate documents)
  verifyBinary daemon
  pure result

serverVersion :: Daemon -> Value -> Parser Text
serverVersion daemon = withObject "Codex initialize result" $ \o -> do
  agent <- o .: "userAgent"
  actual <- case T.words (T.drop 1 (T.dropWhile (/= '/') agent)) of
    version : _ -> pure version
    _ -> fail "Codex initialize userAgent omitted the app-server version"
  when (actual /= binaryVersion (binary daemon) || maybe False (/= actual) (discoveredVersion daemon)) $
    fail ("Connected to app-server " <> T.unpack actual <> ", but the schema generator is "
      <> T.unpack (binaryVersion (binary daemon)))
  pure actual

daemonJson :: VerifiedDaemon -> Value
daemonJson (VerifiedDaemon daemon connected) = object
  [ "socketPath" .= socketPath daemon
  , "appServerVersion" .= connected
  , "managedCodexPath" .= managedPath daemon
  , "managedCodexVersion" .= installedVersion daemon
  , "schemaCodexPath" .= binaryPath (binary daemon)
  , "schemaCodexVersion" .= binaryVersion (binary daemon)
  ]

identify :: FilePath -> IO Binary
identify executable = do
  found <- findExecutable executable >>= maybe (fail ("Codex executable not found: " <> executable)) pure
  path <- canonicalizePath found
  before <- fingerprint path
  stdout <- runCli 10 path ["--version"]
  version <- case T.words stdout of
    ["codex-cli", v] -> pure v
    _ -> fail ("Unexpected response from " <> path <> " --version")
  after <- fingerprint path
  unless (before == after) (fail "Codex binary was replaced during version discovery")
  pure (Binary path version after)
  where
    fingerprint path = do
      file <- Posix.getFileStatus path
      pure (Posix.deviceID file, Posix.fileID file, Posix.fileSize file,
            toRational (Posix.modificationTimeHiRes file))

runCli :: Duration -> FilePath -> [String] -> IO Text
runCli duration executable args = do
  environment <- filter (\(key, _) -> key `elem` inherited) <$> getEnvironment
  let child = (proc executable args) {env = Just environment}
  result <- timeout (microseconds duration) (readCreateProcessWithExitCode child "")
  case result of
    Just (ExitSuccess, output, _) -> pure (T.pack output)
    Just (ExitFailure code, _, _) -> fail $
      unwords (executable : args) <> " failed (exit " <> show code <> ")"
    Nothing -> fail (unwords (executable : args) <> " timed out")
  where
    inherited =
      [ "PATH", "HOME", "CODEX_HOME", "TMPDIR", "LANG", "LC_ALL", "LC_CTYPE"
      , "XDG_CONFIG_HOME", "XDG_DATA_HOME", "XDG_CACHE_HOME", "XDG_STATE_HOME"
      ]
