module Config
  ( Loopback (..), bindAddress, Port, port, portNumber, defaultPort
  , Duration, seconds, microseconds, defaultTimeout, version
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import Data.Version (showVersion)
import qualified Paths_codex_mcp as Package

data Loopback = IPv4 | IPv6

bindAddress :: Loopback -> String
bindAddress IPv4 = "127.0.0.1"
bindAddress IPv6 = "::1"

newtype Port = Port { portNumber :: Int }

defaultPort :: Port
defaultPort = Port 8765

port :: Int -> Either String Port
port n | n >= 1 && n <= 65535 = Right (Port n)
       | otherwise = Left "Port must be between 1 and 65535"

newtype Duration = Duration { microseconds :: Int }

defaultTimeout :: Duration
defaultTimeout = Duration 30000000

seconds :: Int -> Either String Duration
seconds n | n >= 1 && n <= 600 = Right (Duration (n * 1000000))
          | otherwise = Left "RPC timeout must be between 1 and 600 seconds"

version :: Text
version = T.pack (showVersion Package.version)
