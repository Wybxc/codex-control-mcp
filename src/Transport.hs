module Transport (withUnixWebSocket) where

import Control.Exception (bracket)
import qualified Network.Socket as Socket
import qualified Network.WebSockets as WS
import Network.WebSockets.Client (newClientConnection)
import qualified Network.WebSockets.Stream as Stream
import System.Directory (canonicalizePath)
import System.Timeout (timeout)

withUnixWebSocket :: FilePath -> (WS.Connection -> IO a) -> IO a
withUnixWebSocket path run = Socket.withSocketsDo $
  bracket (Socket.socket Socket.AF_UNIX Socket.Stream Socket.defaultProtocol) Socket.close $ \socket -> do
    -- Codex can publish a symlink whose target is shorter than the alias.
    resolved <- canonicalizePath path
    connection <- timeout 5000000 $ do
      Socket.connect socket (Socket.SockAddrUnix resolved)
      stream <- Stream.makeSocketStream socket
      let options = WS.defaultConnectionOptions
            { WS.connectionMessageDataSizeLimit = WS.SizeLimit (64 * 1024 * 1024) }
      newClientConnection stream "localhost" "/" options []
    maybe (fail "Timed out opening the Codex Unix WebSocket") run connection
