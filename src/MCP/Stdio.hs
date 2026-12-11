module MCP.Stdio (serve) where

import Control.Concurrent (forkIOWithUnmask)
import Control.Concurrent.Async (race, withAsync)
import Control.Concurrent.MVar
import Control.Concurrent.STM
import Control.Exception (finally, mask_)
import Control.Monad (void, when)
import Data.Aeson hiding (decode)
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import JsonRpc
import MCP.Runtime
import System.IO (hFlush, hSetBinaryMode, stdin, stdout)

data Phase = Waiting | Initializing | Ready deriving (Eq)

serve :: Runtime -> Owner -> IO ()
serve runtime principal = do
  hSetBinaryMode stdin True
  hSetBinaryMode stdout True
  peer <- atomically newPeer
  phase <- newTVarIO Waiting
  lock <- newMVar ()
  let write value = withMVar lock $ \_ -> BL.hPutStr stdout (encode value <> "\n") >> hFlush stdout
      reject ident = write . response ident . Left
      readLoop pieces len buffer
        | len + BS.length line > limit = reject RequestIdNull (rpcError (-32600) "Message too large")
        | not (BS.null rest) = do
            onLine (BL.fromChunks (reverse (line : pieces)))
            readLoop [] 0 (BS.drop 1 rest)
        | otherwise = do
            next <- BS.hGetSome stdin 8192
            if BS.null next
              then when (len + BS.length line /= 0) (onLine (BL.fromChunks (reverse (line : pieces))))
              else readLoop (line : pieces) (len + BS.length line) next
        where (line, rest) = BS.break (== 10) buffer
      onLine bytes = case decode bytes of
        Left err -> reject RequestIdNull err
        Right (JsonRpcMessageNotification note)
          | notificationMethod note == "notifications/initialized" && initializedNote note ->
              atomically (modifyTVar' phase (\p -> if p == Initializing then Ready else p))
          | notificationMethod note == "notifications/cancelled" -> atomically (cancelRequest peer note)
        Right (JsonRpcMessageRequest req) -> do
          let ident = requestId req
              method = requestMethod req
              raw = requestParams req
          p <- readTVarIO phase
          case () of
            _ | method == "initialize" && p == Waiting -> case initializeResult runtime raw of
                  Left err -> reject ident err
                  Right (_, result) -> do
                    atomically (writeTVar phase Initializing)
                    write (response ident (Right result))
              | method == "server/discover" || KM.member versionKey (metadata raw) ->
                  case validateModern raw of
                    Left err -> reject ident err
                    Right () -> startReq peer write req Modern
              | method == "ping" || (p == Ready && method /= "initialize") ->
                  startReq peer write req Legacy
              | otherwise -> reject ident (rpcError (-32600) "Expected MCP initialization")
        _ -> pure ()
      startReq target writeOut req protocol = mask_ $ do
        let ident = requestId req
        slot <- atomically (reserve target ident)
        case slot of
          Nothing -> reject RequestIdNull (rpcError (-32600) "Duplicate request ID or too many active requests")
          Just cancelled -> void $ forkIOWithUnmask $ \unmask -> unmask $
            (do
                result <- race (atomically (peerClosed target `orElse` (readTVar cancelled >>= check))) $
                  if protocol == Modern && requestMethod req == "subscriptions/listen"
                    then case listen runtime req of
                      Left err -> pure (Left err)
                      Right sub -> runListen runtime sub (atomically retry) writeOut >> pure (Right (object []))
                    else dispatch runtime (Context protocol principal) req
                case result of
                  Left () -> pure ()
                  Right reply -> writeOut (response ident reply)
              ) `finally` atomically (release target ident)
      legacyChanges = do
        previous <- readTVarIO (changes runtime)
        let wait old = do
              next <- atomically $ do
                n <- readTVar (changes runtime)
                p <- readTVar phase
                check (p == Ready && old /= n)
                pure n
              write (listChange Nothing)
              wait next
        wait previous
  withAsync legacyChanges $ \_ ->
    readLoop [] 0 BS.empty `finally` do
      atomically (stopPeer peer)
      atomically (activeCount peer >>= check . (== 0))
  where
    limit = 1024 * 1024
