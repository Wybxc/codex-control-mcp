module Main (main) where

import Control.Concurrent (myThreadId, throwTo)
import Control.Exception (IOException, catch)
import MCP.Callback (publicSocketAddress, systemResolver)
import System.Environment (getArgs)
import System.Exit (ExitCode (ExitSuccess), die)
import System.Posix.Signals (Handler (CatchOnce), installHandler, sigTERM)
import WebhookEgress (runEgressWith)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [path] -> do
      thread <- myThreadId
      _ <- installHandler sigTERM (CatchOnce (throwTo thread ExitSuccess)) Nothing
      resolve <- systemResolver
      runEgressWith resolve (pure . publicSocketAddress) path
        `catch` \(_ :: IOException) -> die "Cannot serve the private webhook egress socket"
    _ -> die "Usage: codex-mcp-webhook-egress /absolute/private/dial.sock"
