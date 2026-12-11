module CodexReconcile (withReconciliation) where

import CodexEvents
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (link, withAsync)
import Control.Concurrent.STM
import Control.Monad (forM_, when)
import Data.Aeson
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (Parser, parseMaybe)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time.Clock (getCurrentTime)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Rpc (Connection, Outcome (..), dispatch)
import Schema

-- Codex globally broadcasts thread status. Turn/item notifications are scoped to
-- attached connections. Read only loaded or newly active conversations through
-- the admitted tools, with a small retry window for persisted turn metadata.
withReconciliation :: Connection -> Registry -> Capture -> ((Signal -> STM ()) -> IO a) -> IO a
withReconciliation connection registry sink action = do
  jobs <- newTVarIO (Map.empty :: Map.Map Text Int)
  since <- floor <$> getPOSIXTime
  withAsync (bootstrap jobs) $ \initial ->
    withAsync (loop jobs since Map.empty) $ \worker -> do
      link initial
      link worker
      action $ \signal -> case signal of
        Flags thread _ active ->
          modifyTVar' jobs (add thread (if active then 1 else 3))
        _ -> pure ()
  where
    add key attempts entries
      | Map.size entries >= 128 && Map.notMember key entries = entries
      | otherwise = Map.insertWith max key attempts entries
    invoke name fields = case lookupTool name registry >>= either (const Nothing) Just . flip admitObject (KM.fromList fields) of
      Nothing -> pure Nothing
      Just request -> do
        outcome <- dispatch 2 connection request
        pure $ case outcome of Responded value -> Just value; _ -> Nothing
    bootstrap jobs = do
      threads <- invoke "codex_thread_loaded_list" ["limit" .= (128 :: Int)]
      let loaded = fromMaybe [] (threads >>= parseMaybe (withObject "loaded threads" (\o -> o .: "data")))
      forM_ (take 128 loaded) $ \thread -> do
        details <- invoke "codex_thread_read" ["threadId" .= (thread :: Text)]
        let status = details >>= parseMaybe (withObject "thread/read" (\o -> o .: "thread" >>= (.: "status")))
        forM_ (status >>= statusSignal thread) $ \signal -> case signal of
          Flags _ _ True -> do
            now <- getCurrentTime
            atomically $ do
              pushSignal sink now signal
              modifyTVar' jobs (add thread 1)
          _ -> pure ()
    loop jobs since watched = do
      (thread, retries) <- atomically $ do
        queue <- readTVar jobs
        case Map.maxViewWithKey queue of
          Nothing -> retry
          Just (entry, rest) -> writeTVar jobs rest >> pure entry
      value <- invoke "codex_thread_turns_list" ["threadId" .= thread, "limit" .= (4 :: Int)]
      let turns = fromMaybe [] (value >>= parseMaybe (withObject "turn history" (.: "data")))
          previous = Map.findWithDefault [] thread watched
          facts = [(idValue, signal, recent fields) | record@(Object fields) <- turns,
                    Just signal@(Turn _ idValue _) <- [historyTurn thread record]]
          active = [ident | (ident, Turn _ _ "inProgress", _) <- facts]
          finished = [signal | (ident, signal@(Turn _ _ status), timestampIsRecent) <- facts,
              status /= "inProgress", ident `elem` previous || timestampIsRecent]
          recent fields = fromMaybe False $ parseMaybe (\o -> do
            stamp <- o .:? "completedAt" :: Parser (Maybe Integer)
            pure (maybe False (>= since) stamp)) fields
          updated = if null active then (if null finished && retries > 1 then watched else Map.delete thread watched)
            else Map.insert thread active (if Map.size watched >= 128 then Map.deleteMin watched else watched)
      now <- getCurrentTime
      atomically $ do
        forM_ facts $ \(_, signal, _) -> case signal of
          Turn _ _ "inProgress" -> pushSignal sink now signal
          _ -> pure ()
        mapM_ (pushSignal sink now) finished
      when (null finished && retries > 1) $ do
        threadDelay 250000
        atomically (modifyTVar' jobs (add thread (retries - 1)))
      loop jobs since updated
