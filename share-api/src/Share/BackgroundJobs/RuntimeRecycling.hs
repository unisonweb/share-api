{-# LANGUAGE MultiWayIf #-}

-- | Replaces the Unison runtime with a fresh one when the process is using too much memory.
--
-- The runtime never evicts anything it has loaded (see "Share.UnisonRuntime"), so it grows
-- as Share evaluates code from more and more codebases. Every 'intervalMinutes' this worker
-- checks how much memory GHC's runtime holds, and recycles the runtime if it's over the threshold.
module Share.BackgroundJobs.RuntimeRecycling (worker) where

import GHC.Stats qualified as Stats
import Ki.Unlifted qualified as Ki
import Share.BackgroundJobs.Monad (Background)
import Share.BackgroundJobs.Workers (newWorker)
import Share.Env.Types qualified as Env
import Share.Metrics qualified as Metrics
import Share.Prelude
import Share.UnisonRuntime (RecycleConfig (..))
import Share.UnisonRuntime qualified as UnisonRuntime
import Share.Utils.Logging qualified as Logging
import UnliftIO.Concurrent qualified as Concurrent

worker :: Ki.Scope -> Background ()
worker scope = do
  RecycleConfig {memoryThresholdMB, intervalMinutes} <- asks Env.runtimeRecycleConfig
  statsEnabled <- liftIO Stats.getRTSStatsEnabled
  if
    | memoryThresholdMB <= 0 -> Logging.logInfoText "Unison runtime recycling is disabled"
    | not statsEnabled -> Logging.logErrorText "Unison runtime recycling is disabled: it needs GC stats, which require running with +RTS -T"
    | otherwise -> do
        Logging.logInfoText $
          "Unison runtime recycling is enabled: checking every "
            <> tShow intervalMinutes
            <> " minutes for memory usage over "
            <> tShow memoryThresholdMB
            <> " MiB"
        newWorker scope "unison-runtime-recycling" $ forever do
          Concurrent.threadDelay (intervalMinutes * 60 * 1_000_000)
          usedMB <- liftIO memoryInUseMB
          when (usedMB > memoryThresholdMB) do
            Logging.logInfoText $
              "Recycling the Unison runtime: the process is using "
                <> tShow usedMB
                <> " MiB, over the threshold of "
                <> tShow memoryThresholdMB
                <> " MiB"
            sandboxedRuntime <- asks Env.sandboxedRuntime
            UnisonRuntime.recycleRuntime sandboxedRuntime
            Metrics.tickUnisonRuntimeRecycle

-- | The memory GHC's runtime currently holds from the OS, in MiB, as of the last GC.
-- That's nearly all of Share's memory; it leaves out only what C code allocates itself.
memoryInUseMB :: IO Int
memoryInUseMB = do
  stats <- Stats.getRTSStats
  pure $ fromIntegral (Stats.gcdetails_mem_in_use_bytes (Stats.gc stats) `div` (1024 * 1024))
