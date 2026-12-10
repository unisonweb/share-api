-- | Replaces the Unison runtime with a fresh one when the process is using too much memory.
--
-- The runtime never evicts anything it has loaded (see "Share.UnisonRuntime"), so it grows
-- as Share evaluates code from more and more codebases. Every 'intervalMinutes' this worker
-- checks the process's resident memory, and recycles the runtime if it's over the threshold.
module Share.BackgroundJobs.RuntimeRecycling (worker) where

import Control.Exception (IOException)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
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
  if memoryThresholdMB <= 0
    then Logging.logInfoText "Unison runtime recycling is disabled"
    else
      liftIO residentMemoryMB >>= \case
        Nothing ->
          -- E.g. on macOS in local development.
          Logging.logInfoText "Unison runtime recycling is disabled: can't read the process's memory usage from /proc/self/status"
        Just _ -> do
          Logging.logInfoText $
            "Unison runtime recycling is enabled: checking every "
              <> tShow intervalMinutes
              <> " minutes for memory usage over "
              <> tShow memoryThresholdMB
              <> " MiB"
          newWorker scope "unison-runtime-recycling" $ forever do
            Concurrent.threadDelay (intervalMinutes * 60 * 1_000_000)
            liftIO residentMemoryMB >>= \case
              Just usedMB | usedMB > memoryThresholdMB -> do
                Logging.logInfoText $
                  "Recycling the Unison runtime: the process is using "
                    <> tShow usedMB
                    <> " MiB, over the threshold of "
                    <> tShow memoryThresholdMB
                    <> " MiB"
                sandboxedRuntime <- asks Env.sandboxedRuntime
                UnisonRuntime.recycleRuntime sandboxedRuntime
                Metrics.tickUnisonRuntimeRecycle
              _ -> pure ()

-- | The process's resident memory in MiB, from the @VmRSS@ line of @/proc/self/status@
-- (which Linux reports in kB). 'Nothing' if it isn't available.
residentMemoryMB :: IO (Maybe Int)
residentMemoryMB = do
  try (Text.readFile "/proc/self/status") <&> \case
    Left (_ :: IOException) -> Nothing
    Right status -> listToMaybe do
      line <- Text.lines status
      Just rest <- [Text.stripPrefix "VmRSS:" line]
      [kB, "kB"] <- [Text.words rest]
      Just n <- [readMaybe @Int (Text.unpack kB)]
      pure (n `div` 1024)
