-- | Replaces the Unison runtime with a fresh one when the process's live heap data stays high.
--
-- The runtime never evicts anything it has loaded (see "Share.UnisonRuntime"), so it grows
-- as Share evaluates code from more and more codebases. This worker watches how much heap
-- data survives major GCs, and once the floor of that over a window of time is above the
-- configured threshold, it recycles the runtime.
--
-- We measure the floor (the minimum over the window) rather than the latest value so that
-- a large request that briefly holds a lot of memory doesn't trigger a recycle; a leak raises
-- the floor, a busy moment doesn't.
module Share.BackgroundJobs.RuntimeRecycling
  ( worker,

    -- * Exposed for testing
    WatchState (..),
    Event (..),
    initialWatchState,
    step,
  )
where

import Data.Sequence (Seq)
import Data.Sequence qualified as Seq
import Data.Word (Word32)
import GHC.Clock (getMonotonicTime)
import GHC.Stats qualified as Stats
import Ki.Unlifted qualified as Ki
import Share.BackgroundJobs.Monad (Background)
import Share.BackgroundJobs.Workers (newWorker)
import Share.Env.Types qualified as Env
import Share.Metrics qualified as Metrics
import Share.Prelude
import Share.UnisonRuntime (RecycleConfig (..), RuntimeRecycling (..))
import Share.UnisonRuntime qualified as UnisonRuntime
import Share.Utils.Logging qualified as Logging
import UnliftIO.Concurrent qualified as Concurrent

-- | How often to look at the GC stats.
pollIntervalSeconds :: Int
pollIntervalSeconds = 30

-- | The fewest major GCs we need to have seen in a window before we trust its floor.
minSamples :: Int
minSamples = 3

worker :: Ki.Scope -> Background ()
worker scope = do
  asks Env.runtimeRecycling >>= \case
    RecyclingDisabled reason ->
      Logging.logInfoText ("Unison runtime recycling is disabled: " <> reason)
    RecyclingEnabled config -> do
      statsEnabled <- liftIO Stats.getRTSStatsEnabled
      if not statsEnabled
        then Logging.logErrorText "Unison runtime recycling is disabled: it needs GC stats, which require running with +RTS -T"
        else do
          Logging.logInfoText $
            "Unison runtime recycling is enabled: recycling when live heap data stays above "
              <> showMiB (liveBytesThreshold config)
              <> " (from "
              <> thresholdSource config
              <> ") for "
              <> tShow (round @Double @Int (windowSeconds config / 60))
              <> " minutes, at most once every "
              <> tShow (round @Double @Int (minIntervalSeconds config / 60))
              <> " minutes"
          newWorker scope "unison-runtime-recycling" do
            initial <- liftIO $ initialWatchState <$> getMonotonicTime <*> Stats.getRTSStats
            watch config initial

watch :: RecycleConfig -> WatchState -> Background Void
watch config = go
  where
    go st = do
      liftIO $ Concurrent.threadDelay (pollIntervalSeconds * 1_000_000)
      now <- liftIO getMonotonicTime
      stats <- liftIO Stats.getRTSStats
      let (st', events) = step config now stats st
      for_ events handleEvent
      go st'

    handleEvent :: Event -> Background ()
    handleEvent = \case
      RecycleNow liveFloor -> do
        Logging.logInfoText $
          "Recycling the Unison runtime: live heap data has stayed above "
            <> showMiB liveFloor
            <> ", over the threshold of "
            <> showMiB (liveBytesThreshold config)
        sandboxedRuntime <- asks Env.sandboxedRuntime
        UnisonRuntime.recycleRuntime sandboxedRuntime
        Metrics.tickUnisonRuntimeRecycle
      RecycleOutcome floorBefore floorAfter
        | floorAfter < liveBytesThreshold config ->
            Logging.logInfoText $
              "Recycling the Unison runtime brought live heap data from " <> showMiB floorBefore <> " down to " <> showMiB floorAfter
        | otherwise ->
            Logging.logErrorText $
              "Recycling the Unison runtime didn't bring live heap data below the threshold of "
                <> showMiB (liveBytesThreshold config)
                <> " (it went from "
                <> showMiB floorBefore
                <> " to "
                <> showMiB floorAfter
                <> "), so the memory is probably held by something other than the runtime"

showMiB :: Word64 -> Text
showMiB bytes = tShow (bytes `div` (1024 * 1024)) <> " MiB"

data WatchState = WatchState
  { -- | GC counters as of the last poll, to work out what happened since.
    prevMajorGcs :: Word32,
    prevCumulativeLiveBytes :: Word64,
    -- | (time, live bytes) for each poll that saw at least one major GC, within the window.
    samples :: Seq (Double, Word64),
    -- | When the current measurement started: worker startup or the last recycle.
    measuringSince :: Double,
    lastRecycleAt :: Maybe Double,
    -- | The floor that triggered the last recycle, until we've measured what it came down to.
    floorBeforeLastRecycle :: Maybe Word64
  }
  deriving stock (Show, Eq)

data Event
  = -- | Recycle the runtime; the live heap data floor was this many bytes.
    RecycleNow Word64
  | -- | What the floor was before the last recycle, and what it is a window later.
    RecycleOutcome Word64 Word64
  deriving stock (Show, Eq)

initialWatchState :: Double -> Stats.RTSStats -> WatchState
initialWatchState now stats =
  WatchState
    { prevMajorGcs = Stats.major_gcs stats,
      prevCumulativeLiveBytes = Stats.cumulative_live_bytes stats,
      samples = Seq.empty,
      measuringSince = now,
      lastRecycleAt = Nothing,
      floorBeforeLastRecycle = Nothing
    }

-- | Take in the GC stats from one poll, and decide what to do.
--
-- If this returns 'RecycleNow', the caller must recycle the runtime: the returned state
-- assumes it has.
step :: RecycleConfig -> Double -> Stats.RTSStats -> WatchState -> (WatchState, [Event])
step config now stats st0 =
  let -- GHC only reports live bytes for the most recent GC, which is usually a minor one and
      -- says little about what's retained. But it keeps a running total of live bytes across
      -- major GCs, so the change in that total divided by the number of major GCs since the
      -- last poll is the average live data those major GCs found.
      majorGcs = Stats.major_gcs stats
      cumulativeLive = Stats.cumulative_live_bytes stats
      newMajorGcs = majorGcs - prevMajorGcs st0
      newSamples
        | newMajorGcs > 0 =
            samples st0 Seq.|> (now, (cumulativeLive - prevCumulativeLiveBytes st0) `div` fromIntegral newMajorGcs)
        | otherwise = samples st0
      inWindow = Seq.dropWhileL (\(t, _) -> t < now - windowSeconds config) newSamples
      st1 = st0 {prevMajorGcs = majorGcs, prevCumulativeLiveBytes = cumulativeLive, samples = inWindow}
      -- We only trust the floor once we've been measuring for a whole window, so that it
      -- covers a representative stretch of time rather than, say, just after startup, or
      -- while requests that started before a recycle still hold the old runtime.
      haveFullWindow = now - measuringSince st1 >= windowSeconds config && Seq.length inWindow >= minSamples
      liveFloor = minimum (snd <$> inWindow)
   in if not haveFullWindow
        then (st1, [])
        else
          let outcome = [RecycleOutcome before liveFloor | Just before <- [floorBeforeLastRecycle st1]]
              st2 = st1 {floorBeforeLastRecycle = Nothing}
              recycleAllowed = maybe True (\t -> now - t >= minIntervalSeconds config) (lastRecycleAt st2)
           in if liveFloor > liveBytesThreshold config && recycleAllowed
                then
                  ( st2
                      { samples = Seq.empty,
                        measuringSince = now,
                        lastRecycleAt = Just now,
                        floorBeforeLastRecycle = Just liveFloor
                      },
                    outcome <> [RecycleNow liveFloor]
                  )
                else (st2, outcome)
