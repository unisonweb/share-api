-- | The sandboxed Unison runtime Share uses to evaluate docs and compute diffs, and the
-- settings that control when it gets recycled.
--
-- The runtime caches everything it has ever loaded or evaluated (compiled code, decompilation
-- info, the values of top-level constants), and never evicts any of it. Share evaluates code
-- from every codebase it hosts, so a single long-lived runtime grows without bound.
-- To keep memory in check we periodically replace it with a fresh one; see
-- "Share.BackgroundJobs.RuntimeRecycling".
module Share.UnisonRuntime
  ( SandboxedRuntime,
    newSandboxedRuntime,
    currentRuntime,
    recycleRuntime,

    -- * Recycling settings
    RuntimeRecycling (..),
    RecycleConfig (..),
    resolveRuntimeRecycling,
  )
where

import Data.Char qualified as Char
import Data.Text qualified as Text
import Share.Prelude
import Unison.Runtime (Runtime)
import Unison.Runtime.Interface qualified as RT
import Unison.Runtime.JIT qualified as JIT
import Unison.Symbol (Symbol)
import UnliftIO.STM qualified as STM

-- | A handle to the current sandboxed runtime, which may be swapped out for a fresh one.
--
-- Callers should fetch the current runtime with 'currentRuntime' each time they need one,
-- rather than holding on to it, otherwise they'll keep an old runtime (and its caches) alive.
newtype SandboxedRuntime = SandboxedRuntime (STM.TVar (Runtime Symbol))

newSandboxedRuntime :: IO SandboxedRuntime
newSandboxedRuntime = SandboxedRuntime <$> (startFreshRuntime >>= STM.newTVarIO)

-- | Get the runtime to use for an evaluation.
currentRuntime :: (MonadIO m) => SandboxedRuntime -> m (Runtime Symbol)
currentRuntime (SandboxedRuntime var) = STM.readTVarIO var

-- | Replace the current runtime with a fresh one.
--
-- Evaluations already running keep using the old runtime until they finish; after that
-- nothing references it and the GC reclaims it along with everything it cached.
-- There's nothing to shut down: with the JIT off (as on Share) a runtime has no threads
-- or native resources of its own beyond what its evaluations clean up.
recycleRuntime :: (MonadIO m) => SandboxedRuntime -> m ()
recycleRuntime (SandboxedRuntime var) = liftIO do
  fresh <- startFreshRuntime
  STM.atomically $ STM.writeTVar var fresh

startFreshRuntime :: IO (Runtime Symbol)
startFreshRuntime = do
  -- Each runtime gets its own JIT handle, so no state is shared between generations.
  -- The JIT is off unless UNISON_JIT is set, in which case the handle is inert and cheap.
  jit <- JIT.readConfig >>= JIT.newJIT
  RT.startRuntime jit True RT.Persistent

-- | Whether and when to recycle the runtime.
data RuntimeRecycling
  = -- | Recycling is off, with the reason why (for logging).
    RecyclingDisabled Text
  | RecyclingEnabled RecycleConfig
  deriving stock (Show, Eq)

data RecycleConfig = RecycleConfig
  { -- | Recycle once the floor of live heap data stays above this many bytes.
    liveBytesThreshold :: Word64,
    -- | Where the threshold came from (for logging).
    thresholdSource :: Text,
    -- | How long live heap data must stay above the threshold before we recycle, in seconds.
    -- This is also how long we wait after startup or a recycle before measuring again.
    windowSeconds :: Double,
    -- | The least time between two recycles, in seconds.
    minIntervalSeconds :: Double
  }
  deriving stock (Show, Eq)

-- | Work out the recycling settings from the environment.
--
-- Takes a lookup function rather than reading the environment itself so it's easy to test.
-- Returns 'Left' for a malformed Share setting, which should stop the server from starting.
--
-- Settings:
--
-- * @SHARE_RUNTIME_RECYCLE_LIVE_MB@: the threshold in MiB; @0@ turns recycling off.
-- * Otherwise the threshold is a third of the memory Nomad allows the task:
--   @NOMAD_MEMORY_MAX_LIMIT@ (set when memory oversubscription is configured) or else
--   @NOMAD_MEMORY_LIMIT@. Nomad documents both as integers in MB, and it applies them as MiB.
--   GHC's copying collector needs about twice the live data during a major GC, plus the
--   nurseries and some fragmentation, so the process's resident memory runs at 2-3x its live data.
-- * If none of those are set (e.g. local development), recycling is off.
-- * @SHARE_RUNTIME_RECYCLE_WINDOW_MINUTES@ (default 15) and
--   @SHARE_RUNTIME_RECYCLE_MIN_INTERVAL_MINUTES@ (default 30).
resolveRuntimeRecycling :: (String -> Maybe String) -> Either String RuntimeRecycling
resolveRuntimeRecycling lookupVar = do
  explicitMiB <- optionalNatural "SHARE_RUNTIME_RECYCLE_LIVE_MB"
  windowMinutes <- fromMaybe 15 <$> optionalPositive "SHARE_RUNTIME_RECYCLE_WINDOW_MINUTES"
  minIntervalMinutes <- fromMaybe 30 <$> optionalPositive "SHARE_RUNTIME_RECYCLE_MIN_INTERVAL_MINUTES"
  let enable thresholdMiB source =
        RecyclingEnabled
          RecycleConfig
            { liveBytesThreshold = fromIntegral thresholdMiB * mib,
              thresholdSource = source,
              windowSeconds = fromIntegral windowMinutes * 60,
              minIntervalSeconds = fromIntegral minIntervalMinutes * 60
            }
  pure case explicitMiB of
    Just 0 -> RecyclingDisabled "SHARE_RUNTIME_RECYCLE_LIVE_MB is 0"
    Just thresholdMiB -> enable thresholdMiB ("SHARE_RUNTIME_RECYCLE_LIVE_MB=" <> tShow thresholdMiB)
    Nothing -> case nomadLimit of
      Right (Just (var, limitMiB)) ->
        enable
          (limitMiB `div` 3)
          (Text.pack var <> "=" <> tShow limitMiB <> " (threshold is a third of it)")
      Right Nothing ->
        RecyclingDisabled "neither SHARE_RUNTIME_RECYCLE_LIVE_MB nor NOMAD_MEMORY_LIMIT is set"
      -- Nomad sets these, not us, so don't refuse to start over a value we can't make sense of.
      Left err -> RecyclingDisabled (Text.pack err)
  where
    mib :: Word64
    mib = 1024 * 1024

    -- An unset or empty variable counts as absent.
    lookupNonEmpty :: String -> Maybe String
    lookupNonEmpty var = case lookupVar var of
      Just val | not (all Char.isSpace val) -> Just val
      _ -> Nothing

    optionalNatural :: String -> Either String (Maybe Integer)
    optionalNatural var = for (lookupNonEmpty var) \val ->
      case readMaybe @Integer val of
        Just n | n >= 0 -> Right n
        _ -> Left ("Expected a non-negative whole number for " <> var <> ", but got " <> show val)

    optionalPositive :: String -> Either String (Maybe Integer)
    optionalPositive var = for (lookupNonEmpty var) \val ->
      case readMaybe @Integer val of
        Just n | n > 0 -> Right n
        _ -> Left ("Expected a positive whole number for " <> var <> ", but got " <> show val)

    -- The memory limit Nomad applies to the task, in MiB, and which variable it came from.
    nomadLimit :: Either String (Maybe (String, Integer))
    nomadLimit =
      case (optionalPositive "NOMAD_MEMORY_MAX_LIMIT", optionalPositive "NOMAD_MEMORY_LIMIT") of
        (Right (Just limit), _) -> Right (Just ("NOMAD_MEMORY_MAX_LIMIT", limit))
        (_, Right (Just limit)) -> Right (Just ("NOMAD_MEMORY_LIMIT", limit))
        (Left err, _) -> Left err
        (_, Left err) -> Left err
        (Right Nothing, Right Nothing) -> Right Nothing
