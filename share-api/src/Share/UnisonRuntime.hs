-- | The sandboxed Unison runtime Share uses to evaluate docs and compute diffs.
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
    RecycleConfig (..),
  )
where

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

-- | When to recycle the runtime.
data RecycleConfig = RecycleConfig
  { -- | Recycle when the process's resident memory is above this many MiB. 0 turns recycling off.
    memoryThresholdMB :: Int,
    -- | How often to check memory usage, which is also the least time between recycles.
    intervalMinutes :: Int
  }
  deriving stock (Show, Eq)
