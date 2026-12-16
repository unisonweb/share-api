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

import Data.IORef (mkWeakIORef, newIORef, readIORef)
import Share.Prelude
import Unison.Codebase.Runtime qualified as CodebaseRuntime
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
-- Evaluations already running keep using the old runtime until they finish. After that
-- nothing references it, and the next GC runs its 'CodebaseRuntime.terminate' (see
-- 'startFreshRuntime') and reclaims it along with everything it cached.
recycleRuntime :: (MonadIO m) => SandboxedRuntime -> m ()
recycleRuntime (SandboxedRuntime var) = liftIO do
  fresh <- startFreshRuntime
  STM.atomically $ STM.writeTVar var fresh

-- | Start a runtime that terminates itself once it's garbage collected.
--
-- We can't call 'CodebaseRuntime.terminate' when we replace a runtime, since evaluations may
-- still be using it, so we leave it to a finalizer. GHC may copy or rebuild an ordinary value
-- like the 'Runtime' record, so a finalizer on that could run while it's still in use.
-- Instead the finalizer goes on an 'IORef', which has a stable identity, and every
-- operation of the runtime we hand out reads that 'IORef', so it stays alive for as long as
-- anything holds the runtime.
--
-- Finalizers aren't prompt (the termination happens at some GC after the last use) and
-- aren't guaranteed to run when the process exits, which is fine for what a runtime cleans up.
startFreshRuntime :: IO (Runtime Symbol)
startFreshRuntime = do
  -- Each runtime gets its own JIT handle, so no state is shared between generations.
  -- The JIT is off unless UNISON_JIT is set, in which case the handle is inert and cheap.
  jit <- JIT.readConfig >>= JIT.newJIT
  rt <- RT.startRuntime jit True RT.Persistent
  alive <- newIORef ()
  -- The finalizer refers to the inner runtime, not to 'alive', so it doesn't keep itself alive.
  _ <- mkWeakIORef alive (CodebaseRuntime.terminate rt)
  -- Reading 'alive' after each call keeps it reachable until the call finishes.
  pure
    rt
      { CodebaseRuntime.evaluate = \codeLookup ppe profile term ->
          CodebaseRuntime.evaluate rt codeLookup ppe profile term <* readIORef alive,
        CodebaseRuntime.compileTo = \opts codeLookup ppe ref path ->
          CodebaseRuntime.compileTo rt opts codeLookup ppe ref path <* readIORef alive,
        -- The finalizer terminates the runtime; terminating it by hand too could pull it out
        -- from under evaluations that are still running.
        CodebaseRuntime.terminate = pure ()
      }

-- | When to recycle the runtime.
data RecycleConfig = RecycleConfig
  { -- | Recycle when the process's resident memory is above this many MiB. 0 turns recycling off.
    memoryThresholdMB :: Int,
    -- | How often to check memory usage, which is also the least time between recycles.
    intervalMinutes :: Int
  }
  deriving stock (Show, Eq)
