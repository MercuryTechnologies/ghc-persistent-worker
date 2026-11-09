{-# LANGUAGE CPP, NoFieldSelectors #-}

module Internal.State where

import Control.Concurrent (readMVar)
import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newMVar)
import Control.Monad.Catch (MonadMask)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.Map.Strict qualified as M
import GHC (Ghc, HscEnv)
import GHC.Driver.Monad (modifySessionM, withSession)
import GHC.Unit.Home.Graph (unitEnv_new)
import Internal.Executors.Registry (ExecutorRegistry (..), newExecutorRegistry)
import qualified Internal.State.Make as Make
import Internal.State.UnitIndex (newUnitIndex)
import System.Environment (lookupEnv)
import System.IO.Temp (withSystemTempDirectory)
import System.OsPath.Extra (toOsPath)
import Types.Log (Logger (..), TraceId)
import Types.Settings (Settings (..))
import Types.State (BinPath (..), WorkerState (..))
import Types.State.BcoCache (emptyBcoCacheState)
import Types.State.Make (MakeState (..), emptyEModuleGraph, emptyLibLoadState)

newState :: Settings -> IO (MVar WorkerState)
newState settings = do
  initialPath <- lookupEnv "PATH"
  unitIndex <- newUnitIndex
  let bcoLoadState = M.empty
  newMVar WorkerState {
    path = BinPath {
      initial = toOsPath <$> initialPath,
      extra = mempty
    },
    baseSession = Nothing,
    settings,
    make = MakeState {
      moduleGraphState = emptyEModuleGraph,
      moduleGraphNodes = M.empty,
      fixedNodeFlags = M.empty,
      hug = unitEnv_new mempty,
      interp = Nothing,
      unitIndex,
      bcoLoadState,
      extraLib = emptyLibLoadState,
      bcoCache = emptyBcoCacheState
    }
  }

withExecutorRegistry ::
  MonadIO m =>
  MonadMask m =>
  Maybe TraceId ->
  (MVar ExecutorRegistry -> m a) ->
  m a
withExecutorRegistry traceId use =
  withSystemTempDirectory "ghc-worker" \ tempDir -> do
    state <- liftIO $ newMVar (newExecutorRegistry (toOsPath tempDir)) {traceId}
    use state

modifyMakeState :: MVar WorkerState -> (MakeState -> IO (MakeState, a)) -> IO a
modifyMakeState var f =
  modifyMVar var \ state -> do
    (make, a) <- f state.make
    pure (state {make}, a)

-- | Update the 'MakeState' field in the 'WorkerState'.
updateMakeState :: (MakeState -> MakeState) -> WorkerState -> WorkerState
updateMakeState f state = state {make = f state.make}

updateMakeStateVar :: MVar WorkerState -> (MakeState -> MakeState) -> IO ()
updateMakeStateVar var f = modifyMakeState var (\ s -> pure (f s, ()))

-- | Hooks that extend what 'withState' does when it restores the state into the session and stores
-- it back.
data StateHooks =
  StateHooks {
    -- | Runs after the 'MakeState' was restored into the session, and may adjust the worker state
    -- and session before the program starts.
    acquire :: (WorkerState, HscEnv) -> IO (WorkerState, HscEnv),
    -- | Runs after the request concludes and the session was stored in the worker state.
    release :: HscEnv -> WorkerState -> IO WorkerState
  }

-- | Hooks that don't do anything.
stateHooksNoop :: StateHooks
stateHooksNoop =
  StateHooks {
    acquire = pure,
    release = const pure
  }

-- | Restore the HUG, module graph and interpreter state from the worker state, since those are the only two components
-- modified by the worker that aren't already shared by the base session.
-- The hooks customize what happens after restoring and after storing.
withState ::
  Logger ->
  MVar WorkerState ->
  StateHooks ->
  Ghc a ->
  Ghc a
withState logger stateVar hooks prog = do
  modifySessionM restore
  prog <* withSession store
  where
    restore hsc_env =
      liftIO $ modifyMVar stateVar \ state -> do
        let (make, hsc_env1) = Make.loadStateCompile hsc_env state.make
        hooks.acquire (state {make}, hsc_env1)

    store hsc_env =
      liftIO $ modifyMVar_ stateVar \ state -> do
        make <- Make.storeState logger hsc_env state.make
        hooks.release hsc_env state {make}

readSettings :: MVar WorkerState -> IO Settings
readSettings state =
  (.settings) <$> readMVar state
