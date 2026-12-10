{-# LANGUAGE CPP, NoFieldSelectors #-}

module Internal.State where

import Control.Concurrent (readMVar)
import Control.Concurrent.MVar (MVar, modifyMVar, newMVar)
import Control.Monad.Catch (MonadMask)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.Map.Strict qualified as M
import Data.Text (Text)
import GHC (Ghc, HscEnv)
import GHC.Driver.Monad (modifySessionM, withSession)
import GHC.Unit.Home.Graph (unitEnv_new)
import Internal.Cache.Bytecode (evictBcoCache)
import Internal.Diagnostics (modifyMVarTraced, modifyMVarTraced_)
import qualified Internal.State.Make as Make
import Internal.State.UnitIndex (newUnitIndex)
import System.Environment (lookupEnv)
import System.IO.Temp (withSystemTempDirectory)
import System.OsPath.Extra (toOsPath)
import Types.Settings (Settings (..))
import Types.Log (Logger (..))
import Types.State (BinPath (..), WorkerState (..))
import Types.Executors.State (ExecutorsState, newExecutorsState)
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
      bcoCache = M.empty,
      bcoAccessCounter = 0
    }
  }

withExecutorsState ::
  MonadIO m =>
  MonadMask m =>
  (MVar ExecutorsState -> m a) ->
  m a
withExecutorsState use =
  withSystemTempDirectory "ghc-worker" \ tempDir -> do
    state <- liftIO $ newMVar $ newExecutorsState (toOsPath tempDir)
    use state

modifyMakeState :: MVar WorkerState -> (MakeState -> IO (MakeState, a)) -> IO a
modifyMakeState var f =
  modifyMVar var \ state -> do
    (make, a) <- f state.make
    pure (state {make}, a)

-- | 'modifyMakeState' with the lock tracing of 'modifyMVarTraced', for a site that runs GHC or
-- linker code while it holds the lock.
modifyMakeStateTraced :: Text -> MVar WorkerState -> (MakeState -> IO (MakeState, a)) -> IO a
modifyMakeStateTraced site var f =
  modifyMVarTraced site var \ state -> do
    (make, a) <- f state.make
    pure (state {make}, a)

-- | Update the 'MakeState' field in the 'WorkerState'.
updateMakeState :: (MakeState -> MakeState) -> WorkerState -> WorkerState
updateMakeState f state = state {make = f state.make}

updateMakeStateVar :: MVar WorkerState -> (MakeState -> MakeState) -> IO ()
updateMakeStateVar var f = modifyMakeState var (\ s -> pure (f s, ()))

-- | Restore the HUG, module graph and interpreter state from the worker state, since those are the only two components
-- modified by the worker that aren't already shared by the base session.
-- After the program completes, if lazy bytecode unloading is enabled ('Settings.lazyByteCodeCacheLimit'), evicts
-- least-recently-used lazily-loaded bytecode entries exceeding the configured size limit.
withState ::
  Logger ->
  MVar WorkerState ->
  ((WorkerState, HscEnv) -> IO (WorkerState, HscEnv)) ->
  Ghc a ->
  Ghc a
withState logger stateVar setup prog = do
  modifySessionM restore
  prog <* withSession store
  where
    restore hsc_env =
      liftIO $ modifyMVarTraced "withState.restore" stateVar \ state -> do
        let (make, hsc_env1) = Make.loadStateCompile hsc_env state.make
        setup (state {make}, hsc_env1)

    store hsc_env =
      liftIO $ modifyMVarTraced_ "withState.store" stateVar \ state -> do
        make0 <- Make.storeState logger hsc_env state.make
        make1 <- maybe (pure make0) (\ limit -> evictBcoCache hsc_env limit make0) state.settings.lazyByteCodeCacheLimit
        pure state {make = make1}

readSettings :: MVar WorkerState -> IO Settings
readSettings state =
  (.settings) <$> readMVar state
