-- | LRU tracking and unloading of bytecode.
module Internal.Cache.Bytecode where

import Control.Concurrent.MVar (readMVar)
import Control.Exception (mask_)
import Control.Lens (ix, (.~))
import Data.Bifunctor (bimap, first)
import Data.Foldable (for_, toList, traverse_)
import Data.Generics.Labels ()
import qualified Data.List as List
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import GHC.ByteCode.Types (bc_bcos)
import GHC.Data.FlatBag (sizeFlatBag)
import GHC.Linker.Types (Linkable, linkableBCOs, linkableModule)
import GHC.Runtime.Interpreter (Interp)
import GHC.Types.Unique.DSet (mkUniqDSet)
import GHC.Unit.Home.Graph (HomeUnitEnv (..), UnitEnvGraph (..), unitEnv_lookup_maybe)
import GHC.Unit.Home.ModInfo (HomeModInfo (..), HomeModLinkable (..))
import GHC.Unit.Home.PackageTable (addHomeModInfoToHpt, lookupHpt)
import GHC.Unit.Types (Module, isInteractiveModule, moduleName, moduleUnitId)
import Internal.Compat.Unload (dropModules, modifyLoaderState_)
import Internal.Executors.Env (ExecutorsEnv (..))
import Types.Api (RequestId, homeModuleFromGhc)
import Types.Executor.Protocol (EvictionResult (..), ExecutorTask (..), displayExecutorsError)
import Types.Executor.Transport (ExecutorTransport (..))
import Internal.Executors.Registry (ExecutorProcess (..), ExecutorRegistry (..), ManagedExecutor (..))
import Types.Log (Logger (..))
import Types.Settings (Settings (..))
import Types.State (WorkerState (..))
import Types.State.BcoCache (BcoCacheEntry (..), BcoCacheState (..))
import Types.State.Make (MakeState (..))

-- | Count the number of BCOs in a 'Linkable' as a coarse proxy measure for memory usage.
-- Note: this ignores @LazyBCOs@.
linkableBcoCount :: Linkable -> Int
linkableBcoCount lnk =
  sum (fromIntegral . sizeFlatBag . bc_bcos <$> linkableBCOs lnk)

-- | Module and BCO count of a 'Linkable' if it contains bytecode.
linkableBcoUsage :: Linkable -> Maybe (Module, Int)
linkableBcoUsage lnk
  | null (linkableBCOs lnk) = Nothing
  | otherwise = Just (linkableModule lnk, linkableBcoCount lnk)

-- | Increase the generation and update the LRU cache entries for each module that had its bytecode loaded or
-- used, marking them as resident.
--
-- The size is 'Nothing' when the linkable isn't available (because it was already loaded and the linker only reports
-- its usage), in which case the last known size is retained, even if the module was evicted in the meantime.
touchBcoCache :: [(Module, Maybe Int)] -> MakeState -> MakeState
touchBcoCache usages make =
  make {
    bcoCache = make.bcoCache {
      entries = foldl' (flip touch) make.bcoCache.entries usages,
      generation
    }
  }
  where
    touch (m, size) =
      Map.insert m BcoCacheEntry {lastAccess = generation, size = resolveSize m size, resident = True}

    resolveSize m = fromMaybe (maybe 0 (.size) (Map.lookup m make.bcoCache.entries))

    generation = make.bcoCache.generation + 1

-- | The cache entries whose bytecode is currently loaded.
residentBcos :: MakeState -> Map.Map Module BcoCacheEntry
residentBcos make = Map.filter (.resident) make.bcoCache.entries

-- | Clear the bytecode field of a module's HPT entry.
dropFromHpt :: UnitEnvGraph HomeUnitEnv -> Module -> IO ()
dropFromHpt hug target =
  for_ unitEnv \ hue -> do
    lookupHpt (homeUnitEnv_hpt hue) (moduleName target) >>= traverse_ \ hmi ->
      addHomeModInfoToHpt (clear hmi) (homeUnitEnv_hpt hue)
  where
    clear hmi = hmi {hm_linkable = hmi.hm_linkable {homeMod_bytecode = Nothing}}

    unitEnv = unitEnv_lookup_maybe (moduleUnitId target) hug

-- | Break the list of cache entries where the total size of BCOs exceeds the given number.
splitEvictions :: Int -> [(Module, BcoCacheEntry)] -> ([(Module, BcoCacheEntry)], [(Module, BcoCacheEntry)])
splitEvictions limit entries =
  bimap (fmap fst) (fmap fst) $
    break (\ (_, size) -> size >= limit) $
    zip entries $
    scanl (+) 0 [entry.size | (_, entry) <- entries]

-- | Drop the given modules from the interpreter's loader state, if it has been initialised.
-- Interactive modules are ignored.
unloadModules :: Interp -> NonEmpty Module -> IO ()
unloadModules interp mods =
  mask_ $
  modifyLoaderState_ interp $
  dropModules interp (mkUniqDSet (filter (not . isInteractiveModule) (toList mods)))

-- | Clear the bytecode fields in the HPT for the given evicted modules, drop them from the
-- interpreter's loader state and mark them as not resident in 'BcoCacheState.entries'.
unloadEvicted :: MakeState -> NonEmpty (Module, BcoCacheEntry) -> IO MakeState
unloadEvicted make evicted = do
  traverse_ (dropFromHpt make.hug . fst) evicted
  for_ make.interp \ interp -> unloadModules interp modules
  pure make {bcoCache = make.bcoCache {
    entries = foldl' (flip evict) make.bcoCache.entries modules}
  }
  where
    evict m = ix m . #resident .~ False

    modules = fst <$> evicted

-- | Variant of 'unloadEvicted' that no-ops if the list is empty.
unloadEvictedList :: MakeState -> [(Module, BcoCacheEntry)] -> IO (MakeState, [Module])
unloadEvictedList make evicted =
  maybe (pure (make, [])) (fmap (, fst <$> evicted) . unloadEvicted make) (nonEmpty evicted)

-- | If the tracked total size of the resident entries of 'BcoCacheState.entries' exceeds the given limit, unload the
-- least recently used excess entries, and return them.
evictBcoCache :: MakeState -> Int -> IO (MakeState, [Module])
evictBcoCache make limit =
  unloadEvictedList make evicted
  where
    (_, evicted) = splitEvictions limit sorted

    sorted = reverse (List.sortOn ((.lastAccess) . snd) (Map.toList (residentBcos make)))

-- | Evict bytecode from the loader state and update the tracking cache.
--
-- If the limit setting is configured, evict least recently used modules.
-- Pending eviction requests are applied regardless of the setting.
--
-- Returns the modules that were evicted.
evictWorkerBytecode :: WorkerState -> IO (WorkerState, [Module])
evictWorkerBytecode state = do
  (make0, limited) <- maybe (pure (state.make, [])) (evictBcoCache state.make) limit
  (make, pending) <- evictPending make0
  pure (state {make}, limited ++ pending)
  where
    limit = state.settings.lazyByteCodeCacheLimit

-- | Unconditionally evict the modules in 'BcoCacheState.pendingEvictions', regardless of recency or size, and clear
-- the set.
-- The requests originate from the instrumentation UI and are applied by 'evictBytecode'.
-- Modules that aren't resident are ignored.
evictPending :: MakeState -> IO (MakeState, [Module])
evictPending make =
  first clear <$> unloadEvictedList make evicted
  where
    clear new = new {bcoCache = new.bcoCache {pendingEvictions = mempty}}

    evicted = Map.toList (Map.restrictKeys (residentBcos make) targets)

    targets = make.bcoCache.pendingEvictions

-- | Send eviction requests for the given modules to all registered executors.
evictInExecutors :: ExecutorsEnv -> RequestId -> [Module] -> IO ()
evictInExecutors ExecutorsEnv {executors, transport = ExecutorTransport {evaluate}, logger} requestId evicted =
  for_ (nonEmpty (homeModuleFromGhc <$> evicted)) \ modules -> do
    registry <- readMVar executors
    for_ registry.executors \ managed ->
      checkResponse =<< evaluate managed.executor.socket requestId (EvictModules modules)
  where
    checkResponse = \case
      Left err ->
        logger.debug ("Eviction failed: " <> displayExecutorsError err)
      Right Evicted ->
        pure ()
      Right (EvictionFailure err) ->
        logger.debug ("Eviction failed: " <> err)

-- | Evict bytecode from the worker's and executors' loader states if it exceeds the limit.
evictBytecode :: ExecutorsEnv -> RequestId -> WorkerState -> IO WorkerState
evictBytecode env requestId state = do
  (new, evicted) <- evictWorkerBytecode state
  new <$ evictInExecutors env requestId evicted
