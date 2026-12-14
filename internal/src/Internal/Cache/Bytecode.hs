-- | LRU tracking and unloading of bytecode.
module Internal.Cache.Bytecode where

import Control.Exception (mask_)
import Control.Lens (ix, (.~))
import Data.Bifunctor (bimap)
import Data.Foldable (for_, toList, traverse_)
import Data.Generics.Labels ()
import qualified Data.List as List
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import GHC.ByteCode.Types (bc_bcos)
import GHC.Data.FlatBag (sizeFlatBag)
import GHC.Driver.Env (HscEnv, hscInterp)
import GHC.Linker.Loader (initLoaderState)
import GHC.Linker.Types (Linkable, linkableBCOs, linkableModule)
import GHC.Runtime.Interpreter (Interp)
import GHC.Types.Unique.DSet (mkUniqDSet)
import GHC.Unit.Home.Graph (HomeUnitEnv (..), UnitEnvGraph (..), unitEnv_lookup_maybe)
import GHC.Unit.Home.ModInfo (HomeModInfo (..), HomeModLinkable (..))
import GHC.Unit.Home.PackageTable (addHomeModInfoToHpt, lookupHpt)
import GHC.Unit.Types (Module, isInteractiveModule, moduleName, moduleUnitId)
import Internal.Compat.Unload (dropModules, modifyLoaderState_)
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

-- | Drop the given modules from the interpreter's loader state, initialising it if necessary.
-- Interactive modules are ignored.
unloadModules :: Interp -> HscEnv -> NonEmpty Module -> IO ()
unloadModules interp hsc_env mods =
  mask_ do
    initLoaderState interp hsc_env
    modifyLoaderState_ interp $
      dropModules interp (mkUniqDSet (filter (not . isInteractiveModule) (toList mods)))

-- | Clear the bytecode fields in the HPT for the given evicted modules, drop them from the interpreter's loader
-- state and mark them as not resident in 'BcoCacheState.entries'.
unloadEvicted :: HscEnv -> MakeState -> NonEmpty (Module, BcoCacheEntry) -> IO MakeState
unloadEvicted hsc_env make evicted = do
  traverse_ (dropFromHpt make.hug . fst) evicted
  unloadModules (hscInterp hsc_env) hsc_env modules
  pure make {bcoCache = make.bcoCache {
    entries = foldl' (flip evict) make.bcoCache.entries modules}
  }
  where
    evict m = ix m . #resident .~ False

    modules = fst <$> evicted

-- | Variant of 'unloadEvicted' that no-ops if the list is empty.
unloadEvictedList :: HscEnv -> MakeState -> [(Module, BcoCacheEntry)] -> IO MakeState
unloadEvictedList hsc_env make evicted =
  fromMaybe make <$> traverse (unloadEvicted hsc_env make) (nonEmpty evicted)

-- | If the tracked total size of the resident entries of 'BcoCacheState.entries' exceeds the given limit, unload the
-- least recently used excess entries.
evictBcoCache :: HscEnv -> MakeState -> Int -> IO MakeState
evictBcoCache hsc_env make limit =
  unloadEvictedList hsc_env make evicted
  where
    (_, evicted) = splitEvictions limit sorted

    sorted = reverse (List.sortOn ((.lastAccess) . snd) (Map.toList (residentBcos make)))

-- | Evict bytecode from the loader state and update the tracking cache.
--
-- If the limit setting is configured, evict least recently used modules.
-- Pending eviction requests are applied regardless of the setting.
evictBytecode :: HscEnv -> WorkerState -> IO WorkerState
evictBytecode hsc_env state = do
  make0 <- maybe (pure state.make) (evictBcoCache hsc_env state.make) limit
  make <- evictPending hsc_env make0
  pure state {make}
  where
    limit = state.settings.lazyByteCodeCacheLimit

-- | Unconditionally evict the modules in 'BcoCacheState.pendingEvictions', regardless of recency or size, and clear
-- the set.
-- The requests originate from the instrumentation UI and are applied by 'evictBytecode'.
-- Modules that aren't resident are ignored.
evictPending :: HscEnv -> MakeState -> IO MakeState
evictPending hsc_env make =
  clear <$> unloadEvictedList hsc_env make evicted
  where
    clear new = new {bcoCache = new.bcoCache {pendingEvictions = mempty}}

    evicted = Map.toList (Map.restrictKeys (residentBcos make) targets)

    targets = make.bcoCache.pendingEvictions
