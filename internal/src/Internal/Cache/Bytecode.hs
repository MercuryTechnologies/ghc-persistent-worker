-- | LRU tracking and unloading of lazily-loaded bytecode (the @lazyByteCode@ feature, see 'Types.FeatureFlags').
module Internal.Cache.Bytecode where

import Control.Exception (mask_)
import Data.Bifunctor (bimap)
import Data.Foldable (foldr', for_, toList, traverse_)
import qualified Data.List as List
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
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
-- used.
--
-- The size is 'Nothing' when the linkable isn't available (because it was already
-- loaded and the linker only reports its usage), in which case the last known size
-- is retained.
touchBcoCache :: [(Module, Maybe Int)] -> MakeState -> MakeState
touchBcoCache usages make =
  make {
    bcoCache = make.bcoCache {
      entries = foldr touch make.bcoCache.entries usages,
      generation
    }
  }
  where
    touch (m, size) = Map.insert m BcoCacheEntry {lastAccess = generation, size = resolveSize m size}

    resolveSize m = fromMaybe (maybe 0 (.size) (Map.lookup m make.bcoCache.entries))

    generation = make.bcoCache.generation + 1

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

-- | Clear the bytecode fields in the HPT for the given evicted modules and drop them
-- from the interpreter's loader state.
unloadEvicted :: HscEnv -> MakeState -> NonEmpty (Module, BcoCacheEntry) -> IO MakeState
unloadEvicted hsc_env make evicted = do
  traverse_ (dropFromHpt make.hug . fst) evicted
  unloadModules (hscInterp hsc_env) hsc_env modules
  pure make {bcoCache = make.bcoCache {entries = Map.withoutKeys make.bcoCache.entries (Set.fromList (toList modules))}}
  where
    modules = fst <$> evicted

-- | Variant of 'unloadEvicted' that no-ops if the list is empty.
unloadEvictedList :: HscEnv -> MakeState -> [(Module, BcoCacheEntry)] -> IO MakeState
unloadEvictedList hsc_env make evicted =
  fromMaybe make <$> traverse (unloadEvicted hsc_env make) (nonEmpty evicted)

-- | If the tracked total size of 'BcoCacheState.entries' exceeds the given limit, unload the least recently used excess
-- entries.
evictBcoCache :: HscEnv -> Int -> MakeState -> IO MakeState
evictBcoCache hsc_env limit make =
  unloadEvictedList hsc_env make evicted
  where
    (_, evicted) = splitEvictions limit sorted

    sorted = reverse (List.sortOn ((.lastAccess) . snd) (Map.toList make.bcoCache.entries))
