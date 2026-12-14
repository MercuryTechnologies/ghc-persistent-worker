-- | The executor's record of the modules it has loaded, and the decision which modules of a request to load.
--
-- Requests carry their complete closure, so the executor compares it with the record and loads only what is missing or
-- outdated.
--
-- Loading a new version of a module doesn't automatically reload modules that were loaded earlier and depend on it, so dependents
-- within the closure are selected for loading too.
-- Stale dependents outside of the closure are instead dropped from the record, which makes them count as missing the
-- next time a request needs them.
module Internal.Executor.LoaderUpdate where

import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import qualified Data.Set as Set
import Data.Set (Set, (\\))
import Data.Text (Text)
import Types.Api (HomeModule)
import Types.Evaluation.Gbc (GbcModule (..))

-- | A loaded module, as recorded when it was loaded.
-- The dependencies are kept so that dependents can be reloaded when the module changes.
data LoadedModule =
  LoadedModule {
    -- | Hash of the bytecode file that was loaded.
    hash :: Text,
    deps :: [HomeModule]
  }
  deriving stock (Eq, Show)

type Loaded = Map HomeModule LoadedModule

-- | The divergence of the current loader state from the closure required by a new request.
data LoaderUpdate =
  LoaderUpdate {
    -- | The modules to load, in dependency order.
    outdated :: [GbcModule],
    -- | Loaded modules outside of the request whose loaded version is stale.
    dropped :: [HomeModule]
  }
  deriving stock (Eq, Show)

-- | The transitive reverse dependencies of the roots among the loaded modules, excluding the roots themselves.
heldDependents :: Loaded -> [HomeModule] -> Set HomeModule
heldDependents loaded roots =
  go (Set.fromList roots) roots \\ Set.fromList roots
  where
    reverseDeps = Map.fromListWith (++) [(dep, [k]) | (k, m) <- Map.toList loaded, dep <- m.deps]

    go seen = \case
      [] -> seen
      k : rest ->
        let new = filter (`Set.notMember` seen) (Map.findWithDefault [] k reverseDeps)
        in go (foldr Set.insert seen new) (new ++ rest)

-- | Whether the module has been loaded with the same hash.
isCurrent :: Loaded -> GbcModule -> Bool
isCurrent loaded m =
  maybe False ((== m.hash) . (.hash)) (Map.lookup m.home loaded)

-- | The modules that must be loaded, because they are missing or changed, and their dependents.
-- The closure must be in dependency order, which the result preserves.
outdatedModules :: Loaded -> [GbcModule] -> [GbcModule]
outdatedModules loaded closure =
  reverse (snd (foldl' step (Set.empty, []) closure))
  where
    step (outdated, acc) m
      | isCurrent loaded m && not (any (`Set.member` outdated) m.deps) = (outdated, acc)
      | otherwise = (Set.insert m.home outdated, m : acc)

-- | Decide what to load for the closure of a request.
loaderUpdate :: Loaded -> [GbcModule] -> LoaderUpdate
loaderUpdate loaded closure =
  LoaderUpdate {
    outdated,
    dropped = Set.toList (heldDependents loaded replaced \\ Set.fromList ((.home) <$> closure))
  }
  where
    outdated = outdatedModules loaded closure

    replaced = [m.home | m <- outdated, Map.member m.home loaded]

-- | Remove evicted modules and their loaded dependents from the record.
evictLoaded :: [HomeModule] -> Loaded -> Loaded
evictLoaded evicted loaded =
  foldl' (flip Map.delete) loaded (evicted ++ Set.toList (heldDependents loaded evicted))

-- | Record successfully loaded modules.
updateLoaded :: LoaderUpdate -> Loaded -> Loaded
updateLoaded plan loaded =
  Map.union
    (Map.fromList [(m.home, LoadedModule {hash = m.hash, deps = m.deps}) | m <- plan.outdated])
    (Map.withoutKeys loaded (Set.fromList plan.dropped))
