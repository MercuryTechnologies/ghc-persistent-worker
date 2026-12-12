{-# LANGUAGE CPP #-}

-- | Compatibility with GHCs that have abstract link dependency resolution.
module Internal.Compat.Gbc.Linkables where

#if defined(LINKABLES)

import Control.Concurrent.Async (replicateConcurrently_)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, readMVar)
import Data.IORef (atomicModifyIORef', newIORef)
import Data.Maybe (mapMaybe)
import GHC.Driver.Env (HscEnv (..))
import GHC.Linker.Deps (LinkDepsOpts, ldUseByteCode, resolveLinkDeps)
import qualified GHC.Linker.Types
import GHC.Linker.Types (LinkDeps)
import GHC.Linker.Types (LoaderState (..))
import GHC.Types.SrcLoc (SrcSpan)
import GHC.Types.Unique.DSet (UniqDSet)
import GHC.Unit.Finder (findExactModule)
import GHC.Unit.Finder.Types (InstalledFindResult)
import GHC.Unit.Home.Graph (HomeUnitGraph)
import GHC.Unit.Home.ModInfo (HomeModInfo)
import GHC.Unit.Types (InstalledModule)
import GHC.Unit.Types (Module, UnitId)
import Internal.Cache.Bytecode (linkableBcoUsage)
import Language.Haskell.Syntax.ImpExp (IsBootInterface (NotBoot))

#endif

#if defined(GBC)

import Control.Monad (void, when)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes)
import GHC.Linker.Types (LinkableUsage)
import GHC.Unit.Env (UnitEnv (..))
import GHC.Unit.Home.Graph (lookupHugByModule)
import GHC.Unit.Module.Deps (LinkablePartUsage (..))

#elif defined(LINKABLES)

import GHC.Driver.Config.Finder (initFinderOpts)
import GHC.Driver.Env (hsc_home_unit, hsc_units)
import GHC.Linker.Deps (LinkModule (..))
import GHC.Linker.Types (Linkable (..))
import GHC.Unit.Home.Graph (HomeUnitEnv (..))

#endif

#if defined(LINKABLES)

-- | Query the Finder for a home module's location.
findExactModuleIn :: HscEnv -> HomeUnitGraph -> InstalledModule -> IO InstalledFindResult

-- | Modules whose bytecode was used by a link, with BCO counts for those that were newly loaded.
linkDepsBcoUsage :: LinkDeps -> [(Module, Maybe Int)]

-- | Hook into the native 'resolveLinkDeps' to execute the supplied callback to lazily load missing bytecode.
--
-- When restoring modules from cache, HPT entries are initialized without bytecode.
-- When 'resolveLinkDeps' classifies a module as @needed@ for the first time, we pass it to the callback action to
-- ensure bytecode is loaded, whether from @gbc@ files or interface Core.
-- The callback runs on the given number of threads, one module after another on each.
resolveHomeLinkDeps ::
  Int ->
  (HomeModInfo -> IO HomeModInfo) ->
  HscEnv ->
  LinkDepsOpts ->
  LoaderState ->
  SrcSpan ->
  [Module] ->
  IO (ResolvedLinkDeps, [HomeModInfo])

#endif

#if defined(GBC)

type ResolvedLinkDeps = ([LinkableUsage], [Module], [UnitId], UniqDSet UnitId)

findExactModuleIn hsc_env _ module_ =
  findExactModule hsc_env module_ NotBoot

-- Usages of already loaded linkables don't carry the bytecode, so their size is unknown.
linkDepsBcoUsage deps =
  [
    (m, Map.lookup m needed)
    | usage <- deps.ldAllLinkables
    , any isByteCode usage.linkableParts
    , let m = usage.linkableModule
  ]
  where
    needed = Map.fromList (mapMaybe linkableBcoUsage deps.ldNeededLinkables)

    isByteCode = \case
      ByteCodeLinkablePartUsage {} -> True
      FileLinkablePartUsage {} -> False

resolveHomeLinkDeps threads addByteCode hsc_env opts pls srcSpan mods = do
  resolved@(_, needed, _, _) <- resolveLinkDeps opts pls srcSpan mods
  homeMods <- catMaybes <$> traverse (`lookupHugByModule` hsc_env.hsc_unit_env.ue_home_unit_graph) needed
  when (ldUseByteCode opts) do
    void (traverseOnThreads threads addByteCode homeMods)
  pure (resolved, homeMods)

#elif defined(LINKABLES)

type ResolvedLinkDeps = ([Linkable], [LinkModule], UniqDSet UnitId, [UnitId])

findExactModuleIn hsc_env hug module_ =
  findExactModule hsc_env.hsc_FC (initFinderOpts hsc_env.hsc_dflags) other_fopts (hsc_units hsc_env)
    (Just (hsc_home_unit hsc_env)) module_ NotBoot
  where
    other_fopts = initFinderOpts . homeUnitEnv_dflags <$> hug

linkDepsBcoUsage deps =
  fmap Just <$> mapMaybe linkableBcoUsage deps.ldAllLinkables

resolveHomeLinkDeps threads addByteCode _ opts pls srcSpan mods = do
  (loaded, needed, neededUnits, units) <- resolveLinkDeps opts pls srcSpan mods
  needed' <-
    if ldUseByteCode opts
    then traverseOnThreads threads addHome needed
    else pure needed
  pure ((loaded, needed', neededUnits, units), [hmi | LinkHomeModule hmi <- needed'])
  where
    addHome = \case
      LinkHomeModule hmi -> LinkHomeModule <$> addByteCode hmi
      lm -> pure lm

#endif

#if defined(LINKABLES)

-- | 'traverse' on a fixed number of threads, which take the elements from the list as they
-- become free. The results keep the order of the list. With one thread, this is 'traverse'.
-- If an action throws, the other threads are cancelled and the exception is rethrown.
traverseOnThreads :: Int -> (a -> IO b) -> [a] -> IO [b]
traverseOnThreads n f xs
  | n <= 1 = traverse f xs
  | otherwise = do
    slots <- traverse (\ x -> (x,) <$> newEmptyMVar) xs
    queue <- newIORef slots
    let next = atomicModifyIORef' queue \case
          [] -> ([], Nothing)
          y : ys -> (ys, Just y)
        worker = next >>= maybe (pure ()) \ (x, slot) -> f x >>= putMVar slot >> worker
    replicateConcurrently_ (min n (length xs)) worker
    traverse (readMVar . snd) slots

#endif
