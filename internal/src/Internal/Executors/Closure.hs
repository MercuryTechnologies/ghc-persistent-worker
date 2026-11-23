{-# LANGUAGE CPP #-}

-- | Resolving the closure of home modules that an evaluation needs.
--
-- Starting at the module containing the entry point, this collects its transitive home module dependencies and locates
-- the bytecode file that GHC wrote for each.
--
-- The result is independent of the executor, so it is computed before one is chosen and without holding a lock.
module Internal.Executors.Closure where

import Control.Concurrent.MVar (modifyMVar_, readMVar)
import Control.Exception (IOException, try)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT, throwE)
import Control.Monad.Trans.State.Strict (StateT (..), runStateT)
import Data.Graph (flattenSCC, stronglyConnComp)
import Data.List.Extra (nubOrd)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe, maybeToList)
import Data.Text (Text, pack)
import GHC.Fingerprint (Fingerprint, getFileHash)
import GHC.Unit.Module.Graph (ModuleGraphNode (..), NodeKey (..), mkNodeKey, moduleNodeInfoLocation)
import GHC.Unit.Module.Location (ModLocation (..))
import GHC.Unit.Types (
  GenModule (..),
  GenWithIsBoot (..),
  HomeUnitModule,
  IsBootInterface (..),
  UnitId,
  )
import GHC.Utils.Outputable (Outputable, showPprUnsafe)
import Internal.Compat.GHC914 (directKeys, externalUnitKey, reachableNodes)
import Internal.Executors.Env (ExecutorsEnv (..))
import System.Directory.OsPath (getFileSize, getModificationTime)
import System.OsPath.Extra (OsPath, fromOsPath, toOsPath)
import Types.Api (toGhcModuleName, toUnitId)
import Types.Evaluation.Deps (EvaluationDep (..), ExtraLib (..))
import Types.Evaluation.Gbc (EvaluationMain (..))
import Internal.Executors.Registry (ExecutorRegistry (..), FileStamp (..), GbcHashes)
import Types.State (WorkerState (..))
import Types.State.Make (EModuleGraph (..), LibLoadState (requested), MakeState (..))

#if defined(GBC)

import GHC.Unit.Module.ModNodeKey (ModNodeKeyWithUid (..))

#else

import Data.Text (unpack)
import GHC.Driver.Make (ModNodeKeyWithUid (..))

gbcUnsupported :: Text
gbcUnsupported = "Staged evaluation requires a GHC with the GBC backport"

ml_bytecode_file :: ModLocation -> String
ml_bytecode_file = error (unpack gbcUnsupported)

#endif

-- | Everything an evaluation needs to load, independent of the executor.
data Closure =
  Closure {
    -- | Packages directly imported by the modules.
    units :: [UnitId],
    -- | Home modules with their bytecode files, in dependency order.
    modules :: [EvaluationDep],
    -- | Native libraries requested by the modules' home units.
    extraLibs :: [ExtraLib]
  }
  deriving stock (Eq)

-- | Resolution can fail with a message and maintains the cache of file hashes.
type Resolve = StateT GbcHashes (ExceptT Text IO)

failWith :: Outputable a => String -> a -> Text
failWith message a = pack (message ++ showPprUnsafe a)

-- | The direct imports of a home module.
data ModuleDeps =
  ModuleDeps {
    -- | Imported home modules.
    modules :: [HomeUnitModule],
    -- | Imported packages.
    units :: [UnitId]
  }

-- | A home module in the module graph.
data HomeNode =
  HomeNode {
    home :: HomeUnitModule,
    -- | The bytecode file that GHC writes for the module.
    bytecode :: OsPath,
    deps :: ModuleDeps
  }

-- | The module a node represents, with its imports as recorded in the module graph.
-- The graph has an edge to a package for each direct import, and imports of hs-boot files lead to the modules.
homeNode :: ModuleGraphNode -> Maybe HomeNode
homeNode node = case node of
  ModuleNode _ info
    | NodeKey_Module ModNodeKeyWithUid {mnkModuleName = GWIB name NotBoot, mnkUnitId} <- mkNodeKey node ->
      let home = Module {moduleUnit = mnkUnitId, moduleName = name}
      in Just HomeNode {
        home,
        bytecode = toOsPath (ml_bytecode_file (moduleNodeInfoLocation info)),
        deps = ModuleDeps {
          modules = nubOrd (filter (/= home) (mapMaybe homeModule keys)),
          units = nubOrd (mapMaybe externalUnitKey keys)
        }
      }
  _ -> Nothing
  where
    keys = directKeys node

    homeModule = \case
      NodeKey_Module ModNodeKeyWithUid {mnkModuleName = GWIB name _, mnkUnitId} ->
        Just Module {moduleUnit = mnkUnitId, moduleName = name}
      _ -> Nothing

-- | The transitive home dependencies of a module, including itself, in dependency order.
-- Members of an import cycle (through hs-boot files) end up in an unspecified relative order.
homeClosure :: MakeState -> HomeUnitModule -> ExceptT Text IO [HomeNode]
homeClosure make root =
  case Map.elems (Map.fromList [(n.home, n) | n <- mapMaybe homeNode (rootNode <> reachable)]) of
    [] -> throwE (failWith "Module not in the module graph: " root)
    nodes -> pure (foldMap flattenSCC (stronglyConnComp [(n, n.home, n.deps.modules) | n <- nodes]))
  where
    -- The reachability index only holds what a node imports, not the node itself.
    rootNode = maybeToList (Map.lookup rootKey make.moduleGraphNodes)
    reachable = reachableNodes make.moduleGraphState.moduleGraph rootKey
    rootKey =
      NodeKey_Module ModNodeKeyWithUid {mnkModuleName = GWIB root.moduleName NotBoot, mnkUnitId = root.moduleUnit}

-- | The modification time and size of a file, if it is accessible.
fileStamp :: OsPath -> IO (Maybe FileStamp)
fileStamp path =
  either (const Nothing) Just <$> try @IOException do
    modified <- getModificationTime path
    size <- getFileSize path
    pure FileStamp {modified, size}

-- | The bytecode file of a module with its stamp, failing if the file is missing.
stampedBytecodeFile :: HomeNode -> ExceptT Text IO FileStamp
stampedBytecodeFile node =
  lift (fileStamp node.bytecode) >>= maybe (throwE (failWith "No bytecode file available for " node.home)) pure

-- | The content hash of a file, reusing the cached hash if the stamp is unchanged.
cachedFileHash :: OsPath -> FileStamp -> Resolve Fingerprint
cachedFileHash path stamp =
  StateT \ hashes -> case Map.lookup path hashes of
    Just (old, hash) | old == stamp -> pure (hash, hashes)
    _ -> do
      hash <- lift (getFileHash (fromOsPath path))
      pure (hash, Map.insert path (stamp, hash) hashes)

-- | A home module together with its bytecode file and the file's hash.
evaluationDep :: HomeNode -> Resolve EvaluationDep
evaluationDep node = do
  stamp <- lift (stampedBytecodeFile node)
  hash <- cachedFileHash node.bytecode stamp
  pure EvaluationDep {home = node.home, hash, deps = node.deps.modules, bytecode = node.bytecode}

-- | The native libraries requested by the home units of the modules.
closureExtraLibs :: MakeState -> [EvaluationDep] -> [ExtraLib]
closureExtraLibs make modules =
  nubOrd [
    ExtraLib {paths = toOsPath <$> paths, name = pack name}
    | uid <- nubOrd ((.home.moduleUnit) <$> modules)
    , Just (paths, names) <- [Map.lookup uid make.extraLib.requested]
    , name <- names
  ]

-- | The closure of an entry point.
resolveClosure :: MakeState -> EvaluationMain -> Resolve Closure
resolveClosure make root = do
  reachable <- lift (homeClosure make rootModule)
  modules <- traverse evaluationDep reachable
  pure Closure {
    units = nubOrd (foldMap (.deps.units) reachable),
    modules,
    extraLibs = closureExtraLibs make modules
  }
  where
    rootModule = Module {moduleUnit = toUnitId root.unit, moduleName = toGhcModuleName root.module_}

-- | Resolve the closure of an entry point against the current build state.
--
-- No lock is held during resolution, since hashing files can be slow.
-- The hash cache is snapshotted at the start and merged back at the end.
--
-- Caveat: Concurrent requests may hash the same file redundantly, which is harmless.
--
-- Caveat: The build state may change before the result is used, in which case the executor may run stale code for one
-- evaluation.
resolveClosureIn :: ExecutorsEnv -> EvaluationMain -> IO (Either Text Closure)
resolveClosureIn env root =
  runExceptT do
    make <- lift ((.make) <$> readMVar env.worker)
    executors <- lift (readMVar env.executors)
    (closure, hashes) <- runStateT (resolveClosure make root) executors.hashes
    lift (modifyMVar_ env.executors \ current -> pure current {hashes = hashes <> current.hashes})
    pure closure
