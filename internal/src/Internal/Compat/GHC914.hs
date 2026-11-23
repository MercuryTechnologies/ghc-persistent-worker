{-# LANGUAGE CPP #-}

module Internal.Compat.GHC914 where

import GHC (DynFlags, InteractiveImport (..), Located, ModIface, ModSummary, Module, ModuleGraph, ModuleName, PkgQual)
import GHC.Driver.Config (initEvalOpts)
import GHC.Driver.Env (HscEnv (..))
import GHC.Driver.Plugins (PluginWithArgs, StaticPlugin (..))
import GHCi.Message (EvalOpts)
import qualified GHC.Driver.Session as GHC
import GHC.Iface.Syntax (IfaceBindingX, IfaceImport (..), IfaceMaybeRhs, IfaceTopBndrInfo, ImpIfaceList (..))
import GHC.LanguageExtensions (Extension)
import GHC.Tc.Types (ImpUserList (..), ImportUserSpec (..))
import GHC.Types.Name.Reader (GlobalRdrEnv, forceGlobalRdrEnv, globalRdrEnvLocal)
import GHC.Unit.Module.Graph (ModuleGraphNode, NodeKey)
import GHC.Unit.Types (UnitId)
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Types.Imports as Imports

#if MIN_VERSION_GLASGOW_HASKELL(9,14,0,0)

import Data.Functor ((<&>))
import GHC.Driver.Config (EvalStep (..))
import GHC.Driver.Env (hsc_units)
import GHC.Driver.Flags (OnOff (..))
import GHC.Types.Basic (ImportLevel (..))
import GHC.Unit.Env (UnitEnv (..))
import GHC.Unit.Home.Graph (unitEnv_keys)
import GHC.Unit.Info (GenericUnitInfo (..))
import GHC.Unit.Module.Graph (
  ModuleGraphNode (..),
  ModuleNodeEdge (..),
  ModuleNodeInfo (..),
  NodeKey (..),
  edgeTargetKey,
  mgMapM,
  mgNodeDependencies,
  mgReachableLoop,
  mkModuleEdge,
  )
import GHC.Unit.State (UnitState (..), lookupUnitId)
import GHC.Unit.Types (toUnitId)
import GHC.Types.Name.Set (nameSetElemsStable)
import GHC.Types.Avail (sortAvails)
import GHC.Types.Name.Reader (globalRdrEnvElts, gresToAvailInfo)
import GHC.Unit.Module.ModIface (IfaceSimplifiedCore (..), IfaceTopEnv (..), set_mi_simplified_core)
import GHC.Unit.Module.WholeCoreBindings (emptyIfaceForeign)

hscModuleGraph :: HscEnv -> ModuleGraph
hscModuleGraph hsc_env = hsc_env.hsc_unit_env.ue_module_graph

hscSetModuleGraph :: ModuleGraph -> HscEnv -> HscEnv
hscSetModuleGraph ue_module_graph hsc_env = hsc_env {hsc_unit_env = hsc_env.hsc_unit_env {ue_module_graph}}

edgeTarget :: ModuleNodeEdge -> NodeKey
edgeTarget = edgeTargetKey

-- | The level of an edge.
edgeImportLevel :: ModuleNodeEdge -> Imports.ImportLevel
edgeImportLevel ModuleNodeEdge {edgeLevel} = importLevel edgeLevel

-- | The level of an import in a module's text.
textualImportLevel :: (ImportLevel, PkgQual, Located ModuleName) -> Imports.ImportLevel
textualImportLevel (level, _, _) = importLevel level

importLevel :: ImportLevel -> Imports.ImportLevel
importLevel = \case
  NormalLevel -> Imports.NormalLevel
  SpliceLevel -> Imports.SpliceLevel
  QuoteLevel -> Imports.QuoteLevel

-- | The nodes reachable from a key, with hs-boot imports followed to the module they stand for.
-- Whether the key's own node is included depends on the GHC version.
reachableNodes :: ModuleGraph -> NodeKey -> [ModuleGraphNode]
reachableNodes mg key = mgReachableLoop mg [key]

-- | The keys of the nodes a node imports, with hs-boot nodes replaced by their modules.
directKeys :: ModuleGraphNode -> [NodeKey]
directKeys = mgNodeDependencies True

-- | The unit of an edge to an external unit.
externalUnitKey :: NodeKey -> Maybe UnitId
externalUnitKey = \case
  NodeKey_ExternalUnit unit -> Just unit
  _ -> Nothing

-- | An edge at a level.
levelledEdge :: Imports.ImportLevel -> NodeKey -> ModuleNodeEdge
levelledEdge = \case
  Imports.NormalLevel -> mkModuleEdge NormalLevel
  Imports.SpliceLevel -> mkModuleEdge SpliceLevel
  Imports.QuoteLevel -> mkModuleEdge QuoteLevel

-- | A module's edge to an external unit it imports at a level.
levelledExternalUnitEdges :: Imports.ImportLevel -> UnitId -> [ModuleNodeEdge]
levelledExternalUnitEdges level unit = [levelledEdge level (NodeKey_ExternalUnit unit)]

-- | The edges at their levels.
levelledEdges :: Set (Imports.ImportLevel, NodeKey) -> [ModuleNodeEdge]
levelledEdges = map (uncurry levelledEdge) . Set.toList

textualImports :: (a, PkgQual, Located ModuleName) -> (PkgQual, Located ModuleName)
textualImports (_, pkg, name) = (pkg, name)

setExtraDecls :: Maybe [IfaceBindingX IfaceMaybeRhs IfaceTopBndrInfo] -> ModIface -> ModIface
setExtraDecls new =
  set_mi_simplified_core $ new <&> \ mi_sc_extra_decls ->
    IfaceSimplifiedCore {mi_sc_foreign = emptyIfaceForeign, ..}

-- | Like 'mapMG', but monadic.
mapMGM :: (ModSummary -> IO ModSummary) -> ModuleGraph -> IO ModuleGraph
mapMGM f = mgMapM $ \mni -> case mni of
  ModuleNodeCompile ms -> ModuleNodeCompile <$> f ms
  _ -> pure mni

-- | Like @mkIfaceImports@ in 'GHC.Iface.Make', which is not exported.
mkIfaceImports :: [ImportUserSpec] -> [IfaceImport]
mkIfaceImports = map \case
  ImpUserSpec decl ImpUserAll -> IfaceImport decl ImpIfaceAll
  ImpUserSpec decl (ImpUserExplicit env parents) ->
    IfaceImport decl (ImpIfaceExplicit (sortAvails env) (nameSetElemsStable parents))
  ImpUserSpec decl (ImpUserEverythingBut ns) -> IfaceImport decl (ImpIfaceEverythingBut (nameSetElemsStable ns))

ifaceTopEnv :: GlobalRdrEnv -> [IfaceImport] -> IfaceTopEnv
ifaceTopEnv rdrEnv imports =
  IfaceTopEnv (sortAvails (gresToAvailInfo (globalRdrEnvElts exports))) imports
  where
    exports = forceGlobalRdrEnv (globalRdrEnvLocal rdrEnv)

impliedXFlags :: [(Extension, Bool, Extension)]
impliedXFlags =
  [compat ext dep | (ext, dep) <- GHC.impliedXFlags]
  where
    compat ext = \case
      On dep -> (ext, True, dep)
      Off dep -> (ext, False, dep)

-- | A @UnitNode@ for each external unit the active unit depends on, and for each unit those depend on, transitively.
--
-- GHC's downsweep adds these nodes for the external units a unit's modules import (@loopUnit@), but a unit restored from
-- the cache has no downsweep. The explicit dependencies of the unit, from its @-package@ flags, are a superset of the
-- units its modules import, and the dependencies come from the package database, as @loopUnit@ takes them. Home units
-- are left out, as they are not external.
externalUnitNodes :: HscEnv -> [ModuleGraphNode]
externalUnitNodes hsc_env =
  go Set.empty [toUnitId unit | (unit, _) <- explicitUnits units]
  where
    units = hsc_units hsc_env

    home = unitEnv_keys hsc_env.hsc_unit_env.ue_home_unit_graph

    go seen = \case
      [] -> []
      uid : rest
        | Set.member uid seen || Set.member uid home -> go seen rest
        | Just info <- lookupUnitId units uid ->
          UnitNode (unitDepends info) uid : go (Set.insert uid seen) (unitDepends info <> rest)
        | otherwise -> go (Set.insert uid seen) rest

-- | An interactive context import for a whole module.
moduleImport :: Module -> InteractiveImport
moduleImport = IIModule

-- | Evaluation options for running a statement without single-stepping.
initEvalOptsNoStep :: DynFlags -> EvalOpts
initEvalOptsNoStep dflags = initEvalOpts dflags EvalStepNone

-- | A static plugin that needs no initialisation by the plugin loader.
mkStaticPlugin :: PluginWithArgs -> StaticPlugin
mkStaticPlugin plugin = StaticPlugin plugin True
#else

import Control.Monad (forM)
import GHC (moduleName)
import GHC.Unit.Module.ModIface (IfaceTopEnv (..))
import GHC.Unit.Module.Graph (ModuleGraph (..), ModuleGraphNode (..), ModuleNodeInfo (..))
import Data.Maybe (fromMaybe)
import GHC.Unit.Module.Graph (mgReachable, nodeDependencies)

#if defined(MWB)

import GHC.Unit.Module.ModIface (set_mi_extra_decls)

setExtraDecls :: Maybe [IfaceBindingX IfaceMaybeRhs IfaceTopBndrInfo] -> ModIface -> ModIface
setExtraDecls = set_mi_extra_decls

#else

import GHC (mi_extra_decls)

setExtraDecls :: Maybe [IfaceBindingX IfaceMaybeRhs IfaceTopBndrInfo] -> ModIface -> ModIface
setExtraDecls mi_extra_decls iface = iface {mi_extra_decls}

#endif

hscModuleGraph :: HscEnv -> ModuleGraph
hscModuleGraph hsc_env = hsc_env.hsc_mod_graph

hscSetModuleGraph :: ModuleGraph -> HscEnv -> HscEnv
hscSetModuleGraph hsc_mod_graph hsc_env = hsc_env {hsc_mod_graph}

edgeTarget :: NodeKey -> NodeKey
edgeTarget = id

-- | GHC 9.10 has no import levels.
edgeImportLevel :: NodeKey -> Imports.ImportLevel
edgeImportLevel _ = Imports.NormalLevel

-- | GHC 9.10 has no import levels.
textualImportLevel :: (PkgQual, Located ModuleName) -> Imports.ImportLevel
textualImportLevel _ = Imports.NormalLevel

reachableNodes :: ModuleGraph -> NodeKey -> [ModuleGraphNode]
reachableNodes mg key = fromMaybe [] (mgReachable mg key)

directKeys :: ModuleGraphNode -> [NodeKey]
directKeys = nodeDependencies True

-- | GHC 9.10 has no edges to external units.
externalUnitKey :: NodeKey -> Maybe UnitId
externalUnitKey _ = Nothing

-- | GHC 9.10 has no import levels, so this is a plain edge.
levelledEdge :: Imports.ImportLevel -> NodeKey -> NodeKey
levelledEdge _ = id

-- | GHC 9.10's module graph has no edges to external units.
levelledExternalUnitEdges :: Imports.ImportLevel -> UnitId -> [NodeKey]
levelledExternalUnitEdges _ _ = []

-- | GHC 9.10 has no import levels: one edge to each target, whatever its levels.
levelledEdges :: Set (Imports.ImportLevel, NodeKey) -> [NodeKey]
levelledEdges = Set.toList . Set.map snd

textualImports :: (PkgQual, Located ModuleName) -> (PkgQual, Located ModuleName)
textualImports = id

mgMapM :: (ModuleNodeInfo -> IO ModuleNodeInfo) -> ModuleGraph -> IO ModuleGraph
mgMapM f mg = do
  mgns <- forM (mg_mss mg) $ \mgn -> case mgn of
      ModuleNode deps mni  -> ModuleNode deps <$> f mni
      _ -> pure mgn
  pure mg { mg_mss = mgns }

-- | Like 'mapMG', but monadic.
mapMGM :: (ModSummary -> IO ModSummary) -> ModuleGraph -> IO ModuleGraph
mapMGM f = mgMapM $ \mni -> case mni of
  ModuleNodeCompile ms -> ModuleNodeCompile <$> f ms
  _ -> pure mni

-- | Like @mkIfaceImports@ in 'GHC.Iface.Make', but forcing the environment of explicit import lists.
mkIfaceImports :: [ImportUserSpec] -> [IfaceImport]
mkIfaceImports = map \case
  ImpUserSpec decl ImpUserAll -> IfaceImport decl ImpIfaceAll
  ImpUserSpec decl (ImpUserExplicit env) -> IfaceImport decl (ImpIfaceExplicit (forceGlobalRdrEnv env))
  ImpUserSpec decl (ImpUserEverythingBut ns) -> IfaceImport decl (ImpIfaceEverythingBut ns)

ifaceTopEnv :: GlobalRdrEnv -> [IfaceImport] -> Maybe IfaceTopEnv
ifaceTopEnv rdrEnv imports = Just (IfaceTopEnv (forceGlobalRdrEnv (globalRdrEnvLocal rdrEnv)) imports) 

impliedXFlags :: [(Extension, Bool, Extension)]
impliedXFlags = GHC.impliedXFlags

-- | GHC 9.10's module graph has no nodes for external units.
externalUnitNodes :: HscEnv -> [ModuleGraphNode]
externalUnitNodes _ = []

moduleImport :: Module -> InteractiveImport
moduleImport = IIModule . moduleName

-- | A static plugin that needs no initialisation by the plugin loader.
mkStaticPlugin :: PluginWithArgs -> StaticPlugin
mkStaticPlugin = StaticPlugin

initEvalOptsNoStep :: DynFlags -> EvalOpts
initEvalOptsNoStep dflags = initEvalOpts dflags False

#endif
