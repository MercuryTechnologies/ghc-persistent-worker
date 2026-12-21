{-# LANGUAGE CPP, PatternSynonyms #-}

-- | Compatibility with GHCs that have bytecode artifact support.
module Internal.Compat.Gbc where

import Control.Monad.IO.Class (MonadIO)
import Data.Time (UTCTime, getCurrentTime)
import GHC (ModLocation (..))
import GHC.Driver.DynFlags (DynFlags (..))
import GHC.Driver.Env (HscEnv (..))
import GHC.Driver.Errors.Types (GhcMessage)
import GHC.Fingerprint (Fingerprint)
import GHC.Linker.Types (LoaderState (..))
import GHC.Runtime.Interpreter (Interp)
import GHC.Types.Error (Messages)
import GHC.Types.Name (Name)
import GHC.Types.SourceError (throwErrors)
import GHC.Unit.Module.Deps (Usage (..))
import GHC.Unit.Module.Env (moduleEnvToList)
import GHC.Unit.Module.Location (pattern ModLocation)
import GHC.Unit.Module.ModDetails (ModDetails (..))
import GHC.Unit.Module.ModIface (ModIface, mi_module)
import GHC.Unit.Module.WholeCoreBindings (WholeCoreBindings)
import GHC.Unit.Types (Module, UnitId)
import GHC.Utils.Misc (modificationTimeIfExists)
import Language.Haskell.Syntax.Module.Name (ModuleName)
import Types.Compat.Gbc (HomeByteCode)

#if defined(GBC)

import Data.Functor ((<&>))
import Data.List (isSuffixOf)
import GHC.ByteCode.Serialize (readBinByteCode)
import GHC.Driver.Main (initWholeCoreBindings)
import GHC.Linker.Types (
  BytecodeLoaderState (..),
  BytecodeState (..),
  LinkableWith (..),
  LinkerEnv (..),
  )
import GHC.Runtime.Interpreter (loadDLLs)
import GHC.Types.Name (nameModule_maybe)
import GHC.Types.Name.Env (nonDetNameEnvElts)
import GHC.Types.SourceError (initSourceErrorContext)
import GHC.Unit.Home.ModInfo (HomeModLinkable (..))
import GHC.Unit.Module.Status (RecompBytecodeLinkable (..), RecompLinkables (..))
import GHC.Unit.Types (GenModule (..), interactiveUnit)
import Language.Haskell.Syntax.Module.Name (moduleNameSlashes)
import System.FilePath ((<.>), (</>))

#else

import GHC.ByteCode.Types (CompiledByteCode (..), unlinkedBCOName)
import GHC.Data.FlatBag (elemsFlatBag)
import GHC.Linker.Types (Linkable (..), LinkablePart (..), linkableBCOs)
import GHC.Runtime.Interpreter (loadDLL)

#if defined(MWB)

import GHC.Driver.Main (compileWholeCoreBindings)

#else

import GHC.Driver.Main (initWholeCoreBindings)

#endif

#endif

support_Gbc :: Bool

-- | Throw a 'GHC.Types.SourceError.SourceError', using the error context derived from 'DynFlags' when the GHC API
-- requires it.
throwErrorsFor :: MonadIO m => DynFlags -> Messages GhcMessage -> m a

-- | Setters for the bytecode file suffix and directory options, @-gbcsuf@ and @-gbcdir@, if GHC supports them.
setBytecodeSuf, setBytecodeDir :: Maybe (String -> DynFlags -> DynFlags)

-- | The path of a home module's bytecode file (@.gbc@) below the unit's @-gbcdir@, as GHC's
-- finder derives it.
--
-- 'Nothing' for a unit without @-gbcdir@, for a boot module, which has no code, and for a GHC
-- without bytecode artifacts.
canonicalBytecodePath :: DynFlags -> ModuleName -> Maybe FilePath

-- | 'Usage's store hashes for transitive dependencies on modules from which the dependent actually uses names.
-- With GBC, those hash the bytecode instead of interfaces.
pattern UsageHomeModuleCode :: ModuleName -> UnitId -> Fingerprint -> Usage

{-# COMPLETE UsagePackageModule, UsageHomeModule, UsageFile, UsageHomeModuleCode, UsageMergedRequirement #-}

-- | A location for a module of which only the interface file is known.
--
-- The other fields aren't vital for loading bytecode from the interface, but it wouldn't hurt to add them eventually.
-- For example, the source file is used to add debug info and find foreign export stubs.
interfaceLocation :: FilePath -> ModLocation
interfaceLocation ifaceFile =
  ModLocation {
    ml_hs_file = Nothing,
    ml_hi_file = ifaceFile,
    ml_dyn_hi_file = ifaceFile,
    ml_obj_file = missing,
    ml_dyn_obj_file = missing,
    ml_hie_file = missing
#if defined(GBC)
    , ml_bytecode_file = missing
#endif
  }
  where
    missing = error "interfaceLocation: only the interface file is known"

-- | The modification time of a module's interface file, if it exists.
interfaceTime :: ModLocation -> IO (Maybe UTCTime)

-- | The bytecode file (@.gbc@) of a module's location, if GHC has bytecode artifacts.
bytecodeFile :: ModLocation -> Maybe FilePath

-- | Load a home module's bytecode from its bytecode file (@.gbc@), which GHCs with bytecode objects write instead of
-- Core bindings in the interface when @-fbyte-code-and-object-code@ is enabled.
-- Older GHCs don't support this, so the result is always 'Nothing'.
loadByteCodeFile :: HscEnv -> ModLocation -> Module -> IO (Maybe HomeByteCode)

-- | Compile a home module's bytecode from the Core bindings of its interface.
-- The linkable is timestamped with the interface's modification time, or the current time if the interface file
-- doesn't exist.
coreByteCode :: HscEnv -> ModLocation -> ModIface -> ModDetails -> WholeCoreBindings -> IO (Maybe HomeByteCode)

-- | The time stamp for a linkable compiled from an interface.
interfaceLinkableTime :: ModLocation -> IO UTCTime
interfaceLinkableTime location =
  maybe getCurrentTime pure =<< interfaceTime location

-- | The names of the top-level BCOs of the modules whose bytecode the loader has linked.
loadedModuleBcoNames :: LoaderState -> [(Module, [Name])]

-- | Load a shared library into the interpreter.
loadSharedLibrary :: Interp -> FilePath -> IO (Either String ())

#if defined(GBC)

support_Gbc = True

throwErrorsFor dflags = throwErrors (initSourceErrorContext dflags)

setBytecodeSuf = Just \ bytecodeSuf d -> d {bytecodeSuf}

setBytecodeDir = Just \ v d -> d {bytecodeDir = Just v}

canonicalBytecodePath dflags name
  | "-boot" `isSuffixOf` slashes = Nothing
  | otherwise = bytecodeDir dflags <&> \ dir -> dir </> slashes <.> bytecodeSuf dflags
  where
    slashes = moduleNameSlashes name

pattern UsageHomeModuleCode name uid hash <-
  UsageHomeModuleBytecode {usg_mod_name = name, usg_unit_id = uid, usg_bytecode_hash = hash}
  where
    UsageHomeModuleCode name uid hash =
      UsageHomeModuleBytecode {usg_mod_name = name, usg_unit_id = uid, usg_bytecode_hash = hash}

interfaceTime location = modificationTimeIfExists (ml_hi_file_ospath location)

bytecodeFile location = Just (ml_bytecode_file location)

loadByteCodeFile hsc_env location module_ =
  modificationTimeIfExists (ml_bytecode_file_ospath location) >>= traverse \ time ->
    Linkable time module_ <$> readBinByteCode hsc_env (ml_bytecode_file location)

coreByteCode hsc_env location iface details wcb = do
  time <- interfaceLinkableTime location
  (.homeMod_bytecode) <$> initWholeCoreBindings hsc_env iface details RecompLinkables {
    recompLinkables_bytecode = WholeCoreBindingsLinkable (Linkable time (mi_module iface) wcb),
    recompLinkables_object = Nothing
  }

-- The loader state only retains usage info for loaded linkables, so the names of the top-level BCOs are recovered
-- from the closures the linker registered for the module.
-- Splice expressions are loaded as modules in the interactive unit, which are omitted.
loadedModuleBcoNames LoaderState {bcos_loaded, bco_loader_state} =
  [(m, [n | n <- closures, nameModule_maybe n == Just m]) | (m, _) <- moduleEnvToList bcos_loaded, m.moduleUnit /= interactiveUnit]
  where
    closures = fst <$> nonDetNameEnvElts bco_loader_state.homePackage_loaded.bco_linker_env.closure_env

loadSharedLibrary interp so_file = fmap (const ()) <$> loadDLLs interp [so_file]

#else

support_Gbc = False

throwErrorsFor _ = throwErrors

setBytecodeSuf = Nothing

setBytecodeDir = Nothing

canonicalBytecodePath _ _ = Nothing

pattern UsageHomeModuleCode name uid hash <-
  UsageHomeModuleInterface {usg_mod_name = name, usg_unit_id = uid, usg_iface_hash = hash}
  where
    UsageHomeModuleCode name uid hash =
      UsageHomeModuleInterface {usg_mod_name = name, usg_unit_id = uid, usg_iface_hash = hash}

interfaceTime location = modificationTimeIfExists (ml_hi_file location)

bytecodeFile _ = Nothing

loadByteCodeFile _ _ _ = pure Nothing

coreByteCode hsc_env location iface details wcb = do
  time <- interfaceLinkableTime location
  Just <$> loadWholeCoreBindings hsc_env iface details (Linkable time (mi_module iface) [CoreBindings wcb])

loadedModuleBcoNames LoaderState {bcos_loaded} =
  [(m, bcoNames linkable) | (m, linkable) <- moduleEnvToList bcos_loaded]
  where
    bcoNames lnk =
      [unlinkedBCOName bco | cbc <- linkableBCOs lnk, bco <- elemsFlatBag (bc_bcos cbc)]

loadSharedLibrary interp so_file = fmap (const ()) <$> loadDLL interp so_file

#if defined(MWB)

-- | This is basically 'GHC.Driver.Main.initWholeCoreBindings', but strict and without adding an empty HMI to the HPT.
loadWholeCoreBindings :: HscEnv -> ModIface -> ModDetails -> Linkable -> IO Linkable
loadWholeCoreBindings hsc_env _iface details (Linkable utc_time this_mod uls) =
  Linkable utc_time this_mod <$> mapM go uls
  where
    go = \case
      CoreBindings wcb -> do
        -- we only add byte code objects.
        (bco, _fos) <- compileWholeCoreBindings hsc_env type_env wcb
        pure (BCOs bco)
      l -> pure l
    type_env = md_types details

#else

loadWholeCoreBindings :: HscEnv -> ModIface -> ModDetails -> Linkable -> IO Linkable
loadWholeCoreBindings = initWholeCoreBindings

#endif

#endif
