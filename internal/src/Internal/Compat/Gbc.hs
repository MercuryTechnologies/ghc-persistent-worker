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
import GHC.Runtime.Interpreter (Interp)
import GHC.Types.Error (Messages)
import GHC.Types.SourceError (throwErrors)
import GHC.Unit.Module.Deps (Usage (..))
import GHC.Unit.Module.Location (pattern ModLocation)
import GHC.Unit.Module.ModDetails (ModDetails (..))
import GHC.Unit.Module.ModIface (ModIface, mi_module)
import GHC.Unit.Module.WholeCoreBindings (WholeCoreBindings)
import GHC.Unit.Types (Module, UnitId)
import GHC.Utils.Misc (modificationTimeIfExists)
import Language.Haskell.Syntax.Module.Name (ModuleName)
import Types.Compat.Gbc (HomeByteCode)

#if defined(GBC)

import GHC.ByteCode.Serialize (readBinByteCode)
import GHC.Driver.Main (initWholeCoreBindings)
import GHC.Linker.Types (LinkableWith (..))
import GHC.Runtime.Interpreter (loadDLLs)
import GHC.Types.SourceError (initSourceErrorContext)
import GHC.Unit.Home.ModInfo (HomeModLinkable (..))
import GHC.Unit.Module.Status (RecompBytecodeLinkable (..), RecompLinkables (..))

#else

import GHC.Linker.Types (Linkable (..), LinkablePart (..))
import GHC.Runtime.Interpreter (loadDLL)

#if defined(MWB)

import GHC.Driver.Main (compileWholeCoreBindings)

#else

import GHC.Driver.Main (initWholeCoreBindings)

#endif

#endif

-- | Throw a 'GHC.Types.SourceError.SourceError', using the error context derived from 'DynFlags' when the GHC API
-- requires it.
throwErrorsFor :: MonadIO m => DynFlags -> Messages GhcMessage -> m a

-- | Setters for the bytecode file suffix and directory options, @-gbcsuf@ and @-gbcdir@, if GHC supports them.
setBytecodeSuf, setBytecodeDir :: Maybe (String -> DynFlags -> DynFlags)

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

-- | Load a shared library into the interpreter.
loadSharedLibrary :: Interp -> FilePath -> IO (Either String ())

#if defined(GBC)

-- TODO: Placeholder for the GBC build until CL 3603 implements it.
throwErrorsFor = undefined

-- TODO: Placeholder for the GBC build until CL 3603 implements it.
setBytecodeSuf = undefined

-- TODO: Placeholder for the GBC build until CL 3603 implements it.
setBytecodeDir = undefined

pattern UsageHomeModuleCode name uid hash <-
  UsageHomeModuleBytecode {usg_mod_name = name, usg_unit_id = uid, usg_bytecode_hash = hash}
  where
    UsageHomeModuleCode name uid hash =
      UsageHomeModuleBytecode {usg_mod_name = name, usg_unit_id = uid, usg_bytecode_hash = hash}

-- TODO: Placeholder for the GBC build until CL 3603 implements it.
interfaceTime = undefined

-- TODO: Placeholder for the GBC build until CL 3605 implements it.
loadByteCodeFile = undefined

-- TODO: Placeholder for the GBC build until CL 3606 implements it.
coreByteCode = undefined

-- TODO: Placeholder for the GBC build until CL 3603 implements it.
loadSharedLibrary = undefined

#else

throwErrorsFor _ = throwErrors

setBytecodeSuf = Nothing

setBytecodeDir = Nothing

pattern UsageHomeModuleCode name uid hash <-
  UsageHomeModuleInterface {usg_mod_name = name, usg_unit_id = uid, usg_iface_hash = hash}
  where
    UsageHomeModuleCode name uid hash =
      UsageHomeModuleInterface {usg_mod_name = name, usg_unit_id = uid, usg_iface_hash = hash}

interfaceTime location = modificationTimeIfExists (ml_hi_file location)

loadByteCodeFile _ _ _ = pure Nothing

coreByteCode hsc_env location iface details wcb = do
  time <- interfaceLinkableTime location
  Just <$> loadWholeCoreBindings hsc_env iface details (Linkable time (mi_module iface) [CoreBindings wcb])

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
