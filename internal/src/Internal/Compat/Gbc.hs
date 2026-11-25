{-# LANGUAGE CPP, PatternSynonyms #-}

-- | Compatibility with GHCs that have bytecode artifact support.
module Internal.Compat.Gbc where

import Control.Monad.IO.Class (MonadIO)
import GHC.Driver.DynFlags (DynFlags (..))
import GHC.Driver.Errors.Types (GhcMessage)
import GHC.Fingerprint (Fingerprint)
import GHC.Runtime.Interpreter (Interp)
import GHC.Types.Error (Messages)
import GHC.Types.SourceError (throwErrors)
import GHC.Unit.Module.Deps (Usage (..))
import GHC.Unit.Types (UnitId)
import Language.Haskell.Syntax.Module.Name (ModuleName)

#if defined(GBC)

import GHC.Runtime.Interpreter (loadDLLs)
import GHC.Types.SourceError (initSourceErrorContext)

#else

import GHC.Runtime.Interpreter (loadDLL)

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

loadSharedLibrary interp so_file = fmap (const ()) <$> loadDLL interp so_file

#endif
