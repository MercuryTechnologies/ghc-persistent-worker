{-# LANGUAGE CPP #-}

module Internal.Compat.Unload where

import GHC.Driver.Env (HscEnv)
import GHC.Linker.Types (Linkable)
import GHC.Runtime.Interpreter (Interp)
import GHC.Unit.Types (Module)

#if !defined(GBC)

import GHC.Linker.Loader (unload)

#endif

-- | Unload the given evicted modules from the interpreter.
--
-- Native 'GHC.Linker.Loader.unload' expects the linkables that should be kept rather than the evicted modules, so
-- both are passed.
unloadModules :: Interp -> HscEnv -> [Module] -> [Linkable] -> IO ()

#if defined(GBC)

-- TODO: Placeholder for the GBC build until CL 3609 implements it.
unloadModules = undefined

#else

unloadModules interp hsc_env _ kept =
  unload interp hsc_env kept

#endif
