{-# LANGUAGE CPP #-}

-- | Compatibility with GHCs that have bytecode artifact support.
module Internal.Compat.Gbc where

import Control.Monad.IO.Class (MonadIO)
import GHC.Driver.DynFlags (DynFlags (..))
import GHC.Driver.Errors.Types (GhcMessage)
import GHC.Types.Error (Messages)
import GHC.Types.SourceError (throwErrors)

#if defined(GBC)

import GHC.Types.SourceError (initSourceErrorContext)

#endif

-- | Throw a 'GHC.Types.SourceError.SourceError', using the error context derived from 'DynFlags' when the GHC API
-- requires it.
throwErrorsFor :: MonadIO m => DynFlags -> Messages GhcMessage -> m a

-- | Setters for the bytecode file suffix and directory options, @-gbcsuf@ and @-gbcdir@, if GHC supports them.
setBytecodeSuf, setBytecodeDir :: Maybe (String -> DynFlags -> DynFlags)

#if defined(GBC)

throwErrorsFor = undefined

setBytecodeSuf = undefined

setBytecodeDir = undefined

#else

throwErrorsFor _ = throwErrors

setBytecodeSuf = Nothing

setBytecodeDir = Nothing

#endif
