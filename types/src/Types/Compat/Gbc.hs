{-# LANGUAGE CPP #-}

-- | Compatibility with GHCs that have bytecode artifact support.
module Types.Compat.Gbc where

#if defined(GBC)

import GHC.Linker.Types (LinkableWith, ModuleByteCode)

-- | The type of 'GHC.Unit.Home.ModInfo.homeMod_bytecode'.
type HomeByteCode = LinkableWith ModuleByteCode

#else

import GHC.Linker.Types (Linkable)

-- | The type of 'GHC.Unit.Home.ModInfo.homeMod_bytecode'.
type HomeByteCode = Linkable

#endif
