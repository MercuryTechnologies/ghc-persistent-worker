{-# LANGUAGE CPP #-}

-- | Compatibility with GHCs that represent the paths in package database references as 'OsPath'.
module Internal.Compat.PkgDb where

import GHC.Driver.DynFlags (PkgDbRef (..))

#if defined(OSPATH_PKGDB)

import System.OsPath.Extra (fromOsPath, toOsPath)

#endif

-- | Construct a package database reference from a path.
toPkgDbPath :: FilePath -> PkgDbRef

-- | The path of a package database reference, if it has one.
pkgDbFilePath :: PkgDbRef -> Maybe FilePath

#if defined(OSPATH_PKGDB)

toPkgDbPath = PkgDbPath . toOsPath

pkgDbFilePath = \case
  PkgDbPath path -> Just (fromOsPath path)
  _ -> Nothing

#else

toPkgDbPath = PkgDbPath

pkgDbFilePath = \case
  PkgDbPath path -> Just path
  _ -> Nothing

#endif
