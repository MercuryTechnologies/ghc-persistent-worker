{-# LANGUAGE CPP #-}

-- | Take the package database flags out of a unit's arguments before GHC's
-- parser sees them.
--
-- A unit can pass hundreds of @-package-db PATH@ flags, often most of its
-- arguments. GHC's parser turns each into a 'String', and with 'OsPath'
-- package database references each path is then encoded back to UTF-8.
-- Splitting these flags off the raw lines of the args file, and building the
-- paths from their bytes, avoids both, and leaves far fewer flags for GHC's
-- parser.
--
-- If a line looks like a package database flag but isn't an exact known
-- spelling (an argument glued on or after @=@, the deprecated @-package-conf@
-- forms, a missing path), 'splitPackageDbFlags' returns 'Nothing', and the
-- caller should parse all lines with GHC's parser as before.
module Internal.DynFlags.PkgDbPrepass (
  splitPackageDbFlags,
  applyPackageDbFlags,
) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as Char8
import GHC.Driver.DynFlags (DynFlags (..), PackageDBFlag (..), PkgDbRef (..))

#if defined(MWB) || defined(OSPATH_PKGDB)
import System.OsPath.Extra (fromUtf8Bytes)
#else
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
#endif

-- | Split the lines of an args file into the package database flags, in the
-- order given, and the remaining lines.
-- 'Nothing' if any line may be a package database flag that this doesn't know.
splitPackageDbFlags :: [ByteString] -> Maybe ([PackageDBFlag], [ByteString])
splitPackageDbFlags =
  go [] []
  where
    go dbs rest = \case
      [] -> Just (reverse dbs, reverse rest)
      "-package-db" : path : more
        | ByteString.null path -> Nothing
        | otherwise -> go (PackageDB (pathRef path) : dbs) rest more
      ["-package-db"] -> Nothing
      "-clear-package-db" : more -> go (ClearPackageDBs : dbs) rest more
      "-no-global-package-db" : more -> go (NoGlobalPackageDB : dbs) rest more
      "-no-user-package-db" : more -> go (NoUserPackageDB : dbs) rest more
      "-global-package-db" : more -> go (PackageDB GlobalPkgDb : dbs) rest more
      "-user-package-db" : more -> go (PackageDB UserPkgDb : dbs) rest more
      line : more
        | mentionsPackageDb line -> Nothing
        | otherwise -> go dbs (line : rest) more

    mentionsPackageDb line =
      Char8.isPrefixOf "-" line
      && (ByteString.isInfixOf "package-db" line || ByteString.isInfixOf "package-conf" line)

-- | Add the flags from 'splitPackageDbFlags' to the 'DynFlags' that GHC's
-- parser made from the remaining lines.
-- GHC conses each package database flag onto 'packageDBFlags' as it parses,
-- so the list is newest first.
applyPackageDbFlags :: [PackageDBFlag] -> DynFlags -> DynFlags
applyPackageDbFlags dbs dflags =
  dflags {packageDBFlags = reverse dbs ++ packageDBFlags dflags}

-- | The path's reference, already evaluated, so that nothing converts it later.
pathRef :: ByteString -> PkgDbRef
#if defined(MWB) || defined(OSPATH_PKGDB)
pathRef path = PkgDbPath $! fromUtf8Bytes path
#else
pathRef path = PkgDbPath $! Text.unpack (Text.decodeUtf8 path)
#endif
