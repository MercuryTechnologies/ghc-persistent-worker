-- | Abstraction over the cache read operations used by the build pipeline.
module GhcServer.Data.BuildCache where

import Control.Monad.Trans.Except (ExceptT)
import Data.Text (Text)
import Types.Api (UnitName)
import Types.CachedDeps (CachedUnit)

-- | Cache query interface.
--
-- All operations are read-only.
data BuildCache =
  BuildCache {
    -- | Check whether a unit has cached artifacts from a prior build.
    unitCached :: UnitName -> IO Bool,
    -- | Load a unit's 'CachedUnit' from @cached_unit.json@, if it exists.
    loadUnit :: UnitName -> ExceptT Text IO (Maybe CachedUnit)
  }
