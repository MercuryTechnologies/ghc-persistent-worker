-- | State for tracking and evicting bytecode.
module Types.State.BcoCache where

import Data.Map (Map)
import Data.Set (Set)
import GHC.Generics (Generic)
import GHC.Unit.Types (Module)

-- | Loader state tracking metadata for a single 'Linkable'.
data BcoCacheEntry =
  BcoCacheEntry {
    -- | A measure for the age of this entry, representing the value of 'generation' at the time it
    -- was last used.
    lastAccess :: Int,
    -- | The number of BCOs contained in the linkable, used as a proxy for size.
    size :: Int,
    -- | Whether the module's bytecode is currently loaded, i.e. it hasn't been evicted since it was
    -- last used.
    resident :: Bool
  }
  deriving stock (Generic)

data BcoCacheState =
  BcoCacheState {
    -- | Track loader state entries for unloading.
    entries :: Map Module BcoCacheEntry,

    -- | Monotonic counter bumped every time bytecode dependencies are loaded, used as the age of
    -- loader state entries.
    generation :: Int,

    -- | Modules scheduled for eviction asynchronously, like by an API request.
    pendingEvictions :: Set Module
  }
  deriving stock (Generic)

emptyBcoCacheState :: BcoCacheState
emptyBcoCacheState =
  BcoCacheState {
    entries = [],
    generation = 0,
    pendingEvictions = []
  }
