-- | Events logged during the build pipeline for observability and test assertions.
--
-- Each constructor represents an action that depends on build state, like cache presence.
module GhcServer.Data.BuildEvent where

import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import qualified Data.Text as Text
import GHC (ModuleName, moduleNameString)
import Types.Api (UnitName (..))

-- | A build event representing a conditional action in the pipeline.
data BuildEvent =
  -- | Metadata was skipped because the unit's sources are unchanged since the last build.
  MetadataSkipped UnitName
  |
  -- | Metadata was run (fresh downsweep).
  MetadataRan UnitName
  |
  -- | A module was compiled.
  ModuleCompiled UnitName ModuleName
  |
  -- | Resolution was computed from cache data after metadata.
  ResolutionComputed UnitName
  deriving stock (Eq)

instance Show BuildEvent where
  show = \case
    MetadataSkipped name -> "MetadataSkipped " ++ Text.unpack name.text
    MetadataRan name -> "MetadataRan " ++ Text.unpack name.text
    ModuleCompiled name modName -> "ModuleCompiled " ++ Text.unpack name.text ++ ":" ++ moduleNameString modName
    ResolutionComputed name -> "ResolutionComputed " ++ Text.unpack name.text

-- | Mutable event log for recording build events.
newtype BuildEvents =
  BuildEvents { ref :: IORef [BuildEvent] }

-- | Create a new empty event log.
newBuildEvents :: IO BuildEvents
newBuildEvents =
  BuildEvents <$> newIORef []

-- | Record a build event.
logEvent :: BuildEvents -> BuildEvent -> IO ()
logEvent events event =
  atomicModifyIORef' events.ref \ es -> (event : es, ())

-- | Read all recorded events in chronological order.
readEvents :: BuildEvents -> IO [BuildEvent]
readEvents events =
  reverse <$> readIORef events.ref
