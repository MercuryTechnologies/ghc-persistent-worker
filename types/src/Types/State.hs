module Types.State where

import Data.Set (Set)
import GHC (HscEnv)
import System.OsPath (OsPath)
import Types.Settings (Settings)
import Types.State.Make (MakeState (..))

data BinPath =
  BinPath {
    initial :: Maybe OsPath,
    extra :: Set OsPath
  }
  deriving stock (Eq, Show)

data WorkerState =
  WorkerState {
    path :: BinPath,
    baseSession :: Maybe HscEnv,
    make :: MakeState,

    -- | Settings, allowed to be changed at runtime through API requests.
    settings :: Settings
  }
