module Internal.Executor.Session where

import Control.Concurrent.MVar (MVar, newMVar)
import Control.Exception (SomeException, displayException, try)
import Data.Bifunctor (first)
import Data.Set (Set)
import Data.Text (Text, pack)
import GHC (getSession)
import GHC.Driver.Env (HscEnv (..), hscSetActiveUnitId)
import GHC.Fingerprint (fingerprintString)
import Internal.Cache.Metadata (addHomeUnitTo)
import Internal.DynFlags (buckLocation, parseFlags)
import Internal.Env (withDebugLog)
import Internal.Executor.LoaderUpdate (Loaded)
import Internal.Session (initSession, runGhc, withGhcInSession)
import Internal.State (newState)
import System.OsPath.Extra (OsPath, fromOsPath)
import Types.Args (emptyArgs)
import Types.Evaluation.Deps (ExtraLib (..))
import Types.Settings (defaultSettings)

-- | All mutable state of the executor.
--
-- Entry points may run concurrently, but linking is exclusive, so the state lives in an 'MVar' that is held while
-- linking.
data ExecutorState =
  ExecutorState {
    -- | The session environment, created at startup and shared by all evaluations.
    -- It has no package databases, since evaluations bring their own with a temporary home unit.
    -- Its name cache, external package state and interpreter are shared mutable state.
    env :: HscEnv,
    -- | The currently loaded modules.
    loaded :: Loaded,
    -- | Native libraries loaded so far.
    libs :: Set ExtraLib,
    -- | A counter increased for every link, used as the timestamp of linked bytecode, since GHC only replaces a loaded
    -- module if its timestamp differs.
    generation :: Int
  }

type Executor = MVar ExecutorState

-- | Run an action and convert any exception to an error message, since all failures must be reported to the worker.
--
-- TODO SomeException
attempt :: IO a -> IO (Either Text a)
attempt ma =
  first (pack . displayException) <$> try @SomeException ma

-- | Create the executor's empty session.
-- The session is meant to live until the executor exits, so its temporary files are never cleaned up.
newExecutor :: IO Executor
newExecutor = do
  state <- newState defaultSettings
  env <- withDebugLog state (emptyArgs []) \ logEnv -> do
    session <- initSession logEnv
    runGhc session (withGhcInSession (const getSession) [])
  newMVar ExecutorState {env, loaded = [], libs = [], generation = 0}

-- | A name for the home unit of an evaluation that is determined by its package databases, since the unit index caches
-- by unit.
temporaryUnitName :: [OsPath] -> String
temporaryUnitName dbs =
  "executor-" ++ show (fingerprintString (unwords (fromOsPath <$> dbs)))

-- | Create a home unit that has the given package databases and make it the active unit of a copy of the environment.
-- The environment is a plain value, so evaluations with different databases don't interfere, and nothing has to be
-- written back to the executor's state.
withTemporaryHomeUnit :: HscEnv -> [OsPath] -> IO HscEnv
withTemporaryHomeUnit env dbs = do
  (dflags, _, _, _) <- parseFlags env.hsc_dflags env.hsc_logger (buckLocation <$> flags)
  (env1, unit) <- addHomeUnitTo env dflags
  pure (hscSetActiveUnitId unit env1)
  where
    flags = "-this-unit-id" : temporaryUnitName dbs : concat [["-package-db", fromOsPath db] | db <- dbs]
