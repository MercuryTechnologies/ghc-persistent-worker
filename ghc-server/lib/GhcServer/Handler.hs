-- | gRPC request handler for the GHC server.
module GhcServer.Handler where

import Common.Grpc (GrpcHandler (..))
import Control.Concurrent.MVar (modifyMVar_, newMVar, readMVar)
import Control.Concurrent.STM (atomically, modifyTVar')
import GhcWorker.EventClients (defaultEventQueueCapacity, newEventClients)
import Control.Monad (filterM, join, when)
import Control.Monad.Extra (whenMaybe)
import Data.Functor ((<&>))
import Data.IORef (newIORef)
import Data.Int (Int32)
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map, (!?))
import qualified Data.Set as Set
import qualified Data.Text as Text
import Data.Text (Text)
import GHC (ModuleName, mkModuleName, moduleNameString)
import GhcServer.Build (Build (..), BuildResult (..), awaitBuild, newBuild, newBuildState, scheduleBatch)
import GhcServer.Build.Schedule (BuildExt (..), BuildStatus, ModuleKey (..), TaskKey (..), emptyBuildExt, taskUnit)
import GhcServer.Cabal (discoverCabalProject, findCabalFile)
import GhcServer.Data.BuildEnv (BuildEnv (..))
import GhcServer.Data.BuildEvent (newBuildEvents)
import GhcServer.Data.Config (ServerConfig (..))
import qualified GhcServer.Data.Request as Request
import GhcServer.Data.Request (ScheduleRequest (ScheduleRequest), UnitRequest (..))
import GhcServer.Data.Unit (ClientModule (..), Project (..), Unit (..), UnitCache (..))
import GhcServer.Log (emitLog, newLogger)
import GhcServer.Path (cacheDirName, outputDirName, tmpDirName)
import GhcServer.Project (discoverProject)
import Internal.State (newState)
import Prelude hiding (log)
import System.Directory.OsPath (doesDirectoryExist, removeDirectoryRecursive)
import System.OsPath (OsPath, (</>))
import System.OsPath.Extra (toOsPath)
import Test.Data.Scheduler (SchedulerResources (..), SchedulerState (..))
import qualified Text.Parsec as Parsec
import Types.Api (ApiResponse (..), HomeModule (..), Target (..), UnitName (..), toGhcModuleName)
import qualified Types.Args as Args
import Types.Args (emptyArgs)
import Types.FeatureFlags (Feature (..))
import Types.Grpc (RequestArgs (..))
import Types.Log (Logger (..))
import Types.Settings (featureOn)
import Types.State (WorkerState (settings))

-- | Parsed schedule command with optional flags.
data ScheduleCommand =
  ScheduleCommand {
    request :: ScheduleRequest,
    -- | Whether the server should wait for completion before responding.
    scheduleWait :: Bool
  }

validateUnit :: Project -> UnitName -> UnitRequest -> Either String (UnitName, UnitRequest)
validateUnit project name req =
  case project.units !? name of
    Just _ -> Right (name, req)
    Nothing -> Left ("Unknown unit: " ++ Text.unpack name.text)

-- | Which unit(s) a target spec refers to.
data UnitSelector =
  AllUnits
  |
  NamedUnit String

-- | Which 'UnitRequest' variant a target spec's selector suffix denotes, prior to unit validation.
data Selector =
  SelAll
  |
  SelMetadata
  |
  SelModulesOnly
  |
  SelModule String
  |
  SelExecute
  |
  SelExecuteModule String

-- | Parses the @unitName@\/@*@ prefix of a target spec.
unitSelectorP :: Parsec.Parsec String () UnitSelector
unitSelectorP =
  (AllUnits <$ Parsec.char '*')
  Parsec.<|>
  (NamedUnit <$> Parsec.many1 (Parsec.satisfy (/= ':')))

-- | Parses the optional @:selector@ suffix of a target spec.
selectorP :: Parsec.Parsec String () Selector
selectorP =
  (SelAll <$ Parsec.eof)
  Parsec.<|>
    parseSuffix
  where
    parseSuffix = do
      _ <- Parsec.char ':'
      token <- Parsec.many1 (Parsec.satisfy (/= ':'))
      case token of
        "metadata" -> pure SelMetadata
        "modules" -> pure SelModulesOnly
        "execute" -> pure SelExecute
        moduleName ->
          (SelExecuteModule moduleName <$ (Parsec.char ':' *> Parsec.string "execute"))
          Parsec.<|>
          pure (SelModule moduleName)

-- | Parses a full target spec (@unitSelector@ followed by @selector@).
targetSpecP :: Parsec.Parsec String () (UnitSelector, Selector)
targetSpecP = do
  unit <- unitSelectorP
  sel <- selectorP
  Parsec.eof
  pure (unit, sel)

-- | Resolves a parsed selector suffix into a 'UnitRequest' (independent of which unit(s) it applies to).
selectorRequest :: Selector -> UnitRequest
selectorRequest = \case
  SelAll -> UnitAll
  SelMetadata -> UnitMetadata
  SelModulesOnly -> UnitModulesOnly
  SelExecute -> UnitExecute
  SelModule moduleName -> UnitModules [ClientModule (Text.pack moduleName)]
  SelExecuteModule moduleName -> UnitExecuteModules [ClientModule (Text.pack moduleName)]

-- | Resolves a parsed target spec against the project, expanding the @"*"@ wildcard to every known unit.
resolveTarget :: Project -> (UnitSelector, Selector) -> Either String [(UnitName, UnitRequest)]
resolveTarget project (unitSel, sel) =
  let req = selectorRequest sel
  in
    case unitSel of
      AllUnits -> Right [(name, req) | name <- Map.keys project.units]
      NamedUnit unit -> (: []) <$> validateUnit project (UnitName (Text.pack unit)) req

-- | Parse a single target specification.
--
-- Grammar:
--   - @unitName@ or @*@ - 'UnitAll' (@*@ expands to every unit in the project)
--   - @unitName:metadata@ or @*:metadata@ - 'UnitMetadata'
--   - @unitName:modules@ - 'UnitModulesOnly'
--   - @unitName:ModuleName@ - 'UnitModules' (single module)
--   - @unitName:execute@ or @*:execute@ - 'UnitExecute' (compile + execute every module)
--   - @unitName:ModuleName:execute@ - 'UnitExecuteModules' (compile + execute a single module)
--
-- Returns one entry per matched unit, so the @"*"@ wildcard shares the same code path (and the same grammar) as
-- single-unit targets instead of being handled ad hoc by callers.
parseTarget :: Project -> String -> Either String [(UnitName, UnitRequest)]
parseTarget project spec =
  case Parsec.parse targetSpecP "" spec of
    Left _ -> Left ("Invalid target: " ++ spec)
    Right parsed -> resolveTarget project parsed

-- | Intermediate type for extracting flags from schedule args.
data Flags =
  Flags {
    wait :: Bool,
    recompile :: Bool,
    rebuild :: Bool
  }

-- | Parse schedule arguments from the client's command line.
--
-- Format:
--   @schedule [targets...]@
--
-- Where each target is one of:
--
-- - @unitName@ build the entire unit (metadata + all modules)
-- - @unitName:metadata@ only run metadata for the unit
-- - @unitName:modules@ compile all modules
-- - @unitName:ModuleName@ compile a specific module
--
-- Requests are dispatched in the order specified, allowing the same unit to appear
-- multiple times with different request types.
parseScheduleArgs :: Project -> [String] -> Either String ScheduleCommand
parseScheduleArgs project = \case
  "schedule" : rest -> do
    let (flags, targets) = extractFlags rest
    steps <- case targets of
      [] -> Right [(name, UnitAll) | name <- Map.keys project.units]
      _ -> concat <$> traverse (parseTarget project) targets
    let
      recompile = flags.recompile || flags.rebuild
      rebuild = flags.rebuild
    Right ScheduleCommand {
      request = ScheduleRequest {steps, recompile, rebuild},
      scheduleWait = flags.wait
    }
  other ->
    Left ("Unknown command: " ++ unwords other)
  where
    extractFlags = go Flags {wait = False, recompile = False, rebuild = False}

    go acc = \case
      "--wait" : ts -> go (acc {wait = True} :: Flags) ts
      "--recompile" : ts -> go (acc {recompile = True} :: Flags) ts
      "--rebuild" : ts -> go (acc {rebuild = True} :: Flags) ts
      ts -> (acc, ts)

-- | Format a build result as a human-readable report.
formatResult :: BuildResult -> [Text]
formatResult result
  | result.success =
    ["Build succeeded."]
  | otherwise =
    "Build failed:"
    :
    ["  metadata " <> u.text <> ": " <> Text.pack msg | (u, msg) <- result.metadataErrors]
    ++
    ["  compile " <> u.text <> ":" <> moduleName modName <> ": " <> Text.pack msg | (u, modName, msg) <- result.compileErrors]
  where
    moduleName = Text.pack . moduleNameString

buildEnv ::
  ServerConfig ->
  OsPath ->
  OsPath ->
  Project ->
  Logger ->
  IO BuildEnv
buildEnv config outputDir tmpDir project log = do
  stateVar <- newBuildState config.settings
  events <- newBuildEvents
  extDepsDb <- newMVar Nothing
  instrChan <-
    if featureOn FeatureInstrument config.settings
    then Just <$> newEventClients defaultEventQueueCapacity
    else pure Nothing
  diff <- newMVar Map.empty
  requestIdCounter <- newIORef 0
  pure BuildEnv {
    baseArgs = (emptyArgs Map.empty) {Args.settings = config.settings},
    projectRoot = config.projectRoot,
    outputDir,
    tmpDir,
    stateVar,
    project,
    log,
    events,
    instrChan,
    extDepsDb,
    diff,
    requestIdCounter
  }

-- | Everything created at server boot that is needed to serve the 'Worker' protocol. 'WorkerState', 'Project', and
-- the instrumentation channel are all reachable through
-- 'buildEnv' rather than duplicated here.
data ServerContext =
  ServerContext {
    grpcHandler :: GrpcHandler,
    build :: Build,
    buildEnv :: BuildEnv
  }

handle :: Project -> Build -> RequestArgs -> IO ([Text], Int32)
handle project build (RequestArgs argv) =
  either parseError run (parseScheduleArgs project argv)
  where
    run cmd = do
      scheduleBatch build cmd.request
      if cmd.scheduleWait
      then wait
      else pure (["Scheduled."], 0)

    wait =
      awaitBuild build <&> \ result ->
        (formatResult result, if result.success then 0 else 1)

    parseError message = pure ([Text.pack message], 1)

-- | Create the server context: discovers the project, creates the persistent 'WorkerState' and scheduler, and
-- builds the gRPC handler for the 'Worker' protocol.
--
-- Starts the scheduler at boot. Each gRPC request submits a batch and awaits completion.
-- The scheduler persists across requests, accumulating 'WorkerState' and skipping previously completed tasks.
serverContext :: ServerConfig -> IO ServerContext
serverContext config = do
  log <- newLogger config.verbose
  projectCabal <- join <$> whenMaybe (not config.jsonConfig) do
    cabal <- findCabalFile config.projectRoot
    traverse (discoverCabalProject log config.projectRoot outputDir tmpDir) cabal
  project <- maybe (discoverProject config.projectRoot outputDir tmpDir) pure projectCabal
  env <- buildEnv config outputDir tmpDir project log
  -- Tracing is tied to the instrument feature flag rather than a dedicated CLI flag: 'instrChan' is 'Just'
  -- exactly when there's an instrument UI to exfiltrate the scheduler's decision log to, and that's also
  -- exactly when 'startServerProcess' starts this process. 'emitLog' itself no-ops on a 'Nothing' channel, so
  -- forwarding decisions to it is otherwise a no-op cost not worth guarding separately in production.
  build <- newBuild (\ decision -> emitLog env.instrChan "scheduler" "debug" (Text.pack (show decision))) config.maxJobs 300 env
  pure ServerContext {
    grpcHandler = GrpcHandler (const (handle project build)),
    build,
    buildEnv = env
  }
  where
    outputDir = config.projectRoot </> outputDirName

    tmpDir = config.projectRoot </> tmpDirName

-- | Create the gRPC handler for the server.
serverHandler :: ServerConfig -> IO GrpcHandler
serverHandler config = (.grpcHandler) <$> serverContext config

-- | Which scope a clean target spec refers to: the whole project, a single unit, or a single module within a
-- unit. Deliberately a separate, much simpler grammar than 'parseTarget'\/'UnitRequest' -- clean has no notion of
-- metadata\/modules\/execute selectors, only /how much/ state to discard.
data CleanTarget =
  CleanAll
  |
  CleanUnit UnitName
  |
  CleanModule UnitName ModuleName

-- | Parse a clean target spec: @"*"@ or empty text selects the whole project, a bare unit name selects that
-- unit, and @unitName:moduleName@ selects a single module within a unit.
parseCleanTarget :: Text -> CleanTarget
parseCleanTarget spec
  | Text.null spec || spec == Text.pack "*" = CleanAll
  | otherwise =
    case Text.breakOn (Text.pack ":") spec of
      (unit, rest)
        | Text.null rest -> CleanUnit (UnitName unit)
        | otherwise -> CleanModule (UnitName unit) (mkModuleName (Text.unpack (Text.drop 1 rest)))

-- | Whether a 'TaskKey' is a compile\/execute task (not metadata) for some module other than the given one.
--
-- Phase-polymorphic so that it can be applied to the resolved completion maps and the pending
-- resolution map alike; pending keys never denote a specific module, so they are always retained.
notModuleTask :: ModuleKey -> TaskKey p -> Bool
notModuleTask key = \case
  ResolvedModule unit name -> ModuleKey {unit, name} /= key
  ExecuteModule unit name -> ModuleKey {unit, name} /= key
  _ -> True

-- | Run a transformation on the scheduler's bookkeeping state.
modifySchedulerState ::
  Build ->
  (SchedulerState TaskKey BuildStatus String BuildExt -> SchedulerState TaskKey BuildStatus String BuildExt) ->
  IO ()
modifySchedulerState build f =
  atomically (modifyTVar' schedulerVar f)
  where
    SchedulerResources {state = schedulerVar} = build.scheduler

-- | Drop every scheduler bookkeeping entry whose task key or module key is rejected by the given
-- predicates: the completion\/acceptance\/failure maps and the resolutions are filtered by the task
-- predicate, the accumulated module map and stale set by the module predicate.
retainTasks ::
  (forall p. TaskKey p -> Bool) ->
  (ModuleKey -> Bool) ->
  SchedulerState TaskKey BuildStatus String BuildExt ->
  SchedulerState TaskKey BuildStatus String BuildExt
retainTasks keepTask keepModule state =
  state
    { completed = filterTasks state.completed
    , accepted = filterTasks state.accepted
    , failures = filterTasks state.failures
    , resolutions = filterTasks state.resolutions
    , ext =
      state.ext
        { moduleMap = Map.filterWithKey (\ k _ -> keepModule k) state.ext.moduleMap
        , stale = Set.filter keepModule state.ext.stale
        }
    }
  where
    filterTasks :: forall p v. Map (TaskKey p) v -> Map (TaskKey p) v
    filterTasks = Map.filterWithKey \ k _ -> keepTask k

-- | Reset the scheduler's completion\/in-flight bookkeeping to empty, discarding every accumulated 'ext' (module
-- map, stale set) as well. Used for a whole-project clean: after this, the scheduler behaves as if freshly
-- started, so the next request re-derives everything from disk\/source (which the whole-project clean has also
-- just cleared).
--
-- NOTE: this does not touch 'unsatisfied'\/'ready'\/'pending' (in-flight tasks actively being processed by the
-- scheduler loop) or bump the generation counter, since a clean is expected to only be requested between
-- batches (no build in flight). This is a conservative, best-effort coherence improvement rather than a
-- guaranteed-safe reset under concurrent scheduling -- it has not been exercised against a live, mid-build clean.
resetSchedulerState :: Build -> IO ()
resetSchedulerState build =
  modifySchedulerState build \ state ->
    state
      { completed = Map.empty
      , accepted = Map.empty
      , failures = Map.empty
      , resolutions = Map.empty
      , ext = emptyBuildExt
      }

-- | Drop every scheduler bookkeeping entry belonging to the given unit: completed\/accepted\/failures entries
-- keyed by a 'TaskKey' for that unit (metadata or any module), the unit's resolutions, and its entries in the
-- accumulated module map\/stale set. Leaves other units' state untouched.
invalidateUnitState :: Build -> UnitName -> IO ()
invalidateUnitState build name =
  modifySchedulerState build (retainTasks (\ k -> taskUnit k /= name) (\ k -> k.unit /= name))

-- | Drop scheduler bookkeeping entries for a single module within a unit (its compile\/execute tasks only --
-- the unit's metadata task is untouched, since clean's module scope is meant to force only that module's own
-- recompilation, not a full unit metadata re-run).
invalidateModuleState :: Build -> UnitName -> ModuleName -> IO ()
invalidateModuleState build unit modName =
  modifySchedulerState build (retainTasks (notModuleTask key) (/= key))
  where
    key = ModuleKey {unit, name = modName}

-- | Replace 'BuildEnv.stateVar' (the in-memory module graph\/HPT\/HUG) with a fresh 'Types.State.WorkerState'.
-- Used only for a whole-project clean: unit\/module-scoped clean leaves this untouched, since a single shared
-- 'WorkerState' has no unit-level granularity to invalidate piecemeal (documented limitation -- see the clean-key
-- KB entry).
resetWorkerState :: BuildEnv -> IO ()
resetWorkerState env = do
  current <- readMVar env.stateVar
  freshVar <- newState current.settings
  fresh <- readMVar freshVar
  -- Executor subprocesses are not managed by this server, so they are not part of the reset.
  modifyMVar_ env.stateVar (const (pure fresh))

-- | Handle a 'Clean' command: remove cache\/output directories for the requested scope and invalidate the
-- corresponding scheduler\/in-memory build state so a subsequent build doesn't skip work it can no longer
-- justify skipping (previously, only on-disk state was removed, which could leave the scheduler believing a
-- module\/unit was still up to date after its cache was deleted from under it -- see the clean-scoping KB entry).
--
-- Dispatched through the unified 'Types.Api.Command' (the @Clean@ constructor) rather than its own gRPC
-- method, since the @Worker@ service in @worker.proto@ only has @Execute@\/@Exec@\/@Events@\/@Api@ (see
-- 'GhcServer.Grpc.runCommand'). Returns a success flag and human-readable message instead of building a proto
-- response directly, since that's now 'GhcServer.Grpc''s job (JSON-encoding a 'Types.Api.Response').
--
-- * 'CleanAll': removes the project's 'output' and 'cache' directories, resets the scheduler's bookkeeping
--   (\'resetSchedulerState\') and the in-memory 'WorkerState' (\'resetWorkerState\'), and clears the accumulated
--   digest diffs.
-- * 'CleanUnit': removes only that unit's cache\/output subdirectories and invalidates only that unit's
--   scheduler entries (\'invalidateUnitState\'). The shared in-memory 'WorkerState' is left alone (see
--   'resetWorkerState'’s haddock).
-- * 'CleanModule': removes no disk state (the unit's cache directory is shared across its modules); only
--   invalidates that module's own scheduler entries (\'invalidateModuleState\'). The most conservative\/safe
--   scope, since Phase 0's digest-based staleness detection means a module's source changes are already
--   detected on the next build without any cache deletion.
runClean :: Build -> BuildEnv -> Target -> IO (ApiResponse ())
runClean build env = \case
  TargetProject -> do
    _ <- filterM removeIfExists [env.outputDir, env.projectRoot </> cacheDirName]
    resetSchedulerState build
    resetWorkerState env
    modifyMVar_ env.diff (const (pure Map.empty))
    pure (ApiSuccess ())
  TargetUnit {name} ->
    case Map.lookup name env.project.units of
      Nothing -> failure ("Unknown unit: " <> name.text)
      Just unit -> do
        _ <- filterM removeIfExists [unit.cache.dir, env.outputDir </> toOsPath (Text.unpack name.text)]
        invalidateUnitState build name
        modifyMVar_ env.diff (pure . Map.delete name)
        pure (ApiSuccess ())
  TargetModule {key = HomeModule {unit, name = uiName}} -> do
    let name = toGhcModuleName uiName
    case Map.lookup unit env.project.units of
      Nothing -> failure ("Unknown unit: " <> unit.text)
      Just _ -> do
        invalidateModuleState build unit name
        pure (ApiSuccess ())
  where
    failure msg = pure (ApiFailure msg)

    removeIfExists dir = do
      exists <- doesDirectoryExist dir
      when exists (removeDirectoryRecursive dir)
      pure exists
