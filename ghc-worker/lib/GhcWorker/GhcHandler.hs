module GhcWorker.GhcHandler where

import Common.Grpc (GrpcHandler (..))
import Common.Grpc.Executor.Client (grpcTransport)
import Control.Concurrent (MVar)
import Control.Exception (throwIO, try)
import Control.Monad (when)
import Control.Monad.IO.Class (liftIO)
import Data.Coerce (coerce)
import Data.Functor ((<&>))
import Data.Int (Int32)
import qualified Data.Text as Text
import Data.Text (Text)
import GHC (Ghc, ModIface, getSession)
import GHC.Driver.Monad (reflectGhc, reifyGhc)
import GhcWorker.CompileResult (CompileResult (..), usedDepFiles, writeResult)
import GhcWorker.Debug (dumpState, withGhcDebug)
import GhcWorker.Evaluation (validateEvaluationArgs)
import GhcWorker.Instrumentation (InstrumentedHandler (..))
import Internal.AbiHash (AbiHash (..), showAbiHash)
import Internal.Cache.Bytecode (evictBytecode)
import Internal.Compile.Make (compileModuleWithDepsInHpt, readFixedNodeFlags)
import Internal.Evaluation.Run (dispatchEvaluation)
import Internal.Executors.Env (ExecutorsEnv (..))
import Internal.Log.Events (loggerWithEvents)
import Internal.Metadata (computeMetadata)
import Internal.Session (withGhcMakeModule, withGhcMakeSource)
import Internal.State (StateHooks (..), stateHooksNoop, readSettings)
import Prelude hiding (log)
import Types.Api (Events (..), RequestId)
import Types.Args (Args (..))
import qualified Types.BuckArgs
import Types.BuckArgs (BuckArgs, IsInterpreted (..), Mode (..), parseBuckArgs, toGhcArgs)
import Types.Env (Env (..))
import Internal.Executors.Registry (ExecutorRegistry)
import Types.Grpc (RequestArgs (..))
import Types.Log (Logger (..), TraceId, defaultLogConfig, newConfiguredLog)
import Types.Settings (Settings (..))
import Types.State (WorkerState (..))
import Types.Target (ModuleTarget, TargetSpec (..))

-- | Compile a single module and attach its ABI hash to the result.
compileAndReadAbiHash ::
  (TargetSpec -> Ghc (Maybe ModIface)) ->
  BuckArgs ->
  TargetSpec ->
  Ghc (Maybe CompileResult)
compileAndReadAbiHash compile args target = do
  compile target >>= traverse \ iface -> do
    hsc_env <- getSession
    let
      abiHash :: Maybe AbiHash
      abiHash = do
        path <- args.abiOut
        Just AbiHash {path, hash = showAbiHash hsc_env iface}
      depFiles = usedDepFiles hsc_env iface
    pure CompileResult {abiHash, depFiles}

dispatchCompile ::
  Events ->
  Env ->
  RequestId ->
  BuckArgs ->
  ExecutorsEnv ->
  Maybe ModuleTarget ->
  IO (Maybe (CompileResult, TargetSpec))
dispatchCompile events env requestId args executorsEnv = \case
    Just target -> do
      if args.interp == Interpreted
      then
        env.log.setTarget (TargetModuleInterp target)
      else
        env.log.setTarget (TargetModule target)
      withGhcMakeModule evictionHooks args.interp target env (withTarget compileHpt)
    Nothing ->
      withGhcMakeSource evictionHooks env (withTarget compileHpt . TargetSource)
  where
    compileHpt = compileAndReadAbiHash compileModule args

    compileModule target = do
      fixedNodeFlags <- liftIO (readFixedNodeFlags env)
      compileModuleWithDepsInHpt env.log env.state fixedNodeFlags events target

    withTarget f (target :: TargetSpec) =
      reifyGhc \ session -> do
        env.log.setTarget target
        withGhcDebug env.args.settings target do
          reflectGhc (f target) session <&> fmap \ r -> (r, target)

    -- Compile jobs evict bytecode in the session release hook.
    evictionHooks = stateHooksNoop {release = const (evictBytecode executorsEnv requestId)}

-- | Process a worker request based on the operational mode specified in the request arguments, either compiling a
-- single module for 'ModeCompile' (@-c@), or computing and writing the module graph to a JSON file for 'ModeMetadata'
-- (@-M@).
dispatch ::
  Events ->
  Env ->
  MVar ExecutorRegistry ->
  RequestId ->
  BuckArgs ->
  IO (Int32, Maybe TargetSpec)
dispatch events env executors requestId args =
  case args.mode of
    Just ModeCompile -> do
      dispatchCompile events env requestId args executorsEnv env.args.moduleTarget >>= \case
        Nothing -> pure (1, failedTarget)
        Just (CompileResult {abiHash, depFiles}, target) -> do
          writeResult args abiHash depFiles
          pure (0, Just target)
    Just ModeMetadata -> do
      (success, target) <- computeMetadata events env
      pure (if success then 0 else 1, target)
    Just ModeEvaluate ->
      either pure evaluate =<< validateEvaluationArgs env
    Just m -> error ("worker: mode not implemented: " ++ show m)
    Nothing -> error "worker: no mode specified"
  where
    failedTarget =
      (if args.interp == Interpreted then TargetModuleInterp else TargetModule) <$> env.args.moduleTarget

    evaluate = dispatchEvaluation events env executorsEnv requestId

    executorsEnv =
      ExecutorsEnv {
        worker = env.state,
        executors,
        publishEvent = events.publish . const,
        transport = grpcTransport,
        logger = env.log
      }

processResult ::
  Logger ->
  MVar WorkerState ->
  Either IOError (Int32, Maybe TargetSpec) ->
  IO ([Text], Int32)
processResult logger stateVar result = do
  when (exitCode /= 0) do
    dumpState logger stateVar exception
  output <- logger.flush
  pure (output, exitCode)
  where
    ((exitCode, _), exception) = case result of
      Right out -> (out, Nothing)
      Left err -> ((1, Nothing), Just ("Exception: " ++ show err))

-- | Default implementation of an 'InstrumentedHandler' using our custom persistent worker GHC mode.
--
-- Parses the request args from Buck, creates a new 'Log' and 'Env', and passes all of that to 'dispatch'.
-- Afterwards, extracts the log messages that GHC wrote to 'Log' and returns them with the exit code.
ghcHandler ::
  MVar WorkerState ->
  MVar ExecutorRegistry ->
  Maybe TraceId ->
  InstrumentedHandler
ghcHandler state executors traceId =
  InstrumentedHandler \ events requestId -> GrpcHandler \ commandEnv argv -> do
    settings <- readSettings state
    logVar <- newConfiguredLog settings.logConfig traceId
    let fallbackLog = loggerWithEvents defaultLogConfig events logVar
    result <- try do
      buckArgs <- either parseError pure (parseBuckArgs commandEnv argv)
      args <- toGhcArgs buckArgs (Just settings)
      let log = loggerWithEvents settings.logConfig events logVar
      log.debug (Text.pack (unlines (coerce argv)))
      let env = Env {log, state, args}
      dispatch events env executors requestId buckArgs
    processResult fallbackLog state result
  where
    parseError msg =
      throwIO (userError ("Parsing Buck args failed: " ++ msg))
