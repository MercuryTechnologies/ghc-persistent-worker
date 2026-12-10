module GhcWorker.GhcHandler where

import Common.Grpc (GrpcHandler (..))
import Control.Concurrent (MVar, readMVar)
import Control.Exception (throwIO, try)
import Control.Monad (when)
import Control.Monad.IO.Class (liftIO)
import Data.Coerce (coerce)
import Data.Functor ((<&>))
import Data.Int (Int32)
import Data.Text (Text)
import Data.Text qualified as Text
import GHC (Ghc, ModIface, getSession)
import GHC.Driver.Monad (reflectGhc, reifyGhc)
import GhcWorker.CompileResult (CompileResult (..), usedDepFiles, writeResult)
import GhcWorker.Debug (dumpState, withGhcDebug)
import GhcWorker.Instrumentation (InstrumentedHandler (..))
import Internal.AbiHash (AbiHash (..), showAbiHash)
import Internal.Compile.Make (compileModuleWithDepsInHpt, readFixedNodeFlags)
import Internal.Diagnostics (describeRequest, describeTarget)
import Internal.Log.Events (loggerWithEvents)
import Internal.Metadata (computeMetadata)
import Internal.Session (withGhcMakeModule, withGhcMakeSource)
import Prelude hiding (log)
import Types.Api (Events)
import Types.Args (Args (..))
import qualified Types.BuckArgs
import Types.BuckArgs (BuckArgs, IsInterpreted (..), Mode (..), parseBuckArgs, toGhcArgs)
import Types.Env (Env (..))
import Types.Grpc (RequestArgs (..))
import Types.Log (Logger (..), TraceId, defaultLogConfig, newConfiguredLog)
import Types.Settings (Settings (..))
import Types.State (WorkerState (..))
import Types.Target (TargetSpec (..), renderTargetSpec)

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

-- | Process a worker request based on the operational mode specified in the request arguments, either compiling a
-- single module for 'ModeCompile' (@-c@), or computing and writing the module graph to a JSON file for 'ModeMetadata'
-- (@-M@).
dispatch ::
  Events ->
  Env ->
  BuckArgs ->
  IO (Int32, Maybe TargetSpec)
dispatch events env args =
  case args.mode of
    Just ModeCompile -> do
      compile >>= \case
        Nothing -> pure (1, Nothing)
        Just (CompileResult {abiHash, depFiles}, target) -> do
          writeResult args abiHash depFiles
          pure (0, Just target)
    Just ModeMetadata -> do
      (success, target) <- computeMetadata events env
      pure (if success then 0 else 1, target)
    Just m -> error ("worker: mode not implemented: " ++ show m)
    Nothing -> error "worker: no mode specified"
  where
    compile = case env.args.moduleTarget of
      Just target -> do
        if args.interp == Interpreted
        then
          env.log.setTarget (TargetModuleInterp target)
        else
          env.log.setTarget (TargetModule target)
        withGhcMakeModule args.interp target env (withTarget compileHpt)
      Nothing ->
        withGhcMakeSource env (withTarget compileHpt . TargetSource)

    compileHpt = compileAndReadAbiHash compileModule args

    compileModule target = do
      fixedNodeFlags <- liftIO (readFixedNodeFlags env)
      compileModuleWithDepsInHpt env.log env.state fixedNodeFlags events target

    withTarget f (target :: TargetSpec) =
      reifyGhc \ session -> do
        env.log.setTarget target
        withGhcDebug env.args.settings target do
          reflectGhc (f target) session <&> fmap \ r -> (r, target)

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
  Maybe TraceId ->
  InstrumentedHandler
ghcHandler state traceId =
  InstrumentedHandler \ events -> GrpcHandler \ commandEnv argv -> do
    settings <- (.settings) <$> readMVar state
    logVar <- newConfiguredLog settings.logConfig traceId
    let fallbackLog = loggerWithEvents defaultLogConfig events logVar
    result <- try do
      buckArgs <- either parseError pure (parseBuckArgs commandEnv argv)
      describeRequest (requestMode buckArgs) (requestTarget buckArgs)
      args <- toGhcArgs buckArgs (Just settings)
      let log = tracingTarget (loggerWithEvents settings.logConfig events logVar)
      log.debug (Text.pack (unlines (coerce argv)))
      let env = Env {log, state, args = args}
      dispatch events env buckArgs
    processResult fallbackLog state result
  where
    parseError msg =
      throwIO (userError ("Parsing Buck args failed: " ++ msg))

-- | The request's mode, for the in-flight table.
requestMode :: BuckArgs -> Text
requestMode args =
  case args.mode of
    Just ModeCompile -> "compile"
    Just ModeMetadata -> "metadata"
    Just ModeLink -> "link"
    Just ModeEvaluate -> "evaluate"
    Just (ModeUnknown m) -> Text.pack m
    Nothing -> "no-mode"

-- | The request's target as far as its arguments name it, for the in-flight table.
-- A metadata request determines its unit later, which 'tracingTarget' records.
requestTarget :: BuckArgs -> Text
requestTarget args =
  case (args.unit, args.moduleName) of
    (Just unit, Just name) -> Text.pack (unit ++ ":" ++ name)
    (Just unit, Nothing) -> Text.pack unit
    _ -> maybe "?" Text.pack args.abiOut

-- | Record the target in the in-flight table when the request sets it in its log.
tracingTarget :: Logger -> Logger
tracingTarget Logger {..} =
  Logger {setTarget = \ target -> describeTarget (renderTargetSpec target) >> setTarget target, ..}
