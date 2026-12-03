{-# LANGUAGE CPP #-}

module GhcWorker.GhcHandler where

import Common.Grpc (GrpcHandler (..))
import Control.Concurrent (MVar)
import Control.Concurrent.MVar (readMVar)
import Control.Exception (throwIO, try)
#ifdef __DEBUG__
import Control.Monad (when)
#endif
import Control.Monad.IO.Class (liftIO)
import Data.Coerce (coerce)
import Data.Functor ((<&>))
import Data.Int (Int32)
#ifdef GHC_DEBUG
import GHC.Debug.Stub (withGhcDebugUnix)
#endif
import GHC (DynFlags (..), Ghc, ModIface, getSession)
import GHC.Driver.DynFlags (GhcMode (..))
import GHC.Driver.Monad (reflectGhc, reifyGhc)
import GhcWorker.CompileResult (CompileResult (..), usedDepFiles, writeResult)
import GhcWorker.Instrumentation (Hooks (..), InstrumentedHandler (..))
import Internal.AbiHash (AbiHash (..), showAbiHash)
import Internal.Compile.Make (compileModuleWithDepsInHpt, readFixedNodeFlags)
#ifdef GHC_DEBUG
import Internal.Debug (debugSocketPath)
import Types.FeatureFlags (Feature (..))
import Types.Settings (featureOn)
#endif
import Internal.DynFlags (modifyGlobalFlags)
import Internal.Log (newLogger)
import Internal.Metadata (computeMetadata)
import Internal.Session (withGhcMakeModule, withGhcMakeSource)
import Prelude hiding (log)
import Types.Args (Args (..))
import qualified Types.BuckArgs
import Types.BuckArgs (BuckArgs, IsInterpreted (..), Mode (..), parseBuckArgs, toGhcArgs)
import Types.Env (Env (..))
import Types.Grpc (RequestArgs (..))
import Types.Log (Logger (..), TraceId, newLog)
import Types.Settings (Settings (..))
import Types.State (WorkerState (..))
import Types.State.Make (MakeState (..))
import Types.Target (TargetSpec (..))

#if __DEBUG__

import Internal.State (dumpState)

#endif

-- | Compile a single module.
-- Depending on @mode@ this will either use the old EPS-based oneshot-style compilation logic or the HPT-based
-- make-style implementation.
compileAndReadAbiHash ::
  GhcMode ->
  (TargetSpec -> Ghc (Maybe ModIface)) ->
  Hooks ->
  BuckArgs ->
  TargetSpec ->
  Ghc (Maybe CompileResult)
compileAndReadAbiHash ghcMode compile hooks args target = do
  liftIO $ hooks.compileStart args (Just target)
  modifyGlobalFlags \ d -> d {ghcMode}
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
  Hooks ->
  Env ->
  BuckArgs ->
  IO (Int32, Maybe TargetSpec)
dispatch hooks env args =
  case args.mode of
    Just ModeCompile -> do
      compile >>= \case
        Nothing -> pure (1, Nothing)
        Just (CompileResult {abiHash, depFiles}, target) -> do
          writeResult args abiHash depFiles
          pure (0, Just target)
    Just ModeMetadata -> do
      (success, target) <- computeMetadata env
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

    compileHpt = compileAndReadAbiHash CompManager compileModule hooks args

    compileModule target = do
      fixedNodeFlags <- liftIO (readFixedNodeFlags env)
      compileModuleWithDepsInHpt env.log env.state fixedNodeFlags hooks.events target

    withTarget f (target :: TargetSpec) =
      reifyGhc $ \session -> do
        env.log.setTarget target
#ifdef GHC_DEBUG
        let path = debugSocketPath target
        (if featureOn FeatureInstrument env.args.settings then withGhcDebugUnix path else id) $
          reflectGhc (f target) session <&> fmap \ r -> (r, target)
#else
        reflectGhc (f target) session <&> fmap \ r -> (r, target)
#endif

processResult ::
  Hooks ->
  Logger ->
  MVar WorkerState ->
  Either IOError (Int32, Maybe TargetSpec) ->
  IO ([String], Int32)
processResult hooks logger _stateVar result = do
#if __DEBUG__
  when (exitCode /= 0) do
    dumpState logger _stateVar _exception
#endif
  output <- logger.flush
  hooks.compileFinish (hookPayload output)
  pure (output, exitCode)
  where
    hookPayload output =
      if exitCode == 0
      then Just (target, output, exitCode)
      else Nothing

    ((exitCode, target), _exception) = case result of
      Right out -> (out, Nothing)
      Left err -> ((1, Nothing), Just ("Exception: " ++ show err))

-- | Default implementation of an 'InstrumentedHandler' using our custom persistent worker GHC mode, either using HPT or
-- EPS for local dependency lookup.
--
-- Parses the request args from Buck, creates a new 'Log' and 'Env', and passes all of that to 'dispatch'.
-- Afterwards, extracts the log messages that GHC wrote to 'Log' and calls the instrumentation hook 'compileFinish',
-- providing the log and exit code.
--
-- If an exception was thrown, the hook is called without data.
ghcHandler ::
  -- | first req lock hack
  MVar WorkerState ->
  Settings ->
  Maybe TraceId ->
  InstrumentedHandler
ghcHandler state settings traceId =
  InstrumentedHandler \ hooks -> GrpcHandler \ commandEnv argv -> do
    log <- newLogger <$> newLog traceId
    result <- try do
      buckArgs <- either parseError pure (parseBuckArgs commandEnv argv)
      args <- toGhcArgs buckArgs (Just settings)
      log.debug (unlines (coerce argv))
      let env = Env {log, state, args = args}
      dispatch hooks env buckArgs
    processResult hooks log state result
  where
    parseError msg =
      throwIO (userError ("Parsing Buck args failed: " ++ msg))
