module Main where

import Control.Concurrent (MVar)
import Control.Exception (SomeException (..), displayException, try)
import Data.Foldable (traverse_)
import Internal.Log (dbgT)
import Internal.Log.Logger (loggerForLogAtLevel)
import Internal.Metadata (proxyMetadata)
import Internal.State (newState)
import Prelude hiding (log)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (BufferMode (..), hPutStrLn, hSetBuffering, stderr, stdout)
import Types.Args (Args (..))
import Types.BuckArgs (parseBuckArgs, toGhcArgs)
import Types.Env (Env (..))
import Types.Grpc (CommandEnv (..), RequestArgs (..))
import Types.Log (Log, LogConfig (..), Logger (..), TraceId (..), newConfiguredLog)
import Types.Settings (Settings (..))

envFromArgs :: [String] -> IO (Env, MVar Log)
envFromArgs argv = do
  buckArgs <- either parseError pure (parseBuckArgs (CommandEnv []) (RequestArgs argv))
  args <- toGhcArgs buckArgs Nothing
  state <- newState args.settings
  log <- newConfiguredLog args.settings.logConfig (TraceId . show <$> args.unit)
  pure (Env {log = loggerForLogAtLevel args.settings.logConfig.level log, state, args}, log)
  where
    parseError msg =
      error ("ghc-proxy: Parsing Buck args failed: " ++ msg)

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  hSetBuffering stderr LineBuffering
  (env, _) <- envFromArgs =<< getArgs
  result <- try (proxyMetadata env)
  traverse_ dbgT =<< env.log.flush
  case result of
    Right True ->
      pure ()
    Right False -> do
      hPutStrLn stderr ("ghc-proxy: Metadata failed without exception")
      exitFailure
    Left (err :: SomeException) -> do
      hPutStrLn stderr ("ghc-proxy: " ++ displayException err)
      exitFailure
