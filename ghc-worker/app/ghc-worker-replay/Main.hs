{-# LANGUAGE ApplicativeDo #-}

module Main where

import Control.Exception (catch)
import GhcWorker.Recording (readRecording)
import GhcWorker.Replay (
  Dispatch (..),
  IterationResult (..),
  Outcome (..),
  ReplayOptions (..),
  defaultReplayOptions,
  Terminated (..),
  renderSummary,
  runReplay,
  withTermination,
  )
import Options.Applicative (
  Parser,
  auto,
  execParser,
  fullDesc,
  help,
  helper,
  info,
  long,
  many,
  metavar,
  option,
  optional,
  progDesc,
  showDefault,
  strArgument,
  strOption,
  switch,
  value,
  (<**>),
  )
import System.Exit (ExitCode (..), exitWith)
import System.IO (BufferMode (..), hSetBuffering, stdout)

data Cli =
  Cli {
    recording :: FilePath,
    options :: ReplayOptions
  }

cliParser :: Parser Cli
cliParser = do
  recording <- strArgument $
    metavar "RECORDING" <> help "A file written by ghc-worker --record-requests"
  worker <- strOption (long "worker" <> metavar "EXE" <> help "The ghc-worker executable")
  iterations <- option auto (long "iterations" <> metavar "N" <> value 1 <> showDefault)
  stallTimeout <- option auto $
    long "stall-timeout" <> metavar "SECONDS" <> value 60 <> showDefault
    <> help "Count an iteration as hung when no request finished for this long"
  dumpWait <- option auto $
    long "dump-wait" <> metavar "SECONDS" <> value 5 <> showDefault
    <> help "How long to wait for the thread dump after sending SIGQUIT"
  limit <- optional $ option auto $
    long "limit" <> metavar "K" <> help "Replay the first K requests"
  concurrency <- optional $ option auto $
    long "concurrency" <> metavar "N"
    <> help "Keep N requests in flight, instead of sending each at its recorded offset"
  timeScale <- option auto $
    long "time-scale" <> metavar "FACTOR" <> value 1 <> showDefault
    <> help "Multiply the recorded offsets by this, without --concurrency"
  shuffleSeed <- optional $ option auto $
    long "shuffle" <> metavar "SEED" <> help "Shuffle the requests"
  rtsArgs <- many $ strOption $
    long "rts" <> metavar "ARG" <> help "An RTS option for the worker, e.g. -N4"
  out <- strOption $
    long "out" <> metavar "DIR" <> value "ghc-worker-replay" <> showDefault
    <> help "Where to keep the artifacts of iterations that hung or drifted"
  cwd <- optional $ strOption $
    long "cwd" <> metavar "DIR" <> help "The worker's directory, by default the recorded one"
  stopOnHang <- switch (long "stop-on-hang" <> help "Stop after the first hung iteration")
  keep <- switch $
    long "keep" <> help "Also keep the directories of iterations that completed as recorded"
  workerArgs <- many (strArgument (metavar "-- WORKER_ARG..."))
  pure Cli {
    recording,
    options = (defaultReplayOptions worker) {
      workerArgs,
      rtsArgs,
      iterations,
      stallTimeout,
      dumpWait,
      limit,
      dispatch = maybe (Timed timeScale) Concurrent concurrency,
      shuffleSeed,
      out,
      stopOnHang,
      keep,
      cwd
    }
  }

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  Cli {recording, options} <-
    execParser $
      info (cliParser <**> helper)
        (fullDesc <> progDesc "Replay recorded requests against fresh ghc-worker processes")
  events <- readRecording recording
  results <- withTermination (runReplay options events) `catch` \ (Terminated sig) ->
    exitWith (ExitFailure (128 + fromIntegral sig))
  putStr (renderSummary results)
  if any (\ r -> r.outcome == Hung) results
  then exitWith (ExitFailure 2)
  else pure ()
