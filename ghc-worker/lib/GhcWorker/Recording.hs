-- | Recording the requests a worker receives, one JSON line per event, to replay them with
-- @ghc-worker-replay@.
module GhcWorker.Recording (
  RecordedEvent (..),
  Recorder,
  withRecorder,
  recordEvent,
  readRecording,
  traceRequests,
) where

import Common.Grpc (GrpcHandler (..))
import Control.Concurrent (MVar, newMVar, withMVar)
import Control.Exception (SomeException, displayException, throwIO, try)
import Data.Aeson (
  FromJSON (..),
  ToJSON (..),
  eitherDecodeStrict,
  encode,
  object,
  withObject,
  (.:),
  (.:?),
  (.=),
  )
import qualified Data.ByteString.Char8 as ByteString
import qualified Data.ByteString.Lazy.Char8 as LazyByteString
import Data.Foldable (for_)
import Data.Int (Int32)
import Data.Map.Strict (Map)
import Data.Text (Text)
import qualified Data.Text as Text
import Internal.Diagnostics (beginRequest, diagLine, endRequest, workerUptime)
import Numeric (showFFloat)
import System.Directory (getCurrentDirectory)
import System.IO (BufferMode (..), Handle, IOMode (..), hFlush, hSetBuffering, withFile)
import Types.Grpc (CommandEnv (..), RequestArgs (..))

-- | A line of a recording.
data RecordedEvent =
  -- | A request arrived, at a time in seconds since the worker started.
  Received {
    id :: Int,
    time :: Double,
    cwd :: FilePath,
    argv :: [String],
    env :: Map String String
  }
  |
  -- | A request finished, with its exit code, or without one if the handler threw an exception.
  Finished {
    id :: Int,
    time :: Double,
    exitCode :: Maybe Int32,
    exception :: Maybe Text
  }
  deriving stock (Eq, Show)

instance ToJSON RecordedEvent where
  toJSON = \case
    Received {id = i, time, cwd, argv, env} ->
      object $
        ["event" .= ("received" :: Text), "id" .= i, "time" .= time, "cwd" .= cwd, "argv" .= argv]
        ++ ["env" .= env]
    Finished {id = i, time, exitCode, exception} ->
      object $
        ["event" .= ("finished" :: Text), "id" .= i, "time" .= time, "exitCode" .= exitCode]
        ++ foldMap (\ e -> ["exception" .= e]) exception

instance FromJSON RecordedEvent where
  parseJSON = withObject "RecordedEvent" \ o ->
    o .: "event" >>= \case
      ("received" :: Text) ->
        Received <$> o .: "id" <*> o .: "time" <*> o .: "cwd" <*> o .: "argv" <*> o .: "env"
      "finished" ->
        Finished <$> o .: "id" <*> o .: "time" <*> o .:? "exitCode" <*> o .:? "exception"
      other -> fail ("unknown event: " ++ Text.unpack other)

-- | A file that events are appended to, one line each, flushed after each line.
newtype Recorder =
  Recorder (MVar Handle)

-- | Open the file for a recorder, if there is one, for the duration of an action.
withRecorder :: Maybe FilePath -> (Maybe Recorder -> IO a) -> IO a
withRecorder path use =
  case path of
    Nothing -> use Nothing
    Just file ->
      withFile file AppendMode \ handle -> do
        hSetBuffering handle (BlockBuffering Nothing)
        var <- newMVar handle
        use (Just (Recorder var))

recordEvent :: Recorder -> RecordedEvent -> IO ()
recordEvent (Recorder var) event =
  withMVar var \ handle -> do
    LazyByteString.hPutStrLn handle (encode event)
    hFlush handle

-- | Read a recording, failing on the first line that doesn't parse.
readRecording :: FilePath -> IO [RecordedEvent]
readRecording path = do
  content <- ByteString.readFile path
  for (zip [1 :: Int ..] (filter (not . ByteString.null) (ByteString.lines content))) \ (n, line) ->
    either (\ err -> throwIO (userError (path ++ ":" ++ show n ++ ": " ++ err))) pure $
      eitherDecodeStrict line
  where
    for = flip traverse

showSeconds :: Double -> String
showSeconds s = showFFloat (Just 3) s "s"

-- | Give each request a number in the in-flight table, log its receipt and its end to stderr at
-- once, and append both to the recording if there is one.
traceRequests :: Maybe Recorder -> GrpcHandler -> GrpcHandler
traceRequests recorder handler =
  GrpcHandler \ commandEnv argv -> do
    number <- beginRequest
    received <- workerUptime
    diagLine ("request " ++ show number ++ " received")
    for_ recorder \ r -> do
      cwd <- getCurrentDirectory
      recordEvent r Received {
        id = number,
        time = received,
        cwd,
        argv = coerceArgs argv,
        env = coerceEnv commandEnv
      }
    result <- try (handler.run commandEnv argv)
    finished <- workerUptime
    let
      (exitCode, exception) = case result of
        Right (_, code) -> (Just code, Nothing)
        Left (err :: SomeException) -> (Nothing, Just (Text.pack (displayException err)))
    diagLine $ unwords $
      ["request", show number, "finished", "exit=" ++ maybe "exception" show exitCode,
       "duration=" ++ showSeconds (finished - received)]
      ++ foldMap (\ e -> [Text.unpack e]) exception
    for_ recorder \ r ->
      recordEvent r Finished {id = number, time = finished, exitCode, exception}
    endRequest number
    either throwIO pure result
  where
    coerceArgs (RequestArgs a) = a
    coerceEnv (CommandEnv e) = e
