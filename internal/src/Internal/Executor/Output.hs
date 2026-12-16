-- | Task attribution of the output written to stdio in an executor.
--
-- The handles are replaced by "Internal.Executor.CallbackHandle"s whose callback looks up the
-- writing thread in a registry of threads that run a task.
-- Complete lines are published to the subscribers of the executor's @Events@ stream, tagged with
-- the task, and everything a task writes is collected, to be returned in the 'Captured' part of its
-- result.
--
-- Output from threads that aren't registered (e.g. ones forked by the evaluated code, or the
-- executor's main thread) is published without a task.
-- All output is also copied to the original handles, so that the executor's real stdio shows
-- everything.
module Internal.Executor.Output where

import Control.Concurrent (ThreadId, myThreadId)
import Control.Concurrent.STM (
  STM,
  TChan,
  atomically,
  dupTChan,
  newBroadcastTChanIO,
  readTChan,
  retry,
  writeTChan,
  )
import Control.Exception (bracket_)
import Control.Monad (unless)
import qualified Data.ByteString as ByteString
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as Char8
import Data.Foldable (for_, traverse_)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text.Encoding as Text
import Data.Text.Encoding.Error (lenientDecode)
import Internal.Executor.CallbackHandle (Stdio (..), withStdioCallback, writeBytes)
import qualified System.IO as IO
import Types.Api (OutputStream (..), RequestId)
import Types.Executor.Protocol (Captured (..), ExecutorEvent (..), OutputLine (..), emptyCaptured)
import Types.Settings (Settings (..))

-- | The buffers for one stream of one owner.
data Lane =
  Lane {
    -- | The bytes after the last newline, which are published once the line is complete.
    partial :: IORef ByteString,
    -- | All chunks in reverse order, for tasks only.
    collected :: Maybe (IORef [ByteString])
  }

-- | A task, or the unattributed output if there's no task.
data Owner =
  Owner {
    task :: Maybe RequestId,
    out :: Lane,
    err :: Lane
  }

data OutputRouter =
  OutputRouter {
    threads :: IORef (Map ThreadId Owner),
    -- | Every event is written here, and each subscriber reads from its own duplicate, see
    -- 'withSubscription'.
    broadcast :: TChan ExecutorEvent,
    unattributed :: Owner
  }

newLane :: Bool -> IO Lane
newLane keep = do
  partial <- newIORef ""
  collected <- if keep then Just <$> newIORef [] else pure Nothing
  pure Lane {partial, collected}

newOwner :: Maybe RequestId -> IO Owner
newOwner task = do
  out <- newLane (isJust task)
  err <- newLane (isJust task)
  pure Owner {task, out, err}

newOutputRouter :: IO OutputRouter
newOutputRouter = do
  threads <- newIORef Map.empty
  broadcast <- newBroadcastTChanIO
  unattributed <- newOwner Nothing
  pure OutputRouter {threads, broadcast, unattributed}

publish :: OutputRouter -> ExecutorEvent -> IO ()
publish router event =
  atomically (writeTChan router.broadcast event)

-- | Receive the events published while the action runs.
--
-- Each subscriber gets its own duplicate of the broadcast channel, so that all subscribers
-- (e.g. several concurrent @Events@ streams) see every event, instead of competing for the elements
-- of a shared queue.
-- The channel is not registered anywhere and is simply garbage collected when the subscriber is
-- done.
withSubscription :: OutputRouter -> (TChan ExecutorEvent -> IO a) -> IO a
withSubscription router use =
  atomically (dupTChan router.broadcast) >>= use

selectLane :: OutputStream -> Owner -> Lane
selectLane = \case
  Stdout -> (.out)
  Stderr -> (.err)

selectHandle :: OutputStream -> Stdio -> IO.Handle
selectHandle = \case
  Stdout -> (.out)
  Stderr -> (.err)

-- | Append a chunk to the lane and return the lines it completed.
-- Incomplete lines are kept as bytes, since a multi-byte character may be split between two chunks.
completeLines :: Lane -> ByteString -> IO [ByteString]
completeLines lane chunk = do
  for_ lane.collected \ chunks -> atomicModifyIORef' chunks \ old -> (chunk : old, ())
  atomicModifyIORef' lane.partial \ partial -> splitLines (partial <> chunk)

-- | The remainder and the complete lines of the bytes.
splitLines :: ByteString -> (ByteString, [ByteString])
splitLines bytes = (rest, Char8.lines complete)
  where
    (complete, rest) = ByteString.breakEnd (== 10) bytes

decode :: ByteString -> Text
decode = Text.decodeUtf8With lenientDecode

publishLines :: OutputRouter -> Owner -> OutputStream -> [ByteString] -> IO ()
publishLines router owner stream =
  traverse_ \ bytes ->
    publish router (OutputEvent OutputLine {task = owner.task, stream, line = decode bytes})

-- | The owner of the current thread's output.
currentOwner :: OutputRouter -> IO Owner
currentOwner router = do
  thread <- myThreadId
  Map.findWithDefault router.unattributed thread <$> readIORef router.threads

-- | The callback for the replaced handles: runs in the writing thread.
route :: OutputRouter -> Stdio -> OutputStream -> ByteString -> IO ()
route router original stream chunk = do
  owner <- currentOwner router
  completed <- completeLines (selectLane stream owner) chunk
  publishLines router owner stream completed
  writeBytes (selectHandle stream original) chunk

-- | Replace @stdout@ and @stderr@ for the duration of the action.
withOutputRouter :: OutputRouter -> IO a -> IO a
withOutputRouter router = withStdioCallback (route router)

-- | Registers the current thread as a writer for a task while running an action.
-- This is for threads that run code on behalf of a task other than the one that started it.
newtype Attach = Attach (forall b. IO b -> IO b)

withAttached :: Attach -> IO b -> IO b
withAttached (Attach attach) = attach

attachTo :: OutputRouter -> Owner -> Attach
attachTo router owner =
  Attach \ action -> do
    thread <- myThreadId
    bracket_ (modify (Map.insert thread owner)) (modify (Map.delete thread)) action
  where
    modify f = atomicModifyIORef' router.threads \ threads -> (f threads, ())

-- | Publish the incomplete lines left at the end of a task.
flushPartial :: OutputRouter -> Owner -> OutputStream -> IO ()
flushPartial router owner stream = do
  rest <- atomicModifyIORef' (selectLane stream owner).partial \ partial -> ("", partial)
  unless (ByteString.null rest) (publishLines router owner stream [rest])

collectedText :: Lane -> IO Text
collectedText lane =
  maybe "" (decode . ByteString.concat . reverse) <$> traverse readIORef lane.collected

-- | Run the body for a task, with the current thread registered as its writer.
-- The body receives an 'Attach' for threads it hands work to.
-- Returns what the task wrote.
scopedTask :: OutputRouter -> RequestId -> (Attach -> IO a) -> IO (Captured, a)
scopedTask router requestId body = do
  owner <- newOwner (Just requestId)
  let attach = attachTo router owner
  result <- withAttached attach (body attach)
  flushPartial router owner Stdout
  flushPartial router owner Stderr
  stdout <- collectedText owner.out
  stderr <- collectedText owner.err
  pure (Captured {stdout, stderr}, result)

-- | The part of the output router that the executor's request handling needs, abstracted so that
-- the executor works unchanged when capturing is disabled.
data OutputRouting =
  OutputRouting {
    -- | Run an @Events@ stream with a source of the output events published while it runs.
    subscribe :: (STM ExecutorEvent -> IO ()) -> IO (),
    -- | Run a task for a request, returning its result with the output it wrote.
    -- The task receives an 'Attach' for threads it hands work to.
    scoped :: forall a . RequestId -> (Attach -> IO a) -> IO (Captured, a)
  }

-- | Allocate the output routing for the duration of the callback.
--
-- If the settings enable 'executorCaptureStdio', this replaces stdio for the duration of the
-- callback and routes the output of evaluations to the results and the event streams.
-- Otherwise, no output is published or captured.
withOutputRouting :: Settings -> (OutputRouting -> IO a) -> IO a
withOutputRouting settings use
  | settings.executorCaptureStdio = do
    router <- newOutputRouter
    withOutputRouter router (use (routing router))
  | otherwise = use disabled
  where
    routing router =
      OutputRouting {
        subscribe = \ consume -> withSubscription router (consume . readTChan),
        scoped = scopedTask router
      }

    disabled =
      OutputRouting {
        subscribe = \ consume -> consume retry,
        scoped = \ _ evaluate -> (emptyCaptured,) <$> evaluate (Attach id)
      }
