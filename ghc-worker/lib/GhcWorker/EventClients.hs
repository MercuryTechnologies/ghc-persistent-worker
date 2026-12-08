-- | The clients of the @Events@ stream, each with a bounded queue of its own.
--
-- Publishing never waits for a client: when a client's queue is full, the event is dropped for
-- that client alone. The stream is best-effort instrumentation, so a client that reads too slowly
-- misses events rather than making the worker keep them: the events kept for clients are at most
-- 'capacity' per client, however slowly a client reads.
module GhcWorker.EventClients (
  EventClient,
  EventClients (capacity),
  newEventClients,
  defaultEventQueueCapacity,
  publishEvent,
  withEventClient,
  nextEvent,
  clientCount,
) where

import Control.Concurrent.STM (
  STM,
  TBQueue,
  TVar,
  atomically,
  isFullTBQueue,
  modifyTVar',
  newTBQueue,
  newTVarIO,
  readTBQueue,
  readTVar,
  stateTVar,
  writeTBQueue,
  )
import Control.Exception (bracket)
import Control.Monad (unless)
import Data.Foldable (for_)
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IntMap
import Numeric.Natural (Natural)
import Types.Api (Event)

-- | One client of the @Events@ stream: the events published since it last read, at most
-- 'capacity' of them.
newtype EventClient =
  EventClient (TBQueue Event)

-- | The clients of the @Events@ stream, by an id given when each subscribes.
data EventClients =
  EventClients {
    -- | The most events kept for one client.
    capacity :: Natural,
    clients :: TVar (IntMap EventClient),
    nextId :: TVar Int
  }

-- | About 1.7 MB per client, at 170 bytes for an event the size of a log message.
defaultEventQueueCapacity :: Natural
defaultEventQueueCapacity =
  10000

-- | A capacity below 1 is taken as 1.
newEventClients :: Natural -> IO EventClients
newEventClients requested = do
  clients <- newTVarIO IntMap.empty
  nextId <- newTVarIO 0
  pure EventClients {capacity = max 1 requested, clients, nextId}

-- | Give the event to every client whose queue has room, and drop it for the others.
-- With no client, nothing happens.
publishEvent :: EventClients -> Event -> STM ()
publishEvent EventClients {clients} event = do
  current <- readTVar clients
  for_ current \ (EventClient queue) -> do
    full <- isFullTBQueue queue
    unless full (writeTBQueue queue event)

-- | Subscribe a client for the duration of the action, and unsubscribe it when the action ends,
-- however it ends.
withEventClient :: EventClients -> (EventClient -> IO a) -> IO a
withEventClient EventClients {capacity, clients, nextId} use =
  bracket subscribe unsubscribe (use . snd)
  where
    subscribe = atomically do
      clientId <- stateTVar nextId \ i -> (i, i + 1)
      client <- EventClient <$> newTBQueue capacity
      modifyTVar' clients (IntMap.insert clientId client)
      pure (clientId, client)

    unsubscribe (clientId, _) =
      atomically (modifyTVar' clients (IntMap.delete clientId))

-- | The oldest event in the client's queue, waiting for one if there is none.
nextEvent :: EventClient -> STM Event
nextEvent (EventClient queue) =
  readTBQueue queue

-- | The number of subscribed clients.
clientCount :: EventClients -> STM Int
clientCount EventClients {clients} =
  IntMap.size <$> readTVar clients
