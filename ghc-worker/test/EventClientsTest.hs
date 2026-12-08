module EventClientsTest where

import Control.Concurrent.STM (atomically)
import Control.Exception (ErrorCall (..), throwIO, try)
import Control.Monad (replicateM)
import Control.Monad.IO.Class (liftIO)
import Data.Foldable (for_)
import qualified Data.Text as Text
import GhcWorker.EventClients (
  EventClient,
  EventClients,
  clientCount,
  newEventClients,
  nextEvent,
  publishEvent,
  withEventClient,
  )
import Hedgehog ((===))
import Test.Run (unitTest)
import Test.Tasty (TestTree, testGroup)
import Types.Api (Event (..))

-- | A distinguishable event, the @n@-th published.
event :: Int -> Event
event n =
  LogMessage {category = "test", level = "info", message = Text.pack (show n), time = 0}

publish :: EventClients -> [Int] -> IO ()
publish clients ns =
  for_ ns \ n -> atomically (publishEvent clients (event n))

next :: EventClient -> Int -> IO [Event]
next client n =
  replicateM n (atomically (nextEvent client))

test_noClient :: TestTree
test_noClient =
  unitTest "publishing with no client keeps nothing" do
    clients <- liftIO (newEventClients 4)
    liftIO (publish clients [1 .. 10])
    count <- liftIO (atomically (clientCount clients))
    count === 0

test_keepingUp :: TestTree
test_keepingUp =
  unitTest "a client that keeps up gets every event, in order" do
    clients <- liftIO (newEventClients 4)
    received <- liftIO $ withEventClient clients \ client ->
      concat <$> for ([[1, 2, 3], [4, 5], [6, 7, 8]] :: [[Int]]) \ batch -> do
        publish clients batch
        next client (length batch)
    received === fmap event [1 .. 8]
  where
    for = flip traverse

-- | A queue of 4, and a client that stops reading after the first events, then reads again.
test_stalled :: TestTree
test_stalled =
  unitTest
    "a stalled client keeps at most its capacity, and gets the events published after it read again"
    do
      clients <- liftIO (newEventClients 4)
      received <- liftIO $ withEventClient clients \ client -> do
        publish clients [1 .. 7]
        drained <- next client 4
        publish clients [8]
        after <- next client 1
        pure (drained ++ after)
      received === fmap event ([1 .. 4] ++ [8])

test_capacityOne :: TestTree
test_capacityOne =
  unitTest "a queue of one keeps the first event, and takes new ones once it is read" do
    clients <- liftIO (newEventClients 1)
    received <- liftIO $ withEventClient clients \ client -> do
      publish clients [1, 2]
      drained <- next client 1
      publish clients [3]
      after <- next client 1
      pure (drained ++ after)
    received === fmap event [1, 3]

test_independent :: TestTree
test_independent =
  unitTest "a stalled client does not cost a client that keeps up any event" do
    clients <- liftIO (newEventClients 2)
    (fast, slow) <- liftIO $ withEventClient clients \ slowClient ->
      withEventClient clients \ fastClient -> do
        fast <- concat <$>
          traverse (\ n -> publish clients [n] >> next fastClient 1) ([1 .. 5] :: [Int])
        slow <- next slowClient 2
        pure (fast, slow)
    fast === fmap event [1 .. 5]
    slow === fmap event [1, 2]

test_unsubscribe :: TestTree
test_unsubscribe =
  unitTest "a client is unsubscribed when its stream ends, by an exception too" do
    clients <- liftIO (newEventClients 4)
    during <- liftIO $ withEventClient clients \ _ -> atomically (clientCount clients)
    after <- liftIO (atomically (clientCount clients))
    failed <- liftIO $ try @ErrorCall $
      withEventClient clients \ _ -> throwIO (ErrorCall "stream closed")
    afterFailure <- liftIO (atomically (clientCount clients))
    during === 1
    after === 0
    either (const True) (const False) failed === True
    afterFailure === 0

test_eventClients :: TestTree
test_eventClients =
  testGroup "event clients" [
    test_noClient,
    test_keepingUp,
    test_stalled,
    test_capacityOne,
    test_independent,
    test_unsubscribe
  ]
