{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Runs the real poller, limiter, signal and store with a fake clock and a fake
-- Reddit. Time passes only while somebody waits for it.
module Siphon.FakeWorld
  ( -- * What survives a restart
    World,
    newWorld,
    wallClock,
    suspend,
    later,

    -- * Reddit
    Reply,
    play,
    Requested (..),
    requested,

    -- * Observations
    logged,
    ticks,

    -- * A running siphon
    Process (..),
    PollerEffects,
    ServerEffects,
    withProcess,
    requestFeed,
    runFor,
    afterLoading,
    whenAnnounced,
  )
where

import Control.Exception (Exception, finally, throwIO, try)
import Control.Monad (join, unless, when)
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (sortOn)
import Data.Time (NominalDiffTime, UTCTime, addUTCTime)
import Effectful
import Effectful.Dispatch.Dynamic (interpose, interpret_, passthrough)
import Effectful.Log (Log, LogLevel (LogTrace), LogMessage, runLog)
import GHC.Generics (Generic)
import Log.Backend.LogList (LogList, getLogList, newLogList, withLogListLogger)
import Siphon.Clock (Clock (..), waitWith)
import Siphon.Clock qualified as Clock
import Siphon.Gen
import Siphon.Poller
import Siphon.RateLimit
import Siphon.Reddit
import Siphon.Rule
import Siphon.Schedule
import Siphon.Signal
import Siphon.Store
import Siphon.Store.Sqlite

data World = World
  { wall :: IORef UTCTime,
    awake :: IORef NominalDiffTime,
    -- | What happens when, in awake time.
    agenda :: IORef [(NominalDiffTime, IO ())],
    reddit :: IORef Reply,
    requests :: IORef [Requested],
    messages :: LogList,
    ticked :: IORef [NominalDiffTime],
    -- | Whether the poller should not be waiting now.
    woken :: IORef Bool,
    onLoaded :: IORef (IO ()),
    onAnnounced :: IORef (IO ())
  }

-- | Given the time of the request: how long it takes, and the answer.
type Reply = UTCTime -> Job -> IO (NominalDiffTime, Response)

data Requested = Requested
  { job :: Job,
    began :: UTCTime,
    ended :: UTCTime,
    response :: Response
  }
  deriving (Show, Generic)

newWorld :: Reply -> IO World
newWorld reply =
  World
    <$> newIORef start
    <*> newIORef 1000
    <*> newIORef []
    <*> newIORef reply
    <*> newIORef []
    <*> newLogList
    <*> newIORef []
    <*> newIORef False
    <*> newIORef (pure ())
    <*> newIORef (pure ())

wallClock :: World -> IO UTCTime
wallClock = readIORef . wall

-- | The time passes, but not for a program.
suspend :: World -> NominalDiffTime -> IO ()
suspend world duration = modifyIORef' (wall world) (addUTCTime duration)

-- | Schedules an action, which must not wait itself.
later :: World -> NominalDiffTime -> IO () -> IO ()
later world delay action = do
  now <- readIORef (awake world)
  modifyIORef' (agenda world) (sortOn fst . (<> [(now + delay, action)]))

play :: World -> Reply -> IO ()
play = writeIORef . reddit

-- | Oldest first.
requested :: World -> IO [Requested]
requested world = reverse <$> readIORef (requests world)

logged :: World -> IO [LogMessage]
logged = getLogList . messages

-- | The signs of life, in awake time. Oldest first.
ticks :: World -> IO [NominalDiffTime]
ticks world = reverse <$> readIORef (ticked world)

-- | Runs once, right after the poller has loaded the states.
afterLoading :: World -> IO () -> IO ()
afterLoading = writeIORef . onLoaded

-- | Runs whenever the poller announces a round.
whenAnnounced :: World -> IO () -> IO ()
whenAnnounced = writeIORef . onAnnounced

type PollerEffects = '[RateLimit, Reddit, Signal, Store, Log, Clock, IOE]

type ServerEffects = '[Signal, Store, Clock, IOE]

data Process = Process
  { poller :: forall a. Eff PollerEffects a -> IO a,
    server :: forall a. Eff ServerEffects a -> IO a
  }

-- | Each thread has its own connection, as in the real program.
withProcess :: World -> Database -> (Process -> IO a) -> IO a
withProcess world database action = withLogListLogger (messages world) $ \logger ->
  runEff . runFakeClock world $ do
    signals <- newSignals
    let pollerStack = runLog "siphon" logger LogTrace . runStore database . hookLoading world . runSignal signals . watchSignal world . runFakeReddit world . runRateLimit
        serverStack = runStore database . runSignal signals . watchSignal world
    pollerStack $ withEffToIO unlimited $ \poller ->
      runEff . runFakeClock world . serverStack $ withEffToIO unlimited $ \server ->
        action (Process poller server)
  where
    unlimited = ConcUnlift Persistent Unlimited

-- | As the server does it.
requestFeed :: Process -> FeedKey -> IO Registration
requestFeed process key = server process $ do
  registration <- Clock.now >>= register key
  when (registration == Pending) wakePoller
  pure registration

-- | The endless loop, for a while. Then the agenda is empty.
runFor :: World -> NominalDiffTime -> Process -> IO ()
runFor world duration process = do
  later world duration (throwIO Stopped)
  either (\Stopped -> ()) id <$> try (poller process pollForever) `finally` writeIORef (agenda world) []

data Stopped = Stopped
  deriving (Show)

instance Exception Stopped

runFakeClock :: (IOE :> es) => World -> Eff (Clock : es) a -> Eff es a
runFakeClock world = interpret_ $ \case
  Now -> liftIO (wallClock world)
  TimeAwake -> liftIO (readIORef (awake world))
  SleepUntil time -> liftIO (waitWith (wallClock world) (readIORef (awake world)) (pass world (pure False)) time)

-- | Lets time pass and does what is on the agenda, until it is enough.
pass :: World -> IO Bool -> NominalDiffTime -> IO ()
pass world isEnough duration = readIORef (awake world) >>= go . (+ duration)
  where
    go end = do
      enough <- isEnough
      unless enough $ do
        next <- atomicModifyIORef' (agenda world) $ \case
          (time, action) : rest | time <= end -> (rest, Just (time, action))
          entries -> (entries, Nothing)
        case next of
          Nothing -> moveTo end
          Just (time, action) -> moveTo time >> action >> go end
    moveTo time = do
      now <- readIORef (awake world)
      when (time > now) $ do
        writeIORef (awake world) time
        modifyIORef' (wall world) (addUTCTime (time - now))

runFakeReddit :: (IOE :> es) => World -> Eff (Reddit : es) a -> Eff es a
runFakeReddit world = interpret_ $ \(Fetch job) -> liftIO $ do
  began <- wallClock world
  reply <- readIORef (reddit world)
  (duration, response) <- reply began job
  pass world (pure False) duration
  ended <- wallClock world
  modifyIORef' (requests world) (Requested job began ended response :)
  pure response

hookLoading :: (IOE :> es, Store :> es) => World -> Eff es a -> Eff es a
hookLoading world = interpose $ \env operation -> case operation of
  LoadStates -> do
    states <- passthrough env operation
    liftIO (join (atomicModifyIORef' (onLoaded world) (pure (),)))
    pure states
  _ -> passthrough env operation

-- | A thread that waits for two things at once needs a clock that moves by
-- itself. So this lets the time pass before the real wait, which then has to end
-- at once. If it does not notice a wake-up, it waits on, which takes fake time.
watchSignal :: (IOE :> es, Signal :> es) => World -> Eff es a -> Eff es a
watchSignal world = interpose $ \env operation -> do
  case operation of
    AwaitWake time -> liftIO $ do
      let isWoken = readIORef (woken world)
          now =
            isWoken >>= \case
              True -> pure time
              False -> wallClock world
      waitWith now (readIORef (awake world)) (pass world isWoken) time
      writeIORef (woken world) False
    WakePoller -> liftIO (writeIORef (woken world) True)
    AnnounceRound -> liftIO (join (readIORef (onAnnounced world)))
    Tick -> liftIO (readIORef (awake world) >>= \time -> modifyIORef' (ticked world) (time :))
    _ -> pure ()
  passthrough env operation
