{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TypeFamilies #-}

-- | What the server and the poller tell each other.
module Siphon.Signal
  ( Signal (..),

    -- * For the server
    wakePoller,
    awaitRounds,
    sinceLastTick,

    -- * For the poller
    awaitWake,
    announceRound,
    tick,

    -- * Interpreter
    Signals,
    newSignals,
    runSignal,
  )
where

import Control.Monad (unless)
import Data.Either (isRight)
import Data.Time (NominalDiffTime, UTCTime)
import Effectful
import Effectful.Concurrent.Async (race, race_)
import Effectful.Concurrent.STM
import Effectful.Dispatch.Dynamic (reinterpret_, send)
import Siphon.Clock (Clock)
import Siphon.Clock qualified as Clock
import Siphon.Health (SinceLastTick (SinceLastTick))

data Signal :: Effect where
  WakePoller :: Signal m ()
  AwaitWake :: UTCTime -> Signal m ()
  AnnounceRound :: Signal m ()
  CountRounds :: Signal m Int
  AwaitRoundAfter :: Int -> UTCTime -> Signal m Bool
  Tick :: Signal m ()
  SinceTick :: Signal m SinceLastTick

type instance DispatchOf Signal = Dynamic

-- | To be called after the change that the poller shall see is saved.
wakePoller :: (Signal :> es) => Eff es ()
wakePoller = send WakePoller

-- | Until the time, or until 'wakePoller' was called since this last returned.
awaitWake :: (Signal :> es) => UTCTime -> Eff es ()
awaitWake = send . AwaitWake

-- | To be called after a round is saved, whatever its source.
announceRound :: (Signal :> es) => Eff es ()
announceRound = send AnnounceRound

-- | Looks again after every round, until there is a result or the time has
-- passed. No round is missed, also not one that ends while it is looking.
awaitRounds :: (Signal :> es) => UTCTime -> Eff es (Maybe a) -> Eff es (Maybe a)
awaitRounds deadline look = do
  seen <- send CountRounds
  look >>= \case
    Just result -> pure (Just result)
    Nothing -> do
      isNew <- send (AwaitRoundAfter seen deadline)
      if isNew then awaitRounds deadline look else pure Nothing

-- | The poller's sign of life.
tick :: (Signal :> es) => Eff es ()
tick = send Tick

-- | Before the first one, since 'newSignals'.
sinceLastTick :: (Signal :> es) => Eff es SinceLastTick
sinceLastTick = send SinceTick

data Signals = Signals
  { wakeRequested :: TVar Bool,
    roundCount :: TVar Int,
    -- | In 'Clock.timeAwake'.
    lastTick :: TVar NominalDiffTime
  }

newSignals :: (IOE :> es, Clock :> es) => Eff es Signals
newSignals = do
  awake <- Clock.timeAwake
  runConcurrent (Signals <$> newTVarIO False <*> newTVarIO 0 <*> newTVarIO awake)

-- | All threads need the same 'Signals'.
runSignal :: (IOE :> es, Clock :> es) => Signals -> Eff (Signal : es) a -> Eff es a
runSignal signals = reinterpret_ runConcurrent $ \case
  WakePoller -> atomically (writeTVar (wakeRequested signals) True)
  AwaitWake time -> do
    -- Not only for speed: it is certain to return before any time passes.
    alreadyAwake <- atomically (swapTVar (wakeRequested signals) False)
    unless alreadyAwake $
      race_ (Clock.sleepUntil time) (atomically (readTVar (wakeRequested signals) >>= check >> writeTVar (wakeRequested signals) False))
  AnnounceRound -> atomically (modifyTVar' (roundCount signals) (+ 1))
  CountRounds -> readTVarIO (roundCount signals)
  AwaitRoundAfter seen time ->
    isRight <$> race (Clock.sleepUntil time) (atomically (readTVar (roundCount signals) >>= check . (> seen)))
  Tick -> Clock.timeAwake >>= atomically . writeTVar (lastTick signals)
  SinceTick -> do
    -- Read before the clock, or a tick in between would lie in the future.
    ticked <- readTVarIO (lastTick signals)
    SinceLastTick . subtract ticked <$> Clock.timeAwake
