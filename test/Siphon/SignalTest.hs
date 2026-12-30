{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Siphon.SignalTest (tests) where

import Control.Concurrent (getNumCapabilities, setNumCapabilities, threadDelay)
import Control.Concurrent.Async (concurrently, forConcurrently, race)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (bracket_)
import Control.Monad (forever, when)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Text qualified as Text
import Data.Time (UTCTime, addUTCTime, diffUTCTime)
import Data.Void (absurd)
import Effectful
import Effectful.Dispatch.Dynamic (interpret_)
import Effectful.Log (runNoLog)
import Siphon.Clock
import Siphon.Gen hiding (save)
import Siphon.Poller
import Siphon.RateLimit
import Siphon.Reddit
import Siphon.Rule
import Siphon.Signal
import Siphon.Store
import Siphon.Store.Sqlite
import Siphon.TempDatabase
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertFailure, testCase, (@?=))

-- | In all of these, a lost signal means that somebody waits forever.
tests :: TestTree
tests =
  testGroup
    "Signal"
    [ testCase "server and poller do not miss each other" $
        inParallel . withDatabase $ \_ database -> do
          time <- newIORef start
          signals <- run time newSignals
          let poller = run time . runNoLog . runStore database . runSignal signals . runGoodReddit . runRateLimit $ pollForever
              server :: Int -> IO [Maybe ()]
              server n = run time . runStore database . runSignal signals $ traverse (firstRequest . feed n) [1 .. 25]
          served <- either absurd id <$> inTime (race poller (forConcurrently [1 .. 4] server))
          served @?= replicate 4 (replicate 25 (Just ())),
      testCase "a round that ends while the server looks is not missed" $ do
        time <- newIORef start
        signals <- run time newSignals
        (looking, announced) <- (,) <$> newEmptyMVar <*> newEmptyMVar
        looks <- newIORef (0 :: Int)
        let look = liftIO $ do
              count <- atomicModifyIORef' looks (\n -> (n + 1, n + 1))
              if count == 1
                then putMVar looking () >> takeMVar announced >> pure Nothing
                else pure (Just count)
            poller = liftIO (takeMVar looking) >> announceRound >> liftIO (putMVar announced ())
        (result, ()) <- inTime (concurrently (run time (runSignal signals (awaitRounds never look))) (run time (runSignal signals poller)))
        result @?= Just 2,
      testCase "a wake-up before the wait is kept" . withSignals $ do
        wakePoller
        awaitWake never,
      testCase "but only for one wait" . withSignals $ do
        wakePoller
        wakePoller
        awaitWake never
        before <- now
        awaitWake (addUTCTime 1 before)
        after <- now
        liftIO (diffUTCTime after before @?= 1),
      testCase "the server does not wait longer than it wants to" . withSignals $ do
        deadline <- addUTCTime 1 <$> now
        result <- awaitRounds deadline (pure (Nothing :: Maybe ()))
        after <- now
        liftIO ((result, after) @?= (Nothing, deadline))
    ]
  where
    never = addUTCTime (days 1) start
    feed :: Int -> Int -> FeedKey
    -- Two feeds for each source.
    feed n number = FeedKey (sub ("s" <> showText n <> "_" <> showText (number `div` 2))) (percent (fromIntegral number))
    showText = Text.pack . show

-- | As the server does it.
firstRequest :: (Store :> es, Signal :> es, Clock :> es) => FeedKey -> Eff es (Maybe ())
firstRequest key = do
  time <- now
  registration <- register key time
  when (registration == Pending) wakePoller
  awaitRounds (addUTCTime (days 1) time) $
    register key time >>= \case
      Pending -> pure Nothing
      Ready -> pure (Just ())

withSignals :: Eff '[Signal, Clock, IOE] () -> Assertion
withSignals action = do
  time <- newIORef start
  inTime (run time (newSignals >>= \signals -> runSignal signals action))

run :: IORef UTCTime -> Eff '[Clock, IOE] a -> IO a
run time = runEff . runImpatientClock time

inParallel :: IO a -> IO a
inParallel action = getNumCapabilities >>= \before -> bracket_ (setNumCapabilities 4) (setNumCapabilities before) action

inTime :: IO a -> IO a
inTime action = timeout 20_000_000 action >>= maybe (assertFailure "somebody still waits") pure

-- | Skips the short waits of the limiter. A longer one never ends.
runImpatientClock :: (IOE :> es) => IORef UTCTime -> Eff (Clock : es) a -> Eff es a
runImpatientClock ref = interpret_ $ \case
  Now -> liftIO (readIORef ref)
  TimeAwake -> liftIO (flip diffUTCTime start <$> readIORef ref)
  SleepUntil time -> liftIO $ do
    isShort <- atomicModifyIORef' ref (\before -> if diffUTCTime time before <= 1 then (max before time, True) else (before, False))
    if isShort then pure () else forever (threadDelay 1_000_000)

runGoodReddit :: Eff (Reddit : es) a -> Eff es a
runGoodReddit = interpret_ $ \(Fetch _) -> pure Response {result = Right (pageOf [samplePost "a"]), budget = Nothing}
