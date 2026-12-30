module Siphon.ClockTest (tests) where

import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Time (NominalDiffTime, addUTCTime)
import Effectful (runEff)
import Siphon.Clock
import Siphon.Gen
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "Clock"
    [ testCase "sleeps until the time, not shorter" $ do
        (wanted, woken) <- runEff . runClock $ do
          wanted <- addUTCTime 0.02 <$> now
          sleepUntil wanted
          (,) wanted <$> now
        assertBool (show (wanted, woken)) (woken >= wanted),
      testCase "does not sleep if the time has passed" $ do
        woken <- timeout 1_000_000 . runEff . runClock $ sleepUntil . addUTCTime (-3600) =<< now
        woken @?= Just (),
      testCase "notices within a minute that it was suspended" $
        pausesFor 3600 30 (hours 8) >>= (@?= [60]),
      testCase "a clock that is set back does not make it longer" $
        pausesFor 90 30 (hours (-3)) >>= (@?= [60, 31]),
      testCase "the time awake is in seconds" $ do
        awake <- runEff . runClock $ do
          begin <- timeAwake
          now >>= sleepUntil . addUTCTime 0.02
          subtract begin <$> timeAwake
        assertBool (show awake) (awake >= 0.019 && awake < 10)
    ]

-- | How a wait of this length goes on if the clock changes some time after its
-- beginning.
pausesFor :: NominalDiffTime -> NominalDiffTime -> NominalDiffTime -> IO [NominalDiffTime]
pausesFor duration moment change = do
  awake <- newIORef 0
  pauses <- newIORef []
  let wall = (\time -> addUTCTime (time + if time > moment then change else 0) start) <$> readIORef awake
      pause time = modifyIORef' awake (+ time) >> modifyIORef' pauses (<> [time])
  waitWith wall (readIORef awake) pause (addUTCTime duration start)
  readIORef pauses
