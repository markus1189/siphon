module Siphon.ClockTest (tests) where

import Data.Time (addUTCTime)
import Effectful (runEff)
import Siphon.Clock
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
        woken @?= Just ()
    ]
