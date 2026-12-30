{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TypeFamilies #-}

module Siphon.Clock
  ( Clock (..),
    now,
    timeAwake,
    sleepUntil,
    runClock,
    waitWith,
  )
where

import Control.Concurrent (threadDelay)
import Data.Time (NominalDiffTime, UTCTime, diffUTCTime, getCurrentTime)
import Effectful
import Effectful.Dispatch.Dynamic (interpret_, send)
import GHC.Clock (getMonotonicTimeNSec)

data Clock :: Effect where
  Now :: Clock m UTCTime
  TimeAwake :: Clock m NominalDiffTime
  SleepUntil :: UTCTime -> Clock m ()

type instance DispatchOf Clock = Dynamic

now :: (Clock :> es) => Eff es UTCTime
now = send Now

-- | Since some fixed point in the past. Stands still during suspend and does not
-- change when the clock is set.
timeAwake :: (Clock :> es) => Eff es NominalDiffTime
timeAwake = send TimeAwake

-- | Returns at once if the time has passed. If the clock is set back meanwhile,
-- this does not take longer than it would have otherwise.
sleepUntil :: (Clock :> es) => UTCTime -> Eff es ()
sleepUntil = send . SleepUntil

runClock :: (IOE :> es) => Eff (Clock : es) a -> Eff es a
runClock = interpret_ $ \case
  Now -> liftIO getCurrentTime
  TimeAwake -> liftIO getTimeAwake
  SleepUntil time -> liftIO (waitWith getCurrentTime getTimeAwake (threadDelay . ceiling . (* 1000000)) time)

-- | GHC reads @CLOCK_MONOTONIC@, which on Linux leaves out suspend.
getTimeAwake :: IO NominalDiffTime
getTimeAwake = (/ 1000000000) . fromIntegral <$> getMonotonicTimeNSec

-- | Given the two clocks and a way to pause. Looks at the clock at least once a
-- minute: 'threadDelay' does not count the time a laptop is asleep.
waitWith :: (Monad m) => m UTCTime -> m NominalDiffTime -> (NominalDiffTime -> m ()) -> UTCTime -> m ()
waitWith getNow getAwake pause time = do
  begin <- getAwake
  expected <- untilTime
  let go = do
        left <- untilTime
        elapsed <- subtract begin <$> getAwake
        -- The second is for clocks that do not run at exactly the same speed.
        let longest = expected + 1 - elapsed
        if left <= 0 || longest <= 0
          then pure ()
          else pause (minimum [60, left, longest]) >> go
  go
  where
    untilTime = diffUTCTime time <$> getNow
