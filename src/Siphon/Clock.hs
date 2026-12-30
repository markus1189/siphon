{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TypeFamilies #-}

module Siphon.Clock
  ( Clock (..),
    now,
    sleepUntil,
    runClock,
  )
where

import Control.Concurrent (threadDelay)
import Data.Time (UTCTime, diffUTCTime, getCurrentTime)
import Effectful
import Effectful.Dispatch.Dynamic (interpret_, send)

data Clock :: Effect where
  Now :: Clock m UTCTime
  SleepUntil :: UTCTime -> Clock m ()

type instance DispatchOf Clock = Dynamic

now :: (Clock :> es) => Eff es UTCTime
now = send Now

-- | Returns at once if the time has passed.
sleepUntil :: (Clock :> es) => UTCTime -> Eff es ()
sleepUntil = send . SleepUntil

runClock :: (IOE :> es) => Eff (Clock : es) a -> Eff es a
runClock = interpret_ $ \case
  Now -> liftIO getCurrentTime
  SleepUntil time -> liftIO (waitFor time)

-- | Looks at the clock at least once a minute: 'threadDelay' does not count the
-- time a laptop is asleep, and the clock can be set.
waitFor :: UTCTime -> IO ()
waitFor time = do
  left <- diffUTCTime time <$> getCurrentTime
  if left <= 0
    then pure ()
    else threadDelay (ceiling (min 60 left * 1000000)) >> waitFor time
