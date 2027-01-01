{-# LANGUAGE DataKinds #-}

module Siphon.Feeds
  ( openFeed,
    defaultPatience,
  )
where

import Control.Monad (void, when)
import Data.Time (NominalDiffTime, addUTCTime)
import Effectful
import Siphon.Clock (Clock)
import Siphon.Clock qualified as Clock
import Siphon.Rule
import Siphon.Schedule (isComing)
import Siphon.Signal
import Siphon.Store

-- | How long a feed's first request waits for the posts.
defaultPatience :: NominalDiffTime
defaultPatience = 10

-- | Adds the feed if it is unknown, and then waits for its posts.
openFeed :: (Store :> es, Clock :> es, Signal :> es) => NominalDiffTime -> FeedKey -> Eff es [Qualified]
openFeed patience key = do
  begin <- Clock.now
  registration <- register key begin
  when (registration == Pending) $ do
    wakePoller
    void . awaitRounds (addUTCTime patience begin) $ do
      coming <- isComing <$> Clock.now <*> loadBudget <*> loadStates <*> pure key
      pure (if coming then Nothing else Just ())
  Clock.now >>= readFeed key
