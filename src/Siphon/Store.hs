{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE TypeFamilies #-}

module Siphon.Store
  ( Store (..),
    Registration (..),
    register,
    loadStates,
    loadKnown,
    save,
    readFeed,
    History (..),
    readHistory,
    loadBudget,
    saveBudget,
  )
where

import Data.Time (NominalDiffTime, UTCTime)
import Effectful (Dispatch (Dynamic), DispatchOf, Eff, Effect, (:>))
import Effectful.Dispatch.Dynamic (send)
import GHC.Generics (Generic)
import Siphon.Rule
import Siphon.Schedule
import Siphon.Types

data Store :: Effect where
  Register :: FeedKey -> UTCTime -> Store m Registration
  LoadStates :: Store m [SourceState ()]
  LoadKnown :: SourceState () -> Store m (SourceState Known)
  Save :: RoundResult -> NominalDiffTime -> Store m ()
  ReadFeed :: FeedKey -> UTCTime -> Store m [Qualified]
  ReadHistory :: Source -> UTCTime -> Store m (Maybe History)
  LoadBudget :: Store m (Maybe Budget)
  SaveBudget :: Budget -> Store m ()

type instance DispatchOf Store = Dynamic

data Registration
  = -- | The feed's first round is still to come, so it is empty.
    Pending
  | Ready
  deriving (Show, Eq)

-- | Notes that a feed was requested, and adds it if it is unknown.
register :: (Store :> es) => FeedKey -> UTCTime -> Eff es Registration
register key now = send (Register key now)

-- | Every source with a feed, also those that nobody requests any more.
loadStates :: (Store :> es) => Eff es [SourceState ()]
loadStates = send LoadStates

-- | Adds the posts that have passed. Only 'save' changes them.
loadKnown :: (Store :> es) => SourceState () -> Eff es (SourceState Known)
loadKnown = send . LoadKnown

-- | With how long the round took. Also deletes what is no longer needed.
save :: (Store :> es) => RoundResult -> NominalDiffTime -> Eff es ()
save result duration = send (Save result duration)

-- | What the feed shows at this time, the post that qualified last first.
readFeed :: (Store :> es) => FeedKey -> UTCTime -> Eff es [Qualified]
readFeed key now = send (ReadFeed key now)

-- | What polling has left behind about a source, whether or not it passed.
data History = History
  { average :: Maybe Average,
    -- | When its first feed was added.
    since :: UTCTime,
    -- | The last successful 'Hot'.
    hotAt :: Maybe UTCTime,
    -- | With their scores when last seen. Those of that 'Hot'.
    hot :: [Post],
    -- | Created in the last 7 days.
    recent :: [Post]
  }
  deriving (Show, Eq, Generic)

-- | Nothing for a source without a feed. Unlike 'register', this is no request
-- that keeps the source polled.
readHistory :: (Store :> es) => Source -> UTCTime -> Eff es (Maybe History)
readHistory source now = send (ReadHistory source now)

loadBudget :: (Store :> es) => Eff es (Maybe Budget)
loadBudget = send LoadBudget

saveBudget :: (Store :> es) => Budget -> Eff es ()
saveBudget = send . SaveBudget
