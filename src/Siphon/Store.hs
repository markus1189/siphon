{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}

module Siphon.Store
  ( Store (..),
    Registration (..),
    register,
    loadStates,
    loadKnown,
    save,
    readFeed,
    loadBudget,
    saveBudget,
  )
where

import Data.Time (NominalDiffTime, UTCTime)
import Effectful (Dispatch (Dynamic), DispatchOf, Eff, Effect, (:>))
import Effectful.Dispatch.Dynamic (send)
import Siphon.Rule
import Siphon.Schedule

data Store :: Effect where
  Register :: FeedKey -> UTCTime -> Store m Registration
  LoadStates :: Store m [SourceState ()]
  LoadKnown :: SourceState () -> Store m (SourceState Known)
  Save :: RoundResult -> NominalDiffTime -> Store m ()
  ReadFeed :: FeedKey -> UTCTime -> Store m [Qualified]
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

loadBudget :: (Store :> es) => Eff es (Maybe Budget)
loadBudget = send LoadBudget

saveBudget :: (Store :> es) => Budget -> Eff es ()
saveBudget = send . SaveBudget
