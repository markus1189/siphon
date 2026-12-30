{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE TypeFamilies #-}

-- | The only way to Reddit for the poller: it has this effect instead of
-- 'Reddit', so no request can bypass the limits.
module Siphon.RateLimit
  ( RateLimit (..),
    request,
    Answer (..),
    runRateLimit,
  )
where

import Control.Applicative ((<|>))
import Control.Lens ((^.))
import Data.Foldable (traverse_)
import Data.Generics.Labels ()
import Data.Time (UTCTime, addUTCTime)
import Effectful
import Effectful.Dispatch.Dynamic (reinterpret_, send)
import Effectful.State.Static.Shared (evalState, stateM)
import Siphon.Clock (Clock)
import Siphon.Clock qualified as Clock
import Siphon.Reddit (Reddit, Response, fetch)
import Siphon.Schedule (Budget, Decision (Go, WaitUntil), Job (Job), admit)
import Siphon.Store (Store, loadBudget, saveBudget)

data RateLimit :: Effect where
  Request :: Job -> RateLimit m Answer

type instance DispatchOf RateLimit = Dynamic

-- | Waits for the minimum gap, but not for the budget: meanwhile a more urgent
-- job could come in.
request :: (RateLimit :> es) => Job -> Eff es Answer
request = send . Request

data Answer
  = Answered Response
  | -- | Nothing was sent. The budget does not allow this job before then.
    Postponed UTCTime
  deriving (Show, Eq)

-- | The last budget that Reddit sent, and when the last request started.
data Limits = Limits (Maybe Budget) UTCTime

runRateLimit :: (Reddit :> es, Store :> es, Clock :> es) => Eff (RateLimit : es) a -> Eff es a
runRateLimit action = do
  -- As if a request had just started, because one could have before a restart.
  limits <- Limits <$> loadBudget <*> Clock.now
  reinterpret_ (evalState limits) (\(Request job) -> stateM (limited job)) action

limited :: (Reddit :> es, Store :> es, Clock :> es) => Job -> Limits -> Eff es (Answer, Limits)
limited job@(Job priority _ _) limits@(Limits budget lastStart) = do
  now <- Clock.now
  case maybe Go (\known -> admit now known priority) budget of
    WaitUntil time -> pure (Postponed time, limits)
    Go -> do
      -- The last start is in the future if the clock was set back.
      Clock.sleepUntil (addUTCTime 1 (min now lastStart))
      start <- Clock.now
      response <- fetch job
      -- At once, so that not even a crash can lose a pause.
      traverse_ saveBudget (response ^. #budget)
      pure (Answered response, Limits (response ^. #budget <|> budget) start)
