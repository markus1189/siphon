{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}

module Siphon.Poller
  ( pollForever,
    pollDue,
    Troubles,
    noTroubles,
  )
where

import Control.Lens (view, (^.))
import Control.Monad (when)
import Data.Foldable (for_)
import Data.Generics.Labels ()
import Data.Maybe (listToMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime, UTCTime, addUTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import Effectful
import Effectful.Log (Log, LogLevel (LogAttention, LogInfo, LogTrace), logMessage, object)
import Numeric (showFFloat)
import Siphon.Clock (Clock)
import Siphon.Clock qualified as Clock
import Siphon.RateLimit
import Siphon.Schedule
import Siphon.Signal
import Siphon.Store (Store)
import Siphon.Store qualified as Store
import Siphon.Types

-- | Problems that are not about one source, since the last good round.
newtype Troubles = Troubles [RedditError]
  deriving (Show, Eq)

noTroubles :: Troubles
noTroubles = Troubles []

-- | Only an exception ends it.
pollForever :: (RateLimit :> es, Store :> es, Clock :> es, Signal :> es, Log :> es) => Eff es a
pollForever = go noTroubles
  where
    go troubles = do
      (new, wakeUp) <- pollDue troubles
      awaitWake wakeUp
      go new

-- | Runs what is due until nothing is left or the limits allow no more. Returns
-- when to look again, at most a minute later.
pollDue :: (RateLimit :> es, Store :> es, Clock :> es, Signal :> es, Log :> es) => Troubles -> Eff es (Troubles, UTCTime)
pollDue troubles = do
  tick
  states <- Store.loadStates
  now <- Clock.now
  case listToMaybe [(job, state) | job@(Job _ source _) <- due now states, state <- states, state ^. #source == source] of
    Nothing -> pure (troubles, nextMinute now)
    Just (job, state) -> do
      -- Before the request: if a row cannot be read, every restart would send
      -- another one for nothing.
      known <- Store.loadKnown state
      begin <- Clock.timeAwake
      answer <- requestPatiently (if isOutage troubles then [] else [1, 2, 4]) job
      case answer of
        -- The other jobs are not more urgent, so they would have to wait too.
        Postponed time -> pure (troubles, min time (nextMinute now))
        Answered response -> do
          duration <- subtract begin <$> Clock.timeAwake
          -- The time before the request: if the laptop sleeps during it, the gap
          -- in the results must still show.
          let result = absorb now known job (response ^. #result)
          Store.save result duration
          announceRound
          logRound troubles result duration (view #remaining <$> response ^. #budget)
          for_ (response ^. #result) $ logSkipped job
          pollDue (updateTroubles result troubles)

nextMinute :: UTCTime -> UTCTime
nextMinute now = posixSecondsToUTCTime (fromInteger (60 * (floor (utcTimeToPOSIXSeconds now / 60) + 1)))

-- | Repeats the request after each of the pauses while Reddit is unavailable.
requestPatiently :: (RateLimit :> es, Clock :> es, Signal :> es) => [NominalDiffTime] -> Job -> Eff es Answer
requestPatiently pauses job = do
  tick
  answer <- request job
  case (answer, pauses) of
    (Answered response, pause : later) | Left (Unavailable _) <- response ^. #result -> do
      Clock.now >>= Clock.sleepUntil . addUTCTime pause
      repeated <- requestPatiently later job
      pure $ case repeated of
        Postponed _ -> answer
        Answered _ -> repeated
    _ -> pure answer

-- | With four timeouts for each source, a round over all of them would take
-- hours.
isOutage :: Troubles -> Bool
isOutage (Troubles known) = Unavailable "" `elem` known

updateTroubles :: RoundResult -> Troubles -> Troubles
updateTroubles result (Troubles known) = case problemOf result of
  Nothing -> noTroubles
  Just problem -> Troubles ([trouble | Just trouble <- [sharedTrouble problem], trouble `notElem` known] <> known)

-- | Without the message, which can change during an outage.
sharedTrouble :: Problem -> Maybe RedditError
sharedTrouble problem = case problem of
  Refused Unauthorized -> Just Unauthorized
  Refused RateLimited -> Just RateLimited
  Refused (Unavailable _) -> Just (Unavailable "")
  Refused Missing -> Nothing
  Refused Private -> Nothing
  Undecodable _ _ -> Nothing

problemOf :: RoundResult -> Maybe Problem
problemOf result = view #problem <$> result ^. #poll . #failure

-- | An outage stands out once. Its other rounds are only there for debugging, or
-- they would flood the journal.
logRound :: (Log :> es) => Troubles -> RoundResult -> NominalDiffTime -> Maybe Int -> Eff es ()
logRound (Troubles known) result duration left = case problemOf result of
  Nothing -> logLine LogInfo (counted <> " in " <> seconds <> budget)
  Just problem
    | maybe False (`elem` known) (sharedTrouble problem) -> logLine LogTrace (failed problem)
    | otherwise -> logLine LogAttention (failed problem)
  where
    logLine level = logText level (result ^. #job)
    counted = case Set.size (newPosts result) of
      1 -> "1 new post"
      n -> showText n <> " new posts"
    failed problem = "failed after " <> seconds <> budget <> ": " <> describeProblem problem
    seconds = Text.pack (showFFloat (Just 1) (realToFrac duration :: Double) " s")
    budget = maybe "" (\n -> ", " <> showText n <> " requests left") left

logSkipped :: (Log :> es) => Job -> Page -> Eff es ()
logSkipped job page = do
  for_ (take most (page ^. #skipped)) $ \err ->
    logText LogInfo job ("skipped post " <> maybe "without an ID" (\(PostId post) -> post) (err ^. #postId) <> ": " <> err ^. #reason)
  when (count > most) $ logText LogInfo job ("skipped " <> showText (count - most) <> " more posts")
  where
    most = 5
    count = length (page ^. #skipped)

logText :: (Log :> es) => LogLevel -> Job -> Text -> Eff es ()
logText level (Job _ source listing) text =
  logMessage level (sourceName source <> ", " <> listingName listing <> ": " <> text) (object [])

showText :: (Show a) => a -> Text
showText = Text.pack . show
