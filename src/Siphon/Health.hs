{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}

module Siphon.Health
  ( LastTick (..),
    Health (..),
    assess,
  )
where

import Control.Lens ((^.))
import Data.Generics.Labels ()
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Map.Strict qualified as Map
import Data.Maybe (maybeToList)
import Data.Ord (Down (Down))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime, diffUTCTime)
import Siphon.Schedule
import Siphon.Types

-- | When the poller last showed that it is alive. It has to do so before every
-- request too: a round over all sources, or a pause until the budget's reset,
-- can take longer than the 10 minutes 'assess' allows.
newtype LastTick = LastTick UTCTime
  deriving (Show, Eq)

data Health
  = Healthy
  | -- | The reasons, one line each.
    Unhealthy (NonEmpty Text)
  deriving (Show, Eq)

assess :: UTCTime -> [SourceState] -> LastTick -> Health
assess now states (LastTick tick) =
  maybe Healthy Unhealthy (nonEmpty (stuck <> rejectedLogin watched <> concatMap sourceReasons watched))
  where
    watched = filter (isRequested now) states
    stuck = ["The poller has not woken up since " <> showText tick | diffUTCTime now tick > 10 * 60]

rejectedLogin :: [SourceState] -> [Text]
rejectedLogin states =
  take 1 . map describe . sortOn Down $
    [n | state <- states, (_, n, Refused Unauthorized) <- failures state, n >= tooManyRounds]
  where
    describe n = "Reddit rejects the login: " <> failedRounds n

sourceReasons :: SourceState -> [Text]
sourceReasons state = map ((name <> ": ") <>) (take 1 inaccessible <> undecodable <> take 1 repeated)
  where
    name = sourceName (state ^. #source)
    inaccessible =
      ["subreddit does not exist" | (_, _, Refused Missing) <- failures state]
        <> ["subreddit is not accessible" | (_, _, Refused Private) <- failures state]
    undecodable =
      [ showText broken <> " of " <> showText total <> " posts in " <> listingName listing <> " could not be decoded"
      | (listing, _, Undecodable broken total) <- failures state
      ]
    repeated =
      [ failedRounds n <> ", last: " <> message
      | (_, n, Refused err) <- sortOn (\(_, n, _) -> Down n) (failures state),
        n >= tooManyRounds,
        message <- maybeToList (temporary err)
      ]
    temporary RateLimited = Just "rate limit exceeded"
    temporary (Unavailable message) = Just message
    temporary _ = Nothing

failures :: SourceState -> [(Listing, Int, Problem)]
failures state =
  [ (listing, failure ^. #rounds, failure ^. #problem)
  | (listing, poll) <- Map.toList (state ^. #polls),
    failure <- maybeToList (poll ^. #failure)
  ]

tooManyRounds :: Int
tooManyRounds = 24

failedRounds :: Int -> Text
failedRounds n = showText n <> " failed rounds in a row"

listingName :: Listing -> Text
listingName Hot = "hot"
listingName TopMonth = "top of the month"
listingName TopWeek = "top of the week"

showText :: (Show a) => a -> Text
showText = Text.pack . show
