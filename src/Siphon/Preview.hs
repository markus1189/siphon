{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedLabels #-}

-- | What a subreddit's feed would contain at different thresholds.
module Siphon.Preview
  ( preview,
    Preview (..),
    Report (..),
    Row (..),
    Candidate (..),
    assessPosts,
  )
where

import Control.Lens (view, (^.))
import Data.Generics.Labels ()
import Data.List (sortOn)
import Data.Maybe (mapMaybe, maybeToList)
import Data.Ord (Down (Down))
import Data.Set qualified as Set
import Data.Time (NominalDiffTime, UTCTime, diffUTCTime, nominalDay)
import Effectful
import GHC.Generics (Generic)
import Siphon.Clock (Clock)
import Siphon.Clock qualified as Clock
import Siphon.Rule
import Siphon.Store
import Siphon.Types

data Preview
  = -- | It has no feed, so it was never polled.
    Unknown
  | -- | Not fetched yet, or the month had no scores. Nothing would pass.
    NoAverage
  | Preview Report
  deriving (Show, Eq)

data Report = Report
  { average :: Average,
    -- | Ascending, including the chosen one.
    rows :: [Row],
    -- | Since the last look at hot. Missing if there was none.
    hotAge :: Maybe NominalDiffTime,
    -- | Those in hot, the highest score first.
    candidates :: [Candidate],
    -- | Set if the source was added less than 7 days ago, so that 'lastWeek' can
    -- be too low.
    polledFor :: Maybe NominalDiffTime
  }
  deriving (Show, Eq, Generic)

data Row = Row
  { threshold :: Percent,
    needed :: Score,
    inHot :: Int,
    -- | Of the posts created in the last 7 days.
    lastWeek :: Int
  }
  deriving (Show, Eq, Generic)

data Candidate = Candidate
  { post :: Post,
    upTo :: Percent,
    age :: NominalDiffTime
  }
  deriving (Show, Eq, Generic)

-- | Only looks at what polling has stored.
preview :: (Store :> es, Clock :> es) => Source -> Maybe Percent -> Eff es Preview
preview source chosen = do
  now <- Clock.now
  maybe Unknown (assessPosts now chosen) <$> readHistory source now

assessPosts :: UTCTime -> Maybe Percent -> History -> Preview
assessPosts now chosen history = case history ^. #average of
  Just average@(Average n)
    | n > 0 ->
        let candidatesOf posts = [Candidate post upTo (diffUTCTime now (post ^. #created)) | (post, upTo) <- mapMaybe (\post -> (post,) <$> passesUpTo average post) posts]
            hot = candidatesOf (history ^. #hot)
            recent = candidatesOf (history ^. #recent)
            row threshold = Row threshold (neededScore threshold average) (count threshold hot) (count threshold recent)
         in Preview
              Report
                { average = average,
                  rows = map row thresholds,
                  hotAge = diffUTCTime now <$> history ^. #hotAt,
                  candidates = sortOn (Down . view (#post . #score)) hot,
                  polledFor = if polled < 7 * nominalDay then Just polled else Nothing
                }
  _ -> NoAverage
  where
    thresholds = Set.toAscList (Set.fromList (map Percent [40, 60, 80, 100, 150] <> maybeToList chosen))
    count threshold = length . filter ((>= threshold) . view #upTo)
    polled = diffUTCTime now (history ^. #since)

-- | The lowest score that reaches the cutoff.
neededScore :: Percent -> Average -> Score
neededScore (Percent percent) (Average average) =
  Score (fromInteger (negate (negate (toInteger percent * toInteger average) `div` 100)))
