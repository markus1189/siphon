{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}

module Siphon.Schedule
  ( -- * State
    SourceState (..),
    FeedState (..),
    Known,
    Poll (..),
    Failure (..),
    Problem (..),
    describeProblem,
    requestedWithin,
    retention,

    -- * Polling
    Job (..),
    Priority (..),
    Listing (..),
    listingName,
    due,
    isComing,
    absorb,
    RoundResult (..),
    newPosts,
    PostUpdate (..),
    FeedChange (..),

    -- * Rate limiting
    Budget (..),
    Decision (..),
    admit,
  )
where

import Control.Lens (view, (^.))
import Data.Bifunctor (first)
import Data.Bits (xor)
import Data.ByteString qualified as ByteString
import Data.Containers.ListUtils (nubOrdOn)
import Data.Either (isRight)
import Data.Generics.Labels ()
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, diffUTCTime, nominalDay)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Data.Word (Word32, Word8)
import GHC.Generics (Generic)
import Siphon.Rule
import Siphon.Types

data Job = Job Priority Source Listing
  deriving (Show, Eq)

data Priority
  = -- | A feed's first request, which someone is waiting for.
    Waiting
  | Routine
  deriving (Show, Eq, Ord, Enum, Bounded)

data Listing = Hot | TopMonth | TopWeek
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | For people.
listingName :: Listing -> Text
listingName Hot = "hot"
listingName TopMonth = "top of the month"
listingName TopWeek = "top of the week"

-- | What is stored about a source that has at least one feed. Its @known@ is
-- 'Known' or, where nobody needs that, @()@: loading it for all sources takes
-- seconds if there are many posts.
data SourceState known = SourceState
  { source :: Source,
    -- | From the last successful 'TopMonth'. Missing if that had no scores.
    average :: Maybe Average,
    -- | Listings that were never requested are missing.
    polls :: Map Listing Poll,
    feeds :: Map Rule (FeedState known)
  }
  deriving (Show, Eq, Generic)

-- | Kept per listing: a good 'Hot' must not hide that 'TopMonth' keeps failing,
-- and an outage must count once an hour, not once per listing.
data Poll = Poll
  { attempted :: UTCTime,
    succeeded :: Maybe UTCTime,
    -- | Missing if the last attempt succeeded.
    failure :: Maybe Failure
  }
  deriving (Show, Eq, Generic)

data Failure = Failure
  { -- | Failed rounds in a row, whatever their problems were.
    rounds :: Int,
    -- | That of the last round.
    problem :: Problem
  }
  deriving (Show, Eq, Generic)

data Problem
  = Refused RedditError
  | -- | How many posts of how many could not be decoded.
    Undecodable Int Int
  deriving (Show, Eq)

describeProblem :: Problem -> Text
describeProblem problem = case problem of
  Refused Missing -> "subreddit does not exist"
  Refused Private -> "subreddit is not accessible"
  Refused Unauthorized -> "Reddit rejects the login"
  Refused RateLimited -> "rate limit exceeded"
  Refused (Unavailable message) -> message
  Undecodable broken total -> showText broken <> " of " <> showText total <> " posts could not be decoded"
  where
    showText = Text.pack . show

data FeedState known = FeedState
  { lastRequested :: UTCTime,
    -- | True from registration until 'absorb' clears it. Comparing times instead
    -- would miss a feed that is registered while its source is being fetched.
    waiting :: Bool,
    qualified :: known
  }
  deriving (Show, Eq, Generic)

-- | When each post passed first. Outlives 'retention' while the post is in
-- 'Hot', so that it does not pass again.
type Known = Map PostId UTCTime

-- | Whether one of its feeds was requested less than this long ago.
requestedWithin :: NominalDiffTime -> UTCTime -> SourceState known -> Bool
requestedWithin limit now = any (isRecent . view #lastRequested) . view #feeds
  where
    isRecent time = diffUTCTime now time < limit

isPolled :: UTCTime -> SourceState known -> Bool
isPolled = requestedWithin (30 * nominalDay)

-- | A feed shows a post while less than this has passed since it qualified.
retention :: NominalDiffTime
retention = 7 * nominalDay

-- | In the order they should run. A job stays due until its result is saved, and
-- needs the results of those before it: ask again after each one.
due :: UTCTime -> [SourceState known] -> [Job]
due now = sortOn priority . concatMap (sourceJobs now) . filter (isPolled now)
  where
    priority (Job p _ _) = p

-- | Whether the feed's first round is still to come, and nothing holds it up for
-- long: neither the source, which is retried only once a day if it is missing or
-- private, nor the budget.
isComing :: UTCTime -> Maybe Budget -> [SourceState known] -> FeedKey -> Bool
isComing now budget states (FeedKey source rule) =
  any isWaiting states && any isOfSource (due now states) && maybe True isAdmitted budget
  where
    isWaiting state = state ^. #source == source && maybe False (view #waiting) (Map.lookup rule (state ^. #feeds))
    isOfSource (Job _ jobSource _) = jobSource == source
    isAdmitted known = admit now known Waiting == Go

sourceJobs :: UTCTime -> SourceState known -> [Job]
sourceJobs now state
  | any isBlocking (state ^. #polls) = []
  | otherwise = [Job priority source listing | listing <- order, isWanted listing, isFree listing]
  where
    source = state ^. #source
    isWaiting = any (view #waiting) (state ^. #feeds)
    priority = if isWaiting then Waiting else Routine
    -- Nothing qualifies without the average, and a successful Hot ends the gap
    -- that TopWeek is for.
    order = [TopMonth, TopWeek, Hot]

    isWanted Hot = True
    isWanted TopMonth = maybe True (hoursPassed 24) (lastSuccess TopMonth)
    isWanted TopWeek = isJust (poll TopWeek >>= view #failure) || maybe False isGap lastPosts
    lastPosts = max (lastSuccess Hot) (lastSuccess TopWeek)
    isGap time = diffUTCTime now time > 12 * 60 * 60

    isFree listing =
      maybe True (hoursPassed 1 . view #attempted) (poll listing) || (isWaiting && listing == Hot)

    isBlocking p = maybe False (isInaccessible . view #problem) (p ^. #failure) && not (hoursPassed 24 (p ^. #attempted))
    isInaccessible p = p `elem` [Refused Missing, Refused Private]

    poll listing = Map.lookup listing (state ^. #polls)
    lastSuccess listing = poll listing >>= view #succeeded

    -- Counts how often the source's minute has come since then. A time in the
    -- future is from a clock that was wrong, and must not stop the polling.
    hoursPassed :: Integer -> UTCTime -> Bool
    hoursPassed hours time = passed < 0 || passed >= hours
      where
        passed = pollingHour source now - pollingHour source time

-- | Numbers the hours, each starting at the source's own minute.
pollingHour :: Source -> UTCTime -> Integer
pollingHour source time = (floor (utcTimeToPOSIXSeconds time) - 60 * minuteOf source) `div` 3600

-- | FNV-1a, because the minute must not change with a library version.
minuteOf :: Source -> Integer
minuteOf = toInteger . (`mod` 60) . ByteString.foldl' step 2166136261 . Text.encodeUtf8 . sourceKey
  where
    step :: Word32 -> Word8 -> Word32
    step hash byte = (hash `xor` fromIntegral byte) * 16777619

-- | Everything that has to be saved, in one transaction. Only changes: the
-- server registers requests in the meantime, which must not be overwritten.
data RoundResult = RoundResult
  { job :: Job,
    time :: UTCTime,
    -- | Replaces the one of the job's listing.
    poll :: Poll,
    -- | Replaces the one of the source.
    average :: Maybe Average,
    -- | Number of decoded posts, 0 for a failed round.
    fetched :: Int,
    posts :: [PostUpdate],
    -- | For every feed of the state.
    feeds :: Map Rule FeedChange
  }
  deriving (Show, Eq, Generic)

data PostUpdate
  = -- | Insert the post or replace the stored one.
    Upsert Post
  | -- | Its content is gone: a stored version is better and stays as it is.
    InsertIfNew Post
  deriving (Show, Eq)

data FeedChange = FeedChange
  { -- | Newly, that is at the time of the round.
    passed :: [Qualified],
    -- | No longer needed in 'qualified'.
    forgotten :: [PostId],
    waiting :: Bool
  }
  deriving (Show, Eq, Generic)

-- | The posts that passed in at least one feed.
newPosts :: RoundResult -> Set PostId
newPosts = foldMap (Set.fromList . map (view #postId . qualifiedPost) . view #passed) . view #feeds

absorb :: UTCTime -> SourceState Known -> Job -> Either RedditError Page -> RoundResult
absorb now state job@(Job _ _ listing) response =
  RoundResult
    { job = job,
      time = now,
      poll = newPoll,
      average = newAverage,
      fetched = length decoded,
      posts = map update candidates,
      feeds = Map.mapWithKey change (state ^. #feeds)
    }
  where
    outcome = first Refused response >>= checkDecoded
    -- Reddit could list a post twice, but it can only be saved as qualified once.
    decoded = either (const []) (nubOrdOn (view #postId) . view #posts) outcome
    candidates = if listing == TopMonth then [] else decoded

    newPoll = case outcome of
      Right _ -> Poll {attempted = now, succeeded = Just now, failure = Nothing}
      Left problem ->
        Poll
          { attempted = now,
            succeeded = before >>= view #succeeded,
            failure = Just Failure {rounds = 1 + maybe 0 (view #rounds) (before >>= view #failure), problem = problem}
          }
    before = Map.lookup listing (state ^. #polls)

    newAverage
      | listing == TopMonth && isRight outcome = averageScore (map (view #score) decoded)
      | otherwise = state ^. #average

    update post
      | isRemoved (post ^. #body) = InsertIfNew post
      | otherwise = Upsert post

    change (Threshold percent) feed =
      FeedChange
        { passed = maybe [] (\average -> select (cutoff percent average) (filter isNew candidates)) (state ^. #average),
          forgotten = [post | (post, time) <- Map.toList known, isExpired time, hasLeftHot post],
          waiting = feed ^. #waiting && listing /= Hot && isRight outcome
        }
      where
        known = feed ^. #qualified
        isNew post = Map.notMember (post ^. #postId) known && (listing /= TopWeek || not (isExpired (post ^. #created)))

    -- TopWeek may still list a post that has just been forgotten; its age tells.
    isExpired time = addUTCTime retention time <= now

    -- Also needs the IDs of the skipped posts. If one is unknown, it could be any.
    hasLeftHot = case outcome of
      Right page
        | listing == Hot,
          Just skipped <- traverse (view #postId) (page ^. #skipped) ->
            (`Set.notMember` Set.fromList (skipped <> map (view #postId) decoded))
      _ -> const False

checkDecoded :: Page -> Either Problem Page
checkDecoded page
  | 10 * broken > total = Left (Undecodable broken total)
  | otherwise = Right page
  where
    broken = length (page ^. #skipped)
    total = broken + length (page ^. #posts)

-- | As in Reddit's last response.
data Budget = Budget
  { remaining :: Int,
    resetsAt :: UTCTime
  }
  deriving (Show, Eq, Generic)

data Decision = Go | WaitUntil UTCTime
  deriving (Show, Eq)

admit :: UTCTime -> Budget -> Priority -> Decision
admit now budget priority
  | budget ^. #remaining > reserve || isOver || isImplausible = Go
  | otherwise = WaitUntil reset
  where
    reset = budget ^. #resetsAt
    reserve = case priority of
      Waiting -> 5
      Routine -> 100
    isOver = reset <= now
    -- Reddit's windows last 10 minutes, so the clock was wrong when this was saved.
    isImplausible = diffUTCTime reset now > 15 * 60
