{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Sample values, generators, and a stand-in for the store.
module Siphon.Gen
  ( start,
    minutes,
    hours,
    days,
    sub,
    percent,
    newFeed,
    newSource,
    samplePost,
    samplePosts,
    withScore,
    withBody,
    pageOf,
    genSource,
    genTime,
    genPost,
    genPage,
    genRedditError,
    genState,
    save,
    runRound,
    runDue,
  )
where

import Control.Lens (view, (%~), (&), (.~), (^.))
import Data.Generics.Labels ()
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime, UTCTime (UTCTime), addUTCTime, fromGregorian, nominalDay)
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Siphon.Rule
import Siphon.Schedule
import Siphon.Types

start :: UTCTime
start = UTCTime (fromGregorian 2026 12 30) 0

minutes, hours, days :: NominalDiffTime -> NominalDiffTime
minutes = (* 60)
hours = (* 3600)
days = (* nominalDay)

sub :: Text -> Source
sub name = Sub (fromMaybe (error ("invalid subreddit " <> show name)) (parseSubreddit name))

percent :: Natural -> Rule
percent = Threshold . Percent

newFeed :: UTCTime -> FeedState Known
newFeed now = FeedState {lastRequested = now, waiting = True, qualified = mempty}

-- | As after the first requests for feeds with these rules.
newSource :: UTCTime -> [Rule] -> SourceState Known
newSource now rules =
  SourceState
    { source = sub "emacs",
      average = Nothing,
      polls = mempty,
      feeds = Map.fromList [(rule, newFeed now) | rule <- rules]
    }

samplePost :: Text -> Post
samplePost name =
  Post
    { postId = PostId name,
      permalink = "/r/emacs/comments/" <> name <> "/title/",
      title = "Title",
      url = Url ("https://example.org/" <> name),
      domain = "example.org",
      subreddit = subreddit,
      author = "someone",
      score = Score 100,
      comments = 3,
      created = start,
      nsfw = False,
      body = SelfText (Just (Html "text"))
    }
  where
    Sub subreddit = sub "emacs"

samplePosts :: Int -> [Post]
samplePosts count = map (samplePost . Text.pack . show) [1 .. count]

withScore :: Int -> Post -> Post
withScore score post = post & #score .~ Score score

withBody :: Body -> Post -> Post
withBody body post = post & #body .~ body

pageOf :: [Post] -> Page
pageOf posts = Page {posts = posts, skipped = []}

genSource :: Gen Source
genSource = sub <$> Gen.text (Range.linear 1 20) (Gen.choice [Gen.alphaNum, pure '_'])

genTime :: Gen UTCTime
genTime = (`addUTCTime` start) . fromIntegral <$> Gen.int (Range.constant 0 (7 * 86400))

-- | Few different IDs, so that pages overlap.
genPost :: Gen Post
genPost = do
  name <- Gen.element ["a", "b", "c", "d", "e", "f"]
  score <- Gen.choice [pure 0, Gen.int (Range.constant 0 200)]
  body <-
    Gen.frequency
      [ (4, pure (SelfText Nothing)),
        (1, pure Removed),
        (1, pure (Crosspost subreddit Removed)),
        (1, pure (Crosspost subreddit (SelfText Nothing)))
      ]
  pure (samplePost name & withScore score & withBody body)
  where
    Sub subreddit = sub "elisp"

genPage :: Gen Page
genPage = Page <$> Gen.list (Range.constant 0 12) genPost <*> Gen.frequency [(4, pure []), (1, Gen.list (Range.linear 1 3) genBroken)]
  where
    genBroken = do
      name <- Gen.maybe (Gen.element ["a", "b", "x"])
      pure DecodeError {postId = PostId <$> name, reason = "broken"}

genRedditError :: Gen RedditError
genRedditError = Gen.element [Missing, Private, Unauthorized, RateLimited, Unavailable "timeout"]

-- | Any state that could be in the database around this time.
genState :: UTCTime -> Gen (SourceState Known)
genState now =
  SourceState
    <$> genSource
    <*> Gen.maybe (Average <$> Gen.int (Range.linear 1 100))
    <*> Gen.map (Range.constant 0 3) ((,) <$> Gen.enumBounded <*> genPoll)
    <*> Gen.map (Range.constant 1 3) ((,) . percent <$> Gen.integral (Range.linear 0 150) <*> genFeed)
  where
    ago longest = (\seconds -> addUTCTime (negate (fromIntegral seconds)) now) <$> Gen.int (Range.linear 0 (longest * 86400))
    genPoll = Poll <$> ago 3 <*> Gen.maybe (ago 3) <*> Gen.maybe genFailure
    genFailure = Failure <$> Gen.int (Range.constant 1 30) <*> genProblem
    genProblem = Gen.frequency [(4, Refused <$> genRedditError), (1, pure (Undecodable 11 100))]
    genFeed = FeedState <$> ago 40 <*> Gen.bool <*> Gen.map (Range.linear 0 6) ((,) . view #postId <$> genPost <*> ago 10)

-- | What the store does with a result, apart from the posts.
save :: RoundResult -> SourceState Known -> SourceState Known
save result state =
  state
    & #average .~ (result ^. #average)
    & #polls %~ Map.insert listing (result ^. #poll)
    -- A feed can be added while the round runs.
    & #feeds %~ Map.mapWithKey (\rule feed -> maybe feed (change feed) (Map.lookup rule (result ^. #feeds)))
  where
    Job _ _ listing = result ^. #job
    change feed changes =
      feed
        & #waiting .~ (changes ^. #waiting)
        & #qualified %~ (Map.fromList [(qualifiedPost q ^. #postId, result ^. #time) | q <- changes ^. #passed] <>)
        & #qualified %~ (`Map.withoutKeys` Set.fromList (changes ^. #forgotten))

runRound :: UTCTime -> Listing -> Either RedditError Page -> SourceState Known -> (RoundResult, SourceState Known)
runRound now listing response state = (result, save result state)
  where
    result = absorb now state (Job Routine (state ^. #source) listing) response

-- | Runs what is due, one job after the other. Stops after 10 jobs: then
-- something stays due forever.
runDue :: UTCTime -> (Listing -> Either RedditError Page) -> SourceState Known -> ([Listing], SourceState Known)
runDue now respond = go (10 :: Int)
  where
    go left state = case due now [state] of
      Job _ _ listing : _ | left > 0 -> let (more, final) = go (left - 1) (snd (runRound now listing (respond listing) state)) in (listing : more, final)
      _ -> ([], state)
