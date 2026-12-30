{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}

module Siphon.HealthTest (tests) where

import Control.Lens ((&), (.~), (^.))
import Data.Generics.Labels ()
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Time (addUTCTime)
import Hedgehog (annotateShow, assert, cover, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Siphon.Gen
import Siphon.Health
import Siphon.Schedule
import Siphon.Types
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

tests :: TestTree
tests =
  testGroup
    "Health"
    [ testGroup "time" timeTests,
      testGroup "failures" failureTests
    ]

timeTests :: [TestTree]
timeTests =
  [ testProperty "time alone never turns it red" . property $ do
      now <- forAll genTime
      let upTo longest = fromIntegral <$> Gen.int (Range.constant 0 (longest * 86400))
          requested ago = #feeds . traverse . #lastRequested .~ addUTCTime (negate ago) now
      states <- forAll (Gen.list (Range.linear 0 5) (requested <$> upTo 4 <*> genState now))
      asleep <- forAll (upTo 5)
      let later = addUTCTime asleep now
          before = reasons (assess now states awake)
          after = reasons (assess later states awake)
      cover 10 "healthy" (null before)
      cover 2 "unhealthy, and still so later" (not (null before) && not (null after))
      annotateShow (before, after)
      assert (length after <= length before),
    testProperty "a night without a network counts as one failed round" . property $ do
      now <- forAll genTime
      state <- forAll (genState now)
      asleep <- forAll (fromIntegral <$> Gen.int (Range.linear 3600 (20 * 86400)))
      let later = addUTCTime asleep now
          (_, failed) = runDue later (const (Left (Unavailable "timeout"))) state
          count s listing = maybe 0 (^. #rounds) (Map.lookup listing (s ^. #polls) >>= (^. #failure))
      cover 30 "polled" (failed /= state)
      assert (and [count failed listing <= count state listing + 1 | listing <- [minBound ..]]),
    testCase "a poller without a wake-up for 10 minutes is stuck" $ do
      assess start [] (SinceLastTick (minutes 10)) @?= Healthy
      assess start [] (SinceLastTick (minutes 10 + 1)) @?= Unhealthy ("The poller has not woken up for 10 minutes" :| []),
    testProperty "only sources requested in the last 3 days count" . property $ do
      state <- forAll (genState start)
      let requestedAt time = state & #feeds .~ Map.singleton (percent 60) (newFeed time)
          check s = reasons (assess start [s] awake)
      cover 10 "a reason to be red" (not (null (check (requestedAt start))))
      check (requestedAt (addUTCTime (1 - days 3) start)) === check (requestedAt start)
      check (requestedAt (addUTCTime (days (-3)) start)) === [],
    testCase "a source that no longer counts is still polled" $ do
      let state = failing "emacs" Hot 24 (Refused RateLimited)
          later = addUTCTime (days 3) start
      reasons (assess later [state] awake) @?= []
      map (\(Job _ _ listing) -> listing) (due later [state]) @?= [TopMonth, Hot]
  ]

failureTests :: [TestTree]
failureTests =
  [ testCase "network, timeout, 5xx: red after 24 rounds" $ do
      check [failing "emacs" Hot 23 (Refused (Unavailable "timeout"))] @?= []
      check [failing "emacs" Hot 24 (Refused (Unavailable "timeout"))]
        @?= ["r/emacs: 24 failed rounds in a row, last: timeout"],
    testCase "429: red after 24 rounds" $ do
      check [failing "emacs" Hot 23 (Refused RateLimited)] @?= []
      check [failing "emacs" Hot 24 (Refused RateLimited)]
        @?= ["r/emacs: 24 failed rounds in a row, last: rate limit exceeded"],
    testCase "rejected login: red after 24 rounds, one reason for all" $ do
      check [failing name Hot 23 (Refused Unauthorized) | name <- ["emacs", "haskell"]] @?= []
      check [failing "emacs" Hot 24 (Refused Unauthorized)] @?= ["Reddit rejects the login: 24 failed rounds in a row"]
      check [failing "emacs" Hot 24 (Refused Unauthorized), failing "haskell" Hot 25 (Refused Unauthorized)]
        @?= ["Reddit rejects the login: 25 failed rounds in a row"],
    testCase "missing or not accessible: red at once" $
      check [failing "emacz" TopMonth 1 (Refused Missing), failing "secret" Hot 1 (Refused Private)]
        @?= ["r/emacz: subreddit does not exist", "r/secret: subreddit is not accessible"],
    testCase "too many undecodable posts: red at once" $
      check [failing "emacs" TopMonth 1 (Undecodable 11 100)]
        @?= ["r/emacs: 11 of 100 posts in top of the month could not be decoded"],
    testCase "an outage is one reason for each source" $
      check
        [ failing "emacs" Hot 30 (Refused (Unavailable "timeout"))
            & #polls .~ Map.fromList [(listing, failedPoll n (Refused (Unavailable "timeout"))) | (listing, n) <- [(Hot, 30), (TopMonth, 25), (TopWeek, 24)]]
        ]
        @?= ["r/emacs: 30 failed rounds in a row, last: timeout"],
    testCase "a good hot does not hide a failing top of the month" $
      check [snd (runRound start Hot (Right (pageOf [])) (failing "emacs" TopMonth 1 (Undecodable 11 100)))]
        @?= ["r/emacs: 11 of 100 posts in top of the month could not be decoded"],
    testCase "a good round ends the alarm" $
      check [snd (runRound start Hot (Right (pageOf [])) (failing "emacs" Hot 30 (Refused Unauthorized)))] @?= []
  ]
  where
    check states = reasons (assess start states awake)

awake :: SinceLastTick
awake = SinceLastTick 0

failing :: Text -> Listing -> Int -> Problem -> SourceState Known
failing name listing n problem =
  newSource start [percent 60]
    & #source .~ sub name
    & #polls .~ Map.singleton listing (failedPoll n problem)

failedPoll :: Int -> Problem -> Poll
failedPoll n problem = Poll start Nothing (Just (Failure n problem))

reasons :: Health -> [Text]
reasons Healthy = []
reasons (Unhealthy (r :| rs)) = r : rs
