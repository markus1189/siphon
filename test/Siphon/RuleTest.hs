{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}

module Siphon.RuleTest (tests) where

import Control.Lens (view, (^.))
import Data.ByteString.Lazy qualified as LBS
import Data.Foldable (for_)
import Data.Generics.Labels ()
import Data.Text qualified as Text
import Hedgehog (assert, cover, diff, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Siphon.Gen
import Siphon.Reddit.Http (decodePage)
import Siphon.Rule
import Siphon.Types
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

tests :: TestTree
tests =
  testGroup
    "Rule"
    [ testProperty "a higher threshold never adds posts" . property $ do
        posts <- forAll (Gen.list (Range.constant 0 20) genPost)
        average <- forAll (Average <$> Gen.int (Range.constant 1 150))
        low <- forAll (Gen.integral (Range.constant 0 200))
        more <- forAll (Gen.integral (Range.constant 0 100))
        let passing n = map qualifiedPost (select (cutoff (Percent n) average) posts)
            (few, many) = (passing (low + more), passing low)
        cover 10 "the higher one removes some" (length few < length many)
        cover 10 "the higher one keeps some" (not (null few))
        assert (all (`elem` many) few),
      testProperty "a post passes up to its highest threshold and not above" . property $ do
        post <- forAll genPost
        average <- forAll (Average <$> Gen.int (Range.constant 1 150))
        threshold <- forAll (Gen.integral (Range.constant 0 300))
        let passes n = not (null (select (cutoff (Percent n) average) [post]))
        case passesUpTo average post of
          Nothing -> passes threshold === False
          Just (Percent highest) -> do
            cover 10 "the threshold is above" (threshold > highest)
            passes threshold === (threshold <= highest)
            (passes highest, passes (highest + 1)) === (True, False),
      testCase "a negative score or average has no highest threshold" $
        [passesUpTo (Average average) (withScore score (samplePost "a")) | (average, score) <- [(10, -1), (0, 5), (-3, 5)]] @?= [Nothing, Nothing, Nothing],
      testProperty "scores of 0 do not change the average" . property $ do
        scores <- forAll (Gen.list (Range.linear 0 20) (Score <$> Gen.int (Range.linear 1 500)))
        zeros <- forAll (Gen.int (Range.linear 1 20))
        cover 2 "no other score" (null scores)
        averageScore (replicate zeros (Score 0) <> scores) === averageScore scores,
      testProperty "the average is rounded down" . property $ do
        scores <- forAll (Gen.list (Range.linear 1 20) (Gen.int (Range.linear 1 500)))
        let count = length scores
        cover 30 "not a whole number" (sum scores `mod` count /= 0)
        case averageScore (map Score scores) of
          Just (Average average) -> do
            diff (average * count) (<=) (sum scores)
            diff (sum scores) (<) ((average + 1) * count)
          Nothing -> fail "no average",
      testCase "without any score there is no average" $
        map averageScore [[], [Score 0, Score 0]] @?= [Nothing, Nothing],
      testCase "a score equal to the cutoff passes" $
        [ qualifiedPost q ^. #score
        | q <- select (cutoff (Percent 55) (Average 100)) (map (`withScore` samplePost "a") [54, 55, 56])
        ]
          @?= [Score 55, Score 56],
      testCase "removed posts never pass" $ do
        let Sub subreddit = sub "elisp"
            bodies = [Removed, Crosspost subreddit Removed, Crosspost subreddit (SelfText Nothing)]
        map qualifiedPost (select (Cutoff 0) (map (`withBody` samplePost "a") bodies))
          @?= [withBody (last bodies) (samplePost "a")],
      testCase "the same posts pass as in Upvote RSS" $ do
        response <- LBS.readFile "test/fixtures/top-month.json"
        posts <- either (assertFailure . Text.unpack) (pure . view #posts) (decodePage response)
        averageScore (map (view #score) posts) @?= Just (Average 27)
        for_ [(60, 34), (70, 34), (80, 30), (90, 27), (100, 25)] $ \(n, count) ->
          (n, length (select (cutoff (Percent n) (Average 27)) posts)) @?= (n, count :: Int)
    ]
