{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}

module Siphon.PreviewTest (tests) where

import Control.Lens (view, (&), (.~), (^.))
import Data.Generics.Labels ()
import Data.Time (NominalDiffTime, UTCTime, addUTCTime)
import Hedgehog (annotateShow, cover, failure, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Siphon.Gen
import Siphon.Preview
import Siphon.Render.Preview
import Siphon.Rule
import Siphon.Store (History (..))
import Siphon.Types
import System.FilePath ((<.>), (</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Golden (goldenVsStringDiff)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)
import Text.Blaze.Html.Renderer.Utf8 (renderHtml)

tests :: TestTree
tests =
  testGroup
    "Preview"
    [ testProperty "counts what the feed's rule lets through" . property $ do
        average <- forAll (Average <$> Gen.int (Range.constant 1 150))
        hot <- forAll (Gen.list (Range.linear 0 12) genPost)
        recent <- forAll (Gen.list (Range.linear 0 12) genPost)
        chosen <- forAll (Gen.maybe (Percent <$> Gen.integral (Range.constant 0 300)))
        case assessPosts start chosen (History (Just average) start (Just start) hot recent) of
          Preview report -> do
            cover 10 "some pass and some do not" (any (\row -> row ^. #inHot > 0 && row ^. #inHot < length hot) (report ^. #rows))
            let passing posts row = length (select (cutoff (row ^. #threshold) average) posts)
            map (view #inHot) (report ^. #rows) === map (passing hot) (report ^. #rows)
            map (view #lastWeek) (report ^. #rows) === map (passing recent) (report ^. #rows)
            [null (select (cutoff (row ^. #threshold) average) [withScore n (samplePost "a")]) | row <- report ^. #rows, let Score n = row ^. #needed]
              === map (const False) (report ^. #rows)
            [null (select (cutoff (row ^. #threshold) average) [withScore (n - 1) (samplePost "a")]) | row <- report ^. #rows, let Score n = row ^. #needed]
              === map (const True) (report ^. #rows)
          other -> annotateShow other >> failure,
      testCase "the chosen threshold gets a row, but only one" $
        [map (view #threshold) (report ^. #rows) | chosen <- [Nothing, Just 60, Just 75], Preview report <- [assessPosts start (Percent <$> chosen) history]]
          @?= map (map Percent) [[40, 60, 80, 100, 150], [40, 60, 80, 100, 150], [40, 60, 75, 80, 100, 150]],
      testCase "without a usable average there is no report" $
        [assessPosts start Nothing (history & #average .~ average) | average <- [Nothing, Just (Average 0)]] @?= [NoAverage, NoAverage],
      testCase "the count is complete after 7 days" $
        [report ^. #polledFor | age <- [days 7 - 1, days 7], Preview report <- [assessPosts (addUTCTime age start) Nothing history]]
          @?= [Just (days 7 - 1), Nothing],
      testGroup
        "pages"
        [ golden "unknown" Nothing Unknown,
          golden "no-average" Nothing NoAverage,
          golden "all" Nothing (assessPosts (at (days 9)) Nothing history),
          golden "chosen" (Just 60) (assessPosts (at (days 2)) (Just (Percent 60)) history),
          golden "no-hot" (Just 60) (assessPosts (at (days 2)) (Just (Percent 60)) (history {hotAt = Nothing, hot = []}))
        ]
    ]
  where
    at :: NominalDiffTime -> UTCTime
    at = (`addUTCTime` start)
    golden name chosen page =
      goldenVsStringDiff name (\old new -> ["diff", "-u", old, new]) ("test/golden/preview" </> name <.> "html") $
        pure (renderHtml (previewPage (sub "emacs") (Percent <$> chosen) page))

history :: History
history =
  History
    { average = Just (Average 42),
      since = start,
      hotAt = Just (addUTCTime (days 2 - minutes 20) start),
      hot = posts,
      recent = posts
    }
  where
    posts =
      [ post "a" 12 (hours 47) "Why is my <init.el> \"slow\" & broken?",
        post "b" 68 (hours 39) "Emacs 31",
        post "c" 24 (hours 1) "Tips",
        post "d" 26 (hours 1) "On the line",
        post "e" 500 (hours 1) "Gone" & withBody Removed
      ]
    post name score age title = withScore score (samplePost name) & #created .~ addUTCTime (negate age + days 2) start & #title .~ title
