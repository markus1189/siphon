{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}

module Siphon.ScheduleTest (tests) where

import Control.Lens (at, ix, view, (&), (.~), (?~), (^.), (^?))
import Data.Generics.Labels ()
import Data.List (mapAccumL)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, diffUTCTime)
import Hedgehog (Gen, annotateShow, assert, cover, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Siphon.Gen
import Siphon.Rule
import Siphon.Schedule
import Siphon.Types
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

tests :: TestTree
tests =
  testGroup
    "Schedule"
    [ testGroup "due" dueTests,
      testGroup "absorb" absorbTests,
      testGroup "sequences of rounds" sequenceTests,
      testGroup "admit" admitTests,
      testGroup "isComing" isComingTests
    ]

dueTests :: [TestTree]
dueTests =
  [ testProperty "whatever Reddit answers, nothing is due twice in a row" . property $ do
      now <- forAll genTime
      state <- forAll (genState now)
      responses <- forAll (Gen.list (Range.singleton 3) (Gen.either genRedditError genPage))
      let ran = fst (runDue now (\listing -> responses !! fromEnum listing) state)
      cover 5 "all listings" (length ran == 3)
      Set.size (Set.fromList ran) === length ran,
    testCase "a new feed: the average first, both waited for" $
      due start [newSource start [percent 60]]
        @?= [Job Waiting (sub "emacs") TopMonth, Job Waiting (sub "emacs") Hot],
    testCase "a new feed goes first, even if its source was just polled" $ do
      let other = (polled & #source .~ sub "haskell") {polls = mempty}
          jobs = due (after (minutes 1)) [other, addFeed (percent 80) polled]
      take 1 jobs @?= [Job Waiting (sub "emacs") Hot]
      drop 1 jobs @?= [Job Routine (sub "haskell") listing | listing <- [TopMonth, Hot]],
    testCase "a failed first round is not repeated before the next hour" $ do
      let (ran, state) = runDue start (const timeout) (newSource start [percent 60])
      ran @?= [TopMonth, Hot]
      map snd (simulate (hours 1) (const timeout) state) @?= [TopMonth, Hot],
    testProperty "hot runs once an hour, always in the same minute" . property $ do
      source <- forAll genSource
      let ran = [time | (time, Hot) <- simulate (hours 24) (const nothing) (polled & #source .~ source)]
      length ran === 24
      assert (all (== hours 1) (zipWith diffUTCTime (drop 1 ran) ran)),
    testCase "the minute never changes" $
      [ (name, map (\(time, _) -> diffUTCTime time start / 60) (simulate (hours 1 - 1) (const nothing) (polled & #source .~ sub name)))
      | name <- ["emacs", "Emacs", "haskell", "3Dprinting", "u_some-name"]
      ]
        @?= [("emacs", [41]), ("Emacs", [41]), ("haskell", [26]), ("3Dprinting", [48]), ("u_some-name", [18])],
    testCase "the average is refreshed daily" $
      length [() | (_, TopMonth) <- simulate (days 5) (const nothing) polled] @?= 5,
    testCase "top of the week only after more than 12 hours, and before hot" $ do
      let ranAfter gap = fst (runDue (after gap) (const nothing) (polledAt start))
      ranAfter (hours 12) @?= [Hot]
      ranAfter (hours 12 + 1) @?= [TopWeek, Hot]
      ranAfter (days 3) @?= [TopMonth, TopWeek, Hot],
    testCase "a failed top of the week is repeated, although hot worked" $ do
      let respond TopWeek = timeout
          respond _ = nothing
          (_, state) = runDue (after (hours 13)) respond polled
      map snd (simulateFrom (after (hours 13)) (hours 1) (const nothing) state) @?= [TopWeek, Hot],
    testCase "a source without a request for 30 days pauses until the next one" $ do
      due (after (days 30)) [polled] @?= []
      let requested = polled & #feeds . ix (percent 60) . #lastRequested .~ after (days 30)
      due (after (days 30)) [requested] @?= [Job Routine (sub "emacs") listing | listing <- [TopMonth, TopWeek, Hot]],
    testCase "one feed that is still requested is enough" $
      length (due (after (days 30)) [polled & #feeds . at (percent 80) ?~ (newFeed (after (days 20)) & #waiting .~ False)]) @?= 3,
    testProperty "a missing or private subreddit is tried once a day" . property $ do
      err <- forAll (Gen.element [Missing, Private])
      state <- forAll (Gen.element [polled, newSource start [percent 60]])
      let times = map fst (simulate (days 4) (const (Left err)) state)
          gaps = zipWith diffUTCTime (drop 1 times) times
      annotateShow gaps
      assert (length gaps >= 3 && all (\gap -> gap > hours 23 && gap <= hours 24) gaps),
    testCase "a subreddit that is back is polled as before" $ do
      let (_, missing) = runDue (after (hours 1)) (const (Left Missing)) polled
          (ran, back) = runDue (after (hours 25)) (const nothing) missing
      ran @?= [TopMonth, TopWeek, Hot]
      fst (runDue (after (hours 26)) (const nothing) back) @?= [Hot],
    testCase "a clock that was wrong does not stop the polling" $
      fst (runDue start (const nothing) (polledAt (after (days 365)))) @?= [TopMonth, Hot]
  ]
  where
    nothing = Right (pageOf [])
    timeout = Left (Unavailable "timeout")

absorbTests :: [TestTree]
absorbTests =
  [ testCase "each feed of a source has its own threshold" $ do
      let state = newSource start [percent 60, percent 90] & #average ?~ Average 100
          result = absorb start state (job Hot) (Right (pageOf [withScore 60 (samplePost "a"), withScore 90 (samplePost "b")]))
      passedIn (percent 60) result @?= [PostId "a", PostId "b"]
      passedIn (percent 90) result @?= [PostId "b"],
    testCase "without an average nothing passes, but posts are saved" $ do
      let result = absorb start (newSource start [percent 0]) (job Hot) (Right (pageOf [samplePost "a"]))
      passedIn (percent 0) result @?= []
      result ^. #posts @?= [Upsert (samplePost "a")],
    testCase "top of the month only sets the average" $ do
      let page = pageOf [withScore score (samplePost name) | (score, name) <- [(0, "a"), (10, "b"), (21, "c")]]
          result = absorb start polled (job TopMonth) (Right page)
      (result ^. #average, result ^. #posts, passedIn (percent 60) result) @?= (Just (Average 15), [], [])
      result ^. #fetched @?= 3,
    testCase "a top of the month without scores leaves no average" $
      absorb start polled (job TopMonth) (Right (pageOf [withScore 0 (samplePost "a")])) ^. #average @?= Nothing,
    testCase "a post that Reddit lists twice passes once" $
      passedIn (percent 60) (absorb start polled (job Hot) (Right (pageOf [samplePost "a", samplePost "a"]))) @?= [PostId "a"],
    testProperty "a failed round only counts itself and ends the waiting" . property $ do
      state <- forAll (genState start)
      listing <- forAll Gen.enumBounded
      response <- forAll (Gen.choice [Left <$> genRedditError, pure (Right (brokenPage 11 89))])
      let (result, new) = runRound start listing response state
          old = state ^. #polls . at listing
          count poll = poll >>= view #failure & maybe 0 (view #rounds)
      cover 5 "it failed before" (count old > 0)
      (result ^. #posts, result ^. #average, result ^. #fetched) === ([], state ^. #average, 0)
      new ^. #feeds === fmap (#waiting .~ False) (state ^. #feeds)
      count (new ^. #polls . at listing) === count old + 1
      (new ^. #polls . at listing >>= view #succeeded) === (old >>= view #succeeded),
    testCase "one post that cannot be decoded does not affect the others" $ do
      let result = absorb start polled (job Hot) (Right (brokenPage 1 10))
      result ^. #poll . #failure @?= Nothing
      length (passedIn (percent 60) result) @?= 10,
    testCase "more than 10% undecodable posts fail the round" $ do
      let failureOf page = absorb start polled (job Hot) (Right page) ^. #poll . #failure
      failureOf (brokenPage 10 90) @?= Nothing
      failureOf (brokenPage 11 89) @?= Just (Failure 1 (Undecodable 11 100))
      failureOf (brokenPage 0 0) @?= Nothing,
    testCase "a skipped post is still in hot" $ do
      let old = polled & #feeds . ix (percent 60) . #qualified .~ Map.fromList [(PostId "a", start), (PostId "b", start)]
          forgottenWith skipped = absorb (after (days 7)) old (job Hot) (Right (Page (samplePosts 9) skipped)) ^? #feeds . ix (percent 60) . #forgotten
      forgottenWith [DecodeError (Just (PostId "a")) "broken"] @?= Just [PostId "b"]
      forgottenWith [DecodeError Nothing "broken"] @?= Just [],
    testCase "top of the week cannot bring back a post that was forgotten" $ do
      let page = Right (pageOf [samplePost "a"])
          passedAfter gap = passedIn (percent 60) (absorb (after gap) polled (job TopWeek) page)
      passedAfter (days 7 - 1) @?= [PostId "a"]
      passedAfter (days 7) @?= []
  ]
  where
    job = Job Routine (sub "emacs")
    passedIn rule result = maybe [] (map (view #postId . qualifiedPost) . view #passed) (result ^. #feeds . at rule)
    brokenPage broken good =
      Page (samplePosts good) (replicate broken (DecodeError Nothing "broken"))

data Round = Round NominalDiffTime Listing (Either RedditError Page)
  deriving (Show)

genRound :: Gen Round
genRound =
  Round . hours . fromIntegral
    <$> Gen.int (Range.linear 1 100)
    <*> Gen.frequency [(4, pure Hot), (1, Gen.enumBounded)]
    <*> Gen.frequency [(4, Right <$> genPage), (1, Left <$> genRedditError)]

-- | All rounds with their time, and the state before and after each.
genHistory :: Gen [(UTCTime, Round, SourceState Known, RoundResult, SourceState Known)]
genHistory = snd . mapAccumL run (start, polled) <$> Gen.list (Range.constant 1 30) genRound
  where
    run (now, state) r@(Round pause listing response) = ((later, new), (later, r, state, result, new))
      where
        later = addUTCTime pause now
        (result, new) = runRound later listing response state

sequenceTests :: [TestTree]
sequenceTests =
  [ testProperty "a post passes again only if it was out of hot after its 7 days" . property $ do
      history <- forAll genHistory
      let step (known, mayReturn, bad) (now, Round _ listing response, _, result, _) =
            (Map.fromList [(post, now) | post <- new] <> known, (mayReturn <> gone) Set.\\ Set.fromList new, bad <> filter illegal new)
            where
              new = passedPosts result
              illegal post = Map.member post known && Set.notMember post mayReturn
              gone = case (listing, response, result ^. #poll . #failure) of
                (Hot, Right page, Nothing) -> Set.fromList [post | (post, time) <- Map.toList known, diffUTCTime now time >= days 7, post `notElem` map (view #postId) (page ^. #posts)]
                _ -> mempty
          (_, _, violations) = foldl' step (mempty :: Map PostId UTCTime, mempty :: Set PostId, []) history
      cover 10 "in hot for longer than 7 days" (any staysInHot history)
      cover 20 "a failed round while a post is known" (any failsWithPosts history)
      cover 5 "passes again" (length (concatMap passedOf history) > Set.size (Set.fromList (concatMap passedOf history)))
      violations === [],
    testProperty "a post stays for 7 days, whatever its score" . property $ do
      history <- forAll genHistory
      let passings = [(post, now) | (now, _, _, result, _) <- history, post <- passedPosts result]
          missing = [(post, now) | (now, _, _, _, state) <- history, (post, time) <- passings, time <= now, diffUTCTime now time < retention, post `notElem` knownPosts state]
      cover 20 "some post passed" (not (null passings))
      missing === [],
    testProperty "a removed post keeps its stored content and never newly passes" . property $ do
      history <- forAll genHistory
      let pages = [(result, page) | (_, Round _ _ (Right page), _, result, _) <- history]
          store stored (Upsert post) = Map.insert (post ^. #postId) post stored
          store stored (InsertIfNew post) = Map.insertWith (\_ old -> old) (post ^. #postId) post stored
          stores = scanl (\stored (result, _) -> foldl' store stored (result ^. #posts)) mempty pages
          good stored = Map.keysSet (Map.filter (not . isRemoved . view #body) stored)
          removedIn page = Set.fromList [post ^. #postId | post <- page ^. #posts, isRemoved (post ^. #body)]
      cover 20 "a stored post is removed" (or (zipWith (\stored (_, page) -> not (Set.disjoint (good stored) (removedIn page))) stores pages))
      annotateShow stores
      assert (and (zipWith (\old new -> good old `Set.isSubsetOf` good new) stores (drop 1 stores)))
      [q | (result, _) <- pages, change <- Map.elems (result ^. #feeds), q <- change ^. #passed, isRemoved (qualifiedPost q ^. #body)] === []
  ]
  where
    passedOf (_, _, _, result, _) = passedPosts result
    passedPosts result = [qualifiedPost q ^. #postId | change <- Map.elems (result ^. #feeds), q <- change ^. #passed]
    knownPosts state = concatMap (Map.keys . view #qualified) (Map.elems (state ^. #feeds))
    staysInHot (now, Round _ _ response, state, result, _) = case (result ^. #job, response, result ^. #poll . #failure) of
      (Job _ _ Hot, Right page, Nothing) ->
        or [diffUTCTime now time >= days 7 | feed <- Map.elems (state ^. #feeds), (post, time) <- Map.toList (feed ^. #qualified), post `elem` map (view #postId) (page ^. #posts)]
      _ -> False
    failsWithPosts (_, _, state, result, _) = isJust (result ^. #poll . #failure) && not (null (knownPosts state))

admitTests :: [TestTree]
admitTests =
  [ testCase "routine requests stop at 100 left, first requests at 5" $
      [(priority, left) | priority <- [Waiting, Routine], left <- [4, 5, 6, 99, 100, 101], admit start (Budget left soon) priority == Go]
        @?= [(Waiting, 6), (Waiting, 99), (Waiting, 100), (Waiting, 101), (Routine, 101)],
    testCase "a reset time more than 15 minutes ahead is ignored" $
      [admit start (Budget 0 (after (minutes 15 + more))) Waiting | more <- [0, 1]]
        @?= [WaitUntil (after (minutes 15)), Go],
    testProperty "a pause ends at the reset and is never longer than 15 minutes" . property $ do
      budget <- forAll (Budget <$> Gen.int (Range.linear 0 150) <*> genTime)
      now <- forAll ((`addUTCTime` (budget ^. #resetsAt)) . fromIntegral <$> Gen.int (Range.linearFrom 0 (-1200) 1200))
      priority <- forAll Gen.enumBounded
      cover 10 "the reset is over" (now >= budget ^. #resetsAt)
      case admit now budget priority of
        Go -> cover 10 "go" True
        WaitUntil time -> do
          cover 5 "wait" True
          assert (now < time && diffUTCTime time now <= minutes 15)
          admit time budget priority === Go,
    testProperty "a first request may go whenever a routine one may" . property $ do
      budget <- forAll (Budget <$> Gen.int (Range.linear 0 150) <*> pure soon)
      cover 10 "only the first request" (admit start budget Waiting == Go && admit start budget Routine /= Go)
      assert (admit start budget Routine /= Go || admit start budget Waiting == Go)
  ]
  where
    soon = after (minutes 5)

isComingTests :: [TestTree]
isComingTests =
  [ testCase "a new feed, also of a source that is polled already" $
      map (coming start Nothing) [newSource start [percent 60], addFeed (percent 60) (polled & #feeds .~ mempty)] @?= [True, True],
    testCase "not a feed that had its first round, even if another one waits" $
      coming start Nothing (addFeed (percent 80) polled) @?= False,
    testCase "not a feed or source that is unknown" $
      [isComing start Nothing states key | (states, key) <- [([addFeed (percent 80) polled], emacs60), ([], emacs60), ([newSource start [percent 60]], FeedKey (sub "vim") (percent 60))]]
        @?= [False, False, False],
    testCase "not while the source is missing or private, until the next daily attempt" $
      [ coming (after (hours time)) Nothing (addFeed (percent 60) (snd (runRound start TopMonth (Left problem) (newSource start []))))
      | problem <- [Missing, Private],
        time <- [0, 23, 25]
      ]
        @?= [False, False, True, False, False, True],
    testCase "not while the budget is used up, even for first requests" $
      [coming start (Just (Budget left (after (minutes 5)))) (newSource start [percent 60]) | left <- [5, 6]] @?= [False, True]
  ]
  where
    emacs60 = FeedKey (sub "emacs") (percent 60)
    coming now budget state = isComing now budget [state] emacs60

after :: NominalDiffTime -> UTCTime
after = (`addUTCTime` start)

-- | A source that has been running for a while.
polled :: SourceState Known
polled = polledAt start

polledAt :: UTCTime -> SourceState Known
polledAt now =
  newSource start [percent 60]
    & #average ?~ Average 100
    & #polls .~ Map.fromList [(listing, Poll now (Just now) Nothing) | listing <- [Hot, TopMonth]]
    & #feeds . ix (percent 60) . #waiting .~ False

addFeed :: Rule -> SourceState Known -> SourceState Known
addFeed rule state = state & #feeds . at rule ?~ newFeed start

simulate :: NominalDiffTime -> (Listing -> Either RedditError Page) -> SourceState Known -> [(UTCTime, Listing)]
simulate = simulateFrom start

-- | What runs if the poller wakes up every minute, starting one minute later.
simulateFrom :: UTCTime -> NominalDiffTime -> (Listing -> Either RedditError Page) -> SourceState Known -> [(UTCTime, Listing)]
simulateFrom from duration respond state = concat (snd (mapAccumL wake state times))
  where
    times = takeWhile (<= addUTCTime duration from) (iterate (addUTCTime (minutes 1)) (addUTCTime (minutes 1) from))
    wake old now = let (ran, new) = runDue now respond old in (new, map (now,) ran)
