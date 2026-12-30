{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Random sequences of what can happen to a running siphon, compared with a
-- model. The model does not predict requests: it looks at those that Reddit got
-- and knows what has to follow from the answers.
module Siphon.SequenceTest (tests) where

import Control.Applicative ((<|>))
import Control.Lens (view, (%~), (&), (.~), (?~), (^.))
import Control.Monad (when)
import Data.Foldable (for_)
import Data.Generics.Labels ()
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (mapAccumL, sort, tails)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, diffUTCTime)
import GHC.Generics (Generic)
import Hedgehog (Gen, PropertyT, annotateShow, assert, cover, diff, evalIO, footnoteShow, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Siphon.FakeWorld
import Siphon.Gen hiding (save)
import Siphon.Health
import Siphon.Poller
import Siphon.Reddit
import Siphon.Rule
import Siphon.Schedule (Budget (..), Job (..), Listing (..), Priority (..))
import Siphon.Signal
import Siphon.Store
import Siphon.TempDatabase
import Siphon.Types
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

data Command
  = RequestFeed FeedKey
  | -- | Asleep.
    Advance NominalDiffTime
  | RedditReturns Scenario
  | -- | Until nothing is due or the limits allow no more.
    PollRound
  | -- | Opens the same file.
    Restart
  deriving (Show, Eq)

data Scenario
  = -- | In hot and top of the week, with their scores. The average is always 100.
    Posts [(Text, Int)]
  | Refuses RedditError
  | -- | One 429 with this reset, then as before.
    TooManyRequests NominalDiffTime
  | -- | As before, but with only this many requests left.
    RunsLow Int
  deriving (Show, Eq)

-- | Mostly made of short scenes, as purely random commands rarely lead anywhere.
-- A failing sequence is shortened command by command.
genCommands :: Gen [Command]
genCommands = Gen.shrink withoutOne ((RequestFeed (FeedKey (sub "emacs") (percent 60)) :) . concat <$> Gen.list (Range.linear 4 12) genScene)
  where
    withoutOne commands = [take n commands <> drop (n + 1) commands | n <- [1 .. length commands - 1]]
    genScene =
      Gen.frequency
        [ (4, genNews genPause),
          (2, (<>) <$> genNews (pure (days 7)) <*> genNews (pure (hours 1))),
          (2, (\rounds -> RedditReturns (Refuses (Unavailable "timeout")) : concat (replicate rounds [Advance (hours 1), PollRound])) <$> Gen.int (Range.linear 1 4)),
          (1, (\err pause -> [RedditReturns (Refuses err), Advance pause, PollRound]) <$> Gen.element [Missing, Private, Unauthorized] <*> genPause),
          (2, (\reset more -> [RedditReturns (TooManyRequests reset), Advance (hours 2), PollRound] <> more) <$> Gen.element [minutes 1, minutes 10, minutes 15] <*> Gen.choice [pure [Restart, PollRound], genAnything]),
          (2, (\left key more -> [Advance (hours 2), RedditReturns (RunsLow left), PollRound, RequestFeed key, PollRound] <> more) <$> Gen.element [6, 8, 100, 101, 103] <*> genKey <*> genAnything),
          (3, genAnything)
        ]
    genNews = liftA2 (\posts pause -> [RedditReturns (Posts posts), Advance pause, PollRound]) genPosts
    genAnything =
      Gen.list (Range.linear 1 4) . Gen.frequency $
        [ (4, pure PollRound),
          (1, Advance <$> genPause),
          (3, RequestFeed <$> genKey),
          (2, pure Restart)
        ]
    genKey = FeedKey . sub <$> Gen.element ["emacs", "haskell", "lisp", "nixos", "vim"] <*> Gen.element [percent 60, percent 110]
    genPause = Gen.element [minutes 1, minutes 5, hours 1, hours 2, hours 13, days 3, days 7]
    genPosts = Gen.subsequence ["a", "b", "c"] >>= traverse (\name -> (name,) <$> Gen.element [10, 59, 60, 100, 110])

-- * The real thing

-- | What can be seen after a command.
data Observation = Observation
  { command :: Command,
    time :: UTCTime,
    -- | During the command.
    requests :: [Requested],
    visible :: Map FeedKey [PostId],
    pending :: Set FeedKey,
    failedRounds :: Map (Source, Listing) Int,
    alarms :: Health
  }
  deriving (Show, Generic)

data Service = Service
  { posts :: [(Text, Int)],
    refusal :: Maybe RedditError,
    limit :: Maybe NominalDiffTime,
    window :: Budget
  }
  deriving (Generic)

execute :: [Command] -> IO [Observation]
execute commands = withDatabase $ \_ database -> do
  service <- newIORef (Service [] Nothing Nothing (Budget 1000 (addUTCTime 600 start)))
  world <- newWorld (serve service)
  keys <- newIORef mempty
  let go todo = do
        (done, left) <- withProcess world database $ \process -> do
          troubles <- newIORef noTroubles
          let (now, later') = break (== Restart) (drop 1 todo)
              act command = do
                before <- length <$> requested world
                case command of
                  RequestFeed key -> requestFeed process key >> modifyIORef' keys (Set.insert key)
                  Advance duration -> suspend world duration
                  RedditReturns scenario -> wallClock world >>= \now' -> modifyIORef' service (change now' scenario)
                  PollRound -> readIORef troubles >>= poller process . pollDue >>= writeIORef troubles . fst
                  Restart -> pure ()
                observe world process keys command . drop before =<< requested world
          (,later') <$> traverse act (take 1 todo <> now)
        if null left then pure done else (done <>) <$> go left
  go commands

observe :: World -> Process -> IORef (Set FeedKey) -> Command -> [Requested] -> IO Observation
observe world process requestedKeys command new = do
  now <- wallClock world
  keys <- Set.toList <$> readIORef requestedKeys
  server process $ do
    shown <- traverse (\key -> (key,) . map (view #postId . qualifiedPost) <$> readFeed key now) keys
    states <- loadStates
    health <- assess now states <$> sinceLastTick
    pure
      Observation
        { command = command,
          time = now,
          requests = new,
          visible = Map.fromList shown,
          pending = Set.fromList [FeedKey (state ^. #source) rule | state <- states, (rule, feed) <- Map.toList (state ^. #feeds), feed ^. #waiting],
          failedRounds =
            Map.fromList
              [ ((state ^. #source, listing), failure ^. #rounds)
              | state <- states,
                (listing, poll) <- Map.toList (state ^. #polls),
                Just failure <- [poll ^. #failure]
              ],
          alarms = health
        }

change :: UTCTime -> Scenario -> Service -> Service
change now scenario service = case scenario of
  Posts listed -> service & #posts .~ listed & #refusal .~ Nothing
  Refuses err -> service & #refusal ?~ err
  TooManyRequests reset -> service & #limit ?~ reset
  RunsLow left -> service & #window .~ Budget left (addUTCTime 600 now)

serve :: IORef Service -> Reply
serve ref now (Job _ _ listing) = atomicModifyIORef' ref $ \service ->
  let window
        | Just reset <- service ^. #limit = Budget 0 (addUTCTime reset now)
        | service ^. #window . #resetsAt <= now = Budget 1000 (addUTCTime 600 now)
        | otherwise = service ^. #window
      used = window & #remaining %~ subtract 1
      page = pageOf [withScore score (samplePost name) | (name, score) <- listed]
      listed = case listing of
        TopMonth -> [("month", 100)]
        Hot -> service ^. #posts
        -- They were all created at the start.
        TopWeek -> if diffUTCTime now start < days 7 then service ^. #posts else []
      respond left result = (service & #limit .~ Nothing & #window .~ left, (0.2, Response result (Just left)))
   in if window ^. #remaining <= 0
        then respond window (Left RateLimited)
        else case service ^. #refusal of
          Just (Unavailable message) -> (service, (0.2, Response (Left (Unavailable message)) Nothing))
          Just err -> respond used (Left err)
          Nothing -> respond used (Right page)

-- * The model

-- | One or more requests for the same job.
data Round = Round
  { job :: Job,
    began :: UTCTime,
    result :: Either RedditError Page
  }
  deriving (Show, Generic)

-- | The rounds during each command. 'Left' if a retry is missing or comes at the
-- wrong time.
roundsOf :: [Observation] -> Either Text [[Round]]
roundsOf = go False start
  where
    go _ _ [] = Right []
    go outage began (observation : later') = do
      (rounds, outage') <- split (outage && observation ^. #command /= Restart) began (observation ^. #requests)
      (rounds :) <$> go outage' (observation ^. #time) later'

    split outage _ [] = Right ([], outage)
    split outage began attempts = do
      (final, rest) <- lastAttempt (if outage then [] else [1, 2, 4]) attempts
      let result = final ^. #response . #result
          outage' = case result of
            Right _ -> False
            Left (Unavailable _) -> True
            Left _ -> outage
      (rounds, outage'') <- split outage' (final ^. #ended) rest
      pure (Round (final ^. #job) began result : rounds, outage'')

    lastAttempt _ [] = Left "no attempt"
    lastAttempt (pause : pauses) (attempt : rest)
      | Left (Unavailable _) <- attempt ^. #response . #result = case rest of
          next : _ | next ^. #job == attempt ^. #job, diffUTCTime (next ^. #began) (attempt ^. #ended) == pause -> lastAttempt pauses rest
          _ -> Left "a retry is missing"
    lastAttempt _ (attempt : rest) = Right (attempt, rest)

data Model = Model
  { -- | When each post passed.
    passed :: Map FeedKey (Map PostId UTCTime),
    averages :: Set Source,
    failing :: Map (Source, Listing) Int
  }
  deriving (Show, Generic)

runModel :: [(Observation, [Round])] -> [Model]
runModel = drop 1 . scanl step (Model mempty mempty mempty)
  where
    step model (observation, rounds) = foldl' runRoundInModel (added (observation ^. #command) model) rounds
    added (RequestFeed key) = #passed %~ Map.insertWith (\_ old -> old) key mempty
    added _ = id

runRoundInModel :: Model -> Round -> Model
runRoundInModel model (Round (Job _ source listing) now result) = case result of
  Left _ -> model & #failing %~ Map.insertWith (+) (source, listing) 1
  Right page -> succeeded page model & #failing %~ Map.delete (source, listing)
  where
    succeeded page
      | listing == TopMonth = #averages %~ Set.insert source
      | otherwise = #passed %~ Map.mapWithKey (update page)
    update page key@(FeedKey feedSource _) known
      | feedSource /= source = known
      | otherwise = Map.filterWithKey (\post time -> isShown now time || listing /= Hot || post `elem` listed) (known <> new)
      where
        listed = map (view #postId) (page ^. #posts)
        new = Map.fromList [(post ^. #postId, now) | source `Set.member` (model ^. #averages), post <- page ^. #posts, passes key (post ^. #score)]
    passes (FeedKey _ (Threshold (Percent n))) (Score score) = score >= fromIntegral n

isShown :: UTCTime -> UTCTime -> Bool
isShown now time = diffUTCTime now time < days 7

-- * The properties

tests :: TestTree
tests =
  testGroup
    "Sequences"
    [ testProperty "of requests, sleep, outages, rounds and restarts" . property $ do
        commands <- forAll genCommands
        trace <- evalIO (execute commands)
        for_ trace footnoteShow
        coverSituations trace
        limitsHold (concatMap (view #requests) trace)
        for_ (zip trace (drop 1 trace)) (uncurry sleepAndRestartChangeNothing)
        postsComeBackOnlyIfTheyHadLeft trace
        for_ (drop 1 (scanl (flip (:)) [] trace)) nothingIsLeft
        rounds <- either (\problem -> annotateShow problem >> fail "wrong retries") pure (roundsOf trace)
        for_ (zip trace (runModel (zip trace rounds))) $ \(observation, model) -> do
          annotateShow model
          fmap sort (observation ^. #visible) === fmap (Map.keys . Map.filter (isShown (observation ^. #time))) (model ^. #passed)
          observation ^. #failedRounds === model ^. #failing
    ]

-- | Also across restarts.
limitsHold :: [Requested] -> PropertyT IO ()
limitsHold requests = do
  for_ (zip requests (drop 1 requests)) $ \(before, next) ->
    diff (diffUTCTime (next ^. #began) (before ^. #began)) (>=) 1
  for_ (zip (scanl newest Nothing requests) requests) $ \(budget, request) -> do
    annotateShow (budget, request)
    assert (allows (request ^. #began) budget (priorityOf request))

newest :: Maybe Budget -> Requested -> Maybe Budget
newest budget request = request ^. #response . #budget <|> budget

allows :: UTCTime -> Maybe Budget -> Priority -> Bool
allows now budget priority = case budget of
  Just (Budget left reset) | now < reset -> left > (if priority == Waiting then 5 else 100)
  _ -> True

priorityOf :: Requested -> Priority
priorityOf request = let Job priority _ _ = request ^. #job in priority

sleepAndRestartChangeNothing :: Observation -> Observation -> PropertyT IO ()
sleepAndRestartChangeNothing before after = case after ^. #command of
  Restart -> do
    before ^. #visible === after ^. #visible
    before ^. #failedRounds === after ^. #failedRounds
    before ^. #alarms === after ^. #alarms
  Advance _ -> when (before ^. #alarms == Healthy) $ after ^. #alarms === Healthy
  _ -> pure ()

-- | Elfeed has it already, and would not show it as new.
postsComeBackOnlyIfTheyHadLeft :: [Observation] -> PropertyT IO ()
postsComeBackOnlyIfTheyHadLeft trace =
  for_ (comebacks trace) $ \(FeedKey source _, post, away) -> do
    annotateShow (source, post)
    assert (any (any (hotWithout source post) . view #requests) away)
  where
    hotWithout source post request = case (request ^. #job, request ^. #response . #result) of
      (Job _ source' Hot, Right page) -> source' == source && post `notElem` map (view #postId) (page ^. #posts)
      _ -> False

-- | Posts that are shown again, and what happened since they were shown last.
comebacks :: [Observation] -> [(FeedKey, PostId, [Observation])]
comebacks trace = concat (snd (mapAccumL look mempty (zip [0 :: Int ..] trace)))
  where
    look lastShown (n, observation) =
      let shown = Set.fromList [(key, post) | (key, posts) <- Map.toList (observation ^. #visible), post <- posts]
          back = [(key, post, take (n - before) (drop (before + 1) trace)) | (key, post) <- Set.toList shown, Just before <- [Map.lookup (key, post) lastShown], before < n - 1]
       in (Map.fromSet (const n) shown <> lastShown, back)

-- | Without this, a poller that does nothing would pass. Given the past, the
-- newest first.
nothingIsLeft :: [Observation] -> PropertyT IO ()
nothingIsLeft [] = pure ()
nothingIsLeft past@(observation : _) = when (observation ^. #command == PollRound) $ do
  when (allows now budget Waiting) $
    -- Siphon asks for a missing subreddit once a day, whoever wants it.
    [key | key@(FeedKey source _) <- Set.toList (observation ^. #pending), not (any (isInaccessible source) requests)] === []
  when (allows now budget Routine) $
    for_ (Set.fromList [source | Observation {command = RequestFeed (FeedKey source _), time} <- past, age time < days 30]) $ \source -> do
      annotateShow source
      assert (any (isInaccessible source) requests || any (isRecent source) requests)
  where
    now = observation ^. #time
    age = diffUTCTime now
    requests = concatMap (view #requests) (reverse past)
    budget = foldl' newest Nothing requests
    isInaccessible source request =
      sourceOf request == source && request ^. #response . #result `elem` [Left Missing, Left Private] && age (request ^. #began) < days 1
    isRecent source request =
      sourceOf request == source && listingOf request == Hot && age (request ^. #began) < hours 1
    sourceOf request = let Job _ source _ = request ^. #job in source
    listingOf request = let Job _ _ listing = request ^. #job in listing

-- | That the sequences get to the interesting places.
coverSituations :: [Observation] -> PropertyT IO ()
coverSituations trace = do
  cover 30 "a round after a long sleep" $
    or [duration >= hours 13 && hasRequests next | (Observation {command = Advance duration}, next) <- zip trace (drop 1 trace)]
  cover 10 "an outage of several rounds" $
    any (any (>= 3) . view #failedRounds) trace
  cover 1 "a restart and a round during the pause after a 429" $
    or [any (isRoundBefore reset) next | (Observation {command = Restart}, Budget 0 reset, next) <- limited]
  cover 1 "a new feed is served during a routine pause" $
    or
      [ any (any (isServedBefore reset source) . view #requests) next
      | (Observation {command = RequestFeed key@(FeedKey source _), pending}, Budget left reset, next) <- limited,
        key `Set.member` pending,
        left > 5 && left <= 100
      ]
  cover 5 "a post is shown for all of its 7 days" $
    or [not (shownIn before `Set.isSubsetOf` shownIn after) | (before, after) <- zip trace (drop 1 trace)]
  cover 1 "a post comes back" $
    not (null (comebacks trace))
  where
    hasRequests = not . null . view #requests
    shownIn observation = Set.fromList [(key, post) | (key, posts) <- Map.toList (observation ^. #visible), post <- posts]
    budgets = scanl (\budget observation -> foldl' newest budget (observation ^. #requests)) Nothing trace
    limited =
      [ (observation, budget, next)
      | (observation : next, Just budget) <- zip (tails trace) budgets,
        observation ^. #time < budget ^. #resetsAt
      ]
    isRoundBefore reset observation = observation ^. #command == PollRound && observation ^. #time < reset
    isServedBefore reset source request = request ^. #began < reset && (request ^. #job & \(Job priority source' _) -> priority == Waiting && source' == source)
