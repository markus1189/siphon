{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}

module Siphon.PollerTest (tests) where

import Control.Concurrent.Async (AsyncCancelled (AsyncCancelled), cancel, waitCatch, withAsync)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (ErrorCall (ErrorCall), fromException, throwIO, try)
import Control.Lens (view, (&), (?~), (^.))
import Control.Monad (void)
import Data.Foldable (for_, traverse_)
import Data.Generics.Labels ()
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime, addUTCTime, diffUTCTime)
import Database.SQLite.Simple (SQLError (SQLError), execute_, withConnection)
import Effectful.Log (LogLevel (..), LogMessage (lmLevel, lmMessage))
import Siphon.Clock qualified as Clock
import Siphon.FakeWorld
import Siphon.Gen hiding (save)
import Siphon.Health
import Siphon.Reddit
import Siphon.Rule
import Siphon.Schedule
import Siphon.Signal
import Siphon.Store
import Siphon.TempDatabase
import Siphon.Types
import Test.Tasty (TestTree, localOption, mkTimeout, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))

tests :: TestTree
tests =
  -- With a fake clock, a loop that should have ended goes on forever.
  localOption (mkTimeout 60_000_000) . testGroup "Poller" $
    [ testGroup "order" orderTests,
      testGroup "limits" limitTests,
      testGroup "retries" retryTests,
      testGroup "sign of life" tickTests,
      testGroup "log" logTests,
      testGroup "exceptions" exceptionTests
    ]

orderTests :: [TestTree]
orderTests =
  [ testCase "a new feed: the average first, which the posts need" $ withWorld $ \world process -> do
      requestFeed process emacs60 >>= (@?= Pending)
      ran <- during world (runFor world 30 process)
      ran @?= [(1, Waiting, "emacs", TopMonth), (2, Waiting, "emacs", Hot)]
      requestFeed process emacs60 >>= (@?= Ready)
      shown process emacs60 >>= (@?= [PostId "a"]),
    testCase "a feed that is added during a round comes next" $ withWorld $ \world process -> do
      traverse_ (requestFeed process) [feed "a", feed "b"]
      later world 1.1 (void (requestFeed process (feed "z")))
      ran <- during world (runFor world 30 process)
      -- Sorted by source, but the average of z is still missing when a ends.
      map (\(time, _, name, _) -> (time, name)) ran @?= [(1, "a"), (2, "a"), (3, "b"), (4, "b"), (5, "z"), (6, "z")],
    testCase "a feed that is added during a routine round goes before the others" $ withWorld $ \world process -> do
      settle world process [feed "a", feed "b", feed "c"]
      later world 0.05 (void (requestFeed process (feed "z")))
      ran <- during world (runFor world 30 process)
      ran @?= [(0, Routine, "a", Hot), (1, Waiting, "z", TopMonth), (2, Waiting, "z", Hot), (3, Routine, "b", Hot), (4, Routine, "c", Hot)],
    testCase "a feed that is added when the poller has just seen nothing to do is not left for the next minute" $ withWorld $ \world process -> do
      afterLoading world (void (requestFeed process emacs60))
      ran <- during world (runFor world 30 process)
      ran @?= [(1, Waiting, "emacs", TopMonth), (2, Waiting, "emacs", Hot)],
    testCase "a feed that is added while the poller waits is not left for the next minute" $ withWorld $ \world process -> do
      later world 20 (void (requestFeed process emacs60))
      ran <- during world (runFor world 30 process)
      ran @?= [(20, Waiting, "emacs", TopMonth), (21, Waiting, "emacs", Hot)],
    testCase "a round is saved when it is announced" $ withWorld $ \world process -> do
      _ <- requestFeed process emacs60
      seen <- newIORef []
      whenAnnounced world (requestFeed process emacs60 >>= \registration -> modifyIORef' seen (<> [registration]))
      runFor world 30 process
      readIORef seen >>= (@?= [Pending, Ready]),
    testCase "after a suspend it catches up within a minute" $ withWorld $ \world process -> do
      settle world process [emacs60]
      later world 200 (suspend world (hours 8))
      ran <- during world (runFor world 260 process)
      -- The first one is from the time before. The night began 20 seconds into
      -- the wait of a minute, which goes on for the other 40.
      map (\(time, _, _, listing) -> (time, listing)) ran @?= [(0, Hot), (240 + hours 8, Hot)],
    testCase "a night during a request still counts as a gap" $ withWorld $ \world process -> do
      settle world process [emacs60]
      later world 0.05 (suspend world (hours 13))
      ran <- during world (runFor world 30 process)
      map (\(_, _, _, listing) -> listing) ran @?= [Hot, TopWeek, Hot]
  ]

limitTests :: [TestTree]
limitTests =
  [ testCase "a new feed does not wait for a routine pause" $ withWorld $ \world process -> do
      settle world process [feed "a", feed "b"]
      begin <- wallClock world
      play world =<< inOrder [with (Budget 100 (addUTCTime (minutes 10) begin)) good, with (Budget 99 (addUTCTime (minutes 10) begin)) good]
      later world 90 (void (requestFeed process (feed "z")))
      ran <- during world (runFor world (minutes 11) process)
      ran @?= [(0, Routine, "a", Hot), (90, Waiting, "z", TopMonth), (91, Waiting, "z", Hot), (600, Routine, "b", Hot)],
    testCase "the last 5 requests are kept even from new feeds" $ withWorld $ \world process -> do
      traverse_ (requestFeed process . feed) ["a", "b", "c"]
      let reset = addUTCTime (minutes 10) start
      play world =<< inOrder [with (Budget left reset) good | left <- [7, 6, 5]]
      later world 60 (play world (always good))
      ran <- during world (runFor world (minutes 11) process)
      map (\(time, _, name, _) -> (time, name)) ran @?= [(1, "a"), (2, "a"), (3, "b"), (600, "b"), (601, "c"), (602, "c")],
    testCase "a pause survives a restart, even if the round could not be saved" $ withWorldAt $ \path world restart -> do
      restart $ \process -> do
        settle world process [feed "a", feed "b"]
        begin <- wallClock world
        play world (always (with (Budget 0 (addUTCTime (minutes 10) begin)) (failing RateLimited)))
        withConnection path $ \conn -> execute_ conn "CREATE TRIGGER failure BEFORE INSERT ON rounds BEGIN SELECT RAISE(ABORT, 'failure'); END"
        failsInDatabase (runFor world 30 process)
        withConnection path $ \conn -> execute_ conn "DROP TRIGGER failure"
        play world (always good)
      ran <- during world (restart (runFor world (minutes 11)))
      -- The crash took 0.1 seconds of the 10 minutes.
      map (\(time, _, name, _) -> (time, name)) ran @?= [(599, "a"), (600, "b")],
    testCase "requests start at least a second apart" $ withWorld $ \world process -> do
      traverse_ (requestFeed process . feed) ["a", "b", "c"]
      play world =<< inOrder [(duration, snd good) | duration <- [0.1, 0.9, 1, 1.5, 0]]
      ran <- requestsDuring world (runFor world 30 process)
      let starts = map (view #began) ran
      zipWith diffUTCTime (drop 1 starts) starts @?= [1, 1, 1, 1.5, 1],
    testCase "also if the clock is set back, and without waiting longer" $ withWorld $ \world process -> do
      traverse_ (requestFeed process) [feed "a"]
      later world 1.05 (suspend world (hours (-3)))
      ran <- during world (runFor world 30 process)
      map (\(time, _, _, listing) -> (time, listing)) ran @?= [(1, TopMonth), (2 - hours 3, TopMonth), (3 - hours 3, Hot)],
    testCase "also across a restart" $ withWorldAt $ \_ world restart -> do
      restart $ \process -> requestFeed process (feed "a") >> runFor world 1.2 process
      _ <- restart (\process -> requestFeed process (feed "b"))
      restart (runFor world 30)
      starts <- map (view #began) <$> requested world
      assertBool (show starts) (length starts == 4 && all (>= 1) (zipWith diffUTCTime (drop 1 starts) starts))
  ]

retryTests :: [TestTree]
retryTests =
  [ testCase "1, 2 and 4 seconds after each failed request" $ withWorld $ \world process -> do
      _ <- requestFeed process emacs60
      play world =<< inOrder [timedOut, timedOut, timedOut, good]
      ran <- requestsDuring world (runFor world 200 process)
      let first = take 4 ran
      map (view #job) first @?= replicate 4 (Job Waiting emacs TopMonth)
      zipWith (\next before -> diffUTCTime (next ^. #began) (before ^. #ended)) (drop 1 first) first @?= [1, 2, 4]
      shown process emacs60 >>= (@?= [PostId "a"])
      failedRoundsOf process >>= (@?= [0, 0]),
    testCase "one attempt for each job during an outage, until one succeeds" $ withWorld $ \world process -> do
      settle world process (map feed ["a", "b", "c", "d", "e"])
      play world =<< inOrder (replicate 6 timedOut <> [good] <> replicate 4 timedOut <> [good])
      ran <- during world (runFor world (minutes 10) process)
      map (\(_, _, name, _) -> name) ran @?= ["a", "a", "a", "a", "b", "c", "d", "e", "e", "e", "e"],
    testCase "a job counts once, however many attempts it had" $ withWorld $ \world process -> do
      play world (always timedOut)
      for_ [1 .. 3 :: Int] $ \_ -> do
        _ <- requestFeed process emacs60
        runFor world (minutes 5) process
        suspend world (hours 1)
      failedRoundsOf process >>= (@?= [3, 3]),
    testGroup
      "none after another error"
      [ testCase (show err) $ withWorld $ \world process -> do
          settle world process [emacs60]
          play world (always (failing err))
          ran <- during world (runFor world 30 process)
          map (\(_, _, _, listing) -> listing) ran @?= [Hot]
      | err <- [Missing, Private, Unauthorized]
      ],
    testCase "none if the budget has run low, which ends the round" $ withWorld $ \world process -> do
      settle world process [feed "a", feed "b"]
      begin <- wallClock world
      play world =<< inOrder [with (Budget 100 (addUTCTime (minutes 10) begin)) timedOut, good]
      ran <- during world (runFor world (minutes 11) process)
      map (\(time, _, name, _) -> (time, name)) ran @?= [(0, "a"), (600, "b")]
      failedRoundsOf process >>= (@?= [1, 0, 0, 0])
  ]
  where
    failedRoundsOf process = do
      states <- poller process loadStates
      pure [maybe 0 (view #rounds) (poll ^. #failure) | state <- states, poll <- foldMap pure (state ^. #polls)]

tickTests :: [TestTree]
tickTests =
  [ testCase "a pause of 15 minutes does not look like a stuck poller" $ withWorld $ \world process -> do
      settle world process [feed "a", feed "b"]
      begin <- wallClock world
      play world (always (with (Budget 0 (addUTCTime (minutes 15) begin)) (failing RateLimited)))
      silences <- longestSilence world (runFor world (minutes 15) process)
      assertBool (show silences) (silences <= minutes 1)
      healthOf process >>= (@?= Healthy),
    testCase "nor does an outage in which every request times out" $ withWorld $ \world process -> do
      traverse_ (requestFeed process . feed . Text.singleton) ['a' .. 't']
      play world (always (30, snd timedOut))
      silences <- longestSilence world (runFor world (minutes 30) process)
      assertBool (show silences) (silences <= minutes 1)
      healthOf process >>= (@?= Healthy),
    testCase "nor does a night asleep, before the poller has woken up" $ withWorld $ \world process -> do
      settle world process [emacs60]
      seen <- healthAt world process [(100, suspend world (hours 8))]
      runFor world (minutes 5) process
      readIORef seen >>= (@?= [Healthy]),
    testCase "a poller that hangs for more than 10 minutes does" $ withWorld $ \world process -> do
      settle world process [emacs60]
      play world (always (minutes 12, snd good))
      seen <- healthAt world process [(minutes 10, pure ()), (minutes 11, pure ())]
      runFor world (minutes 13) process
      readIORef seen >>= (@?= [Healthy, Unhealthy (pure "The poller has not woken up for 11 minutes")])
      healthOf process >>= (@?= Healthy)
  ]
  where
    longestSilence :: World -> IO () -> IO NominalDiffTime
    longestSilence world action = do
      before <- length <$> ticks world
      action
      times <- drop (before - 1) <$> ticks world
      pure (maximum (zipWith (-) (drop 1 times) times))

    healthAt :: World -> Process -> [(NominalDiffTime, IO ())] -> IO (IORef [Health])
    healthAt world process moments = do
      seen <- newIORef []
      for_ moments $ \(time, action) -> later world time $ do
        action
        health <- healthOf process
        modifyIORef' seen (<> [health])
      pure seen

healthOf :: Process -> IO Health
healthOf process = server process (assess <$> Clock.now <*> loadStates <*> sinceLastTick)

logTests :: [TestTree]
logTests =
  [ testCase "one line for each round" $ withWorld $ \world process -> do
      _ <- requestFeed process emacs60
      play world =<< inOrder [good, with (Budget 870 (addUTCTime 300 start)) good]
      runFor world 30 process
      linesOf world
        >>= ( @?=
                [ (LogInfo, "r/emacs, top of the month: 0 new posts in 1.1 s"),
                  (LogInfo, "r/emacs, hot: 1 new post in 1.0 s, 870 requests left")
                ]
            ),
    testGroup
      "the reason of a failure"
      [ testCase (Text.unpack reason) $ withWorld $ \world process -> do
          settle world process [emacs60]
          play world (always (with (Budget 870 (addUTCTime (days 1) start)) answer))
          during' <- linesDuring world (runFor world 30 process)
          during' @?= [(LogAttention, "r/emacs, hot: failed after " <> duration <> " s, 870 requests left: " <> reason)]
      | (answer, duration, reason) <-
          [ (failing Missing, "0.1", "subreddit does not exist"),
            (failing Private, "0.1", "subreddit is not accessible"),
            (failing Unauthorized, "0.1", "Reddit rejects the login"),
            (failing RateLimited, "0.1", "rate limit exceeded"),
            (failing (Unavailable "HTTP 503"), "7.4", "HTTP 503")
          ]
      ],
    testCase "posts that were skipped, with their errors" $ withWorld $ \world process -> do
      settle world process [emacs60]
      let broken = [DecodeError (Just (PostId "x")) "no title", DecodeError Nothing "no ID"]
          page = Page (samplePosts 30) broken
      play world (always (answering page))
      ran <- linesDuring world (runFor world 30 process)
      drop 1 ran
        @?= [ (LogInfo, "r/emacs, hot: skipped post x: no title"),
              (LogInfo, "r/emacs, hot: skipped post without an ID: no ID")
            ],
    testCase "not every post of a listing that cannot be decoded at all" $ withWorld $ \world process -> do
      settle world process [emacs60]
      play world (always (answering (Page [] (replicate 100 (DecodeError Nothing "broken")))))
      ran <- linesDuring world (runFor world 30 process)
      take 1 ran @?= [(LogAttention, "r/emacs, hot: failed after 0.1 s: 100 of 100 posts could not be decoded")]
      drop 6 ran @?= [(LogInfo, "r/emacs, hot: skipped 95 more posts")],
    testGroup
      "a problem of all sources stands out once"
      [ testCase (show err) $ withWorld $ \world process -> do
          settle world process (map (feed . Text.singleton) ['a' .. 'f'])
          play world (always (failing err))
          ran <- linesDuring world (for_ [1 .. 5 :: Int] (\_ -> runFor world (minutes 59) process >> suspend world (hours 1)))
          assertBool (show (length ran)) (length ran >= 60)
          -- One for each start of siphon.
          length (filter ((/= LogTrace) . fst) ran) @?= 5
      | err <- [Unauthorized, Unavailable "timeout"]
      ],
    testCase "a second outage stands out again" $ withWorld $ \world process -> do
      settle world process (map feed ["a", "b", "c", "d", "e"])
      play world =<< inOrder (replicate 5 timedOut <> [good] <> replicate 5 timedOut)
      ran <- linesDuring world (runFor world 50 process)
      map fst ran @?= [LogAttention, LogTrace, LogInfo, LogAttention, LogTrace],
    testCase "a subreddit's own problem stands out also during an outage" $ withWorld $ \world process -> do
      settle world process (map feed ["a", "b", "c"])
      play world =<< inOrder [failing Unauthorized, failing Missing, failing Private]
      ran <- linesDuring world (runFor world 50 process)
      map fst ran @?= replicate 3 LogAttention,
    testCase "nothing during a pause" $ withWorld $ \world process -> do
      settle world process [feed "a", feed "b"]
      begin <- wallClock world
      play world (always (with (Budget 0 (addUTCTime (minutes 10) begin)) (failing RateLimited)))
      ran <- linesDuring world (runFor world (minutes 9) process)
      length ran @?= 1
  ]
  where
    linesOf world = map (\message -> (lmLevel message, lmMessage message)) <$> logged world
    linesDuring :: World -> IO () -> IO [(LogLevel, Text)]
    linesDuring world action = do
      before <- length <$> logged world
      action
      drop before <$> linesOf world

exceptionTests :: [TestTree]
exceptionTests =
  [ testCase "a bug ends the loop" $ withWorld $ \world process -> do
      _ <- requestFeed process emacs60
      play world (\_ _ -> throwIO (ErrorCall "bug"))
      outcome <- try (runFor world 30 process)
      outcome @?= Left (ErrorCall "bug"),
    testCase "a broken database ends the loop" $ withWorldAt $ \path world restart -> restart $ \process -> do
      _ <- requestFeed process emacs60
      later world 90 (withConnection path (`execute_` "DROP TABLE feeds"))
      failsInDatabase (runFor world (minutes 5) process),
    testGroup
      "it can be stopped"
      [ testCase name $ withWorld $ \world process -> do
          _ <- requestFeed process emacs60
          (reached, never) <- (,) <$> newEmptyMVar <*> newEmptyMVar
          prepare world (putMVar reached () >> takeMVar never)
          outcome <- withAsync (runFor world (minutes 5) process) $ \thread -> takeMVar reached >> cancel thread >> waitCatch thread
          either (\err -> fromException err @?= Just AsyncCancelled) (const (assertFailure "it went on")) outcome
          putMVar never ()
      | (name, prepare) <-
          [ ("during a request", \world block -> play world (\_ _ -> block >> pure good)),
            ("while it waits", (`later` 90))
          ]
      ]
  ]

-- * Helpers

emacs :: Source
emacs = sub "emacs"

emacs60 :: FeedKey
emacs60 = FeedKey emacs (percent 60)

feed :: Text -> FeedKey
feed name = FeedKey (sub name) (percent 60)

-- | A new database, and a Reddit where all is well.
withWorld :: (World -> Process -> IO a) -> IO a
withWorld action = withWorldAt $ \_ world restart -> restart (action world)

-- | Also gets the path of the database, and a way to start siphon on it.
withWorldAt :: (FilePath -> World -> (forall b. (Process -> IO b) -> IO b) -> IO a) -> IO a
withWorldAt action = withDatabase $ \path database -> do
  world <- newWorld (always good)
  action path world (withProcess world database)

-- | Gets the feeds through their first round and lets them become due again. The
-- minutes of their sources do not matter then.
settle :: World -> Process -> [FeedKey] -> IO ()
settle world process feeds = do
  traverse_ (requestFeed process) feeds
  runFor world (minutes 2) process
  suspend world (hours 2)

failsInDatabase :: IO () -> Assertion
failsInDatabase action =
  try action >>= \case
    Left (SQLError {}) -> pure ()
    Right () -> assertFailure "nothing failed"

shown :: Process -> FeedKey -> IO [PostId]
shown process key = map (view #postId . qualifiedPost) <$> server process (Clock.now >>= readFeed key)

requestsDuring :: World -> IO () -> IO [Requested]
requestsDuring world action = do
  before <- length <$> requested world
  action
  drop before <$> requested world

-- | The seconds since the beginning, rounded down, and what was requested.
during :: World -> IO () -> IO [(NominalDiffTime, Priority, Text, Listing)]
during world action = do
  begin <- wallClock world
  map (describe begin) <$> requestsDuring world action
  where
    describe begin one = case one ^. #job of
      Job priority (Sub name) listing -> (fromInteger (floor (diffUTCTime (one ^. #began) begin)), priority, subredditName name, listing)

always :: (NominalDiffTime, Response) -> Reply
always answer _ _ = pure answer

-- | The last one repeats.
inOrder :: [(NominalDiffTime, Response)] -> IO Reply
inOrder answers = do
  left <- newIORef answers
  pure (\_ _ -> atomicModifyIORef' left (\rest -> (if length rest > 1 then drop 1 rest else rest, head' rest)))
  where
    head' = foldr const (error "no answers")

good, timedOut :: (NominalDiffTime, Response)
good = answering (pageOf [samplePost "a"])
timedOut = failing (Unavailable "timeout")

answering :: Page -> (NominalDiffTime, Response)
answering page = (0.1, Response {result = Right page, budget = Nothing})

failing :: RedditError -> (NominalDiffTime, Response)
failing err = (0.1, Response {result = Left err, budget = Nothing})

with :: Budget -> (NominalDiffTime, Response) -> (NominalDiffTime, Response)
with budget (duration, response) = (duration, response & #budget ?~ budget)
