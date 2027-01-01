{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}

module Siphon.StoreTest (tests) where

import Control.Concurrent.Async (async, concurrently_, forConcurrently, waitCatch)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (BlockedIndefinitelyOnMVar (BlockedIndefinitelyOnMVar), bracket_, fromException, try)
import Control.Lens (at, ix, view, (%%~), (%~), (&), (.~), (^.), (^?), (^?!))
import Control.Monad (foldM, forever)
import Data.ByteString.Lazy qualified as LBS
import Data.Foldable (for_, traverse_)
import Data.Generics.Labels ()
import Data.List (isInfixOf, sort, sortOn)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Ord (Down (Down))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.String (fromString)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Lazy qualified as LText
import Data.Text.Lazy.Encoding qualified as LText
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, defaultTimeLocale, diffUTCTime, formatTime)
import Data.Void (absurd)
import Database.SQLite.Simple (Connection, Error (ErrorConstraint), Only (Only), Query, SQLData (..), SQLError (sqlError), execute_, query_, withConnection)
import Effectful (Eff, IOE, Limit (Unlimited), Persistence (Persistent), UnliftStrategy (ConcUnlift), runEff, withEffToIO)
import GHC.Generics (Generic)
import Hedgehog (Gen, cover, evalIO, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Siphon.Gen hiding (save)
import Siphon.Gen qualified as Model
import Siphon.Reddit.Http (decodePage)
import Siphon.Rule
import Siphon.Schedule
import Siphon.Store
import Siphon.Store.Sqlite
import Siphon.TempDatabase
import Siphon.Types
import System.FilePath ((<.>), (</>))
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Golden (goldenVsStringDiff)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

tests :: TestTree
tests =
  testGroup
    "Store"
    [ testGroup "round trip" roundTripTests,
      testGroup "register" registerTests,
      testGroup "history" historyTests,
      testGroup "save" saveTests,
      testGroup "two connections" concurrencyTests,
      testGroup "file" fileTests
    ]

roundTripTests :: [TestTree]
roundTripTests =
  [ testProperty "any post, with its spelling" . property $ do
      posts <- forAll (Gen.list (Range.linear 1 5) genAnyPost)
      let named = zipWith (\n post -> post & #postId .~ PostId (Text.pack (show n))) [1 :: Int ..] posts
      loaded <- evalIO $ withStore $ \run -> do
        seed run (seededFeed named) named
        run (readFeed emacs60 start)
      -- Eq ignores the case of a subreddit, Show does not.
      sort (map (show . qualifiedPost) loaded) === sort (map show named),
    testCase "all posts of the sampled listings" $
      for_ ["hot", "top-month", "search"] $ \name -> do
        page <- either (assertFailure . Text.unpack) pure . decodePage =<< LBS.readFile ("test/fixtures" </> name <.> "json")
        let posts = page ^. #posts
        loaded <- withStore $ \run -> do
          seed run (seededFeed posts) posts
          run (readFeed emacs60 start)
        sort (map (show . qualifiedPost) loaded) @?= sort (map show posts),
    testProperty "any states" . property $ do
      states <- forAll (Gen.list (Range.linear 0 3) genStored)
      let distinct = Map.elems (Map.fromList [(state ^. #source, state) | state <- states])
      loaded <- evalIO $ withStore $ \run -> do
        for_ distinct $ \state -> seed run state []
        loadAll run
      map show loaded === map show (sortOn (sourceKey . view #source) distinct),
    testProperty "any budget" . property $ do
      budgets <- forAll (Gen.list (Range.linear 1 3) (Budget <$> genInt <*> (genTime >>= genNear)))
      loaded <- evalIO $ withStore $ \run -> do
        before <- run loadBudget
        traverse_ (run . saveBudget) budgets
        (before,) <$> run loadBudget
      loaded === (Nothing, Just (last budgets)),
    testCase "a creation time that makes no sense can still be stored" $ do
      let years n = addUTCTime (n * days 365) start
          posts = [samplePost "a" & #created .~ years (-30000), samplePost "b" & #created .~ years 30000]
      loaded <- withStore $ \run -> do
        seed run (seededFeed posts) posts
        run (readFeed emacs60 start)
      map (view #postId . qualifiedPost) loaded @?= [PostId "b", PostId "a"]
  ]

registerTests :: [TestTree]
registerTests =
  [ testCase "a feed is pending until its first round" $ withStore $ \run -> do
      first <- run (register emacs60 start)
      again <- run (register emacs60 (after (minutes 1)))
      pollWith run (after (minutes 1)) emacs TopMonth (Right (pageOf [samplePost "a"]))
      average <- run (register emacs60 (after (minutes 1)))
      pollWith run (after (minutes 1)) emacs Hot (Right (pageOf [samplePost "a"]))
      done <- run (register emacs60 (after (minutes 2)))
      other <- run (register (FeedKey emacs (percent 80)) (after (minutes 2)))
      [first, again, average, done, other] @?= [Pending, Pending, Pending, Ready, Pending],
    testCase "two spellings are one source, shown as last requested" $ withStore $ \run -> do
      let names = map (sourceName . view #source) <$> run loadStates
          register' source rule time = run (register (FeedKey (sub source) rule) time)
      _ <- register' "Emacs" (percent 60) start
      names `gives` ["r/Emacs"]
      _ <- register' "eMacs" (percent 80) (after 1)
      pollWith run (after 2) (sub "EMACS") Hot (Right (pageOf []))
      names `gives` ["r/eMacs"]
      map (Map.keys . view #feeds) <$> run loadStates `gives` [[percent 60, percent 80]]
      _ <- register' "emacs" (percent 60) (after 3)
      names `gives` ["r/emacs"],
    testCase "a threshold can be larger than any integer of SQLite" $ withStore $ \run -> do
      let huge = percent (10 ^ (30 :: Int))
      _ <- run (register (FeedKey emacs huge) start)
      map (Map.keys . view #feeds) <$> run loadStates `gives` [[huge]]
  ]

historyTests :: [TestTree]
historyTests =
  [ testCase "a source without a feed has none" $ withStore $ \run -> do
      _ <- run (register (FeedKey (sub "elisp") (percent 60)) start)
      run (readHistory emacs start) `gives` Nothing,
    testCase "before the first round there is only the registration" $ withStore $ \run -> do
      _ <- run (register emacs60 start)
      _ <- run (register (FeedKey emacs (percent 80)) (after 5))
      run (readHistory emacs (after 9)) `gives` Just (History Nothing start Nothing [] []),
    testCase "has the posts of the last hot and those of 7 days, passed or not" $ withStore $ \run -> do
      let named name score age = withScore score (samplePost name) & #created .~ after (days 10 - age)
          lingering = named "lingering" 90 (days 9)
          low = named "low" 1 (days 1)
          gone = named "gone" 50 (days 2)
          weekly = named "weekly" 70 (days 3)
          Sub elisp = sub "elisp"
          foreign' = named "foreign" 80 (days 1) & #subreddit .~ elisp
          poll time source listing posts = pollWith run (after time) source listing (Right (pageOf posts))
      -- Spelled differently than Reddit does.
      for_ [sub "EMACS", sub "elisp"] $ \source -> run (register (FeedKey source (percent 60)) start)
      poll 0 emacs TopMonth [withScore 40 low]
      poll (days 9) emacs Hot [gone, lingering]
      poll (days 10 - 2) emacs Hot [low, lingering]
      poll (days 10 - 1) (sub "elisp") Hot [foreign']
      -- Is not hot, although it was seen last.
      poll (days 10) emacs TopWeek [weekly]
      run (readHistory emacs (after (days 10)))
        `gives` Just (History (Just (Average 40)) start (Just (after (days 10 - 2))) [lingering, low] [weekly, gone, low]),
    testCase "a failed hot changes nothing" $ withStore $ \run -> do
      _ <- run (register emacs60 start)
      pollWith run start emacs Hot (Right (pageOf [samplePost "a"]))
      before <- run (readHistory emacs (after 2))
      pollWith run (after 1) emacs Hot (Left (Unavailable "timeout"))
      run (readHistory emacs (after 2)) `gives` before
      fmap (view #hot) before @?= Just [samplePost "a"],
    testCase "reading it is no request" $ withStore $ \run -> do
      _ <- run (register emacs60 start)
      before <- loadAll run
      _ <- run (readHistory emacs (after 9))
      loadAll run `gives` before
  ]

saveTests :: [TestTree]
saveTests =
  [ testProperty "agrees with a simple model" . property $ do
      steps <- forAll ((:) <$> genFirstStep <*> Gen.list (Range.linear 5 40) genStep)
      checks <- evalIO $ withDatabase $ \path database -> withStoreOn database $ \run -> withConnection path $ \conn ->
        snd <$> foldM (runStep run conn) (emptyModel, []) steps
      cover 20 "a post qualified" (any (any (hasSome . view #passed) . view #feeds . view #result) checks)
      cover 5 "a post is forgotten" (any (any (hasSome . view #forgotten) . view #feeds . view #result) checks)
      cover 20 "a post is deleted" (any (hasSome . view #deleted) checks)
      cover 5 "a feed is added during a round" (any (view #joined) checks)
      for_ checks $ \check -> check ^. #actual === check ^. #expected,
    testCase "each feed of a source has its own posts" $ withStore $ \run -> do
      let keys = [FeedKey emacs (percent n) | n <- [60, 90]]
      for_ keys $ \key -> run (register key start)
      pollWith run start emacs TopMonth (Right (pageOf [withScore 100 (samplePost "a")]))
      pollWith run start emacs Hot (Right (pageOf [withScore 60 (samplePost "a"), withScore 90 (samplePost "b")]))
      feeds <- traverse (\key -> map (view #postId . qualifiedPost) <$> run (readFeed key start)) keys
      feeds @?= [[PostId "a", PostId "b"], [PostId "b"]],
    testCase "a feed shows a post for exactly 7 days, also while it is still in hot" $ withStore $ \run -> do
      let page = Right (pageOf [samplePost "a"])
          shown time = map (view #postId . qualifiedPost) <$> run (readFeed emacs60 time)
      _ <- run (register emacs60 start)
      pollWith run start emacs TopMonth page
      pollWith run start emacs Hot page
      pollWith run (after (days 7)) emacs Hot page
      traverse (shown . after) [0, days 7 - 0.5, days 7 - 1e-12, days 7, days 8] `gives` [[PostId "a"], [PostId "a"], [PostId "a"], [], []]
      knownPosts <$> loadAll run `gives` [PostId "a"],
    -- Times with a varying number of digits would be sorted wrongly.
    testCase "newest first" $ withStore $ \run -> do
      let post name age = samplePost name & #created .~ after (negate age)
      _ <- run (register emacs60 start)
      pollWith run start emacs TopMonth (Right (pageOf [samplePost "a"]))
      for_ [(0, [post "a" 3, post "b" 1, post "c" 2]), (0.5, [post "d" 9])] $ \(time, posts) ->
        pollWith run (after time) emacs Hot (Right (pageOf posts))
      map (view #postId . qualifiedPost) <$> run (readFeed emacs60 (after 1)) `gives` map PostId ["d", "b", "c", "a"],
    testCase "a removed post keeps its stored version, any other is replaced" $ withStore $ \run -> do
      let old = samplePost "a"
          new = withScore 5 old & #title .~ "New title"
          shown = map qualifiedPost <$> run (readFeed emacs60 (after 3))
      _ <- run (register emacs60 start)
      pollWith run start emacs TopMonth (Right (pageOf [old]))
      pollWith run start emacs Hot (Right (pageOf [old]))
      pollWith run (after 1) emacs Hot (Right (pageOf [new]))
      shown `gives` [new]
      pollWith run (after 2) emacs Hot (Right (pageOf [withBody Removed old]))
      shown `gives` [new],
    testCase "clean-up" $ withDatabase $ \path database -> withStoreOn database $ \run -> do
      let stored = withConnection path $ \conn ->
            (,) <$> column conn "SELECT id FROM posts ORDER BY id" <*> column conn "SELECT time FROM rounds ORDER BY time"
          good = samplePost "good"
          low = withScore 1 . samplePost
          hot time posts = pollWith run (after time) emacs Hot (Right (pageOf posts))
      _ <- run (register emacs60 start)
      pollWith run start emacs TopMonth (Right (pageOf [good]))
      hot 0 [good, low "removed", low "low"]
      hot 1 [good, withBody Removed (low "removed")]
      hot (days 7 - 1) [good]
      stored `gives` (["good", "low", "removed"], replicate 2 "2026-12-30T00:00:00.000000000000Z" <> ["2026-12-30T00:00:01.000000000000Z", "2027-01-05T23:59:59.000000000000Z"])
      hot (days 7) [good]
      -- Being seen counts, even without its content.
      fst <$> stored `gives` ["good", "removed"]
      pollWith run (after (days 20)) emacs Hot (Left (Unavailable "timeout"))
      -- Still qualified: no round showed that it has left hot.
      fst <$> stored `gives` ["good"]
      hot (days 30) []
      stored `gives` ([], ["2026-12-30T00:00:01.000000000000Z", "2027-01-05T23:59:59.000000000000Z", "2027-01-06T00:00:00.000000000000Z", "2027-01-19T00:00:00.000000000000Z", "2027-01-29T00:00:00.000000000000Z"]),
    testGroup
      "a failure leaves nothing behind"
      [ testCase (Text.unpack event) $ withDatabase $ \path database -> withStoreOn database $ \run -> withConnection path $ \conn -> do
          result <- roundThatChangesEverything run
          before <- dump conn
          bracket_ (execute_ conn ("CREATE TRIGGER failure BEFORE " <> fromText event <> " BEGIN SELECT RAISE(ABORT, 'failure'); END")) (execute_ conn "DROP TRIGGER failure") $ do
            outcome <- try (run (save result 1))
            either (\err -> assertBool (show err) ("failure" `isInfixOf` show (err :: SQLError))) (const (assertFailure "nothing failed")) outcome
          dump conn `gives` before
          run (save result 1)
          afterwards <- dump conn
          assertBool "the round changes nothing" (afterwards /= before)
      | event <- ["UPDATE ON sources", "INSERT ON posts", "UPDATE ON feeds", "DELETE ON qualified", "INSERT ON qualified", "INSERT ON rounds", "DELETE ON posts", "DELETE ON rounds"]
      ],
    testCase "a post cannot qualify without being stored" $ withStore $ \run -> do
      result <- roundThatChangesEverything run
      outcome <- try (run (save (result & #posts .~ []) 1))
      either (\err -> sqlError err @?= ErrorConstraint) (const (assertFailure "it was saved")) outcome
  ]
  where
    hasSome xs = not (null xs)
    knownPosts states = concatMap (Map.keys . view #qualified) (concatMap (Map.elems . view #feeds) states)

-- | 31 days after the round before.
roundThatChangesEverything :: Run -> IO RoundResult
roundThatChangesEverything run = do
  for_ [60, 80] $ \n -> run (register (FeedKey emacs (percent n)) start)
  pollWith run start emacs TopMonth (Right (pageOf [samplePost "a"]))
  pollWith run start emacs Hot (Right (pageOf [samplePost "a"]))
  resultOf run (after (days 31)) emacs Hot (Right (pageOf [samplePost "b"]))

concurrencyTests :: [TestTree]
concurrencyTests =
  [ testCase "a request during a round is not lost" $ withDatabase $ \_ database ->
      withStoreOn database $ \poller -> withStoreOn database $ \server -> do
        let emacs80 = FeedKey emacs (percent 80)
        _ <- server (register emacs60 start)
        pollWith poller start emacs TopMonth (Right (pageOf [samplePost "a"]))
        result <- resultOf poller (after 1) emacs Hot (Right (pageOf [samplePost "a"]))
        _ <- server (register emacs60 (after 2))
        _ <- server (register emacs80 (after 3))
        poller (save result 1)
        states <- loadAll poller
        map (view #feeds) states
          @?= [ Map.fromList
                  [ (percent 60, FeedState (after 2) False (Map.singleton (PostId "a") (after 1))),
                    (percent 80, FeedState (after 3) True mempty)
                  ]
              ]
        server (register emacs80 (after 4)) `gives` Pending,
    testCase "reads do not wait for a write" $ withDatabase $ \path database -> withStoreOn database $ \run -> do
      _ <- run (register emacs60 start)
      states <- run loadStates
      withConnection path $ \writer -> do
        -- Outside of write-ahead logging, EXCLUSIVE also locks out readers.
        bracket_ (execute_ writer "BEGIN EXCLUSIVE") (execute_ writer "COMMIT") $ do
          execute_ writer "DELETE FROM feeds"
          run loadStates `gives` states
          run (readFeed emacs60 start) `gives` []
        run loadStates `gives` [],
    testCase "writes wait for each other" $ withDatabase $ \_ database ->
      withStoreOn database $ \poller -> withStoreOn database $ \server -> do
        _ <- server (register emacs60 start)
        concurrently_
          (for_ [1 .. 100 :: Int] $ \n -> pollWith poller (after (fromIntegral n)) emacs Hot (Right (pageOf (samplePosts 20))))
          (for_ [1 .. 300] $ \n -> server (register (FeedKey emacs (percent (n `mod` 50))) (after (fromIntegral n))))
        map (length . view #feeds) <$> poller loadStates `gives` [51],
    testCase "threads can share an interpreter" $ withStore $ \run -> do
      registrations <- forConcurrently [1 .. 60] $ \n -> do
        registration <- run (register (FeedKey emacs (percent n)) start)
        states <- run loadStates
        pure (registration, sum (map (length . view #feeds) states) > 0)
      registrations @?= replicate 60 (Pending, True),
    testCase "a thread that outlives the interpreter does not use the closed connection" $ do
      begun <- newEmptyMVar
      thread <- withStore $ \run -> async (run loadStates >> putMVar begun () >> forever (run loadStates)) <* takeMVar begun
      outcome <- timeout 50_000 (waitCatch thread)
      case outcome of
        Nothing -> pure ()
        Just (Left exception) | Just BlockedIndefinitelyOnMVar <- fromException exception -> pure ()
        Just result -> assertFailure (either show absurd result)
  ]

fileTests :: [TestTree]
fileTests =
  [ testCase "reopening keeps everything" $ withDatabase $ \path database -> do
      let content :: Run -> IO ([SourceState Known], [Qualified], Maybe Budget)
          content run = (,,) <$> loadAll run <*> run (readFeed emacs60 start) <*> run loadBudget
      before <- withStoreOn database $ \run -> do
        _ <- roundThatChangesEverything run
        run (saveBudget (Budget 42 (after 5)))
        content run
      let (_, posts, budget) = before
      (length posts, budget) @?= (1, Just (Budget 42 (after 5)))
      reopened <- runEff (prepareDatabase path)
      withStoreOn reopened content `gives` before,
    testCase "a database from a newer version is refused and stays as it is" $ withDatabase $ \path _ -> withConnection path $ \conn -> do
      execute_ conn "PRAGMA user_version = 1000"
      before <- dump conn
      refused <- try (runEff (prepareDatabase path))
      either (@?= NewerDatabase path 1000 1) (const (assertFailure "it was opened")) refused
      dump conn `gives` before
      query_ conn "PRAGMA user_version" `gives` [Only (1000 :: Int)],
    testGroup
      "a row that cannot be read is named"
      [ testCase (Text.unpack table) $ withDatabase $ \path database -> withStoreOn database $ \run -> do
          _ <- roundThatChangesEverything run
          run (saveBudget (Budget 42 start))
          withConnection path $ \conn -> execute_ conn ("UPDATE " <> fromText table <> " SET " <> fromText change)
          outcome <- try (loadAll run >> run (readFeed emacs60 start) >> run loadBudget)
          case outcome of
            Left (UnreadableRow table' key' _) -> (table', key') @?= (table, key)
            other -> assertFailure (show other)
      | (table, change, key) <-
          [ ("feeds", "rule = 'best' WHERE rule = 'threshold=80'", ["r/emacs", "best"]),
            ("sources", "problem = '{\"type\":\"x\"}', failed_rounds = 1 WHERE listing = 'hot'", ["r/emacs", "hot"]),
            ("qualified", "qualified = 'yesterday'", ["r/emacs", "threshold=60", "a"]),
            ("posts", "content = '{}'", ["a"]),
            ("budget", "resets_at = ''", [])
          ]
      ],
    goldenVsStringDiff "stored format" (\expected actual -> ["diff", "-u", expected, actual]) "test/golden/database.txt" $
      withDatabase $ \path database -> withStoreOn database $ \run -> withConnection path $ \conn -> do
        saveGoldenRounds run
        schema <- column conn "SELECT sql FROM sqlite_schema WHERE sql IS NOT NULL ORDER BY rowid"
        rows <- dump conn
        pure . LText.encodeUtf8 . LText.fromStrict . Text.unlines $
          map (<> ";") schema <> concat ["" : ("-- " <> table) : content | (table, content) <- rows]
  ]

-- | At least one of everything that can be stored.
saveGoldenRounds :: Run -> IO ()
saveGoldenRounds run = do
  _ <- run (register (FeedKey (sub "Emacs") (percent 60)) start)
  pollWith run start emacs TopMonth (Right (pageOf [samplePost "a"]))
  pollWith run (after 0.25) emacs Hot (Right (pageOf (zipWith bodyPost [1 :: Int ..] bodies)))
  _ <- run (register (FeedKey emacs (percent 80)) (after 1))
  for_ (zip [2 :: Int ..] problems) $ \(n, problem) -> do
    let source = sub ("sub" <> Text.pack (show n))
        time = after (fromIntegral n)
    _ <- run (register (FeedKey source (percent 100)) time)
    pollWith run time source TopWeek problem
  run (saveBudget (Budget 987 (after (minutes 10))))
  where
    problems = map Left [Missing, Private, Unauthorized, RateLimited, Unavailable "timeout"] <> [Right (Page [] [DecodeError Nothing "broken"])]
    bodyPost n body = withBody body (samplePost ("body" <> Text.pack (show n)))
    html = Just (Html "<p>ü \"quoted\"</p>")
    image = Image (Url "https://i.redd.it/1.png")
    link = Url "https://example.org/?a=1&b=2"
    Sub origin = sub "Haskell"
    bodies =
      [ SelfText html,
        SelfText Nothing,
        Article link (Just image) html,
        Article link Nothing Nothing,
        Gallery (image :| [Image link]) html,
        Video link (Just image) Nothing,
        Crosspost origin (SelfText html),
        Crosspost origin Removed,
        Removed
      ]

data Model = Model
  { states :: Map Source (SourceState Known),
    -- | With when each was last seen.
    posts :: Map PostId (Post, UTCTime),
    rounds :: [UTCTime],
    now :: UTCTime
  }
  deriving (Generic)

emptyModel :: Model
emptyModel = Model mempty mempty [] start

-- | A pause, what is requested, a round, and what is requested meanwhile.
data Step = Step NominalDiffTime [FeedKey] Source Listing (Either RedditError Page) [FeedKey]
  deriving (Show)

-- | Nothing qualifies before a monthly round.
genFirstStep :: Gen Step
genFirstStep = (\page -> Step 0 [emacs60] emacs TopMonth (Right page) []) <$> genPage

genStep :: Gen Step
genStep =
  Step . hours . fromIntegral
    <$> Gen.int (Range.linear 0 100)
    <*> Gen.list (Range.linear 0 2) genKey
    <*> genFewSources
    <*> Gen.frequency [(4, pure Hot), (1, Gen.enumBounded)]
    <*> Gen.frequency [(4, Right . (#posts %~ take 3) <$> genPage), (1, Left <$> genRedditError)]
    <*> Gen.frequency [(4, pure []), (1, Gen.list (Range.linear 1 2) genKey)]
  where
    genFewSources = Gen.frequency [(3, pure emacs), (1, pure (sub "haskell"))]
    genKey = FeedKey <$> genFewSources <*> Gen.element (map percent [0, 60, 150])

-- | What can be read from the store: states, feeds, seen posts and rounds.
type Content = ([SourceState Known], [(FeedKey, [Post])], [(Text, Text)], [Text])

data Check = Check
  { result :: RoundResult,
    deleted :: Set PostId,
    joined :: Bool,
    expected :: Content,
    actual :: Content
  }
  deriving (Generic)

-- | The newest check comes first.
runStep :: Run -> Connection -> (Model, [Check]) -> Step -> IO (Model, [Check])
runStep run conn (model, checks) (Step pause before source listing response meanwhile) = do
  for_ before $ \key -> run (register key time)
  case Map.lookup source (requested ^. #states) of
    Nothing -> pure (requested, checks)
    Just state -> do
      result <- resultOf run time source listing response
      for_ meanwhile $ \key -> run (register key time)
      run (save result 1)
      let joinedModel = foldl' (request time) requested meanwhile
          new = saveInModel result joinedModel
          keys = [FeedKey (s ^. #source) rule | s <- Map.elems (new ^. #states), rule <- Map.keys (s ^. #feeds)]
      actual <-
        (,,,)
          <$> loadAll run
          <*> traverse (\key -> (key,) . map qualifiedPost <$> run (readFeed key time)) keys
          <*> query_ conn "SELECT id, last_seen FROM posts ORDER BY id"
          <*> column conn "SELECT time FROM rounds ORDER BY id"
      let check =
            Check
              { result = result,
                deleted = Map.keysSet (model ^. #posts) Set.\\ Map.keysSet (new ^. #posts),
                joined = or [Map.notMember rule (state ^. #feeds) | FeedKey s rule <- meanwhile, s == source],
                expected =
                  ( Map.elems (new ^. #states),
                    [(key, shownInModel time new key) | key <- keys],
                    [(name, isoTime seen) | (PostId name, (_, seen)) <- Map.toList (new ^. #posts)],
                    map isoTime (reverse (new ^. #rounds))
                  ),
                actual = actual
              }
      pure (new, check : checks)
  where
    time = addUTCTime pause (model ^. #now)
    requested = foldl' (request time) (model & #now .~ time) before

request :: UTCTime -> Model -> FeedKey -> Model
request time model (FeedKey source rule) = model & #states . at source %~ Just . maybe new known
  where
    new = newSource time [rule] & #source .~ source
    known = #feeds . at rule %~ Just . maybe (newFeed time) (#lastRequested .~ time)

saveInModel :: RoundResult -> Model -> Model
saveInModel result model =
  model
    & #states .~ states
    & #posts .~ Map.filterWithKey (\key (_, seen) -> key `Set.member` needed || age seen < days 7) seenPosts
    & #rounds .~ filter ((< days 30) . age) (now : model ^. #rounds)
  where
    Job _ source _ = result ^. #job
    now = result ^. #time
    age = diffUTCTime now
    states = Map.adjust (Model.save result) source (model ^. #states)
    needed = Set.fromList [key | state <- Map.elems states, feed <- Map.elems (state ^. #feeds), key <- Map.keys (feed ^. #qualified)]
    seenPosts = foldl' see (model ^. #posts) (result ^. #posts)
    see stored (Upsert post) = Map.insert (post ^. #postId) (post, now) stored
    see stored (InsertIfNew post) = Map.insertWith (\_ (old, _) -> (old, now)) (post ^. #postId) (post, now) stored

shownInModel :: UTCTime -> Model -> FeedKey -> [Post]
shownInModel time model (FeedKey source rule) =
  map snd . sortOn (\(passed, post) -> (Down passed, Down (post ^. #created), post ^. #postId)) $
    [ (passed, fst (model ^?! #posts . ix key))
    | (key, passed) <- maybe [] Map.toList (model ^? #states . ix source . #feeds . ix rule . #qualified),
      diffUTCTime time passed < days 7
    ]

-- * Helpers

infix 1 `gives`

gives :: (Show a, Eq a) => IO a -> a -> IO ()
gives action expected = action >>= (@?= expected)

type Run = forall a. Eff '[Store, IOE] a -> IO a

withStoreOn :: Database -> (Run -> IO a) -> IO a
withStoreOn database action =
  runEff . runStore database $ withEffToIO (ConcUnlift Persistent Unlimited) action

withStore :: (Run -> IO a) -> IO a
withStore action = withDatabase $ \_ database -> withStoreOn database action

loadAll :: Run -> IO [SourceState Known]
loadAll run = run loadStates >>= traverse (run . loadKnown)

-- | A round as the poller runs it, but not saved yet.
resultOf :: Run -> UTCTime -> Source -> Listing -> Either RedditError Page -> IO RoundResult
resultOf run time source listing response = do
  states <- run loadStates
  case filter ((== source) . view #source) states of
    [state] -> (\known -> absorb time known (Job Routine source listing) response) <$> run (loadKnown state)
    _ -> assertFailure ("no such source: " <> show source)

pollWith :: Run -> UTCTime -> Source -> Listing -> Either RedditError Page -> IO ()
pollWith run time source listing response = do
  result <- resultOf run time source listing response
  run (save result 1)

-- | Writes a state that has a hot round. Posts that it needs but are not given
-- are made up.
seed :: Run -> SourceState Known -> [Post] -> IO ()
seed run state posts = do
  for_ (Map.toList (state ^. #feeds)) $ \(rule, feed) ->
    run (register (FeedKey (state ^. #source) rule) (feed ^. #lastRequested))
  let times = Set.toList (Set.fromList (concatMap (Map.elems . view #qualified) (state ^. #feeds)))
      passedAt time feed = [restore (postFor key) | (key, passed) <- Map.toList (feed ^. #qualified), passed == time]
      postFor key@(PostId name) = Map.findWithDefault (samplePost name) key (Map.fromList [(post ^. #postId, post) | post <- posts])
  for_ times $ \time -> do
    let changes = fmap (\feed -> FeedChange (passedAt time feed) [] (feed ^. #waiting)) (state ^. #feeds)
        needed = concatMap (map (Upsert . qualifiedPost) . view #passed) changes
    run (save (RoundResult (Job Routine source Hot) time (state ^?! #polls . ix Hot) Nothing 0 needed changes) 1)
  for_ (Map.toList (state ^. #polls)) $ \(listing, poll) -> do
    let changes = fmap (FeedChange [] [] . view #waiting) (state ^. #feeds)
    run (save (RoundResult (Job Routine source listing) start poll (state ^. #average) 0 [] changes) 1)
  where
    source = state ^. #source

seededFeed :: [Post] -> SourceState Known
seededFeed posts =
  newSource start [percent 60]
    & #polls .~ Map.singleton Hot (Poll start (Just start) Nothing)
    & #feeds . ix (percent 60) . #qualified .~ Map.fromList [(post ^. #postId, start) | post <- posts]

-- | Any state that rounds can lead to: posts qualify only in a hot or a weekly
-- one, and only a monthly one sets the average.
genStored :: Gen (SourceState Known)
genStored = do
  state <- genState start
  hot <- Poll start <$> Gen.maybe (pure start) <*> pure Nothing
  let polls = Map.insertWith (\_ old -> old) Hot hot (state ^. #polls)
  state
    & #polls .~ polls
    & #average %~ (Map.lookup TopMonth polls *>)
    & #polls . traverse . #failure . traverse %%~ const genFailure
    >>= #polls . traverse . #attempted %%~ genNear
    >>= #polls . traverse . #succeeded . traverse %%~ genNear
    >>= #feeds . traverse . #lastRequested %%~ genNear
    >>= #feeds . traverse . #qualified . traverse %%~ genNear
  where
    genFailure = Failure <$> genInt <*> Gen.choice [Refused <$> genRedditError, Refused . Unavailable <$> genText, Undecodable <$> genInt <*> genInt]

-- | Within the second after it, as exact as a time can be.
genNear :: UTCTime -> Gen UTCTime
genNear time = Gen.choice [pure time, (`addUTCTime` time) . (/ 1e12) . fromInteger <$> Gen.integral (Range.constant 0 (10 ^ (12 :: Int) - 1))]

genAnyPost :: Gen Post
genAnyPost =
  Post (PostId "")
    <$> genText
    <*> genText
    <*> genUrl
    <*> genText
    <*> genSubreddit
    <*> genText
    <*> (Score <$> genInt)
    <*> genInt
    <*> (genTime >>= genNear)
    <*> Gen.bool
    <*> genBody
  where
    genUrl = Url <$> genText
    genImage = Image <$> genUrl
    genHtml = Gen.maybe (Html <$> genText)
    genSubreddit = (\(Sub name) -> name) <$> genSource
    genBody =
      Gen.recursive
        Gen.choice
        [ SelfText <$> genHtml,
          Article <$> genUrl <*> Gen.maybe genImage <*> genHtml,
          Gallery <$> Gen.nonEmpty (Range.linear 1 4) genImage <*> genHtml,
          Video <$> genUrl <*> Gen.maybe genImage <*> genHtml,
          pure Removed
        ]
        [Crosspost <$> genSubreddit <*> genBody]

genText :: Gen Text
genText = Gen.text (Range.linear 0 20) (Gen.frequency [(4, Gen.unicode), (1, Gen.element ['\0', '"', '\\', '\n', '<'])])

genInt :: Gen Int
genInt = Gen.integral (Range.linearFrom 0 minBound maxBound)

-- | All rows of all tables.
dump :: Connection -> IO [(Text, [Text])]
dump conn = traverse rowsOf ["feeds", "sources", "posts", "qualified", "rounds", "budget"]
  where
    rowsOf table = (table,) . map (Text.intercalate " | " . map cell) <$> query_ conn ("SELECT * FROM " <> fromText table <> " ORDER BY rowid")
    cell (SQLText text) = text
    cell (SQLInteger n) = Text.pack (show n)
    cell (SQLFloat x) = Text.pack (show x)
    cell (SQLBlob bytes) = Text.pack (show bytes)
    cell SQLNull = "NULL"

column :: Connection -> Query -> IO [Text]
column conn sql = map (\(Only value) -> value) <$> query_ conn sql

fromText :: Text -> Query
fromText = fromString . Text.unpack

-- | For whole seconds.
isoTime :: UTCTime -> Text
isoTime = Text.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S.000000000000Z"

after :: NominalDiffTime -> UTCTime
after = (`addUTCTime` start)

emacs :: Source
emacs = sub "emacs"

emacs60 :: FeedKey
emacs60 = FeedKey emacs (percent 60)
