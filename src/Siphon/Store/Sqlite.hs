{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}

module Siphon.Store.Sqlite
  ( Database,
    prepareDatabase,
    runStore,
    StoreError (..),
  )
where

import Control.Concurrent.MVar (newMVar, takeMVar, withMVar)
import Control.Exception (Exception (displayException), bracketOnError, throwIO)
import Control.Lens (view, (%~), (&), (^.))
import Control.Monad (when, (>=>))
import Data.Foldable (for_, traverse_)
import Data.Generics.Labels ()
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Set qualified as Set
import Data.String (fromString)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, nominalDay)
import Database.SQLite.Simple (Connection, Only (Only, fromOnly), Query, close, execute, execute_, open, query, query_, withImmediateTransaction, withTransaction, (:.) ((:.)))
import Effectful (Eff, IOE, liftIO, (:>))
import Effectful.Dispatch.Dynamic (interpretWith_)
import Effectful.Exception (bracket)
import Siphon.Rule hiding (select)
import Siphon.Schedule
import Siphon.Store (History (..), Registration (Pending, Ready), Store (..))
import Siphon.Store.Format
import Siphon.Types

-- | A database file with the current schema.
newtype Database = Database FilePath

data StoreError
  = -- | The file, its version, and the latest one this program knows.
    NewerDatabase FilePath Int Int
  | -- | The table, the row's key, and what is wrong with it.
    UnreadableRow Text [Text] String
  deriving (Show, Eq)

instance Exception StoreError where
  displayException (NewerDatabase path version known) =
    path <> " was written by a newer version of siphon: its schema has version " <> show version <> ", this program knows only " <> show known
  displayException (UnreadableRow table key reason) =
    "unreadable row " <> show key <> " in table " <> Text.unpack table <> ": " <> reason

-- | Creates or migrates the file. Its directory must exist.
prepareDatabase :: (IOE :> es) => FilePath -> Eff es Database
prepareDatabase path = bracket (liftIO (connect path)) (liftIO . close) $ \conn -> liftIO $ do
  withImmediateTransaction conn $ do
    version <- sum . map (\(Only n) -> n) <$> query_ conn "PRAGMA user_version"
    when (version > length migrations) $ throwIO (NewerDatabase path version (length migrations))
    for_ (drop version (zip [1 :: Int ..] migrations)) $ \(next, statements) -> do
      traverse_ (execute_ conn) statements
      execute_ conn ("PRAGMA user_version = " <> fromString (show next))
  -- The file keeps this setting. SQLite rejects it within a transaction.
  execute_ conn "PRAGMA journal_mode = WAL"
  pure (Database path)

-- | Opens its own connection. Threads that share this interpreter take turns,
-- as transactions on one connection would get mixed up. So a thread that must
-- not wait for another needs its own.
--
-- A thread may outlive this, as Warp's do. SQLite could crash if it still used
-- the closed connection, so it gets none and waits forever.
runStore :: (IOE :> es) => Database -> Eff (Store : es) a -> Eff es a
runStore (Database path) action =
  bracket (liftIO (connect path >>= newMVar)) (liftIO . (takeMVar >=> close)) $ \lock ->
    interpretWith_ action (liftIO . withMVar lock . flip runOperation)

-- | SQLite sleeps while it waits for a lock. Without @-threaded@ that would also
-- stop the thread that holds the lock.
connect :: FilePath -> IO Connection
connect path = bracketOnError (open path) close $ \conn -> do
  execute_ conn "PRAGMA busy_timeout = 5000"
  execute_ conn "PRAGMA foreign_keys = ON"
  pure conn

runOperation :: Connection -> Store m a -> IO a
runOperation conn operation = case operation of
  Register key now -> registerFeed conn key now
  LoadStates -> readStates conn
  LoadKnown state -> readKnown conn state
  Save result duration -> saveRound conn result duration
  ReadFeed key now -> readPosts conn key now
  ReadHistory source now -> readPast conn source now
  LoadBudget -> readBudget conn
  SaveBudget budget -> writeBudget conn budget

-- | Each entry leads to the next version. Append only: released ones have run
-- already. One statement per string, SQLite ignores a second one.
migrations :: [[Query]]
migrations =
  [ [ "CREATE TABLE feeds (\n\
      \  source TEXT NOT NULL,\n\
      \  rule TEXT NOT NULL,\n\
      \  source_name TEXT NOT NULL, -- as last requested; source is all lower case\n\
      \  registered TEXT NOT NULL,\n\
      \  last_requested TEXT NOT NULL,\n\
      \  waiting INTEGER NOT NULL CHECK (waiting IN (0, 1)),\n\
      \  PRIMARY KEY (source, rule)\n\
      \) STRICT",
      "CREATE TABLE sources (\n\
      \  source TEXT NOT NULL,\n\
      \  listing TEXT NOT NULL,\n\
      \  attempted TEXT NOT NULL,\n\
      \  succeeded TEXT,\n\
      \  failed_rounds INTEGER, -- in a row, NULL if the last one succeeded\n\
      \  problem TEXT,\n\
      \  average INTEGER, -- only for top-month\n\
      \  PRIMARY KEY (source, listing),\n\
      \  CHECK ((failed_rounds IS NULL) = (problem IS NULL))\n\
      \) STRICT",
      "CREATE TABLE posts (\n\
      \  id TEXT NOT NULL PRIMARY KEY,\n\
      \  score INTEGER NOT NULL,\n\
      \  comments INTEGER NOT NULL,\n\
      \  created TEXT NOT NULL,\n\
      \  last_seen TEXT NOT NULL,\n\
      \  content TEXT NOT NULL\n\
      \) STRICT",
      "CREATE INDEX posts_last_seen ON posts (last_seen)",
      "CREATE TABLE qualified (\n\
      \  source TEXT NOT NULL,\n\
      \  rule TEXT NOT NULL,\n\
      \  post TEXT NOT NULL REFERENCES posts,\n\
      \  qualified TEXT NOT NULL,\n\
      \  PRIMARY KEY (source, rule, post),\n\
      \  FOREIGN KEY (source, rule) REFERENCES feeds\n\
      \) STRICT",
      "CREATE INDEX qualified_post ON qualified (post)",
      "CREATE TABLE rounds (\n\
      \  id INTEGER PRIMARY KEY,\n\
      \  source TEXT NOT NULL,\n\
      \  listing TEXT NOT NULL,\n\
      \  time TEXT NOT NULL,\n\
      \  duration REAL NOT NULL, -- in seconds\n\
      \  problem TEXT, -- NULL if it succeeded\n\
      \  fetched INTEGER NOT NULL,\n\
      \  qualified INTEGER NOT NULL\n\
      \) STRICT",
      "CREATE INDEX rounds_time ON rounds (time)",
      "CREATE TABLE budget (\n\
      \  id INTEGER PRIMARY KEY CHECK (id = 1),\n\
      \  remaining INTEGER NOT NULL,\n\
      \  resets_at TEXT NOT NULL\n\
      \) STRICT"
    ]
  ]

registerFeed :: Connection -> FeedKey -> UTCTime -> IO Registration
registerFeed conn (FeedKey source rule) now = withImmediateTransaction conn $ do
  waiting <-
    query
      conn
      "INSERT INTO feeds (source, rule, source_name, registered, last_requested, waiting) VALUES (?, ?, ?, ?, ?, TRUE)\
      \ ON CONFLICT DO UPDATE SET source_name = excluded.source_name, last_requested = excluded.last_requested\
      \ RETURNING waiting"
      (sourceKey source, formatRule rule, sourceName source, formatTime now, formatTime now)
  pure (if waiting == [Only True] then Pending else Ready)

-- | In a transaction, as all queries must see the same state.
readStates :: Connection -> IO [SourceState ()]
readStates conn = withTransaction conn $ do
  polls <- groupRows <$> (query_ conn "SELECT source, listing, attempted, succeeded, failed_rounds, problem, average FROM sources" >>= traverse pollRow)
  feeds <- query_ conn "SELECT source, rule, source_name, last_requested, waiting FROM feeds ORDER BY source, last_requested DESC, rule" >>= traverse feedRow
  pure
    [ SourceState
        { source = source,
          average = Map.lookup TopMonth ofSource >>= snd,
          polls = fmap fst ofSource,
          feeds = Map.fromList [feed | (_, _, feed) <- NonEmpty.toList ofKey]
        }
    | ofKey@((key, source, _) NonEmpty.:| _) <- NonEmpty.groupWith (\(key, _, _) -> key) feeds,
      let ofSource = Map.findWithDefault mempty key polls
    ]
  where
    pollRow (source, listing, attempted, succeeded, rounds, problem, average) = parseRow "sources" [source, listing] $ do
      poll <- Poll <$> parseTime attempted <*> traverse parseTime succeeded <*> (liftA2 Failure rounds <$> traverse parseProblem problem)
      parsed <- parseListing listing
      pure (source, (parsed, (poll, Average <$> average)))

    feedRow (source, rule, name, requested, waiting) = parseRow "feeds" [source, rule] $ do
      parsedName <- parseSource name
      parsedRule <- parseRule rule
      lastRequested <- parseTime requested
      pure (source, parsedName, (parsedRule, FeedState lastRequested waiting ()))

readKnown :: Connection -> SourceState () -> IO (SourceState Known)
readKnown conn state = do
  known <- groupRows <$> (query conn "SELECT rule, post, qualified FROM qualified WHERE source = ?" (Only key) >>= traverse knownRow)
  pure (state & #feeds %~ Map.mapWithKey (\rule feed -> feed {qualified = Map.findWithDefault mempty (formatRule rule) known}))
  where
    key = sourceKey (state ^. #source)
    knownRow (rule, post, time) = parseRow "qualified" [key, rule, post] $ do
      parsed <- parseTime time
      pure (rule, (PostId post, parsed))

groupRows :: (Ord k, Ord a) => [(k, (a, b))] -> Map k (Map a b)
groupRows rows = Map.fromListWith (<>) [(key, uncurry Map.singleton entry) | (key, entry) <- rows]

saveRound :: Connection -> RoundResult -> NominalDiffTime -> IO ()
saveRound conn result duration = withImmediateTransaction conn $ do
  execute
    conn
    "INSERT INTO sources (source, listing, attempted, succeeded, failed_rounds, problem, average) VALUES (?, ?, ?, ?, ?, ?, ?)\
    \ ON CONFLICT DO UPDATE SET attempted = excluded.attempted, succeeded = excluded.succeeded,\
    \ failed_rounds = excluded.failed_rounds, problem = excluded.problem, average = excluded.average"
    ( sourceKey source,
      formatListing listing,
      formatTime (poll ^. #attempted),
      formatTime <$> poll ^. #succeeded,
      view #rounds <$> poll ^. #failure,
      problem,
      if listing == TopMonth then (\(Average average) -> average) <$> result ^. #average else Nothing
    )
  traverse_ savePost (result ^. #posts)
  for_ (Map.toList (result ^. #feeds)) $ \(rule, change) -> do
    let feed = (sourceKey source, formatRule rule)
    execute conn "UPDATE feeds SET waiting = ? WHERE (source, rule) = (?, ?)" (Only (change ^. #waiting) :. feed)
    for_ (change ^. #forgotten) $ \(PostId post) ->
      execute conn "DELETE FROM qualified WHERE (source, rule) = (?, ?) AND post = ?" (feed :. Only post)
    for_ (change ^. #passed) $ \post ->
      execute conn "INSERT INTO qualified (source, rule, post, qualified) VALUES (?, ?, ?, ?)" (feed :. (postKey (qualifiedPost post), formatTime now))
  execute
    conn
    "INSERT INTO rounds (source, listing, time, duration, problem, fetched, qualified) VALUES (?, ?, ?, ?, ?, ?, ?)"
    (sourceKey source, formatListing listing, formatTime now, realToFrac duration :: Double, problem, result ^. #fetched, Set.size (newPosts result))
  cleanUp conn now
  where
    Job _ source listing = result ^. #job
    now = result ^. #time
    poll = result ^. #poll
    problem = formatProblem . view #problem <$> poll ^. #failure
    postKey post = let PostId key = post ^. #postId in key

    savePost (Upsert post) =
      insertPost "score = excluded.score, comments = excluded.comments, created = excluded.created, last_seen = excluded.last_seen, content = excluded.content" post
    savePost (InsertIfNew post) =
      insertPost "last_seen = excluded.last_seen" post

    -- Not INSERT OR REPLACE, which first deletes the row that 'qualified' needs.
    insertPost update post =
      execute
        conn
        ("INSERT INTO posts (id, score, comments, created, last_seen, content) VALUES (?, ?, ?, ?, ?, ?) ON CONFLICT DO UPDATE SET " <> update)
        (postKey post, (\(Score score) -> score) (post ^. #score), post ^. #comments, formatTime (post ^. #created), formatTime now, formatContent post)

cleanUp :: Connection -> UTCTime -> IO ()
cleanUp conn now = do
  execute conn "DELETE FROM posts WHERE last_seen <= ? AND NOT EXISTS (SELECT 1 FROM qualified WHERE post = posts.id)" (Only (daysAgo 7))
  execute conn "DELETE FROM rounds WHERE time <= ?" (Only (daysAgo 30))
  where
    daysAgo days = formatTime (addUTCTime (negate (days * nominalDay)) now)

readPosts :: Connection -> FeedKey -> UTCTime -> IO [Qualified]
readPosts conn (FeedKey source rule) now =
  query
    conn
    "SELECT id, score, comments, created, content FROM qualified JOIN posts ON id = post\
    \ WHERE source = ? AND rule = ? AND qualified > ? ORDER BY qualified DESC, created DESC, id"
    (sourceKey source, formatRule rule, formatTime (addUTCTime (negate retention) now))
    >>= traverse (fmap restore . postRow)

postRow :: (Text, Int, Int, Text, Text) -> IO Post
postRow (post, score, comments, created, content) = parseRow "posts" [post] $ do
  time <- parseTime created
  parseContent (PostId post) (Score score) comments time content

-- | Posts are not stored with their source, only with their subreddit. That
-- misses those of r/all and r/popular.
readPast :: Connection -> Source -> UTCTime -> IO (Maybe History)
readPast conn source now = withTransaction conn $ do
  registered <- query conn "SELECT min(registered) FROM feeds WHERE source = ?" (Only key)
  case registered of
    [Only (Just text)] -> do
      since <- parseRow "feeds" [key] (parseTime text)
      averages <- query conn "SELECT average FROM sources WHERE source = ? AND listing = ?" (key, formatListing TopMonth)
      hotTimes <- query conn "SELECT succeeded FROM sources WHERE source = ? AND listing = ?" (key, formatListing Hot)
      let hotText = listToMaybe hotTimes >>= fromOnly
      hotAt <- traverse (parseRow "sources" [key, formatListing Hot] . parseTime) hotText
      -- A round gives all its posts its own time.
      hot <- maybe (pure []) (select "last_seen = ?") hotText
      recent <- select "created > ?" (formatTime (addUTCTime (negate (7 * nominalDay)) now))
      pure (Just History {average = Average <$> (listToMaybe averages >>= fromOnly), since, hotAt, hot, recent})
    _ -> pure Nothing
  where
    key = sourceKey source
    select condition time =
      query
        conn
        ("SELECT id, score, comments, created, content FROM posts WHERE " <> condition <> " AND 'r/' || lower(json_extract(content, '$.subreddit')) = ? ORDER BY score DESC, created DESC, id")
        (time :: Text, key)
        >>= traverse postRow

readBudget :: Connection -> IO (Maybe Budget)
readBudget conn = query_ conn "SELECT remaining, resets_at FROM budget" >>= fmap listToMaybe . traverse budgetRow
  where
    budgetRow (remaining, resetsAt) = parseRow "budget" [] (Budget remaining <$> parseTime resetsAt)

writeBudget :: Connection -> Budget -> IO ()
writeBudget conn budget =
  withImmediateTransaction conn $
    execute
      conn
      "INSERT INTO budget (id, remaining, resets_at) VALUES (1, ?, ?)\
      \ ON CONFLICT DO UPDATE SET remaining = excluded.remaining, resets_at = excluded.resets_at"
      (budget ^. #remaining, formatTime (budget ^. #resetsAt))

parseRow :: Text -> [Text] -> Either String a -> IO a
parseRow table key = either (throwIO . UnreadableRow table key) pure
