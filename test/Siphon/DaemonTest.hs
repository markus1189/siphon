{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The whole daemon with real HTTP, SQLite and threads. Only its clock runs
-- faster, or every test would have to wait for the gap between requests.
module Siphon.DaemonTest (tests) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (Async, forConcurrently, waitCatch, withAsync)
import Control.Exception (IOException, bracket, displayException, try)
import Control.Lens (filtered, has, to, (^..))
import Data.Aeson.Lens (key, values, _Integral, _String)
import Data.ByteString (ByteString)
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Foldable (for_)
import Data.List (isInfixOf, isPrefixOf, sort, tails)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, diffUTCTime, getCurrentTime)
import Database.SQLite.Simple (execute_, withConnection)
import Effectful
import Effectful.Dispatch.Dynamic (interpret_)
import Effectful.Log (Log, LogLevel (LogAttention, LogTrace), LogMessage (lmLevel, lmMessage), runLog)
import Log.Backend.LogList (LogList, getLogList, newLogList, withLogListLogger)
import Network.HTTP.Client qualified as Http
import Network.HTTP.Types (hContentType, statusCode)
import Network.Socket
import Network.Socket.ByteString (sendAll)
import Siphon.Clock (Clock (..), waitWith)
import Siphon.Daemon
import Siphon.Feeds (defaultPatience)
import Siphon.Gen hiding (save)
import Siphon.MockReddit (Call (Login), Mock (received), Scenario, allGood, fixture, sample, secrets, settingsOf, slow, withMockReddit)
import Siphon.Store
import Siphon.Store.Sqlite
import Siphon.TempDatabase
import System.FilePath (takeDirectory, (</>))
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))
import Text.XML (def, parseLBS)
import Text.XML.Cursor (content, element, fromDocument, ($/), (&/), (&//))

tests :: TestTree
tests =
  testGroup
    "Daemon"
    [ testGroup "feeds" feedTests,
      testGroup "preview" previewTests,
      testGroup "health" healthTests,
      testGroup "bad requests register nothing" badRequestTests,
      testGroup "ends" endTests,
      testGroup "says in one line why it does not start" startTests,
      testCase "listens on 127.0.0.1 only" $
        withWorld allGood $ \world -> withDaemon world patient $ \daemon -> do
          connects daemon (127, 0, 0, 1) >>= (@?= True)
          connects daemon (127, 0, 0, 2) >>= (@?= False),
      testCase "no credentials in answers and log" $
        for_ [allGood, rejected] $ \scenario ->
          withWorld scenario $ \world -> withDaemon world patient $ \daemon -> do
            answers <- traverse (get daemon) [emacs60, "/health", "/?subreddit=emacs"]
            messages <- getLogList (messages world)
            assertBool "nothing was logged" (not (null messages))
            for_ ("the-user" : secrets) $ \secret ->
              assertBool (Text.unpack secret) (not (Text.unpack secret `isInfixOf` show (answers, messages)))
    ]

feedTests :: [TestTree]
feedTests =
  [ testCase "the first request returns the qualified posts, the second one without asking Reddit" $
      withWorld allGood $ \world -> withDaemon world patient $ \daemon -> do
        expected <- sort <$> permalinksFrom 17
        first <- get daemon emacs60
        requests <- received (mock world)
        second <- get daemon emacs60
        (code first, contentType first) @?= (200, Just "text/xml;charset=utf-8")
        sort (guids first) @?= expected
        second @?= first
        after <- received (mock world)
        after @?= requests,
    testCase "a new feed wakes up the poller" $
      withWorld allGood $ \world -> withDaemon world 45 $ \daemon -> do
        -- After each one it sleeps until the next minute, longer than the server
        -- waits. The first one could come before it even starts.
        answers <- traverse (\target -> get daemon target <* threadDelay 50_000) [emacs60, "/?subreddit=haskell&threshold=90"]
        expected <- traverse permalinksFrom [17, 25]
        map (sort . guids) answers @?= map sort expected,
    testCase "a restart keeps the feed" $
      withWorld allGood $ \world -> do
        before <- withDaemon world patient (`get` emacs60)
        requests <- received (mock world)
        after <- withDaemon world patient (`get` emacs60)
        assertBool "no posts" (not (null (guids before)))
        after @?= before
        received (mock world) >>= (@?= requests),
    testCase "a missing subreddit gives an empty feed, and no second threshold waits for it" $
      withWorld missing $ \world -> withDaemon world patient $ \daemon -> do
        answers <- traverse (get daemon) [emacs60, "/?subreddit=emacs&threshold=70&view=rss"]
        map (\answer -> (code answer, guids answer)) answers @?= [(200, []), (200, [])]
        get daemon "/health" >>= (@?= Answer 503 (Just "text/plain;charset=utf-8") "r/emacs: subreddit does not exist\n"),
    testCase "new feeds at the same time all get their posts" $
      withWorld allGood $ \world -> withDaemon world patient $ \daemon -> do
        let names = ["emacs", "haskell", "nixos", "rust", "ocaml", "elisp"]
        counts <-
          forConcurrently [(name, threshold) | name <- names, threshold <- ["60", "90"]] $ \(name, threshold) ->
            (threshold,) . length . guids <$> get daemon ("/?subreddit=" <> name <> "&threshold=" <> threshold)
        sort counts @?= replicate 6 ("60" :: String, 7) <> replicate 6 ("90", 6),
    testCase "with many stored posts, new feeds do not wait longer than they should" $
      withWorld allGood $ \world -> do
        -- Of a source without a feed, which is enough to make reading them slow.
        withConnection (path world) $ \conn ->
          execute_ conn "WITH RECURSIVE n (i) AS (SELECT 1 UNION ALL SELECT i + 1 FROM n WHERE i < 50000) INSERT INTO qualified SELECT 'r/other', 'threshold=60', 'post' || i, '2026-12-29T00:00:00.000000000000Z' FROM n"
        withDaemon world defaultPatience $ \daemon -> do
          began' <- getCurrentTime
          answers <- forConcurrently [1 .. 16 :: Int] $ \n -> get daemon ("/?subreddit=new" <> show n <> "&threshold=60")
          duration <- (`diffUTCTime` began') <$> getCurrentTime
          -- There is a second between requests, so some have to give up.
          assertBool "nobody had to wait to the end" (any (null . guids) answers)
          -- 10 seconds are half a second here.
          assertBool (show duration) (duration < 2),
    testCase "without an answer from Reddit the feed is empty, and a client that has gone does no harm" $
      withWorld (\_ -> pure (slow (sample "hot"))) $ \world -> withDaemon world defaultPatience $ \daemon -> do
        withConnectionTo daemon (127, 0, 0, 1) $ \client -> do
          -- Closes with a reset, or Warp could still send its response.
          setSockOpt client Linger (StructLinger 1 0)
          sendAll client "GET /?subreddit=emacs&threshold=60 HTTP/1.1\r\nHost: localhost\r\n\r\n"
          waitFor (not . null <$> received (mock world))
        -- This one starts later, so its wait also ends later.
        answer <- get daemon emacs60
        (code answer, guids answer) @?= (200, [])
        get daemon "/health" >>= (@?= 200) . code
  ]

previewTests :: [TestTree]
previewTests =
  [ testCase "of an unknown subreddit registers nothing and asks Reddit nothing" $
      withWorld allGood $ \world -> withDaemon world patient $ \daemon -> do
        answer <- get daemon "/preview?subreddit=emacs"
        (code answer, contentType answer) @?= (200, Just "text/html;charset=utf-8")
        assertBool (show answer) ("does not know r/emacs yet" `isInfixOf` show (body answer))
        states world >>= (@?= [])
        received (mock world) >>= (@?= []),
    testCase "of a known one shows its posts and changes nothing" $
      withWorld allGood $ \world -> withDaemon world patient $ \daemon -> do
        -- The sampled posts are from there.
        _ <- get daemon "/?subreddit=haskell&threshold=60"
        before <- (,) <$> states world <*> received (mock world)
        answers <- traverse (get daemon) ["/preview?subreddit=haskell", "/preview?subreddit=Haskell&threshold=90"]
        map code answers @?= [200, 200]
        for_ answers $ \answer -> assertBool (show answer) (length (filter ("class=\\\"post\\\"><a" `isPrefixOf`) (tails (show (body answer)))) == 10)
        (,) <$> states world <*> received (mock world) >>= (@?= before)
  ]

healthTests :: [TestTree]
healthTests =
  [ testCase "is green at the start and registers nothing" $
      withWorld allGood $ \world -> withDaemon world patient $ \daemon -> do
        get daemon "/health" >>= (@?= Answer 200 (Just "text/plain;charset=utf-8") "ok\n")
        states world >>= (@?= [])
  ]

badRequestTests :: [TestTree]
badRequestTests =
  [ testCase path . withWorld allGood $ \world -> withDaemon world patient $ \daemon -> do
      answer <- get daemon path
      (code answer, contentType answer) @?= (400, Just "text/plain;charset=utf-8")
      assertBool (show answer) (LBS.toStrict (body answer) == problem <> "\n")
      states world >>= (@?= [])
      received (mock world) >>= (@?= [])
  | (path, problem) <-
      [ ("/", "Query parameter subreddit is required"),
        ("/?subreddit=emacs", "Query parameter threshold is required"),
        ("/?threshold=60", "Query parameter subreddit is required"),
        ("/?subreddit=&threshold=60", badSubreddit ""),
        ("/?subreddit=r/emacs&threshold=60", badSubreddit "r/emacs"),
        ("/?subreddit=%C3%A9&threshold=60", badSubreddit "\xc3\xa9"),
        ("/?subreddit=emacs&threshold=", badThreshold ""),
        ("/?subreddit=emacs&threshold=-1", badThreshold "-1"),
        ("/?subreddit=emacs&threshold=%2B1", badThreshold "+1"),
        ("/?subreddit=emacs&threshold=60x", badThreshold "60x"),
        ("/?subreddit=emacs&threshold=0.5", badThreshold "0.5"),
        ("/preview", "Query parameter subreddit is required"),
        ("/preview?subreddit=r/emacs", badSubreddit "r/emacs"),
        ("/preview?subreddit=emacs&threshold=x", badThreshold "x")
      ]
  ]
  where
    badSubreddit text = "Error parsing query parameter subreddit failed: must be a subreddit's name without r/, not \"" <> text <> "\""
    badThreshold text = "Error parsing query parameter threshold failed: must be a whole number of percent such as 60, not \"" <> text <> "\""

-- | The triggers each break only one of the threads.
endTests :: [TestTree]
endTests =
  [ testCase name . withWorld allGood $ \world -> withDaemon world patient $ \daemon -> do
      withConnection (path world) (`execute_` ("CREATE TRIGGER broken BEFORE INSERT ON " <> table <> " BEGIN SELECT RAISE(ABORT, 'broken for the test'); END"))
      -- Warp's threads only end with the process, so this could wait forever.
      withAsync (get daemon emacs60) $ \_ ->
        inTime (waitCatch (running daemon)) >>= \case
          Left exception -> assertBool (displayException exception) ("broken for the test" `isInfixOf` displayException exception)
          Right () -> assertFailure "ended without an exception"
  | (name, table) <- [("if the database fails during a request", "feeds"), ("if the poller fails", "rounds")]
  ]

startTests :: [TestTree]
startTests =
  [ testCase "no argument" $
      failsWith (\_ _ -> pure ([], login)) "usage: siphon SETTINGS.dhall",
    testCase "no settings" $
      failsWith (\_ directory -> pure ([directory </> "none.dhall"], login)) "cannot read the settings: ",
    testCase "bad settings" $
      failsWith (\_ directory -> (,login) <$> settings directory "{ prot = 1 }") "unknown setting prot",
    testCase "no login" $
      failsWith (\port directory -> (,drop 1 login) <$> settings directory (valid port directory)) "missing in the environment: REDDIT_CLIENT_ID",
    testCase "database in a directory that does not exist" $
      failsWith (\port directory -> (,login) <$> settings directory (valid port (directory </> "none"))) "cannot use the database: ",
    testCase "port taken" $
      bracket (listenLocally 0) close $ \other -> do
        taken <- socketPort other
        failsWith (\_ directory -> (,login) <$> settings directory (valid taken directory)) ("cannot listen on 127.0.0.1:" <> Text.pack (show taken) <> ": ")
  ]
  where
    login = [("REDDIT_CLIENT_ID", "the-client-id"), ("REDDIT_CLIENT_SECRET", "the-client-secret"), ("REDDIT_USER", "the-user")]
    settings directory text = [directory </> "settings.dhall"] <$ writeFile (directory </> "settings.dhall") text
    valid port directory = "{ port = " <> show port <> ", databasePath = " <> show (directory </> "new.db") <> " }"

    failsWith :: (PortNumber -> FilePath -> IO ([String], [(String, String)])) -> Text -> Assertion
    failsWith prepare problem = withWorld allGood $ \world -> do
      port <- bracket (listenLocally 0) close socketPort
      (arguments, environment) <- prepare port (takeDirectory (path world))
      inTime (run world (siphon arguments environment))
      logged <- getLogList (messages world)
      case logged of
        [message] -> do
          lmLevel message @?= LogAttention
          assertBool (show message) (problem `Text.isInfixOf` lmMessage message)
          length (Text.lines (lmMessage message)) @?= 1
        _ -> assertFailure (show logged)

missing, rejected :: Scenario
missing Login = pure (fixture "token")
missing _ = pure (fixture "error-missing")
rejected Login = pure (fixture "error-login-rejected")
rejected call = allGood call

emacs60 :: String
emacs60 = "/?subreddit=emacs&threshold=60&view=rss"

-- | The GUIDs of the posts in the sampled hot listing that have this score. At
-- 60 and 90% of the average 27 it must be at least 17 and 25.
permalinksFrom :: Int -> IO [Text]
permalinksFrom score = do
  listing <- LBS.readFile "test/fixtures/hot.json"
  pure (listing ^.. key "data" . key "children" . values . key "data" . filtered (has (key "score" . _Integral . filtered (>= score))) . key "permalink" . _String . to ("https://www.reddit.com" <>))

-- What survives a restart

data World = World
  { mock :: Mock,
    path :: FilePath,
    database :: Database,
    began :: UTCTime,
    messages :: LogList
  }

withWorld :: Scenario -> (World -> IO a) -> IO a
withWorld scenario action =
  withMockReddit scenario $ \mock -> withDatabase $ \path database -> do
    began <- getCurrentTime
    newLogList >>= action . World mock path database began

states :: World -> IO [Text]
states world = map (Text.pack . show) <$> runEff (runStore (database world) loadStates)

run :: World -> Eff '[Log, Clock, IOE] a -> IO a
run world action = withLogListLogger (messages world) $ \logger ->
  runEff . runFastClock (began world) $ runLog "siphon" logger LogTrace action

-- | Starts at a time when no source is polled in the next minutes.
runFastClock :: (IOE :> es) => UTCTime -> Eff (Clock : es) a -> Eff es a
runFastClock began = interpret_ $ \case
  Now -> liftIO fastNow
  TimeAwake -> liftIO fastAwake
  SleepUntil time -> liftIO (waitWith fastNow fastAwake (threadDelay . ceiling . (* 1000000) . (/ speed)) time)
  where
    speed = 20
    fastAwake = (* speed) . (`diffUTCTime` began) <$> getCurrentTime
    fastNow = (`addUTCTime` start) <$> fastAwake

-- The daemon

data Daemon = Daemon
  { port :: PortNumber,
    running :: Async ()
  }

withDaemon :: World -> NominalDiffTime -> (Daemon -> IO a) -> IO a
withDaemon world patience action =
  bracket (listenLocally 0) close $ \listener -> do
    port <- socketPort listener
    withAsync (run world (runDaemon patience (settingsOf (mock world)) (database world) listener)) (action . Daemon port)

-- | For tests that need the posts, however slow the machine is. Far longer than
-- 'inTime' allows.
patient :: NominalDiffTime
patient = 3600

data Answer = Answer
  { code :: Int,
    contentType :: Maybe ByteString,
    body :: LazyByteString
  }
  deriving (Show, Eq)

get :: Daemon -> String -> IO Answer
get daemon target = inTime $ do
  manager <- Http.newManager Http.defaultManagerSettings
  request <- Http.parseRequest ("http://127.0.0.1:" <> show (port daemon) <> target)
  response <- Http.httpLbs request manager
  pure (Answer (statusCode (Http.responseStatus response)) (lookup hContentType (Http.responseHeaders response)) (Http.responseBody response))

guids :: Answer -> [Text]
guids answer = case parseLBS def (body answer) of
  Left problem -> error (displayException problem)
  Right document -> fromDocument document $/ element "channel" &/ element "item" &/ element "guid" &// content

connects :: Daemon -> (Int, Int, Int, Int) -> IO Bool
connects daemon address = either (const False :: IOException -> Bool) (const True) <$> try (withConnectionTo daemon address (const (pure ())))

withConnectionTo :: Daemon -> (Int, Int, Int, Int) -> (Socket -> IO a) -> IO a
withConnectionTo daemon (a, b, c, d) action =
  bracket (socket AF_INET Stream defaultProtocol) close $ \connection -> do
    connect connection (SockAddrInet (port daemon) (tupleToHostAddress (fromIntegral a, fromIntegral b, fromIntegral c, fromIntegral d)))
    action connection

waitFor :: IO Bool -> IO ()
waitFor condition = inTime go
  where
    go = condition >>= \done -> if done then pure () else threadDelay 1_000 >> go

inTime :: IO a -> IO a
inTime action = timeout 10_000_000 action >>= maybe (assertFailure "takes too long") pure
