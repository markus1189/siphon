{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}

module Siphon.Reddit.ClientTest (tests) where

import Control.Lens ((&), (.~), (^.), (^..))
import Control.Monad ((>=>))
import Data.Aeson (Value (String))
import Data.Aeson.Lens (key)
import Data.ByteString (ByteString)
import Data.ByteString.Lazy (LazyByteString)
import Data.Foldable (for_)
import Data.Generics.Labels ()
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime, addUTCTime, diffUTCTime)
import Effectful
import Effectful.Dispatch.Dynamic (interpret_)
import Effectful.Log (LogMessage (lmMessage))
import Network.HTTP.Types (HeaderName)
import Network.Socket (close)
import Network.Wai.Handler.Warp (openFreePort)
import Servant.Client (BaseUrl (BaseUrl), Scheme (Http))
import Siphon.Clock
import Siphon.FakeWorld (logged, newWorld, requestFeed, runFor, withProcess)
import Siphon.Gen
import Siphon.MockReddit
import Siphon.Reddit
import Siphon.Reddit.Http
import Siphon.Rule (FeedKey (FeedKey))
import Siphon.Schedule
import Siphon.TempDatabase
import Siphon.Types
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "Reddit client"
    [ testGroup "requests" requestTests,
      testGroup "token" tokenTests,
      testGroup "subreddit" subredditTests,
      testGroup "rate limit" rateLimitTests,
      testGroup "outage" outageTests,
      testGroup "secrets" secretTests
    ]

requestTests :: [TestTree]
requestTests =
  [ testCase "every listing is requested as Reddit expects it" $
      withMockReddit allGood $ \mock -> do
        responses <- client mock (traverse get [Hot, TopMonth, TopWeek])
        map postCount responses @?= [Right 10, Right 62, Right 62]
        requests <- drop 1 <$> received mock
        [(method, path, query) | Received {method, path, query} <- requests]
          @?= [ ("GET", "/r/emacs/hot", [("limit", Just "100"), ("raw_json", Just "1")]),
                ("GET", "/r/emacs/top", [("limit", Just "100"), ("raw_json", Just "1"), ("t", Just "month")]),
                ("GET", "/r/emacs/top", [("limit", Just "100"), ("raw_json", Just "1"), ("t", Just "week")])
              ]
        map (sentHeader "Authorization") requests @?= replicate 3 (Just "Bearer handwritten-token"),
    testCase "the login is that of an application" $
      withMockReddit allGood $ \mock -> do
        _ <- fetchOnce mock
        first <- take 1 <$> received mock
        [(method, path, body) | Received {method, path, body} <- first]
          @?= [("POST", "/api/v1/access_token", "grant_type=client_credentials")]
        map (sentHeader "Content-Type") first @?= [Just "application/x-www-form-urlencoded"]
        -- printf 'the-client-id:the-client-secret' | base64
        map (sentHeader "Authorization") first @?= [Just "Basic dGhlLWNsaWVudC1pZDp0aGUtY2xpZW50LXNlY3JldA=="],
    testCase "every request has the User-Agent" $
      withMockReddit allGood $ \mock -> do
        _ <- fetchOnce mock
        requests <- received mock
        map (sentHeader "User-Agent") requests @?= replicate 2 (Just "linux:siphon:0.1.0.0 (by /u/the-user)"),
    testCase "a broken post does not affect the others" $
      withMockReddit (listing (listingOf ["text", "broken", "video"])) $ \mock -> do
        response <- fetchOnce mock
        page <- either (assertFailure . show) pure (response ^. #result)
        page ^.. #posts . traverse . #postId @?= [PostId "w99s43w", PostId "au56ovg"]
        page ^.. #skipped . traverse . #postId @?= [Just (PostId "brokn01")]
  ]

tokenTests :: [TestTree]
tokenTests =
  [ testCase "is reused until shortly before it expires" $
      withMockReddit allGood $ \mock -> do
        time <- newIORef start
        logins <- clientAt time mock $ do
          _ <- get Hot
          sleepUntil (addUTCTime (86400 - 61) start)
          _ <- get Hot
          before <- liftIO (paths mock)
          sleepUntil (addUTCTime (86400 - 59) start)
          _ <- get Hot
          after <- liftIO (paths mock)
          pure (map (length . filter (== loginPath)) [before, after])
        logins @?= [1, 2],
    testGroup
      "is renewed once when it is refused"
      [ testCase name $
          withMockReddit (tokens ("old" :| ["new"]) (listings (refused :| [sample "hot"]))) $ \mock -> do
            response <- fetchOnce mock
            postCount response @?= Right 10
            requests <- received mock
            map (sentHeader "Authorization") (filter (not . isLogin) requests) @?= [Just "Bearer old", Just "Bearer new"]
            length requests @?= 4
      | (name, refused) <- refusals
      ],
    testGroup
      "is not renewed twice"
      [ testCase name $
          withMockReddit (listing refused) $ \mock -> do
            response <- fetchOnce mock
            response ^. #result @?= Left Unauthorized
            requested <- paths mock
            requested @?= [loginPath, hotPath, loginPath, hotPath]
      | (name, refused) <- refusals
      ],
    testCase "the new one is kept" $
      withMockReddit (tokens ("old" :| ["new"]) (listings (fixture "error-expired-token" :| [sample "hot"]))) $ \mock -> do
        _ <- client mock (get Hot >> get Hot)
        requests <- received mock
        map (sentHeader "Authorization") (filter (not . isLogin) requests)
          @?= [Just "Bearer old", Just "Bearer new", Just "Bearer new"],
    testGroup
      "a rejected login ends the attempt"
      [ testCase name $
          withMockReddit (login reply) $ \mock -> do
            response <- fetchOnce mock
            response @?= Response {result = Left Unauthorized, budget = Nothing}
            requested <- paths mock
            requested @?= [loginPath]
      | (name, reply) <-
          [ ("401", fixture "error-login-rejected"),
            ("403 with a page", fixture "error-unauthorized"),
            ("400", withStatus 400 (json "{\"error\":\"invalid_grant\"}")),
            ("200 with an error", json "{\"error\":\"invalid_grant\"}")
          ]
      ],
    testGroup
      "another failure of the login says nothing about the subreddit or the login"
      [ testCase name $
          withMockReddit (login reply) $ \mock -> do
            response <- fetchOnce mock
            response @?= Response {result = Left (Unavailable problem), budget = Nothing}
      | (name, reply, problem) <-
          [ ("503", withStatus 503 (json "{}"), "no token: HTTP 503"),
            ("redirect", fixture "error-missing", "no token: HTTP 302"),
            ("404", withStatus 404 (json "{}"), "no token: HTTP 404"),
            ("not a token", json "[]", "no token: not a token response")
          ]
      ]
  ]
  where
    refusals = [("401", fixture "error-expired-token"), ("403 with a page", fixture "error-unauthorized")]

subredditTests :: [TestTree]
subredditTests =
  [ testCase "a redirect means that it is missing, and is not followed" $
      withMockReddit (listing (fixture "error-missing")) $ \mock -> do
        response <- fetchOnce mock
        response @?= Response {result = Left Missing, budget = Just (Budget 991 (addUTCTime 280 start))}
        requested <- paths mock
        requested @?= [loginPath, hotPath],
    testCase "404 means that it is missing" $
      withMockReddit (listing (withStatus 404 (json "{\"message\":\"Not Found\",\"error\":404}"))) $ \mock -> do
        response <- fetchOnce mock
        response ^. #result @?= Left Missing,
    testCase "403 with a reason means that it is private, and the token is good" $
      withMockReddit (listing (fixture "error-private")) $ \mock -> do
        response <- fetchOnce mock
        response @?= Response {result = Left Private, budget = Just (Budget 990 (addUTCTime 279 start))}
        requested <- paths mock
        requested @?= [loginPath, hotPath],
    testCase "403 without a reason or a page can be anything" $
      withMockReddit (listing (withStatus 403 (json "{\"message\":\"Forbidden\",\"error\":403}"))) $ \mock -> do
        response <- fetchOnce mock
        response ^. #result @?= Left (Unavailable "HTTP 403")
  ]

rateLimitTests :: [TestTree]
rateLimitTests =
  [ testCase "a 429 leaves nothing until the reset, then it recovers" $
      withMockReddit (listings (limited :| [sample "hot"])) $ \mock -> do
        responses <- client mock (traverse get [Hot, Hot])
        map postCount responses @?= [Left RateLimited, Right 10]
        map (^. #budget) responses @?= [Just (Budget 0 (addUTCTime 280 start)), Just (Budget 991 (addUTCTime 280 start))],
    testCase "the scenario can change while the client runs" $
      withMockReddit (listing limited) $ \mock -> do
        responses <- client mock $ do
          before <- traverse get [Hot, Hot]
          liftIO (play mock allGood)
          after <- get Hot
          pure (before <> [after])
        map postCount responses @?= [Left RateLimited, Left RateLimited, Right 10],
    testGroup
      "every 429 pauses all requests"
      [ testCase name $
          for_ [listing, login] $ \scenario ->
            withMockReddit (scenario (change <$> limited)) $ \mock -> do
              response <- fetchOnce mock
              response @?= Response {result = Left RateLimited, budget = Just (Budget 0 (addUTCTime pause start))}
              fmap (\budget -> admit start budget Waiting) (response ^. #budget) @?= Just (WaitUntil (addUTCTime pause start))
      | (name, change, pause) <-
          [ ("until the reset", id, 280),
            ("even if requests are left", with "x-ratelimit-remaining" "500.0", 280),
            ("for retry-after, without a reset", without "x-ratelimit-reset", 120),
            ("for 10 minutes, without any header", without "x-ratelimit-reset" . without "retry-after", 600),
            ("for 10 minutes, if retry-after is a date", without "x-ratelimit-reset" . with "retry-after" "Wed, 30 Dec 2026 12:00:00 GMT", 600),
            ("for 10 minutes, if the headers say 0", with "x-ratelimit-reset" "0" . with "retry-after" "0", 600),
            ("for at most 15 minutes", with "x-ratelimit-reset" "3600", 900)
          ]
      ],
    testGroup
      "the budget"
      [ testCase name $
          withMockReddit (listing (change <$> sample "hot")) $ \mock -> do
            response <- fetchOnce mock
            response ^. #budget @?= expected
      | (name, change, expected) <-
          [ ("is rounded down", with "x-ratelimit-remaining" "5.9" . with "x-ratelimit-reset" "30.9", Just (Budget 5 (addUTCTime 30 start))),
            ("can be used up", with "x-ratelimit-remaining" "0.0", Just (Budget 0 (addUTCTime 280 start))),
            ("is missing without the remaining requests", without "x-ratelimit-remaining", Nothing),
            ("is missing without the reset", without "x-ratelimit-reset", Nothing),
            ("is missing if it is not a number", with "x-ratelimit-remaining" "many", Nothing)
          ]
      ]
  ]

outageTests :: [TestTree]
outageTests =
  [ testCase "5xx" $
      withMockReddit (listing (withStatus 503 (sample "hot"))) $ \mock -> do
        response <- fetchOnce mock
        response @?= Response {result = Left (Unavailable "HTTP 503"), budget = Just (Budget 991 (addUTCTime 280 start))}
        requested <- paths mock
        requested @?= [loginPath, hotPath],
    testCase "another JSON document" $
      withMockReddit (listing (json "{\"message\":\"hello\"}")) $
        fetchOnce >=> unavailableWith "not a listing: ",
    testCase "a page instead of JSON" $
      withMockReddit (listing (withStatus 200 (fixture "error-unauthorized"))) $
        fetchOnce >=> unavailableWith "not a listing: ",
    testCase "no answer to the listing" $
      withMockReddit (listing (slow (sample "hot"))) $
        impatient >=> unavailableWith "timeout",
    testCase "no answer to the login" $
      withMockReddit (login (slow (fixture "token"))) $
        impatient >=> unavailableWith "no token: timeout",
    -- The mock leaves the connection open, so the client waits for the rest.
    testCase "an answer that stops in the middle" $
      withMockReddit (listing (with "content-length" "1000" <$> json "{\"kind\":")) $
        impatient >=> unavailableWith "timeout",
    testCase "nobody listens" $ do
      (port, socket) <- openFreePort
      close socket
      let base = BaseUrl Http "127.0.0.1" port ""
      time <- newIORef start
      response <- clientWith (settingsFor base base) time (get Hot)
      unavailableWith "no token: no connection: " response
      hasNoSecret (show response)
      assertBool (show response) ("refused" `Text.isInfixOf` Text.pack (show response)),
    testCase "being stopped is not an outage" $
      withMockReddit (listing (slow (sample "hot"))) $ \mock -> do
        response <- timeout 200_000 (fetchOnce mock)
        response @?= Nothing
  ]
  where
    impatient mock = do
      time <- newIORef start
      clientWith (settingsOf mock & #requestTimeout .~ 0.2) time (get Hot)

secretTests :: [TestTree]
secretTests =
  [ testCase "are not in the settings" $
      let base = BaseUrl Http "localhost" 80 "" in hasNoSecret (show (settingsFor base base)),
    testGroup
      "are not in the response"
      [ testCase name . withMockReddit scenario $ \mock -> do
          response <- impatient mock
          assertBool (show response) (either (const True) (const False) (response ^. #result))
          hasNoSecret (show response)
      | (name, scenario) <- failures
      ],
    testGroup
      "are not in the log"
      [ testCase name . withMockReddit scenario $ \mock -> withDatabase $ \_ database -> do
          world <- newWorld (\_ _ -> (0,) <$> impatient mock)
          withProcess world database $ \process -> do
            _ <- requestFeed process (FeedKey (sub "emacs") (percent 60))
            runFor world 30 process
          messages <- logged world
          assertBool (show messages) (any (("failed" `Text.isInfixOf`) . lmMessage) messages)
          hasNoSecret (show messages)
      | (name, scenario) <- failures
      ]
  ]
  where
    impatient mock = do
      time <- newIORef start
      clientWith (settingsOf mock & #requestTimeout .~ 0.2) time (get Hot)
    failures =
      [ ("rejected login", login (fixture "error-login-rejected")),
        ("rejected token", listing (fixture "error-expired-token")),
        ("5xx", listing (withStatus 500 (sample "hot"))),
        ("not a listing", listing (json "{}")),
        -- It has the request with its headers inside.
        ("exception of http-client", listing (with "content-encoding" "gzip" <$> sample "hot")),
        ("timeout", listing (slow (sample "hot"))),
        ("token that cannot be sent", tokens (pure "handwritten-token\n") allGood),
        ("token response with a missing field", login (json "{\"access_token\":\"handwritten-token\"}")),
        ("token response with a syntax error", login (json "{\"access_token\":\"x\",handwritten-token"))
      ]

-- Scenarios

listing :: IO Reply -> Scenario
listing = listings . pure

listings :: NonEmpty (IO Reply) -> Scenario
listings replies call = case call of
  Login -> allGood Login
  List _ _ -> replies

login :: IO Reply -> Scenario
login reply call = case call of
  Login -> pure reply
  List _ _ -> allGood call

tokens :: NonEmpty Text -> Scenario -> Scenario
tokens names scenario call = case call of
  Login -> fmap named names
  List _ _ -> scenario call
  where
    named name = (\(Reply code headers body) -> Reply code headers (body & key "access_token" .~ String name)) <$> fixture "token"

limited :: IO Reply
limited = fixture "error-rate-limited"

json :: LazyByteString -> IO Reply
json = pure . ok

withStatus :: Int -> IO Reply -> IO Reply
withStatus code = fmap (\reply -> reply {status = code})

with :: HeaderName -> ByteString -> Reply -> Reply
with name value reply = case without name reply of
  Reply code headers body -> Reply code ((name, value) : headers) body

without :: HeaderName -> Reply -> Reply
without name (Reply code headers body) = Reply code (filter ((/= name) . fst) headers) body

-- The client

settingsOf :: Mock -> Settings
settingsOf mock = settingsFor (tokenAddress mock) (listingAddress mock)

settingsFor :: BaseUrl -> BaseUrl -> Settings
settingsFor tokenUrl listingUrl =
  Settings
    { tokenUrl = tokenUrl,
      listingUrl = listingUrl,
      clientId = "the-client-id",
      clientSecret = ClientSecret "the-client-secret",
      userName = "the-user",
      requestTimeout = defaultTimeout
    }

fetchOnce :: Mock -> IO Response
fetchOnce mock = client mock (get Hot)

-- | One client for all requests, at a time that stands still.
client :: Mock -> Eff '[Reddit, Clock, IOE] a -> IO a
client mock action = newIORef start >>= \time -> clientAt time mock action

clientAt :: IORef UTCTime -> Mock -> Eff '[Reddit, Clock, IOE] a -> IO a
clientAt time mock = clientWith (settingsOf mock) time

clientWith :: Settings -> IORef UTCTime -> Eff '[Reddit, Clock, IOE] a -> IO a
clientWith settings time = runEff . runFakeClock time . runRedditHttp settings

runFakeClock :: (IOE :> es) => IORef UTCTime -> Eff (Clock : es) a -> Eff es a
runFakeClock time = interpret_ $ \case
  Now -> liftIO (readIORef time)
  TimeAwake -> liftIO (flip diffUTCTime start <$> readIORef time)
  SleepUntil next -> liftIO (writeIORef time next)

get :: (Reddit :> es) => Listing -> Eff es Response
get = fetch . Job Routine (sub "emacs")

-- Results

postCount :: Response -> Either RedditError Int
postCount response = length . (^. #posts) <$> response ^. #result

unavailableWith :: Text -> Response -> Assertion
unavailableWith prefix response = case response ^. #result of
  Left (Unavailable problem) | prefix `Text.isPrefixOf` problem, length (Text.lines problem) == 1 -> pure ()
  _ -> assertFailure (show response)

hasNoSecret :: String -> Assertion
hasNoSecret text =
  -- The last one is the Basic login, without its padding.
  for_ ["handwritten-token", "the-client-secret", "dGhlLWNsaWVudC1pZDp0aGUtY2xpZW50LXNlY3JldA"] $ \secret ->
    assertBool text (not (secret `Text.isInfixOf` Text.pack text))

loginPath, hotPath :: ByteString
loginPath = "/api/v1/access_token"
hotPath = "/r/emacs/hot"

isLogin :: Received -> Bool
isLogin Received {path} = path == loginPath

paths :: Mock -> IO [ByteString]
paths mock = map (\Received {path} -> path) <$> received mock

sentHeader :: HeaderName -> Received -> Maybe ByteString
sentHeader name Received {headers} = lookup name headers
