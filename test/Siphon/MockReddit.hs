{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

-- | A Reddit on two free local ports, one for each of its hosts.
module Siphon.MockReddit
  ( -- * Server
    Mock (..),
    withMockReddit,
    Received (..),
    settingsOf,
    settingsFor,
    secrets,

    -- * Scenarios
    Scenario,
    Call (..),
    allGood,

    -- * Replies
    Reply (..),
    fixture,
    sample,
    listingOf,
    ok,
    slow,
  )
where

import Control.Concurrent (threadDelay)
import Control.Monad (join)
import Data.Aeson (FromJSON (parseJSON), eitherDecodeFileStrict, withObject, (.:))
import Data.Bifunctor (bimap)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Base64 qualified as Base64
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.CaseInsensitive qualified as CI
import Data.IORef (atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Proxy (Proxy (Proxy))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Network.HTTP.Types (Method, Query, RequestHeaders, ResponseHeaders, mkStatus, status400)
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp (testWithApplication)
import Servant.API ((:<|>) ((:<|>)))
import Servant.Client (BaseUrl (BaseUrl), Scheme (Http))
import Servant.Server hiding (respond)
import Siphon.Reddit.Api (ListingApi, TokenApi)
import Siphon.Reddit.Http (ClientSecret (ClientSecret), Settings (..), defaultTimeout)
import Siphon.Schedule (Listing (..))
import System.FilePath ((<.>), (</>))

data Mock = Mock
  { tokenAddress :: BaseUrl,
    listingAddress :: BaseUrl,
    -- | Replaces the scenario from the next request on.
    play :: Scenario -> IO (),
    -- | All requests to both hosts since the start, oldest first.
    received :: IO [Received]
  }

data Received = Received
  { method :: Method,
    path :: ByteString,
    query :: Query,
    headers :: RequestHeaders,
    body :: ByteString
  }
  deriving (Show, Eq)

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

-- | What must not appear anywhere: these settings' login, also as it is sent, and
-- the token in the fixtures. All made up.
secrets :: [Text]
secrets = ["handwritten-token", "the-client-id", "the-client-secret", sentLogin]
  where
    sentLogin = Text.dropWhileEnd (== '=') (Text.decodeUtf8 (Base64.encode "the-client-id:the-client-secret"))

-- | The replies to the first, second, ... call since the scenario started. The
-- last one repeats.
type Scenario = Call -> NonEmpty (IO Reply)

data Call
  = Login
  | List Text Listing
  deriving (Show, Eq, Ord)

data Reply = Reply
  { status :: Int,
    headers :: ResponseHeaders,
    body :: LazyByteString
  }

instance FromJSON Reply where
  parseJSON = withObject "reply" $ \o ->
    Reply
      <$> o .: "status"
      <*> (map (bimap (CI.mk . Text.encodeUtf8) Text.encodeUtf8) . Map.toList <$> o .: "headers")
      <*> (LBS.fromStrict . Text.encodeUtf8 <$> o .: "body")

allGood :: Scenario
allGood Login = pure (fixture "token")
allGood (List _ Hot) = pure (sample "hot")
allGood (List _ _) = pure (sample "top-month")

-- | A saved response with its status and headers.
fixture :: String -> IO Reply
fixture name = either fail pure =<< eitherDecodeFileStrict ("test/fixtures" </> name <.> "json")

-- | A saved listing.
sample :: String -> IO Reply
sample name = ok <$> LBS.readFile ("test/fixtures" </> name <.> "json")

-- | A listing of saved posts.
listingOf :: [String] -> IO Reply
listingOf names = do
  posts <- traverse (\name -> LBS.readFile ("test/fixtures/posts" </> name <.> "json")) names
  pure (ok ("{\"kind\":\"Listing\",\"data\":{\"children\":[" <> LBS.intercalate "," posts <> "]}}"))

ok :: LazyByteString -> Reply
ok = Reply 200 [("content-type", "application/json; charset=UTF-8"), ("x-ratelimit-remaining", "991.0"), ("x-ratelimit-reset", "280")]

-- | Longer than any test waits.
slow :: IO Reply -> IO Reply
slow = (threadDelay 60_000_000 >>)

withMockReddit :: Scenario -> (Mock -> IO a) -> IO a
withMockReddit scenario action = do
  state <- newIORef (scenario, mempty)
  log' <- newIORef []
  let answer call = join (atomicModifyIORef' state (nextReply call))
      record request = atomicModifyIORef' log' (\requests -> (request : requests, ()))
      serving application = testWithApplication (pure (recording record (application answer)))
      address port = BaseUrl Http "127.0.0.1" port ""
      mock tokenPort listingPort =
        Mock
          { tokenAddress = address tokenPort,
            listingAddress = address listingPort,
            play = \next -> writeIORef state (next, mempty),
            received = reverse <$> readIORef log'
          }
  serving tokenHost $ \tokenPort ->
    serving listingHost $ \listingPort ->
      action (mock tokenPort listingPort)

nextReply :: Call -> (Scenario, Map Call Int) -> ((Scenario, Map Call Int), IO Reply)
nextReply call (scenario, counts) = ((scenario, Map.insert call (count + 1) counts), replies NonEmpty.!! min count (length replies - 1))
  where
    count = fromMaybe 0 (Map.lookup call counts)
    replies = scenario call

tokenHost :: (Call -> IO Reply) -> Wai.Application
tokenHost answer = serveWithContext (Proxy @TokenApi) (anyLogin :. EmptyContext) (\_ () _ -> reply answer Login)
  where
    anyLogin = BasicAuthCheck (const (pure (Authorized ()))) :: BasicAuthCheck ()

listingHost :: (Call -> IO Reply) -> Wai.Application
listingHost answer = serve (Proxy @ListingApi) list
  where
    list name _ _ _ _ = reply answer (List name Hot) :<|> top name
    top name "month" = reply answer (List name TopMonth)
    top name "week" = reply answer (List name TopWeek)
    top _ _ = Tagged (\_ respond -> respond (Wai.responseLBS status400 [] "unexpected period"))

reply :: (Call -> IO Reply) -> Call -> Tagged Handler Wai.Application
reply answer call = Tagged (\request respond -> answer call >>= respond . toWai request)

toWai :: Wai.Request -> Reply -> Wai.Response
toWai request (Reply code headers body) = Wai.responseLBS (mkStatus code "") (map (fmap stayHere) headers) body
  where
    -- A client that follows a saved redirect must not end up at Reddit.
    stayHere value = maybe value (here <>) (ByteString.stripPrefix "https://oauth.reddit.com" value)
    here = "http://" <> fromMaybe "" (Wai.requestHeaderHost request)

recording :: (Received -> IO ()) -> Wai.Middleware
recording record app request respond = do
  body <- LBS.toStrict <$> Wai.strictRequestBody request
  record
    Received
      { method = Wai.requestMethod request,
        path = Wai.rawPathInfo request,
        query = Wai.queryString request,
        headers = Wai.requestHeaders request,
        body = body
      }
  chunks <- newIORef [body]
  let nextChunk = atomicModifyIORef' chunks (\left -> (drop 1 left, ByteString.concat (take 1 left)))
  app (Wai.setRequestBodyChunks nextChunk request) respond
