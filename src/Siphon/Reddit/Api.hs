{-# LANGUAGE DataKinds #-}

module Siphon.Reddit.Api
  ( RedditApi,
    TokenApi,
    ListingApi,
  )
where

import Data.Text (Text)
import Servant.API

-- | The part of Reddit's API that is used, also served by the tests' mock.
-- 'Raw' because what matters is in the status and headers of every response,
-- not only of the successful ones.
type RedditApi = TokenApi :<|> ListingApi

-- | On @www.reddit.com@.
type TokenApi =
  "api"
    :> "v1"
    :> "access_token"
    :> UserAgent
    :> BasicAuth "reddit" ()
    :> ReqBody '[FormUrlEncoded] [(Text, Text)]
    :> Raw

-- | On @oauth.reddit.com@.
type ListingApi =
  "r"
    :> Capture "subreddit" Text
    :> UserAgent
    :> Header' '[Required, Strict] "Authorization" Text
    :> QueryParam' '[Required, Strict] "limit" Int
    :> QueryParam' '[Required, Strict] "raw_json" Int
    :> ("hot" :> Raw :<|> "top" :> QueryParam' '[Required, Strict] "t" Text :> Raw)

type UserAgent = Header' '[Required, Strict] "User-Agent" Text
