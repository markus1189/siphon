{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

module Siphon.Server
  ( server,
    defaultPatience,
  )
where

import Control.Monad (void, when)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime, addUTCTime)
import Effectful
import Servant.API (Union, WithStatus (WithStatus), (:<|>) ((:<|>)))
import Servant.Server (ServerT, respond)
import Siphon.Clock (Clock)
import Siphon.Clock qualified as Clock
import Siphon.Health
import Siphon.Rule
import Siphon.Schedule (isComing)
import Siphon.Server.Api
import Siphon.Signal
import Siphon.Store
import Siphon.Types

-- | How long a feed's first request waits for the posts.
defaultPatience :: NominalDiffTime
defaultPatience = 10

server :: (Store :> es, Clock :> es, Signal :> es) => NominalDiffTime -> ServerT Api (Eff es)
server patience = serveFeed patience :<|> serveHealth

serveFeed :: (Store :> es, Clock :> es, Signal :> es) => NominalDiffTime -> SubredditParam -> ThresholdParam -> Eff es Feed
serveFeed patience (SubredditParam subreddit) (ThresholdParam percent) = do
  begin <- Clock.now
  registration <- register key begin
  when (registration == Pending) $ do
    wakePoller
    void . awaitRounds (addUTCTime patience begin) $ do
      coming <- isComing <$> Clock.now <*> loadBudget <*> loadStates <*> pure key
      pure (if coming then Nothing else Just ())
  Feed source <$> (Clock.now >>= readFeed key)
  where
    source = Sub subreddit
    key = FeedKey source (Threshold percent)

serveHealth :: (Store :> es, Clock :> es, Signal :> es) => Eff es (Union '[WithStatus 200 Text, WithStatus 503 Text])
serveHealth = do
  health <- assess <$> Clock.now <*> loadStates <*> sinceLastTick
  case health of
    Healthy -> respond (WithStatus @200 ("ok\n" :: Text))
    Unhealthy reasons -> respond (WithStatus @503 (Text.unlines (NonEmpty.toList reasons)))
