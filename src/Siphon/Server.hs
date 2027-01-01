{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

module Siphon.Server (server) where

import Data.List.NonEmpty qualified as NonEmpty
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime)
import Effectful
import Servant.API (Union, WithStatus (WithStatus), (:<|>) ((:<|>)))
import Servant.Server (ServerT, respond)
import Siphon.Clock (Clock)
import Siphon.Clock qualified as Clock
import Siphon.Feeds (openFeed)
import Siphon.Health
import Siphon.Preview (preview)
import Siphon.Rule
import Siphon.Server.Api
import Siphon.Signal
import Siphon.Store
import Siphon.Types

server :: (Store :> es, Clock :> es, Signal :> es) => NominalDiffTime -> ServerT Api (Eff es)
server patience = serveFeed patience :<|> servePreview :<|> serveHealth

serveFeed :: (Store :> es, Clock :> es, Signal :> es) => NominalDiffTime -> SubredditParam -> ThresholdParam -> Eff es Feed
serveFeed patience (SubredditParam subreddit) (ThresholdParam percent) =
  Feed source <$> openFeed patience (FeedKey source (Threshold percent))
  where
    source = Sub subreddit

servePreview :: (Store :> es, Clock :> es) => SubredditParam -> Maybe ThresholdParam -> Eff es PreviewPage
servePreview (SubredditParam subreddit) threshold = PreviewPage source chosen <$> preview source chosen
  where
    source = Sub subreddit
    chosen = (\(ThresholdParam percent) -> percent) <$> threshold

serveHealth :: (Store :> es, Clock :> es, Signal :> es) => Eff es (Union '[WithStatus 200 Text, WithStatus 503 Text])
serveHealth = do
  health <- assess <$> Clock.now <*> loadStates <*> sinceLastTick
  case health of
    Healthy -> respond (WithStatus @200 ("ok\n" :: Text))
    Unhealthy reasons -> respond (WithStatus @503 (Text.unlines (NonEmpty.toList reasons)))
