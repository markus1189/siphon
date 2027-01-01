{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

module Siphon.Server.Api
  ( Api,
    Feed (..),
    PreviewPage (..),
    SubredditParam (..),
    ThresholdParam (..),
    errorFormatters,
  )
where

import Data.ByteString.Lazy qualified as LBS
import Data.Char (isDigit)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Text.Read qualified as Text
import Network.HTTP.Media ((//), (/:))
import Network.HTTP.Types (hContentType)
import Servant.API
import Servant.Server (ErrorFormatters (urlParseErrorFormatter), ServerError (errBody, errHeaders), defaultErrorFormatters, err400)
import Siphon.Preview (Preview)
import Siphon.Render (encodeFeed, render)
import Siphon.Render.Preview (previewPage)
import Siphon.Rule
import Siphon.Types
import Text.Blaze.Html.Renderer.Utf8 (renderHtml)

-- | Other parameters are ignored, such as the @view=rss@ of Upvote RSS.
type Api =
  QueryParam' '[Required, Strict] "subreddit" SubredditParam
    :> QueryParam' '[Required, Strict] "threshold" ThresholdParam
    :> Get '[Rss] Feed
    :<|> "preview"
      :> QueryParam' '[Required, Strict] "subreddit" SubredditParam
      :> QueryParam' '[Optional, Strict] "threshold" ThresholdParam
      :> Get '[HtmlPage] PreviewPage
    :<|> "health" :> UVerb 'GET '[PlainText] '[WithStatus 200 Text, WithStatus 503 Text]

data Feed = Feed Source [Qualified]

data Rss

-- | Upvote RSS sends the first one. The others are for clients that ask for them.
instance Accept Rss where
  contentTypes _ = ("text" // "xml" /: utf8) :| ["application" // "rss+xml" /: utf8, "application" // "xml" /: utf8]
    where
      utf8 = ("charset", "utf-8")

instance MimeRender Rss Feed where
  mimeRender _ (Feed source posts) = encodeFeed (render source posts)

data PreviewPage = PreviewPage Source (Maybe Percent) Preview

data HtmlPage

instance Accept HtmlPage where
  contentType _ = "text" // "html" /: ("charset", "utf-8")

instance MimeRender HtmlPage PreviewPage where
  mimeRender _ (PreviewPage source chosen preview) = renderHtml (previewPage source chosen preview)

newtype SubredditParam = SubredditParam Subreddit

instance FromHttpApiData SubredditParam where
  parseUrlPiece name = maybe (Left problem) (Right . SubredditParam) (parseSubreddit name)
    where
      problem = "must be a subreddit's name without r/, not " <> quoted name

newtype ThresholdParam = ThresholdParam Percent

instance FromHttpApiData ThresholdParam where
  parseUrlPiece text = case Text.decimal text of
    -- 'Text.decimal' also accepts a sign.
    Right (percent, "") | Text.all isDigit text -> Right (ThresholdParam (Percent percent))
    _ -> Left ("must be a whole number of percent such as 60, not " <> quoted text)

quoted :: Text -> Text
quoted text = "\"" <> text <> "\""

-- | Servant's own do not name a content type.
errorFormatters :: ErrorFormatters
errorFormatters =
  defaultErrorFormatters
    { urlParseErrorFormatter = \_ _ problem ->
        err400
          { errBody = LBS.fromStrict (encodeUtf8 (Text.pack problem <> "\n")),
            errHeaders = [(hContentType, "text/plain;charset=utf-8")]
          }
    }
