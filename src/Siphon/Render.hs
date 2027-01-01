{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}

module Siphon.Render
  ( render,
    encodeFeed,

    -- * For other pages
    feedTitle,
    WebUrl,
    redditUrl,
    linkTo,
  )
where

import Conduit (concatMapC, runConduitPure, sinkLazyBuilder, (.|))
import Control.Lens ((^.))
import Control.Monad (guard)
import Data.ByteString.Lazy (LazyByteString)
import Data.Char (isHexDigit)
import Data.Foldable (for_, traverse_)
import Data.Generics.Labels ()
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Text.Lazy qualified as LText
import Data.Version (makeVersion)
import Data.XML.Types (Content (ContentText), Event (EventBeginDocument, EventContent, EventEndElement))
import Network.URI (URI (uriAuthority, uriScheme), URIAuth (uriRegName), escapeURIString, isReserved, isUnreserved, parseURI)
import Siphon.Rule (Qualified, qualifiedPost)
import Siphon.Types
import Text.Blaze.Html.Renderer.Text (renderHtml)
import Text.Blaze.Html5 ((!))
import Text.Blaze.Html5 qualified as H
import Text.Blaze.Html5.Attributes qualified as A
import Text.RSS.Conduit.Render (renderRssDocument)
import Text.RSS.Types (RssChannelExtension (NoChannelExtensions), RssDocument (..), RssDocument', RssGuid (GuidText), RssItem (..), RssItem', RssItemExtension (NoItemExtensions), RssURI (RssURI))
import Text.XML.Stream.Render (def, document, renderBuilder)
import URI.ByteString qualified as Rss

render :: Source -> [Qualified] -> RssDocument'
render source posts =
  RssDocument
    { documentVersion = makeVersion [2, 0],
      -- As in Upvote RSS: scoring rules in elfeed match on it.
      channelTitle = "/" <> sourceName source,
      channelLink = rssUri (redditUrl ("/" <> sourceName source <> "/")),
      channelDescription = "Posts from " <> sourceName source <> " that passed a score rule",
      channelItems = map (renderPost . qualifiedPost) posts,
      channelLanguage = "",
      channelCopyright = "",
      channelManagingEditor = "",
      channelWebmaster = "",
      channelPubDate = Nothing,
      channelLastBuildDate = Nothing,
      channelCategories = [],
      channelGenerator = "Siphon",
      channelDocs = Nothing,
      channelCloud = Nothing,
      channelTtl = Nothing,
      channelImage = Nothing,
      channelRating = "",
      channelTextInput = Nothing,
      channelSkipHours = mempty,
      channelSkipDays = mempty,
      channelExtensions = NoChannelExtensions
    }

renderPost :: Post -> RssItem'
renderPost post =
  RssItem
    { itemTitle = feedTitle post,
      itemLink = Just (rssUri (fromMaybe discussion (webUrl (post ^. #url)))),
      itemDescription = LText.toStrict (renderHtml (description discussion post)),
      itemAuthor = "",
      itemCategories = [],
      itemComments = Just (rssUri discussion),
      itemEnclosure = [],
      -- Elfeed derives the ID of an entry from this text. A URI would be
      -- percent-encoded, and existing entries would come back as new ones.
      itemGuid = Just (GuidText (reddit <> post ^. #permalink)),
      itemPubDate = Just (post ^. #created),
      itemSource = Nothing,
      itemExtensions = NoItemExtensions
    }
  where
    discussion = redditUrl (post ^. #permalink)

-- | With the suffixes of Upvote RSS, but without its changes to punctuation.
feedTitle :: Post -> Text
feedTitle post
  | post ^. #nsfw && not ("nsfw" `Text.isInfixOf` Text.toLower title) = title <> " [NSFW]"
  | otherwise = title
  where
    title = post ^. #title <> suffix
    suffix
      | linksTo "www.reddit.com/gallery/" || linksTo "imgur" && linksTo "gallery" = " (Gallery)"
      | linksTo "v.redd.it" = " (Video)"
      | domain == "reddit.com" = " (/r/" <> subredditName (post ^. #subreddit) <> ")"
      | Text.null domain || "self." `Text.isPrefixOf` domain = ""
      | otherwise = " (" <> domain <> ")"
    linksTo part = part `Text.isInfixOf` link
    Url link = post ^. #url
    domain = post ^. #domain

description :: WebUrl -> Post -> H.Html
description discussion post = do
  H.p $ do
    "Score: " <> H.toHtml score <> " · "
    linkTo discussion ("Comments: " <> H.toHtml (post ^. #comments))
  bodyHtml (post ^. #body)
  where
    Score score = post ^. #score
    target = fromMaybe discussion (webUrl (post ^. #url))
    bodyHtml (SelfText text) = authorText text
    bodyHtml (Article link preview text) = do
      H.p (urlHtml link)
      for_ preview $ H.p . linkIfValid link . imageHtml
      authorText text
    bodyHtml (Gallery images text) = do
      let (inline, more) = NonEmpty.splitAt 3 images
      traverse_ (H.p . imageHtml) inline
      case length more of
        0 -> mempty
        count -> H.p (linkTo target ("+" <> H.toHtml count <> " more"))
      authorText text
    bodyHtml (Video link preview text) = do
      for_ preview $ H.p . linkIfValid link . imageHtml
      H.p ("Video: " <> urlHtml link)
      authorText text
    bodyHtml (Crosspost origin original) = do
      H.p ("Crossposted from " <> linkTo (originUrl origin original) (H.toHtml ("r/" <> subredditName origin)))
      bodyHtml original
    bodyHtml Removed = H.p "This post was removed."
    -- A text post brings no link of its own, so this one leads to the original.
    originUrl _ (SelfText _) = target
    originUrl origin _ = redditUrl ("/r/" <> subredditName origin <> "/")

authorText :: Maybe Html -> H.Html
authorText = traverse_ $ \(Html html) -> H.preEscapedText (absoluteLinks html)

-- | Reddit links to its own pages with a path only.
absoluteLinks :: Text -> Text
absoluteLinks html = case Text.splitOn start html of
  [] -> html
  before : links -> before <> foldMap absolute links
  where
    start = "href=\"/"
    absolute link
      | "/" `Text.isPrefixOf` link = start <> link
      | otherwise = "href=\"" <> reddit <> "/" <> link

imageHtml :: Image -> H.Html
imageHtml (Image url) = for_ (webUrl url) $ \(WebUrl source) -> H.img ! A.src (H.toValue source) ! A.alt ""

urlHtml :: Url -> H.Html
urlHtml link@(Url url) = linkIfValid link (H.toHtml url)

linkIfValid :: Url -> H.Html -> H.Html
linkIfValid = maybe id linkTo . webUrl

linkTo :: WebUrl -> H.Html -> H.Html
linkTo (WebUrl url) = H.a ! A.href (H.toValue url)

-- | An http or https URL that is a valid URI: percent-encoded, ASCII only.
newtype WebUrl = WebUrl Text

reddit :: Text
reddit = "https://www.reddit.com"

redditUrl :: Text -> WebUrl
redditUrl path = WebUrl (encodeUrl (reddit <> path))

webUrl :: Url -> Maybe WebUrl
webUrl (Url url) = do
  uri <- parseURI (Text.unpack encoded)
  authority <- uriAuthority uri
  guard (Text.toLower (Text.pack (uriScheme uri)) `elem` ["http:", "https:"])
  guard (not (null (uriRegName authority)))
  pure (WebUrl encoded)
  where
    encoded = encodeUrl (Text.strip url)

-- | Percent-encodes what a URI must not contain, and nothing else. What is
-- already encoded stays as it is, so encoding twice changes nothing.
encodeUrl :: Text -> Text
encodeUrl url = scheme <> separator <> escape "[]" authority <> escape "" path <> Text.take 1 fragment <> escape "" (Text.drop 1 fragment)
  where
    (scheme, afterScheme) = Text.breakOn "://" url
    (separator, hierarchy) = Text.splitAt 3 afterScheme
    (authority, afterAuthority) = Text.break (`elem` ("/?#" :: String)) hierarchy
    (path, fragment) = Text.break (== '#') afterAuthority

-- | Keeps the given characters although a URI allows them only in some places.
escape :: String -> Text -> Text
escape kept text = case Text.splitOn "%" text of
  [] -> text
  before : parts -> escapeChars before <> foldMap afterPercent parts
  where
    afterPercent part
      | Text.length (Text.takeWhile isHexDigit (Text.take 2 part)) == 2 = "%" <> escapeChars part
      | otherwise = "%25" <> escapeChars part
    escapeChars = Text.pack . escapeURIString allowed . Text.unpack
    allowed c = c `elem` kept || (isReserved c || isUnreserved c) && c `notElem` ("[]#" :: String)

-- | rss-conduit wants a parsed URI, and changes it when writing it out: @%2F@
-- becomes @/@, @?a+b@ becomes @?a%2Bb=@. Only the host is written as it is.
rssUri :: WebUrl -> RssURI
rssUri (WebUrl url) =
  RssURI
    Rss.URI
      { Rss.uriScheme = Rss.Scheme (encodeUtf8 scheme),
        Rss.uriAuthority = Just (Rss.Authority Nothing (Rss.Host (encodeUtf8 (Text.drop 3 rest))) Nothing),
        Rss.uriPath = "",
        Rss.uriQuery = Rss.Query [],
        Rss.uriFragment = Nothing
      }
  where
    (scheme, rest) = Text.breakOn "://" url

-- | One XML element per line.
encodeFeed :: RssDocument' -> LazyByteString
encodeFeed feed =
  runConduitPure $
    document (renderRssDocument feed) .| concatMapC prepare .| renderBuilder def .| sinkLazyBuilder
  where
    prepare EventBeginDocument = [EventBeginDocument, newline]
    prepare event@(EventEndElement _) = [event, newline]
    prepare (EventContent (ContentText text)) = [EventContent (ContentText (Text.filter allowedInXml text))]
    prepare event = [event]
    newline = EventContent (ContentText "\n")

-- | XML 1.0 forbids the others even as character references. Surrogates cannot
-- occur in 'Text'.
allowedInXml :: Char -> Bool
allowedInXml c = c >= ' ' && c /= '\xFFFE' && c /= '\xFFFF' || c `elem` ("\t\n\r" :: String)
