{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- | How values are written to the database. Spelled out instead of derived, so
-- that renaming something in the code cannot change what is stored.
module Siphon.Store.Format
  ( formatTime,
    parseTime,
    parseSource,
    formatRule,
    parseRule,
    formatListing,
    parseListing,
    formatProblem,
    parseProblem,
    formatContent,
    parseContent,
  )
where

import Control.Lens ((^.))
import Data.Aeson (Key, Object, Value, eitherDecodeStrictText, object, withObject, (.:), (.=))
import Data.Aeson.Text (encodeToLazyText)
import Data.Aeson.Types (Parser, parseEither)
import Data.Generics.Labels ()
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Lazy qualified as LText
import Data.Time (UTCTime (UTCTime), defaultTimeLocale, fromGregorian, parseTimeM)
import Data.Time qualified as Time
import Siphon.Rule
import Siphon.Schedule
import Siphon.Types
import Text.Read (readEither)

-- | Exact, and always equally long, so that SQLite sorts and compares it
-- correctly. Its date functions can read it too.
formatTime :: UTCTime -> Text
formatTime = Text.pack . Time.formatTime defaultTimeLocale "%0Y-%m-%dT%H:%M:%S%12QZ" . max earliest . min latest
  where
    -- Reddit could send any number as the creation time.
    earliest = UTCTime (fromGregorian 0 1 1) 0
    latest = UTCTime (fromGregorian 9999 12 31) 0

parseTime :: Text -> Either String UTCTime
parseTime text = maybe (invalid "time" text) Right (parseTimeM False defaultTimeLocale "%Y-%m-%dT%H:%M:%S%QZ" (Text.unpack text))

-- | Reads a 'sourceName'.
parseSource :: Text -> Either String Source
parseSource text = maybe (invalid "source" text) (Right . Sub) (Text.stripPrefix "r/" text >>= parseSubreddit)

formatRule :: Rule -> Text
formatRule (Threshold (Percent percent)) = "threshold=" <> Text.pack (show percent)

parseRule :: Text -> Either String Rule
parseRule text = case Text.stripPrefix "threshold=" text of
  Just percent -> Threshold . Percent <$> readEither (Text.unpack percent)
  Nothing -> invalid "rule" text

formatListing :: Listing -> Text
formatListing Hot = "hot"
formatListing TopMonth = "top-month"
formatListing TopWeek = "top-week"

parseListing :: Text -> Either String Listing
parseListing text = maybe (invalid "listing" text) Right (lookup text [(formatListing listing, listing) | listing <- [minBound ..]])

formatProblem :: Problem -> Text
formatProblem = encodeText . problemValue
  where
    problemValue (Refused Missing) = tagged "missing" []
    problemValue (Refused Private) = tagged "private" []
    problemValue (Refused Unauthorized) = tagged "unauthorized" []
    problemValue (Refused RateLimited) = tagged "rate-limited" []
    problemValue (Refused (Unavailable message)) = tagged "unavailable" ["message" .= message]
    problemValue (Undecodable broken total) = tagged "undecodable" ["broken" .= broken, "total" .= total]

parseProblem :: Text -> Either String Problem
parseProblem = parseText . withTag "problem" $ \tag o -> case tag of
  "missing" -> pure (Refused Missing)
  "private" -> pure (Refused Private)
  "unauthorized" -> pure (Refused Unauthorized)
  "rate-limited" -> pure (Refused RateLimited)
  "unavailable" -> Refused . Unavailable <$> o .: "message"
  "undecodable" -> Undecodable <$> o .: "broken" <*> o .: "total"
  _ -> unknownTag tag

-- | What has no column of its own.
formatContent :: Post -> Text
formatContent post =
  encodeText . object $
    [ "permalink" .= (post ^. #permalink),
      "title" .= (post ^. #title),
      "url" .= urlText (post ^. #url),
      "domain" .= (post ^. #domain),
      "subreddit" .= subredditName (post ^. #subreddit),
      "author" .= (post ^. #author),
      "nsfw" .= (post ^. #nsfw),
      "body" .= bodyValue (post ^. #body)
    ]

parseContent :: PostId -> Score -> Int -> UTCTime -> Text -> Either String Post
parseContent postId score comments created = parseText . withObject "post" $ \o -> do
  permalink <- o .: "permalink"
  title <- o .: "title"
  url <- Url <$> o .: "url"
  domain <- o .: "domain"
  subreddit <- parseSubredditField o
  author <- o .: "author"
  nsfw <- o .: "nsfw"
  body <- o .: "body" >>= parseBody
  pure Post {..}

bodyValue :: Body -> Value
bodyValue (SelfText html) = tagged "text" ["html" .= fmap htmlText html]
bodyValue (Article url image html) =
  tagged "article" ["url" .= urlText url, "image" .= fmap imageText image, "html" .= fmap htmlText html]
bodyValue (Gallery images html) =
  tagged "gallery" ["images" .= fmap imageText images, "html" .= fmap htmlText html]
bodyValue (Video url image html) =
  tagged "video" ["url" .= urlText url, "image" .= fmap imageText image, "html" .= fmap htmlText html]
bodyValue (Crosspost origin original) =
  tagged "crosspost" ["subreddit" .= subredditName origin, "original" .= bodyValue original]
bodyValue Removed = tagged "removed" []

parseBody :: Value -> Parser Body
parseBody = withTag "body" $ \tag o -> case tag of
  "text" -> SelfText <$> html o
  "article" -> Article <$> url o <*> image o <*> html o
  "gallery" -> Gallery . fmap toImage <$> (o .: "images" :: Parser (NonEmpty Text)) <*> html o
  "video" -> Video <$> url o <*> image o <*> html o
  "crosspost" -> Crosspost <$> parseSubredditField o <*> (o .: "original" >>= parseBody)
  "removed" -> pure Removed
  _ -> unknownTag tag
  where
    url o = Url <$> o .: "url"
    image o = fmap toImage <$> o .: "image"
    html o = fmap Html <$> o .: "html"
    toImage = Image . Url

parseSubredditField :: Object -> Parser Subreddit
parseSubredditField o = do
  name <- o .: "subreddit"
  maybe (fail ("invalid subreddit " <> show name)) pure (parseSubreddit name)

urlText :: Url -> Text
urlText (Url url) = url

imageText :: Image -> Text
imageText (Image url) = urlText url

htmlText :: Html -> Text
htmlText (Html html) = html

encodeText :: Value -> Text
encodeText = LText.toStrict . encodeToLazyText

parseText :: (Value -> Parser a) -> Text -> Either String a
parseText parser text = eitherDecodeStrictText text >>= parseEither parser

tagged :: Text -> [(Key, Value)] -> Value
tagged tag fields = object (("type" .= tag) : fields)

withTag :: String -> (Text -> Object -> Parser a) -> Value -> Parser a
withTag name parser = withObject name $ \o -> o .: "type" >>= \tag -> parser tag o

unknownTag :: Text -> Parser a
unknownTag tag = fail ("unknown type " <> show tag)

invalid :: String -> Text -> Either String a
invalid what text = Left ("invalid " <> what <> " " <> show text)
