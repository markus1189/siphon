{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}

module Siphon.Reddit.Http (decodePage) where

import Control.Applicative ((<|>))
import Control.Lens (folded, maximumByOf, minimumByOf, view, (^.))
import Control.Monad (unless, (>=>))
import Data.Aeson (FromJSON (parseJSON), Object, Value, eitherDecode, withObject, withText, (.!=), (.:), (.:?))
import Data.Aeson.Types (Parser, explicitParseField, parseEither, parseMaybe)
import Data.Bifunctor (bimap)
import Data.ByteString.Lazy (LazyByteString)
import Data.Either (partitionEithers)
import Data.Generics.Labels ()
import Data.List.NonEmpty (nonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, listToMaybe, mapMaybe, maybeToList)
import Data.Ord (comparing)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time.Clock.POSIX (POSIXTime, posixSecondsToUTCTime)
import GHC.Generics (Generic)
import Siphon.Types

-- | 'Left' if the response is not a listing at all.
decodePage :: LazyByteString -> Either Text Page
decodePage = bimap Text.pack toPage . eitherDecode

-- The wire types mirror Reddit's JSON. Keys that every sampled post had are
-- read with '.:' even if they can be null: if Reddit renames one, the post is
-- skipped with an error instead of silently losing content.

newtype WireListing = WireListing [Value]

data WirePost = WirePost
  { id :: Text,
    permalink :: Text,
    title :: Text,
    domain :: Text,
    subreddit :: Subreddit,
    author :: Text,
    score :: Int,
    numComments :: Int,
    createdUtc :: POSIXTime,
    over18 :: Bool,
    content :: WireContent
  }
  deriving (Generic)

-- | What a post and the original of a crosspost have in common.
data WireContent = WireContent
  { url :: Text,
    isSelf :: Bool,
    isVideo :: Bool,
    removedByCategory :: Maybe Text,
    selftextHtml :: Maybe Text,
    media :: Maybe WireMedia,
    preview :: Maybe WirePreview,
    gallery :: Maybe WireGallery,
    crosspostParentList :: [WireOriginal]
  }
  deriving (Generic)

data WireOriginal = WireOriginal
  { subreddit :: Subreddit,
    content :: WireContent
  }
  deriving (Generic)

newtype WireMedia = WireMedia {oembed :: Maybe WireOembed}
  deriving (Generic)

data WireOembed = WireOembed
  { kind :: Text,
    thumbnailUrl :: Maybe Text
  }
  deriving (Generic)

newtype WirePreview = WirePreview {images :: [[WireImage]]}
  deriving (Generic)

data WireGallery = WireGallery
  { mediaIds :: [Text],
    mediaMetadata :: Map Text WireMediaItem
  }
  deriving (Generic)

newtype WireMediaItem = WireMediaItem {sizes :: [WireImage]}
  deriving (Generic)

-- | One size of an image.
data WireImage = WireImage
  { url :: Text,
    width :: Int
  }
  deriving (Generic)

instance FromJSON WireListing where
  parseJSON = withObject "listing" $ \o -> WireListing <$> (o .: "data" >>= (.: "children"))

instance FromJSON WirePost where
  parseJSON = withObject "post" $ \o ->
    WirePost
      <$> o .: "id"
      <*> o .: "permalink"
      <*> o .: "title"
      <*> o .: "domain"
      <*> parseSubredditField o
      <*> o .: "author"
      <*> o .: "score"
      <*> o .: "num_comments"
      <*> o .: "created_utc"
      <*> o .: "over_18"
      <*> parseContent o

instance FromJSON WireOriginal where
  parseJSON = withObject "original of a crosspost" $ \o ->
    WireOriginal <$> parseSubredditField o <*> parseContent o

instance FromJSON WireMedia where
  parseJSON = withObject "media" $ \o -> WireMedia <$> o .:? "oembed"

instance FromJSON WireOembed where
  parseJSON = withObject "oembed" $ \o -> WireOembed <$> o .: "type" <*> o .:? "thumbnail_url"

instance FromJSON WirePreview where
  parseJSON = withObject "preview" $ \o -> WirePreview <$> (o .: "images" >>= traverse parseSizes)
    where
      parseSizes o = (:) <$> (o .: "source" >>= parseSize) <*> (o .: "resolutions" >>= traverse parseSize)
      parseSize o = WireImage <$> o .: "url" <*> o .: "width"

-- An item that Reddit has not processed, or failed to, has neither @s@ nor @p@.
-- In an animated one, @s@ has @gif@ instead of @u@.
instance FromJSON WireMediaItem where
  parseJSON = withObject "media item" $ \o -> do
    source <- o .:? "s"
    previews <- o .:? "p" .!= []
    WireMediaItem <$> traverse parseSize (maybeToList source <> previews)
    where
      parseSize o = WireImage <$> (o .: "u" <|> o .: "gif") <*> o .: "x"

parseContent :: Object -> Parser WireContent
parseContent o =
  WireContent
    <$> o .: "url"
    <*> o .: "is_self"
    <*> o .: "is_video"
    <*> o .: "removed_by_category"
    <*> o .: "selftext_html"
    <*> o .: "media"
    <*> o .:? "preview"
    <*> (o .:? "gallery_data" >>= traverse parseGallery)
    <*> o .:? "crosspost_parent_list" .!= []
  where
    parseGallery g =
      WireGallery
        <$> (g .: "items" >>= traverse (.: "media_id"))
        <*> o .:? "media_metadata" .!= mempty

parseSubredditField :: Object -> Parser Subreddit
parseSubredditField o = explicitParseField (withText "subreddit" validate) o "subreddit"
  where
    validate name = maybe (fail ("invalid subreddit name " <> show name)) pure (parseSubreddit name)

toPage :: WireListing -> Page
toPage (WireListing children) = Page {posts = decoded, skipped = broken}
  where
    (broken, decoded) = partitionEithers (map decodeChild children)

decodeChild :: Value -> Either DecodeError Post
decodeChild child = bimap describe toPost (parseEither parseChild child)
  where
    describe message = DecodeError {postId = PostId <$> parseMaybe parseId child, reason = Text.pack message}
    parseId = withObject "child" ((.: "data") >=> (.: "id"))
    parseChild = withObject "child" $ \o -> do
      kind <- o .: "kind"
      unless (kind == ("t3" :: Text)) $ fail ("expected a post (t3), got " <> show kind)
      o .: "data"

toPost :: WirePost -> Post
toPost wire =
  Post
    { postId = PostId (wire ^. #id),
      permalink = wire ^. #permalink,
      title = wire ^. #title,
      url = contentUrl (wire ^. #content),
      domain = wire ^. #domain,
      subreddit = wire ^. #subreddit,
      author = wire ^. #author,
      score = Score (wire ^. #score),
      comments = wire ^. #numComments,
      created = posixSecondsToUTCTime (wire ^. #createdUtc),
      nsfw = wire ^. #over18,
      body = toBody (wire ^. #content)
    }

toBody :: WireContent -> Body
toBody content
  | Just _ <- content ^. #removedByCategory = Removed
  | Just original <- listToMaybe (content ^. #crosspostParentList) =
      Crosspost (original ^. #subreddit) (toBody (original ^. #content))
  | content ^. #isSelf = SelfText text
  | Just images <- content ^. #gallery >>= nonEmpty . galleryImages = Gallery images text
  | isVideoPost = Video link (previewImage <|> videoThumbnail) text
  | otherwise = Article link (previewImage <|> linkedImage) text
  where
    link = contentUrl content
    text = Html <$> content ^. #selftextHtml
    video = content ^. #media >>= view #oembed >>= \o -> if o ^. #kind == "video" then Just o else Nothing
    isVideoPost = content ^. #isVideo || isJust video
    previewImage = content ^. #preview >>= listToMaybe . view #images >>= inlineImage
    videoThumbnail = Image . Url <$> (video >>= view #thumbnailUrl)
    -- Not every image post has a preview.
    linkedImage
      | "https://i.redd.it/" `Text.isPrefixOf` (content ^. #url) = Just (Image link)
      | otherwise = Nothing

-- | A crosspost of a text post links to the original with a path only.
contentUrl :: WireContent -> Url
contentUrl content
  | "/" `Text.isPrefixOf` link = Url ("https://www.reddit.com" <> link)
  | otherwise = Url link
  where
    link = content ^. #url

galleryImages :: WireGallery -> [Image]
galleryImages gallery = mapMaybe image (gallery ^. #mediaIds)
  where
    image mediaId = Map.lookup mediaId (gallery ^. #mediaMetadata) >>= inlineImage . view #sizes

-- | The largest size that is not wider than Reddit's own largest preview. If
-- the source is just as wide, the preview wins: it comes later in the list.
inlineImage :: [WireImage] -> Maybe Image
inlineImage sizes = Image . Url . view #url <$> (largest (filter fits sizes) <|> smallest sizes)
  where
    fits size = size ^. #width <= 1080
    largest = maximumByOf folded (comparing (view #width))
    smallest = minimumByOf folded (comparing (view #width))
