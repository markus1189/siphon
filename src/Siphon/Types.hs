{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

module Siphon.Types
  ( Subreddit,
    parseSubreddit,
    subredditName,
    Source (..),
    sourceName,
    sourceKey,
    PostId (..),
    Score (..),
    Url (..),
    Html (..),
    Image (..),
    Body (..),
    isRemoved,
    Post (..),
    Page (..),
    DecodeError (..),
    RedditError (..),
  )
where

import Data.CaseInsensitive (CI)
import Data.CaseInsensitive qualified as CI
import Data.Char (isAlphaNum, isAscii)
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime)
import GHC.Generics (Generic)

-- | Compares case-insensitively but keeps the spelling it was given.
newtype Subreddit = Subreddit (CI Text)
  deriving (Show, Eq, Ord)

-- | Only rejects what could not be one path segment of a Reddit URL. Hyphens
-- occur in profile subreddits (@u_some-name@), which crossposts can come from.
parseSubreddit :: Text -> Maybe Subreddit
parseSubreddit name
  | Text.null name || Text.any (not . allowed) name = Nothing
  | otherwise = Just (Subreddit (CI.mk name))
  where
    allowed c = isAscii c && isAlphaNum c || c == '_' || c == '-'

subredditName :: Subreddit -> Text
subredditName (Subreddit name) = CI.original name

-- | Where the posts of a feed come from. Searches follow in v1.1.
newtype Source = Sub Subreddit
  deriving (Show, Eq, Ord)

-- | For people. Differs between two spellings of one source, unlike 'sourceKey'.
sourceName :: Source -> Text
sourceName (Sub name) = "r/" <> subredditName name

-- | For the database, and for the minute a source is polled in.
sourceKey :: Source -> Text
sourceKey = Text.toLower . sourceName

newtype PostId = PostId Text
  deriving (Show, Eq, Ord)

newtype Score = Score Int
  deriving (Show, Eq, Ord)

newtype Url = Url Text
  deriving (Show, Eq)

newtype Html = Html Text
  deriving (Show, Eq)

newtype Image = Image Url
  deriving (Show, Eq)

-- | The 'Html' is text the author added to the post, whatever its kind.
data Body
  = SelfText (Maybe Html)
  | Article Url (Maybe Image) (Maybe Html)
  | Gallery (NonEmpty Image) (Maybe Html)
  | Video Url (Maybe Image) (Maybe Html)
  | -- | Where the original was posted, and its content.
    Crosspost Subreddit Body
  | -- | Reddit only sends a placeholder, which must not replace a stored body.
    Removed
  deriving (Show, Eq)

-- | Whether the content is gone, also if this only links to a removed original.
isRemoved :: Body -> Bool
isRemoved Removed = True
isRemoved (Crosspost _ original) = isRemoved original
isRemoved _ = False

data Post = Post
  { postId :: PostId,
    -- | Exactly as Reddit sends it: a path, possibly with non-ASCII characters.
    permalink :: Text,
    title :: Text,
    url :: Url,
    -- | Empty for a crosspost of a text post.
    domain :: Text,
    subreddit :: Subreddit,
    author :: Text,
    score :: Score,
    comments :: Int,
    created :: UTCTime,
    nsfw :: Bool,
    body :: Body
  }
  deriving (Show, Eq, Generic)

data Page = Page
  { posts :: [Post],
    skipped :: [DecodeError]
  }
  deriving (Show, Eq, Generic)

data DecodeError = DecodeError
  { -- | Missing if even the ID could not be read.
    postId :: Maybe PostId,
    reason :: Text
  }
  deriving (Show, Eq, Generic)

data RedditError
  = Missing
  | Private
  | Unauthorized
  | RateLimited
  | Unavailable Text
  deriving (Show, Eq)
