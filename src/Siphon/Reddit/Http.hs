{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}

module Siphon.Reddit.Http
  ( -- * Client
    Settings (..),
    ClientSecret (..),
    defaultTimeout,
    runRedditHttp,

    -- * Decoding
    decodePage,
  )
where

import Control.Applicative ((<|>))
import Control.Exception (SomeException (SomeException), displayException, fromException)
import Control.Lens (folded, maximumByOf, minimumByOf, view, (^.))
import Control.Monad (guard, unless, (>=>))
import Data.Aeson (FromJSON (parseJSON), Object, Value, decode, eitherDecode, withObject, withText, (.!=), (.:), (.:?))
import Data.Aeson.Types (Parser, explicitParseField, parseEither, parseMaybe)
import Data.Bifunctor (bimap, first)
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy (LazyByteString)
import Data.CaseInsensitive qualified as CI
import Data.Char (isAlphaNum)
import Data.Either (partitionEithers)
import Data.Foldable (find, toList)
import Data.Generics.Labels ()
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List.NonEmpty (nonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe, maybeToList)
import Data.Ord (comparing)
import Data.Proxy (Proxy (Proxy))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Data.Text.Read qualified as Text
import Data.Time (NominalDiffTime, UTCTime, addUTCTime)
import Data.Time.Clock.POSIX (POSIXTime, posixSecondsToUTCTime)
import Data.Version (showVersion)
import Effectful
import Effectful.Dispatch.Dynamic (interpret_)
import Effectful.Exception (trySync)
import GHC.Generics (Generic)
import Network.HTTP.Client qualified as Http
import Network.HTTP.Client.TLS (newTlsManager)
import Network.HTTP.Types (HeaderName, Method, hContentType, hRetryAfter, methodGet, methodPost, statusCode)
import PackageInfo_siphon qualified as PackageInfo
import Servant.API (BasicAuthData (BasicAuthData), (:<|>) ((:<|>)))
import Servant.Client (BaseUrl, ClientEnv (makeClientRequest), ClientError (..), ClientM, client, defaultMakeClientRequest, mkClientEnv, runClientM)
import Servant.Client qualified as Servant
import Siphon.Clock (Clock)
import Siphon.Clock qualified as Clock
import Siphon.Reddit
import Siphon.Reddit.Api (RedditApi)
import Siphon.Schedule (Budget (..), Job (..), Listing (..))
import Siphon.Types
import System.Timeout (timeout)

data Settings = Settings
  { -- | @https://www.reddit.com@
    tokenUrl :: BaseUrl,
    -- | @https://oauth.reddit.com@
    listingUrl :: BaseUrl,
    clientId :: Text,
    clientSecret :: ClientSecret,
    -- | The Reddit user that Reddit can contact, for the User-Agent.
    userName :: Text,
    -- | For one request, from connecting to the end of the response.
    requestTimeout :: NominalDiffTime
  }
  deriving (Show, Generic)

newtype ClientSecret = ClientSecret Text

instance Show ClientSecret where
  show _ = "<secret>"

defaultTimeout :: NominalDiffTime
defaultTimeout = 30

data Session = Session
  { settings :: Settings,
    manager :: Http.Manager,
    token :: IORef (Maybe Token)
  }
  deriving (Generic)

-- | Without 'Show', so that it cannot end up in a log.
data Token = Token
  { secret :: Text,
    expires :: UTCTime
  }
  deriving (Generic)

runRedditHttp :: (IOE :> es, Clock :> es) => Settings -> Eff (Reddit : es) a -> Eff es a
runRedditHttp settings action = do
  session <- liftIO (Session settings <$> newTlsManager <*> newIORef Nothing)
  interpret_ (\(Fetch job) -> fetchListing session job) action

fetchListing :: (IOE :> es, Clock :> es) => Session -> Job -> Eff es Response
fetchListing session job =
  currentToken session >>= withToken (requestListing session job >=> retryIfRejected)
  where
    withToken = either pure
    retryIfRejected answer
      | either (const False) rejectsLogin answer = renewToken session >>= withToken (requestListing session job >=> toResponse)
      | otherwise = toResponse answer

toResponse :: (Clock :> es) => Either Text Servant.Response -> Eff es Response
toResponse (Left problem) = pure (unavailable problem)
toResponse (Right answer) = do
  now <- Clock.now
  pure Response {result = toResult answer, budget = pauseAfter429 now answer <|> readBudget now answer}

toResult :: Servant.Response -> Either RedditError Page
toResult answer
  | rejectsLogin answer = Left Unauthorized
  | otherwise = case status answer of
      200 -> first (Unavailable . oneLine . ("not a listing: " <>)) (decodePage (answer ^. #responseBody))
      403 | hasReason -> Left Private
      -- Not seen yet: Reddit answered a made-up name with a redirect.
      404 -> Left Missing
      429 -> Left RateLimited
      code
        | code `elem` [301, 302, 303, 307, 308] -> Left Missing
        | otherwise -> Left (Unavailable (describeStatus answer))
  where
    hasReason = isJust (decode (answer ^. #responseBody) >>= parseMaybe (.: "reason") :: Maybe Text)

-- | Reddit answers a made-up token with 403 and an HTML page. With JSON, a 403
-- is about the subreddit.
rejectsLogin :: Servant.Response -> Bool
rejectsLogin answer = status answer == 401 || (status answer == 403 && isHtml)
  where
    isHtml = any (("text/html" `ByteString.isPrefixOf`) . CI.foldCase) (header hContentType answer)

currentToken :: (IOE :> es, Clock :> es) => Session -> Eff es (Either Response Token)
currentToken session = do
  now <- Clock.now
  cached <- liftIO (readIORef (session ^. #token))
  case cached of
    Just token | addUTCTime 60 now < token ^. #expires -> pure (Right token)
    _ -> renewToken session

renewToken :: (IOE :> es, Clock :> es) => Session -> Eff es (Either Response Token)
renewToken session = do
  answer <- requestToken session
  now <- Clock.now
  let renewed = either (Left . unavailable . noToken) (toToken now) answer
  liftIO (writeIORef (session ^. #token) (either (const Nothing) Just renewed))
  pure renewed

-- | Error texts must not quote the body, not even a parse error does: it could
-- contain the token.
toToken :: UTCTime -> Servant.Response -> Either Response Token
toToken now answer = case status answer of
  200
    | Just (WireToken secret seconds) <- decode body -> Right Token {secret = secret, expires = addUTCTime (fromIntegral seconds) now}
    | Just (WireTokenError _) <- decode body -> refuse Unauthorized
    | otherwise -> refuse (Unavailable (noToken "not a token response"))
  429 -> refuse RateLimited
  code
    | code `elem` [400, 401, 403] -> refuse Unauthorized
    | otherwise -> refuse (Unavailable (noToken (describeStatus answer)))
  where
    body = answer ^. #responseBody
    -- A budget in the headers would be that of another host.
    refuse problem = Left Response {result = Left problem, budget = pauseAfter429 now answer}

data WireToken = WireToken Text Int

newtype WireTokenError = WireTokenError Value

instance FromJSON WireToken where
  parseJSON = withObject "token" $ \o -> WireToken <$> o .: "access_token" <*> o .: "expires_in"

instance FromJSON WireTokenError where
  parseJSON = withObject "token error" $ \o -> WireTokenError <$> o .: "error"

noToken :: Text -> Text
noToken = ("no token: " <>)

unavailable :: Text -> Response
unavailable problem = Response {result = Left (Unavailable problem), budget = Nothing}

readBudget :: UTCTime -> Servant.Response -> Maybe Budget
readBudget now answer = do
  remaining <- wholeNumber "x-ratelimit-remaining" answer
  seconds <- wholeNumber "x-ratelimit-reset" answer
  pure Budget {remaining = remaining, resetsAt = addUTCTime (fromIntegral seconds) now}

-- | At most 15 minutes, because 'Siphon.Schedule.admit' ignores a longer pause.
-- A pause of 0 seconds would be none.
pauseAfter429 :: UTCTime -> Servant.Response -> Maybe Budget
pauseAfter429 now answer = do
  guard (status answer == 429)
  pure Budget {remaining = 0, resetsAt = addUTCTime (fromIntegral (min (15 * 60) seconds)) now}
  where
    seconds = fromMaybe (10 * 60) (positive "x-ratelimit-reset" <|> positive hRetryAfter)
    positive name = find (> 0) (wholeNumber name answer)

-- | Rounded down: Reddit sends decimals such as @991.0@.
wholeNumber :: HeaderName -> Servant.Response -> Maybe Int
wholeNumber name answer = do
  text <- header name answer >>= either (const Nothing) Just . Text.decodeUtf8'
  (number, rest) <- either (const Nothing) Just (Text.decimal text)
  guard (Text.null rest || "." `Text.isPrefixOf` rest)
  pure number

status :: Servant.Response -> Int
status = statusCode . view #responseStatusCode

describeStatus :: Servant.Response -> Text
describeStatus answer = "HTTP " <> Text.pack (show (status answer))

header :: HeaderName -> Servant.Response -> Maybe ByteString.ByteString
header name = lookup name . toList . view #responseHeaders

requestToken :: (IOE :> es) => Session -> Eff es (Either Text Servant.Response)
requestToken session = send session (settings ^. #tokenUrl) (call [("grant_type", "client_credentials")] methodPost)
  where
    settings = session ^. #settings
    call = tokenClient (userAgent settings) (BasicAuthData (Text.encodeUtf8 (settings ^. #clientId)) (Text.encodeUtf8 clientSecret))
    ClientSecret clientSecret = settings ^. #clientSecret

requestListing :: (IOE :> es) => Session -> Job -> Token -> Eff es (Either Text Servant.Response)
requestListing session (Job _ (Sub subreddit) listing) token = send session (settings ^. #listingUrl) $ case listing of
  Hot -> hot methodGet
  TopMonth -> top "month" methodGet
  TopWeek -> top "week" methodGet
  where
    settings = session ^. #settings
    hot :<|> top = listingClient (subredditName subreddit) (userAgent settings) ("Bearer " <> token ^. #secret) 100 1

tokenClient :: Text -> BasicAuthData -> [(Text, Text)] -> Method -> ClientM Servant.Response
listingClient :: Text -> Text -> Text -> Int -> Int -> (Method -> ClientM Servant.Response) :<|> (Text -> Method -> ClientM Servant.Response)
tokenClient :<|> listingClient = client (Proxy @RedditApi)

-- | In the format that Reddit's API rules ask for.
userAgent :: Settings -> Text
userAgent settings = "linux:siphon:" <> Text.pack (showVersion PackageInfo.version) <> " (by /u/" <> settings ^. #userName <> ")"

-- | Whatever the status is. 'Left' describes why there is no response.
send :: (IOE :> es) => Session -> BaseUrl -> ClientM Servant.Response -> Eff es (Either Text Servant.Response)
send session baseUrl call = do
  outcome <- trySync (liftIO (timeout microseconds (runClientM call env)))
  pure $ case outcome of
    Left exception -> Left (describeException exception)
    Right Nothing -> Left "timeout"
    Right (Just (Right answer)) -> Right answer
    Right (Just (Left failure)) -> case failure of
      FailureResponse _ answer -> Right answer
      DecodeFailure _ answer -> Right answer
      UnsupportedContentType _ answer -> Right answer
      InvalidContentTypeHeader answer -> Right answer
      ConnectionError exception -> Left (describeException exception)
  where
    microseconds = ceiling (session ^. #settings . #requestTimeout * 1000000)
    env = (mkClientEnv (session ^. #manager) baseUrl) {makeClientRequest = \base -> fmap restrict . defaultMakeClientRequest base}
    -- http-client's own timeout ends with the headers, so the body could take
    -- forever.
    restrict request = request {Http.redirectCount = 0, Http.responseTimeout = Http.responseTimeoutNone}

-- | An 'Http.HttpException' contains the request. http-client masks the login
-- when showing it, but that is nothing to rely on.
describeException :: SomeException -> Text
describeException exception@(SomeException inner) = case fromException exception of
  Just (Http.HttpExceptionRequest _ content) -> case content of
    Http.ConnectionFailure cause -> "no connection: " <> describeException cause
    Http.InternalException cause -> describeException cause
    _ -> "HTTP client: " <> constructorName content
  Just (Http.InvalidUrlException _ reason) -> "invalid URL: " <> Text.pack reason
  Nothing -> oneLine (Text.pack (displayException inner))
  where
    constructorName = Text.takeWhile isAlphaNum . Text.pack . show

oneLine :: Text -> Text
oneLine = Text.unwords . Text.words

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
