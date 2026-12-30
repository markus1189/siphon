{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}

module Siphon.Reddit.HttpTest (tests) where

import Control.Lens ((%~), (&), (.~), (^.), (^..))
import Data.Aeson (Value (Null), object, (.=))
import Data.Aeson.Lens (key, nth, values, _String)
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Foldable (for_)
import Data.Generics.Labels ()
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (isJust, maybeToList)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Lazy.Encoding qualified as LText
import Siphon.Reddit.Http (decodePage)
import Siphon.Types
import System.FilePath (takeBaseName, (<.>), (</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Golden (findByExtension, goldenVsStringDiff)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))
import Text.Pretty.Simple (pShowNoColor)

tests :: IO TestTree
tests = do
  fixtures <- findByExtension [".json"] "test/fixtures/posts"
  goldens <- findByExtension [".txt"] "test/golden/posts"
  pure . testGroup "Reddit.Http" $
    [ testGroup "posts" [golden ("posts" </> name) (samplePosts [name]) | name <- map takeBaseName fixtures],
      testGroup "listings" [golden name (sampleListing name) | name <- ["hot", "search", "top-month"]],
      testCase "golden files match the fixtures" $
        Set.fromList (map takeBaseName goldens) @?= Set.fromList (map takeBaseName fixtures),
      listingTests,
      bodyTests,
      subredditTests
    ]

listingTests :: TestTree
listingTests =
  testGroup
    "listing"
    [ testCase "sampled listings decode completely" $
        for_ [("hot", 10), ("top-month", 62), ("search", 5)] $ \(name, count) -> do
          page <- decode =<< sampleListing name
          (length (page ^. #posts), page ^. #skipped) @?= (count, []),
      testCase "titles and texts are exactly as sent" $ do
        response <- sampleListing "top-month"
        page <- decode response
        let sent field = response ^.. key "data" . key "children" . values . key "data" . key field . _String
        page ^.. #posts . traverse . #title @?= sent "title"
        [html | post <- page ^. #posts, Html html <- ownText (post ^. #body)] @?= sent "selftext_html",
      testCase "a broken post is skipped and named, the others are kept in order" $ do
        page <- decode =<< samplePosts ["text", "broken", "video"]
        map (^. #postId) (page ^. #posts) @?= [PostId "w99s43w", PostId "au56ovg"]
        page ^.. #skipped . traverse . #postId @?= [Just (PostId "brokn01")]
        for_ (page ^. #skipped) $ mentions "created_utc",
      testCase "children that are not posts are skipped" $ do
        page <- decode (listing ["{\"kind\":\"t5\",\"data\":{\"id\":\"abc\"}}", "null"])
        page ^. #posts @?= []
        page ^.. #skipped . traverse . #postId @?= [Just (PostId "abc"), Nothing]
        for_ (take 1 (page ^. #skipped)) $ mentions "t5",
      testCase "another JSON document is an error, not an empty page" $
        assertLeft (decodePage "{\"message\":\"Not Found\",\"error\":404}")
    ]
  where
    ownText (SelfText text) = maybeToList text
    ownText (Article _ _ text) = maybeToList text
    ownText (Gallery _ text) = maybeToList text
    ownText (Video _ _ text) = maybeToList text
    ownText (Crosspost _ _) = []
    ownText Removed = []
    mentions needle err =
      assertBool (show err) (needle `Text.isInfixOf` (err ^. #reason))

bodyTests :: TestTree
bodyTests =
  testGroup
    "post"
    [ testCase "gallery order is that of gallery_data" $ do
        post <- samplePost "gallery-small"
        case post ^. #body of
          Gallery images _ -> map mediaId (NonEmpty.toList images) @?= ["f2yw4jxnlahz0", "en3fh3xcs4pfx"]
          other -> unexpected other,
      testCase "gallery images that Reddit could not process are left out" $ do
        post <- gallerySmallWith (key "en3fh3xcs4pfx" .~ object ["status" .= ("failed" :: Text)])
        case post ^. #body of
          Gallery images _ -> map mediaId (NonEmpty.toList images) @?= ["f2yw4jxnlahz0"]
          other -> unexpected other,
      testCase "a gallery without any image is still a link" $ do
        post <- gallerySmallWith (const Null)
        post ^. #body @?= Article (Url "https://www.reddit.com/gallery/ax7r4ma") Nothing Nothing,
      testCase "an animated image in a gallery is not lost" $ do
        let animated = object ["s" .= object ["gif" .= gif, "x" .= (400 :: Int)]]
            gif = "https://i.redd.it/en3fh3xcs4pfx.gif" :: Text
        post <- gallerySmallWith (key "en3fh3xcs4pfx" .~ animated)
        case post ^. #body of
          Gallery images _ -> NonEmpty.last images @?= Image (Url gif)
          other -> unexpected other,
      testCase "a crosspost keeps the gallery and text of the original" $ do
        post <- samplePost "crosspost-gallery"
        case post ^. #body of
          Crosspost origin (Gallery _ text) -> do
            subredditName origin @?= "3Dprinting"
            assertBool "no text" (isJust text)
          other -> unexpected other,
      testCase "a crosspost of a text post links to the original" $ do
        page <- decode =<< sampleListing "top-month"
        [post ^. #url | post <- page ^. #posts, post ^. #postId == PostId "hzdbwwl"]
          @?= [Url "https://www.reddit.com/r/fractals/comments/ky3ncsi/xp9x9y0rcjhz59dsx3in/"],
      testCase "a link post keeps its text" $ do
        page <- decode =<< sampleListing "hot"
        length [() | Article _ _ (Just _) <- page ^.. #posts . traverse . #body] @?= 2,
      testCase "a removed post is not taken for a text post" $ do
        post <- samplePost "removed"
        post ^. #body @?= Removed,
      testCase "a permalink keeps its non-ASCII characters" $ do
        post <- samplePost "non-ascii-permalink"
        post ^. #permalink @?= "/r/worldnews/comments/limi5di/éw0zebcio6je4h8e58fmyzbjfnlsyb4rg1totu279r663z/"
    ]
  where
    mediaId (Image (Url url)) = Text.takeWhile (/= '.') (Text.takeWhileEnd (/= '/') url)
    gallerySmallWith changeMetadata = do
      response <- samplePosts ["gallery-small"]
      onlyPost =<< decode (response & key "data" . key "children" . nth 0 . key "data" . key "media_metadata" %~ changeMetadata)
    unexpected body = assertFailure ("unexpected body: " <> show body)

subredditTests :: TestTree
subredditTests =
  testGroup
    "subreddit"
    [ testCase "case is ignored when comparing, but kept" $ do
        parseSubreddit "3dPrinting" @?= parseSubreddit "3Dprinting"
        fmap subredditName (parseSubreddit "3dPrinting") @?= Just "3dPrinting",
      testCase "valid names" $
        for_ ["de", "Common_Lisp", "u_some-name"] $ \name ->
          assertBool (show name) (isJust (parseSubreddit name)),
      testCase "names that would change the request are rejected" $
        for_ ["", "a/b", "a b", "a+b", "a?b", "..", "é"] $ \name ->
          parseSubreddit name @?= Nothing
    ]

golden :: FilePath -> IO LazyByteString -> TestTree
golden name response =
  goldenVsStringDiff
    name
    (\expected actual -> ["diff", "-u", expected, actual])
    ("test/golden" </> name <.> "txt")
    (LText.encodeUtf8 . (<> "\n") . pShowNoColor . decodePage <$> response)

samplePost :: String -> IO Post
samplePost name = onlyPost =<< decode =<< samplePosts [name]

onlyPost :: Page -> IO Post
onlyPost Page {posts = [post], skipped = []} = pure post
onlyPost page = assertFailure (show page)

samplePosts :: [String] -> IO LazyByteString
samplePosts names = listing <$> traverse (\name -> LBS.readFile ("test/fixtures/posts" </> name <.> "json")) names

sampleListing :: String -> IO LazyByteString
sampleListing name = LBS.readFile ("test/fixtures" </> name <.> "json")

listing :: [LazyByteString] -> LazyByteString
listing children = "{\"kind\":\"Listing\",\"data\":{\"children\":[" <> LBS.intercalate "," children <> "]}}"

decode :: LazyByteString -> IO Page
decode = either (assertFailure . Text.unpack) pure . decodePage

assertLeft :: Either Text Page -> Assertion
assertLeft = either (const (pure ())) (assertFailure . show)
