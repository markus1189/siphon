{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}

module Siphon.RenderTest (tests) where

import Control.Lens ((&), (.~), (^.))
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Char (isAscii)
import Data.Foldable (for_)
import Data.Generics.Labels ()
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8)
import Data.Time (addUTCTime)
import GHC.Generics (Generic)
import Hedgehog (Gen, annotateShow, assert, cover, diff, evalEither, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Network.URI (isURI)
import Siphon.Gen
import Siphon.Reddit.Http (decodePage)
import Siphon.Render
import Siphon.Rule
import Siphon.Types
import System.FilePath ((<.>), (</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Golden (goldenVsStringDiff)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)
import Text.XML (def, parseLBS)
import Text.XML.Cursor (content, element, fromDocument, ($/), (&/))

tests :: TestTree
tests =
  testGroup
    "Render"
    [ testGroup
        "feeds"
        -- test/elfeed.el reads these too.
        [ golden "bodies" ["text", "text-empty", "article", "image", "gallery-small", "gallery-large", "video", "video-external", "crosspost", "crosspost-gallery", "nsfw"],
          golden "odd-characters" ["non-ascii-permalink", "odd-characters"]
        ],
      propertyTests,
      titleTests,
      linkTests,
      descriptionTests
    ]

propertyTests :: TestTree
propertyTests =
  testGroup
    "any posts"
    [ testProperty "the feed parses back with the same GUIDs and titles" . property $ do
        posts <- forAll (Gen.list (Range.linear 0 5) genOddPost)
        items <- evalEither (parseItems (feedOf posts))
        map (^. #guid) items === [asParsed ("https://www.reddit.com" <> post ^. #permalink) | post <- posts]
        length items === length posts
        for_ (zip posts items) $ \(post, item) ->
          diff (asParsed (post ^. #title)) Text.isPrefixOf (item ^. #title),
      testProperty "no character is left that XML forbids" . property $ do
        posts <- forAll (Gen.list (Range.linear 1 5) genOddPost)
        cover 5 "a title has one" (any (Text.any forbidden . (^. #title)) posts)
        assert (not (Text.any forbidden (decodeText (feedOf posts)))),
      testProperty "links are URIs, and encoding one again changes nothing" . property $ do
        post <- forAll genOddPost
        item <- evalEither (onlyItem post)
        annotateShow item
        for_ [item ^. #link, item ^. #comments] $ \link -> assert (Text.all isAscii link && isURI (Text.unpack link))
        cover 10 "the post's own link" (item ^. #link /= item ^. #comments)
        again <- evalEither (onlyItem (post & #url .~ Url (item ^. #link)))
        again ^. #link === item ^. #link
    ]
  where
    -- A parser has to turn all line ends into \n.
    asParsed = Text.replace "\r" "\n" . Text.replace "\r\n" "\n" . Text.filter (not . forbidden)
    forbidden c = c < ' ' && c `notElem` ("\t\n\r" :: String) || c `elem` ("\xFFFE\xFFFF" :: String)

titleTests :: TestTree
titleTests =
  testGroup
    "title"
    [ testCase "the suffix depends on URL and domain"
        $ for_
          [ ("https://www.reddit.com/gallery/abc", "reddit.com", " (Gallery)"),
            ("https://imgur.com/gallery/abc", "imgur.com", " (Gallery)"),
            ("https://v.redd.it/abc", "v.redd.it", " (Video)"),
            ("https://youtu.be/abc", "youtu.be", " (youtu.be)"),
            ("https://i.redd.it/abc.png", "i.redd.it", " (i.redd.it)"),
            ("https://www.reddit.com/r/lisp/comments/abc/", "reddit.com", " (/r/elisp)"),
            ("https://www.reddit.com/r/emacs/comments/a/title/", "self.emacs", ""),
            ("https://www.reddit.com/r/elisp/comments/abc/", "", "")
          ]
        $ \(url, domain, suffix) -> do
          item <- itemOf (samplePost "a" & #url .~ Url url & #domain .~ domain & #subreddit .~ elisp)
          (url, item ^. #title) @?= (url, "Title" <> suffix),
      testCase "NSFW is added last, unless the title has it" $
        for_ [("Title", "Title (example.org) [NSFW]"), ("Title (nsfw)", "Title (nsfw) (example.org)")] $ \(title, expected) -> do
          item <- itemOf (samplePost "a" & #title .~ title & #nsfw .~ True)
          item ^. #title @?= expected
    ]
  where
    Sub elisp = sub "elisp"

linkTests :: TestTree
linkTests =
  testGroup
    "link"
    [ testCase "only what a URI must not contain is encoded"
        $ for_
          [ ("https://example.org/a%2Fb?u=https://example.org/@x:y;z", "https://example.org/a%2Fb?u=https://example.org/@x:y;z"),
            ("https://example.org/?flag&q=1+2&e=x=y%20z#a?b/c", "https://example.org/?flag&q=1+2&e=x=y%20z#a?b/c"),
            ("https://example.org", "https://example.org"),
            ("HTTP://user@[::1]:80/", "HTTP://user@[::1]:80/"),
            (" https://example.org/a b/é\n", "https://example.org/a%20b/%C3%A9"),
            ("https://example.org/100%/%zz/%é", "https://example.org/100%25/%25zz/%25%C3%A9"),
            ("https://example.org/a[1]?b[]=2#c#d", "https://example.org/a%5B1%5D?b%5B%5D=2#c%23d"),
            ("https://ü.example.org/", "https://%C3%BC.example.org/")
          ]
        $ \(url, expected) -> do
          item <- itemOf (samplePost "a" & #url .~ Url url)
          item ^. #link @?= expected,
      testCase "a post whose URL is not a web address links to its comments" $
        for_ ["", "example.org", "/r/emacs", "https://", "https:///path", "https://example.org:port/", "https://[/", "javascript:alert(1)", "javascript://%0Aalert(1)"] $ \url -> do
          let post = samplePost "a" & #url .~ Url url & #body .~ Article (Url url) Nothing Nothing
          item <- itemOf post
          (url, item ^. #link) @?= (url, "https://www.reddit.com/r/emacs/comments/a/title/")
          assertBool (show item) (not (("href=\"" <> url <> "\"") `Text.isInfixOf` (item ^. #description))),
      testCase "GUID as sent, comments encoded" $ do
        item <- itemOf (samplePost "a" & #permalink .~ "/r/emacs/comments/a/é_%C3%A9/")
        item ^. #guid @?= "https://www.reddit.com/r/emacs/comments/a/é_%C3%A9/"
        item ^. #comments @?= "https://www.reddit.com/r/emacs/comments/a/%C3%A9_%C3%A9/"
    ]

descriptionTests :: TestTree
descriptionTests =
  testGroup
    "description"
    [ testCase "3 gallery images are inline, the rest is counted" $
        for_ [(1, 1, Nothing), (3, 3, Nothing), (4, 3, Just "+1 more"), (12, 3, Just "+9 more")] $ \(count, inline, more) -> do
          let numbered n = Image (Url ("https://i.redd.it/" <> Text.pack (show n) <> ".png"))
          html <- descriptionOf (Gallery (NonEmpty.map numbered (1 :| [2 .. count :: Int])) Nothing)
          (count, Text.count "<img" html) @?= (count, inline)
          (count, "more" `Text.isInfixOf` html) @?= (count, isJust more)
          for_ more $ \text -> assertBool (show html) (("<a href=\"https://example.org/a\">" <> text <> "</a>") `Text.isInfixOf` html),
      testCase "the author's text is kept on every kind" $
        for_ [SelfText, Article link image, Gallery (Image link :| []), Video link image, Crosspost elisp . Article link Nothing] $ \body -> do
          html <- descriptionOf (body (Just (Html "<p>author's text</p>")))
          assertBool (show html) ("<p>author's text</p>" `Text.isInfixOf` html),
      testCase "text that is not HTML is escaped" $ do
        html <- descriptionOf (Article (Url "https://example.org/\"><script>&'") image Nothing)
        assertBool (show html) (not ("<script" `Text.isInfixOf` html) && "&quot;&gt;&lt;script&gt;&amp;&#39;" `Text.isInfixOf` html),
      testCase "links to Reddit itself become absolute, others stay" $ do
        html <- descriptionOf (SelfText (Just (Html "<a href=\"/r/a\"><a href=\"/u/b\"><a href=\"/message/c\"><a href=\"//d.org/\"><a href=\"#e\"><a href=\"https://f.org/\">")))
        snd (Text.breakOnEnd "</p>" html)
          @?= "<a href=\"https://www.reddit.com/r/a\"><a href=\"https://www.reddit.com/u/b\"><a href=\"https://www.reddit.com/message/c\"><a href=\"//d.org/\"><a href=\"#e\"><a href=\"https://f.org/\">",
      testCase "a crosspost of a text post links to the original" $ do
        html <- descriptionOf (Crosspost elisp (SelfText Nothing))
        assertBool (show html) ("Crossposted from <a href=\"https://example.org/a\">r/elisp</a>" `Text.isInfixOf` html),
      testCase "removed posts can be rendered" $
        for_ [Removed, Crosspost elisp Removed] $ \body -> do
          html <- descriptionOf body
          assertBool (show html) ("removed" `Text.isInfixOf` html)
    ]
  where
    link = Url "https://example.org/a"
    image = Just (Image (Url "https://i.redd.it/a.png"))
    Sub elisp = sub "elisp"
    descriptionOf body = (^. #description) <$> itemOf (withBody body (samplePost "a"))

-- | As elfeed sees it.
data Item = Item
  { guid :: Text,
    title :: Text,
    link :: Text,
    comments :: Text,
    description :: Text
  }
  deriving (Show, Generic)

-- | 'restore' instead of 'select', so that removed posts get here too.
feedOf :: [Post] -> LazyByteString
feedOf = encodeFeed . render (sub "emacs") . map restore

parseItems :: LazyByteString -> Either String [Item]
parseItems = either (Left . show) (Right . items . fromDocument) . parseLBS def
  where
    items root = map item (root $/ element "channel" &/ element "item")
    item node = Item (text "guid") (text "title") (text "link") (text "comments") (text "description")
      where
        text name = Text.concat (node $/ element name &/ content)

onlyItem :: Post -> Either String Item
onlyItem post =
  parseItems (feedOf [post]) >>= \items -> case items of
    [item] -> Right item
    _ -> Left (show items)

itemOf :: Post -> IO Item
itemOf = either assertFailure pure . onlyItem

golden :: FilePath -> [FilePath] -> TestTree
golden name fixtures =
  goldenVsStringDiff
    name
    (\expected actual -> ["diff", "-u", expected, actual])
    ("test/golden/feeds" </> name <.> "xml")
    $ do
      children <- traverse (\fixture -> LBS.readFile ("test/fixtures/posts" </> fixture <.> "json")) fixtures
      page <- either (assertFailure . Text.unpack) pure (decodePage ("{\"data\":{\"children\":[" <> LBS.intercalate "," children <> "]}}"))
      page ^. #skipped @?= []
      pure (encodeFeed (render (sub "emacs") (select (Cutoff 0) (page ^. #posts))))

decodeText :: LazyByteString -> Text
decodeText = decodeUtf8 . LBS.toStrict

genOddPost :: Gen Post
genOddPost = do
  path <- genOddText
  title <- genOddText
  url <- Gen.choice [genOddText, ("https://example.org/" <>) <$> genOddText]
  domain <- Gen.element ["", "example.org", "self.emacs", "reddit.com"]
  age <- Gen.double (Range.constant 0 1e9)
  nsfw <- Gen.bool
  body <- genBody
  pure
    ( samplePost "a"
        & #permalink .~ "/r/emacs/comments/a/" <> path
        & #title .~ title
        & #url .~ Url url
        & #domain .~ domain
        & #created .~ addUTCTime (negate (realToFrac age)) start
        & #nsfw .~ nsfw
        & #body .~ body
    )

genBody :: Gen Body
genBody =
  Gen.recursive
    Gen.choice
    [ SelfText <$> genHtml,
      Article <$> genUrl <*> Gen.maybe genImage <*> genHtml,
      Gallery <$> Gen.nonEmpty (Range.linear 1 6) genImage <*> genHtml,
      Video <$> genUrl <*> Gen.maybe genImage <*> genHtml,
      pure Removed
    ]
    [Crosspost elisp <$> genBody]
  where
    genUrl = Url <$> genOddText
    genImage = Image <$> genUrl
    genHtml = Gen.maybe (Html <$> genOddText)
    Sub elisp = sub "elisp"

genOddText :: Gen Text
genOddText = Text.concat <$> Gen.list (Range.linear 0 8) (Gen.choice [Gen.element special, Text.singleton <$> Gen.unicodeAll, Gen.text (Range.linear 1 5) Gen.alphaNum])
  where
    special = ["\0", "\a", "\ESC", "\xFFFE", "\xFFFF", "\DEL", "\r\n", "\r", "\t", " ", "<", ">", "&", "&amp;", "\"", "'", "]]>", "<!--", "%", "%C3%A9", "%2", "#", "?", "[", "]", "://", "/", "é", "🎉"]
