{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}

module Siphon.SettingsTest (tests) where

import Control.Lens ((^.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Either (fromLeft)
import Data.Foldable (for_)
import Data.Generics.Labels ()
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Servant.Client (BaseUrl (BaseUrl), Scheme (Http, Https), showBaseUrl)
import Siphon.MockReddit
import Siphon.Settings
import System.Directory (doesFileExist, makeAbsolute)
import System.Environment (lookupEnv)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "Settings"
    [ testCase "only the database has no default" $
        content "{ databasePath = \"a.db\" }" `gives` (9999, "a.db", BaseUrl Https "www.reddit.com" 443 "", BaseUrl Https "oauth.reddit.com" 443 ""),
      testCase "every setting can be changed" $
        content "let host = \"http://localhost\" in { databasePath = \"a.db\", port = 9998, tokenUrl = \"${host}:1\", listingUrl = \"${host}:2/\" }"
          `gives` (9998, "a.db", BaseUrl Http "localhost" 1 "", BaseUrl Http "localhost" 2 ""),
      testCase "the example names every setting with its default" $ do
        example <- ByteString.readFile "examples/settings.dhall"
        example `gives` (9999, "/var/lib/siphon/siphon.db", BaseUrl Https "www.reddit.com" 443 "", BaseUrl Https "oauth.reddit.com" 443 "")
        for_ ["port", "tokenUrl", "listingUrl"] $ \name ->
          assertBool (show name) ((name <> " = ") `ByteString.isInfixOf` example),
      testGroup
        "what is wrong is said in one line"
        [ testCase name (content text `failsWith` ("the.dhall: " <> problem))
        | (name, text, problem) <-
            [ ("misspelled", "{ databasePth = \"a.db\" }", "unknown setting databasePth, expected one of databasePath, listingUrl, port, tokenUrl"),
              ("missing", "{ port = 9998 }", "databasePath is missing"),
              ("wrong type", "{ databasePath = \"a.db\", port = \"9998\" }", "port must be of type Natural, not Text"),
              ("a record in place of a value", "{ databasePath = { a = 1, b = [ \"a long text\" ], c = \"another long text\", d = +1 } }", "databasePath must be of type Text, not { a : Natural, b : List Text, c : Text, d : Integer }"),
              ("no record", "\"a.db\"", "not a record such as { databasePath = \"siphon.db\" }"),
              ("empty", "", "syntax error at line:1:1"),
              ("bad syntax", "{ databasePath = \"a.db\"\n, port 9998 }", "syntax error at line:2:8"),
              ("ill-typed", "{ databasePath = name }", "Unbound variable: name"),
              ("empty path", "{ databasePath = \"\" }", "databasePath must not be empty"),
              ("port 0", "{ databasePath = \"a.db\", port = 0 }", "port must be between 1 and 65535"),
              ("port too high", "{ databasePath = \"a.db\", port = 65536 }", "port must be between 1 and 65535"),
              ("no scheme", "{ databasePath = \"a.db\", tokenUrl = \"www.reddit.com\" }", "tokenUrl must be a URL such as https://www.reddit.com"),
              ("no host", "{ databasePath = \"a.db\", listingUrl = \"https:oauth\" }", "listingUrl must be a URL such as https://www.reddit.com")
            ]
        ],
      testCase "not UTF-8" $ "{ databasePath = \"\xff\" }" `failsWith` "the.dhall: not UTF-8",
      testGroup "imports are rejected, even if they would work" importTests,
      testGroup "login" loginTests
    ]

importTests :: [TestTree]
importTests =
  [ testCase "environment" $ do
      lookupEnv "PATH" >>= assertBool "PATH is not set" . (/= Nothing)
      isRejected "{ databasePath = env:PATH as Text }",
    testCase "environment, with a fallback" $
      isRejected "{ databasePath = env:PATH as Text ? \"a.db\" }",
    testCase "file" $ do
      example <- makeAbsolute "examples/settings.dhall"
      doesFileExist example >>= assertBool example
      isRejected (Text.pack example),
    testCase "file, relative" $
      isRejected "./examples/settings.dhall",
    testCase "HTTP, without a request" $
      withMockReddit allGood $ \mock -> do
        isRejected ("{ databasePath = " <> Text.pack (showBaseUrl (listingAddress mock)) <> "/r/emacs/hot as Text }")
        received mock >>= (@?= [])
  ]
  where
    isRejected text = case readSettings login "the.dhall" (content text) of
      Left problem -> assertBool (show problem) ("the.dhall: imports are switched off: " `Text.isPrefixOf` problem)
      Right _ -> assertFailure "accepted"

loginTests :: [TestTree]
loginTests =
  [ testCase "is taken from the environment" $
      case readSettings (("OTHER", "x") : login) "the.dhall" valid of
        Left problem -> assertFailure (Text.unpack problem)
        Right settings -> (settings ^. #reddit . #clientId, settings ^. #reddit . #userName) @?= ("the-client-id", "the-user"),
    testGroup
      "names each variable that is missing or empty, but no value"
      [ testCase (show without) $
          fromLeft "accepted" (readSettings (change login) "the.dhall" valid)
            @?= "missing in the environment: " <> Text.intercalate ", " without
      | (without, change) <-
          [([Text.pack name], filter ((/= name) . fst)) | (name, _) <- login]
            <> [([Text.pack name], map (\(key, value) -> (key, if key == name then "" else value))) | (name, _) <- login]
            <> [(map (Text.pack . fst) login, const [])]
      ]
  ]
  where
    valid = content "{ databasePath = \"a.db\" }"

content :: Text -> ByteString
content = encodeUtf8

login :: [(String, String)]
login = [("REDDIT_CLIENT_ID", "the-client-id"), ("REDDIT_CLIENT_SECRET", "the-client-secret"), ("REDDIT_USER", "the-user")]

gives :: ByteString -> (Int, FilePath, BaseUrl, BaseUrl) -> Assertion
gives text expected = case readSettings login "the.dhall" text of
  Left problem -> assertFailure (Text.unpack problem)
  Right settings ->
    (settings ^. #port, settings ^. #databasePath, settings ^. #reddit . #tokenUrl, settings ^. #reddit . #listingUrl) @?= expected

failsWith :: ByteString -> Text -> Assertion
failsWith text problem = fromLeft "accepted" (readSettings login "the.dhall" text) @?= problem
