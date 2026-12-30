{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}

module Siphon.Settings
  ( Settings (..),
    readSettings,
  )
where

import Control.Lens ((^.))
import Control.Monad (unless)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Foldable (for_)
import Data.Generics.Labels ()
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8')
import Data.Void (Void)
import Dhall (Decoder (expected, extract), FromDhall, auto)
import Dhall.Core (Expr (NaturalLit, Record, RecordLit, TextLit), RecordField, judgmentallyEqual, makeRecordField, normalize, pretty, recordFieldValue)
import Dhall.Map qualified
import Dhall.Marshal.Decode (toMonadic)
import Dhall.Parser (ParseError (unwrap), Src, exprFromText)
import Dhall.TypeCheck (ErrorMessages (short), TypeError (typeMessage), prettyTypeMessage, typeOf)
import GHC.Generics (Generic)
import Numeric.Natural (Natural)
import Servant.Client (BaseUrl, parseBaseUrl)
import Siphon.Reddit.Http (ClientSecret (ClientSecret), defaultTimeout)
import Siphon.Reddit.Http qualified as Reddit
import Text.Megaparsec (errorBundlePretty)

-- | Without 'Show', because of the login.
data Settings = Settings
  { port :: Int,
    databasePath :: FilePath,
    reddit :: Reddit.Settings
  }
  deriving (Generic)

-- | Given the environment, and the name and content of the settings file. 'Left'
-- says in one line what to change.
readSettings :: [(String, String)] -> FilePath -> ByteString -> Either Text Settings
readSettings environment path content = do
  (port, databasePath, tokenUrl, listingUrl) <- first ((Text.pack path <> ": ") <>) $ do
    file <- first (const "not UTF-8") (decodeUtf8' content) >>= readFields
    (,,,)
      <$> toPort (file ^. #port)
      <*> toPath (file ^. #databasePath)
      <*> toUrl "tokenUrl" (file ^. #tokenUrl)
      <*> toUrl "listingUrl" (file ^. #listingUrl)
  (clientId, clientSecret, userName) <- readLogin environment
  pure
    Settings
      { port = port,
        databasePath = databasePath,
        reddit =
          Reddit.Settings
            { tokenUrl = tokenUrl,
              listingUrl = listingUrl,
              clientId = clientId,
              clientSecret = ClientSecret clientSecret,
              userName = userName,
              requestTimeout = defaultTimeout
            }
      }

toPort :: Natural -> Either Text Int
toPort number
  | number >= 1 && number <= 65535 = Right (fromIntegral number)
  | otherwise = Left "port must be between 1 and 65535"

toPath :: Text -> Either Text FilePath
toPath path
  | Text.null path = Left "databasePath must not be empty"
  | otherwise = Right (Text.unpack path)

toUrl :: Text -> Text -> Either Text BaseUrl
toUrl name url = maybe (Left problem) Right $ do
  -- Without a scheme, 'parseBaseUrl' would send the login unencrypted.
  unless (any (`Text.isPrefixOf` url) ["https://", "http://"]) Nothing
  parseBaseUrl (Text.unpack url)
  where
    problem = name <> " must be a URL such as https://www.reddit.com"

-- | The client's ID and secret, and the user's name.
readLogin :: [(String, String)] -> Either Text (Text, Text, Text)
readLogin environment = case map variable names of
  [Just clientId, Just clientSecret, Just userName] -> Right (clientId, clientSecret, userName)
  values -> Left ("missing in the environment: " <> Text.intercalate ", " [Text.pack name | (name, Nothing) <- zip names values])
  where
    names = ["REDDIT_CLIENT_ID", "REDDIT_CLIENT_SECRET", "REDDIT_USER"]
    -- As in Upvote RSS, an empty one counts as missing.
    variable name = case lookup name environment of
      Just value | not (null value) -> Just (Text.pack value)
      _ -> Nothing

data File = File
  { port :: Natural,
    databasePath :: Text,
    tokenUrl :: Text,
    listingUrl :: Text
  }
  deriving (Generic, FromDhall)

defaults :: Map Text (Expr Src Void)
defaults =
  Map.fromList
    [ ("port", NaturalLit 9999),
      ("tokenUrl", TextLit "https://www.reddit.com"),
      ("listingUrl", TextLit "https://oauth.reddit.com")
    ]

-- | Dhall could check a record's type by itself, but its errors span many lines.
readFields :: Text -> Either Text File
readFields text = do
  parsed <- first syntaxError (exprFromText "line" text)
  -- Before anything is evaluated. This is pure, so nothing can be resolved.
  expression <- traverse (\import' -> Left ("imports are switched off: " <> pretty import')) parsed
  actual <- first typeError (typeOf expression)
  given <- case (normalize expression, normalize actual) of
    (RecordLit values, Record types) -> do
      for_ (Map.toList (fields types)) (uncurry checkType)
      pure (fields values)
    _ -> Left "not a record such as { databasePath = \"siphon.db\" }"
  let complete = given <> defaults
  for_ (Map.keys (Map.difference wanted complete)) $ \name -> Left (name <> " is missing")
  first (const "unreadable") . toMonadic . extract decoder $ RecordLit (makeRecordField <$> Dhall.Map.fromMap complete)
  where
    decoder = auto
    wanted = foldMap typesOf (expected decoder)
    typesOf type' = case type' of
      Record types -> fields types
      _ -> mempty
    checkType name type' = case Map.lookup name wanted of
      Nothing -> Left ("unknown setting " <> name <> ", expected one of " <> Text.intercalate ", " (Map.keys wanted))
      Just wantedType
        | judgmentallyEqual type' wantedType -> Right ()
        | otherwise -> Left (name <> " must be of type " <> oneLine (pretty wantedType) <> ", not " <> oneLine (pretty type'))
    -- Only the position: the rest lists everything that could follow there.
    syntaxError = ("syntax error at " <>) . Text.dropWhileEnd (== ':') . Text.takeWhile (/= '\n') . Text.pack . errorBundlePretty . unwrap
    typeError = oneLine . Text.pack . show . short . prettyTypeMessage . typeMessage
    oneLine = Text.unwords . Text.words

fields :: Dhall.Map.Map Text (RecordField s a) -> Map Text (Expr s a)
fields = fmap recordFieldValue . Dhall.Map.toMap
