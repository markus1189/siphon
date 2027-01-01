{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}

module Siphon.Render.Preview (previewPage) where

import Control.Lens (view, (^.))
import Data.Foldable (for_, traverse_)
import Data.Generics.Labels ()
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime)
import Siphon.Preview hiding (preview)
import Siphon.Render (feedTitle, linkTo, redditUrl)
import Siphon.Rule
import Siphon.Types
import Text.Blaze.Html5 ((!))
import Text.Blaze.Html5 qualified as H
import Text.Blaze.Html5.Attributes qualified as A

-- | With the chosen threshold, if any.
previewPage :: Source -> Maybe Percent -> Preview -> H.Html
previewPage source@(Sub subreddit) chosen preview = H.docTypeHtml ! A.lang "en" $ do
  H.head $ do
    H.meta ! A.charset "utf-8"
    H.meta ! A.name "viewport" ! A.content "width=device-width"
    H.title (H.toHtml (sourceName source <> ": preview"))
    H.style (H.preEscapedText style)
  H.body $ do
    H.h1 (H.toHtml (sourceName source))
    case preview of
      Unknown -> do
        H.p (H.toHtml ("Siphon does not know " <> sourceName source <> " yet. Add its feed with any threshold, then reload this page:"))
        feedUrl (fromMaybe (Percent 60) chosen)
      NoAverage -> H.p "There is no average score for the month yet, so nothing passes at any threshold. If this stays, /health may say why."
      Preview report -> reportHtml subreddit chosen report
  where
    feedUrl = H.p . H.code . H.toHtml . address "/" subreddit

reportHtml :: Subreddit -> Maybe Percent -> Report -> H.Html
reportHtml subreddit chosen report = do
  H.p ("The average score of the month's top 100 is " <> number average <> ".")
  H.table $ do
    H.thead . H.tr $ traverse_ H.th ["Threshold", "Score needed", "In hot now", "Last 7 days"]
    H.tbody $ for_ (report ^. #rows) $ \row -> do
      let Score needed = row ^. #needed
          threshold = row ^. #threshold
      H.tr ! A.class_ (if Just threshold == chosen then "chosen" else "") $ do
        H.td (H.a ! A.href (H.toValue (address "/preview" subreddit threshold)) $ percentHtml threshold)
        H.td (number needed)
        H.td (number (row ^. #inHot))
        H.td (number (row ^. #lastWeek) <> foldMap (const "+") (report ^. #polledFor))
  for_ (report ^. #polledFor) $ \time ->
    H.p (H.toHtml ("+ There can be more: r/" <> subredditName subreddit <> " was added only " <> duration time <> " ago."))
  for_ chosen $ \threshold ->
    H.p ("Feed: " <> H.code (H.toHtml (address "/" subreddit threshold)))
  case report ^. #hotAge of
    Nothing -> H.p "Its hot posts were not fetched yet."
    Just time -> do
      H.h2 (H.toHtml ("In hot, fetched " <> duration time <> " ago"))
      H.table $ do
        H.thead . H.tr $ traverse_ H.th ["Passes up to", "Score", "Age"] >> (H.th ! A.class_ "post") "Post"
        H.tbody $ do
          let (passing, failing) = span (\candidate -> maybe True (<= candidate ^. #upTo) chosen) (report ^. #candidates)
          traverse_ (candidateRow "") passing
          for_ chosen $ \threshold ->
            H.tr ! A.class_ "cut" $ H.td ! A.colspan "4" $ percentHtml threshold <> " cuts here"
          traverse_ (candidateRow "fails") failing
  where
    Average average = report ^. #average

candidateRow :: H.AttributeValue -> Candidate -> H.Html
candidateRow kind candidate = H.tr ! A.class_ kind $ do
  H.td (percentHtml (candidate ^. #upTo))
  H.td (number score)
  H.td (H.toHtml (duration (candidate ^. #age)))
  H.td ! A.class_ "post" $ linkTo (redditUrl (post ^. #permalink)) (H.toHtml (feedTitle post))
  where
    post = view #post candidate
    Score score = post ^. #score

address :: Text -> Subreddit -> Percent -> Text
address path subreddit (Percent percent) =
  path <> "?subreddit=" <> subredditName subreddit <> "&threshold=" <> Text.pack (show percent)

percentHtml :: Percent -> H.Html
percentHtml (Percent percent) = H.toHtml (show percent <> "%")

number :: Int -> H.Html
number = H.toHtml

-- | A clock that was wrong can make it negative.
duration :: NominalDiffTime -> Text
duration time
  | minutes < 60 = count minutes "minute"
  | minutes < 48 * 60 = count (minutes `div` 60) "hour"
  | otherwise = count (minutes `div` (24 * 60)) "day"
  where
    minutes = max 0 (floor (time / 60)) :: Integer
    count 1 unit = "1 " <> unit
    count n unit = Text.pack (show n) <> " " <> unit <> "s"

style :: Text
style =
  "\n:root { color-scheme: light dark; font-family: sans-serif; line-height: 1.4; }\n\
  \body { max-width: 50rem; margin: 2rem auto; padding: 0 1rem; }\n\
  \table { border-collapse: collapse; }\n\
  \th, td { padding: .25rem .75rem; text-align: right; white-space: nowrap; }\n\
  \th { border-bottom: 1px solid; }\n\
  \.post { text-align: left; white-space: normal; }\n\
  \.chosen { font-weight: bold; }\n\
  \.fails { opacity: .55; }\n\
  \.cut td { border-top: 2px solid; text-align: left; font-size: .8rem; }\n"
