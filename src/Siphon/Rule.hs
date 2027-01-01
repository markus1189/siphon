{-# LANGUAGE OverloadedLabels #-}

module Siphon.Rule
  ( Rule (..),
    FeedKey (..),
    Percent (..),
    Average (..),
    averageScore,
    Cutoff (..),
    cutoff,
    passesUpTo,
    Qualified,
    qualifiedPost,
    select,
    restore,
  )
where

import Control.Lens ((^.))
import Data.Generics.Labels ()
import Numeric.Natural (Natural)
import Siphon.Types

newtype Rule = Threshold Percent
  deriving (Show, Eq, Ord)

-- | What a feed URL asks for, and what makes two requests ask for the same feed.
data FeedKey = FeedKey Source Rule
  deriving (Show, Eq, Ord)

-- | May exceed 100.
newtype Percent = Percent Natural
  deriving (Show, Eq, Ord)

newtype Average = Average Int
  deriving (Show, Eq, Ord)

newtype Cutoff = Cutoff Double
  deriving (Show, Eq, Ord)

-- | A post that passed its rule. No 'GHC.Generics.Generic' instance: it would
-- give away the constructor.
newtype Qualified = Qualified Post
  deriving (Show, Eq)

qualifiedPost :: Qualified -> Post
qualifiedPost (Qualified post) = post

-- | As in Upvote RSS: scores of 0 are left out and the result is rounded down.
averageScore :: [Score] -> Maybe Average
averageScore scores
  | null counted = Nothing
  | otherwise = Just (Average (sum counted `div` length counted))
  where
    counted = [score | Score score <- scores, score /= 0]

cutoff :: Percent -> Average -> Cutoff
cutoff (Percent percent) (Average average) =
  Cutoff (fromIntegral (toInteger percent * toInteger average) / 100)

-- | The highest threshold that 'select' lets the post pass at. Missing if it
-- passes at none, or at every one because the average is not positive.
passesUpTo :: Average -> Post -> Maybe Percent
passesUpTo (Average average) post
  | average <= 0 || score < 0 || isRemoved (post ^. #body) = Nothing
  | otherwise = Just (Percent (fromInteger (100 * toInteger score `div` toInteger average)))
  where
    Score score = post ^. #score

-- | Removed posts never pass.
select :: Cutoff -> [Post] -> [Qualified]
select (Cutoff minimal) posts =
  [Qualified post | post <- posts, passes (post ^. #score), not (isRemoved (post ^. #body))]
  where
    passes (Score score) = fromIntegral score >= minimal

-- | Only for "Siphon.Store.Sqlite", to load posts that passed earlier.
restore :: Post -> Qualified
restore = Qualified
