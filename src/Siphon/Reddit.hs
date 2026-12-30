{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}

module Siphon.Reddit
  ( Reddit (..),
    fetch,
    Response (..),
  )
where

import Effectful
import Effectful.Dispatch.Dynamic (send)
import GHC.Generics (Generic)
import Siphon.Schedule (Budget, Job)
import Siphon.Types

data Reddit :: Effect where
  Fetch :: Job -> Reddit m Response

type instance DispatchOf Reddit = Dynamic

fetch :: (Reddit :> es) => Job -> Eff es Response
fetch = send . Fetch

data Response = Response
  { result :: Either RedditError Page,
    -- | Missing if Reddit did not send one. Always there for 'RateLimited'.
    budget :: Maybe Budget
  }
  deriving (Show, Eq, Generic)
