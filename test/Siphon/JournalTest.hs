{-# LANGUAGE OverloadedStrings #-}

module Siphon.JournalTest (tests) where

import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import Effectful (runEff)
import Effectful.Log (LogLevel (LogInfo, LogTrace), logAttention_, logInfo_, logTrace_)
import Siphon.Journal
import System.Directory (getFileSize)
import System.IO (hClose)
import System.IO.Temp (withSystemTempFile)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "Journal"
    [ testCase "one line for each message, with the severity for systemd" $
        written LogTrace >>= (@?= "<3>failed: no title\n<6>1 new post\n<7>failed again\n"),
      testCase "nothing above the level" $
        written LogInfo >>= (@?= "<3>failed: no title\n<6>1 new post\n")
    ]
  where
    written level = withSystemTempFile "journal" $ \path handle -> do
      runEff . runJournal handle level $ do
        logAttention_ "failed:\n  no title"
        logInfo_ "1 new post"
        logTrace_ "failed again"
      -- GHC cannot read the file while it is open for writing.
      size <- getFileSize path
      hClose handle
      content <- Text.readFile path
      assertBool "not everything is written at once" (size == fromIntegral (Text.length content))
      pure content
