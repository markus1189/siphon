module Main (main) where

import Siphon.ClockTest qualified
import Siphon.DaemonTest qualified
import Siphon.HealthTest qualified
import Siphon.JournalTest qualified
import Siphon.PollerTest qualified
import Siphon.PreviewTest qualified
import Siphon.Reddit.ClientTest qualified
import Siphon.Reddit.HttpTest qualified
import Siphon.RenderTest qualified
import Siphon.RuleTest qualified
import Siphon.ScheduleTest qualified
import Siphon.SequenceTest qualified
import Siphon.SettingsTest qualified
import Siphon.SignalTest qualified
import Siphon.StoreTest qualified
import Test.Tasty (askOption, defaultMain, localOption, testGroup)
import Test.Tasty.Golden (NoCreateFile (NoCreateFile))
import Test.Tasty.Golden.Manage (AcceptTests (AcceptTests))

main :: IO ()
main = do
  httpTests <- Siphon.Reddit.HttpTest.tests
  -- By default tasty-golden writes a missing golden file and passes, so it
  -- would never be missed in the Nix sandbox.
  defaultMain . askOption $ \(AcceptTests accept) ->
    localOption (NoCreateFile (not accept)) $
      testGroup
        "siphon"
        [ Siphon.ClockTest.tests,
          Siphon.DaemonTest.tests,
          Siphon.HealthTest.tests,
          Siphon.JournalTest.tests,
          Siphon.PollerTest.tests,
          Siphon.PreviewTest.tests,
          Siphon.Reddit.ClientTest.tests,
          httpTests,
          Siphon.RenderTest.tests,
          Siphon.RuleTest.tests,
          Siphon.ScheduleTest.tests,
          Siphon.SequenceTest.tests,
          Siphon.SettingsTest.tests,
          Siphon.SignalTest.tests,
          Siphon.StoreTest.tests
        ]
