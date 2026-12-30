module Main (main) where

import Siphon.HealthTest qualified
import Siphon.Reddit.HttpTest qualified
import Siphon.RenderTest qualified
import Siphon.RuleTest qualified
import Siphon.ScheduleTest qualified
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
        [ Siphon.HealthTest.tests,
          httpTests,
          Siphon.RenderTest.tests,
          Siphon.RuleTest.tests,
          Siphon.ScheduleTest.tests,
          Siphon.StoreTest.tests
        ]
