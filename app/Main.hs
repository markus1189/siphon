module Main (main) where

import Control.Concurrent.Async (race)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Effectful (runEff)
import Log (LogLevel (LogTrace))
import Siphon.Clock (runClock)
import Siphon.Daemon (siphon)
import Siphon.Journal (runJournal)
import System.Environment (getArgs, getEnvironment)
import System.Exit (exitFailure)
import System.IO (hSetEncoding, stderr, utf8)
import System.Posix.Signals (Handler (CatchOnce), installHandler, sigTERM)

main :: IO ()
main = do
  -- Without a locale, a title that is not ASCII would be an exception.
  hSetEncoding stderr utf8
  stopped <- newEmptyMVar
  -- By default it would end the process without closing the database.
  _ <- installHandler sigTERM (CatchOnce (putMVar stopped ())) Nothing
  arguments <- getArgs
  environment <- getEnvironment
  outcome <- race (takeMVar stopped) (runEff . runClock . runJournal stderr LogTrace $ siphon arguments environment)
  either pure (const exitFailure) outcome
