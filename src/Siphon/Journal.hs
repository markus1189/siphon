{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

module Siphon.Journal
  ( runJournal,
    journalLine,
  )
where

import Control.Concurrent.MVar (newMVar, withMVar)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import Effectful
import Effectful.Log (Log, LogLevel (LogAttention, LogInfo, LogTrace), LogMessage (lmLevel, lmMessage), runLog)
import Log.Internal.Logger (Logger (Logger, loggerShutdown, loggerWaitForWrite, loggerWriteMessage))
import System.IO (Handle, hFlush)

-- | Writes messages up to this level at once, so that none is lost in a crash.
-- The loggers of log-base use a thread of their own instead. Threads must share
-- this interpreter, or their lines could get mixed up.
runJournal :: (IOE :> es) => Handle -> LogLevel -> Eff (Log : es) a -> Eff es a
runJournal handle level action = do
  lock <- liftIO (newMVar ())
  let write message = withMVar lock $ \() -> Text.hPutStrLn handle (journalLine message) >> hFlush handle
      logger = Logger {loggerWriteMessage = write, loggerWaitForWrite = pure (), loggerShutdown = pure ()}
  runLog "siphon" logger level action

-- | Systemd takes the severity from the prefix, and has the time already. The
-- message's data is left out.
journalLine :: LogMessage -> Text
journalLine message = "<" <> priority <> ">" <> Text.unwords (Text.words (lmMessage message))
  where
    priority = case lmLevel message of
      LogAttention -> "3" -- err
      LogInfo -> "6" -- info
      LogTrace -> "7" -- debug
