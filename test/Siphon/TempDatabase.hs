module Siphon.TempDatabase (withDatabase) where

import Effectful (runEff)
import Siphon.Store.Sqlite (Database, prepareDatabase)
import System.Directory (doesDirectoryExist)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory, withTempDirectory)

withDatabase :: (FilePath -> Database -> IO a) -> IO a
withDatabase action = do
  -- SQLite waits for the disk after every write, which takes most of the time.
  hasMemory <- doesDirectoryExist "/dev/shm"
  (if hasMemory then withTempDirectory "/dev/shm" else withSystemTempDirectory) "siphon" $ \directory -> do
    let path = directory </> "siphon.db"
    runEff (prepareDatabase path) >>= action path
