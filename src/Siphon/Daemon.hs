{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Puts everything together. Like "Main", it may use 'IOE'.
module Siphon.Daemon
  ( siphon,
    runDaemon,
    listenLocally,
  )
where

import Control.Exception (SomeException (SomeException), displayException)
import Control.Lens ((^.))
import Control.Monad (when)
import Control.Monad.Trans.Except (ExceptT (ExceptT))
import Data.ByteString qualified as ByteString
import Data.Generics.Labels ()
import Data.Proxy (Proxy (Proxy))
import Data.Streaming.Network (bindPortTCP)
import Data.String (fromString)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime)
import Effectful
import Effectful.Concurrent (Concurrent, runConcurrent)
import Effectful.Concurrent.Async (race_)
import Effectful.Concurrent.MVar (MVar, newEmptyMVar, takeMVar, tryPutMVar)
import Effectful.Error.Static (Error, runErrorNoCallStack, throwError)
import Effectful.Exception (bracket, throwIO, trySync)
import Effectful.Log (Log, logAttention_, logInfo_)
import Network.Socket (Socket, close)
import Network.Wai.Handler.Warp (defaultSettings, defaultShouldDisplayException, runSettingsSocket, setOnException)
import Servant.Server (Context (EmptyContext, (:.)), ErrorFormatters, Handler (Handler), ServerError, err500, hoistServerWithContext, serveWithContext)
import Siphon.Clock (Clock)
import Siphon.Feeds (defaultPatience)
import Siphon.Poller (pollForever)
import Siphon.RateLimit (runRateLimit)
import Siphon.Reddit.Http (runRedditHttp)
import Siphon.Reddit.Http qualified as Reddit
import Siphon.Server
import Siphon.Server.Api (Api, errorFormatters)
import Siphon.Settings (readSettings)
import Siphon.Signal (Signal, newSignals, runSignal)
import Siphon.Store (Store)
import Siphon.Store.Sqlite (Database, prepareDatabase, runStore)

-- | Given the command line's arguments and the environment. Returns only after a
-- failure, which is logged in one line.
siphon :: (IOE :> es, Clock :> es, Log :> es) => [String] -> [(String, String)] -> Eff es ()
siphon arguments environment = do
  outcome <- trySync . runErrorNoCallStack $ do
    path <- case arguments of
      [path] -> pure path
      _ -> throwError ("usage: siphon SETTINGS.dhall" :: Text)
    content <- orFail "cannot read the settings: " (liftIO (ByteString.readFile path))
    settings <- either throwError pure (readSettings environment path content)
    let port = settings ^. #port
        address = Text.pack (host <> ":" <> show port)
    bracket (orFail ("cannot listen on " <> address <> ": ") (liftIO (listenLocally port))) (liftIO . close) $ \socket -> do
      database <- orFail "cannot use the database: " (prepareDatabase (settings ^. #databasePath))
      logInfo_ ("listening on " <> address)
      runDaemon defaultPatience (settings ^. #reddit) database socket
  logAttention_ $ case outcome of
    Left exception -> describe exception
    Right (Left problem) -> problem
    Right (Right ()) -> "the web server has stopped"

orFail :: (Error Text :> es) => Text -> Eff es a -> Eff es a
orFail context action = trySync action >>= either (throwError . (context <>) . describe) pure

describe :: SomeException -> Text
describe (SomeException exception) = Text.pack (displayException exception)

-- | There is no authentication, so only this machine may connect.
host :: String
host = "127.0.0.1"

-- | Port 0 stands for any free one.
listenLocally :: Int -> IO Socket
listenLocally port = bindPortTCP port (fromString host)

-- | Polls and serves, until one of the two ends or a request fails.
runDaemon :: (IOE :> es, Clock :> es, Log :> es) => NominalDiffTime -> Reddit.Settings -> Database -> Socket -> Eff es ()
runDaemon patience reddit database socket = do
  signals <- newSignals
  let withStore = runStore database . runSignal signals
  runConcurrent $
    race_
      (withStore . runRedditHttp reddit $ runRateLimit pollForever)
      (withStore (serve patience socket))

serve :: forall es. (IOE :> es, Store :> es, Clock :> es, Signal :> es, Log :> es, Concurrent :> es) => NominalDiffTime -> Socket -> Eff es ()
serve patience socket = do
  failed <- newEmptyMVar
  withEffToIO (ConcUnlift Persistent Unlimited) $ \run -> do
    let toHandler :: Eff es a -> Handler a
        toHandler = Handler . ExceptT . run . reportFailure failed
        -- What is left for Warp: exceptions while it sends a response.
        onException _ exception =
          when (defaultShouldDisplayException exception) . run $
            logAttention_ ("web server: " <> describe exception)
        application =
          serveWithContext (Proxy @Api) context (hoistServerWithContext (Proxy @Api) (Proxy @'[ErrorFormatters]) toHandler (server patience))
    run . race_ (liftIO (runSettingsSocket (setOnException onException defaultSettings) socket application)) $
      takeMVar failed >>= throwIO
  where
    context = errorFormatters :. EmptyContext

-- | Warp would only answer 500 and go on, but an exception in a handler means a
-- bug or a broken database. That a client has gone shows up later, when Warp
-- sends the response.
reportFailure :: (Concurrent :> es) => MVar SomeException -> Eff es a -> Eff es (Either ServerError a)
reportFailure failed action = trySync action >>= either report (pure . Right)
  where
    report exception = Left err500 <$ tryPutMVar failed exception
