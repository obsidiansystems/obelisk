-- | A web UI for "Ob.Dev": an Obelisk backend, running the sessions, serving the page in "Ob.Web.Frontend", and
-- talking to it over a websocket (see "Ob.Web.Protocol").
module Ob.Dev.Web (WebConfig (..), web) where

import Control.Concurrent
import Control.Concurrent.Async
import Control.Concurrent.STM
import Control.Exception
import Control.Monad
import Control.Monad.IO.Class
import Data.Aeson qualified as Aeson
import Data.Foldable
import Data.Functor
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Streaming.Network (bindPortTCP)
import Network.HTTP.Types (status400, status404)
import Network.Socket (close, setCloseOnExecIfNeeded, socketPort, withFdSocket)
import Network.Wai (responseLBS)
import Network.Wai.Handler.Warp qualified as Warp
import Network.Wai.Handler.WebSockets (websocketsOr)
import Network.WebSockets qualified as WS
import Ob.Dev
import Ob.Web.Frontend (frontend)
import Ob.Web.Protocol qualified as P
import Ob.Web.Route
import Obelisk.Backend hiding (Backend)
import Obelisk.Backend qualified as Obelisk
import Obelisk.Route
import Reflex
import Reflex.Host.Headless (runHeadlessApp)
import Reflex.Process.GHCi
import System.Directory
import System.Exit
import System.FilePath
import System.Posix.Signals (Handler (Catch), installHandler, sigINT)
import Web.Browser (openBrowser)

data WebConfig = WebConfig
  { port :: Int
  -- ^ For the page. 0 for any that's free.
  , assets :: FilePath
  -- ^ The compiled frontend: @frontend.wasm@, its @all.js@ shim and the rest, as @build-frontend@ assembles them.
  }

web :: Config -> WebConfig -> IO ()
web cfg wc = do
  built <- doesFileExist $ wc.assets </> "frontend.wasm"
  unless built . die $
    "ob: no frontend.wasm in "
      <> wc.assets
      <> ": build it with deps/obelisk/lib/ob/web/build-frontend, or say where it is with --web-assets"
  cwd <- getCurrentDirectory
  state <- newTVarIO $ P.applyUpdate (P.Update_Directory $ T.pack cwd) P.initialState
  updates <- newBroadcastTChanIO
  requests <- newEmptyMVar
  let publish u = atomically $ modifyTVar' state (P.applyUpdate u) *> writeTChan updates u
  withProcessGroups \groups -> withAsync (serve wc state updates requests) \_ -> do
    runHeadlessApp do
      (requested, request) <- newTriggerEvent
      liftIO do
        putMVar requests request
        -- As the quit button: the first asks the sessions to exit, a second kills them.
        void $ installHandler sigINT (Catch $ request P.Request_Quit) Nothing
      d <-
        dev
          groups
          cfg
          Input
            { reload = fforMaybe requested \case P.Request_Reload -> Just (); _ -> Nothing
            , quit = fforMaybe requested \case P.Request_Quit -> Just (); _ -> Nothing
            , evaluate = fforMaybe requested \case P.Request_Evaluate e -> Just e; _ -> Nothing
            }
      pb <- getPostBuild
      let publishing = performEvent_ . fmap (liftIO . publish)
      publishing $ P.Update_Status P.Frontend . status <$> values pb d.frontend.status
      publishing $ P.Update_Status P.Backend . status <$> values pb d.backend.status
      publishing $ P.Update_Diagnostics . diagnostics <$> values pb d.diagnostics
      publishing $ P.Update_Quitting <$> values pb d.quitting
      publishing $ P.Update_Evaluations <$> changes pb (fmap evaluation <$> d.evaluations)
      publishing $ P.Update_Transcript P.Frontend <$> changes pb (fmap block <$> d.frontend.transcript)
      publishing $ P.Update_Transcript P.Backend <$> changes pb (fmap block <$> d.backend.transcript)
      pure d.done
    publish P.Update_Done
    -- For the connections to send it.
    threadDelay 200_000

-- | A value, as of the given event and every change.
values :: Reflex t => Event t () -> Dynamic t a -> Event t a
values pb dyn = leftmost [updated dyn, tag (current dyn) pb]

-- | Changes to a map, as from an empty one at the given event.
changes :: (Reflex t, Ord k, Eq a) => Event t () -> Dynamic t (Map k a) -> Event t (Map k (Maybe a))
changes pb dyn = leftmost [attachWith P.diffMap (current dyn) (updated dyn), fmap Just <$> tag (current dyn) pb]

-- | The page, and the websocket.
serve :: WebConfig -> TVar P.State -> TChan P.Update -> MVar (P.Request -> IO ()) -> IO ()
serve wc state updates requests =
  runBackendWith
    BackendConfig
      { _backendConfig_runApplication = \app ->
          -- The page can run any code, so it's for this machine alone. Bound here rather than by 'Warp.runSettings' so
          -- that its port is known.
          bracket (bindPortTCP wc.port "127.0.0.1") close \sock -> do
            -- As Warp does, so that the sessions don't inherit it, and keep it open after we exit.
            withFdSocket sock setCloseOnExecIfNeeded
            p <- socketPort sock
            Warp.runSettingsSocket (Warp.setBeforeMainLoop (started p) Warp.defaultSettings) sock app
      , -- None of its own besides the frontend, whose assets are as assembled rather than processed: naming a processed
        -- directory that doesn't exist makes 'serveAsset' fall back to them.
        _backendConfig_staticAssets = unprocessed
      , _backendConfig_frontendGhcjsAssets = unprocessed
      , _backendConfig_ghcjsWidgets = defaultGhcjsWidgets
      }
    Obelisk.Backend
      { _backend_routeEncoder = fullRouteEncoder
      , _backend_run = \run -> run \case
          BackendRoute_Missing :/ () -> \_ respond -> respond $ responseLBS status404 [] ""
          BackendRoute_WebSocket :/ () -> \req respond ->
            websocketsOr
              WS.defaultConnectionOptions
              -- Otherwise Warp's timeout closes it after 30 seconds: what's sent on it doesn't reset that. Paused
              -- here rather than before responding, as Warp resumes it on the response.
              (\pending -> Warp.pauseTimeout req *> connection state updates requests pending)
              (\_ respond' -> respond' $ responseLBS status400 [] "Expected a websocket")
              req
              respond
      }
    frontend
  where
    unprocessed = StaticAssets (wc.assets <.> "assets") wc.assets
    started p = do
      let url = "http://127.0.0.1:" <> show p
      putStrLn $ "ob: " <> url
      void $ openBrowser url

-- | Sends the state, then each update to it, and passes on what's asked for, until the page goes.
connection :: TVar P.State -> TChan P.Update -> MVar (P.Request -> IO ()) -> WS.ServerApp
connection state updates requests pending = handle (\(_ :: WS.ConnectionException) -> pure ()) do
  conn <- WS.acceptRequest pending
  request <- readMVar requests
  (s, mine) <- atomically $ (,) <$> readTVar state <*> dupTChan updates
  let send = WS.sendTextData conn . Aeson.encode
  WS.withPingThread conn 30 (pure ()) $
    race_
      (traverse_ send (P.snapshot s) *> forever (send =<< atomically (readTChan mine)))
      (forever $ traverse_ request . Aeson.decode @P.Request =<< WS.receiveData conn)

-- * Conversions to the protocol's mirrors of the types

status :: Status -> P.Status
status = \case
  Waiting r -> P.Waiting case r of
    WaitingBackendStart -> P.WaitingBackendStart
    WaitingBrowserBootGHCI -> P.WaitingBrowserBootGHCI
    WaitingOpenBrowserFailed u -> P.WaitingOpenBrowserFailed u
    WaitingFrontendAddress -> P.WaitingFrontendAddress
  Starting l -> P.Starting l
  Loading p -> P.Loading $ (\q -> P.Progress (_progress_index q) (_progress_total q)) <$> p
  Failed -> P.Failed
  Running -> P.Running
  Ready u -> P.Ready u
  Crashed e -> P.Crashed e
  Exited c -> P.Exited case c of
    ExitSuccess -> 0
    ExitFailure n -> n

component :: Component -> P.Component
component = \case
  Frontend -> P.Frontend
  Backend -> P.Backend

diagnostics :: Map Diagnostic (Set Component) -> [(P.Diagnostic, Set P.Component)]
diagnostics ds = [(diagnostic d, Set.map component cs) | (d, cs) <- Map.toList ds]

diagnostic :: Diagnostic -> P.Diagnostic
diagnostic d =
  P.Diagnostic
    ( case _diagnostic_severity d of
        Severity_Error -> P.Severity_Error
        Severity_Warning -> P.Severity_Warning
    )
    ((\s -> P.Span (_span_file s) (position $ _span_start s) (position $ _span_end s)) <$> _diagnostic_span d)
    (_diagnostic_code d)
    (_diagnostic_message d)
    (_diagnostic_hints d)
    (_diagnostic_flags d)
  where
    position p = P.Position (_position_line p) (_position_column p)

stream :: Stream -> P.Stream
stream = \case
  Stream_Stdout -> P.Stdout
  Stream_Stderr -> P.Stderr

block :: Block -> P.Block
block b = P.Block b.command ((\(s, l) -> (stream s, l)) <$> b.recent) b.dropped

evaluation :: Evaluation -> P.Evaluation
evaluation e =
  P.Evaluation
    e.expression
    ( e.outputLines <&> \case
        EvaluationOutput s l -> P.EvaluationOutput (stream s) l
        EvaluationDiagnostic d -> P.EvaluationDiagnostic $ diagnostic d
    )
    e.finished
