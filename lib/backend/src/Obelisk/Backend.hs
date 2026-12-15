module Obelisk.Backend
  ( Backend (..)
  , BackendConfig (..)
  , defaultBackendConfig
  , StaticAssets (..)
  , defaultStaticAssets

    -- * Running a backend
  , runBackend
  , runBackendWith

    -- * Running the web server
  , runWarpWithCommandLineArgs
  , warpSettingsFromCommandLine
  , defaultWarpSettings

    -- * Configuration of backend
  , GhcjsWidgets (..)
  , GhcjsAppUrls (..)
  , defaultGhcjsWidgets
  , ghciBrowserWidgets
  , ghciBackendConfig

    -- * all.js script loading functions
  , deferredGhcjsScript
  , delayedGhcjsScript

    -- * all.js preload functions
  , preloadGhcjs
  , preloadWasm
  , renderAllJsPath
  , renderFrontendWasmPath

    -- * Re-exports
  , Default (def)
  , getPageName
  , getRouteWith
  , serveDefaultObeliskApp
  , prettifyOutput
  , staticRenderContentType
  , getPublicConfigs
  ) where

#ifdef __GLASGOW_HASKELL__
#if __GLASGOW_HASKELL__ < 810
import Control.Monad.Fail (MonadFail)
import Data.Monoid ((<>))
#endif
#if __GLASGOW_HASKELL__ >= 906
import Control.Monad
#else
import Control.Monad.Except
#endif
#endif

import Control.Exception (bracket, displayException)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Char8 qualified as BSC8
import Data.Default (Default (..))
import Data.Dependent.Sum
import Data.Either (partitionEithers)
import Data.Foldable (for_)
import Data.Functor.Identity
import Data.Kind (Type)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe)
import Data.Streaming.Network (bindPortTCP)
import Data.String (fromString)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (defaultTimeLocale, formatTime, getZonedTime)
import GHC.Generics (Generic)
import Network.HTTP.Types (Status, hContentType, hCookie, status200, status404, statusCode)
import Network.Wai
  ( Application
  , Request
  , httpVersion
  , rawPathInfo
  , rawQueryString
  , remoteHost
  , requestHeaderReferer
  , requestHeaderUserAgent
  , requestHeaders
  , requestMethod
  , responseBuilder
  , responseFile
  , responseLBS
  )
import Network.Socket (close, setCloseOnExecIfNeeded, socketPort, withFdSocket)
import Network.Wai.Handler.Warp qualified as Warp
import Obelisk.Asset.Serve.Wai (doNotCache, serveAsset)
import Obelisk.ExecutableConfig.Lookup qualified as Lookup
import Obelisk.Frontend
import Obelisk.Ghci qualified as Ghci
import Obelisk.Route
import Reflex.Dom.Core hiding (Request, Response)
import System.Console.GetOpt (ArgDescr (..), ArgOrder (Permute), OptDescr (..), getOpt, usageInfo)
import System.Directory (doesFileExist, doesPathExist)
import System.Environment (getArgs, getProgName)
import System.Exit (die, exitSuccess)
import System.FilePath ((</>))
import System.IO (BufferMode (..), hSetBuffering, stderr, stdout)
import Text.Read (readMaybe)
import Web.Cookie (Cookies, parseCookies)

data Backend backendRoute frontendRoute = Backend
  { _backend_routeEncoder :: Encoder (Either Text) Identity (R (FullRoute backendRoute frontendRoute)) PageName
  , _backend_run :: ((R backendRoute -> Application) -> IO ()) -> IO ()
  }
  deriving (Generic)

data BackendConfig frontendRoute = BackendConfig
  { _backendConfig_runApplication :: !(Application -> IO ())
  -- ^ Function to run the web server
  , _backendConfig_staticAssets :: !StaticAssets
  -- ^ Static assets
  , _backendConfig_frontendGhcjsAssets :: !StaticAssets
  -- ^ Compiled GHCJS frontend assets
  , _backendConfig_ghcjsWidgets :: !(GhcjsWidgets (GhcjsAppUrls -> FrontendWidgetT (R frontendRoute) ()))
  -- ^ Given the URLs of the compiled frontend's entry-point assets, return
  -- the widgets which are responsible for loading the script.
  }
  deriving (Generic)

-- | The static assets provided must contain a compiled GHCJS app that corresponds exactly to the Frontend provided
data GhcjsApp route = GhcjsApp
  { _ghcjsApp_compiled :: !StaticAssets
  , _ghcjsApp_value :: !(Frontend route)
  }
  deriving (Generic)

-- | Widgets used to load all.js on the frontend
data GhcjsWidgets a = GhcjsWidgets
  { _ghcjsWidgets_preload :: a
  -- ^ A preload widget, placed in the document head
  , _ghcjsWidgets_script :: a
  -- ^ A script widget, placed in the document body
  }
  deriving (Functor, Generic)

-- | URLs of the compiled frontend's entry-point assets, passed to the
-- 'GhcjsWidgets' in 'BackendConfig' so they can emit script and preload tags.
data GhcjsAppUrls = GhcjsAppUrls
  { _ghcjsAppUrls_allJs :: !Text
  -- ^ URL of @all.js@: the compiled GHCJS app, or the WASM bootstrap shim.
  , _ghcjsAppUrls_wasm :: !(Maybe Text)
  -- ^ URL of @frontend.wasm@ when the compiled frontend is a WASM build,
  -- detected by 'runBackendWith' from the frontend assets on disk.
  }
  deriving (Eq, Generic, Ord, Show)

-- | Given the URLs of the compiled frontend's entry-point assets, return the
-- widgets which are responsible for loading the script. Defaults to
-- 'preloadGhcjs' (plus 'preloadWasm' for WASM builds) and
-- 'deferredGhcjsScript'.
defaultGhcjsWidgets :: GhcjsWidgets (GhcjsAppUrls -> FrontendWidgetT r ())
defaultGhcjsWidgets =
  GhcjsWidgets
    { _ghcjsWidgets_preload = \urls -> do
        preloadGhcjs $ _ghcjsAppUrls_allJs urls
        for_ (_ghcjsAppUrls_wasm urls) preloadWasm
    , _ghcjsWidgets_script = deferredGhcjsScript . _ghcjsAppUrls_allJs
    }

-- | Boot the page from a wasm GHCi browser-mode session instead of a compiled
-- frontend: in place of @all.js@, import @main.js@ from the given dyld origin
-- (e.g. @http:\/\/127.0.0.1:41234@).
--
-- The point of serving the dev page from the backend rather than opening dyld's
-- own @\/main.html@ is that the app then runs on its own origin, so
-- @window.location@ is a route its encoder understands, its relative asset URLs
-- resolve, and same-origin XHR to the backend works. dyld sets
-- @Access-Control-Allow-Origin: *@ precisely so the module can be imported from
-- elsewhere.
--
-- Usually reached through 'ghciBackendConfig' rather than named directly.
ghciBrowserWidgets :: Text -> GhcjsWidgets (GhcjsAppUrls -> FrontendWidgetT r ())
ghciBrowserWidgets dyldOrigin = GhcjsWidgets
  { -- Nothing to preload: the compiled frontend is not involved at all.
    _ghcjsWidgets_preload = \_ -> blank
  , _ghcjsWidgets_script = \_ ->
      elAttr "script" ("type" =: "module" <> "src" =: (dyldOrigin <> "/main.js")) blank
  }

-- | Adapt a 'BackendConfig' for a backend being run from a GHCi session.
--
-- All three arguments are things a repl cannot get from the environment it is
-- running in:
--
--   * the port is passed in rather than read from the command line, because
--     inside a repl 'System.Environment.getArgs' is GHCi's own argv. @0@ means
--     any free port, chosen by the OS at bind time, so there is no window in
--     which another process can take it;
--   * the page boots from the wasm GHCi browser-mode session at @dyldOrigin@
--     instead of from the compiled frontend (see 'ghciBrowserWidgets');
--   * readiness is reported (see "Obelisk.Ghci") under @marker@ right before
--     Warp enters its request loop, via Warp's 'Warp.setBeforeMainLoop', with
--     the port actually bound, which is how a caller that passed @0@ learns
--     it. Reporting it, instead of the caller polling the port from outside,
--     lets it learn the instant the server is actually accepting connections.
--
-- The skeleton's @Backend.runWith@ is what applies this, so @ob@ evaluates
--
-- > Obelisk.Ghci.reportFailure "obelisk:" (Backend.runWith (ghciBackendConfig 0 "http://127.0.0.1:41234" "obelisk:"))
--
-- and the application's own entry point carries no dev-only configuration.
ghciBackendConfig :: Int -> Text -> Text -> BackendConfig frontendRoute -> BackendConfig frontendRoute
ghciBackendConfig port dyldOrigin marker cfg = cfg
  { _backendConfig_runApplication = \app ->
      -- What 'Warp.runSettings' does, but binding the socket here so that
      -- its port is known: Warp's 'Warp.setBeforeMainLoop' is not told it.
      bracket (bindPortTCP port (Warp.getHost settings)) close $ \sock -> do
        -- As Warp does, so that processes the app starts don't keep it open.
        withFdSocket sock setCloseOnExecIfNeeded
        bound <- socketPort sock
        Warp.runSettingsSocket
          (Warp.setBeforeMainLoop (Ghci.report marker $ Ghci.Report_Ready [T.pack $ show bound]) settings)
          sock
          app
  , _backendConfig_ghcjsWidgets = ghciBrowserWidgets dyldOrigin
  }
  where
    settings = Warp.setPort port defaultWarpSettings

-- | Serve a frontend, which must be the same frontend that Obelisk has built and placed in the default location
-- TODO: The frontend should be provided together with the asset paths so that this isn't so easily breakable; that will probably make this function obsolete
serveDefaultObeliskApp
  :: (R appRoute -> Text)
  -> GhcjsWidgets (FrontendWidgetT (R appRoute) ())
  -> ([Text] -> Application)
  -> Frontend (R appRoute)
  -> Map Text ByteString
  -> R (ObeliskRoute appRoute)
  -> Application
serveDefaultObeliskApp urlEnc ghcjsWidgets serveStaticAsset frontend =
  serveObeliskApp urlEnc ghcjsWidgets serveStaticAsset frontendApp
  where
    frontendApp =
      GhcjsApp
        { _ghcjsApp_compiled = defaultFrontendGhcjsAssets
        , _ghcjsApp_value = frontend
        }

prettifyOutput :: IO ()
prettifyOutput = do
  -- Make output more legible by decreasing the likelihood of output from
  -- multiple threads being interleaved
  hSetBuffering stdout LineBuffering
  hSetBuffering stderr LineBuffering

defaultStaticAssets :: StaticAssets
defaultStaticAssets =
  StaticAssets
    { _staticAssets_processed = "static.assets"
    , _staticAssets_unprocessed = "static"
    }

defaultFrontendGhcjsAssets :: StaticAssets
defaultFrontendGhcjsAssets =
  StaticAssets
    { _staticAssets_processed = "frontend.jsexe.assets"
    , _staticAssets_unprocessed = "frontend.jsexe"
    }

-- | Run the web server, configured from the command line (see
-- 'warpSettingsFromCommandLine').
runWarpWithCommandLineArgs :: Application -> IO ()
runWarpWithCommandLineArgs app = do
  settings <- warpSettingsFromCommandLine
  Warp.runSettings settings app

-- | 'defaultWarpSettings' with the address and port given on the command line:
--
-- > -p PORT    --port=PORT        port to listen on (default: 8000)
-- > -b ADDRESS --address=ADDRESS  address to bind to (default: 0.0.0.0)
-- > -h         --help             show the usage and exit
--
-- Prints the usage and exits on an unknown or malformed argument. Customize
-- the result with Warp's setters, and run it with 'Warp.runSettings'.
warpSettingsFromCommandLine :: IO Warp.Settings
warpSettingsFromCommandLine = do
  args <- getArgs
  prog <- getProgName
  let usage = usageInfo ("Usage: " <> prog <> " [OPTION...]") commandLineOptions
  case getOpt Permute commandLineOptions args of
    (flags, [], []) -> case partitionEithers flags of
      ([], options)
        | CommandLineOption_Help `elem` options -> putStr usage >> exitSuccess
        | otherwise -> do
            let (address, port) = foldl' applyOption ("0.0.0.0", 8000) options
            pure
              $ Warp.setHost (fromString address)
              $ Warp.setPort port
              $ Warp.setBeforeMainLoop (putStrLn $ "Listening on http://" <> address <> ":" <> show port) defaultWarpSettings
      (errors, _) -> die $ concat errors <> usage
    (_, extra, errors) -> die $ concat errors <> concatMap (\a -> "unexpected argument: " <> a <> "\n") extra <> usage
  where
    applyOption (address, port) = \case
      CommandLineOption_Port p -> (address, p)
      CommandLineOption_Address a -> (a, port)
      CommandLineOption_Help -> (address, port)

data CommandLineOption
  = CommandLineOption_Port Warp.Port
  | CommandLineOption_Address String
  | CommandLineOption_Help
  deriving (Eq, Show)

commandLineOptions :: [OptDescr (Either String CommandLineOption)]
commandLineOptions =
  [ Option ['p'] ["port"] (ReqArg parsePort "PORT") "port to listen on (default: 8000)"
  , Option ['b'] ["address"] (ReqArg (Right . CommandLineOption_Address) "ADDRESS") "address to bind to (default: 0.0.0.0)"
  , Option ['h'] ["help"] (NoArg $ Right CommandLineOption_Help) "show this help"
  ]
  where
    parsePort s = case readMaybe s of
      Just p | p >= 0 && p <= 65535 -> Right $ CommandLineOption_Port p
      _ -> Left $ "invalid port: " <> s <> "\n"

-- | Warp's defaults, listening on port 8000, with an access log and errors
-- written to stdout.
defaultWarpSettings :: Warp.Settings
defaultWarpSettings =
  Warp.setPort 8000
    $ Warp.setLogger accessLog
    $ Warp.setOnException logException Warp.defaultSettings
  where
    logException _ e = when (Warp.defaultShouldDisplayException e) $ putStrLn $ displayException e

-- | Log a request in the Combined Log Format.
accessLog :: Request -> Status -> Maybe Integer -> IO ()
accessLog req status len = do
  time <- getZonedTime
  -- One write per line, so lines from concurrent requests do not interleave
  BS.hPut stdout $
    mconcat
      [ BSC8.pack $ show $ remoteHost req
      , " - - ["
      , BSC8.pack $ formatTime defaultTimeLocale "%d/%b/%Y:%H:%M:%S %z" time
      , "] \""
      , requestMethod req
      , " "
      , rawPathInfo req <> rawQueryString req
      , " "
      , BSC8.pack $ show $ httpVersion req
      , "\" "
      , BSC8.pack $ show $ statusCode status
      , " "
      , maybe "-" (BSC8.pack . show) len
      , " \""
      , fromMaybe "-" $ requestHeaderReferer req
      , "\" \""
      , fromMaybe "-" $ requestHeaderUserAgent req
      , "\"\n"
      ]

-- | The 'PageName' a request asks for.
getPageName :: Request -> PageName
getPageName req =
  -- byteStringsToPageName takes the raw path without its leading "/" and the
  -- raw query without its "?"
  byteStringsToPageName (dropPrefix "/" $ rawPathInfo req) (dropPrefix "?" $ rawQueryString req)
  where
    dropPrefix p s = fromMaybe s $ BS.stripPrefix p s

getRouteWith :: Encoder Identity parse route PageName -> Request -> parse route
getRouteWith e = tryDecode e . getPageName

renderAllJsPath :: Encoder Identity Identity (R (FullRoute a b)) PageName -> Text
renderAllJsPath validFullEncoder =
  renderObeliskRoute validFullEncoder $ FullRoute_Frontend (ObeliskRoute_Resource ResourceRoute_Ghcjs) :/ ["all.js"]

-- | URL at which the WASM frontend binary is served, mirroring 'renderAllJsPath'.
renderFrontendWasmPath :: Encoder Identity Identity (R (FullRoute a b)) PageName -> Text
renderFrontendWasmPath validFullEncoder =
  renderObeliskRoute validFullEncoder $ FullRoute_Frontend (ObeliskRoute_Resource ResourceRoute_Ghcjs) :/ ["frontend.wasm"]

-- | Check whether the compiled frontend assets contain a @frontend.wasm@
-- binary, i.e. whether the frontend was built for the WASM target. Both the
-- unprocessed and the processed (content-addressed) asset layouts are probed.
frontendAssetsIncludeWasm :: StaticAssets -> IO Bool
frontendAssetsIncludeWasm assets =
  (||)
    <$> doesPathExist (_staticAssets_unprocessed assets </> "frontend.wasm")
    <*> doesPathExist (_staticAssets_processed assets </> "frontend.wasm")

serveObeliskApp
  :: (R appRoute -> Text)
  -> GhcjsWidgets (FrontendWidgetT (R appRoute) ())
  -> ([Text] -> Application)
  -> GhcjsApp (R appRoute)
  -> Map Text ByteString
  -> R (ObeliskRoute appRoute)
  -> Application
serveObeliskApp urlEnc ghcjsWidgets serveStaticAsset frontendApp config = \case
  ObeliskRoute_App appRouteComponent :=> Identity appRouteRest -> serveGhcjsApp urlEnc ghcjsWidgets frontendApp config $ GhcjsAppRoute_App appRouteComponent :/ appRouteRest
  ObeliskRoute_Resource resComponent :=> Identity resRest -> case resComponent :=> Identity resRest of
    ResourceRoute_Static :=> Identity pathSegments -> serveStaticAsset pathSegments
    ResourceRoute_Ghcjs :=> Identity pathSegments -> serveGhcjsApp urlEnc ghcjsWidgets frontendApp config $ GhcjsAppRoute_Resource :/ pathSegments
    ResourceRoute_JSaddleWarp :=> Identity _ -> \_ respond -> do
      let msg = "Error: Obelisk.Backend received jsaddle request"
      putStrLn msg
      respond $ responseLBS status200 [(hContentType, "text/plain; charset=utf-8")] $ fromString msg
    ResourceRoute_Version :=> Identity () -> \_ respond -> do
      exists <- doesFileExist "version"
      respond $
        if exists
          then responseFile status200 ((hContentType, "text/plain") : doNotCache) "version" Nothing
          else responseLBS status404 [(hContentType, "text/plain")] "Not found"

serveStaticAssets :: StaticAssets -> [Text] -> Application
serveStaticAssets assets pathSegments = serveAsset (_staticAssets_processed assets) (_staticAssets_unprocessed assets) $ T.unpack $ T.intercalate "/" pathSegments

data StaticAssets = StaticAssets
  { _staticAssets_processed :: !FilePath
  , _staticAssets_unprocessed :: !FilePath
  }
  deriving (Eq, Ord, Read, Show)

data GhcjsAppRoute :: (Type -> Type) -> Type -> Type where
  GhcjsAppRoute_App :: appRouteComponent a -> GhcjsAppRoute appRouteComponent a
  GhcjsAppRoute_Resource :: GhcjsAppRoute appRouteComponent [Text]

staticRenderContentType :: ByteString
staticRenderContentType = "text/html; charset=utf-8"

-- TODO: Don't assume we're being served at "/"
serveGhcjsApp
  :: (R appRouteComponent -> Text)
  -> GhcjsWidgets (FrontendWidgetT (R appRouteComponent) ())
  -> GhcjsApp (R appRouteComponent)
  -> Map Text ByteString
  -> R (GhcjsAppRoute appRouteComponent)
  -> Application
serveGhcjsApp urlEnc ghcjsWidgets app config = \case
  GhcjsAppRoute_App appRouteComponent :=> Identity appRouteRest -> \req respond -> do
    html <- renderFrontendHtml config (requestCookies req) urlEnc (appRouteComponent :/ appRouteRest) (_ghcjsApp_value app) (_ghcjsWidgets_preload ghcjsWidgets) (_ghcjsWidgets_script ghcjsWidgets)
    respond $
      responseBuilder
        status200
        [ (hContentType, staticRenderContentType)
        , ("Cache-Control", "no-store private")
        ]
        (Builder.byteString html)
  GhcjsAppRoute_Resource :=> Identity pathSegments -> serveStaticAssets (_ghcjsApp_compiled app) pathSegments

-- | The cookies sent with a request.
requestCookies :: Request -> Cookies
requestCookies req = concat [parseCookies v | (k, v) <- requestHeaders req, k == hCookie]

-- | Default obelisk backend configuration.
defaultBackendConfig :: BackendConfig frontendRoute
defaultBackendConfig = BackendConfig runWarpWithCommandLineArgs defaultStaticAssets defaultFrontendGhcjsAssets defaultGhcjsWidgets

-- | Run an obelisk backend with the default configuration.
runBackend :: Backend backendRoute frontendRoute -> Frontend (R frontendRoute) -> IO ()
runBackend = runBackendWith defaultBackendConfig

-- | Run an obelisk backend with the given configuration.
runBackendWith
  :: BackendConfig frontendRoute
  -> Backend backendRoute frontendRoute
  -> Frontend (R frontendRoute)
  -> IO ()
runBackendWith (BackendConfig runApplication staticAssets frontendGhcjsAssets ghcjsWidgets) backend frontend = case checkEncoder $ _backend_routeEncoder backend of
  Left e -> fail $ "backend error:\n" <> T.unpack e
  Right validFullEncoder -> do
    publicConfigs <- getPublicConfigs
    hasWasm <- frontendAssetsIncludeWasm frontendGhcjsAssets
    let ghcjsAppUrls =
          GhcjsAppUrls
            { _ghcjsAppUrls_allJs = renderAllJsPath validFullEncoder
            , _ghcjsAppUrls_wasm =
                if hasWasm
                  then Just $ renderFrontendWasmPath validFullEncoder
                  else Nothing
            }
    _backend_run backend $ \serveRoute ->
      runApplication $ \req ->
        case runIdentity $ getRouteWith validFullEncoder req of
          FullRoute_Backend backendRoute :/ a -> serveRoute (backendRoute :/ a) req
          FullRoute_Frontend obeliskRoute :/ a ->
            serveObeliskApp routeToUrl (($ ghcjsAppUrls) <$> ghcjsWidgets) (serveStaticAssets staticAssets) frontendApp publicConfigs (obeliskRoute :/ a) req
            where
              routeToUrl (k :/ v) = renderObeliskRoute validFullEncoder $ FullRoute_Frontend (ObeliskRoute_App k) :/ v
              frontendApp =
                GhcjsApp
                  { _ghcjsApp_compiled = frontendGhcjsAssets
                  , _ghcjsApp_value = frontend
                  }

-- | Preload all.js in a link tag.
-- This is the default preload method.
preloadGhcjs :: Text -> FrontendWidgetT r ()
preloadGhcjs allJsUrl = elAttr "link" ("rel" =: "preload" <> "as" =: "script" <> "href" =: allJsUrl) blank

-- | Preload @frontend.wasm@ with a fetch hint matching the bootstrap shim's
-- request, so the (multi-megabyte) binary starts downloading before all.js
-- runs. Emitted by 'defaultGhcjsWidgets' when the frontend is a WASM build.
preloadWasm :: Text -> FrontendWidgetT r ()
preloadWasm wasmUrl =
  elAttr
    "link"
    ( "rel" =: "preload"
        <> "as" =: "fetch"
        <> "type" =: "application/wasm"
        <> "crossorigin" =: "anonymous"
        <> "href" =: wasmUrl
    )
    blank

-- | Load the script from the given URL in a deferred script tag.
-- This is the default method.
deferredGhcjsScript :: Text -> FrontendWidgetT r ()
deferredGhcjsScript allJsUrl = elAttr "script" ("type" =: "text/javascript" <> "src" =: allJsUrl <> "defer" =: "defer") blank

-- | An all.js script which is loaded after waiting for some time to pass. This
-- is useful to ensure any CSS animations on the page can play smoothly before
-- blocking the UI thread by running all.js.
delayedGhcjsScript
  :: Int
  -- ^ The number of milliseconds to delay loading by
  -> Text
  -- ^ URL to GHCJS app JavaScript
  -> FrontendWidgetT r ()
delayedGhcjsScript n allJsUrl =
  elAttr "script" ("type" =: "text/javascript")
    $ text
    $ T.unlines
      [ "setTimeout(function() {"
      , "  var all_js_script = document.createElement('script');"
      , "  all_js_script.type = 'text/javascript';"
      , "  all_js_script.src = '" <> allJsUrl <> "';"
      , "  document.body.appendChild(all_js_script);"
      , "}, " <> T.pack (show n) <> ");"
      ]

-- | Get configs from the canonical "public" locations (i.e., locations that obelisk expects to make available
-- to frontend applications, and hence visible to end users).
getPublicConfigs :: IO (Map Text ByteString)
getPublicConfigs = Map.filterWithKey (\k _ -> isMemberOf k ["common", "frontend"]) <$> Lookup.getConfigs
  where
    isMemberOf k = any (`T.isPrefixOf` k)
