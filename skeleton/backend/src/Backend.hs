module Backend where

import Network.HTTP.Types (status200)
import Network.Wai (responseLBS)
import Obelisk.Backend
import System.FilePath ((</>))

import Common
import Frontend
import Paths (dataDir)



backend :: Backend BackendRoute FrontendRoute
backend = Backend
  { _backend_run = \serve -> serve $ \_route _request respond ->
      respond $ responseLBS status200 [] ""
  , _backend_routeEncoder = fullRouteEncoder
  }

-- | Serve the app. This is the entry point of the backend executable, so it
-- is what @ob-run@ relinks and restarts on each change; under @ob-repl@ it
-- is in scope and can be called by hand.
run :: IO ()
run = runWith id

-- TODO make sure this skeleton change is consistent with what we do in Lithograph's `runWith`
runWith :: (BackendConfig FrontendRoute -> BackendConfig FrontendRoute) -> IO ()
runWith f = runBackendWith (f config) backend frontend
  where
    config = BackendConfig
      { _backendConfig_runApplication = runWarpWithCommandLineArgs
      , _backendConfig_staticAssets = StaticAssets
          { _staticAssets_processed = dataDir </> "static.assets"
          , _staticAssets_unprocessed = dataDir </> "static"
          }
      , _backendConfig_frontendGhcjsAssets = StaticAssets
          { _staticAssets_processed = dataDir </> "frontend.jsexe.assets"
          , _staticAssets_unprocessed = dataDir </> "frontend.jsexe"
          }
      , _backendConfig_ghcjsWidgets = defaultGhcjsWidgets
      }
