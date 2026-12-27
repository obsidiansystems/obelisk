-- | Frontend Setup.hs hook for WASM. On the host it cross-compiles the
-- frontend in a background thread during build, then assembles and symlinks the
-- output through "Obelisk.Setup.Host". In a prepare-native Sandstone install
-- builder it omits that host work and compiles normally.
module Obelisk.Setup.Frontend.Wasm (main) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar
import Control.Exception (SomeException, try)
import Distribution.Simple
import Distribution.Simple.LocalBuildInfo (withOptimization)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import Obelisk.Setup.Host
  ( FrontendTarget (FrontendWasm)
  , assembleFrontend
  , buildFrontend
  , clearHostBackendEnv
  , defaultHostLayout
  , hostPrepared
  , linkBackend
  , linkFrontendAssets
  , optimisationFromCabal
  )
import Obelisk.Setup.Utils (findProjectRoot)

main :: IO ()
main =
  defaultMainWithHooks
    simpleUserHooks
      { buildHook = \pd lbi hooks flags -> do
          prepared <- hostPrepared
          if prepared
            then buildHook simpleUserHooks pd lbi hooks flags
            else do
              clearHostBackendEnv
              projectRoot <- findProjectRoot
              let layout = defaultHostLayout projectRoot
                  opt = optimisationFromCabal (withOptimization lbi)
              resultVar <- newEmptyMVar :: IO (MVar (Either SomeException ()))
              _ <- forkIO $ do
                result <- try (buildFrontend layout FrontendWasm opt)
                putMVar resultVar result
              buildHook simpleUserHooks pd lbi hooks flags
              hPutStrLn stderr "[Setup] Waiting for WASM frontend build..."
              result <- takeMVar resultVar
              case result of
                Left e -> do
                  hPutStrLn stderr $ "[Setup] WASM build failed: " <> show e
                  exitFailure
                Right () -> do
                  hPutStrLn stderr "[Setup] WASM frontend build complete."
                  jsexeDir <- assembleFrontend layout FrontendWasm opt
                  linkFrontendAssets layout jsexeDir
                  linkBackend layout
      }
