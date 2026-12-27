-- | Backend Setup.hs hook. Symlinks the frontend assets into the data
-- directory of the backend package before build, so the backend can serve
-- them at runtime. The directories come from @OBELISK_BACKEND_DIR@ and
-- @OBELISK_FRONTEND_DIR@, by default @backend@ and @frontend@.
module Obelisk.Setup.Backend (main) where

import Distribution.Simple
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))

import Obelisk.Setup.Utils (backendDir, findProjectRoot, frontendDir, symlink)

main :: IO ()
main =
  defaultMainWithHooks
    simpleUserHooks
      { preBuild = \args flags -> do
          linkAssets
          preBuild simpleUserHooks args flags
      }

linkAssets :: IO ()
linkAssets = do
  projectRoot <- findProjectRoot
  backend <- backendDir
  frontend <- frontendDir
  let dataDir = projectRoot </> backend </> "data"
      frontendData = projectRoot </> frontend </> "data"

  createDirectoryIfMissing True dataDir

  symlink (frontendData </> "frontend.jsexe") (dataDir </> "frontend.jsexe")
  symlink (frontendData </> "static") (dataDir </> "static")
