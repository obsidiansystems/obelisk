-- | Host operations for Obelisk projects: static asset generation, manifest
-- generation, frontend cross-builds, bundle assembly, and the in-tree data
-- symlinks that the development environment expects.
--
-- Both the plain Cabal @Setup.hs@ hooks and the native @obelisk-host@
-- executable call this module, so each host operation has one implementation.
module Obelisk.Setup.Host
  ( HostLayout (..)
  , defaultHostLayout
  , FrontendTarget (..)
  , Optimisation (..)
  , optimisationFromCabal
  , HostPlan (..)
  , defaultHostPlan
  , hostPrepared
  , clearHostBackendEnv
  , prepareStatic
  , validateStaticModule
  , buildFrontend
  , assembleFrontend
  , linkStaticAssets
  , linkFrontendAssets
  , prepareFrontend
  , linkBackend
  , runHostPlan
  ) where

import Control.Exception (bracket)
import Control.Monad (forM, forM_, unless, void, when)
import Data.Foldable (for_)
import Data.List (intercalate)
import Data.Map qualified as Map
import Data.Maybe (isJust)
import Data.Text qualified as T
import Distribution.Simple.Compiler (OptimisationLevel (..))
import Obelisk.Asset.Gather (gatherHashedPaths)
import Obelisk.Asset.Promoted (writeStaticModule)
import Paths_obelisk_setup (getDataFileName)
import System.Directory
  ( copyFile
  , createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , findExecutable
  , getCurrentDirectory
  , listDirectory
  , removeFile
  , renameFile
  )
import System.Environment (lookupEnv, unsetEnv)
import System.Exit (ExitCode (..))
import System.FilePath
  ( isAbsolute
  , takeDirectory
  , takeExtension
  , takeFileName
  , (</>)
  )
import System.IO (hClose, hPutStrLn, openBinaryTempFile, stderr)
import System.Process
  ( CreateProcess (..)
  , proc
  , readCreateProcess
  , waitForProcess
  , withCreateProcess
  )

import Obelisk.Setup.CachedOutput (cachedOutput)
import Obelisk.Setup.Utils
  ( crossCabalArgs
  , findProjectRootMaybe
  , optLevelFlags
  , strip
  , symlinkRelative
  )

-- | Host preparation reads and writes these in-tree paths.
data HostLayout = HostLayout
  { projectRoot :: FilePath
  , backendDataDir :: FilePath
  , frontendDataDir :: FilePath
  , staticDataDir :: FilePath
  , staticGeneratedDir :: FilePath
  , wasmDistDir :: FilePath
  , jsDistDir :: FilePath
  }
  deriving (Eq, Show)

-- | Build the default Obelisk skeleton layout for the given project directory.
defaultHostLayout :: FilePath -> HostLayout
defaultHostLayout root =
  HostLayout
    { projectRoot = root
    , backendDataDir = root </> "backend" </> "data"
    , frontendDataDir = root </> "frontend" </> "data"
    , staticDataDir = root </> "static" </> "generated" </> "data" </> "static"
    , staticGeneratedDir = root </> "static" </> "generated"
    , wasmDistDir = root </> "dist-wasm"
    , jsDistDir = root </> "dist-js"
    }

-- | This type names the cross-compiled frontend bundle to produce.
data FrontendTarget = FrontendWasm | FrontendJs
  deriving (Eq, Show)

-- | This type sets the optimization level for the frontend cross-build.
data Optimisation = OptNone | OptNormal | OptMax
  deriving (Eq, Show)

-- | Convert a Cabal optimization level to the host plan's level.
optimisationFromCabal :: OptimisationLevel -> Optimisation
optimisationFromCabal NoOptimisation = OptNone
optimisationFromCabal NormalOptimisation = OptNormal
optimisationFromCabal MaximumOptimisation = OptMax

optimisationFlags :: Optimisation -> [String]
optimisationFlags OptNone = optLevelFlags NoOptimisation
optimisationFlags OptNormal = optLevelFlags NormalOptimisation
optimisationFlags OptMax = optLevelFlags MaximumOptimisation

-- | This type holds the host work that a native build plan asks for. Static
-- generation always runs before any frontend cross-build, and the plan writes
-- data symlinks afterwards.
data HostPlan = HostPlan
  { hostPlanStatic :: Bool
  , hostPlanFrontends :: [(FrontendTarget, Optimisation)]
  , hostPlanLinkBackend :: Bool
  }
  deriving (Eq, Show)

defaultHostPlan :: HostPlan
defaultHostPlan =
  HostPlan
    { hostPlanStatic = False
    , hostPlanFrontends = []
    , hostPlanLinkBackend = False
    }

-- | Return whether the current hook process runs in an install-builder sandbox
-- where host preparation already ran explicitly.
hostPrepared :: IO Bool
hostPrepared = do
  value <- lookupEnv "OBELISK_SANDSTONE_HOST_PREPARED"
  pure $ value == Just "1"

-- | Remove Sandstone backend selection from the environment before starting
-- any host-side child process. A cross dispatcher sets its own backend.
clearHostBackendEnv :: IO ()
clearHostBackendEnv = do
  unsetEnv "CABAL_BUILD_BACKEND"
  unsetEnv "CABAL_SANDSTONE_PROJECT_DERIVATION_FILE"

-- | Generate hashed static assets and the @Obelisk.Generated.Static@ module.
prepareStatic :: HostLayout -> IO ()
prepareStatic layout = do
  clearHostBackendEnv
  let dataDir = takeDirectory (staticDataDir layout)
  createDirectoryIfMissing True dataDir

  hPutStrLn stderr "[Setup] Building static assets..."
  withCreateProcess
    ( (proc (projectRoot layout </> "static" </> "generate") [staticDataDir layout])
        { cwd = Just (projectRoot layout)
        }
    )
    $ \_ _ _ ph -> do
      ec <- waitForProcess ph
      case ec of
        ExitSuccess -> pure ()
        ExitFailure _ -> fail "[Setup] static/generate failed"

  hPutStrLn stderr "[Setup] Gathering hashed paths..."
  paths <- gatherHashedPaths (staticDataDir layout)

  writeStaticModule paths (staticGeneratedDir layout) (T.pack "Obelisk.Generated.Static")
  hPutStrLn stderr $
    "[Setup] Generated Obelisk.Generated.Static (" <> show (Map.size paths) <> " files)"

-- | Check that host preparation supplied the generated
-- @Obelisk.Generated.Static@ module. In an install-builder sandbox the package
-- directory may be the only project directory present, so this function also
-- accepts package-relative source layouts.
validateStaticModule :: IO ()
validateStaticModule = do
  mRoot <- findProjectRootMaybe
  cwd <- getCurrentDirectory
  let modulePath root =
        root
          </> "src"
          </> "Obelisk"
          </> "Generated"
          </> "Static.hs"
      projectModulePath root =
        staticGeneratedDir (defaultHostLayout root)
          </> "src"
          </> "Obelisk"
          </> "Generated"
          </> "Static.hs"
      candidates =
        [ projectModulePath root
        | root <- maybe [] pure mRoot
        ]
          <> [ cwd </> "static" </> "generated" </> "src" </> "Obelisk" </> "Generated" </> "Static.hs"
             , modulePath cwd
             , modulePath (cwd </> "..")
             ]
  found <- or <$> traverse doesFileExist candidates
  unless found
    $ fail
    $ "[Setup] Required generated module Obelisk.Generated.Static not found "
      <> "(looked in: "
      <> intercalate ", " candidates
      <> "). Run host preparation before the Sandstone build."

-- | Cross-compile one frontend target. The cross cabal receives the native
-- optimization flags followed by @OBELISK_CROSS_CABAL_ARGS@.
buildFrontend :: HostLayout -> FrontendTarget -> Optimisation -> IO ()
buildFrontend layout target opt = do
  envArgs <- crossCabalArgs
  let extraFlags = optimisationFlags opt <> envArgs
  case target of
    FrontendWasm -> buildFrontendWithWasm layout extraFlags
    FrontendJs -> buildFrontendWithGhcjs layout extraFlags

buildFrontendWithWasm :: HostLayout -> [String] -> IO ()
buildFrontendWithWasm layout extraFlags = do
  (wasmCabal, mkArgs) <- findWasmCabal
  let distWasm = wasmDistDir layout
      inRoot cmd args = (proc cmd args) {cwd = Just (projectRoot layout)}
      callInRoot cmd args =
        withCreateProcess (inRoot cmd args) $ \_ _ _ ph -> do
          ec <- waitForProcess ph
          case ec of
            ExitSuccess -> pure ()
            ExitFailure _ -> fail "[Setup] WASM cabal build failed"
  hPutStrLn stderr "[Setup] Building frontend with WASM..."
  callInRoot wasmCabal (mkArgs (["build", "exe:frontend", "--builddir=" <> distWasm] <> extraFlags))

buildFrontendWithGhcjs :: HostLayout -> [String] -> IO ()
buildFrontendWithGhcjs layout extraFlags = do
  (ghcjsCabal, mkArgs) <- findGhcjsCabal
  let distJs = jsDistDir layout
      inRoot cmd args = (proc cmd args) {cwd = Just (projectRoot layout)}
      callInRoot cmd args =
        withCreateProcess (inRoot cmd args) $ \_ _ _ ph -> do
          ec <- waitForProcess ph
          case ec of
            ExitSuccess -> pure ()
            ExitFailure _ -> fail "[Setup] GHCJS cabal build failed"
  hPutStrLn stderr "[Setup] Building frontend with GHCJS..."
  callInRoot ghcjsCabal (mkArgs (["build", "exe:frontend", "--builddir=" <> distJs] <> extraFlags))

-- | Assemble the cross-built frontend into its @.jsexe@ directory and return
-- that directory. It does not update the in-tree data symlinks.
assembleFrontend :: HostLayout -> FrontendTarget -> Optimisation -> IO FilePath
assembleFrontend layout target opt = do
  let optFlags = optimisationFlags opt
  case target of
    FrontendWasm -> assembleWasmFrontend layout optFlags
    FrontendJs -> assembleJsFrontend layout optFlags

assembleWasmFrontend :: HostLayout -> [String] -> IO FilePath
assembleWasmFrontend layout optFlags = do
  (wasmCabal, mkArgs) <- findWasmCabal
  let distWasm = wasmDistDir layout
      jsexeDir = distWasm </> "frontend.jsexe"
      inRoot cmd args = (proc cmd args) {cwd = Just (projectRoot layout)}

  binPathRaw <-
    readCreateProcess
      (inRoot wasmCabal (mkArgs (["list-bin", "frontend", "--builddir=" <> distWasm] <> optFlags)))
      ""
  let wasmBin = resolveProjectPath layout (strip binPathRaw)

  createDirectoryIfMissing True jsexeDir
  copyFile wasmBin (jsexeDir </> "frontend.wasm")

  nodePath <-
    findExecutable "node" >>= \case
      Nothing -> fail "[Setup] node executable not found on PATH"
      Just path -> pure path

  libdir <- getWasmGhcLibdir
  let postLinkMjs = libdir </> "post-link.mjs"
      preludeMjs = libdir </> "prelude.mjs"
      jsffiOutput = jsexeDir </> "ghc_wasm_jsffi.js"
      extractionInputs = [wasmBin, postLinkMjs, preludeMjs, nodePath]
      extract tmpOutput = do
        hPutStrLn stderr $ "[Setup] Extracting JSFFI: " <> postLinkMjs
        withCreateProcess
          (proc nodePath [postLinkMjs, "-i", wasmBin, "-o", tmpOutput])
          $ \_ _ _ ph -> do
            ec <- waitForProcess ph
            case ec of
              ExitSuccess -> pure ()
              ExitFailure _ -> fail "[Setup] post-link.mjs failed"
  nodeCacheUnsafe <- nodeEnvironmentMayInjectCode
  if nodeCacheUnsafe
    then runUncachedAtomically jsffiOutput extract
    else void $ cachedOutput jsffiOutput extractionInputs extract

  -- Copy the all.js bootstrap shim (shipped as a data file so this package
  -- and the nix build assemble the jsexe from the same source)
  shimSrc <- getDataFileName "shim.js"
  copyFile shimSrc (jsexeDir </> "all.js")

  copyWasiShim jsexeDir
  optimizeWasm (jsexeDir </> "frontend.wasm")

  pure jsexeDir

assembleJsFrontend :: HostLayout -> [String] -> IO FilePath
assembleJsFrontend layout optFlags = do
  (ghcjsCabal, mkArgs) <- findGhcjsCabal
  let distJs = jsDistDir layout
      inRoot cmd args = (proc cmd args) {cwd = Just (projectRoot layout)}

  binPathRaw <-
    readCreateProcess
      (inRoot ghcjsCabal (mkArgs (["list-bin", "frontend", "--builddir=" <> distJs] <> optFlags)))
      ""
  let binPath = resolveProjectPath layout (strip binPathRaw)
      jsexeDir = binPath <> ".jsexe"

  jsexeExists <- doesDirectoryExist jsexeDir
  unless jsexeExists
    $ fail
    $ "[Setup] GHCJS output directory not found: " <> jsexeDir

  pure jsexeDir

resolveProjectPath :: HostLayout -> FilePath -> FilePath
resolveProjectPath layout path
  | isAbsolute path = path
  | otherwise = projectRoot layout </> path

-- | Node preload or module-path settings can add code outside the resolved
-- executable and inputs, so skip caching rather than store an incomplete key.
nodeEnvironmentMayInjectCode :: IO Bool
nodeEnvironmentMayInjectCode = do
  nodeOptions <- lookupEnv "NODE_OPTIONS"
  nodePathEnv <- lookupEnv "NODE_PATH"
  pure (isJust nodeOptions || isJust nodePathEnv)

-- | Run an extraction outside the cache while still replacing the output
-- atomically and cleaning up after failure.
runUncachedAtomically :: FilePath -> (FilePath -> IO ()) -> IO ()
runUncachedAtomically output action = do
  let dir = takeDirectory output
  createDirectoryIfMissing True dir
  bracket
    ( do
        (tempOutput, handle) <-
          openBinaryTempFile dir ("." <> takeFileName output <> ".tmp")
        hClose handle
        pure tempOutput
    )
    removeTemp
    ( \tempOutput -> do
        action tempOutput
        renameFile tempOutput output
    )
  where
    removeTemp path = do
      exists <- doesFileExist path
      when exists $ removeFile path

-- | Copy @\@bjorn3\/browser_wasi_shim@ dist files into the jsexe directory,
-- renaming @index.js@ to @wasi-shim.js@.
copyWasiShim :: FilePath -> IO ()
copyWasiShim jsexeDir = do
  shimPathM <- lookupEnv "OBELISK_WASI_SHIM"
  shimPath <- case shimPathM of
    Nothing -> fail "[Setup] OBELISK_WASI_SHIM not set. Set it to the @bjorn3/browser_wasi_shim package root."
    Just p -> pure p
  let distDir = shimPath </> "dist"
  distExists <- doesDirectoryExist distDir
  unless distExists
    $ fail
    $ "[Setup] OBELISK_WASI_SHIM dist directory not found: " <> distDir
  files <- listDirectory distDir
  let jsFiles = filter (\f -> takeExtension f == ".js") files
  for_ jsFiles $ \f -> do
    let dest = if f == "index.js" then "wasi-shim.js" else f
    copyFile (distDir </> f) (jsexeDir </> dest)
  hPutStrLn stderr $ "[Setup] Copied " <> show (length jsFiles) <> " wasi-shim files"

-- | Optionally run @wasm-opt@ and @wasm-tools strip@ if available on PATH.
optimizeWasm :: FilePath -> IO ()
optimizeWasm wasmFile = do
  wasmOpt <- findExecutable "wasm-opt"
  case wasmOpt of
    Nothing -> hPutStrLn stderr "[Setup] wasm-opt not on PATH; skipping optimization"
    Just _ -> do
      hPutStrLn stderr "[Setup] Running wasm-opt..."
      let optimized = wasmFile <> ".opt"
      withCreateProcess (proc "wasm-opt" ["-all", "-O2", wasmFile, "-o", optimized]) $ \_ _ _ ph -> do
        ec <- waitForProcess ph
        case ec of
          ExitSuccess -> do
            copyFile optimized wasmFile
            removeFile optimized
          ExitFailure _ ->
            hPutStrLn stderr "[Setup] wasm-opt failed; using unoptimized binary"
  wasmTools <- findExecutable "wasm-tools"
  case wasmTools of
    Nothing -> hPutStrLn stderr "[Setup] wasm-tools not on PATH; skipping strip"
    Just _ -> do
      hPutStrLn stderr "[Setup] Running wasm-tools strip..."
      let stripped = wasmFile <> ".stripped"
      withCreateProcess (proc "wasm-tools" ["strip", "-a", wasmFile, "-o", stripped]) $ \_ _ _ ph -> do
        ec <- waitForProcess ph
        case ec of
          ExitSuccess -> do
            copyFile stripped wasmFile
            removeFile stripped
          ExitFailure _ ->
            hPutStrLn stderr "[Setup] wasm-tools strip failed; continuing"

-- | Symlink the generated static assets into @frontend/data/static@.
linkStaticAssets :: HostLayout -> IO ()
linkStaticAssets layout = do
  createDirectoryIfMissing True (frontendDataDir layout)
  symlinkRelative (staticDataDir layout) (frontendDataDir layout </> "static")

-- | Symlink one assembled frontend bundle and the static assets into
-- @frontend/data/@.
linkFrontendAssets :: HostLayout -> FilePath -> IO ()
linkFrontendAssets layout jsexeDir = do
  createDirectoryIfMissing True (frontendDataDir layout)
  symlinkRelative jsexeDir (frontendDataDir layout </> "frontend.jsexe")
  symlinkRelative (staticDataDir layout) (frontendDataDir layout </> "static")

-- | Run one complete frontend preparation: cross-build, assembly, and data
-- links.
prepareFrontend :: HostLayout -> FrontendTarget -> Optimisation -> IO ()
prepareFrontend layout target opt = do
  clearHostBackendEnv
  buildFrontend layout target opt
  jsexeDir <- assembleFrontend layout target opt
  linkFrontendAssets layout jsexeDir

-- | Symlink frontend assets into @backend/data/@.
linkBackend :: HostLayout -> IO ()
linkBackend layout = do
  createDirectoryIfMissing True (backendDataDir layout)
  symlinkRelative
    (frontendDataDir layout </> "frontend.jsexe")
    (backendDataDir layout </> "frontend.jsexe")
  symlinkRelative
    (frontendDataDir layout </> "static")
    (backendDataDir layout </> "static")

-- | Execute a complete host plan in order: static generation, then each
-- frontend cross-build and assembly, then data symlinks.
runHostPlan :: HostLayout -> HostPlan -> IO ()
runHostPlan layout plan = do
  clearHostBackendEnv
  when (hostPlanStatic plan) $ prepareStatic layout

  frontendOutputs <-
    forM (hostPlanFrontends plan) $ \(target, opt) -> do
      buildFrontend layout target opt
      assembleFrontend layout target opt

  when (hostPlanStatic plan && null frontendOutputs) $
    linkStaticAssets layout
  forM_ frontendOutputs $ linkFrontendAssets layout
  when (hostPlanLinkBackend plan) $ linkBackend layout

-- | Find one tool of the first wasm32 toolchain on PATH. For each prefix the
-- @\<prefix\>@ wrapper comes first, which takes the tool name as its first
-- argument, and @\<prefix\>-\<tool\>@ names the tool itself.
findWasmTool :: String -> [String] -> IO (String, [String] -> [String])
findWasmTool tool = \case
  [] ->
    fail $
      "[Setup] No wasm32 "
        <> tool
        <> " found on PATH. Tried the prefixes "
        <> unwords wasmTargetPrefixes
        <> ". Are you in a nix shell?"
  prefix : rest ->
    findExecutable prefix >>= \case
      Just _ -> pure (prefix, (tool :))
      Nothing -> do
        let direct = prefix <> "-" <> tool
        findExecutable direct >>= \case
          Just _ -> pure (direct, id)
          Nothing -> findWasmTool tool rest

-- | The cross cabal of whichever wasm32 toolchain is on PATH.
findWasmCabal :: IO (String, [String] -> [String])
findWasmCabal = findWasmTool "cabal" wasmTargetPrefixes

-- | Get the GHC libdir for the wasm32 cross-compiler (contains post-link.mjs).
getWasmGhcLibdir :: IO FilePath
getWasmGhcLibdir = do
  (wasmGhc, mkArgs) <- findWasmTool "ghc" wasmTargetPrefixes
  raw <- readCreateProcess (proc wasmGhc (mkArgs ["--print-libdir"])) ""
  pure (strip raw)

-- | The target prefixes a wasm32 toolchain names its tools with:
--
-- - @wasm32-unknown-wasip1@: haskell.nix's own compiler
-- - @wasm32-unknown-wasi@: the nixpkgs driver's compiler
-- - @wasm32-wasi@: a ghc-wasm-meta bindist
wasmTargetPrefixes :: [String]
wasmTargetPrefixes = ["wasm32-unknown-wasip1", "wasm32-unknown-wasi", "wasm32-wasi"]

-- | Find the GHCJS cross cabal on PATH.
findGhcjsCabal :: IO (String, [String] -> [String])
findGhcjsCabal = do
  wrapper <- findExecutable "javascript-unknown-ghcjs"
  case wrapper of
    Just _ -> pure ("javascript-unknown-ghcjs", ("cabal" :))
    Nothing -> do
      direct <- findExecutable "javascript-unknown-ghcjs-cabal"
      case direct of
        Just _ -> pure ("javascript-unknown-ghcjs-cabal", id)
        Nothing -> fail "[Setup] Neither javascript-unknown-ghcjs nor javascript-unknown-ghcjs-cabal found on PATH. Are you in a nix shell?"
