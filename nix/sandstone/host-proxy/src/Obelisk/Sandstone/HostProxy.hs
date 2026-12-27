{-# LANGUAGE ScopedTypeVariables #-}

-- | This module implements the proxy that @CABAL_BUILD_BACKEND@ names for
-- native Sandstone builds.
--
-- It forwards every build backend subcommand except @build-units@ unchanged.
-- For @build-units@, it decodes cabal's 'BuildUnitsRequest' to find the local
-- packages that the pruned plan selects. It runs the shared @obelisk-host
-- prepare@ tool on the host before Sandstone stages sources, then forwards the
-- original request bytes to the real Sandstone backend.
module Obelisk.Sandstone.HostProxy
  ( FrontendTarget (..)
  , HostPlan (..)
  , hostPlanForRequest
  , hostPlanHasWork
  , hostPlanArguments
  , optimisationArgument
  , hostToolEnvironment
  , runProxy
  ) where

import Control.Exception (IOException, try)
import Control.Monad (when)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.List (nub)
import Data.Maybe (mapMaybe)
import Data.Set qualified as Set
import Distribution.Client.InstallPlan qualified as InstallPlan
import Distribution.Client.ProjectBuilding.BuildBackend (BuildUnitsRequest (..))
import Distribution.Client.ProjectPlanning.Types
  ( ElaboratedComponent (..)
  , ElaboratedConfiguredPackage (..)
  , ElaboratedPackageOrComponent (..)
  )
import Distribution.Compat.Graph qualified as Graph
import Distribution.Package (PackageId, PackageName, mkPackageName, packageName)
import Distribution.Simple.Compiler (OptimisationLevel (..))
import Distribution.Solver.Types.ComponentPlan
  ( ComponentPlanNode (..)
  , PlannedComponent (..)
  , PlannedInstantiation (..)
  , PlannedPackage (..)
  )
import Distribution.Solver.Types.SolverId (SolverId (..))
import Distribution.Types.Component (componentName)
import Distribution.Types.ComponentName (ComponentName)
import Distribution.Types.LocalBuildConfig (BuildOptions (..))
import Distribution.Utils.Structured (structuredDecodeOrFailIO)
import System.Directory (getCurrentDirectory)
import System.Environment (getArgs, getEnvironment, lookupEnv)
import System.Exit (ExitCode (..), exitWith)
import System.IO (hClose, hPutStrLn, stderr)
import System.Process
  ( CreateProcess (..)
  , StdStream (..)
  , proc
  , withCreateProcess
  , waitForProcess
  )

-- | This type names the cross frontend that the build plan selects.
data FrontendTarget
  = FrontendWasm
  | FrontendJs
  deriving (Eq, Ord, Show)

-- | This type holds the host work that a build-units request needs, derived
-- from the plan.
data HostPlan = HostPlan
  { hostPlanStatic :: Bool
  , hostPlanFrontend :: Maybe (FrontendTarget, OptimisationLevel)
  , hostPlanLinkBackend :: Bool
  }
  deriving (Eq, Show)

hostPlanHasWork :: HostPlan -> Bool
hostPlanHasWork plan =
  hostPlanStatic plan
    || maybe False (const True) (hostPlanFrontend plan)
    || hostPlanLinkBackend plan

-- | Return the exact arguments for @obelisk-host prepare@.
hostPlanArguments :: FilePath -> HostPlan -> [String]
hostPlanArguments projectRoot plan =
  [ "prepare"
  , "--project-root"
  , projectRoot
  ]
    ++ ["--static" | hostPlanStatic plan]
    ++ [ arg
       | Just (target, optimisation) <- [hostPlanFrontend plan]
       , arg <-
           [ "--frontend"
           , frontendTargetName target
           , "--optimization"
           , optimisationArgument optimisation
           ]
       ]
    ++ ["--link-backend" | hostPlanLinkBackend plan]

optimisationArgument :: OptimisationLevel -> String
optimisationArgument = \case
  NoOptimisation -> "0"
  NormalOptimisation -> "1"
  MaximumOptimisation -> "2"

frontendTargetName :: FrontendTarget -> String
frontendTargetName FrontendWasm = "wasm"
frontendTargetName FrontendJs = "js"

staticPackages :: [PackageName]
staticPackages =
  [ mkPackageName "obelisk-generated-static"
  , mkPackageName "obelisk-generated-static-custom"
  ]

frontendWasmPackage, frontendJsPackage, backendPackage :: PackageName
frontendWasmPackage = mkPackageName "frontend-wasm"
frontendJsPackage = mkPackageName "frontend-js"
backendPackage = mkPackageName "backend"

-- | Derive the host preparation plan from the request's pruned component
-- graph, root closure, and local source packages.
hostPlanForRequest :: BuildUnitsRequest -> Either String HostPlan
hostPlanForRequest request@BuildUnitsRequest{buildUnitsComponentPlan = componentPlan, buildUnitsRootNodes = rootNodes} = do
  nodes <-
    maybe
      (Left "a root node of the request is not in its component plan")
      Right
      (Graph.closure componentPlan rootNodes)
  let neededKeys =
        Set.fromList
          ( mapMaybe plannedCanonicalKey nodes
          )
  selected <- selectedLocalUnits neededKeys request
  let names = Set.fromList (map (packageName . elabPkgSourceId) selected)
      hasName name = Set.member name names
      wasmUnits = filter (isPackage frontendWasmPackage) selected
      jsUnits = filter (isPackage frontendJsPackage) selected
      needWasm = not (null wasmUnits)
      needJs = not (null jsUnits)
  when (needWasm && needJs) $
    Left
      ( "conflicting frontend targets: the build plan selects both "
          ++ show frontendWasmPackage
          ++ " and "
          ++ show frontendJsPackage
          ++ ". Both prepare the same frontend/data links, so they cannot run together. "
          ++ "Select one frontend with -f wasm or -f js, or use -f native."
      )
  frontend <-
    case (needWasm, needJs) of
      (True, False) -> Just <$> frontendPlan FrontendWasm frontendWasmPackage wasmUnits
      (False, True) -> Just <$> frontendPlan FrontendJs frontendJsPackage jsUnits
      _ -> Right Nothing
  Right
    HostPlan
      { hostPlanStatic = any hasName staticPackages
      , hostPlanFrontend = frontend
      , hostPlanLinkBackend = hasName backendPackage
      }
  where
    isPackage name unit = packageName (elabPkgSourceId unit) == name

    frontendPlan target name units = do
      let optimisations = nub [withOptimization (elabBuildOptions unit) | unit <- units]
      case optimisations of
        [optimisation] -> Right (target, optimisation)
        [] -> Left ("the build plan selects " ++ show name ++ " without an elaborated unit")
        _ ->
          Left
            ( "the build plan selects "
                ++ show name
                ++ " with conflicting optimisation levels: "
                ++ unwords (map optimisationArgument optimisations)
            )

-- | Map a component-plan node to the canonical key of the elaborated unit
-- it builds. Pre-existing nodes are not source packages.
plannedCanonicalKey :: ComponentPlanNode -> Maybe (PackageId, Maybe ComponentName)
plannedCanonicalKey = \case
  PlanPreExisting{} -> Nothing
  PlanComponent planned -> case plannedComponentPackage planned of
    PlannedId pid -> Just (pid, Just (componentName (plannedComponent planned)))
    PreExistingId{} -> Nothing
  PlanWholePackage planned -> case plannedPackageId planned of
    PlannedId pid -> Just (pid, Nothing)
    PreExistingId{} -> Nothing
  PlanInstantiation planned -> case plannedInstantiationPackage planned of
    PlannedId pid -> Just (pid, Just (plannedInstantiationComponent planned))
    PreExistingId{} -> Nothing

-- | Return the local source units that the root closure selects, in plan
-- order.
selectedLocalUnits
  :: Set.Set (PackageId, Maybe ComponentName)
  -> BuildUnitsRequest
  -> Either String [ElaboratedConfiguredPackage]
selectedLocalUnits neededKeys BuildUnitsRequest{buildUnitsPlan = installPlan} =
  Right
    [ unit
    | planUnit <- InstallPlan.toList installPlan
    , unit <- case planUnit of
        InstallPlan.Configured configured -> [configured]
        InstallPlan.Installed installed -> [installed]
        InstallPlan.PreExisting _ -> []
    , elabLocalToProject unit
    , Set.member (elabPkgSourceId unit, elaboratedComponentName unit) neededKeys
    ]

elaboratedComponentName :: ElaboratedConfiguredPackage -> Maybe ComponentName
elaboratedComponentName unit = case elabPkgOrComp unit of
  ElabPackage _ -> Nothing
  ElabComponent component -> compComponentName component

-- | Run the proxy. It interprets only @build-units@ and forwards all other
-- backend operations to @CABAL_SANDSTONE_REAL_BACKEND@ unchanged.
runProxy :: IO ()
runProxy = do
  arguments <- getArgs
  realBackend <- requireEnvironment "CABAL_SANDSTONE_REAL_BACKEND"
  case arguments of
    ["build-units"] -> runBuildUnits realBackend
    _ -> forwardProcess realBackend arguments Nothing

runBuildUnits :: FilePath -> IO ()
runBuildUnits realBackend = do
  hostTool <- requireEnvironment "OBELISK_HOST_TOOL"
  input <- BS.getContents
  let inputLazy = LBS.fromStrict input
  request <-
    structuredDecodeOrFailIO inputLazy >>= \case
      Left problem ->
        dieProxy
          ( "cannot decode cabal's build-units request. "
              ++ "Cabal and this proxy must use the same versions of cabal's types. "
              ++ "Decoder error: "
              ++ problem
          )
      Right decoded -> pure decoded
  plan <-
    either
      (\problem -> dieProxy ("cannot derive the host preparation plan: " ++ problem))
      pure
      (hostPlanForRequest request)
  when (hostPlanHasWork plan) $ runHostTool hostTool plan
  forwardProcess realBackend ["build-units"] (Just inputLazy)

-- | Build the environment for host preparation children. It removes the
-- Sandstone backend selection, the derivation-file mode, and any inherited
-- host preparation marker. It then sets
-- @OBELISK_SANDSTONE_HOST_PREPARING=1@ so a wrapped native cabal runs the raw
-- fork instead of this proxy again.
hostToolEnvironment :: [(String, String)] -> [(String, String)]
hostToolEnvironment environment =
  filter
    ( \(name, _) ->
        name
          `notElem` [ "CABAL_BUILD_BACKEND"
                    , "CABAL_SANDSTONE_PROJECT_DERIVATION_FILE"
                    , "OBELISK_SANDSTONE_HOST_PREPARING"
                    ]
    )
    environment
    ++ [("OBELISK_SANDSTONE_HOST_PREPARING", "1")]

runHostTool :: FilePath -> HostPlan -> IO ()
runHostTool hostTool plan = do
  projectRoot <- getCurrentDirectory
  environment <- getEnvironment
  let hostEnvironment = hostToolEnvironment environment
      process =
        (proc hostTool (hostPlanArguments projectRoot plan))
          { cwd = Just projectRoot
          , env = Just hostEnvironment
          , std_in = Inherit
          -- The host tool reports diagnostics on stderr. Redirect any
          -- accidental stdout there so it can never corrupt the structured
          -- answer that the real backend writes to our stdout.
          , std_out = UseHandle stderr
          , std_err = Inherit
          }
  result <- try $ withCreateProcess process $ \_ _ _ handle -> waitForProcess handle
  case result of
    Left (problem :: IOException) ->
      dieProxy ("cannot run host preparation tool " ++ show hostTool ++ ": " ++ show problem)
    Right ExitSuccess -> pure ()
    Right failure -> do
      hPutStrLn stderr $
        "[obelisk-sandstone-host] host preparation failed with " ++ show failure
      exitWith failure

forwardProcess :: FilePath -> [String] -> Maybe LBS.ByteString -> IO ()
forwardProcess realBackend arguments maybeInput = do
  let process =
        (proc realBackend arguments)
          { std_in = case maybeInput of
              Nothing -> Inherit
              Just _ -> CreatePipe
          , std_out = Inherit
          , std_err = Inherit
          }
  result <- try $
    withCreateProcess process $ \maybeStdin _ _ handle -> do
      case (maybeInput, maybeStdin) of
        (Nothing, _) -> pure ()
        (Just input, Just stdin) -> do
          LBS.hPut stdin input
          hClose stdin
        (Just _, Nothing) -> dieProxy "internal error: the backend stdin pipe was not created"
      waitForProcess handle
  case result of
    Left (problem :: IOException) ->
      dieProxy ("cannot run build backend " ++ show realBackend ++ ": " ++ show problem)
    Right exitCode -> exitWith exitCode

requireEnvironment :: String -> IO String
requireEnvironment name =
  lookupEnv name >>= \case
    Just value | not (null value) -> pure value
    _ -> dieProxy ("environment variable " ++ name ++ " is not set")

dieProxy :: String -> IO a
dieProxy message = do
  hPutStrLn stderr ("[obelisk-sandstone-host] " ++ message)
  exitWith (ExitFailure 1)
