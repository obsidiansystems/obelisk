{-# LANGUAGE ScopedTypeVariables #-}

module Main (main) where

import Control.Monad (unless)
import Data.ByteString.Char8 qualified as BS8
import Data.List (intercalate, isInfixOf)
import Distribution.Client.InstallPlan qualified as InstallPlan
import Distribution.Client.ProjectBuilding.BuildBackend (BuildUnitsRequest (..))
import Distribution.Client.ProjectPlanning.Types
  ( ElaboratedComponent (..)
  , ElaboratedConfiguredPackage (..)
  , ElaboratedPackage (..)
  , ElaboratedPackageOrComponent (..)
  )
import Distribution.Compat.Graph qualified as Graph
import Distribution.Compiler (AbiTag (NoAbiTag), buildCompilerId, unknownCompilerInfo)
import Distribution.Package (PackageId, mkLegacyUnitId, mkPackageName)
import Distribution.PackageDescription (GenericPackageDescription)
import Distribution.PackageDescription.Parsec (parseGenericPackageDescriptionMaybe)
import Distribution.Simple.Compiler (OptimisationLevel (..))
import Distribution.Solver.Types.ComponentDeps qualified as CD
import Distribution.Solver.Types.ComponentPlan (ComponentPlan, PlanNodeKey (..), componentPlan)
import Distribution.Solver.Types.OptionalStanza (optStanzaSetFromList)
import Distribution.Solver.Types.ResolverPackage (ResolverPackage (..))
import Distribution.Solver.Types.Settings (IndependentGoals (..))
import Distribution.Solver.Types.SolverId (SolverId (..))
import Distribution.Solver.Types.SolverPackage (SolverPackage (..))
import Distribution.Solver.Types.SourcePackage (SourcePackage (..))
import Distribution.System (buildPlatform)
import Distribution.Types.ComponentName (ComponentName (..))
import Distribution.Types.LibraryName (LibraryName (..))
import Distribution.Types.LocalBuildConfig (BuildOptions (..))
import Distribution.Types.PackageId (PackageIdentifier (..))
import Distribution.Version (mkVersion)
import System.Exit (exitFailure)

import Obelisk.Sandstone.HostProxy
  ( FrontendTarget (..)
  , HostPlan (..)
  , hostPlanArguments
  , hostPlanForRequest
  , hostPlanHasWork
  , hostToolEnvironment
  )

main :: IO ()
main = do
  testCommonSelectsNoHostWork
  testHostToolEnvironmentMarksPreparation
  testStaticComponentSelection
  testWasmBackendSelection
  testJsUsesResolvedFrontendOptimization
  testConflictingFrontendsRejected
  testRootClosurePrunesOtherPackages
  testNonLocalPackagesIgnored
  testMissingRootRejected
  putStrLn "plan-selection: all tests passed"

testCommonSelectsNoHostWork :: IO ()
testCommonSelectsNoHostWork = do
  let commonPacket = simplePacket "common" []
      common = packageId "common"
      request =
        requestFor
          [commonPacket]
          [mkUnit commonPacket True NormalOptimisation]
          [componentKey common]
  assertEqual
    "common selects no host work"
    (Right (HostPlan False Nothing False))
    (hostPlanForRequest request)
  let plan = HostPlan False Nothing False
  assertEqual "empty plan has no work" False (hostPlanHasWork plan)
  assertEqual
    "empty plan arguments"
    ["prepare", "--project-root", "/project"]
    (hostPlanArguments "/project" plan)
  assertEqual
    "normal optimization maps to 1"
    ["prepare", "--project-root", "/project", "--frontend", "wasm", "--optimization", "1"]
    (hostPlanArguments "/project" (HostPlan False (Just (FrontendWasm, NormalOptimisation)) False))

testHostToolEnvironmentMarksPreparation :: IO ()
testHostToolEnvironmentMarksPreparation =
  assertEqual
    "host preparation clears backend variables and replaces the recursion marker"
    [ ("PATH", "/bin")
    , ("KEEP", "value")
    , ("OBELISK_SANDSTONE_HOST_PREPARING", "1")
    ]
    ( hostToolEnvironment
        [ ("PATH", "/bin")
        , ("CABAL_BUILD_BACKEND", "/proxy")
        , ("CABAL_SANDSTONE_PROJECT_DERIVATION_FILE", "/plan")
        , ("OBELISK_SANDSTONE_HOST_PREPARING", "stale")
        , ("KEEP", "value")
        ]
    )

testStaticComponentSelection :: IO ()
testStaticComponentSelection = do
  let static = simplePacket "obelisk-generated-static" []
      request =
        requestFor
          [static]
          [mkUnit static True NoOptimisation]
          [componentKey (packageId "obelisk-generated-static")]
  assertEqual
    "simple static package selected through its component node"
    (Right (HostPlan True Nothing False))
    (hostPlanForRequest request)

testWasmBackendSelection :: IO ()
testWasmBackendSelection = do
  let staticCustom = customPacket "obelisk-generated-static-custom" []
      wasm = customPacket "frontend-wasm" [dependency "obelisk-generated-static-custom"]
      backend = customPacket "backend" [dependency "frontend-wasm"]
      fixtures = [staticCustom, wasm, backend]
      request =
        requestFor
          fixtures
          [ mkUnit staticCustom True NormalOptimisation
          , mkUnit wasm True NoOptimisation
          , mkUnit backend True NormalOptimisation
          ]
          [wholeKey (packageId "backend")]
      expected = HostPlan True (Just (FrontendWasm, NoOptimisation)) True
  assertEqual "wasm backend plan" (Right expected) (hostPlanForRequest request)
  assertEqual "wasm backend has work" True (hostPlanHasWork expected)
  assertEqual
    "wasm backend prepare arguments"
    [ "prepare"
    , "--project-root"
    , "/project"
    , "--static"
    , "--frontend"
    , "wasm"
    , "--optimization"
    , "0"
    , "--link-backend"
    ]
    (hostPlanArguments "/project" expected)

testJsUsesResolvedFrontendOptimization :: IO ()
testJsUsesResolvedFrontendOptimization = do
  let staticCustom = customPacket "obelisk-generated-static-custom" []
      js = customPacket "frontend-js" [dependency "obelisk-generated-static-custom"]
      backend = customPacket "backend" [dependency "frontend-js"]
      fixtures = [staticCustom, js, backend]
      request =
        requestFor
          fixtures
          [ mkUnit staticCustom True NoOptimisation
          , mkUnit js True MaximumOptimisation
          , mkUnit backend True NormalOptimisation
          ]
          [wholeKey (packageId "backend")]
      expected = HostPlan True (Just (FrontendJs, MaximumOptimisation)) True
  assertEqual "js frontend uses its own resolved optimization" (Right expected) (hostPlanForRequest request)
  assertEqual
    "js prepare arguments"
    [ "prepare"
    , "--project-root"
    , "/project"
    , "--static"
    , "--frontend"
    , "js"
    , "--optimization"
    , "2"
    , "--link-backend"
    ]
    (hostPlanArguments "/project" expected)

testConflictingFrontendsRejected :: IO ()
testConflictingFrontendsRejected = do
  let wasm = customPacket "frontend-wasm" []
      js = customPacket "frontend-js" []
      request =
        requestFor
          [wasm, js]
          [ mkUnit wasm True NormalOptimisation
          , mkUnit js True NormalOptimisation
          ]
          [wholeKey (packageId "frontend-wasm"), wholeKey (packageId "frontend-js")]
  assertLeft
    "both frontends are rejected"
    ( \message ->
        "conflicting frontend targets" `isInfixOf` message
          && "frontend-wasm" `isInfixOf` message
          && "frontend-js" `isInfixOf` message
    )
    (hostPlanForRequest request)

testRootClosurePrunesOtherPackages :: IO ()
testRootClosurePrunesOtherPackages = do
  let staticCustom = customPacket "obelisk-generated-static-custom" []
      wasm = customPacket "frontend-wasm" [dependency "obelisk-generated-static-custom"]
      backend = customPacket "backend" [dependency "frontend-wasm"]
      -- This package is present in the plan but is not reachable from the
      -- request root.
      js = customPacket "frontend-js" []
      fixtures = [staticCustom, wasm, backend, js]
      request =
        requestFor
          fixtures
          [ mkUnit staticCustom True NormalOptimisation
          , mkUnit wasm True NoOptimisation
          , mkUnit backend True NormalOptimisation
          , mkUnit js True MaximumOptimisation
          ]
          [wholeKey (packageId "backend")]
      expected = HostPlan True (Just (FrontendWasm, NoOptimisation)) True
  assertEqual
    "root closure excludes an unrelated js node"
    (Right expected)
    (hostPlanForRequest request)

testNonLocalPackagesIgnored :: IO ()
testNonLocalPackagesIgnored = do
  let staticCustom = customPacket "obelisk-generated-static-custom" []
      wasm = customPacket "frontend-wasm" [dependency "obelisk-generated-static-custom"]
      backend = customPacket "backend" [dependency "frontend-wasm"]
      fixtures = [staticCustom, wasm, backend]
      request =
        requestFor
          fixtures
          [ mkUnit staticCustom False NormalOptimisation
          , mkUnit wasm False NormalOptimisation
          , mkUnit backend False NormalOptimisation
          ]
          [wholeKey (packageId "backend")]
  assertEqual
    "non-local packages do not trigger host preparation"
    (Right (HostPlan False Nothing False))
    (hostPlanForRequest request)

testMissingRootRejected :: IO ()
testMissingRootRejected = do
  let common = simplePacket "common" []
      other = packageId "other"
      request =
        requestFor
          [common]
          [mkUnit common True NormalOptimisation]
          [componentKey other]
  assertLeft
    "missing root is rejected"
    ("root node" `isInfixOf`)
    (hostPlanForRequest request)

-- Fixtures

data Packet = Packet
  { packetName :: String
  , packetCustom :: Bool
  , packetDependencies :: [String]
  }

simplePacket, customPacket :: String -> [String] -> Packet
simplePacket name dependencies = Packet name False dependencies
customPacket name dependencies = Packet name True dependencies

dependency :: String -> String
dependency = id

cabalText :: Packet -> String
cabalText packet =
  unlines $
    [ "cabal-version: 3.0"
    , "name: " ++ packetName packet
    , "version: 1"
    ]
      ++ ( if packetCustom packet
             then ["build-type: Custom", "custom-setup", "  setup-depends: base"]
             else []
         )
      ++ ["library", "  default-language: Haskell2010"]
      ++ ( if null (packetDependencies packet)
             then []
             else ["  build-depends: " ++ intercalate ", " (packetDependencies packet)]
         )

solverPacket :: Packet -> ResolverPackage ()
solverPacket packet =
  Configured
    SolverPackage
      { solverPkgSource =
          SourcePackage
            { srcpkgPackageId = packageId (packetName packet)
            , srcpkgDescription = description
            , srcpkgSource = ()
            , srcpkgDescrOverride = Nothing
            }
      , solverPkgFlags = mempty
      , solverPkgStanzas = optStanzaSetFromList []
      , solverPkgLibDeps =
          CD.fromList
            [ (CD.ComponentLib, [PlannedId (packageId dependencyName)])
            | dependencyName <- packetDependencies packet
            ]
      , solverPkgExeDeps = mempty
      }
  where
    description :: GenericPackageDescription
    description =
      maybe
        (error ("cannot parse fixture cabal file for " ++ packetName packet))
        id
        (parseGenericPackageDescriptionMaybe (BS8.pack (cabalText packet)))

componentPlanFor :: [Packet] -> ComponentPlan
componentPlanFor packets =
  either
    (\problems -> error ("componentPlan failed for test fixtures: " ++ show problems))
    id
    (componentPlan True False buildPlatform compiler (map solverPacket packets))
  where
    compiler = unknownCompilerInfo buildCompilerId NoAbiTag

requestFor
  :: [Packet]
  -> [ElaboratedConfiguredPackage]
  -> [PlanNodeKey]
  -> BuildUnitsRequest
requestFor packets units roots =
  BuildUnitsRequest
    { buildUnitsComponentPlan = componentPlanFor packets
    , buildUnitsRootNodes = roots
    , buildUnitsPlan =
        InstallPlan.new
          (IndependentGoals False)
          (Graph.fromDistinctList (map InstallPlan.Configured units))
    , buildUnitsSharedConfig = undefined
    , buildUnitsResultLink = undefined
    }

packageId :: String -> PackageId
packageId name = PackageIdentifier (mkPackageName name) (mkVersion [1])

wholeKey :: PackageId -> PlanNodeKey
wholeKey package = PlanNodeKey (PlannedId package) Nothing

componentKey :: PackageId -> PlanNodeKey
componentKey package = PlanNodeKey (PlannedId package) (Just (CLibName LMainLibName))

mkUnit :: Packet -> Bool -> OptimisationLevel -> ElaboratedConfiguredPackage
mkUnit packet local optimisation =
  ElaboratedConfiguredPackage
    { elabUnitId = mkLegacyUnitId (packageId (packetName packet))
    , elabComponentId = undefined
    , elabInstantiatedWith = undefined
    , elabLinkedInstantiatedWith = undefined
    , elabIsCanonical = True
    , elabPkgSourceId = packageId (packetName packet)
    , elabModuleShape = undefined
    , elabFlagAssignment = undefined
    , elabFlagDefaults = undefined
    , elabPkgDescription = undefined
    , elabGPkgDescriptionHash = undefined
    , elabPkgSourceLocation = undefined
    , elabPkgSourceHash = undefined
    , elabLocalToProject = local
    , elabBuildStyle = undefined
    , elabEnabledSpec = undefined
    , elabStanzasAvailable = undefined
    , elabStanzasRequested = undefined
    , elabPackageDbs = undefined
    , elabPkgDescriptionOverride = undefined
    , elabBuildOptions = mkBuildOptions optimisation
    , elabDumpBuildInfo = undefined
    , elabProgramPaths = undefined
    , elabProgramArgs = undefined
    , elabProgramPathExtra = undefined
    , elabConfiguredProgramsHash = undefined
    , elabConfigureScriptArgs = undefined
    , elabExtraLibDirs = undefined
    , elabExtraLibDirsStatic = undefined
    , elabExtraFrameworkDirs = undefined
    , elabExtraIncludeDirs = undefined
    , elabProgPrefix = undefined
    , elabProgSuffix = undefined
    , elabHaddockHoogle = undefined
    , elabHaddockHtml = undefined
    , elabHaddockHtmlLocation = undefined
    , elabHaddockForeignLibs = undefined
    , elabHaddockForHackage = undefined
    , elabHaddockExecutables = undefined
    , elabHaddockTestSuites = undefined
    , elabHaddockBenchmarks = undefined
    , elabHaddockInternal = undefined
    , elabHaddockCss = undefined
    , elabHaddockLinkedSource = undefined
    , elabHaddockQuickJump = undefined
    , elabHaddockHscolourCss = undefined
    , elabHaddockContents = undefined
    , elabHaddockIndex = undefined
    , elabHaddockBaseUrl = undefined
    , elabHaddockResourcesDir = undefined
    , elabHaddockOutputDir = undefined
    , elabHaddockUseUnicode = undefined
    , elabTestMachineLog = undefined
    , elabTestHumanLog = undefined
    , elabTestShowDetails = undefined
    , elabTestKeepTix = undefined
    , elabTestWrapper = undefined
    , elabTestFailWhenNoTestSuites = undefined
    , elabTestTestOptions = undefined
    , elabBenchmarkOptions = undefined
    , elabSetupScriptStyle = undefined
    , elabSetupScriptCliVersion = undefined
    , elabConfigureTargets = undefined
    , elabBuildTargets = undefined
    , elabTestTargets = undefined
    , elabBenchTargets = undefined
    , elabReplTarget = undefined
    , elabHaddockTargets = undefined
    , elabBuildHaddocks = undefined
    , elabPkgOrComp =
        if packetCustom packet
          then
            ElabPackage
              ElaboratedPackage
                { pkgInstalledId = undefined
                , pkgLibDependencies = mempty
                , pkgDependsOnSelfLib = undefined
                , pkgExeDependencies = mempty
                , pkgExeDependencyPaths = undefined
                , pkgPkgConfigDependencies = undefined
                , pkgStanzasEnabled = undefined
                , pkgWhyNotPerComponent = undefined
                }
          else
            ElabComponent
              ElaboratedComponent
                { compSolverName = undefined
                , compComponentName = Just (CLibName LMainLibName)
                , compLibDependencies = undefined
                , compLinkedLibDependencies = undefined
                , compExeDependencies = []
                , compPkgConfigDependencies = undefined
                , compExeDependencyPaths = undefined
                , compOrderLibDependencies = []
                }
    }

mkBuildOptions :: OptimisationLevel -> BuildOptions
mkBuildOptions optimisation =
  BuildOptions
    { withVanillaLib = undefined
    , withProfLib = undefined
    , withProfLibShared = undefined
    , withSharedLib = undefined
    , withStaticLib = undefined
    , withBytecodeLib = undefined
    , withDynExe = undefined
    , withFullyStaticExe = undefined
    , withProfExe = undefined
    , withProfLibDetail = undefined
    , withProfExeDetail = undefined
    , withOptimization = optimisation
    , withDebugInfo = undefined
    , withGHCiLib = undefined
    , splitSections = undefined
    , splitObjs = undefined
    , stripExes = undefined
    , stripLibs = undefined
    , exeCoverage = undefined
    , libCoverage = undefined
    , relocatable = undefined
    , programPrefix = undefined
    , programSuffix = undefined
    }

assertEqual :: (Eq a, Show a) => String -> a -> a -> IO ()
assertEqual label expected actual =
  unless (expected == actual) $ do
    putStrLn ("FAIL: " ++ label)
    putStrLn ("  expected: " ++ show expected)
    putStrLn ("  actual:   " ++ show actual)
    exitFailure

assertLeft :: String -> (String -> Bool) -> Either String a -> IO ()
assertLeft label predicate = \case
  Left message
    | predicate message -> pure ()
    | otherwise -> do
        putStrLn ("FAIL: " ++ label)
        putStrLn ("  unexpected error: " ++ message)
        exitFailure
  Right _ -> do
    putStrLn ("FAIL: " ++ label)
    putStrLn "  expected Left, got Right"
    exitFailure
