module Main (main) where

import Data.List (stripPrefix)
import System.Directory (makeAbsolute)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import Obelisk.Setup.Host

data Options = Options
  { optionProjectRoot :: Maybe FilePath
  , optionStatic :: Bool
  , optionLinkBackend :: Bool
  , optionFrontends :: [(FrontendTarget, Optimisation)]
  , optionPendingFrontend :: Maybe FrontendTarget
  , optionPendingOptimisation :: Maybe Optimisation
  }

initialOptions :: Options
initialOptions =
  Options
    { optionProjectRoot = Nothing
    , optionStatic = False
    , optionLinkBackend = False
    , optionFrontends = []
    , optionPendingFrontend = Nothing
    , optionPendingOptimisation = Nothing
    }

usage :: String
usage =
  "Usage: obelisk-host prepare --project-root PATH [--static] "
    <> "[--frontend wasm|js --optimization 0|1|2] [--link-backend]"

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["--help"] -> putStrLn usage
    ["-h"] -> putStrLn usage
    _ -> case parseArgs args of
      Left err -> do
        hPutStrLn stderr err
        hPutStrLn stderr usage
        exitFailure
      Right (root, plan) -> do
        absoluteRoot <- makeAbsolute root
        runHostPlan (defaultHostLayout absoluteRoot) plan

parseArgs :: [String] -> Either String (FilePath, HostPlan)
parseArgs = \case
  "prepare" : rest -> parsePrepare initialOptions rest
  _ -> Left "obelisk-host: expected the prepare subcommand"

parsePrepare :: Options -> [String] -> Either String (FilePath, HostPlan)
parsePrepare options = \case
  [] -> finalize options
  "--static" : rest ->
    parsePrepare options {optionStatic = True} rest
  "--link-backend" : rest ->
    parsePrepare options {optionLinkBackend = True} rest
  "--project-root" : path : rest -> do
    options' <- setProjectRoot options path
    parsePrepare options' rest
  arg : rest
    | Just path <- stripPrefix "--project-root=" arg -> do
        options' <- setProjectRoot options path
        parsePrepare options' rest
  "--frontend" : targetArg : rest -> do
    target <- parseFrontend targetArg
    options' <- addFrontend options target
    parsePrepare options' rest
  arg : rest
    | Just targetArg <- stripPrefix "--frontend=" arg -> do
        target <- parseFrontend targetArg
        options' <- addFrontend options target
        parsePrepare options' rest
  "--optimization" : levelArg : rest -> do
    opt <- parseOptimisation levelArg
    options' <- addOptimisation options opt
    parsePrepare options' rest
  arg : rest
    | Just levelArg <- stripPrefix "--optimization=" arg -> do
        opt <- parseOptimisation levelArg
        options' <- addOptimisation options opt
        parsePrepare options' rest
  arg : _ ->
    Left $ "obelisk-host prepare: unknown or incomplete argument: " <> arg

finalize :: Options -> Either String (FilePath, HostPlan)
finalize options =
  case (optionProjectRoot options, optionPendingFrontend options, optionPendingOptimisation options) of
    (Nothing, _, _) ->
      Left "obelisk-host prepare: --project-root is required"
    (Just _, Just _, Nothing) ->
      Left "obelisk-host prepare: --frontend requires --optimization 0|1|2"
    (Just _, Nothing, Just _) ->
      Left "obelisk-host prepare: --optimization requires --frontend wasm|js"
    (Just _, Just _, Just _) ->
      Left "obelisk-host prepare: internal frontend option pairing error"
    (Just root, Nothing, Nothing) ->
      Right
        ( root
        , HostPlan
            { hostPlanStatic = optionStatic options
            , hostPlanFrontends = optionFrontends options
            , hostPlanLinkBackend = optionLinkBackend options
            }
        )

setProjectRoot :: Options -> FilePath -> Either String Options
setProjectRoot options path =
  case optionProjectRoot options of
    Nothing -> Right options {optionProjectRoot = Just path}
    Just _ -> Left "obelisk-host prepare: --project-root specified more than once"

addFrontend :: Options -> FrontendTarget -> Either String Options
addFrontend options target =
  case optionPendingFrontend options of
    Just _ ->
      Left "obelisk-host prepare: --frontend wasm|js requires --optimization 0|1|2 before another --frontend"
    Nothing ->
      case optionPendingOptimisation options of
        Just opt ->
          Right
            options
              { optionFrontends = optionFrontends options <> [(target, opt)]
              , optionPendingOptimisation = Nothing
              }
        Nothing -> Right options {optionPendingFrontend = Just target}

addOptimisation :: Options -> Optimisation -> Either String Options
addOptimisation options opt =
  case optionPendingOptimisation options of
    Just _ ->
      Left "obelisk-host prepare: --optimization 0|1|2 specified twice before --frontend wasm|js"
    Nothing ->
      case optionPendingFrontend options of
        Just target ->
          Right
            options
              { optionFrontends = optionFrontends options <> [(target, opt)]
              , optionPendingFrontend = Nothing
              }
        Nothing -> Right options {optionPendingOptimisation = Just opt}

parseFrontend :: String -> Either String FrontendTarget
parseFrontend = \case
  "wasm" -> Right FrontendWasm
  "js" -> Right FrontendJs
  other -> Left $ "obelisk-host prepare: invalid --frontend " <> show other <> " (expected wasm or js)"

parseOptimisation :: String -> Either String Optimisation
parseOptimisation = \case
  "0" -> Right OptNone
  "1" -> Right OptNormal
  "2" -> Right OptMax
  other -> Left $ "obelisk-host prepare: invalid --optimization " <> show other <> " (expected 0, 1, or 2)"
