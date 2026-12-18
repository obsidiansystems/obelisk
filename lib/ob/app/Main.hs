{-# LANGUAGE ApplicativeDo #-}

module Main (main) where

import Ob.Dev (Config (..))
import Ob.Dev.TUI (tui)
import Ob.Dev.Web (WebConfig (..), web)
import Options.Applicative

parserInfo :: ParserInfo (Config, Maybe WebConfig)
parserInfo =
  info (parser <**> helper) $
    fullDesc
      <> progDesc "Run Obelisk frontend and backend through REPL with updates on file changes."

parser :: Parser (Config, Maybe WebConfig)
parser = do
  backendPort <-
    optional . option auto $
      mconcat
        [ long "backend-port"
        , metavar "PORT"
        ]
  frontendPort <-
    optional . option auto $
      mconcat
        [ long "frontend-port"
        , metavar "PORT"
        ]
  webConfig <-
    optional $
      flag' () (long "web" <> help "Show the UI in a web page rather than the terminal")
        *> do
          port <-
            option auto $
              mconcat
                [ long "web-port"
                , metavar "PORT"
                , value 0
                , help "Where to serve the page (default: any free port)"
                ]
          assets <-
            strOption $
              mconcat
                [ long "web-assets"
                , metavar "DIR"
                , value "dist-wasm/ob-web-frontend.jsexe"
                , showDefault
                , help "The page's compiled frontend, as deps/obelisk/lib/ob/web/build-frontend assembles it"
                ]
          pure WebConfig {..}
  pure (Config {..}, webConfig)

main :: IO ()
main = do
  (cfg, webConfig) <- execParser parserInfo
  maybe tui (flip web) webConfig cfg
