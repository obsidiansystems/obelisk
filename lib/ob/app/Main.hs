{-# LANGUAGE ApplicativeDo #-}

module Main (main) where

import Ob.Dev (Config (..))
import Ob.Dev.TUI (tui)
import Options.Applicative

parserInfo :: ParserInfo Config
parserInfo =
  info (parser <**> helper) $
    fullDesc
      <> progDesc "Run Obelisk frontend and backend through REPL with updates on file changes."

parser :: Parser Config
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
  pure Config {..}

main :: IO ()
main = tui =<< execParser parserInfo
