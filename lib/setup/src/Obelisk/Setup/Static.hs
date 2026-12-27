-- | Static manifest Setup.hs hook. On the host it delegates static generation,
-- manifest generation, and data linking to "Obelisk.Setup.Host". A prepared
-- Sandstone install builder leaves generation to the host phase.
-- The separate Simple package compiles the generated module.
module Obelisk.Setup.Static (main) where

import Control.Monad (unless)
import Distribution.Simple
import Obelisk.Setup.Host
  ( HostPlan (..)
  , defaultHostLayout
  , hostPrepared
  , runHostPlan
  )

import Obelisk.Setup.Utils (findProjectRoot)

main :: IO ()
main =
  defaultMainWithHooks
    simpleUserHooks
      { preBuild = \args flags -> do
          prepared <- hostPrepared
          unless prepared $ do
            projectRoot <- findProjectRoot
            runHostPlan
              (defaultHostLayout projectRoot)
              HostPlan
                { hostPlanStatic = True
                , hostPlanFrontends = []
                , hostPlanLinkBackend = True
                }
          preBuild simpleUserHooks args flags
      }
