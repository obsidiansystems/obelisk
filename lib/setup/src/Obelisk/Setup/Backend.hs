-- | Backend Setup.hs hook for projects that still build @backend@ as a custom
-- package. Symlinks frontend assets into @backend\/data\/@ before build. In a
-- prepare-native Sandstone install builder it omits that host work and
-- compiles normally.
module Obelisk.Setup.Backend (main) where

import Control.Monad (unless)
import Distribution.Simple
import Obelisk.Setup.Host (defaultHostLayout, hostPrepared, linkBackend)
import Obelisk.Setup.Utils (findProjectRoot)

main :: IO ()
main =
  defaultMainWithHooks
    simpleUserHooks
      { preBuild = \args flags -> do
          prepared <- hostPrepared
          unless prepared $ do
            projectRoot <- findProjectRoot
            linkBackend (defaultHostLayout projectRoot)
          preBuild simpleUserHooks args flags
      }
