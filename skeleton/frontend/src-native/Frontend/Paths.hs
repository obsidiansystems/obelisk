{-# LANGUAGE CPP #-}
{-# LANGUAGE TemplateHaskell #-}

module Frontend.Paths where

import Data.FileEmbed ()



#ifdef NOT_REPL

import Paths_frontend qualified
import System.IO.Unsafe

{-# NOINLINE dataDir #-}
dataDir :: FilePath
dataDir = unsafePerformIO Paths_frontend.getDataDir

#else

import Data.FileEmbed

dataDir :: FilePath
dataDir = $(makeRelativeToProject "data" >>= strToExp)

#endif
