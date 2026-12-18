{-# LANGUAGE CPP #-}

module Main (main) where

import Ob.Web.Frontend
import Ob.Web.Route
import Obelisk.Frontend
import Reflex.Dom

main :: IO ()
main = run $ runFrontend checkedFullRouteEncoder frontend

#if defined(wasm32_HOST_ARCH)
foreign export javascript "hs_start" main :: IO ()
#endif
