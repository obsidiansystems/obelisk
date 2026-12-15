{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | How an app run from a GHCi session tells the program driving that session
-- (e.g. @ob@) how it's doing.
--
-- A repl has no way to hand back a value or run a callback in the process that
-- started it, so the session's own stdout is the only channel: a report is a
-- line of it, starting with a marker that the caller chooses (and watches
-- for), so that this module needn't know anything about who's watching:
--
-- > <marker> ready <details...>
-- > <marker> failed <the exception, as a Haskell string literal>
--
-- GHCi does report an exception from a statement it evaluates, but only as
-- text meant for people, which a program printing the same text could imitate.
-- Were GHCi to report it in a structured form, as @-fdiagnostics-as-json@ does
-- for compile-time diagnostics, the failure half of this would be unnecessary.
module Obelisk.Ghci
  ( Report (..)
  , report
  , reportFailure
  , reportReturn
  ) where

import Control.Exception
import Data.Text (Text)
import Data.Text qualified as T
import System.IO (hFlush, stdout)

data Report
  = -- | Up and running, with any details the watcher needs, e.g. a port.
    Report_Ready [Text]
  | Report_Failed Text

-- | Print a report, under the given marker.
report :: Text -> Report -> IO ()
report marker r = do
  putStrLn . T.unpack . T.unwords $
    marker : case r of
      Report_Ready details -> "ready" : details
      Report_Failed e -> ["failed", T.pack (show (T.unpack e))]
  hFlush stdout

-- | Run an action, reporting the exception should it throw one, in which case
-- it then returns normally: the report is all a watcher needs. An asynchronous
-- exception, such as GHCi's interrupt before a reload, is neither reported nor
-- caught.
reportFailure :: Text -> IO () -> IO ()
reportFailure marker act =
  act `catch` \(e :: SomeException) -> case fromException e of
    Just (_ :: SomeAsyncException) -> throwIO e
    Nothing -> report marker . Report_Failed . T.pack $ displayException e

-- | Like 'reportFailure', and also report readiness if the action returns.
reportReturn :: Text -> IO () -> IO ()
reportReturn marker act = reportFailure marker $ act >> report marker (Report_Ready [])
