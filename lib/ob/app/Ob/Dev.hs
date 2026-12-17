-- | The core of @ob@'s development loop, independent of any user interface: a
-- GHCi session each for the frontend and the backend, reloaded as sources
-- change, interpreted into plain data that a UI can render.
module Ob.Dev
  ( Config (..)
  , Component (..)
  , Input (..)
  , Dev (..)
  , Session (..)
  , Status (..)
  , WaitingReason (..)
  , Transcript
  , Block (..)
  , Evaluation (..)
  , EvaluationLine (..)
  , dev
  , isBusy
  ) where

import Control.Concurrent
import Control.Monad
import Control.Monad.Fix
import Control.Monad.IO.Class
import Data.ByteString.Char8 qualified as Char8
import Data.Foldable
import Data.Functor
import Data.List
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NE
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe
import Data.Sequence (Seq)
import Data.Sequence qualified as Seq
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Network.Socket (PortNumber)
import Reflex
import Reflex.Network (networkHold)
import Reflex.Process.GHCi
import System.Environment
import System.Exit
import System.FilePath
import System.Process
import Text.Read (readMaybe)
import Web.Browser

data Config = Config
  { backendPort :: Maybe PortNumber
  , frontendPort :: Maybe PortNumber
  }

data Component = Frontend | Backend
  deriving (Bounded, Enum, Eq, Ord, Show)

-- | What the UI asks of the core.
data Input t = Input
  { reload :: Event t ()
  , quit :: Event t ()
  -- ^ The first asks the sessions to exit; a second kills them.
  , evaluate :: Event t Text
  -- ^ An expression, or any other line of GHCi input, for the frontend's session.
  }

data Dev t = Dev
  { frontend :: Session t
  , backend :: Session t
  , diagnostics :: Dynamic t (Map Diagnostic (Set Component))
  -- ^ Both sessions' diagnostics, with those they share (from the modules both
  -- load) merged, ordered errors first.
  , quitting :: Dynamic t Bool
  , evaluations :: Dynamic t (Map Int Evaluation)
  -- ^ Every one asked for, by command index (see 'Repl').
  , done :: Event t ()
  -- ^ Both sessions have exited.
  }

data Session t = Session
  { status :: Dynamic t Status
  , diagnostics :: Dynamic t Diagnostics
  , transcript :: Dynamic t Transcript
  }

data Status
  = -- | Not started yet, and why.
    Waiting WaitingReason
  | -- | Cabal is getting ready to start GHCi: its latest line of output.
    Starting (Maybe Text)
  | -- | (Re)loading modules, with the one being compiled. 'Nothing' until GHC first reports compiling one, so for the
    -- start of each reload, while it works out what has changed, and for all of one that recompiles nothing.
    -- (Startup in that state is 'Starting'.) Once there is one, it stays until the load finishes.
    Loading (Maybe Progress)
  | -- | The last load failed.
    Failed
  | -- | Starting the app.
    Running
  | -- | The app is up, and where, if it's somewhere in particular.
    Ready (Maybe Text)
  | -- | The app threw an exception.
    Crashed Text
  | Exited ExitCode
  deriving (Eq, Show)

data WaitingReason
  = WaitingBackendStart
  | WaitingBrowserBootGHCI
  | WaitingOpenBrowserFailed Text
  | WaitingFrontendAddress
  deriving (Eq, Show)

isBusy :: Status -> Bool
isBusy = \case
  Starting {}; Loading {}; Running {}; Waiting WaitingBrowserBootGHCI -> True
  Waiting {}; Failed {}; Ready {}; Crashed {}; Exited {} -> False

-- | The most recent commands' raw output, by command index (see 'Repl').
type Transcript = Map Int Block

data Block = Block
  { command :: Maybe Text
  -- ^ 'Nothing' for startup.
  , recent :: Seq (Stream, Text)
  -- ^ The most recent lines.
  , dropped :: Int
  -- ^ How many earlier lines aren't kept.
  }
  deriving (Eq, Show)

-- | An expression evaluated at the user's request, and what has come of it so far.
data Evaluation = Evaluation
  { expression :: Text
  , outputLines :: Seq EvaluationLine
  , finished :: Bool
  }
  deriving (Eq, Show)

data EvaluationLine
  = EvaluationOutput Stream Text
  | -- | Written as JSON, given @-fdiagnostics-as-json@, which isn't much use to read.
    EvaluationDiagnostic Diagnostic
  deriving (Eq, Show)

data Report
  = ReportReady [Text]
  | ReportFailed Text

-- | The inverse of "Obelisk.Ghci"'s 'Obelisk.Ghci.report', which lives in another package with its own copy of the
-- type, so nothing checks that the two agree: should they drift apart, this returns 'Nothing' for every report, and the
-- app's status stays at 'Running' forever. Change both together.
parseReport :: Text -> Maybe Report
parseReport l = do
  rest <- T.stripPrefix (reportMarker <> " ") l
  case T.words rest of
    "ready" : details -> Just $ ReportReady details
    "failed" : _ -> ReportFailed . T.pack <$> readMaybe (T.unpack . T.drop 1 . T.dropWhile (/= ' ') $ rest)
    _ -> Nothing

-- | A string literal, in a command for GHCi.
textLiteral :: Text -> Text
textLiteral t = "(Data.Text.pack " <> T.show t <> ")"

type MonadDev t m =
  ( Adjustable t m
  , MonadFix m
  , MonadHold t m
  , MonadIO (Performable m)
  , MonadIO m
  , NotReady t m
  , PerformEvent t m
  , PostBuild t m
  , TriggerEvent t m
  )

dev :: MonadDev t m => ProcessGroups -> Config -> Input t -> m (Dev t)
dev groups cfg inp = do
  -- `env` in `CreateProcess` _replaces_ the child's environment rather than extending it,
  -- so our own has to be threaded through explicitly or the child loses `PATH`, `NODE_PATH` etc.
  baseEnv <- liftIO getEnvironment
  quitCount <- count inp.quit
  let shutdown = () <$ ffilter (== (1 :: Int)) (updated quitCount)
      kill = () <$ ffilter (== 2) (updated quitCount)

  frontendRun <-
    run
      groups
      inp.reload
      shutdown
      ( ( proc
            "ob-wasm"
            ( [ "cabal"
              , "repl"
              , "-fghci-old"
              , "-frepl"
              , "--enable-multi-repl"
              , diagnosticsAsJson
              , "common"
              , "frontend"
              ]
                <> devOptions
            )
        )
          { env =
              Just $
                baseEnv
                  -- passing these to `cabal` via `--repl-options` doesn't work with `--enable-multi-repl`
                  -- https://github.com/haskell/cabal/issues/8842
                  <> [ ("GHCI_BROWSER", "1")
                     , ("GHCI_BROWSER_REDIRECT_WASI_CONSOLE", "1")
                     ]
                  <> foldMap (pure . ("GHCI_BROWSER_PORT",) . show) cfg.frontendPort
          }
      )
      (pure . unsafeCommand . T.encodeUtf8 $ "Obelisk.Ghci.reportReturn " <> textLiteral reportMarker <> " Main.reloadMain")
      -- It runs in the page, so it's up once it returns.
      (const Nothing)
      -- HACK: a 'Command' can't contain newlines, so pasted lines are joined into one, which breaks anything
      -- layout-sensitive
      (pure . unsafeCommand . T.encodeUtf8 . T.unwords . T.lines <$> inp.evaluate)
  -- The address of dyld, the frontend's GHCi browser-mode server.
  -- (George) I have an unmerged GHC patch that allows setting a hook for this
  -- in the long run, that would be nicer than string matching on the output.
  -- But it's not as important here as for other users.
  dyldOrigin <-
    headE . fmapMaybe (asum . fmap (dyldBanner . lineText)) $ frontendRun.output
  -- the backend's page needs dyld's address, so unless its port is fixed, wait for the frontend to report it
  dyldOriginKnown <- case cfg.frontendPort of
    -- dyld binds 127.0.0.1 unless `GHCI_BROWSER_HOST` says otherwise, and we don't set it
    Just p -> (("http://127.0.0.1:" <> T.show p) <$) <$> getPostBuild
    Nothing -> pure dyldOrigin
  let waitingForDyld =
        Run
          { session =
              Session
                { status = constDyn $ Waiting WaitingFrontendAddress
                , diagnostics = constDyn mempty
                , transcript = constDyn mempty
                }
          , evaluations = constDyn mempty
          , output = never
          , ready = never
          , -- Never started, so nothing to wait for once the user asks to exit.
            exited = ExitSuccess <$ shutdown
          }
  rec backendRunDyn <-
        networkHold (pure waitingForDyld) $
          -- Not once we're quitting: a backend started then would never be asked to shut down.
          ffor (gate ((== 0) <$> current quitCount) dyldOriginKnown) \origin ->
            run
              groups
              inp.reload
              shutdown
              ( proc
                  "cabal"
                  ( [ "repl"
                    , "-fnative" -- as used by ob-repl etc. to stop `Setup.hs` from cross-compiling the frontend on every load
                    , "-frepl"
                    , "--enable-multi-repl"
                    , diagnosticsAsJson
                    , "common"
                    , "frontend"
                    , "lib:backend"
                    ]
                      <> devOptions
                  )
              )
              -- Maybe we could do something cleaner than building the expression from strings,
              -- e.g.say, a function in the backend library taking just what varies,
              -- so that it's type checked, and there's less to get wrong here.
              ( ffor (current boundPort) \port ->
                  unsafeCommand . T.encodeUtf8 $
                    T.unwords
                      [ "Obelisk.Ghci.reportFailure"
                      , textLiteral reportMarker
                      , "(Backend.runWith (Obelisk.Backend.ghciBackendConfig"
                      , maybe "0" T.show port
                      , textLiteral origin
                      , textLiteral reportMarker
                      , "))"
                      ]
              )
              -- Reports the port it's bound
              (fmap ("http://localhost:" <>) . listToMaybe)
              never
      let backendRun = flattenRun backendRunDyn
          url = ffor backendRun.session.status \case
            Ready u -> u
            _ -> Nothing
      -- Without a fixed port, the server binds any free one, but then keeps it from one reload to the next:
      -- a page open in the browser expects to find it there.
      boundPort <-
        holdDyn cfg.backendPort . fmap Just $
          fmapMaybe (readMaybe . T.unpack <=< listToMaybe) backendRun.ready
  dyldUp <- hasOccurred dyldOrigin
  -- Not before dyld is up either, as the page imports the frontend from it.
  appUp <- headE . fmapMaybe id . updated $ zipDynWith (\up u -> u <* guard up) dyldUp url
  -- Only ever opened once: the frontend's GHCi session lives in the page, and dyld serves a single one, which a
  -- second page breaks, and whose closing ends the session.
  opened <- performEventAsync $ ffor appUp \u cb ->
    liftIO . void . forkIO $ cb . (u,) =<< openBrowser (T.unpack u)
  openResult <- holdDyn Nothing $ Just <$> opened
  let -- Until it's booted from a page, GHCi in browser mode waits after printing its banner. The page is the
      -- backend's, so nothing can boot it before the backend is up and we've opened it.
      frontendSession =
        frontendRun.session
          { status =
              ffor3 dyldUp openResult frontendRun.session.status \up o -> \case
                Starting _ | up -> Waiting case o of
                  Nothing -> WaitingBackendStart
                  Just (_, True) -> WaitingBrowserBootGHCI
                  Just (u, False) -> WaitingOpenBrowserFailed u
                s -> s
          }

  frontendExited <- hasOccurred frontendRun.exited
  backendExited <- hasOccurred backendRun.exited
  let bothExited = zipDynWith (&&) frontendExited backendExited
  exitedTogether <- headE . ffilter id $ updated bothExited
  let finished = leftmost [() <$ exitedTogether, kill]

  pure
    Dev
      { frontend = frontendSession
      , backend = backendRun.session
      , diagnostics =
          zipDynWith
            (\f b -> Map.unionWith (<>) (tagged Frontend f) (tagged Backend b))
            frontendSession.diagnostics
            backendRun.session.diagnostics
      , quitting = (> 0) <$> quitCount
      , evaluations = frontendRun.evaluations
      , done = finished
      }
  where
    -- A change of options as far as cabal is concerned, so alternating between `ob` and anything building the same
    -- packages without it (`ob-run`, HLS) reconfigures, and so rebuilds, them each time.
    diagnosticsAsJson = "--ghc-options=-fdiagnostics-as-json"
    -- Those `ob-repl`, `ob-run` and `ob-watch` pass as DEV_GHC_OPTIONS, overriding any optimisation the project asks for.
    -- GHCi ignores that anyway, but says so with -Winconsistent-flags, once per package, in plain text even with
    -- -fdiagnostics-as-json, so that it only ever shows up in the raw output. Already reconfiguring for
    -- 'diagnosticsAsJson', so these cost no extra rebuild.
    devOptions =
      "-O0"
        : map
          ("--ghc-options=" <>)
          [ "-O0"
          , "-fno-specialise"
          , "-fno-expose-all-unfoldings"
          , "-fno-specialise-aggressively"
          , "-fno-late-specialise"
          , "-fno-cross-module-specialise"
          ]
    tagged c ds = Map.fromList [(d, Set.singleton c) | d <- concat $ Map.elems ds]

-- | A line saying where dyld is: @Open http://127.0.0.1:44895/main.html or import … to boot ghci@
dyldBanner :: Text -> Maybe Text
dyldBanner l = do
  rest <- T.stripPrefix "Open " l
  let (origin, rest') = T.breakOn "/main.html" rest
  guard $ "to boot ghci" `T.isSuffixOf` rest'
  pure origin

data Run t = Run
  { session :: Session t
  , evaluations :: Dynamic t (Map Int Evaluation)
  , output :: Event t (NonEmpty Line)
  , ready :: Event t [Text]
  -- ^ The app has reported it's ready, with these details
  , exited :: Event t ExitCode
  }

flattenRun :: Reflex t => Dynamic t (Run t) -> Run t
flattenRun r =
  Run
    { session =
        Session
          { status = r >>= (.session.status)
          , diagnostics = r >>= (.session.diagnostics)
          , transcript = r >>= (.session.transcript)
          }
    , evaluations = r >>= (.evaluations)
    , output = switchDyn $ (.output) <$> r
    , ready = switchDyn $ (.ready) <$> r
    , exited = switchDyn $ (.exited) <$> r
    }

-- | Run a GHCi session, reloading as sources change, and evaluating an
-- expression to start the app after each successful load.
run
  :: MonadDev t m
  => ProcessGroups
  -> Event t ()
  -- ^ Reload
  -> Event t ()
  -- ^ Shut down
  -> CreateProcess
  -> Behavior t Command
  -- ^ Starts the app, as of each successful load, reporting how it's doing (see "Obelisk.Ghci")
  -> ([Text] -> Maybe Text)
  -- ^ Where the app is, from the details it reports when ready
  -> Event t [Command]
  -- ^ To evaluate at the user's request
  -> m (Run t)
run groups reload shutdown ghciProc start whereReady evaluate = do
  g <-
    ghciWatchIgnoring
      ( \dir path ->
          "static/generated" `isInfixOf` path
            || any
              (\c -> c == "dist" || "dist-" `isPrefixOf` c || ("." `isPrefixOf` c && c /= "." && c /= ".."))
              (splitDirectories $ makeRelative dir path)
      )
      groups
      ghciProc
      (Just <$> start)
      evaluate
      reload
      shutdown
  let r = g._ghci_repl

  evaluations <-
    foldDyn ($) mempty $
      mergeWith
        (.)
        [ ffor (_repl_finished r) \is es -> foldl' (flip $ Map.adjust \e -> e {finished = True}) es is
        , ffor (_repl_output r) \ls es -> foldl' (flip evaluationLine) es ls
        , -- Just those asked for, not the app's start expression
          ffor g._ghci_sent \cs es -> es <> ((\c -> Evaluation (decode $ displayCommand c) mempty False) <$> cs)
        ]

  let reports = fmapMaybe (listToMaybe . reverse . catMaybes . map (parseReport . lineText) . toList) $ _repl_output r
      loading = ffilter (\case Activity_Loading _ -> True; _ -> False) . updated $ _ghci_activity g
  -- What the latest start expression reported, such as that it doesn't compile, until it's to be evaluated again
  startDiagnostics <-
    holdDyn [] $
      leftmost
        [ [] <$ loading
        , attachWithMaybe
            (\us es -> fmap (._evaluated_diagnostics) . listToMaybe . reverse $ NE.filter (\e -> not $ Map.member e._evaluated_index us) es)
            (current evaluations)
            (_ghci_evaluated g)
        ]
  let -- Of those at the prompt, only the start expression's are the app's: the user's are in their evaluations
      diagnostics =
        zipDynWith
          ( \ds fromStart ->
              Map.unionWith
                (<>)
                (Map.filterWithKey (\f _ -> isSourceFile f) ds)
                (Map.fromListWith (flip (<>)) [(diagnosticFile d, [d]) | d <- fromStart, not . isSourceFile $ diagnosticFile d])
          )
          (_ghci_diagnostics g)
          startDiagnostics
  -- How the app last said it was doing, since it was last restarted (by a load)
  latestReport <- holdDyn Nothing $ leftmost [Just <$> reports, Nothing <$ loading]
  latestLine <- holdDyn Nothing $ Just . lineText . NE.last <$> _repl_output r
  lastLoad <- holdDyn Nothing $ Just . NE.last <$> _ghci_loaded g
  let status = do
        activity <- _ghci_activity g
        running <- _repl_running r
        case activity of
          Activity_Exited c -> pure $ Exited c
          Activity_Loading Nothing | running == Just 0 -> Starting <$> latestLine
          Activity_Loading p -> pure $ Loading p
          _ -> do
            l <- lastLoad
            -- The expression that starts the app didn't compile
            startFailed <- any isError <$> startDiagnostics
            latestReport <&> \case
              _ | l == Just LoadResult_Failed || startFailed -> Failed
              Just (ReportReady details) -> Ready $ whereReady details
              Just (ReportFailed e) -> Crashed e
              -- Not reported yet: a report from the frontend, which runs in the browser, may arrive after its command finishes
              Nothing -> Running
  status' <- holdUniqDyn status

  transcript <-
    foldDyn ($) mempty $
      mergeWith
        (.)
        [ ffor (_repl_sent r) \cmds t ->
            trim $ Map.union t $ (\c -> Block (Just $ decode $ displayCommand c) mempty 0) <$> cmds
        , ffor (_repl_output r) \ls t -> trim $ foldl' (flip addLine) t ls
        ]
  pure
    Run
      { session =
          Session
            { status = status'
            , diagnostics
            , transcript
            }
      , evaluations
      , output = _repl_output r
      , ready = fforMaybe reports \case
          ReportReady details -> Just details
          ReportFailed _ -> Nothing
      , exited = _repl_exited r
      }
  where
    evaluationLine l = flip Map.adjust l._line_command \e ->
      e
        { outputLines =
            e.outputLines Seq.|> case l._line_stream of
              Stream_Stderr | Just d <- parseDiagnostic l._line_text -> EvaluationDiagnostic d
              s -> EvaluationOutput s $ lineText l
        }
    addLine l = Map.alter (Just . add . fromMaybe (Block Nothing mempty 0)) l._line_command
      where
        add b =
          let o = b.recent Seq.|> (l._line_stream, lineText l)
              excess = Seq.length o - transcriptLines
          in if excess > 0
               then b {recent = Seq.drop excess o, dropped = b.dropped + excess}
               else b {recent = o}
    trim t = Map.drop (Map.size t - transcriptCommands) t

lineText :: Line -> Text
lineText = decode . _line_text

decode :: Char8.ByteString -> Text
decode = T.decodeUtf8Lenient

hasOccurred :: (Reflex t, MonadHold t m) => Event t a -> m (Dynamic t Bool)
hasOccurred = holdDyn False . (True <$) <=< headE

-- * Constants

-- | How many commands a 'Transcript' keeps.
transcriptCommands :: Int
transcriptCommands = 20

-- | How many lines of each command a 'Transcript' keeps: a command that runs a
-- server, say, may never finish. Not to save memory, but because the debug view
-- builds an image of every line it's given on every change, which reflex-vty's
-- 'Reflex.Vty.Widget.Scroll.scrollable' then crops to the window, so each new
-- line costs as much as all those kept. Were 'scrollable' to ask for just the
-- rows in view, given their number and the scroll position, we could keep
-- everything.
transcriptLines :: Int
transcriptLines = 500

-- | Marks the lines with which the app reports how it's doing: see "Obelisk.Ghci", whose format 'parseReport' follows.
reportMarker :: Text
reportMarker = "obelisk:"
