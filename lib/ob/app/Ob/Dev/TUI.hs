-- | A terminal UI for "Ob.Dev".
module Ob.Dev.TUI (tui) where

import Control.Monad
import Control.Monad.Fix
import Control.Monad.IO.Class
import Data.ByteString.Char8 qualified as Char8
import Data.Foldable
import Data.Functor
import Data.IORef
import Data.Map qualified as Map
import Data.Map.Ordered (OMap)
import Data.Map.Ordered qualified as OMap
import Data.Maybe
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Zipper (TextAlignment (..), dropWidth, takeWidth, textWidth)
import Data.Text.Zipper qualified as TZ
import Data.Time
import Data.Traversable
import Graphics.Vty qualified as V
import Ob.Dev
import Reflex
import Reflex.Network
import Reflex.Process.GHCi
import Reflex.Vty hiding (Input (..), Theme, theme)
import Reflex.Vty qualified as RV
import Reflex.Vty.Widget.Key
import Reflex.Vty.Widget.Layout.Spacing
import Reflex.Vty.Widget.List
import Reflex.Vty.Widget.Overlay
import System.Directory
import System.Exit
import System.FilePath

-- | What's available everywhere, including at the top, outside any layout.
type Base t m =
  ( Adjustable t m
  , MonadFix m
  , MonadHold t m
  , MonadIO (Performable m)
  , MonadIO m
  , MonadNodeId m
  , NotReady t m
  , PerformEvent t m
  , PostBuild t m
  , TriggerEvent t m
  , HasCursor t m
  , HasDisplayRegion t m
  , HasFocusReader t m
  , HasImageWriter t m
  , HasInput t m
  , HasTheme t m
  )

-- | What's available within a layout, which the dialogs give their contents.
type Widget t m = (Base t m, HasFocus t m, HasLayout t m)

data View
  = NormalView
  | DebugView
  deriving (Bounded, Enum, Eq, Show)
nextView :: View -> View
nextView v = if v == maxBound then minBound else succ v

tui :: Config -> IO ()
tui cfg = do
  -- Once it's running, reflex-vty handles SIGINT, SIGTERM and SIGHUP itself, by shutting down just as it does when we
  -- ask it to, so whether we asked is the only way to tell that a signal ended it.
  finished <- newIORef False
  withProcessGroups \groups -> mainWidget def do
    cwd <- liftIO getCurrentDirectory
    rec d <-
          dev
            groups
            cfg
            Input
              { reload = onAction Reload actions
              , quit = leftmost [onAction Quit actions, forced]
              , evaluate = submitted
              }
        view <- foldDyn (const nextView) NormalView (onAction SwitchView actions)
        theme <- foldDyn (const nextTheme) DefTheme (onAction CycleTheme actions)
        let bindings = keyMap <$> view <*> editing
        frame <- spinner $ zipDynWith (\f b -> isBusy f || isBusy b) d.frontend.status d.backend.status
        ((actions, (submitted, editing)), forced) <-
          localTheme (const . current $ getTheme <$> theme)
            . quitDialog bindings d
            . helpDialog bindings
            $ screen cwd view theme frame bindings d
    performEvent_ $ liftIO (writeIORef finished True) <$ d.done
    pure d.done
  asked <- readIORef finished
  unless asked $ exitWith $ ExitFailure 1

-- | Everything but the dialogs, reporting the keys pressed and footer keys clicked, the expressions entered, and
-- whether typing one.
screen
  :: Widget t m
  => FilePath
  -> Dynamic t View
  -> Dynamic t Theme
  -> Dynamic t Int
  -> Dynamic t (KeyMap Action)
  -> Dev t
  -> m (Event t Action, (Event t Text, Dynamic t Bool))
screen cwd view theme frame bindings d = do
  pressed <- keyEvents bindings
  -- The theme's background, wherever nothing else is drawn
  fill $ pure ' '
  rec let actions = leftmost [pressed, clicked]
      requestFocus $ leftmost [Refocus_Shift 1 <$ onAction NextPane actions, Refocus_Shift -1 <$ onAction PreviousPane actions]
      (prompt, clicked) <- col do
        grout (fixed 1) $ header (T.pack $ takeFileName cwd) view frame d
        p <-
          networkView $
            view <&> \case
              NormalView -> overview cwd frame bindings clicked d
              DebugView -> (never, pure False) <$ transcripts bindings d
        c <- grout (fixed 3) $ footer theme bindings
        pure (p, c)
  submitted <- switchHold never $ fst <$> prompt
  editing <- join <$> holdDyn (pure False) (snd <$> prompt)
  pure (actions, (submitted, editing))

-- | What a key can do. Some only apply to the focused pane, which listens for them itself.
data Action
  = SwitchView
  | Help
  | Quit
  | CycleTheme
  | Reload
  | SelectUp
  | SelectDown
  | NextPane
  | PreviousPane
  | ScrollLeft
  | ScrollRight
  | PageUp
  | PageDown
  | ScrollTop
  | ScrollBottom
  | Submit
  | StopEditing
  deriving (Eq, Show)

-- | The keys, as of the view, and whether typing into the REPL, for dispatch and for help alike.
keyMap :: View -> Bool -> KeyMap Action
keyMap view editing =
  KeyMap
    [ binding SwitchView [V.KChar 'v'] "view" always
    , binding Help [V.KChar '?'] "help" always
    , binding Quit [V.KChar 'q'] "quit" always
    , binding CycleTheme [V.KChar 't'] "theme" always
    , binding Submit [V.KEnter] "submit" editing
    , binding StopEditing [V.KEsc] "back" editing
    , binding SelectUp [V.KUp, V.KChar 'k'] "up" normal
    , binding SelectDown [V.KDown, V.KChar 'j'] "down" normal
    , binding NextPane [V.KChar '\t'] "next pane" True
    , binding PreviousPane [V.KBackTab] "previous pane" True
    , binding ScrollLeft [V.KLeft] "scroll left" debug
    , binding ScrollRight [V.KRight] "scroll right" debug
    , binding PageUp [V.KPageUp] "page up" scrolling
    , binding PageDown [V.KPageDown] "page down" scrolling
    , binding ScrollTop [V.KHome] "scroll to top" scrolling
    , binding ScrollBottom [V.KEnd] "scroll to bottom" scrolling
    , binding Reload [V.KChar 'r'] "reload" debug -- A fallback for when watching for changes misses something, hence only in the debug view.
    ]
  where
    -- Any key may be typed into the REPL, so nothing else has one meanwhile. Only the focused pane gets keys, but these
    -- are listened for at the top, which gets them all, as reflex-vty has no way for the focused pane to have first go at
    -- a key, leaving the rest to bindings like these.
    always = not editing
    normal = view == NormalView && not editing
    debug = view == DebugView
    -- The panes that scroll: the debug view's, and the REPL, which is only focused while typing into it
    scrolling = debug || editing
    binding action ks = KeyBinding action [(k, []) | k <- ks]

-- | Those the footer has room for.
inFooter :: Action -> Bool
inFooter = (`elem` [SwitchView, Help, Quit, Submit, StopEditing])

-- | Whenever the given action is.
onAction :: (Reflex t, Eq a) => a -> Event t a -> Event t ()
onAction a = void . ffilter (== a)

-- * Dialogs

-- | Every key, in a dialog, which the help key opens, and closes again, as do Escape and a click outside it, such as on
-- the help button.
helpDialog
  :: Base t m => Dynamic t (KeyMap Action) -> OverlayChild t m (Event t Action, a) -> m (Event t Action, a)
helpDialog bindings background = do
  pal <- palette
  rec open <- holdDyn False $ leftmost [True <$ onAction Help (fst o._overlay_background), False <$ o._overlay_dismissed]
      o <-
        dialog
          (dialogConfig pal size) {_overlayConfig_dismissKeys = closeKeys, _overlayConfig_dismissOnOutsideClick = True}
          (pure " Help ")
          open
          background
          (layoutPadding (pure $ Padding 0 1 0 1) . grout flex $ keyHelp bindings)
  pure o._overlay_background
  where
    -- Just big enough for the help's lines, inside the frame and padding
    size = ffor bindings \km ->
      let ls = keyHelpLines km
      in (4 + maximum (0 : map textWidth ls), 2 + length ls)
    closeKeys = ffor bindings \km ->
      KeyMap $ KeyBinding () [(V.KEsc, [])] "close" True : [() <$ b | b <- effectiveBindings km, b._keyBinding_action == Help]

-- | Once asked to quit, a dialog over everything else, as there's nothing left to do but wait for the sessions to
-- exit, or ask again, to kill them. Reports the keys pressed before then, and when asked again.
quitDialog :: Base t m => Dynamic t (KeyMap Action) -> Dev t -> OverlayChild t m a -> m (a, Event t ())
quitDialog bindings d background = do
  pal <- palette
  let quitKeys = (\km -> [b | b <- effectiveBindings km, b._keyBinding_action == Quit]) <$> bindings
  o <-
    dialog
      (dialogConfig pal (pure (48, 4))) {_overlayConfig_dismissKeys = KeyMap . map void <$> quitKeys}
      (pure " Quitting ")
      d.quitting
      background
      ( styledText TextAlignment_Center ((.busy) <$> pal) . current $
          ffor quitKeys \bs ->
            "Waiting for GHCi to exit\n"
              <> T.intercalate " / " (foldMap (map keyComboText . (._keyBinding_keys)) bs)
              <> " again to force"
      )
  pure (o._overlay_background, () <$ o._overlay_dismissed)

-- | A dialog of a given size, in the middle of the screen.
dialogConfig :: Reflex t => Behavior t Palette -> Dynamic t (Int, Int) -> OverlayConfig t
dialogConfig pal size =
  def
    { _overlayConfig_size = size
    , _overlayConfig_panelStyle = Just . (.base) <$> pal
    }

-- * Overview

overview
  :: Widget t m
  => FilePath
  -> Dynamic t Int
  -> Dynamic t (KeyMap Action)
  -> Event t Action
  -> Dev t
  -> m (Event t Text, Dynamic t Bool)
overview cwd frame bindings clicked d = do
  grout (fixed 4) $ row do
    grout flex $ card "Frontend" frame d.frontend.status
    grout flex $ card "Backend" frame d.backend.status
  -- Each half of what's left. Focus starts on the diagnostics, and moves to the REPL to type into it.
  (diagnosticsId, ()) <- tile' flex $ diagnosticsPanel cwd bindings d
  prompt <- tile flex $ evaluationPanel bindings clicked d
  actions <- leftmost . (: [clicked]) <$> keyEvents bindings
  pb <- getPostBuild
  requestFocus $
    leftmost
      [ Refocus_Id diagnosticsId <$ pb
      , Refocus_Id diagnosticsId <$ onAction StopEditing actions
      ]
  pure prompt

-- | A session's status, in a box coloured to match.
card :: Widget t m => Text -> Dynamic t Int -> Dynamic t Status -> m ()
card title frame status = do
  pal <- palette
  -- Unchanged statuses don't rebuild the detail line, which would restart its timer.
  status' <- holdUniqDyn status
  panel (pure title) (statusColour <$> pal <*> current status) do
    grout (fixed 1) . styledText TextAlignment_Left (withBold <$> (statusColour <$> pal <*> current status)) . current $
      zipDynWith
        ( \f s ->
            statusIcon f s
              <> " "
              <> case s of
                Waiting reason ->
                  "Waiting for " <> case reason of
                    WaitingBackendStart -> "backend"
                    WaitingBrowserBootGHCI -> "browser to boot GHCi"
                    WaitingOpenBrowserFailed url -> "you to open " <> url <> " (automatic browser opening failed)"
                    WaitingFrontendAddress -> "frontend"
                Starting _ -> "Starting GHCi"
                Loading Nothing -> "Reloading"
                Loading (Just _) -> "Compiling"
                Failed -> "Failed to compile"
                Running -> "Starting Obelisk app"
                Ready _ -> "Ready"
                Crashed _ -> "Crashed"
                Exited _ -> "Exited"
        )
        frame
        status
    grout (fixed 1) $ void . networkView $ ffor status' \case
      -- No sign of progress from the browser, so at least show that time is passing.
      Waiting WaitingBrowserBootGHCI -> do
        t0 <- liftIO getCurrentTime
        seconds <- count =<< tickLossy 1 t0
        styledText TextAlignment_Left ((.dim) <$> pal) . current $ (\n -> "  " <> T.show (n :: Int) <> "s") <$> seconds
      Loading (Just p) -> progressBar p
      s ->
        styledText
          TextAlignment_Left
          ( ffor pal \pl -> case s of
              Crashed _; Exited (ExitFailure _) -> pl.err
              _ -> pl.dim
          )
          ( pure $
              "  " <> case s of
                Starting (Just l) -> l
                Failed -> "See diagnostics panel"
                Crashed e -> e
                Exited (ExitFailure c) -> T.show c
                _ -> ""
          )

-- | A bar, filling up as modules are compiled: in a gradient from the busy colour to the ok one, where the theme has
-- exact colours for both, or else just the busy one.
progressBar :: Widget t m => Progress -> m ()
progressBar p = do
  pal <- palette
  line $ ffor pal \pl w ->
    let label = styled pl.dim . T.pack $ "  " <> show p._progress_index <> "/" <> show p._progress_total
        barW = max 1 (w - 2 - V.imageWidth label)
        filled = round @Double $ fromIntegral barW * fromIntegral p._progress_index / fromIntegral (max 1 p._progress_total)
        bar = case (toRGB =<< pl.busy._style_foreground, toRGB =<< pl.ok._style_foreground) of
          (Just from, Just to) ->
            let grad = gradient1D [(0, from), (1, to)]
            in [ styled (withForeground (fromRGB . sampleGradient1D grad $ fromIntegral i / fromIntegral (max 1 (barW - 1))) pl.base) "█"
               | i <- [0 .. filled - 1]
               ]
          _ -> [styled pl.busy (T.replicate filled "█")]
    in V.horizCat $ [styled pl.base "  "] <> bar <> [styled pl.muted (T.replicate (barW - filled) "░"), label]

-- * REPL

-- | Expressions evaluated in the frontend's session, and what came of them, above a line to type more into, reporting
-- those entered there, by a key or by the given clicks, and whether typing into it, which is having this focused.
evaluationPanel
  :: Widget t m => Dynamic t (KeyMap Action) -> Event t Action -> Dev t -> m (Event t Text, Dynamic t Bool)
evaluationPanel bindings clicked d = do
  pal <- palette
  focused <- focus
  style <- boxStyle
  panel' (pure "REPL") ((.title) <$> pal) style do
    h <- displayHeight
    actions <- keyEvents bindings
    let halfPage = max 1 . (`div` 2) <$> current h
    grout flex . void $
      scrollable
        ScrollableConfig
          { _scrollableConfig_scrollBy =
              leftmost [negate <$> tag halfPage (onAction PageUp actions), tag halfPage (onAction PageDown actions)]
          , _scrollableConfig_scrollTo =
              leftmost [ScrollPos_Top <$ onAction ScrollTop actions, ScrollPos_Bottom <$ onAction ScrollBottom actions]
          , _scrollableConfig_startingPosition = ScrollPos_Bottom
          , _scrollableConfig_scrollToBottom = pure $ Just ScrollToBottom_Maintain
          , _scrollableConfig_scrollbarVisibility = ScrollbarAlways
          }
        do
          w <- displayWidth
          tellImages $
            (\pl w' es -> [V.vertCat . map (spansImage w') $ evaluationRows pl es])
              <$> pal
              <*> current w
              <*> current d.evaluations
          pure (() <$ updated d.evaluations, ())
    -- As tall as what's typed
    rec (entered, value) <- grout (fixed $ length . T.splitOn "\n" <$> value) $ row do
          grout (fixed 2) $ styledText TextAlignment_Left ((.title) <$> pal) (pure "› ")
          grout flex do
            -- Bound keys, such as those to scroll, aren't typed
            rec (lineActions, v) <-
                  withKeyMap bindings . localInput (fmap plainNewlines) $
                    (._textInput_value) <$> textInput def {_textInputConfig_modify = const TZ.empty <$ e}
                let e = ffilter (not . T.null . T.strip) $ tag (current v) (onAction Submit $ leftmost [lineActions, clicked])
            pure (e, v)
    pure (entered, focused)
  where
    -- Pasted text may end its lines as terminals do, with a carriage return, before or instead of a line feed
    plainNewlines = \case
      V.EvPaste bs ->
        V.EvPaste
          . Char8.map (\c -> if c == '\r' then '\n' else c)
          . Char8.intercalate "\n"
          . map (\l -> fromMaybe l $ Char8.stripSuffix "\r" l)
          $ Char8.split '\n' bs
      ev -> ev

-- | Each evaluation, then what it wrote.
evaluationRows :: Palette -> Map.Map Int Evaluation -> [Spans]
evaluationRows pal = foldMap evaluation
  where
    evaluation e =
      commandRows pal.title (withBold pal.base) e.expression
        <> foldMap outputLine e.outputLines
        <> [ [(pal.dim, "  …")]
           | not e.finished
           ]
    outputLine = \case
      EvaluationOutput s l -> [[(pal.base, "  "), (if s == Stream_Stderr then pal.warn else pal.base, expandTabs l)]]
      EvaluationDiagnostic diag -> case T.lines $ T.intercalate "\n" diag._diagnostic_message of
        [] -> [[(pal.base, "  "), severityIcon pal diag]]
        l : ls -> ((pal.base, "  ") : severityIcon pal diag : [(pal.base, l)]) : [[(pal.base, "    "), (pal.base, l')] | l' <- ls]

-- * Diagnostics

diagnosticsPanel :: Widget t m => FilePath -> Dynamic t (KeyMap Action) -> Dev t -> m ()
diagnosticsPanel cwd bindings d = do
  pal <- palette
  style <- boxStyle
  let diagnostics = Map.toList <$> d.diagnostics
      n = length <$> diagnostics
  let title = ffor diagnostics \ds ->
        let errors = length $ filter (isError . fst) ds
        in "Diagnostics" <> case (errors, length ds - errors) of
             (0, 0) -> ""
             (e, w) -> " · " <> T.intercalate " · " (catMaybes [plural "error" e, plural "warning" w])
      colour = ffor2 pal (current diagnostics) \pl ds ->
        if any (isError . fst) ds then pl.err else if null ds then pl.muted else pl.warn
  let settled = ffor2 d.frontend.status d.backend.status \f b ->
        not $ any (\s -> isBusy s || isWaiting s) [f, b]
      isWaiting = \case
        Waiting _ -> True
        _ -> False
  none <- holdUniqDyn $ null <$> diagnostics
  -- The diagnostic last selected, and where, for the list to select again once it's back, or, should it have gone,
  -- whichever is in its place. Reloading a file drops its diagnostics until it's compiled again, which can leave none
  -- at all for a moment, and the list with them, so the list can't keep track of its selection itself.
  rec remembered <- holdDyn Nothing . fmap Just =<< switchHold never picked
      picked <- panel' title colour style . networkView $
        ffor none \case
          True -> do
            grout flex blank
            grout (fixed 1) . void . networkView $
              ffor settled \case
                True -> styledText TextAlignment_Center ((.ok) <$> pal) (pure "✓ All good")
                False -> blank
            grout flex blank
            pure never
          False -> do
            pb <- getPostBuild
            dh <- displayHeight
            let items = keyed <$> d.diagnostics
                reselect =
                  attachWithMaybe
                    ( \r om -> do
                        (k, i) <- r
                        if isJust (OMap.lookup k om) then Just k else fst <$> OMap.elemAt om (min i (OMap.size om - 1))
                    )
                    (current remembered)
                    (leftmost [updated items, tag (current items) pb])
            -- List takes up at most half of the diagnostics panel, leaving the rest for the selected one's detail.
            diagList <-
              grout (fixed $ zipDynWith (\h total -> max 1 $ min total (h `div` 2)) dh n) $
                selectList (SelectListConfig reselect (listKeys <$> bindings)) items \_ v sel ->
                  line $ (\pl (diag, cs) s -> diagnosticRow pl cwd s diag cs) <$> pal <*> current v <*> current sel
            grout (fixed 1) blank
            selected <-
              holdUniqDyn $
                zipDynWith (\k om -> fst <$> (flip OMap.lookup om =<< k)) diagList._selectList_selection items
            grout flex . void . networkView $
              ffor selected \case
                Nothing -> blank
                Just diag -> diagnosticDetail cwd diag
            pure . fmapMaybe (\(k, om) -> k >>= \k' -> (k',) <$> OMap.findIndex k' om) $
              updated (zipDynWith (,) diagList._selectList_selection items)
  pure ()
  where
    plural word = \case
      0 -> Nothing
      1 -> Just $ "1 " <> word
      k -> Just $ T.show k <> " " <> word <> "s"
    -- Whatever keys select the previous and next diagnostic, as the list's own
    listKeys km =
      KeyMap
        [ c <$ b
        | b <- effectiveBindings km
        , Just c <- [case b._keyBinding_action of SelectUp -> Just ListPrevious; SelectDown -> Just ListNext; _ -> Nothing]
        ]

-- | Diagnostics, keyed so that an edit elsewhere in a diagnostic's file that moves it leaves it the same one, so that
-- it stays selected: by all of it but its position, and how many before it share that. Should it go away, the
-- selection moves to the next one that hasn't.
keyed :: Map.Map Diagnostic (Set.Set Component) -> OMap ((FilePath, Diagnostic), Int) (Diagnostic, Set.Set Component)
keyed = OMap.fromList . snd . mapAccumL step Map.empty . Map.toList
  where
    step seen (diag, cs) =
      let k = (diagnosticFile diag, diag {_diagnostic_span = Nothing})
          i = Map.findWithDefault 0 k seen
      in (Map.insert k (i + 1) seen, ((k, i), (diag, cs)))

diagnosticRow :: Palette -> FilePath -> Bool -> Diagnostic -> Set.Set Component -> Int -> V.Image
diagnosticRow pal cwd sel diag components w =
  spansImage w $
    map
      (first' bg)
      [ (if sel then pal.title else pal.muted, if sel then "▌" else " ")
      , severityIcon pal diag
      , -- The selection's background may be the same colour as muted and dim text: it is in the default theme
        (if sel then pal.base else pal.dim, T.unwords (map abbreviate (toList components)) <> "  ")
      , (pal.dim, location cwd diag <> "  ")
      , (pal.base, summary diag)
      ]
  where
    bg s = if sel then pal.selected s else s
    first' f (a, t) = (f a, t)
    abbreviate = \case
      Frontend -> "FE"
      Backend -> "BE"

diagnosticDetail :: Widget t m => FilePath -> Diagnostic -> m ()
diagnosticDetail cwd diag = do
  pal <- palette
  grout (fixed 1) . line $ ffor pal \pl ->
    flip spansImage $
      [ severityIcon pl diag
      , (withHyperlink ("file://" <> T.pack (maybe "" (._span_file) diag._diagnostic_span)) pl.dim, location cwd diag)
      ]
        <> [ (pl.muted, "  ")
           | not (null $ codeLink pl)
           ]
        <> codeLink pl
  grout flex . row $ do
    grout (fixed 2) blank
    grout flex
      $ richText (RichTextConfig $ (\pl -> applyAttr pl.base V.defAttr) <$> pal) . pure
      $ T.intercalate "\n\n" (diag._diagnostic_message <> map ("Hint: " <>) diag._diagnostic_hints)
  where
    codeLink pl =
      [ (withHyperlink (errorCodeUrl c) pl.link, "GHC-" <> T.justifyRight 5 '0' (T.show c))
      | Just c <- [diag._diagnostic_code]
      ]
        <> [(pl.dim, "  -W" <> f) | f <- take 1 diag._diagnostic_flags]

severityIcon :: Palette -> Diagnostic -> (Style, Text)
severityIcon pal diag
  | isError diag = (pal.err, "✖ ")
  | otherwise = (pal.warn, "▲ ")

location :: FilePath -> Diagnostic -> Text
location cwd diag = case diag._diagnostic_span of
  Nothing -> "<no location>"
  Just s ->
    T.pack (makeRelative cwd s._span_file)
      <> ":"
      <> T.show s._span_start._position_line
      <> ":"
      <> T.show s._span_start._position_column

-- | The first line of a diagnostic's message.
summary :: Diagnostic -> Text
summary = maybe "" (T.strip . T.takeWhile (/= '\n')) . listToMaybe . (._diagnostic_message)

-- * Transcripts

-- | The debug view: each session's recent raw output, stdin and stdout and stderr interleaved, in panes that scroll
-- separately, both down and, for long lines, sideways. The keys for those reach only the focused pane.
transcripts :: Widget t m => Dynamic t (KeyMap Action) -> Dev t -> m ()
transcripts bindings d = do
  pb <- getPostBuild
  grout flex $ row do
    (frontend, ()) <- tile' flex $ transcript bindings "Frontend" d.frontend
    tile flex $ transcript bindings "Backend" d.backend
    -- Keys only reach the focused pane, so start with one
    requestFocus $ Refocus_Id frontend <$ pb

transcript :: Widget t m => Dynamic t (KeyMap Action) -> Text -> Session t -> m ()
transcript bindings title s = do
  pal <- palette
  style <- boxStyle
  panel' (pure title) (statusColour <$> pal <*> current s.status) style do
    -- Measured here, outside 'scrollable', whose content gets a region as tall as it likes
    h <- displayHeight
    actions <- keyEvents bindings
    let halfPage = max 1 . (`div` 2) <$> current h
        rows = transcriptRows <$> pal <*> current s.transcript
    grout flex . void $
      scrollable
        ScrollableConfig
          { _scrollableConfig_scrollBy =
              leftmost [negate <$> tag halfPage (onAction PageUp actions), tag halfPage (onAction PageDown actions)]
          , _scrollableConfig_scrollTo =
              leftmost [ScrollPos_Top <$ onAction ScrollTop actions, ScrollPos_Bottom <$ onAction ScrollBottom actions]
          , _scrollableConfig_startingPosition = ScrollPos_Bottom
          , _scrollableConfig_scrollToBottom = pure $ Just ScrollToBottom_Maintain
          , _scrollableConfig_scrollbarVisibility = ScrollbarAlways
          }
        -- Rebuilt in full whenever a line arrives or the width changes, so it costs in proportion to all lines kept,
        -- not just those shown.
        do
          w <- displayWidth
          let step = max 1 . (`div` 4) <$> current w
              moves =
                attachWithMaybe
                  ( \n -> \case
                      ScrollLeft -> Just $ subtract n
                      ScrollRight -> Just (+ n)
                      _ -> Nothing
                  )
                  step
                  actions
              -- No further than shows the end of the widest row
              maxLeft = (\rs w' -> max 0 $ maximum (0 : map spansWidth rs) - w') <$> rows <*> current w
          -- Columns scrolled sideways, as of the last move: the width may since have grown
          rec left <- holdDyn 0 $ attachWith (\(m, l) f -> max 0 . min m $ f l) ((,) <$> maxLeft <*> current left) moves
          -- Every row one line tall, even when scrolled past its end: an empty image has no height, so 'V.vertCat'
          -- would close the gap, pulling later rows up, and 'scrollable' would count fewer lines.
          tellImages $
            ffor3 (current w) (min <$> maxLeft <*> current left) rows \w' l rs ->
              [V.vertCat $ map (V.resizeHeight 1 . spansImage w' . dropSpans l) rs]
          pure (() <$ updated s.transcript, ())

transcriptRows :: Palette -> Transcript -> [Spans]
transcriptRows pal = concatMap block . Map.elems
  where
    block b =
      commandRows pal.dim pal.dim (fromMaybe "(startup)" b.command)
        <> [ [(pal.dim, "  … " <> T.show b.dropped <> " earlier lines")]
           | b.dropped > 0
           ]
        <> [ [(pal.base, "  "), (attr stream, expandTabs l)]
           | (stream, l) <- toList b.recent
           ]
    attr = \case
      Stream_Stdout -> pal.base
      Stream_Stderr -> pal.warn

-- | A command, a row per line, the first after a prompt, and the rest lined up with it.
commandRows :: Style -> Style -> Text -> [Spans]
commandRows prompt body = zipWith (\p l -> [(prompt, p), (body, expandTabs l)]) ("› " : repeat "  ") . T.splitOn "\n"

-- * Chrome

header :: Widget t m => Text -> Dynamic t View -> Dynamic t Int -> Dev t -> m ()
header project view frame d = do
  pal <- palette
  let overall = do
        pl <- pal
        f <- current d.frontend.status
        b <- current d.backend.status
        ds <- current d.diagnostics
        i <- current frame
        let errors = length . filter isError $ Map.keys ds
        pure
          if
            | errors > 0 -> (withBold pl.err, "✖ " <> T.show errors <> if errors == 1 then " error" else " errors")
            | isBusy f || isBusy b -> (pl.busy, T.singleton (spinnerFrames !! i) <> " Working")
            | Ready _ <- f, Ready _ <- b -> (withBold pl.ok, "● Ready")
            | otherwise -> (pl.dim, "○ Idle")
  row do
    grout flex . styledText TextAlignment_Left ((.title) <$> pal) . current $
      ffor view \v ->
        (" " <>) . T.intercalate " · " $
          ["ob", project] <> case v of
            NormalView -> []
            DebugView -> ["Debug"]
    grout flex $ styledText TextAlignment_Right (fst <$> overall) (snd <$> overall)

-- | The keys most often wanted, each beside a button doing the same, reporting those clicked, and on the right the
-- theme, unless it's the default.
footer :: Widget t m => Dynamic t Theme -> Dynamic t (KeyMap Action) -> m (Event t Action)
footer theme bindings = do
  pal <- palette
  items <- holdUniqDyn $ ffor bindings \km ->
    [ (T.intercalate "/" (map keyComboText b._keyBinding_keys), b._keyBinding_help, b._keyBinding_action)
    | b <- effectiveBindings km
    , inFooter b._keyBinding_action
    ]
  let
    -- Dim text, level with the buttons' labels
    label t = grout (fixed $ textWidth <$> t) . col $ do
      grout (fixed 1) blank
      grout (fixed 1) $ styledText TextAlignment_Left ((.dim) <$> pal) (current t)
    item i (ks, help, action) = do
      label . pure $ (if i == 0 then " " else "  ") <> ks <> " "
      -- Never focused, so that keys, such as Enter, don't press it
      fmap (action <$) . localFocus (const $ pure False) . grout (fixed . pure $ textWidth help + 4) $
        localTheme (\t -> (\s th -> th {_theme_default = s}) . (.button) <$> pal <*> t) $
          textButtonStatic def {_buttonConfig_boxStyle = pure roundedBoxStyle} help
    themeLabel t = if t == DefTheme then "" else themeName t <> " "
  row do
    clicked <- grout flex . row . networkView $ ffor items \is -> leftmost <$> zipWithM item [0 :: Int ..] is
    label $ themeLabel <$> theme
    switchHold never clicked

-- | A box with a coloured border and title.
panel :: Widget t m => Dynamic t Text -> Behavior t Style -> m a -> m a
panel title colour = panel' title colour (pure roundedBoxStyle)

-- | A border to show whether the pane it's in has focus.
boxStyle :: Widget t m => m (Behavior t BoxStyle)
boxStyle = current . fmap (\f -> if f then thickBoxStyle else roundedBoxStyle) <$> focus

-- | Like 'panel', in a given style.
panel' :: Widget t m => Dynamic t Text -> Behavior t Style -> Behavior t BoxStyle -> m a -> m a
panel' title colour style child = do
  outer <- RV.theme
  localTheme (\t -> (\c th -> th {_theme_default = c}) <$> colour <*> t)
    $ boxTitle (pure TextAlignment_Left) style (current $ (\t -> " " <> t <> " ") <$> title)
    $ localTheme (const outer) (col child)

-- | Text in a single style, wrapped to the width available.
styledText :: Widget t m => TextAlignment -> Behavior t Style -> Behavior t Text -> m ()
styledText align style = localTheme (\t -> (\s th -> th {_theme_default = s}) <$> style <*> t) . textWithAlignment align

-- | Styled text, in pieces.
type Spans = [(Style, Text)]

-- | Styled text, cut off at a width.
spansImage :: Int -> Spans -> V.Image
spansImage _ [] = V.emptyImage
spansImage w ((s, t) : rest) =
  let i = styled s (takeWidth w t)
  in i V.<|> spansImage (w - V.imageWidth i) rest

-- | Text in a style, with whatever the style leaves out as the terminal's default. Unlike reflex-vty's 'render', which
-- leaves it to be whatever was drawn just before on the same line, so that text in a theme without a colour for text
-- takes on the colour of the text to its left.
styled :: Style -> Text -> V.Image
styled s = V.text' (applyAttr s V.defAttr)

-- | Styled text, without its first so many columns. A wide character straddling the cut is kept whole.
dropSpans :: Int -> Spans -> Spans
dropSpans n = \case
  (s, t) : rest | n > 0 -> let tw = textWidth t in if tw <= n then dropSpans (n - tw) rest else (s, dropWidth n t) : rest
  ss -> ss

spansWidth :: Spans -> Int
spansWidth = sum . map (textWidth . snd)

-- | Tabs as spaces, up to the next multiple of 8 columns, as a terminal shows them. Vty counts a tab as no columns at
-- all, but the terminal moves the cursor along for it, pushing the rest of the line out of place. Columns count from
-- the start of the line as the program wrote it; with no tabs left, the gutter we put before it can be any width.
expandTabs :: Text -> Text
expandTabs t = case T.splitOn "\t" t of
  p : ps@(_ : _) -> foldl' (\acc p' -> acc <> T.replicate (8 - textWidth acc `mod` 8) " " <> p') p ps
  _ -> t

-- | A line, drawn for the width it's given.
line :: Widget t m => Behavior t (Int -> V.Image) -> m ()
line b = do
  dw <- displayWidth
  tellImages $ ffor2 (current dw) b \w f -> [f w]

-- | Ticks through 'spinnerFrames' while the given 'Dynamic' is 'True'.
spinner :: Base t m => Dynamic t Bool -> m (Dynamic t Int)
spinner active = do
  t0 <- liftIO getCurrentTime
  ticks <- switchHold never <=< networkView $ ffor active \case
    True -> void <$> tickLossy spinnerFrameLength t0
    False -> pure never
  foldDyn (\() i -> (i + 1) `mod` length spinnerFrames) 0 ticks

-- * Theme

-- | Every style the UI uses, from the reflex-vty 'Theme' it's shown in. Each is complete: the theme's styles for
-- particular things, such as titles, only say how those differ from its default, so they're laid over it.
data Palette = Palette
  { base :: Style
  -- ^ Plain text
  , title :: Style
  -- ^ The top bar, commands, and the selected row's marker
  , link :: Style
  , ok :: Style
  , busy :: Style
  , warn :: Style
  , err :: Style
  , dim :: Style
  -- ^ Secondary text
  , muted :: Style
  -- ^ Separators and placeholders
  , button :: Style
  -- ^ What may be clicked
  , selected :: Style -> Style
  -- ^ The selected row
  }

themeToPalette :: RV.Theme -> Palette
themeToPalette t =
  Palette
    { base
    , title = base `inherit` t._theme_title
    , link = base `inherit` t._theme_link
    , ok = base `inherit` t._theme_success
    , busy = base `inherit` t._theme_info
    , warn = base `inherit` t._theme_warning
    , err = base `inherit` t._theme_error
    , dim = base `inherit` t._theme_muted
    , muted = base `inherit` t._theme_border
    , button = base `inherit` t._theme_buttonUnfocused
    , selected = \s -> s `inherit` t._theme_selection
    }
  where
    base = t._theme_default

-- | The palette for the ambient theme.
palette :: Base t m => m (Behavior t Palette)
palette = fmap themeToPalette <$> RV.theme

data Theme
  = DefTheme
  | DarkTheme
  | CharmTheme
  | DraculaTheme
  | NordTheme
  | ZenburnTheme
  | GruvboxTheme
  deriving (Bounded, Enum, Eq, Show)
themeName :: Theme -> Text
themeName = \case
  DefTheme -> "default"
  DarkTheme -> "dark"
  CharmTheme -> "charm"
  DraculaTheme -> "dracula"
  NordTheme -> "nord"
  ZenburnTheme -> "zenburn"
  GruvboxTheme -> "gruvbox"
getTheme :: Theme -> RV.Theme
getTheme = \case
  DefTheme -> defTheme
  DarkTheme -> darkTheme
  CharmTheme -> charmTheme
  DraculaTheme -> draculaTheme
  NordTheme -> nordTheme
  ZenburnTheme -> zenburnTheme
  GruvboxTheme -> gruvboxTheme
nextTheme :: Theme -> Theme
nextTheme v = if v == maxBound then minBound else succ v

-- * Misc

statusColour :: Palette -> Status -> Style
statusColour pal = \case
  Starting _; Loading _; Running; Waiting WaitingBrowserBootGHCI -> pal.busy
  Exited (ExitFailure _) -> pal.err
  Waiting _; Exited _ -> pal.dim
  Failed; Crashed _ -> pal.err
  Ready _ -> pal.ok
statusIcon :: Int -> Status -> Text
statusIcon f = \case
  Starting _; Loading _; Running; Waiting WaitingBrowserBootGHCI -> T.singleton $ spinnerFrames !! f
  Exited (ExitFailure _) -> "⊘"
  Waiting _; Exited _ -> "◌"
  Failed -> "✖"
  Ready _ -> "●"
  Crashed _ -> "■"

spinnerFrames :: [Char]
spinnerFrames = "⣾⣽⣻⢿⡿⣟⣯⣷"
spinnerFrameLength :: NominalDiffTime
spinnerFrameLength = 0.08
