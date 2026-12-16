-- | A terminal UI for "Ob.Dev".
module Ob.Dev.TUI (tui) where

import Control.Monad
import Control.Monad.Fix
import Control.Monad.IO.Class
import Data.Foldable
import Data.Functor
import Data.IORef
import Data.Map qualified as Map
import Data.Maybe
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Zipper (TextAlignment (..), dropWidth, takeWidth, textWidth)
import Data.Time
import Graphics.Vty qualified as V
import Ob.Dev
import Reflex
import Reflex.Network
import Reflex.Process.GHCi
import Reflex.Vty hiding (Input (..))
import System.Directory
import System.Exit
import System.FilePath

type Widget t m =
  ( Adjustable t m
  , MonadFix m
  , MonadHold t m
  , MonadIO (Performable m)
  , MonadIO m
  , NotReady t m
  , PerformEvent t m
  , PostBuild t m
  , TriggerEvent t m
  , HasDisplayRegion t m
  , HasFocus t m
  , HasFocusReader t m
  , HasImageWriter t m
  , HasInput t m
  , HasLayout t m
  , HasTheme t m
  )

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
  withProcessGroups \groups -> mainWidget def $ initManager_ do
    cwd <- liftIO getCurrentDirectory
    inp <- input
    let pressed k = fforMaybe inp \case
          V.EvKey k' [] | k' == k -> Just ()
          _ -> Nothing
        char = pressed . V.KChar
    tabNavigation
    view <- foldDyn (const nextView) NormalView (char 'v')
    d <-
      dev
        groups
        cfg
        Input
          { -- A fallback for when watching for changes misses something, hence only in the debug view.
            reload = gate ((== DebugView) <$> current view) (char 'r')
          , quit = char 'q'
          }
    let statuses = zipDynWith (,) d.frontend.status d.backend.status
    frame <- spinner $ (\(f, b) -> isBusy f || isBusy b) <$> statuses

    col do
      grout (fixed 1) $ header (T.pack $ takeFileName cwd) view frame d
      void . networkView $
        view <&> \case
          NormalView -> overview cwd frame inp d
          DebugView -> transcripts d
      grout (fixed 1) $ footer view d
    performEvent_ $ liftIO (writeIORef finished True) <$ d.done
    pure d.done
  asked <- readIORef finished
  unless asked $ exitWith $ ExitFailure 1

-- * Overview

overview :: Widget t m => FilePath -> Dynamic t Int -> Event t V.Event -> Dev t -> m ()
overview cwd frame inp d = do
  grout (fixed 4) $ row do
    grout flex $ card "Frontend" frame d.frontend.status
    grout flex $ card "Backend" frame d.backend.status
  grout flex $ diagnosticsPanel cwd inp d

-- | A session's status, in a box coloured to match.
card :: Widget t m => Text -> Dynamic t Int -> Dynamic t Status -> m ()
card title frame status = do
  -- Unchanged statuses don't rebuild the detail line, which would restart its timer.
  status' <- holdUniqDyn status
  panel (pure title) (statusColour <$> status) do
    grout (fixed 1) . styledText TextAlignment_Left (current $ withBold . fg . statusColour <$> status) . current $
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
        styledText TextAlignment_Left (pure $ fg dim) . current $ (\n -> "  " <> T.show (n :: Int) <> "s") <$> seconds
      Loading (Just p) -> progressBar p
      s ->
        styledText
          TextAlignment_Left
          ( pure . fg $ case s of
              Crashed _; Exited (ExitFailure _) -> err
              _ -> dim
          )
          ( pure $
              "  " <> case s of
                Starting (Just l) -> l
                Failed -> "See diagnostics panel"
                Crashed e -> e
                Exited (ExitFailure c) -> T.show c
                _ -> ""
          )

-- | A gradient-filled bar, à la reflex-vty's progress example.
progressBar :: Widget t m => Progress -> m ()
progressBar p = line . pure $ \w ->
  let label = render (fg dim) . T.pack $ "  " <> show p._progress_index <> "/" <> show p._progress_total
      barW = max 1 (w - 2 - V.imageWidth label)
      filled = round @Double $ fromIntegral barW * fromIntegral p._progress_index / fromIntegral (max 1 p._progress_total)
      cell i
        | i < filled = render (fg $ sampleGradient1D grad (fromIntegral i / fromIntegral (max 1 (barW - 1)))) "█"
        | otherwise = render (fg muted) "░"
  in V.horizCat $ render def "  " : map cell [0 .. barW - 1] <> [label]
  where
    grad = gradient1D [(0, busy), (1, ok)]

-- * Diagnostics

diagnosticsPanel :: Widget t m => FilePath -> Event t V.Event -> Dev t -> m ()
diagnosticsPanel cwd inp d = do
  let diagnostics = Map.toList <$> d.diagnostics
      n = length <$> diagnostics
      moved = fforMaybe inp \case
        V.EvKey k [] | k `elem` [V.KUp, V.KChar 'k'] -> Just (- 1)
        V.EvKey k [] | k `elem` [V.KDown, V.KChar 'j'] -> Just (+ 1)
        _ -> Nothing
  -- The diagnostic last moved to. Should it go away, the selection moves to where it was in the list.
  -- A diagnostic is identified by all of it, including its location, so an edit above it that moves it makes it
  -- a new one, and the selection falls back to its position. There's no principled notion of "the same diagnostic"
  -- after an edit, so this is good enough for now.
  rec chosen <-
        holdDyn Nothing $
          attachWithMaybe
            (\(i, ds) f -> if Map.null ds then Nothing else Just . Just . fst $ Map.elemAt (clamp ds (f i)) ds)
            (current $ zipDynWith (,) selected d.diagnostics)
            moved
      let selected = ffor2 chosen d.diagnostics \c ds ->
            clamp ds $ case c >>= flip Map.lookupGE ds of
              Just (diag, _) -> Map.findIndex diag ds
              Nothing -> if isJust c then Map.size ds else 0
  let title = ffor diagnostics \ds ->
        let errors = length $ filter (isError . fst) ds
        in "Diagnostics" <> case (errors, length ds - errors) of
             (0, 0) -> ""
             (e, w) -> " · " <> T.intercalate " · " (catMaybes [plural "error" e, plural "warning" w])
      colour = ffor diagnostics \ds ->
        if any (isError . fst) ds then err else if null ds then muted else warn
  let settled = ffor2 d.frontend.status d.backend.status \f b ->
        not $ any (\s -> isBusy s || isWaiting s) [f, b]
      isWaiting = \case
        Waiting _ -> True
        _ -> False
  panel title colour . void . networkView $
    ffor (zipDynWith (,) (null <$> diagnostics) settled) \case
      (True, done) -> do
        grout flex blank
        grout (fixed 1) $
          if done
            then styledText TextAlignment_Center (pure $ fg ok) (pure "✓ All good")
            else blank
        grout flex blank
      (False, _) -> do
        dh <- displayHeight
        -- List takes up at most half of the diagnostics panel, leaving the rest for the selected one's detail.
        let listHeight = zipDynWith (\h total -> max 1 $ min total (h `div` 2)) dh n
            -- First row shown: keeps the selection in view
            start = do
              h <- listHeight
              i <- selected
              total <- n
              pure $ max 0 $ min (total - h) (i - h `div` 2)
        void . networkView $ ffor listHeight \h ->
          for_ [0 .. h - 1] \slot -> grout (fixed 1) . line . current $ do
            i <- (+ slot) <$> start
            sel <- selected
            ds <- diagnostics
            pure case drop i ds of
              (diag, cs) : _ -> diagnosticRow cwd (i == sel) diag cs
              [] -> const V.emptyImage
        grout (fixed 1) blank
        grout flex . void . networkView $
          ffor (zipDynWith (\i ds -> fst <$> listToMaybe (drop i ds)) selected diagnostics) \case
            Nothing -> blank
            Just diag -> diagnosticDetail cwd diag
  where
    clamp ds = max 0 . min (Map.size ds - 1)
    plural word = \case
      0 -> Nothing
      1 -> Just $ "1 " <> word
      k -> Just $ T.show k <> " " <> word <> "s"

diagnosticRow :: FilePath -> Bool -> Diagnostic -> Set.Set Component -> Int -> V.Image
diagnosticRow cwd sel diag components w =
  spansImage w $
    map
      (first' bg)
      [ (fg (if sel then accent else muted), if sel then "▌" else " ")
      , severityIcon diag
      , (fg muted, T.unwords (map abbreviate (toList components)) <> "  ")
      , (fg dim, location cwd diag <> "  ")
      , (def, summary diag)
      ]
  where
    bg s = if sel then withBackground (fromRGB selection) s else s
    first' f (a, t) = (f a, t)
    abbreviate = \case
      Frontend -> "FE"
      Backend -> "BE"

diagnosticDetail :: Widget t m => FilePath -> Diagnostic -> m ()
diagnosticDetail cwd diag = do
  grout (fixed 1) . line . pure . flip spansImage $
    [ severityIcon diag
    , (withHyperlink ("file://" <> T.pack (maybe "" (._span_file) diag._diagnostic_span)) (fg dim), location cwd diag)
    ]
      <> [ (fg muted, "  ")
         | not (null codeLink)
         ]
      <> codeLink
  grout flex . row $ do
    grout (fixed 2) blank
    grout flex
      $ richText (RichTextConfig $ pure V.defAttr) . pure
      $ T.intercalate "\n\n" (diag._diagnostic_message <> map ("Hint: " <>) diag._diagnostic_hints)
  where
    codeLink =
      [ (withHyperlink (errorCodeUrl c) (fg accent), "GHC-" <> T.justifyRight 5 '0' (T.show c))
      | Just c <- [diag._diagnostic_code]
      ]
        <> [(fg muted, "  -W" <> f) | f <- take 1 diag._diagnostic_flags]

severityIcon :: Diagnostic -> (Style, Text)
severityIcon diag
  | isError diag = (fg err, "✖ ")
  | otherwise = (fg warn, "▲ ")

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
-- separately, both down and, for long lines, sideways. Tab, or a click, moves between them.
transcripts :: Widget t m => Dev t -> m ()
transcripts d = do
  pb <- getPostBuild
  grout flex $ row do
    (frontend, ()) <- tile' flex $ transcript "Frontend" d.frontend
    tile flex $ transcript "Backend" d.backend
    -- Keys only reach the focused pane, so start with one
    requestFocus $ Refocus_Id frontend <$ pb

transcript :: Widget t m => Text -> Session t -> m ()
transcript title s = do
  focused <- focus
  panel' (pure title) (statusColour <$> s.status) (current $ (\f -> if f then thickBoxStyle else roundedBoxStyle) <$> focused) do
    -- Measured here, outside 'scrollable', whose content gets a region as tall as it likes
    h <- displayHeight
    inp <- input
    let pressed k = fforMaybe inp \case
          V.EvKey k' [] | k' == k -> Just ()
          _ -> Nothing
        halfPage = max 1 . (`div` 2) <$> current h
        rows = transcriptRows <$> s.transcript
    grout flex . void $
      scrollable
        ScrollableConfig
          { _scrollableConfig_scrollBy =
              leftmost [negate <$> tag halfPage (pressed V.KPageUp), tag halfPage (pressed V.KPageDown)]
          , _scrollableConfig_scrollTo =
              leftmost [ScrollPos_Top <$ pressed V.KHome, ScrollPos_Bottom <$ pressed V.KEnd]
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
                leftmost
                  [ subtract <$> tag step (pressed V.KLeft)
                  , (+) <$> tag step (pressed V.KRight)
                  ]
              -- No further than shows the end of the widest row
              maxLeft = zipDynWith (\rs w' -> max 0 $ maximum (0 : map spansWidth rs) - w') rows w
          -- Columns scrolled sideways, as of the last move: the width may since have grown
          rec left <- holdDyn 0 $ attachWith (\(m, l) f -> max 0 . min m $ f l) (current $ zipDynWith (,) maxLeft left) moves
          -- Every row one line tall, even when scrolled past its end: an empty image has no height, so 'V.vertCat'
          -- would close the gap, pulling later rows up, and 'scrollable' would count fewer lines.
          tellImages $
            ffor3 (current w) (current $ zipDynWith min maxLeft left) (current rows) \w' l rs ->
              [V.vertCat $ map (V.resizeHeight 1 . spansImage w' . dropSpans l) rs]
          pure (() <$ updated rows, ())

transcriptRows :: Transcript -> [Spans]
transcriptRows = concatMap block . Map.elems
  where
    block b =
      [ [(fg accent, "› "), (withBold (fg accent), fromMaybe "(startup)" b.command)]
      ]
        <> [ [(fg muted, "  … " <> T.show b.dropped <> " earlier lines")]
           | b.dropped > 0
           ]
        <> [ [(fg muted, "  "), (attr stream, expandTabs l)]
           | (stream, l) <- toList b.recent
           ]
    attr = \case
      Stream_Stdout -> def
      Stream_Stderr -> fg stderrText

-- * Chrome

header :: Widget t m => Text -> Dynamic t View -> Dynamic t Int -> Dev t -> m ()
header project view frame d = row do
  grout flex . styledText TextAlignment_Left (pure . withBold $ fg accent) . current $
    ffor view \v ->
      (" " <>) . T.intercalate " · " $
        ["ob", project] <> case v of
          NormalView -> []
          DebugView -> ["Debug"]
  grout flex . styledText TextAlignment_Right (current $ fst <$> overall) . current $ snd <$> overall
  where
    overall = do
      f <- d.frontend.status
      b <- d.backend.status
      ds <- d.diagnostics
      q <- d.quitting
      i <- frame
      let errors = length . filter isError $ Map.keys ds
      pure
        if
          | q -> (fg dim, "Quitting…")
          | errors > 0 -> (withBold (fg err), "✖ " <> T.show errors <> if errors == 1 then " error" else " errors")
          | isBusy f || isBusy b -> (fg busy, T.singleton (spinnerFrames !! i) <> " Working")
          | Ready _ <- f, Ready _ <- b -> (withBold (fg ok), "● Ready")
          | otherwise -> (fg dim, "○ Idle")

footer :: Widget t m => Dynamic t View -> Dev t -> m ()
footer view d = styledText TextAlignment_Left (current $ (\q -> fg if q then busy else dim) <$> d.quitting) . current $ do
  v <- view
  q <- d.quitting
  pure
    if q
      then " Waiting for GHCi to exit · q again to force"
      else
        (" " <>) . T.intercalate "  ·  " . map (\(k, what) -> k <> " " <> what) $
          [("v", "view"), ("q", "quit")] <> case v of
            NormalView -> []
            DebugView -> [("r", "reload")]

-- | A box with a coloured border and title.
panel :: Widget t m => Dynamic t Text -> Dynamic t RGB -> m a -> m a
panel title colour = panel' title colour (pure roundedBoxStyle)

-- | Like 'panel', in a given style.
panel' :: Widget t m => Dynamic t Text -> Dynamic t RGB -> Behavior t BoxStyle -> m a -> m a
panel' title colour style child = do
  outer <- theme
  localTheme (\t -> (\c th -> th {_theme_default = withForeground (fromRGB c) def}) <$> current colour <*> t)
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
  let i = render s (takeWidth w t)
  in i V.<|> spansImage (w - V.imageWidth i) rest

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
spinner :: Widget t m => Dynamic t Bool -> m (Dynamic t Int)
spinner active = do
  t0 <- liftIO getCurrentTime
  ticks <- switchHold never <=< networkView $ ffor active \case
    True -> void <$> tickLossy spinnerFrameLength t0
    False -> pure never
  foldDyn (\() i -> (i + 1) `mod` length spinnerFrames) 0 ticks

-- * Misc

statusColour :: Status -> RGB
statusColour = \case
  Starting _; Loading _; Running; Waiting WaitingBrowserBootGHCI -> busy
  Exited (ExitFailure _) -> err
  Waiting _; Exited _ -> dim
  Failed; Crashed _ -> err
  Ready _ -> ok
statusIcon :: Int -> Status -> Text
statusIcon f = \case
  Starting _; Loading _; Running; Waiting WaitingBrowserBootGHCI -> T.singleton $ spinnerFrames !! f
  Exited (ExitFailure _) -> "⊘"
  Waiting _; Exited _ -> "◌"
  Failed -> "✖"
  Ready _ -> "●"
  Crashed _ -> "■"

fg :: RGB -> Style
fg c = withForeground (fromRGB c) def

-- Every colour the UI uses.
accent, ok, busy, warn, err, dim, muted, selection, stderrText :: RGB
accent = RGB 0 200 230 -- Links, and the top bar
ok = RGB 80 220 120
busy = RGB 90 140 255 -- Something in progress
warn = RGB 250 200 60
err = RGB 255 90 90
dim = RGB 140 140 160 -- Secondary text
muted = RGB 90 90 105 -- Separators and placeholders
selection = RGB 38 40 52 -- Behind the selected row
stderrText = RGB 230 160 120

spinnerFrames :: [Char]
spinnerFrames = "⣾⣽⣻⢿⡿⣟⣯⣷"
spinnerFrameLength :: NominalDiffTime
spinnerFrameLength = 0.08
