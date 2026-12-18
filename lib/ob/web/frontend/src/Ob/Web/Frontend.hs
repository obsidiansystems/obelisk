{-# LANGUAGE MultilineStrings #-}

-- | @ob --web@'s page: a web UI for "Ob.Dev", as "Ob.Dev.TUI" is a terminal one. It only shows what the backend sends
-- over the websocket (see "Ob.Web.Protocol"), and sends back what the user asks for.
module Ob.Web.Frontend (frontend) where

import Control.Monad
import Control.Monad.Fix
import Control.Monad.IO.Class
import Data.Foldable
import Data.Functor ((<&>))
import Data.List (findIndex)
import Data.Map qualified as Map
import Data.Maybe
import Data.Set (Set)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time
import Data.Traversable
import GHCJS.DOM.DocumentOrShadowRoot (getActiveElement)
import GHCJS.DOM.Element (getTagName)
import GHCJS.DOM.EventM (event, on, preventDefault)
import GHCJS.DOM.GlobalEventHandlers (keyDown)
import GHCJS.DOM.HTMLElement (blur)
import GHCJS.DOM.HTMLTextAreaElement qualified as TextArea
import GHCJS.DOM.KeyboardEvent (getAltKey, getCtrlKey, getKey, getMetaKey, getShiftKey)
import GHCJS.DOM.Types qualified as DOM
import Language.Javascript.JSaddle (MonadJSM, liftJSM, obj, (#), (<#))
import Ob.Web.Protocol qualified as P
import Ob.Web.Route
import Obelisk.Frontend
import Obelisk.Route
import Reflex.Dom.Core hiding (Client, Key, preventDefault)
import System.FilePath (makeRelative)

frontend :: Frontend (R FrontendRoute)
frontend =
  Frontend
    { _frontend_head = do
        el "title" $ text "ob"
        elAttr "meta" ("name" =: "viewport" <> "content" =: "width=device-width, initial-scale=1") blank
        el "style" $ text css
    , _frontend_body = prerender_ (elClass "div" "connecting" $ text "Connecting to ob…") app
    }

-- | What the page has, once it's running in the browser.
type Client t m =
  ( DomBuilder t m
  , DomBuilderSpace m ~ GhcjsDomSpace
  , HasDocument m
  , MonadFix m
  , MonadHold t m
  , MonadJSM (Performable m)
  , MonadJSM m
  , PerformEvent t m
  , PostBuild t m
  , TriggerEvent t m
  )

-- | Connects, and once the backend has sent its state, shows it.
app :: Client t m => m ()
app = do
  protocol <- getLocationProtocol
  host <- getLocationHost
  let url =
        (if protocol == "https:" then "wss://" else "ws://")
          <> host
          <> renderBackendRoute checkedFullRouteEncoder (BackendRoute_WebSocket :/ ())
  rec ws <- jsonWebSocket url def {_webSocketConfig_send = pure <$> requests, _webSocketConfig_reconnect = False}
      let received = fmapMaybe id $ _webSocket_recv ws
      state <- foldDyn P.applyUpdate P.initialState received
      closed <- holdDyn False $ True <$ _webSocket_close ws
      keys <- globalKeys
      firstUpdate <- headE received
      requests <-
        fmap switchDyn
          . widgetHold (never <$ elClass "div" "connecting" (text "Connecting to ob…"))
          $ ui state closed keys <$ firstUpdate
  pure ()

-- * Keys

-- | What a key or a button can do.
data Action
  = SwitchView
  | Help
  | Quit
  | CycleTheme
  | Reload
  | SelectUp
  | SelectDown
  | Close
  deriving (Eq, Show)

data View = NormalView | DebugView
  deriving (Eq, Show)

-- | The keys, as of the view, for dispatch and for help alike: what each does, which keys do it, what it's called.
bindings :: View -> [(Action, [Text], Text)]
bindings view =
  [ (SwitchView, ["v"], "view")
  , (Help, ["?"], "help")
  , (Quit, ["q"], "quit")
  , (CycleTheme, ["t"], "theme")
  ]
    <> case view of
      NormalView -> [(SelectUp, ["ArrowUp", "k"], "previous diagnostic"), (SelectDown, ["ArrowDown", "j"], "next diagnostic")]
      -- A fallback for when watching for changes misses something, hence only in the debug view.
      DebugView -> [(Reload, ["r"], "reload")]
    <> [(Close, ["Escape"], "close / stop typing")]

-- | Those the footer has buttons for.
inFooter :: Action -> Bool
inFooter = (`elem` [SwitchView, Help, Quit, CycleTheme, Reload])

-- | Any key may be typed into the REPL, so nothing but Escape does anything meanwhile.
keyAction :: View -> (Text, Bool) -> Maybe Action
keyAction view (k, typing)
  | typing = if k == "Escape" then Just Close else Nothing
  | otherwise = listToMaybe [a | (a, ks, _) <- bindings view, k `elem` ks]

-- | Keys pressed anywhere in the page, without modifiers but Shift, and whether typing into a text field at the time.
globalKeys :: Client t m => m (Event t (Text, Bool))
globalKeys = do
  doc <- askDocument
  fmap (fmapMaybe id) . wrapDomEvent doc (`on` keyDown) $ do
    e <- event
    k <- getKey e
    modified <- or <$> sequence [getCtrlKey e, getMetaKey e, getAltKey e]
    active <- getActiveElement doc
    tagName <- maybe (pure "") getTagName active
    let typing = tagName `elem` ["TEXTAREA", "INPUT" :: Text]
    -- Not to scroll the page as well as the selection
    when (not typing && not modified && k `elem` ["ArrowUp", "ArrowDown" :: Text]) preventDefault
    pure if modified then Nothing else Just (k, typing)

onAction :: Reflex t => Action -> Event t Action -> Event t ()
onAction a = void . ffilter (== a)

-- * Layout

ui :: Client t m => Dynamic t P.State -> Dynamic t Bool -> Event t (Text, Bool) -> m (Event t P.Request)
ui state closed keys = do
  rec view <- foldDyn (const nextView) NormalView $ onAction SwitchView actions
      theme <- foldDyn (const nextTheme) minBound $ onAction CycleTheme actions
      helpOpen <-
        foldDyn ($) False $ mergeWith (.) [not <$ onAction Help actions, const False <$ onAction Close actions]
      let actions = leftmost [attachWithMaybe keyAction (current view) keys, clicked]
          busy = (\s -> P.isBusy s.frontend || P.isBusy s.backend) <$> state
      frame <- spinner busy
      (evaluated, clicked) <- elDynAttr "div" ((\t -> "class" =: ("ob theme-" <> themeName t)) <$> theme) do
        header state view frame
        e <- elDynAttr "main" (hiddenUnless (== NormalView) <$> view) $ overview state frame actions
        elDynAttr "main" (hiddenUnless (== DebugView) <$> view) $ transcripts state
        c <- footer view theme
        h <- helpDialog view helpOpen
        q <- quitDialog state closed
        disconnectedDialog state closed
        pure (e, leftmost [c, h, q])
  pure $
    leftmost
      [ P.Request_Quit <$ onAction Quit actions
      , P.Request_Reload <$ onAction Reload actions
      , P.Request_Evaluate <$> evaluated
      ]
  where
    nextView = \case
      NormalView -> DebugView
      DebugView -> NormalView
    hiddenUnless p v = "class" =: ("view" <> if p v then "" else " hidden")

header :: Client t m => Dynamic t P.State -> Dynamic t View -> Dynamic t Int -> m ()
header state view frame = el "header" do
  elClass "span" "title" . dynText $
    ffor2 state view \s v ->
      T.intercalate " · " $
        ["ob", T.pack . lastSegment $ T.unpack s.directory] <> case v of
          NormalView -> []
          DebugView -> ["Debug"]
  let overall = ffor2 state frame \s i ->
        let errors = length . filter (P.isError . fst) $ s.diagnostics
        in if
             | errors > 0 -> ("err bold", "✖ " <> plural "error" errors)
             | P.isBusy s.frontend || P.isBusy s.backend -> ("busy", T.singleton (spinnerFrames !! i) <> " Working")
             | P.Ready _ <- s.frontend, P.Ready _ <- s.backend -> ("ok bold", "● Ready")
             | otherwise -> ("dim", "○ Idle")
  elDynAttr "span" (("class" =:) . ("overall " <>) . fst <$> overall) $ dynText $ snd <$> overall
  where
    lastSegment = reverse . takeWhile (/= '/') . reverse . dropWhileEnd' (== '/')
    dropWhileEnd' p = reverse . dropWhile p . reverse

-- | Buttons for the keys most often wanted, reporting those clicked, and on the right the theme, unless it's the
-- default.
footer :: Client t m => Dynamic t View -> Dynamic t Theme -> m (Event t Action)
footer view theme = el "footer" do
  clicked <- fmap (switchDyn . fmap leftmost) . el "span" . simpleList ((\v -> [b | b@(a, _, _) <- bindings v, inFooter a]) <$> view) $
    \b -> do
      (e, _) <- el' "button" do
        elClass "kbd" "" . dynText $ (\(_, ks, _) -> T.intercalate "/" (map keyName ks)) <$> b
        text " "
        dynText $ (\(_, _, h) -> h) <$> b
      pure $ tag ((\(a, _, _) -> a) <$> current b) $ domEvent Click e
  elClass "span" "dim" . dynText $ (\t -> if t == minBound then "" else themeName t) <$> theme
  pure clicked

-- | How a key is shown.
keyName :: Text -> Text
keyName = \case
  "ArrowUp" -> "↑"
  "ArrowDown" -> "↓"
  "Escape" -> "Esc"
  k -> k

-- * Dialogs

-- | Every key, in a dialog, which the help key opens, and closes again, as do Escape and a click outside it. Reports
-- clicks outside it.
helpDialog :: Client t m => Dynamic t View -> Dynamic t Bool -> m (Event t Action)
helpDialog view open = dialog open "Help" do
  el "table" . void . simpleList (bindings <$> view) $ \b -> el "tr" do
    el "td" . dynText $ (\(_, ks, _) -> T.intercalate " / " (map keyName ks)) <$> b
    el "td" . dynText $ (\(_, _, h) -> h) <$> b
  pure ()

-- | Once asked to quit, a dialog over everything else, as there's nothing left to do but wait for the sessions to exit,
-- or ask again, to kill them.
quitDialog :: Client t m => Dynamic t P.State -> Dynamic t Bool -> m (Event t Action)
quitDialog state closed =
  -- Not once the connection has gone, as then there's nothing more to wait for.
  fmap (Quit <$) . dialogWith False (zipDynWith (\s c -> s.quitting && not c) state closed) "Quitting" $ do
    elClass "p" "busy" $ text "Waiting for GHCi to exit"
    (e, _) <- el' "button" $ elClass "kbd" "" (text "q") *> text " again to force"
    pure $ domEvent Click e

-- | Once the connection has gone, that there's nothing more to show.
disconnectedDialog :: Client t m => Dynamic t P.State -> Dynamic t Bool -> m ()
disconnectedDialog state closed =
  void . dialogWith False closed "Disconnected" $
    elClass "p" "dim" . dynText $
      ffor state \s -> if s.done then "ob has exited." else "Lost the connection to ob."

-- | A dialog over the page while open, reporting clicks outside it.
dialog :: Client t m => Dynamic t Bool -> Text -> m () -> m (Event t Action)
dialog open title content = do
  (outside, ()) <- dialogWith' True open title content
  pure $ Close <$ outside

dialogWith :: Client t m => Bool -> Dynamic t Bool -> Text -> m a -> m a
dialogWith dismissable open title content = snd <$> dialogWith' dismissable open title content

dialogWith' :: Client t m => Bool -> Dynamic t Bool -> Text -> m a -> m (Event t (), a)
dialogWith' dismissable open title content =
  elDynAttr "div" ((\o -> "class" =: ("overlay" <> if o then "" else " hidden")) <$> open) do
    (backdrop, _) <- elClass' "div" "backdrop" blank
    a <- elClass "div" "dialog" do
      el "h2" $ text title
      content
    pure (if dismissable then domEvent Click backdrop else never, a)

-- * Overview

-- | The sessions' statuses, their diagnostics, and the REPL, reporting what's entered there.
overview :: Client t m => Dynamic t P.State -> Dynamic t Int -> Event t Action -> m (Event t Text)
overview state frame actions = do
  elClass "div" "cards" do
    card "Frontend" frame $ (.frontend) <$> state
    card "Backend" frame $ (.backend) <$> state
  elClass "div" "panes" do
    diagnosticsPanel state $
      fmapMaybe (\case SelectUp -> Just -1; SelectDown -> Just 1; _ -> Nothing) actions
    evaluationPanel state

-- | A session's status, in a box coloured to match.
card :: Client t m => Text -> Dynamic t Int -> Dynamic t P.Status -> m ()
card title frame status = do
  -- Unchanged statuses don't rebuild the detail line, which would restart its timer.
  status' <- holdUniqDyn status
  elDynAttr "section" (("class" =:) . ("card " <>) . statusClass <$> status') do
    el "h2" $ text title
    elClass "div" "status" . dynText $ zipDynWith (\f s -> statusIcon f s <> " " <> statusText s) frame status'
    elClass "div" "detail" . dyn_ $
      status' <&> \case
        -- No sign of progress from the browser, so at least show that time is passing.
        P.Waiting P.WaitingBrowserBootGHCI -> do
          t0 <- liftIO getCurrentTime
          seconds <- count =<< tickLossy 1 t0
          elClass "span" "dim" . dynText $ (\n -> T.show (n :: Int) <> "s") <$> seconds
        P.Waiting (P.WaitingOpenBrowserFailed u) -> appLink u
        P.Loading (Just p) -> progressBar p
        P.Ready (Just u) -> appLink u
        P.Starting (Just l) -> elClass "span" "dim" $ text l
        P.Failed -> elClass "span" "dim" $ text "See diagnostics panel"
        P.Crashed e -> elClass "pre" "err" $ text e
        P.Exited c | c /= 0 -> elClass "span" "err" $ text $ "Exit code " <> T.show c
        _ -> blank
  where
    appLink u = elAttr "a" ("href" =: u <> "target" =: "_blank") $ text u
    statusText = \case
      P.Waiting reason ->
        "Waiting for " <> case reason of
          P.WaitingBackendStart -> "backend"
          P.WaitingBrowserBootGHCI -> "browser to boot GHCi"
          P.WaitingOpenBrowserFailed _ -> "you to open the app (automatic browser opening failed)"
          P.WaitingFrontendAddress -> "frontend"
      P.Starting _ -> "Starting GHCi"
      P.Loading Nothing -> "Reloading"
      P.Loading (Just _) -> "Compiling"
      P.Failed -> "Failed to compile"
      P.Running -> "Starting Obelisk app"
      P.Ready _ -> "Ready"
      P.Crashed _ -> "Crashed"
      P.Exited _ -> "Exited"

-- | A bar, filling up as modules are compiled.
progressBar :: Client t m => P.Progress -> m ()
progressBar p = elClass "div" "progress" do
  elClass "div" "track" $
    elAttr "div" ("class" =: "bar" <> "style" =: ("width: " <> T.show percent <> "%")) blank
  elClass "span" "dim" . text $ T.show p.index <> "/" <> T.show p.total
  where
    percent = (100 * p.index) `div` max 1 p.total

-- * REPL

-- | Expressions evaluated in the frontend's session, and what came of them, above a field to type more into,
-- reporting those entered there.
evaluationPanel :: Client t m => Dynamic t P.State -> m (Event t Text)
evaluationPanel state = elClass "section" "panel repl" do
  el "h2" $ text "REPL"
  scrolling . void . listWithKey ((.evaluations) <$> state) $ \_ e -> dyn_ . fmap evaluation =<< holdUniqDyn e
  elClass "div" "prompt" do
    elClass "span" "caret" $ text "›"
    rec ta <-
          textAreaElement $
            def
              & initialAttributes
                .~ ( "rows" =: "1"
                       <> "placeholder" =: "Evaluate in the frontend's session (Shift+Enter for a new line)"
                       <> "spellcheck" =: "false"
                   )
              -- As tall as what's typed
              & modifyAttributes
                .~ (("rows" =:) . Just . T.show . length . T.splitOn "\n" <$> leftmost [updated (value ta), "" <$ submitted])
        let raw = _textAreaElement_raw ta
        typed <- wrapDomEvent raw (`on` keyDown) do
          e <- event
          k <- getKey e
          shift <- getShiftKey e
          if k == ("Enter" :: Text) && not shift
            then preventDefault *> fmap ((k,) . Just) (takeValue raw)
            else pure (k, Nothing)
        performEvent_ $ blur raw <$ ffilter ((== "Escape") . fst) typed
        (run, _) <- el' "button" $ text "Run"
        clicked <- performEvent $ takeValue raw <$ domEvent Click run
        let submitted = ffilter (not . T.null . T.strip) $ leftmost [fmapMaybe snd typed, clicked]
    pure submitted

-- | What's typed, taken and cleared there and then, from the element rather than its 'value', which only catches up
-- with what's typed once the events before have been through the network: Enter, pressed right after some typing, might
-- otherwise submit what was there before it, and clearing it once submitted wipe out whatever was typed right after.
takeValue :: MonadJSM m => DOM.HTMLTextAreaElement -> m Text
takeValue e = liftJSM do
  v <- TextArea.getValue e
  unless (T.null $ T.strip v) $ TextArea.setValue e ("" :: Text)
  pure v

-- | Each expression, then what it wrote.
evaluation :: DomBuilder t m => P.Evaluation -> m ()
evaluation e = elClass "div" "evaluation" do
  command e.expression
  for_ e.outputLines \case
    P.EvaluationOutput s l -> elClass "pre" ("output " <> streamClass s) $ text l
    P.EvaluationDiagnostic d -> elClass "div" "output diagnostic" do
      severityIcon d
      el "pre" . text $ T.intercalate "\n" d.message
  unless e.finished $ elClass "div" "dim output" $ text "…"

-- | A command, after a prompt.
command :: DomBuilder t m => Text -> m ()
command c = elClass "div" "command" do
  elClass "span" "caret" $ text "›"
  el "pre" $ text c

-- | A pane that keeps its end in view as it grows, unless scrolled away from it.
scrolling :: DomBuilder t m => m a -> m a
scrolling = elClass "div" "scroll" . elClass "div" "content"

-- * Diagnostics

-- | Diagnostics, keyed so that an edit elsewhere in a diagnostic's file that moves it leaves it the same one, so that
-- it stays selected: by all of it but its position, and how many before it share that.
type Key = ((FilePath, P.Diagnostic), Int)

keyed :: [(P.Diagnostic, Set P.Component)] -> [(Key, (P.Diagnostic, Set P.Component))]
keyed = snd . mapAccumL step Map.empty
  where
    step seen (d, cs) =
      let k = (maybe "" (.file) d.span, d {P.span = Nothing})
          i = Map.findWithDefault 0 k seen
      in (Map.insert k (i + 1) seen, ((k, i), (d, cs)))

-- | A list of the diagnostics, moving the selection by the given steps, above the selected one's detail.
diagnosticsPanel :: Client t m => Dynamic t P.State -> Event t Int -> m ()
diagnosticsPanel state moves = do
  let diagnostics = (.diagnostics) <$> state
      items = keyed <$> diagnostics
      cwd = T.unpack . (.directory) <$> state
      settled = ffor state \s -> not $ any (\st -> P.isBusy st || isWaiting st) [s.frontend, s.backend]
      title = ffor diagnostics \ds ->
        let errors = length $ filter (P.isError . fst) ds
        in T.intercalate " · " $
             "Diagnostics" : catMaybes [plural' "error" errors, plural' "warning" (length ds - errors)]
      colour = ffor diagnostics \ds ->
        if any (P.isError . fst) ds then "err" else if null ds then "muted" else "warn"
  -- The diagnostic last selected, and where, for the list to select again once it's back, or, should it have gone,
  -- whichever is in its place. Reloading a file drops its diagnostics until it's compiled again.
  rec remembered <- holdDyn Nothing $ Just <$> leftmost [picked, moved]
      let selected = zipDynWith resolve remembered items
          moved = attachWithMaybe move ((,) <$> current selected <*> current items) moves
      picked <- elDynAttr "section" (("class" =:) . ("panel diagnostics " <>) <$> colour) do
        el "h2" $ dynText title
        elDynAttr "div" (ffor2 diagnostics settled \ds s -> "class" =: ("all-good ok" <> if null ds && s then "" else " hidden")) $
          text "✓ All good"
        rows <- elClass "div" "diagnostic-list" . listWithKey (Map.fromList . zip [0 :: Int ..] <$> items) $ \_ item -> do
          item' <- holdUniqDyn item
          isSelected <- holdUniqDyn $ zipDynWith (\(k, _) s -> Just k == s) item' selected
          (e, _) <- elDynAttr' "div" ((\s -> "class" =: ("row" <> if s then " selected" else "")) <$> isSelected) $
            dyn_ $ diagnosticRow <$> cwd <*> item'
          performEvent_ $ scrollIntoView (_element_raw e) <$ ffilter id (updated isSelected)
          pure $ fst <$> tag (current item') (domEvent Click e)
        detail <- holdUniqDyn $ zipDynWith (\k xs -> flip lookup xs =<< k) selected items
        elClass "div" "detail" . dyn_ $ ffor2 cwd detail \c -> maybe blank (diagnosticDetail c . fst)
        pure . attachWith (\xs k -> (k, fromMaybe 0 $ findIndex ((== k) . fst) xs)) (current items) $
          switchDyn (leftmost . Map.elems <$> rows)
  pure ()
  where
    resolve r xs = case r of
      _ | null xs -> Nothing
      Just (k, i) -> Just if any ((== k) . fst) xs then k else fst $ xs !! min i (length xs - 1)
      Nothing -> fst <$> listToMaybe xs
    move (sel, xs) step = do
      guard . not $ null xs
      let i = maybe 0 (\k -> fromMaybe 0 $ findIndex ((== k) . fst) xs) sel
          i' = max 0 . min (length xs - 1) $ i + step
      pure (fst $ xs !! i', i')
    isWaiting = \case
      P.Waiting _ -> True
      _ -> False
    plural' w n = if n == 0 then Nothing else Just $ plural w n

diagnosticRow :: DomBuilder t m => FilePath -> (Key, (P.Diagnostic, Set P.Component)) -> m ()
diagnosticRow cwd (_, (d, components)) = do
  severityIcon d
  elClass "span" "components" . text $ T.unwords (map abbreviate $ toList components)
  elClass "span" "location dim" . text $ location cwd d
  elClass "span" "summary" . text $ summary d
  where
    abbreviate = \case
      P.Frontend -> "FE"
      P.Backend -> "BE"

diagnosticDetail :: DomBuilder t m => FilePath -> P.Diagnostic -> m ()
diagnosticDetail cwd d = do
  elClass "div" "heading" do
    severityIcon d
    elAttr "a" ("class" =: "dim" <> "href" =: ("file://" <> T.pack (maybe "" (.file) d.span))) . text $ location cwd d
    for_ d.code \c ->
      elAttr "a" ("class" =: "link" <> "href" =: P.errorCodeUrl c <> "target" =: "_blank") . text $
        "GHC-" <> T.justifyRight 5 '0' (T.show c)
    for_ (take 1 d.flags) \f -> elClass "span" "dim" . text $ "-W" <> f
  elClass "pre" "message" . text $ T.intercalate "\n\n" (d.message <> map ("Hint: " <>) d.hints)

severityIcon :: DomBuilder t m => P.Diagnostic -> m ()
severityIcon d
  | P.isError d = elClass "span" "icon err" $ text "✖"
  | otherwise = elClass "span" "icon warn" $ text "▲"

location :: FilePath -> P.Diagnostic -> Text
location cwd d = case d.span of
  Nothing -> "<no location>"
  Just s -> T.pack (makeRelative cwd s.file) <> ":" <> T.show s.start.line <> ":" <> T.show s.start.column

-- | The first line of a diagnostic's message.
summary :: P.Diagnostic -> Text
summary d = maybe "" (T.strip . T.takeWhile (/= '\n')) $ listToMaybe d.message

-- | Without moving it any further than shows it.
scrollIntoView :: MonadJSM m => DOM.Element -> m ()
scrollIntoView e = liftJSM do
  options <- obj
  (options <# ("block" :: Text)) ("nearest" :: Text)
  void $ e # ("scrollIntoView" :: Text) $ [options]

-- * Transcripts

-- | The debug view: each session's recent raw output, stdin and stdout and stderr interleaved.
transcripts :: Client t m => Dynamic t P.State -> m ()
transcripts state = elClass "div" "panes transcripts" do
  transcript "Frontend" P.Frontend (.frontend)
  transcript "Backend" P.Backend (.backend)
  where
    transcript title c status = elDynAttr "section" (("class" =:) . ("panel " <>) . statusClass . status <$> state) do
      el "h2" $ text title
      scrolling . void . listWithKey (Map.findWithDefault mempty c . (.transcripts) <$> state) $
        \_ b -> dyn_ . fmap block =<< holdUniqDyn b
    block b = elClass "div" "block" do
      elClass "div" "dim" . command $ fromMaybe "(startup)" b.command
      when (b.dropped > 0) . elClass "div" "dim output" . text $ "… " <> T.show b.dropped <> " earlier lines"
      for_ b.recent \(s, l) -> elClass "pre" ("output " <> streamClass s) $ text l

-- * Misc

streamClass :: P.Stream -> Text
streamClass = \case
  P.Stdout -> ""
  P.Stderr -> "warn"

statusClass :: P.Status -> Text
statusClass = \case
  P.Starting _; P.Loading _; P.Running; P.Waiting P.WaitingBrowserBootGHCI -> "busy"
  P.Exited c | c /= 0 -> "err"
  P.Waiting _; P.Exited _ -> "dim"
  P.Failed; P.Crashed _ -> "err"
  P.Ready _ -> "ok"

statusIcon :: Int -> P.Status -> Text
statusIcon f = \case
  P.Starting _; P.Loading _; P.Running; P.Waiting P.WaitingBrowserBootGHCI -> T.singleton $ spinnerFrames !! f
  P.Exited c | c /= 0 -> "⊘"
  P.Waiting _; P.Exited _ -> "◌"
  P.Failed -> "✖"
  P.Ready _ -> "●"
  P.Crashed _ -> "■"

plural :: Text -> Int -> Text
plural word = \case
  1 -> "1 " <> word
  n -> T.show n <> " " <> word <> "s"

-- | Ticks through 'spinnerFrames' while the given 'Dynamic' is 'True'.
spinner :: Client t m => Dynamic t Bool -> m (Dynamic t Int)
spinner active = do
  t0 <- liftIO getCurrentTime
  ticks <- switchHold never <=< dyn $ ffor active \case
    True -> void <$> tickLossy 0.08 t0
    False -> pure never
  foldDyn (\() i -> (i + 1) `mod` length spinnerFrames) 0 ticks

spinnerFrames :: [Char]
spinnerFrames = "⣾⣽⣻⢿⡿⣟⣯⣷"

-- * Theme

data Theme = Auto | Light | Dark | Dracula | Nord | Zenburn | Gruvbox
  deriving (Bounded, Enum, Eq, Show)

nextTheme :: Theme -> Theme
nextTheme t = if t == maxBound then minBound else succ t

themeName :: Theme -> Text
themeName = T.toLower . T.show

css :: Text
css =
  """
  :root { color-scheme: light dark; }
  .ob, .theme-light {
    --bg: #ffffff; --panel: #f6f7f9; --fg: #1f2328; --dim: #656d76; --muted: #d0d7de; --title: #0550ae;
    --link: #0969da; --ok: #1a7f37; --busy: #0969da; --warn: #9a6700; --err: #cf222e; --sel: #ddf4ff;
  }
  @media (prefers-color-scheme: dark) {
    .theme-auto {
      --bg: #0d1117; --panel: #161b22; --fg: #e6edf3; --dim: #8d96a0; --muted: #30363d; --title: #79c0ff;
      --link: #58a6ff; --ok: #3fb950; --busy: #58a6ff; --warn: #d29922; --err: #f85149; --sel: #1f2d3d;
    }
  }
  .theme-dark {
    --bg: #0d1117; --panel: #161b22; --fg: #e6edf3; --dim: #8d96a0; --muted: #30363d; --title: #79c0ff;
    --link: #58a6ff; --ok: #3fb950; --busy: #58a6ff; --warn: #d29922; --err: #f85149; --sel: #1f2d3d;
  }
  .theme-dracula {
    --bg: #282a36; --panel: #2f3241; --fg: #f8f8f2; --dim: #a4a9c8; --muted: #44475a; --title: #bd93f9;
    --link: #8be9fd; --ok: #50fa7b; --busy: #8be9fd; --warn: #f1fa8c; --err: #ff5555; --sel: #44475a;
  }
  .theme-nord {
    --bg: #2e3440; --panel: #3b4252; --fg: #eceff4; --dim: #a3abbd; --muted: #4c566a; --title: #88c0d0;
    --link: #81a1c1; --ok: #a3be8c; --busy: #81a1c1; --warn: #ebcb8b; --err: #bf616a; --sel: #434c5e;
  }
  .theme-zenburn {
    --bg: #3f3f3f; --panel: #4a4a4a; --fg: #dcdccc; --dim: #a0a090; --muted: #5f5f5f; --title: #f0dfaf;
    --link: #8cd0d3; --ok: #7f9f7f; --busy: #8cd0d3; --warn: #e0cf9f; --err: #cc9393; --sel: #5f5f5f;
  }
  .theme-gruvbox {
    --bg: #282828; --panel: #32302f; --fg: #ebdbb2; --dim: #a89984; --muted: #504945; --title: #fabd2f;
    --link: #83a598; --ok: #b8bb26; --busy: #83a598; --warn: #fe8019; --err: #fb4934; --sel: #3c3836;
  }
  html, body { margin: 0; height: 100%; }
  body, .connecting { font: 14px/1.4 ui-monospace, SFMono-Regular, Menlo, Consolas, monospace; }
  .connecting { padding: 2em; color: #888; }
  .ob {
    position: fixed; inset: 0; display: flex; flex-direction: column;
    background: var(--bg); color: var(--fg);
  }
  pre { margin: 0; font: inherit; white-space: pre-wrap; overflow-wrap: anywhere; tab-size: 8; }
  a { color: var(--link); }
  .hidden { display: none !important; }
  .dim { color: var(--dim); } .muted { color: var(--muted); } .ok { color: var(--ok); } .busy { color: var(--busy); }
  .warn { color: var(--warn); } .err { color: var(--err); } .link { color: var(--link); } .bold { font-weight: bold; }
  header, footer { display: flex; justify-content: space-between; align-items: center; gap: 1em; padding: 0.4em 0.8em; }
  header .title { color: var(--title); font-weight: bold; }
  footer button {
    font: inherit; color: var(--fg); background: var(--panel); border: 1px solid var(--muted);
    border-radius: 6px; padding: 0.2em 0.7em; margin-right: 0.5em; cursor: pointer;
  }
  footer button:hover, .prompt button:hover { border-color: var(--title); }
  kbd { font: inherit; color: var(--dim); }
  main.view { flex: 1; min-height: 0; display: flex; flex-direction: column; gap: 0.6em; padding: 0 0.8em; }
  .cards { display: grid; grid-template-columns: 1fr 1fr; gap: 0.6em; }
  .panes { flex: 1; min-height: 0; display: grid; grid-template-rows: 1fr 1fr; gap: 0.6em; }
  @media (min-width: 1200px) { .panes { grid-template-rows: none; grid-template-columns: 1fr 1fr; } }
  .transcripts { grid-template-rows: none; grid-template-columns: 1fr 1fr; }
  section {
    border: 1px solid var(--muted); border-radius: 8px; background: var(--panel);
    padding: 0.5em 0.8em; min-width: 0; min-height: 0;
  }
  section h2 { font-size: inherit; margin: 0 0 0.3em; }
  section.ok, section.busy, section.err, section.warn, section.dim, section.muted { color: var(--fg); }
  section.ok { border-color: var(--ok); } section.busy { border-color: var(--busy); }
  section.err { border-color: var(--err); } section.warn { border-color: var(--warn); }
  section.ok > h2 { color: var(--ok); } section.busy > h2 { color: var(--busy); } section.err > h2 { color: var(--err); }
  section.warn > h2 { color: var(--warn); } section.dim > h2, section.muted > h2 { color: var(--dim); }
  .card .status { font-weight: bold; }
  .card.ok .status { color: var(--ok); } .card.busy .status { color: var(--busy); } .card.err .status { color: var(--err); }
  .card.dim .status { color: var(--dim); }
  .card .detail { min-height: 1.4em; padding-left: 1.5em; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
  .progress { display: flex; align-items: center; gap: 0.8em; }
  .progress .track { flex: 1; height: 0.6em; border-radius: 0.3em; background: var(--muted); overflow: hidden; }
  .progress .bar { height: 100%; background: linear-gradient(to right, var(--busy), var(--ok)); transition: width 0.2s; }
  .panel { display: flex; flex-direction: column; }
  .scroll { flex: 1; min-height: 0; overflow: auto; display: flex; flex-direction: column-reverse; }
  .command { display: flex; gap: 0.6em; }
  .command pre { font-weight: bold; }
  .caret { color: var(--title); }
  .output { padding-left: 1.4em; }
  .output.diagnostic { display: flex; gap: 0.6em; }
  .block, .evaluation { margin-bottom: 0.4em; }
  .prompt { display: flex; gap: 0.6em; align-items: flex-start; border-top: 1px solid var(--muted); padding-top: 0.4em; }
  .prompt textarea {
    flex: 1; resize: none; font: inherit; color: var(--fg); background: transparent; border: none; outline: none;
  }
  .prompt button {
    font: inherit; color: var(--fg); background: var(--bg); border: 1px solid var(--muted); border-radius: 6px; cursor: pointer;
  }
  .diagnostics .all-good { margin: auto; }
  .diagnostic-list { max-height: 50%; overflow: auto; flex-shrink: 0; }
  .diagnostic-list .row {
    display: flex; gap: 0.6em; white-space: nowrap; cursor: pointer; padding: 0 0.3em; border-left: 3px solid transparent;
  }
  .diagnostic-list .row.selected { background: var(--sel); border-left-color: var(--title); }
  .row .summary { overflow: hidden; text-overflow: ellipsis; }
  .row .components { color: var(--dim); }
  .diagnostics .detail { flex: 1; min-height: 0; overflow: auto; margin-top: 0.6em; }
  .detail .heading { display: flex; gap: 0.8em; margin-bottom: 0.4em; }
  /* As GHC lays it out, which wrapping would undo */
  .detail .message { padding-left: 1.4em; white-space: pre; }
  .overlay { position: fixed; inset: 0; display: grid; place-items: center; }
  .backdrop { position: absolute; inset: 0; background: rgba(0, 0, 0, 0.35); }
  .dialog {
    position: relative; background: var(--panel); border: 1px solid var(--title); border-radius: 8px;
    padding: 0.8em 1.2em; min-width: 20em; text-align: center;
  }
  .dialog h2 { color: var(--title); }
  .dialog table { text-align: left; border-spacing: 1.5em 0.1em; }
  .dialog td:first-child { color: var(--title); }
  .dialog button {
    font: inherit; color: var(--fg); background: var(--bg); border: 1px solid var(--muted); border-radius: 6px; cursor: pointer;
  }
  """
