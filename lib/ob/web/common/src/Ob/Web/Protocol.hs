{-# LANGUAGE DeriveAnyClass #-}

-- | The messages between @ob --web@'s backend, which runs "Ob.Dev", and its frontend: the state of the sessions one way,
-- as a series of 'Update's to a 'State', and what the user asks for the other, as 'Request's.
--
-- The types mirror those of "Ob.Dev" and reflex-ghci, which can't be built for wasm.
module Ob.Web.Protocol
  ( -- * Messages
    Update (..)
  , Request (..)
  , State (..)
  , initialState
  , applyUpdate
  , snapshot

    -- * Sessions
  , Component (..)
  , Status (..)
  , WaitingReason (..)
  , Progress (..)
  , isBusy
  , Block (..)
  , Stream (..)
  , Evaluation (..)
  , EvaluationLine (..)

    -- * Diagnostics
  , Diagnostic (..)
  , Severity (..)
  , Span (..)
  , Position (..)
  , isError
  , errorCodeUrl

    -- * Maps
  , diffMap
  , patchMap
  ) where

import Data.Aeson (FromJSON, FromJSONKey, ToJSON, ToJSONKey)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Map.Merge.Strict qualified as Merge
import Data.Maybe (fromMaybe)
import Data.Sequence (Seq)
import Data.Set (Set)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)

-- * Messages

-- | From the backend: a change to the 'State'. A new connection is first sent a 'snapshot'.
data Update
  = Update_Directory Text
  | Update_Status Component Status
  | Update_Diagnostics [(Diagnostic, Set Component)]
  | Update_Quitting Bool
  | Update_Evaluations (Map Int (Maybe Evaluation))
  -- ^ Those changed, or 'Nothing' for those gone, as for 'patchMap'.
  | Update_Transcript Component (Map Int (Maybe Block))
  -- ^ As for 'Update_Evaluations'.
  | -- | Both sessions have exited, and so will the backend.
    Update_Done
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

-- | From the frontend: as "Ob.Dev"'s @Input@.
data Request
  = Request_Reload
  | -- | The first asks the sessions to exit; a second kills them.
    Request_Quit
  | -- | Any GHCi input, for the frontend's session.
    Request_Evaluate Text
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

-- | Everything the frontend shows.
data State = State
  { directory :: Text
  -- ^ The project's.
  , frontend :: Status
  , backend :: Status
  , diagnostics :: [(Diagnostic, Set Component)]
  -- ^ Both sessions', ordered errors first.
  , quitting :: Bool
  , evaluations :: Map Int Evaluation
  , transcripts :: Map Component (Map Int Block)
  , done :: Bool
  }
  deriving stock (Eq, Show)

initialState :: State
initialState =
  State
    { directory = ""
    , frontend = Starting Nothing
    , backend = Waiting WaitingFrontendAddress
    , diagnostics = []
    , quitting = False
    , evaluations = mempty
    , transcripts = mempty
    , done = False
    }

applyUpdate :: Update -> State -> State
applyUpdate u s = case u of
  Update_Directory d -> s {directory = d}
  Update_Status Frontend st -> s {frontend = st}
  Update_Status Backend st -> s {backend = st}
  Update_Diagnostics ds -> s {diagnostics = ds}
  Update_Quitting q -> s {quitting = q}
  Update_Evaluations p -> s {evaluations = patchMap p s.evaluations}
  Update_Transcript c p -> s {transcripts = Map.alter (Just . patchMap p . fromMaybe mempty) c s.transcripts}
  Update_Done -> s {done = True}

-- | The updates that bring the 'initialState' to the given one.
snapshot :: State -> [Update]
snapshot s =
  [ Update_Directory s.directory
  , Update_Status Frontend s.frontend
  , Update_Status Backend s.backend
  , Update_Diagnostics s.diagnostics
  , Update_Quitting s.quitting
  , Update_Evaluations $ Just <$> s.evaluations
  ]
    <> [Update_Transcript c $ Just <$> t | (c, t) <- Map.toList s.transcripts]
    <> [Update_Done | s.done]

-- * Sessions

data Component = Frontend | Backend
  deriving stock (Bounded, Enum, Eq, Ord, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToJSONKey, FromJSONKey)

-- | As "Ob.Dev"'s.
data Status
  = Waiting WaitingReason
  | Starting (Maybe Text)
  | Loading (Maybe Progress)
  | Failed
  | Running
  | Ready (Maybe Text)
  | Crashed Text
  | -- | With the exit code.
    Exited Int
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

data WaitingReason
  = WaitingBackendStart
  | WaitingBrowserBootGHCI
  | WaitingOpenBrowserFailed Text
  | WaitingFrontendAddress
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

-- | Of a load: the module being compiled, of how many.
data Progress = Progress
  { index :: Int
  , total :: Int
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

isBusy :: Status -> Bool
isBusy = \case
  Starting {}; Loading {}; Running {}; Waiting WaitingBrowserBootGHCI -> True
  Waiting {}; Failed {}; Ready {}; Crashed {}; Exited {} -> False

-- | A command's raw output, as "Ob.Dev"'s.
data Block = Block
  { command :: Maybe Text
  -- ^ 'Nothing' for startup.
  , recent :: Seq (Stream, Text)
  , dropped :: Int
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

data Stream = Stdout | Stderr
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

data Evaluation = Evaluation
  { expression :: Text
  , outputLines :: Seq EvaluationLine
  , finished :: Bool
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

data EvaluationLine
  = EvaluationOutput Stream Text
  | EvaluationDiagnostic Diagnostic
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

-- * Diagnostics

-- | As reflex-ghci's.
data Diagnostic = Diagnostic
  { severity :: Severity
  , span :: Maybe Span
  , code :: Maybe Int
  , message :: [Text]
  , hints :: [Text]
  , flags :: [Text]
  }
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

data Severity = Severity_Error | Severity_Warning
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

data Span = Span
  { file :: FilePath
  , start :: Position
  , end :: Position
  }
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

-- | 1-based.
data Position = Position
  { line :: Int
  , column :: Int
  }
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

isError :: Diagnostic -> Bool
isError d = d.severity == Severity_Error

errorCodeUrl :: Int -> Text
errorCodeUrl c = "https://errors.haskell.org/messages/GHC-" <> T.justifyRight 5 '0' (T.show c)

-- * Maps

-- | What changed from one map to the other: those added or changed, and 'Nothing' for those removed.
diffMap :: (Ord k, Eq v) => Map k v -> Map k v -> Map k (Maybe v)
diffMap =
  Merge.merge
    (Merge.mapMissing \_ _ -> Nothing)
    (Merge.mapMissing \_ -> Just)
    (Merge.zipWithMaybeMatched \_ old new -> if old == new then Nothing else Just $ Just new)

-- | The inverse of 'diffMap'.
patchMap :: Ord k => Map k (Maybe v) -> Map k v -> Map k v
patchMap p m = Map.foldrWithKey (\k -> maybe (Map.delete k) (Map.insert k)) m p
