{-# LANGUAGE TemplateHaskell #-}

-- | The routes of @ob --web@'s page.
module Ob.Web.Route
  ( BackendRoute (..)
  , FrontendRoute (..)
  , fullRouteEncoder
  , checkedFullRouteEncoder
  ) where

import Data.Functor.Identity (Identity)
import Data.Kind (Type)
import Data.Text (Text)
import Obelisk.Route
import Obelisk.Route.TH

data BackendRoute :: Type -> Type where
  -- | Anything unparseable.
  BackendRoute_Missing :: BackendRoute ()
  -- | The websocket over which the backend sends the state of the sessions, and the frontend what the user asks for.
  BackendRoute_WebSocket :: BackendRoute ()

data FrontendRoute :: Type -> Type where
  FrontendRoute_Main :: FrontendRoute ()

concat <$> mapM deriveRouteComponent [''BackendRoute, ''FrontendRoute]

fullRouteEncoder :: Encoder (Either Text) Identity (R (FullRoute BackendRoute FrontendRoute)) PageName
fullRouteEncoder =
  mkFullRouteEncoder
    (FullRoute_Backend BackendRoute_Missing :/ ())
    \case
      BackendRoute_Missing -> PathSegment "missing" $ unitEncoder mempty
      BackendRoute_WebSocket -> PathSegment "ws" $ unitEncoder mempty
    \case
      FrontendRoute_Main -> PathEnd $ unitEncoder mempty

checkedFullRouteEncoder :: Encoder Identity Identity (R (FullRoute BackendRoute FrontendRoute)) PageName
checkedFullRouteEncoder = either (error . show) id $ checkEncoder fullRouteEncoder
