module Zoo.Main
  ( main
  ) where

import Prelude

import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Class (liftEffect)
import Effect.Exception (throw)
import Halogen.Aff (awaitLoad, runHalogenAff, selectElement)
import Halogen.VDom.Driver (runUI)
import Web.DOM.ParentNode (QuerySelector(..))
import Zoo.App as App

main :: Effect Unit
main = runHalogenAff do
  awaitLoad
  container <- selectElement (QuerySelector "#app")
  case container of
    Nothing -> liftEffect (throw "The page has no #app element")
    Just element -> void (runUI App.component unit element)
