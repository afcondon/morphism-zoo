-- | A HATS drawing hosted in Halogen, drawn once: a container Halogen
-- | leaves alone, into which HATS renders the tree on initialisation.
module Zoo.HatsView
  ( Input
  , Slot
  , component
  ) where

import Prelude

import Data.Maybe (Maybe(..))
import Effect.Class (class MonadEffect)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Properties as HP
import Hylograph.HATS (Tree)
import Hylograph.HATS.InterpreterTick (rerender)

type Input = { container :: String, drawing :: Tree }

type Slot = forall query. H.Slot query Void String

data Action = Initialize

component :: forall query output m. MonadEffect m => H.Component query Input output m
component = H.mkComponent
  { initialState: identity
  , render: \input -> HH.div [ HP.id input.container, HP.class_ (HH.ClassName "hats-container") ] []
  , eval: H.mkEval $ H.defaultEval { handleAction = handleAction, initialize = Just Initialize }
  }

handleAction :: forall output m. MonadEffect m => Action -> H.HalogenM Input Action () output m Unit
handleAction = case _ of
  Initialize -> do
    input <- H.get
    void $ H.liftEffect $ rerender ("#" <> input.container) input.drawing
