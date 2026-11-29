-- | A still plate hosted in Halogen: a container Halogen leaves alone, into
-- | which HATS draws one frame (its marks grow in as they enter). Stepping
-- | through a trace happens in the playback modal (`Zoo.Playback`).
module Zoo.PlateView
  ( Input
  , Slot
  , component
  ) where

import Prelude

import Data.Foldable (for_)
import Data.Maybe (Maybe(..))
import Effect.Aff.Class (class MonadAff)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Properties as HP
import Hylograph.HATS.InterpreterTick (rerender)
import Hylograph.Transition.Coordinator (Coordinator)
import Hylograph.Transition.Coordinator as Coordinator
import Zoo.Motion (animate, prefersReducedMotion)
import Zoo.Plate (Style, plate, roomFor)
import Zoo.Species (Colour)
import Zoo.Trace.Frame (Frame)

type Input =
  { container :: String
  , colour :: Colour
  , style :: Style
  , frame :: Frame
  -- | Every frame the marks may appear in, for sizing the layout.
  , sizing :: Array Frame
  , caption :: Maybe String
  }

type Slot = forall query. H.Slot query Void String

type State = { input :: Input, coordinator :: Maybe Coordinator }

data Action
  = Initialize
  | Finalize

component :: forall query output m. MonadAff m => H.Component query Input output m
component = H.mkComponent
  { initialState: \input -> { input, coordinator: Nothing }
  , render
  , eval: H.mkEval $ H.defaultEval
      { handleAction = handleAction
      , initialize = Just Initialize
      , finalize = Just Finalize
      }
  }

render :: forall m. State -> H.ComponentHTML Action () m
render state =
  HH.figure [ HP.class_ (HH.ClassName "plate-figure") ]
    ( [ HH.div [ HP.id state.input.container, HP.class_ (HH.ClassName "plate-container") ] [] ]
        <> case state.input.caption of
          Just text -> [ HH.figcaption [ HP.class_ (HH.ClassName "plate-caption") ] [ HH.text text ] ]
          Nothing -> []
    )

handleAction :: forall output m. MonadAff m => Action -> H.HalogenM State Action () output m Unit
handleAction = case _ of
  Initialize -> do
    coordinator <- H.liftEffect Coordinator.create
    H.liftEffect (Coordinator.start coordinator)
    H.modify_ _ { coordinator = Just coordinator }
    { input } <- H.get
    H.liftEffect do
      reduced <- prefersReducedMotion
      result <- rerender ("#" <> input.container) (plate input.style (roomFor input.style input.sizing) Nothing input.colour input.frame)
      for_ result.transitions (animate reduced coordinator)
  Finalize -> do
    state <- H.get
    for_ state.coordinator (H.liftEffect <<< Coordinator.stop)
