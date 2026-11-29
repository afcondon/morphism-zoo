-- | A plate hosted in Halogen: a container Halogen leaves alone, into which
-- | HATS draws the current frame, and (optionally) a scrubber.
-- |
-- | Moving to another frame re-renders the plate into the same container.
-- | Because the marks are keyed by path, that is a keyed update: the HATS
-- | interpreter hands back the enter/update/exit transitions, which are
-- | ticked by a `hylograph-transitions` Coordinator.
module Zoo.PlateView
  ( Input
  , Controls(..)
  , Slot
  , component
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (for_)
import Data.Maybe (Maybe(..))
import Data.Time.Duration (Milliseconds(..))
import Effect (Effect)
import Effect.Aff (delay)
import Effect.Aff.Class (class MonadAff)
import Effect.Ref as Ref
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Hylograph.HATS.InterpreterTick (rerender)
import Hylograph.HATS.Transitions (HATSTransitions, TransitionResult(..), tickTransitions)
import Hylograph.Transition.Coordinator (Coordinator, TickResult(..))
import Hylograph.Transition.Coordinator as Coordinator
import Zoo.Plate (Style, plate, roomFor)
import Zoo.Species (Colour)
import Zoo.Trace.Frame (Frame)

data Controls
  = Scrubber
  | StillFrame

derive instance Eq Controls

type Input =
  { container :: String
  , colour :: Colour
  , style :: Style
  , frames :: Array Frame
  -- | Every frame the marks may appear in, for sizing the layout (a still
  -- | panel is sized by its creature's whole trace).
  , sizing :: Array Frame
  , controls :: Controls
  , caption :: Maybe String
  }

type Slot = forall query. H.Slot query Void String

type State =
  { input :: Input
  , index :: Int
  , playing :: Maybe H.ForkId
  , coordinator :: Maybe Coordinator
  }

data Action
  = Initialize
  | Finalize
  | Received Input
  | SteppedBack
  | SteppedForward
  | PlayToggled
  | Ticked
  | Rewound

component :: forall query output m. MonadAff m => H.Component query Input output m
component = H.mkComponent
  { initialState: \input -> { input, index: 0, playing: Nothing, coordinator: Nothing }
  , render
  , eval: H.mkEval $ H.defaultEval
      { handleAction = handleAction
      , initialize = Just Initialize
      , finalize = Just Finalize
      , receive = Just <<< Received
      }
  }

lastIndex :: State -> Int
lastIndex state = max 0 (Array.length state.input.frames - 1)

render :: forall m. State -> H.ComponentHTML Action () m
render state =
  HH.figure [ HP.class_ (HH.ClassName "plate-figure") ]
    ( [ HH.div [ HP.id state.input.container, HP.class_ (HH.ClassName "plate-container") ] [] ]
        <> scrubber
        <> caption
    )
  where
  scrubber = case state.input.controls of
    StillFrame -> []
    Scrubber ->
      [ HH.div [ HP.class_ (HH.ClassName "scrubber") ]
          [ button "scrubber-rewind" "«" "Back to the start" Rewound (state.index == 0)
          , button "scrubber-back" "‹" "One step back" SteppedBack (state.index == 0)
          , button "scrubber-play" (if state.playing == Nothing then "▶" else "❚❚")
              (if state.playing == Nothing then "Play" else "Pause")
              PlayToggled
              false
          , button "scrubber-forward" "›" "One step forward" SteppedForward (state.index >= lastIndex state)
          , HH.span [ HP.class_ (HH.ClassName "scrubber-index") ]
              [ HH.text ("step " <> show state.index <> " of " <> show (lastIndex state)) ]
          ]
      ]

  button name glyph title action disabled =
    HH.button
      [ HP.class_ (HH.ClassName ("scrubber-button " <> name))
      , HP.title title
      , HP.disabled disabled
      , HE.onClick \_ -> action
      ]
      [ HH.text glyph ]

  caption = case state.input.caption of
    Just text -> [ HH.figcaption [ HP.class_ (HH.ClassName "plate-caption") ] [ HH.text text ] ]
    Nothing -> []

handleAction :: forall output m. MonadAff m => Action -> H.HalogenM State Action () output m Unit
handleAction = case _ of
  Initialize -> do
    coordinator <- H.liftEffect Coordinator.create
    H.liftEffect (Coordinator.start coordinator)
    H.modify_ _ { coordinator = Just coordinator }
    draw
  Finalize -> do
    state <- H.get
    for_ state.playing H.kill
    for_ state.coordinator (H.liftEffect <<< Coordinator.stop)
  Received input -> do
    state <- H.get
    when (state.input.container /= input.container) do
      H.modify_ _ { input = input, index = 0 }
      draw
  Rewound -> moveTo 0
  SteppedBack -> H.gets _.index >>= \index -> moveTo (index - 1)
  SteppedForward -> H.gets _.index >>= \index -> moveTo (index + 1)
  PlayToggled -> do
    state <- H.get
    case state.playing of
      Just forkId -> do
        H.kill forkId
        H.modify_ _ { playing = Nothing }
      Nothing -> do
        when (state.index >= lastIndex state) (moveTo 0)
        forkId <- H.fork ticking
        H.modify_ _ { playing = Just forkId }
  Ticked -> do
    state <- H.get
    if state.index >= lastIndex state then H.modify_ _ { playing = Nothing }
    else moveTo (state.index + 1)
  where
  ticking = do
    H.liftAff (delay (Milliseconds 900.0))
    handleAction Ticked
    playing <- H.gets _.playing
    when (playing /= Nothing) ticking

moveTo :: forall output m. MonadAff m => Int -> H.HalogenM State Action () output m Unit
moveTo index = do
  state <- H.get
  let clamped = clamp 0 (lastIndex state) index
  when (clamped /= state.index) do
    H.modify_ _ { index = clamped }
    draw

-- | Draw the current frame into the container, and hand its transitions to
-- | the coordinator.
draw :: forall output m. MonadAff m => H.HalogenM State Action () output m Unit
draw = do
  state <- H.get
  for_ (Array.index state.input.frames state.index) \frame -> H.liftEffect do
    result <- rerender ("#" <> state.input.container) (plate state.input.style (roomFor state.input.style state.input.sizing) state.input.colour frame)
    for_ state.coordinator \coordinator -> for_ result.transitions (animate coordinator)

animate :: Coordinator -> HATSTransitions -> Effect Unit
animate coordinator transitions = do
  current <- Ref.new transitions
  void $ Coordinator.register coordinator
    { tick: \elapsed -> do
        running <- Ref.read current
        tickTransitions elapsed running >>= case _ of
          Complete -> pure Completed
          Running next -> Ref.write next current $> StillRunning
    , onComplete: pure unit
    }
