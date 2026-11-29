-- | Playback: a trace stepped through, as the Watch view of a creature.
-- |
-- | Its controls sit at the top, so the reader can keep pressing "next"
-- | without hunting for it; below them, a line for the current frame (a
-- | speech or a caption, when there is one), and the stage. The stage's
-- | viewBox is computed once per reel, from the union of every frame's
-- | extents (`Zoo.Plate.stageFor`), so nothing reflows or rescales while
-- | stepping: only the marks move.
-- |
-- | Keyboard, anywhere on the page: → and ← step, space plays and pauses,
-- | Home and End go to the first and last frame. (Space on a focused button
-- | is left to the button, so it presses once.)
module Zoo.Playback
  ( Input
  , Slot
  , component
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Time.Duration (Milliseconds(..))
import Effect.Aff (delay)
import Effect.Aff.Class (class MonadAff)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Halogen.HTML.Properties.ARIA as ARIA
import Halogen.Query.Event (eventListener)
import Hylograph.HATS.InterpreterTick (rerender)
import Hylograph.Transition.Coordinator (Coordinator)
import Hylograph.Transition.Coordinator as Coordinator
import Web.Event.Event (preventDefault, target)
import Web.HTML (window)
import Web.HTML.HTMLButtonElement as HTMLButtonElement
import Web.HTML.Window (toEventTarget)
import Web.UIEvent.KeyboardEvent (KeyboardEvent)
import Web.UIEvent.KeyboardEvent as KeyboardEvent
import Web.UIEvent.KeyboardEvent.EventTypes (keydown)
import Zoo.Motion (animate, prefersReducedMotion)
import Zoo.Plate (Stage, Style, plate, roomFor, stageFor)
import Zoo.Species (Colour)
import Zoo.Trace.Frame (Frame)

type Input =
  { container :: String
  , title :: String
  , colour :: Colour
  , style :: Style
  , frames :: Array Frame
  -- | What is said about each frame, if anything (by frame index).
  , lines :: Array (Maybe String)
  }

type Slot = forall query. H.Slot query Void String

type State =
  { input :: Input
  , index :: Int
  , playing :: Maybe H.ForkId
  , coordinator :: Maybe Coordinator
  , reduced :: Boolean
  , stage :: Stage
  }

data Action
  = Initialize
  | Finalize
  | KeyPressed KeyboardEvent
  | MovedTo Int
  | PlayToggled
  | Ticked

component :: forall query output m. MonadAff m => H.Component query Input output m
component = H.mkComponent
  { initialState: \input ->
      { input
      , index: 0
      , playing: Nothing
      , coordinator: Nothing
      , reduced: false
      , stage: stageFor input.style (roomFor input.style input.frames) input.frames
      }
  , render
  , eval: H.mkEval $ H.defaultEval
      { handleAction = handleAction
      , initialize = Just Initialize
      , finalize = Just Finalize
      }
  }

lastIndex :: State -> Int
lastIndex state = max 0 (Array.length state.input.frames - 1)

render :: forall m. State -> H.ComponentHTML Action () m
render state =
  HH.section [ HP.class_ (HH.ClassName "playback"), ARIA.label state.input.title ]
    [ HH.div [ HP.class_ (HH.ClassName "playback-controls") ]
        [ button "playback-first" "«" "First step (Home)" (MovedTo 0) (state.index == 0)
        , button "playback-back" "‹" "One step back (←)" (MovedTo (state.index - 1)) (state.index == 0)
        , button "playback-play" (if state.playing == Nothing then "▶" else "❚❚")
            (if state.playing == Nothing then "Play (space)" else "Pause (space)")
            PlayToggled
            false
        , button "playback-forward" "›" "One step forward (→)" (MovedTo (state.index + 1)) (state.index >= lastIndex state)
        , button "playback-last" "»" "Last step (End)" (MovedTo (lastIndex state)) (state.index >= lastIndex state)
        , HH.span [ HP.class_ (HH.ClassName "playback-index"), ARIA.live "polite" ]
            [ HH.text ("step " <> show state.index <> " of " <> show (lastIndex state)) ]
        , HH.span [ HP.class_ (HH.ClassName "playback-title") ] [ HH.text state.input.title ]
        ]
    , HH.p [ HP.class_ (HH.ClassName "playback-line") ]
        [ HH.text (fromMaybe "" (join (Array.index state.input.lines state.index))) ]
    , HH.div [ HP.id state.input.container, HP.class_ (HH.ClassName "playback-stage") ] []
    ]
  where
  button name glyph title action disabled =
    HH.button
      [ HP.class_ (HH.ClassName ("playback-button " <> name))
      , HP.title title
      , ARIA.label title
      , HP.disabled disabled
      , HE.onClick \_ -> action
      ]
      [ HH.text glyph ]

handleAction :: forall output m. MonadAff m => Action -> H.HalogenM State Action () output m Unit
handleAction = case _ of
  Initialize -> do
    coordinator <- H.liftEffect Coordinator.create
    H.liftEffect (Coordinator.start coordinator)
    reduced <- H.liftEffect prefersReducedMotion
    H.modify_ _ { coordinator = Just coordinator, reduced = reduced }
    windowTarget <- H.liftEffect (toEventTarget <$> window)
    void $ H.subscribe $ eventListener keydown windowTarget (map KeyPressed <<< KeyboardEvent.fromEvent)
    draw
  Finalize -> do
    state <- H.get
    for_ state.playing H.kill
    for_ state.coordinator (H.liftEffect <<< Coordinator.stop)
  KeyPressed event
    | modified event -> pure unit
    | otherwise -> case KeyboardEvent.key event of
        "ArrowRight" -> handled event (H.gets _.index >>= \index -> moveTo (index + 1))
        "ArrowLeft" -> handled event (H.gets _.index >>= \index -> moveTo (index - 1))
        " " -> unless (onButton event) (handled event (handleAction PlayToggled))
        "Home" -> handled event (moveTo 0)
        "End" -> handled event (H.get >>= moveTo <<< lastIndex)
        _ -> pure unit
  MovedTo index -> moveTo index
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
  handled event action = do
    H.liftEffect (preventDefault (KeyboardEvent.toEvent event))
    action

  -- A key held with a modifier is the browser's (or the reader's), not ours.
  modified event = KeyboardEvent.metaKey event || KeyboardEvent.ctrlKey event || KeyboardEvent.altKey event

  onButton event = case target (KeyboardEvent.toEvent event) >>= HTMLButtonElement.fromEventTarget of
    Just _ -> true
    Nothing -> false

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

-- | Draw the current frame on the fixed stage.
draw :: forall output m. MonadAff m => H.HalogenM State Action () output m Unit
draw = do
  state <- H.get
  for_ (Array.index state.input.frames state.index) \frame -> H.liftEffect do
    let input = state.input
    result <- rerender ("#" <> input.container) (plate input.style (roomFor input.style input.frames) (Just state.stage) input.colour frame)
    for_ state.coordinator \coordinator -> for_ result.transitions (animate state.reduced coordinator)
