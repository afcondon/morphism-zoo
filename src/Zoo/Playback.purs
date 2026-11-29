-- | Playback: a trace stepped through in a modal.
-- |
-- | The modal takes most of the window. Its controls sit fixed at the top,
-- | so the reader can keep pressing "next" without hunting for it; below
-- | them, a line for the current frame (a speech or a caption, when there is
-- | one), and the stage. The stage's viewBox is computed once per playback,
-- | from the union of every frame's extents (`Zoo.Plate.stageFor`), so
-- | nothing reflows or rescales while stepping: only the marks move.
-- |
-- | Keyboard: → and ← step, space plays and pauses, Home and End go to the
-- | first and last frame, Esc closes. Focus is kept inside the modal while
-- | it is open. Closing is the parent's business (it is a route), so the
-- | modal only says that the reader asked to close.
module Zoo.Playback
  ( Input
  , Look(..)
  , Output(..)
  , Slot
  , component
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Time.Duration (Milliseconds(..))
import Effect (Effect)
import Effect.Aff (delay)
import Effect.Aff.Class (class MonadAff)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Halogen.HTML.Properties.ARIA as ARIA
import Hylograph.HATS.InterpreterTick (rerender)
import Hylograph.Transition.Coordinator (Coordinator)
import Hylograph.Transition.Coordinator as Coordinator
import Web.DOM.Element as Element
import Web.DOM.NodeList as NodeList
import Web.DOM.ParentNode (QuerySelector(..), querySelectorAll)
import Web.Event.Event (preventDefault)
import Web.HTML (window)
import Web.HTML.HTMLDocument (activeElement)
import Web.HTML.HTMLElement (HTMLElement)
import Web.HTML.HTMLElement as HTMLElement
import Web.HTML.Window (document)
import Web.UIEvent.KeyboardEvent (KeyboardEvent)
import Web.UIEvent.KeyboardEvent as KeyboardEvent
import Unsafe.Reference (unsafeRefEq)
import Zoo.Motion (animate, prefersReducedMotion)
import Zoo.Plate (Stage, Style, plate, roomFor, stageFor)
import Zoo.Species (Colour)
import Zoo.Trace.Frame (Frame)

-- | Which register the modal is dressed in.
data Look
  = PictureBook
  | Museum

derive instance Eq Look

type Input =
  { container :: String
  , title :: String
  , colour :: Colour
  , style :: Style
  , frames :: Array Frame
  -- | What is said about each frame, if anything (by frame index).
  , lines :: Array (Maybe String)
  , look :: Look
  }

data Output = CloseAsked

type Slot = forall query. H.Slot query Output String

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
  | CloseClicked

modalRef :: H.RefLabel
modalRef = H.RefLabel "playback"

component :: forall query m. MonadAff m => H.Component query Input Output m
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
  HH.div [ HP.class_ (HH.ClassName "playback-backdrop") ]
    [ HH.div
        [ HP.ref modalRef
        , HP.classes [ HH.ClassName "playback", HH.ClassName (lookClass state.input.look) ]
        , ARIA.role "dialog"
        , ARIA.modal "true"
        , ARIA.label state.input.title
        , HP.tabIndex (-1)
        , HE.onKeyDown KeyPressed
        ]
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
            , HH.button
                [ HP.class_ (HH.ClassName "playback-close")
                , HP.title "Close (Esc)"
                , ARIA.label "Close"
                , HE.onClick \_ -> CloseClicked
                ]
                [ HH.text "×" ]
            ]
        , HH.p [ HP.class_ (HH.ClassName "playback-line") ]
            [ HH.text (fromMaybe "" (join (Array.index state.input.lines state.index))) ]
        , HH.div [ HP.id state.input.container, HP.class_ (HH.ClassName "playback-stage") ] []
        ]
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

lookClass :: Look -> String
lookClass = case _ of
  PictureBook -> "playback--picture-book"
  Museum -> "playback--museum"

handleAction :: forall m. MonadAff m => Action -> H.HalogenM State Action () Output m Unit
handleAction = case _ of
  Initialize -> do
    coordinator <- H.liftEffect Coordinator.create
    H.liftEffect (Coordinator.start coordinator)
    reduced <- H.liftEffect prefersReducedMotion
    H.modify_ _ { coordinator = Just coordinator, reduced = reduced }
    draw
    H.getHTMLElementRef modalRef >>= traverseFocus
  Finalize -> do
    state <- H.get
    for_ state.playing H.kill
    for_ state.coordinator (H.liftEffect <<< Coordinator.stop)
  KeyPressed event -> case KeyboardEvent.key event of
    "ArrowRight" -> handled event (H.gets _.index >>= \index -> moveTo (index + 1))
    "ArrowLeft" -> handled event (H.gets _.index >>= \index -> moveTo (index - 1))
    " " -> handled event (handleAction PlayToggled)
    "Home" -> handled event (moveTo 0)
    "End" -> handled event (H.get >>= moveTo <<< lastIndex)
    "Escape" -> handled event (H.raise CloseAsked)
    "Tab" -> handled event (trapFocus (KeyboardEvent.shiftKey event))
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
  CloseClicked -> H.raise CloseAsked
  where
  handled event action = do
    H.liftEffect (preventDefault (KeyboardEvent.toEvent event))
    action

  ticking = do
    H.liftAff (delay (Milliseconds 900.0))
    handleAction Ticked
    playing <- H.gets _.playing
    when (playing /= Nothing) ticking

  traverseFocus = case _ of
    Just element -> H.liftEffect (HTMLElement.focus element)
    Nothing -> pure unit

-- | Keep Tab inside the modal: from its last control to its first, and back.
trapFocus :: forall m. MonadAff m => Boolean -> H.HalogenM State Action () Output m Unit
trapFocus backwards = do
  modal <- H.getHTMLElementRef modalRef
  for_ modal \element -> H.liftEffect do
    controls <- focusable element
    current <- window >>= document >>= activeElement
    let
      position = case current of
        Just active -> Array.findIndex (\candidate -> sameElement candidate active) controls
        Nothing -> Nothing
      count = Array.length controls
      next = case position of
        Just at -> (at + (if backwards then count - 1 else 1)) `mod` count
        Nothing -> if backwards then count - 1 else 0
    for_ (Array.index controls next) HTMLElement.focus

focusable :: HTMLElement -> Effect (Array HTMLElement)
focusable element = do
  nodes <- querySelectorAll (QuerySelector "button:not([disabled])") (Element.toParentNode (HTMLElement.toElement element))
  Array.mapMaybe HTMLElement.fromNode <$> NodeList.toArray nodes

sameElement :: HTMLElement -> HTMLElement -> Boolean
sameElement one other = unsafeRefEq (HTMLElement.toNode one) (HTMLElement.toNode other)

moveTo :: forall m. MonadAff m => Int -> H.HalogenM State Action () Output m Unit
moveTo index = do
  state <- H.get
  let clamped = clamp 0 (lastIndex state) index
  when (clamped /= state.index) do
    H.modify_ _ { index = clamped }
    draw

-- | Draw the current frame on the fixed stage.
draw :: forall m. MonadAff m => H.HalogenM State Action () Output m Unit
draw = do
  state <- H.get
  for_ (Array.index state.input.frames state.index) \frame -> H.liftEffect do
    let input = state.input
    result <- rerender ("#" <> input.container) (plate input.style (roomFor input.style input.frames) (Just state.stage) input.colour frame)
    for_ state.coordinator \coordinator -> for_ result.transitions (animate state.reduced coordinator)
