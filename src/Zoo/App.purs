-- | The book and the museum, and moving between them.
module Zoo.App
  ( component
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Time.Duration (Milliseconds(..))
import Effect (Effect)
import Effect.Aff (delay)
import Foreign (unsafeToForeign)
import Web.DOM.NonElementParentNode (getElementById)
import Web.HTML.HTMLDocument as HTMLDocument
import Web.HTML.HTMLElement as HTMLElement
import Web.HTML.History (DocumentTitle(..), URL(..), back, replaceState)
import Zoo.Playback (Look(..))
import Zoo.Playback as Playback
import Zoo.Transformation (transformationsFor)
import Effect.Aff.Class (class MonadAff)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Halogen.Query.Event (eventListener)
import Web.HTML (window)
import Web.HTML.Event.HashChangeEvent.EventTypes (hashchange)
import Web.HTML.Location (hash, setHash)
import Web.HTML.Window (document, history, location, scroll, toEventTarget)
import Zoo.Anatomy as Anatomy
import Zoo.Cover as Cover
import Zoo.Exhibit (exhibitOf, exhibits)
import Zoo.HatsView as HatsView
import Zoo.Museum as Museum
import Zoo.Route (Reel(..), Route(..), beneath, parseRoute, printRoute)
import Zoo.Slots (Slots, drawingSlot, playbackSlot)
import Zoo.Zoo as Zoo

type State =
  { route :: Route
  -- | Was the open playback opened from its own page in this visit (so
  -- | closing it is the browser's Back), or loaded directly (so closing it
  -- | replaces the URL with its page's)?
  , openedHere :: Boolean
  }

data Action
  = Initialize
  | Navigated Route
  | LocationChanged
  | PlaybackClosed

component :: forall query input output m. MonadAff m => H.Component query input output m
component = H.mkComponent
  { initialState: \_ -> { route: Cover, openedHere: false }
  , render
  , eval: H.mkEval $ H.defaultEval { handleAction = handleAction, initialize = Just Initialize }
  }

-- | The book's pages, in order.
bookPages :: Array Route
bookPages = [ Cover ] <> (ZooPage <<< _.creature.species <$> exhibits) <> [ MuseumInvite ]

handleAction :: forall output m. MonadAff m => Action -> H.HalogenM State Action Slots output m Unit
handleAction = case _ of
  Initialize -> do
    target <- H.liftEffect (toEventTarget <$> window)
    void $ H.subscribe $ eventListener hashchange target (const (Just LocationChanged))
    handleAction LocationChanged
  LocationChanged -> do
    before <- H.gets _.route
    address <- H.liftEffect (window >>= location >>= hash)
    let route = parseRoute address
    H.modify_ _ { route = route, openedHere = isPlayback route && beneath route == before }
    -- Opening or closing a playback leaves the page where it was.
    when (beneath route /= beneath before) (H.liftEffect (window >>= scroll 0 0))
    -- Closing a playback hands focus back to the link that opened it.
    when (isPlayback before && not (isPlayback route)) do
      H.liftAff (delay (Milliseconds 60.0))
      H.liftEffect (focusById (openerOf before))
  Navigated route ->
    H.liftEffect (window >>= location >>= setHash (printRoute route))
  PlaybackClosed -> do
    { route, openedHere } <- H.get
    if openedHere then H.liftEffect (window >>= history >>= back)
    else do
      H.liftEffect (window >>= history >>= replaceState (unsafeToForeign unit) (DocumentTitle "") (URL (printRoute (beneath route))))
      handleAction LocationChanged

render :: forall m. MonadAff m => State -> H.ComponentHTML Action Slots m
render state = HH.div_ [ page (beneath state.route), playbackOf state.route ]

-- | A playback, open over its page.
playbackOf :: forall m. MonadAff m => Route -> H.ComponentHTML Action Slots m
playbackOf route = case route of
  ZooPlayback species -> fromMaybe (HH.text "") do
    exhibit <- exhibitOf species
    pure $ open
      { container: "playback-zoo-" <> exhibit.creature.scheme
      , title: exhibit.creature.title
      , colour: exhibit.creature.colour
      , style: exhibit.style
      , frames: exhibit.trace
      , lines: spoken exhibit
      , look: PictureBook
      }
  MuseumPlayback species PlateReel -> fromMaybe (HH.text "") do
    exhibit <- exhibitOf species
    pure $ open
      { container: "playback-museum-" <> exhibit.creature.scheme
      , title: exhibit.creature.museumTitle
      , colour: exhibit.creature.colour
      , style: exhibit.style
      , frames: exhibit.trace
      , lines: spoken exhibit
      , look: Playback.Museum
      }
  MuseumPlayback species (MorphReel name) -> fromMaybe (HH.text "") do
    one <- Array.find (\candidate -> candidate.name == name) (transformationsFor species)
    pure $ open
      { container: "playback-morph-" <> name
      , title: one.title
      , colour: one.colour
      , style: one.style
      , frames: one.frames
      , lines: Just <$> one.lines
      , look: Playback.Museum
      }
  _ -> HH.text ""
  where
  open input = HH.slot playbackSlot (printRoute route) Playback.component input (const PlaybackClosed)

  -- What the Zoo says about a frame, where a panel shows it.
  spoken exhibit = exhibit.trace <#> \frame ->
    _.speech <$> Array.find (\panel -> panel.frame.step == frame.step) exhibit.zoo.panels

isPlayback :: Route -> Boolean
isPlayback route = beneath route /= route

-- | The id of the link that opens a playback.
openerOf :: Route -> String
openerOf = case _ of
  ZooPlayback species -> maybe "" (\exhibit -> "watch-zoo-" <> exhibit.creature.scheme) (exhibitOf species)
  MuseumPlayback species PlateReel -> maybe "" (\exhibit -> "watch-museum-" <> exhibit.creature.scheme) (exhibitOf species)
  MuseumPlayback _ (MorphReel name) -> "watch-morph-" <> name
  _ -> ""

focusById :: String -> Effect Unit
focusById id = do
  found <- window >>= document >>= (getElementById id <<< HTMLDocument.toNonElementParentNode)
  for_ (found >>= HTMLElement.fromElement) HTMLElement.focus

page :: forall m. MonadAff m => Route -> H.ComponentHTML Action Slots m
page route = case route of
  AnatomyRoom ->
    HH.div [ HP.class_ (HH.ClassName "zoo-book math-mode") ]
      [ Anatomy.page { toMuseum: Navigated <<< MuseumPage, toZoo: Navigated <<< ZooPage, toAnatomy: Navigated AnatomyRoom } exhibits ]
  MuseumPage species -> case exhibitOf species of
    Just exhibit ->
      HH.div [ HP.class_ (HH.ClassName "zoo-book math-mode") ]
        [ Museum.page { toMuseum: Navigated <<< MuseumPage, toZoo: Navigated <<< ZooPage, toAnatomy: Navigated AnatomyRoom } exhibits exhibit ]
    Nothing -> book Cover
  other -> book other

book :: forall m. MonadAff m => Route -> H.ComponentHTML Action Slots m
book route =
  HH.div [ HP.class_ (HH.ClassName "zoo-book") ]
    [ HH.div [ HP.class_ (HH.ClassName "book-viewport") ]
        ( peekAt "peek-left" (position - 1)
            <> [ HH.div [ HP.class_ (HH.ClassName "page-current") ] [ current route ] ]
            <> peekAt "peek-right" (position + 1)
        )
    ]
  where
  position = case Array.elemIndex route bookPages of
    Just index -> index
    Nothing -> 0

  peekAt side index = case Array.index bookPages index of
    Just neighbour ->
      [ HH.div
          [ HP.class_ (HH.ClassName ("page-peek " <> side))
          , HE.onClick \_ -> Navigated neighbour
          ]
          [ peekOf neighbour ]
      ]
    Nothing -> []

current :: forall m. MonadAff m => Route -> H.ComponentHTML Action Slots m
current = case _ of
  ZooPage species -> case exhibitOf species of
    Just exhibit -> Zoo.page (Navigated (MuseumPage species)) exhibit
    Nothing -> cover
  MuseumInvite -> museumInvite
  _ -> cover

peekOf :: forall w. Route -> HH.HTML w Action
peekOf = case _ of
  ZooPage species -> case exhibitOf species of
    Just exhibit -> Zoo.peek exhibit
    Nothing -> coverPeek
  MuseumInvite -> museumInvite
  _ -> coverPeek

-- | The cover: the mirror of folds and unfolds, drawn by HATS from the law
-- | registry (`Zoo.Cover`).
cover :: forall m. MonadAff m => H.ComponentHTML Action Slots m
cover = coverWith (HH.slot_ drawingSlot "cover" HatsView.component { container: "cover-drawing", drawing: Cover.cover })

-- | The cover at the edge of the book: its words, not its drawing.
coverPeek :: forall w. HH.HTML w Action
coverPeek = coverWith (HH.text "")

coverWith :: forall w. HH.HTML w Action -> HH.HTML w Action
coverWith drawing =
  HH.div [ HP.class_ (HH.ClassName "book-page cover-page") ]
    [ HH.div [ HP.class_ (HH.ClassName "cover-content") ]
        [ HH.h1 [ HP.class_ (HH.ClassName "cover-title") ] [ HH.text "The Morphism Zoo" ]
        , HH.p [ HP.class_ (HH.ClassName "cover-subtitle") ] [ HH.text "A friendly guide to recursion schemes" ]
        , HH.div [ HP.class_ (HH.ClassName "cover-sides") ]
            [ HH.span [ HP.class_ (HH.ClassName "cover-side cover-side--fold") ] [ HH.text "folds" ]
            , HH.span [ HP.class_ (HH.ClassName "cover-side cover-side--axis") ] [ HH.text "refolds" ]
            , HH.span [ HP.class_ (HH.ClassName "cover-side cover-side--unfold") ] [ HH.text "unfolds" ]
            ]
        , HH.div [ HP.class_ (HH.ClassName "cover-dag") ] [ drawing ]
        , HH.p [ HP.class_ (HH.ClassName "cover-legend") ]
            [ HH.text "An arrow runs from a creature to one that can do everything it can, and more. A dashed arc joins a fold to its dual: each has a tested law that rebuilds its input unchanged, and the two laws are mirror images of each other, "
            , HH.code_ [ HH.text "embed" ]
            , HH.text " against "
            , HH.code_ [ HH.text "project" ]
            , HH.text ". Every line here is drawn only because a law in the test suite says it may be."
            ]
        , HH.p [ HP.class_ (HH.ClassName "cover-hint") ] [ HH.text "tap a creature to visit its page" ]
        , HH.aside [ HP.class_ (HH.ClassName "reptile-house") ]
            [ HH.h3_ [ HH.text "The reptile house" ]
            , HH.p_
                [ HH.text "Not yet open. matryoshka also ships chrono and codyna, prepro and postpro, and the elgot variants. They will live here when the eleven above have earned their keep." ]
            ]
        , HH.p [ HP.class_ (HH.ClassName "cover-museum-link") ]
            [ HH.span
                [ HP.class_ (HH.ClassName "museum-link-text")
                , HE.onClick \_ -> Navigated MuseumInvite
                ]
                [ HH.text "visit the Anatomical Museum" ]
            , HH.span [ HP.class_ (HH.ClassName "cover-link-sep") ] [ HH.text " or " ]
            , HH.span
                [ HP.class_ (HH.ClassName "museum-link-text")
                , HE.onClick \_ -> Navigated AnatomyRoom
                ]
                [ HH.text "its anatomy room" ]
            ]
        ]
    ]

museumInvite :: forall w. HH.HTML w Action
museumInvite =
  HH.div [ HP.class_ (HH.ClassName "book-page museum-invite-page") ]
    [ HH.div [ HP.class_ (HH.ClassName "museum-invite-content") ]
        [ HH.p [ HP.class_ (HH.ClassName "museum-invite-prelude") ] [ HH.text "Now you’ve met the creatures of" ]
        , HH.h2 [ HP.class_ (HH.ClassName "museum-invite-zoo-name") ] [ HH.text "The Morphism Zoo" ]
        , HH.div [ HP.class_ (HH.ClassName "museum-invite-divider") ] []
        , HH.p [ HP.class_ (HH.ClassName "museum-invite-question") ]
            [ HH.text "Would you like to see what they look like on the inside?" ]
        , HH.h1 [ HP.class_ (HH.ClassName "museum-invite-title") ] [ HH.text "The Anatomical Museum" ]
        , HH.p [ HP.class_ (HH.ClassName "museum-invite-subtitle") ]
            [ HH.text "Type signatures, substitutions & the algebra beneath" ]
        , HH.div [ HP.class_ (HH.ClassName "museum-invite-enter") ]
            ( Array.take 1 exhibits <#> \exhibit ->
                HH.button
                  [ HP.class_ (HH.ClassName "math-button museum-enter-button")
                  , HE.onClick \_ -> Navigated (MuseumPage exhibit.creature.species)
                  ]
                  [ HH.text "Enter the Museum" ]
            )
        ]
    ]
