-- | The book and the museum, and moving between them.
-- |
-- | The cover and the anatomy room are pages of their own; every creature
-- | has three views (Story, Watch, Anatomy), each under the same top bar
-- | (`Zoo.Navigation`). An old link (`#/zoo/<c>`, `#/museum/<c>`, the
-- | `/play` routes) is replaced in place by the route it now means.
module Zoo.App
  ( component
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Either (Either(..))
import Effect (Effect)
import Effect.Aff.Class (class MonadAff)
import Effect.Exception (try)
import Foreign (unsafeToForeign)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Properties as HP
import Halogen.Query.Event (eventListener)
import Web.Event.Event (preventDefault, target)
import Web.HTML (window)
import Web.HTML.Event.HashChangeEvent.EventTypes (hashchange)
import Web.HTML.HTMLDocument (setTitle)
import Web.HTML.HTMLInputElement as HTMLInputElement
import Web.HTML.HTMLTextAreaElement as HTMLTextAreaElement
import Web.HTML.History (DocumentTitle(..), URL(..), replaceState)
import Web.HTML.Location (hash, setHash)
import Web.HTML.Window (document, history, localStorage, location, scroll, toEventTarget)
import Web.Storage.Storage (getItem, setItem)
import Web.UIEvent.KeyboardEvent (KeyboardEvent)
import Web.UIEvent.KeyboardEvent as KeyboardEvent
import Web.UIEvent.KeyboardEvent.EventTypes (keydown)
import Zoo.Anatomy as Anatomy
import Zoo.Cover as Cover
import Zoo.Exhibit (Exhibit, exhibitOf, exhibits)
import Zoo.HatsView as HatsView
import Zoo.Museum as Museum
import Zoo.Navigation (Place(..), neighbours, topBar)
import Zoo.Playback as Playback
import Zoo.Portraits (Artist(..), artistFromKey, artistKey, artistSwitch, reptileHouse, vignette)
import Zoo.Route (Reel(..), Route(..), View(..), parseRoute, printRoute)
import Zoo.Slots (Slots, drawingSlot, playbackSlot)
import Zoo.Species (Species(..))
import Zoo.Transformation (transformationsFor)
import Zoo.Zoo as Zoo

type State =
  { route :: Route
  -- | Whose portraits are on show. The reader's choice is kept in the
  -- | browser, so it holds across pages and reloads; Tenniel by default.
  , artist :: Artist
  }

data Action
  = Initialize
  | LocationChanged
  | KeyPressed KeyboardEvent
  | ArtistChosen Artist

component :: forall query input output m. MonadAff m => H.Component query input output m
component = H.mkComponent
  { initialState: \_ -> { route: Cover, artist: Tenniel }
  , render
  , eval: H.mkEval $ H.defaultEval { handleAction = handleAction, initialize = Just Initialize }
  }

handleAction :: forall output m. MonadAff m => Action -> H.HalogenM State Action Slots output m Unit
handleAction = case _ of
  Initialize -> do
    remembered <- H.liftEffect rememberedArtist
    for_ remembered \artist -> H.modify_ _ { artist = artist }
    windowTarget <- H.liftEffect (toEventTarget <$> window)
    void $ H.subscribe $ eventListener hashchange windowTarget (const (Just LocationChanged))
    void $ H.subscribe $ eventListener keydown windowTarget (map KeyPressed <<< KeyboardEvent.fromEvent)
    handleAction LocationChanged
  LocationChanged -> do
    before <- H.gets _.route
    address <- H.liftEffect (window >>= location >>= hash)
    let
      route = parseRoute address
      canonical = printRoute route
    -- An old or malformed link is replaced by the route it now means,
    -- without adding a step to the browser's history.
    when (canonical /= address) do
      H.liftEffect (window >>= history >>= replaceState (unsafeToForeign unit) (DocumentTitle "") (URL canonical))
    H.modify_ _ { route = route }
    H.liftEffect (window >>= document >>= setTitle (titleOf route))
    when (route /= before) (H.liftEffect (window >>= scroll 0 0))
  ArtistChosen artist -> do
    H.modify_ _ { artist = artist }
    H.liftEffect (rememberArtist artist)
  -- ← and → move between creatures on Story and Anatomy. On Watch they
  -- step the reel instead (`Zoo.Playback` listens for them there).
  KeyPressed event -> do
    route <- H.gets _.route
    for_ (creatureStep route (KeyboardEvent.key event)) \destination ->
      unless (modified event || typing event) do
        H.liftEffect (preventDefault (KeyboardEvent.toEvent event))
        H.liftEffect (window >>= location >>= setHash (printRoute destination))
  where
  modified event = KeyboardEvent.metaKey event || KeyboardEvent.ctrlKey event || KeyboardEvent.altKey event || KeyboardEvent.shiftKey event

  typing event =
    let
      into = target (KeyboardEvent.toEvent event)
    in
      maybe false (const true) (into >>= HTMLInputElement.fromEventTarget)
        || maybe false (const true) (into >>= HTMLTextAreaElement.fromEventTarget)

artistStorageKey :: String
artistStorageKey = "morphism-zoo:illustrator"

-- | The reader's earlier choice of portraits, if the browser kept one.
-- | Storage can be missing or refuse access (a private window, blocked
-- | site data); the page then shows the default.
rememberedArtist :: Effect (Maybe Artist)
rememberedArtist = do
  stored <- try (window >>= localStorage >>= getItem artistStorageKey)
  pure case stored of
    Right (Just key) -> artistFromKey key
    _ -> Nothing

rememberArtist :: Artist -> Effect Unit
rememberArtist artist =
  void (try (window >>= localStorage >>= setItem artistStorageKey (artistKey artist)))

-- | Where ← or → goes from a page, if anywhere.
creatureStep :: Route -> String -> Maybe Route
creatureStep route key = case route of
  CreatureView species view | view == Story || view == Anatomy -> do
    let { previous, next } = neighbours species
    neighbour <- case key of
      "ArrowLeft" -> previous
      "ArrowRight" -> next
      _ -> Nothing
    pure (CreatureView neighbour.creature.species view)
  _ -> Nothing

titleOf :: Route -> String
titleOf = case _ of
  Cover -> "The Morphism Zoo"
  AnatomyRoom -> "The Anatomy Room · The Morphism Zoo"
  CreatureView species view ->
    maybe "" _.creature.scheme (exhibitOf species) <> " · " <> viewName view <> " · The Morphism Zoo"
  where
  viewName = case _ of
    Story -> "Story"
    Watch _ -> "Watch"
    Anatomy -> "Anatomy"

render :: forall m. MonadAff m => State -> H.ComponentHTML Action Slots m
render { route, artist } = case route of
  Cover ->
    HH.div [ HP.class_ (HH.ClassName "zoo-book") ]
      [ HH.div [ HP.class_ (HH.ClassName "page-frame") ] [ cover artist ] ]
  AnatomyRoom ->
    HH.div [ HP.class_ (HH.ClassName "zoo-book math-mode") ]
      [ topBar InAnatomyRoom, Anatomy.page ]
  CreatureView species view -> case exhibitOf species of
    Nothing -> HH.text ""
    Just exhibit -> case view of
      Story ->
        HH.div [ HP.class_ (HH.ClassName "zoo-book view--story") ]
          [ topBar (AtCreature species view)
          , HH.div [ HP.class_ (HH.ClassName "page-frame") ] [ Zoo.page { artist, choose: ArtistChosen } exhibit ]
          ]
      Anatomy ->
        HH.div [ HP.class_ (HH.ClassName "zoo-book math-mode view--anatomy") ]
          [ topBar (AtCreature species view), Museum.page exhibits exhibit ]
      Watch reel ->
        HH.div [ HP.class_ (HH.ClassName "zoo-book view--watch") ]
          [ topBar (AtCreature species view), watch exhibit reel ]

-- | The Watch view: the reel, stepped through, and under it the creature's
-- | other reels (its plate, and the Museum's law transformations).
watch :: forall m. MonadAff m => Exhibit -> Reel -> H.ComponentHTML Action Slots m
watch exhibit reel =
  HH.main [ HP.class_ (HH.ClassName "watch-page") ]
    [ fromMaybe unknownReel playing
    , HH.nav [ HP.class_ (HH.ClassName "watch-reels") ]
        [ HH.h3 [ HP.class_ (HH.ClassName "watch-reels-title") ] [ HH.text "Reels" ]
        , HH.ul_ (reelLink <$> reels)
        ]
    ]
  where
  species = exhibit.creature.species
  morphs = transformationsFor species

  reels =
    [ { reel: PlateReel, words: "The run of " <> exhibit.creature.scheme, caption: exhibit.museum.plateCaption } ]
      <> (morphs <#> \one -> { reel: MorphReel one.name, words: one.title, caption: one.caption })

  reelLink entry =
    HH.li_
      [ HH.a
          ( [ HP.class_ (HH.ClassName ("watch-reel" <> if entry.reel == reel then " watch-reel--current" else ""))
            , HP.href (printRoute (CreatureView species (Watch entry.reel)))
            ]
              <> (if entry.reel == reel then [ HP.attr (HH.AttrName "aria-current") "true" ] else [])
          )
          [ HH.text entry.words ]
      , HH.text " "
      , HH.span [ HP.class_ (HH.ClassName "watch-reel-caption") ] [ HH.text entry.caption ]
      ]

  playing = case reel of
    PlateReel -> Just $ open
      { container: "stage-" <> exhibit.creature.scheme
      , title: exhibit.creature.museumTitle
      , colour: exhibit.creature.colour
      , style: exhibit.style
      , frames: exhibit.trace
      , lines: spoken
      }
    MorphReel name -> do
      one <- Array.find (\candidate -> candidate.name == name) morphs
      pure $ open
        { container: "stage-morph-" <> name
        , title: one.title
        , colour: one.colour
        , style: one.style
        , frames: one.frames
        , lines: Just <$> one.lines
        }

  open input = HH.slot_ playbackSlot (printRoute (CreatureView species (Watch reel))) Playback.component input

  unknownReel = HH.p [ HP.class_ (HH.ClassName "watch-unknown") ] [ HH.text "There is no reel by that name. Choose one below." ]

  -- What the Zoo says about a frame, where a panel shows it.
  spoken = exhibit.trace <#> \frame ->
    _.speech <$> Array.find (\panel -> panel.frame.step == frame.step) exhibit.zoo.panels

-- | The cover: the mirror of folds and unfolds, drawn by HATS from the law
-- | registry (`Zoo.Cover`).
-- | The Museum's invitation, which used to be a page of its own at the end
-- | of the book, is folded in here, with the way into the anatomy room.
cover :: forall m. MonadAff m => Artist -> H.ComponentHTML Action Slots m
cover artist =
  HH.div [ HP.class_ (HH.ClassName "book-page cover-page") ]
    [ HH.div [ HP.class_ (HH.ClassName "cover-content") ]
        [ HH.h1 [ HP.class_ (HH.ClassName "cover-title") ] [ HH.text "The Morphism Zoo" ]
        , HH.p [ HP.class_ (HH.ClassName "cover-subtitle") ] [ HH.text "A friendly guide to recursion schemes" ]
        , HH.div [ HP.class_ (HH.ClassName "cover-sides") ]
            [ HH.span [ HP.class_ (HH.ClassName "cover-side cover-side--fold") ] [ HH.text "folds" ]
            , HH.span [ HP.class_ (HH.ClassName "cover-side cover-side--axis") ] [ HH.text "refolds" ]
            , HH.span [ HP.class_ (HH.ClassName "cover-side cover-side--unfold") ] [ HH.text "unfolds" ]
            ]
        , HH.div [ HP.class_ (HH.ClassName "cover-dag") ] [ HH.slot_ drawingSlot "cover" HatsView.component { container: "cover-drawing", drawing: Cover.cover } ]
        , HH.p [ HP.class_ (HH.ClassName "cover-legend") ]
            [ HH.text "An arrow runs from a creature to one that can do everything it can, and more. A dashed arc joins a fold to its dual: each has a tested law that rebuilds its input unchanged, and the two laws are mirror images of each other, "
            , HH.code_ [ HH.text "embed" ]
            , HH.text " against "
            , HH.code_ [ HH.text "project" ]
            , HH.text ". Every line here is drawn only because a law in the test suite says it may be."
            ]
        , HH.p [ HP.class_ (HH.ClassName "cover-hint") ] [ HH.text "tap a creature to visit its page" ]
        , HH.aside [ HP.class_ (HH.ClassName "reptile-house") ]
            [ vignette "reptile-house-plate" (reptileHouse artist)
            , HH.h3_ [ HH.text "The reptile house" ]
            , HH.p_
                [ HH.text "Not yet open. matryoshka also ships chrono and codyna, prepro and postpro, and the elgot variants. They will live here when the eleven above have earned their keep." ]
            ]
        , HH.section [ HP.class_ (HH.ClassName "cover-museum") ]
            [ HH.p [ HP.class_ (HH.ClassName "museum-invite-question") ]
                [ HH.text "Would you like to see what they look like on the inside?" ]
            , HH.h2 [ HP.class_ (HH.ClassName "cover-museum-title") ] [ HH.text "The Anatomical Museum" ]
            , HH.p [ HP.class_ (HH.ClassName "museum-invite-subtitle") ]
                [ HH.text "Type signatures, substitutions & the algebra beneath" ]
            , HH.a [ HP.class_ (HH.ClassName "cover-anatomy-room"), HP.href (printRoute AnatomyRoom) ]
                [ HH.text "Enter the anatomy room →" ]
            , HH.p [ HP.class_ (HH.ClassName "cover-museum-note") ]
                [ HH.text "where every generalised fold is one machine with a distributive law. Or start with "
                , HH.a [ HP.class_ (HH.ClassName "museum-link-text"), HP.href (printRoute (CreatureView Cata Anatomy)) ] [ HH.text "the anatomy of cata" ]
                , HH.text "."
                ]
            ]
        , HH.footer [ HP.class_ (HH.ClassName "cover-footer") ] [ artistSwitch artist ArtistChosen ]
        ]
    ]
