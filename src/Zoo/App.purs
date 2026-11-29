-- | The book and the museum, and moving between them.
module Zoo.App
  ( component
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Effect.Aff.Class (class MonadAff)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Halogen.Query.Event (eventListener)
import Web.HTML (window)
import Web.HTML.Event.HashChangeEvent.EventTypes (hashchange)
import Web.HTML.Location (hash, setHash)
import Web.HTML.Window (location, scroll, toEventTarget)
import Zoo.Exhibit (Exhibit, exhibitOf, exhibits)
import Zoo.Museum as Museum
import Zoo.Route (Route(..), parseRoute, printRoute)
import Zoo.Slots (Slots)
import Zoo.Zoo as Zoo

type State = { route :: Route }

data Action
  = Initialize
  | Navigated Route
  | LocationChanged

component :: forall query input output m. MonadAff m => H.Component query input output m
component = H.mkComponent
  { initialState: \_ -> { route: Cover }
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
    address <- H.liftEffect (window >>= location >>= hash)
    H.modify_ _ { route = parseRoute address }
    H.liftEffect (window >>= scroll 0 0)
  Navigated route ->
    H.liftEffect (window >>= location >>= setHash (printRoute route))

render :: forall m. MonadAff m => State -> H.ComponentHTML Action Slots m
render state = case state.route of
  MuseumPage species -> case exhibitOf species of
    Just exhibit ->
      HH.div [ HP.class_ (HH.ClassName "zoo-book math-mode") ]
        [ Museum.page { toMuseum: Navigated <<< MuseumPage, toZoo: Navigated <<< ZooPage } exhibits exhibit ]
    Nothing -> book Cover
  route -> book route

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
    Nothing -> cover
  MuseumInvite -> museumInvite
  _ -> cover

-- | The cover is phase 4 of the rebuild (the mirror of folds and unfolds,
-- | its arrows generated from the law registry). Until then it is a
-- | labelled placeholder.
cover :: forall w. HH.HTML w Action
cover =
  HH.div [ HP.class_ (HH.ClassName "book-page cover-page") ]
    [ HH.div [ HP.class_ (HH.ClassName "cover-content") ]
        [ HH.h1 [ HP.class_ (HH.ClassName "cover-title") ] [ HH.text "The Morphism Zoo" ]
        , HH.p [ HP.class_ (HH.ClassName "cover-subtitle") ] [ HH.text "A friendly guide to recursion schemes" ]
        , HH.div [ HP.class_ (HH.ClassName "cover-dag cover-placeholder") ]
            [ HH.p_ [ HH.text "Placeholder: the cover's mirror of folds and unfolds, with its arrows drawn from the law registry, is built in phase 4." ]
            , HH.p_ (exhibits <#> creatureLink)
            ]
        , HH.p [ HP.class_ (HH.ClassName "cover-museum-link") ]
            [ HH.span
                [ HP.class_ (HH.ClassName "museum-link-text")
                , HE.onClick \_ -> Navigated MuseumInvite
                ]
                [ HH.text "visit the Anatomical Museum" ]
            ]
        ]
    ]
  where
  creatureLink :: Exhibit -> HH.HTML w Action
  creatureLink exhibit =
    HH.button
      [ HP.class_ (HH.ClassName "math-button")
      , HE.onClick \_ -> Navigated (ZooPage exhibit.creature.species)
      ]
      [ HH.text exhibit.creature.title ]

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
