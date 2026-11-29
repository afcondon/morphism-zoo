-- | Moving about: the top bar on every creature view, the previous / next
-- | line at the foot of a page, and the links between the views.
-- |
-- | The bar has three parts, in the same places in every view: the title
-- | (to the cover); the eleven creatures as dots in their colours, in book
-- | order, the current one enlarged and named; and the Story · Watch ·
-- | Anatomy switch. The two axes are independent: a dot keeps the view, a
-- | switch keeps the creature. Everything in it is a plain link, so the
-- | browser's back, a new tab and a pasted URL all work.
module Zoo.Navigation
  ( Place(..)
  , topBar
  , neighbours
  , footer
  , watchLink
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), maybe)
import Halogen.HTML as HH
import Halogen.HTML.Properties as HP
import Halogen.HTML.Properties.ARIA as ARIA
import Zoo.Exhibit (Exhibit, exhibitOf, exhibits)
import Zoo.Route (Reel(..), Route(..), View(..), ViewKind(..), allViewKinds, kindOf, printRoute, viewKindName, viewOfKind)
import Zoo.Species (Colour(..), Species)

-- | Where the bar is shown: on a view of a creature, or in the anatomy room
-- | (whose dots open each creature's anatomy).
data Place
  = AtCreature Species View
  | InAnatomyRoom

-- | The register the bar is lettered in: the Zoo's hand on Story, the
-- | Museum's small caps elsewhere.
lettering :: Place -> String
lettering = case _ of
  AtCreature _ Story -> "top-bar--hand"
  _ -> "top-bar--museum"

topBar :: forall w i. Place -> HH.HTML w i
topBar place =
  HH.nav [ HP.class_ (HH.ClassName ("top-bar " <> lettering place)), ARIA.label "The Morphism Zoo" ]
    [ HH.a [ HP.class_ (HH.ClassName "top-bar-title"), HP.href (printRoute Cover) ] [ HH.text "The Morphism Zoo" ]
    , HH.ol [ HP.class_ (HH.ClassName "top-bar-creatures") ] (dot <$> exhibits)
    , switch
    ]
  where
  -- The view a dot opens: this view of that creature.
  viewThere = case place of
    AtCreature _ view -> viewOfKind (kindOf view)
    InAnatomyRoom -> Anatomy

  isCurrent species = case place of
    AtCreature current _ -> current == species
    InAnatomyRoom -> false

  dot :: Exhibit -> HH.HTML w i
  dot exhibit =
    let
      species = exhibit.creature.species
      Colour colour = exhibit.creature.colour
      current = isCurrent species
    in
      HH.li [ HP.class_ (HH.ClassName "top-bar-creature") ]
        [ HH.a
            ( [ HP.class_ (HH.ClassName ("creature-dot" <> if current then " creature-dot--current" else ""))
              , HP.href (printRoute (CreatureView species viewThere))
              , HP.style ("--creature-colour: " <> colour)
              , HP.attr (HH.AttrName "data-species") exhibit.creature.scheme
              , ARIA.label exhibit.creature.scheme
              ]
                <> (if current then [ HP.attr (HH.AttrName "aria-current") "page" ] else [])
            )
            [ HH.span [ HP.class_ (HH.ClassName "creature-dot-disc") ] []
            , HH.span [ HP.class_ (HH.ClassName "creature-dot-name") ] [ HH.text exhibit.creature.scheme ]
            ]
        ]

  switch = case place of
    AtCreature species view ->
      HH.ul [ HP.class_ (HH.ClassName "top-bar-views") ]
        ( allViewKinds <#> \kind ->
            let
              current = kind == kindOf view
            in
              HH.li_
                [ HH.a
                    ( [ HP.class_ (HH.ClassName ("view-switch view-switch--" <> slugOf kind <> if current then " view-switch--current" else ""))
                      , HP.href (printRoute (CreatureView species (viewOfKind kind)))
                      ]
                        <> (if current then [ HP.attr (HH.AttrName "aria-current") "page" ] else [])
                    )
                    [ HH.text (viewKindName kind) ]
                ]
        )
    InAnatomyRoom ->
      HH.p [ HP.class_ (HH.ClassName "top-bar-views top-bar-room") ] [ HH.text "The Anatomy Room" ]

  slugOf = case _ of
    StoryKind -> "story"
    WatchKind -> "watch"
    AnatomyKind -> "anatomy"

-- | The creatures before and after this one, in book order.
neighbours :: Species -> { previous :: Maybe Exhibit, next :: Maybe Exhibit }
neighbours species = case Array.findIndex (\exhibit -> exhibit.creature.species == species) exhibits of
  Just index -> { previous: if index == 0 then Nothing else Array.index exhibits (index - 1), next: Array.index exhibits (index + 1) }
  Nothing -> { previous: Nothing, next: Nothing }

-- | "‹ cata · para ›" at the foot of a Story or Anatomy page: the
-- | neighbouring creatures, in this view. At either end of the book, the
-- | cover.
footer :: forall w i. Species -> View -> HH.HTML w i
footer species view =
  HH.nav [ HP.class_ (HH.ClassName "page-foot"), ARIA.label "Previous and next creature" ]
    [ maybe (link "page-foot-previous" Cover "‹ the cover") (\exhibit -> link "page-foot-previous" (there exhibit) ("‹ " <> exhibit.creature.scheme)) previous
    , HH.span [ HP.class_ (HH.ClassName "page-foot-separator") ] [ HH.text " · " ]
    , maybe (link "page-foot-next" Cover "the cover ›") (\exhibit -> link "page-foot-next" (there exhibit) (exhibit.creature.scheme <> " ›")) next
    ]
  where
  { previous, next } = neighbours species
  there exhibit = CreatureView exhibit.creature.species view
  link name route words = HH.a [ HP.class_ (HH.ClassName name), HP.href (printRoute route) ] [ HH.text words ]

-- | "watch this →": a link from Story or Anatomy to Watch, at a reel.
watchLink :: forall w i. Species -> Reel -> String -> HH.HTML w i
watchLink species reel words =
  HH.a
    [ HP.id (identity reel)
    , HP.class_ (HH.ClassName "watch-link")
    , HP.href (printRoute (CreatureView species (Watch reel)))
    ]
    [ HH.text words ]
  where
  identity = case _ of
    PlateReel -> "watch-" <> maybe "" _.creature.scheme (exhibitOf species)
    MorphReel name -> "watch-morph-" <> name
