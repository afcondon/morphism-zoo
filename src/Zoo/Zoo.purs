-- | The Zoo register: a creature's Story view, its picture-book page.
-- |
-- | The creature's portrait stands beside its title. Each comic panel is a
-- | frame of the creature's trace, drawn by HATS; each speech bubble's
-- | numbers come from that frame. Below the strip, full width, is the one
-- | block of code the Zoo shows (the algebra or coalgebra), set by Specimen
-- | in the picture-book skin, and then the run's first frame, still, with a
-- | link to Watch it. Nothing plays here.
module Zoo.Zoo
  ( page
  , Illustration
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Effect.Aff.Class (class MonadAff)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Properties as HP
import Zoo.Exhibit (Exhibit)
import Zoo.PlateView as PlateView
import Zoo.Register (Panel)
import Zoo.Navigation (footer, watchLink)
import Zoo.Route (Reel(..), View(..))
import Zoo.Slots (Slots, plateSlot)
import Zoo.Portraits (Artist, artistSwitch, figure, portraitOf)
import Zoo.Species (Colour(..))
import Zoo.Typeset (codeBlock)

-- | Which set of portraits is on show, and how to choose the other.
type Illustration action = { artist :: Artist, choose :: Artist -> action }

page :: forall action m. MonadAff m => Illustration action -> Exhibit -> H.ComponentHTML action Slots m
page illustration exhibit =
  HH.div [ HP.class_ (HH.ClassName "book-page chapter-page story-split") ]
    [ header illustration exhibit
    , HH.div [ HP.class_ (HH.ClassName "story-explanation") ] explanation
    ]
  where
  explanation =
    [ HH.div [ HP.class_ (HH.ClassName "comic-strip") ]
        (Array.mapWithIndex panel exhibit.zoo.panels)
    , HH.div [ HP.class_ (HH.ClassName "comic-panel algebra-panel") ]
        [ codeBlock "picture-book" exhibit.zoo.algebra ]
    , HH.div [ HP.class_ (HH.ClassName "comic-panel flip-book") ]
        ( [ HH.div [ HP.class_ (HH.ClassName "speech-bubble") ]
              [ HH.text exhibit.zoo.replay ]
          ]
            <> stillOfFirstFrame
            <> [ watchLink exhibit.creature.species PlateReel "watch this →" ]
        )
    , footer exhibit.creature.species Story
    ]

  container role = "zoo-" <> exhibit.creature.scheme <> "-" <> role

  stillOfFirstFrame = case Array.head exhibit.trace of
    Just frame ->
      [ HH.slot_ plateSlot (container "flip-book") PlateView.component
          { container: container "flip-book"
          , colour: exhibit.creature.colour
          , style: exhibit.style
          , sizing: exhibit.trace
          , frame
          , caption: Nothing
          }
      ]
    Nothing -> []

  panel :: Int -> Panel -> H.ComponentHTML action Slots m
  panel index { frame, speech } =
    HH.div [ HP.class_ (HH.ClassName "comic-panel") ]
      ( [ HH.div [ HP.class_ (HH.ClassName "speech-bubble") ] [ HH.text speech ]
        , HH.slot_ plateSlot (container ("panel-" <> show index))
            PlateView.component
            { container: container ("panel-" <> show index)
            , colour: exhibit.creature.colour
            , style: exhibit.style
            , sizing: exhibit.trace
            , frame
            , caption: Nothing
            }
        ]
      )

-- | The left column: the portrait, large, with the title and tagline
-- | beneath it, then the caption and credit, then the switch. It stays in
-- | view while the explanation scrolls beside it.
header :: forall w action. Illustration action -> Exhibit -> HH.HTML w action
header { artist, choose } exhibit =
  HH.header [ HP.class_ (HH.ClassName "chapter-header story-portrait-column") ]
    [ figure
        { name: exhibit.creature.scheme, colour: exhibit.creature.colour, className: "creature-portrait" }
        [ HH.div [ HP.class_ (HH.ClassName "chapter-heading") ]
            [ HH.h2 [ HP.class_ (HH.ClassName "chapter-title"), HP.style ("color: " <> colourOf exhibit) ]
                [ HH.text exhibit.creature.title ]
            , HH.p [ HP.class_ (HH.ClassName "chapter-tagline") ] [ HH.text exhibit.creature.tagline ]
            ]
        ]
        (portraitOf artist exhibit.creature.species)
    , artistSwitch artist choose
    ]

colourOf :: Exhibit -> String
colourOf { creature: { colour: Colour colour } } = colour
