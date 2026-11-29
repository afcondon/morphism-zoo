-- | The Zoo register: a creature's Story view, its picture-book page.
-- |
-- | The creature's portrait stands beside its title. Each comic panel is a
-- | frame of the creature's trace, drawn by HATS; each speech bubble's
-- | numbers come from that frame. Below the strip, full width, is the one
-- | block of code the Zoo shows (the algebra or coalgebra), set by Specimen
-- | in the picture-book skin, and then one line that says what the run does,
-- | with a link to Watch it. Nothing plays here.
module Zoo.Zoo
  ( page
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
import Zoo.Portraits (figure, portraitOf)
import Zoo.Species (Colour(..))
import Zoo.Typeset (codeBlock)

page :: forall action m. MonadAff m => Exhibit -> H.ComponentHTML action Slots m
page exhibit =
  HH.div [ HP.class_ (HH.ClassName "book-page chapter-page story-split") ]
    [ header exhibit
    , HH.div [ HP.class_ (HH.ClassName "story-explanation") ] explanation
    ]
  where
  explanation =
    [ HH.div [ HP.class_ (HH.ClassName "comic-strip") ]
        (Array.mapWithIndex panel exhibit.zoo.panels)
    , HH.div [ HP.class_ (HH.ClassName "comic-panel algebra-panel") ]
        [ codeBlock "picture-book" exhibit.zoo.algebra ]
    , HH.div [ HP.class_ (HH.ClassName "watch-again") ]
        [ HH.p [ HP.class_ (HH.ClassName "speech-bubble watch-again-line") ] [ HH.text exhibit.zoo.replay ]
        , watchLink exhibit.creature.species PlateReel "watch this →"
        ]
    , footer exhibit.creature.species Story
    ]

  container role = "zoo-" <> exhibit.creature.scheme <> "-" <> role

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
-- | beneath it, then the caption and credit. It stays in
-- | view while the explanation scrolls beside it.
header :: forall w action. Exhibit -> HH.HTML w action
header exhibit =
  HH.header [ HP.class_ (HH.ClassName "chapter-header story-portrait-column") ]
    [ figure
        { name: exhibit.creature.scheme, colour: exhibit.creature.colour, className: "creature-portrait" }
        [ HH.div [ HP.class_ (HH.ClassName "chapter-heading") ]
            [ HH.h2 [ HP.class_ (HH.ClassName "chapter-title"), HP.style ("color: " <> colourOf exhibit) ]
                [ HH.text exhibit.creature.title ]
            , HH.p [ HP.class_ (HH.ClassName "chapter-tagline") ] [ HH.text exhibit.creature.tagline ]
            ]
        ]
        (portraitOf exhibit.creature.species)
    ]

colourOf :: Exhibit -> String
colourOf { creature: { colour: Colour colour } } = colour
