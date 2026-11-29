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
import Zoo.Species (Colour(..), Portrait(..))
import Zoo.Typeset (codeBlock)

page :: forall action m. MonadAff m => Exhibit -> H.ComponentHTML action Slots m
page exhibit =
  HH.div [ HP.class_ (HH.ClassName "book-page chapter-page") ]
    [ header exhibit
    , HH.div [ HP.class_ (HH.ClassName "comic-strip") ]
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
  where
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

header :: forall w i. Exhibit -> HH.HTML w i
header exhibit =
  HH.header [ HP.class_ (HH.ClassName "chapter-header") ]
    [ portrait exhibit
    , HH.div [ HP.class_ (HH.ClassName "chapter-heading") ]
        [ HH.h2 [ HP.class_ (HH.ClassName "chapter-title"), HP.style ("color: " <> colourOf exhibit) ]
            [ HH.text exhibit.creature.title ]
        , HH.p [ HP.class_ (HH.ClassName "chapter-tagline") ] [ HH.text exhibit.creature.tagline ]
        ]
    ]

colourOf :: Exhibit -> String
colourOf { creature: { colour: Colour colour } } = colour

-- | The creature's portrait, or, until its picture arrives, a neutral
-- | frame in its colour that says one is coming.
portrait :: forall w i. Exhibit -> HH.HTML w i
portrait exhibit = case exhibit.creature.portrait of
  Portrait picture ->
    HH.figure [ HP.class_ (HH.ClassName "creature-portrait"), HP.style ("--creature-colour: " <> colourOf exhibit) ]
      [ -- The line art, multiplied over a flat wash of the creature's
        -- colour, which also evens out the scans' paper tones.
        HH.span [ HP.class_ (HH.ClassName "creature-portrait-wash") ]
          [ HH.img [ HP.src picture.source, HP.alt picture.description, HP.class_ (HH.ClassName "creature-portrait-image") ] ]
      , HH.figcaption [ HP.class_ (HH.ClassName "creature-portrait-caption") ]
          [ HH.text picture.caption
          , HH.span [ HP.class_ (HH.ClassName "creature-portrait-credit") ] [ HH.text picture.credit ]
          ]
      ]
  PortraitToCome ->
    HH.figure
      [ HP.class_ (HH.ClassName "creature-portrait creature-portrait--to-come")
      , HP.style ("--creature-colour: " <> colourOf exhibit)
      , HP.attr (HH.AttrName "role") "img"
      , HP.attr (HH.AttrName "aria-label") ("A portrait of " <> exhibit.creature.scheme <> ", to come")
      ]
      [ HH.span [ HP.class_ (HH.ClassName "creature-portrait-initial") ] [ HH.text exhibit.creature.scheme ]
      , HH.figcaption [ HP.class_ (HH.ClassName "creature-portrait-caption") ] [ HH.text "portrait to come" ]
      ]
