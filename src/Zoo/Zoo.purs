-- | The Zoo register: a creature's picture-book page.
-- |
-- | Each comic panel is a frame of the creature's trace, drawn by HATS; each
-- | speech bubble's numbers come from that frame. Below the strip, full
-- | width, is the one block of code the Zoo shows (the algebra or coalgebra),
-- | set by Specimen in the picture-book skin, and then a scrubbed replay.
module Zoo.Zoo
  ( page
  , peek
  , watchLink
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Effect.Aff.Class (class MonadAff)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Zoo.Exhibit (Exhibit)
import Zoo.PlateView as PlateView
import Zoo.Register (Panel)
import Zoo.Route (Route(..), printRoute)
import Zoo.Slots (Slots, plateSlot)
import Zoo.Species (Colour(..))
import Zoo.Typeset (codeBlock)

page :: forall action m. MonadAff m => action -> Exhibit -> H.ComponentHTML action Slots m
page toAnatomy exhibit =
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
            <> [ watchLink (ZooPlayback exhibit.creature.species) ("watch-zoo-" <> exhibit.creature.scheme) "▶ Watch it, step by step" ]
        )
    , HH.div [ HP.class_ (HH.ClassName "algebra-link") ]
        [ HH.button [ HP.class_ (HH.ClassName "math-button"), HE.onClick \_ -> toAnatomy ]
            [ HH.text "See the anatomy" ]
        ]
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

-- | A link that opens a playback: a plain hash link, so the playback is a
-- | route (Back closes it), and with an id, so focus can return to it.
watchLink :: forall w i. Route -> String -> String -> HH.HTML w i
watchLink route id words =
  HH.a [ HP.id id, HP.class_ (HH.ClassName "watch-link"), HP.href (printRoute route) ] [ HH.text words ]

-- | The page as seen at the edge of the book: its words, not its plates.
peek :: forall w i. Exhibit -> HH.HTML w i
peek exhibit =
  HH.div [ HP.class_ (HH.ClassName "book-page chapter-page") ]
    [ header exhibit
    , HH.div [ HP.class_ (HH.ClassName "comic-strip") ]
        ( exhibit.zoo.panels <#> \{ speech } ->
            HH.div [ HP.class_ (HH.ClassName "comic-panel") ]
              [ HH.div [ HP.class_ (HH.ClassName "speech-bubble") ] [ HH.text speech ] ]
        )
    ]

header :: forall w i. Exhibit -> HH.HTML w i
header exhibit =
  HH.header [ HP.class_ (HH.ClassName "chapter-header") ]
    [ HH.h2 [ HP.class_ (HH.ClassName "chapter-title"), HP.style ("color: " <> colourOf exhibit) ]
        [ HH.text exhibit.creature.title ]
    , HH.p [ HP.class_ (HH.ClassName "chapter-tagline") ] [ HH.text exhibit.creature.tagline ]
    ]
  where
  colourOf { creature: { colour: Colour colour } } = colour
