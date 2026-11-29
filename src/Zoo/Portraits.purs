-- | The creatures' portraits, in two sets, and the switch between them.
-- |
-- | A portrait is data, keyed by (artist, species): adding a plate, or a
-- | commission that replaces one, changes the table below and nothing else.
-- | Sources and licences are in `public/plates/CREDITS.md` (Tenniel) and
-- | `public/plates/audubon/CREDITS.md` (Audubon, and the Beagle's iguana).
-- | The pages show web-sized copies made by `make plates`; Audubon's are
-- | cropped to the birds (`tools/audubon-crops.tsv`).
module Zoo.Portraits
  ( Artist(..)
  , allArtists
  , artistName
  , artistKey
  , artistFromKey
  , Portrait(..)
  , Picture
  , Treatment(..)
  , Credit(..)
  , portraitOf
  , reptileHouse
  , figure
  , vignette
  , creditText
  , artistSwitch
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Zoo.Species (Colour(..), Species(..))

-- | Who illustrated the set on show.
data Artist
  = Tenniel
  | Audubon

derive instance Eq Artist

allArtists :: Array Artist
allArtists = [ Tenniel, Audubon ]

artistName :: Artist -> String
artistName = case _ of
  Tenniel -> "Tenniel"
  Audubon -> "Audubon"

-- | How an artist is written in the reader's browser storage.
artistKey :: Artist -> String
artistKey = case _ of
  Tenniel -> "tenniel"
  Audubon -> "audubon"

artistFromKey :: String -> Maybe Artist
artistFromKey key = Array.find (\artist -> artistKey artist == key) allArtists

-- | How a plate is set on the page.
data Treatment
  -- | Black line art, multiplied over a flat wash of the creature's colour
  -- | (which also evens out the scans' cream and white papers).
  = WashedLineArt
  -- | A plate already coloured by hand, shown plain: the cropped plate on
  -- | its own paper, with the comic panels' thin charcoal outline.
  | HandColoured

derive instance Eq Treatment

data Credit
  -- | "Illustration by <maker>[, <work>], public domain".
  = IllustrationBy String (Maybe String)
  -- | "From <work>, public domain".
  | From String

type Picture =
  { -- | The image's path, relative to `public/`.
    source :: String
  -- | What the picture shows, for the reader who cannot see it.
  , description :: String
  -- | What the plate shows.
  , caption :: String
  , credit :: Credit
  , treatment :: Treatment
  }

-- | A creature's portrait, or the placeholder until its plate is chosen.
data Portrait
  = PortraitToCome
  | Portrait Picture

tenniel :: String -> String -> Portrait
tenniel file plate = Portrait
  { source: "plates/web/" <> file <> ".jpg"
  , description: "John Tenniel's illustration: " <> plate
  , caption: plate
  , credit: IllustrationBy "John Tenniel" Nothing
  , treatment: WashedLineArt
  }

audubon :: String -> String -> Portrait
audubon file plate = Portrait
  { source: "plates/audubon/web/" <> file <> ".jpg"
  , description: "John James Audubon's plate: " <> plate
  , caption: plate
  , credit: IllustrationBy "John James Audubon" (Just "The Birds of America")
  , treatment: HandColoured
  }

portraitOf :: Artist -> Species -> Portrait
portraitOf = case _, _ of
  Tenniel, Cata -> tenniel "cata" "The Caterpillar on the mushroom"
  Tenniel, Ana -> tenniel "ana" "Alice and the Mouse in the pool of tears"
  Tenniel, Para -> PortraitToCome
  Tenniel, Apo -> tenniel "apo" "The Cheshire Cat, grinning"
  Tenniel, Histo -> tenniel "histo" "The Mock Turtle and the Gryphon"
  Tenniel, Futu -> tenniel "futu" "The Sheep knitting in the shop"
  Tenniel, Zygo -> tenniel "zygo" "Alice at croquet, with the flamingo and the hedgehog"
  Tenniel, Gapo -> PortraitToCome
  Tenniel, Mutu -> tenniel "mutu" "The Fish-Footman hands the Frog-Footman the invitation"
  Tenniel, Hylo -> tenniel "hylo" "The Walrus and the Carpenter, with the oysters"
  Tenniel, Dyna -> tenniel "dyna" "The Mad Tea-Party"
  Audubon, Cata -> audubon "cata" "A Brown Creeper climbing a trunk, with Californian Nuthatches (Pl. 415)"
  Audubon, Ana -> audubon "ana" "Baltimore Orioles with their hanging woven nest (Pl. 12)"
  Audubon, Para -> audubon "para" "Mockingbirds defending their nest from a rattlesnake (Pl. 21)"
  Audubon, Apo -> audubon "apo" "Cowbirds, the Cow-pen Bird (Pl. 99)"
  Audubon, Histo -> audubon "histo" "Blue Jays raiding eggs (Pl. 102)"
  Audubon, Futu -> audubon "futu" "A pair of Passenger Pigeons, one feeding the other (Pl. 62)"
  Audubon, Zygo -> audubon "zygo" "Florida Jays (Pl. 87)"
  Audubon, Gapo -> audubon "gapo" "A Frigate Pelican (Pl. 271)"
  Audubon, Mutu -> audubon "mutu" "Ivory-billed Woodpeckers (Pl. 66)"
  Audubon, Hylo -> audubon "hylo" "A Brown Pelican (Pl. 251)"
  Audubon, Dyna -> audubon "dyna" "An Osprey catching a fish (Pl. 81)"

-- | The reptile house's one resident, in each set.
reptileHouse :: Artist -> Portrait
reptileHouse = case _ of
  Tenniel -> tenniel "reptile-house" "The Jabberwock"
  Audubon -> Portrait
    { source: "plates/audubon/web/reptile-house.jpg"
    , description: "The Galápagos land iguana, Amblyrhynchus Demarlii, from the Beagle's zoology"
    , caption: "Amblyrhynchus Demarlii, the Galápagos land iguana (Beagle, Reptiles Pl. 12)"
    , credit: From "The Zoology of the Voyage of H.M.S. Beagle"
    , treatment: HandColoured
    }

-- | A portrait as a figure: the plate, set by its treatment, then whatever
-- | the page puts between (the Story view puts its title there), then the
-- | caption and credit; or a neutral frame that says a plate is coming.
figure
  :: forall w i
   . { name :: String, colour :: Colour, className :: String }
  -> Array (HH.HTML w i)
  -> Portrait
  -> HH.HTML w i
figure { name, colour: Colour colour, className } between = case _ of
  Portrait picture ->
    HH.figure
      [ HP.class_ (HH.ClassName (className <> " " <> className <> "--" <> treatmentClass picture.treatment))
      , HP.style ("--creature-colour: " <> colour)
      ]
      ( [ HH.span [ HP.class_ (HH.ClassName "portrait-frame") ]
            [ HH.img [ HP.src picture.source, HP.alt picture.description, HP.class_ (HH.ClassName "portrait-image") ] ]
        ]
          <> between
          <> [ HH.figcaption [ HP.class_ (HH.ClassName "portrait-caption") ]
                 [ HH.text picture.caption
                 , HH.span [ HP.class_ (HH.ClassName "portrait-credit") ] (credited picture.credit)
                 ]
             ]
      )
  PortraitToCome ->
    HH.figure
      [ HP.class_ (HH.ClassName (className <> " " <> className <> "--to-come"))
      , HP.style ("--creature-colour: " <> colour)
      ]
      ( [ HH.span
            [ HP.class_ (HH.ClassName "portrait-frame")
            , HP.attr (HH.AttrName "role") "img"
            , HP.attr (HH.AttrName "aria-label") ("A portrait of " <> name <> ", to come")
            ]
            [ HH.span [ HP.class_ (HH.ClassName "portrait-initial") ] [ HH.text name ] ]
        ]
          <> between
          <> [ HH.figcaption [ HP.class_ (HH.ClassName "portrait-caption") ] [ HH.text "portrait to come" ] ]
      )
  where
  treatmentClass = case _ of
    WashedLineArt -> "washed"
    HandColoured -> "hand-coloured"

  credited = case _ of
    IllustrationBy maker Nothing -> [ HH.text ("Illustration by " <> maker <> ", public domain") ]
    IllustrationBy maker (Just work) -> [ HH.text ("Illustration by " <> maker <> ", "), HH.i_ [ HH.text work ], HH.text ", public domain" ]
    From work -> [ HH.text "From ", HH.i_ [ HH.text work ], HH.text ", public domain" ]

-- | A small plate with no caption beside it: the caption and credit are
-- | its title.
vignette :: forall w i. String -> Portrait -> HH.HTML w i
vignette className = case _ of
  Portrait picture ->
    HH.img
      [ HP.class_ (HH.ClassName (className <> " " <> className <> "--" <> case picture.treatment of
          WashedLineArt -> "washed"
          HandColoured -> "hand-coloured"))
      , HP.src picture.source
      , HP.alt picture.description
      , HP.title (picture.caption <> ". " <> creditText picture.credit)
      ]
  PortraitToCome -> HH.text ""

-- | A credit as plain text, for a title.
creditText :: Credit -> String
creditText = case _ of
  IllustrationBy maker Nothing -> "Illustration by " <> maker <> ", public domain"
  IllustrationBy maker (Just work) -> "Illustration by " <> maker <> ", " <> work <> ", public domain"
  From work -> "From " <> work <> ", public domain"

-- | "Illustrated by: Tenniel · Audubon".
artistSwitch :: forall w i. Artist -> (Artist -> i) -> HH.HTML w i
artistSwitch current choose =
  HH.p [ HP.class_ (HH.ClassName "artist-switch") ]
    ( [ HH.text "Illustrated by: " ]
        <> Array.intercalate [ HH.text " · " ] (allArtists <#> \artist -> [ button artist ])
    )
  where
  button artist =
    HH.button
      [ HP.class_ (HH.ClassName ("artist-switch-choice artist-switch-choice--" <> artistKey artist <> if artist == current then " artist-switch-choice--current" else ""))
      , HP.attr (HH.AttrName "aria-pressed") (if artist == current then "true" else "false")
      , HE.onClick \_ -> choose artist
      ]
      [ HH.text (artistName artist) ]
