-- | The creatures' portraits.
-- |
-- | A portrait is data, one row per species: a later commission replaces
-- | the table below and nothing else. Today the plates are John Tenniel's
-- | *Alice* illustrations, and two from his 1848 Aesop (sources and licences in `public/plates/CREDITS.md`),
-- | shown from the web-sized copies `make plates` makes, as line art
-- | multiplied over a wash of the creature's colour.
module Zoo.Portraits
  ( Portrait(..)
  , Picture
  , portraitOf
  , reptileHouse
  , figure
  , vignette
  ) where

import Prelude

import Halogen.HTML as HH
import Halogen.HTML.Properties as HP
import Zoo.Species (Colour(..), Species(..))

type Picture =
  { -- | The image's path, relative to `public/`.
    source :: String
  -- | What the picture shows, for the reader who cannot see it.
  , description :: String
  -- | What the plate shows.
  , caption :: String
  -- | Who made it, and on what terms it is shown.
  , credit :: String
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
  , credit: "Illustration by John Tenniel, public domain"
  }

portraitOf :: Species -> Portrait
portraitOf = case _ of
  Cata -> tenniel "cata" "The Caterpillar on the mushroom"
  Ana -> tenniel "ana" "Alice and the Mouse in the pool of tears"
  Para -> tenniel "para" "The Dog and the Shadow (Aesop)"
  Apo -> tenniel "apo" "The Cheshire Cat, grinning"
  Histo -> tenniel "histo" "The Mock Turtle and the Gryphon"
  Futu -> tenniel "futu" "The Sheep knitting in the shop"
  Zygo -> tenniel "zygo" "Alice at croquet, with the flamingo and the hedgehog"
  Gapo -> tenniel "gapo" "The Lion in the net (Aesop: the Lion and the Mouse)"
  Mutu -> tenniel "mutu" "The Fish-Footman hands the Frog-Footman the invitation"
  Hylo -> tenniel "hylo" "The Walrus and the Carpenter, with the oysters"
  Dyna -> tenniel "dyna" "The Mad Tea-Party"

-- | The reptile house's one resident.
reptileHouse :: Portrait
reptileHouse = tenniel "reptile-house" "The Jabberwock"

-- | A portrait as a figure: the plate, then whatever the page puts between
-- | (the Story view puts its title there), then the caption and credit; or
-- | a neutral frame that says a plate is coming.
figure
  :: forall w i
   . { name :: String, colour :: Colour, className :: String }
  -> Array (HH.HTML w i)
  -> Portrait
  -> HH.HTML w i
figure { name, colour: Colour colour, className } between = case _ of
  Portrait picture ->
    HH.figure
      [ HP.class_ (HH.ClassName (className <> " " <> className <> "--washed"))
      , HP.style ("--creature-colour: " <> colour)
      ]
      ( [ HH.span [ HP.class_ (HH.ClassName "portrait-frame") ]
            [ HH.img [ HP.src picture.source, HP.alt picture.description, HP.class_ (HH.ClassName "portrait-image") ] ]
        ]
          <> between
          <> [ HH.figcaption [ HP.class_ (HH.ClassName "portrait-caption") ]
                 [ HH.text picture.caption
                 , HH.span [ HP.class_ (HH.ClassName "portrait-credit") ] [ HH.text picture.credit ]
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

-- | A small plate with no caption beside it: the caption and credit are
-- | its title.
vignette :: forall w i. String -> Portrait -> HH.HTML w i
vignette className = case _ of
  Portrait picture ->
    HH.img
      [ HP.class_ (HH.ClassName className)
      , HP.src picture.source
      , HP.alt picture.description
      , HP.title (picture.caption <> ". " <> picture.credit)
      ]
  PortraitToCome -> HH.text ""
