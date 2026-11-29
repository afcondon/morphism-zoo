-- | The exhibits: every creature the Zoo can show in both registers.
-- |
-- | Phase 2 of the rebuild has one, cata; the other creatures have their
-- | examples, algebras, traces and laws (phase 1) but not yet their pages.
module Zoo.Exhibit
  ( Exhibit
  , exhibits
  , exhibitOf
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe)
import Zoo.Creature.Cata as Cata
import Zoo.Register (MuseumRegister, ZooRegister)
import Zoo.Species (Creature, Species)
import Zoo.Trace.Frame (Frame)

type Exhibit =
  { creature :: Creature
  , trace :: Array Frame
  , zoo :: ZooRegister
  , museum :: MuseumRegister
  }

exhibits :: Array Exhibit
exhibits =
  [ { creature: Cata.creature, trace: Cata.trace, zoo: Cata.zoo, museum: Cata.museum } ]

exhibitOf :: Species -> Maybe Exhibit
exhibitOf species = Array.find (\exhibit -> exhibit.creature.species == species) exhibits
