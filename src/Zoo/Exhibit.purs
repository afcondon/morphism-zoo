-- | The exhibits, in page order (the order of `Species`): each fold beside
-- | its dual, mutu alone, the refolds last.
module Zoo.Exhibit
  ( exhibits
  , exhibitOf
  , module Zoo.Register
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe)
import Zoo.Creature.Cata as Cata
import Zoo.Creature.Ana as Ana
import Zoo.Creature.Para as Para
import Zoo.Creature.Apo as Apo
import Zoo.Creature.Histo as Histo
import Zoo.Creature.Futu as Futu
import Zoo.Creature.Zygo as Zygo
import Zoo.Creature.Gapo as Gapo
import Zoo.Creature.Mutu as Mutu
import Zoo.Creature.Hylo as Hylo
import Zoo.Creature.Dyna as Dyna
import Zoo.Register (Exhibit)
import Zoo.Species (Species)

exhibits :: Array Exhibit
exhibits =
  [ Cata.exhibit
  , Ana.exhibit
  , Para.exhibit
  , Apo.exhibit
  , Histo.exhibit
  , Futu.exhibit
  , Zygo.exhibit
  , Gapo.exhibit
  , Mutu.exhibit
  , Hylo.exhibit
  , Dyna.exhibit
  ]

exhibitOf :: Species -> Maybe Exhibit
exhibitOf species = Array.find (\exhibit -> exhibit.creature.species == species) exhibits
