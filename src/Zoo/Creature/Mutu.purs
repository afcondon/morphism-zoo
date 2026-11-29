-- | The mutumorphism: two folds holding hands, each reading the other's
-- | result at every child.
-- |
-- | The example, in both registers: is 4 even? Even-ness and odd-ness of a
-- | Peano natural, each defined by the other one step down.
module Zoo.Creature.Mutu
  ( creature
  , number
  , isOdd
  , isEven
  , answered
  , observed
  ) where

import Data.Tuple (Tuple(..))
import Matryoshka (GAlgebra, mutu)
import Zoo.Functor.Natural (Natural, NaturalF(..), fromInt)
import Zoo.Species (Colour(..), Creature, SchemeModule(..), Side(..), Species(..))
import Zoo.Trace.Observe (MutuStep, Observed, observeMutu)

creature :: Creature
creature =
  { species: Mutu
  , scheme: "mutu"
  , home: FoldModule
  , title: "The Mutumorphism"
  , museumTitle: "Mutumorphism"
  , tagline: "Two folds holding hands"
  , colour: Colour "#1B998B"
  , side: FoldSide
  }

number :: Natural
number = fromInt 4

-- | A successor is odd when its predecessor is even. Each child arrives as
-- | (even-ness, odd-ness) of the predecessor.
isOdd :: GAlgebra (Tuple Boolean) NaturalF Boolean
isOdd = case _ of
  Zero -> false
  Successor (Tuple predecessorIsEven _) -> predecessorIsEven

-- | A successor is even when its predecessor is odd. Each child arrives as
-- | (odd-ness, even-ness) of the predecessor.
isEven :: GAlgebra (Tuple Boolean) NaturalF Boolean
isEven = case _ of
  Zero -> true
  Successor (Tuple predecessorIsOdd _) -> predecessorIsOdd

answered :: Boolean
answered = mutu isOdd isEven number

observed :: Observed (MutuStep Boolean Boolean) Boolean
observed = observeMutu isOdd isEven number
