-- | The anamorphism: unfold a structure from a seed, top down.
-- |
-- | The example, in both registers: count down from 4, giving [4, 3, 2, 1].
module Zoo.Creature.Ana
  ( creature
  , seed
  , countdown
  , counted
  , observed
  ) where

import Prelude

import Matryoshka (Coalgebra, ana)
import Zoo.Functor.List (List, ListF(..), toArray)
import Zoo.Species (Colour(..), Creature, SchemeModule(..), Side(..), Species(..))
import Zoo.Trace.Observe (Observed, UnfoldStep, observeAna)

creature :: Creature
creature =
  { species: Ana
  , scheme: "ana"
  , home: UnfoldModule
  , title: "The Anamorphism"
  , museumTitle: "Anamorphism"
  , tagline: "Unfolds a structure from the top down"
  , colour: Colour "#4D8BF5"
  , side: UnfoldSide
  }

seed :: Int
seed = 4

-- | One layer from one seed: the cell, and the seed of the rest.
countdown :: Coalgebra (ListF Int) Int
countdown remaining
  | remaining <= 0 = Nil
  | otherwise = Cons remaining (remaining - 1)

counted :: Array Int
counted = toArray (ana countdown seed :: List Int)

observed :: Observed (UnfoldStep (ListF Int) Int Int) (List Int)
observed = observeAna countdown seed
