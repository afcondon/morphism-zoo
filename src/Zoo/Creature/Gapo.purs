-- | The generalised apomorphism: an unfold that may hand its seed over to
-- | a helper unfold, which finishes the structure on its own.
-- |
-- | The example, in both registers: a mountain. The main coalgebra climbs
-- | 1, 2, 3; at the top it hands its seed (`Left`) to a helper coalgebra,
-- | which descends 2, 1.
module Zoo.Creature.Gapo
  ( creature
  , start
  , peak
  , descend
  , climb
  , mountain
  , observed
  ) where

import Prelude

import Data.Either (Either(..))
import Matryoshka (Coalgebra, GCoalgebra, gapo)
import Zoo.Functor.List (List, ListF(..), toArray)
import Zoo.Species (Colour(..), Creature, SchemeModule(..), Side(..), Species(..))
import Zoo.Trace.Observe (GapoStep, Observed, observeGapo)

creature :: Creature
creature =
  { species: Gapo
  , scheme: "gapo"
  , home: UnfoldModule
  , title: "The Generalised Apomorphism"
  , museumTitle: "Generalised Apomorphism"
  , tagline: "An unfold that hands over to a helper unfold"
  , colour: Colour "#A3D977"
  , side: UnfoldSide
  }

start :: Int
start = 1

peak :: Int
peak = 3

-- | The helper: walk down to the ground.
descend :: Coalgebra (ListF Int) Int
descend height
  | height <= 0 = Nil
  | otherwise = Cons height (height - 1)

-- | The main coalgebra: climb until the peak, then hand over.
climb :: Int -> GCoalgebra (Either Int) (ListF Int) Int
climb top height
  | height < top = Cons height (Right (height + 1))
  | otherwise = Cons height (Left (height - 1))

mountain :: Array Int
mountain = toArray (gapo descend (climb peak) start)

observed :: Observed (GapoStep (ListF Int) Int Int) (List Int)
observed = observeGapo descend (climb peak) start
