-- | The apomorphism: an unfold that may hand back a finished structure
-- | instead of a seed, and stop.
-- |
-- | The example, in both registers: insert 5 into [2, 4, 7, 9]. Once 5 is
-- | placed, the tail [7, 9] is reused whole, not rebuilt.
module Zoo.Creature.Apo
  ( creature
  , sorted
  , newcomer
  , insert
  , inserted
  , observed
  ) where

import Prelude

import Data.Either (Either(..))
import Matryoshka (GCoalgebra, apo, embed, project)
import Zoo.Functor.List (List, ListF(..), fromArray, toArray)
import Zoo.Species (Colour(..), Creature, SchemeModule(..), Side(..), Species(..))
import Zoo.Trace.Observe (Observed, UnfoldStep, observeApo)

creature :: Creature
creature =
  { species: Apo
  , scheme: "apo"
  , home: UnfoldModule
  , title: "The Apomorphism"
  , museumTitle: "Apomorphism"
  , tagline: "Unfolds, and can stop early with the rest already built"
  , colour: Colour "#FF78AE"
  , side: UnfoldSide
  }

sorted :: List Int
sorted = fromArray [ 2, 4, 7, 9 ]

newcomer :: Int
newcomer = 5

-- | The seed is what is left of the sorted list. `Right` carries on
-- | unfolding; `Left` hands over a list that is already finished.
insert :: Int -> GCoalgebra (Either (List Int)) (ListF Int) (List Int)
insert element remaining = case project remaining of
  Nil -> Cons element (Left (embed Nil))
  Cons first rest
    | element <= first -> Cons element (Left remaining)
    | otherwise -> Cons first (Right rest)

inserted :: Array Int
inserted = toArray (apo (insert newcomer) sorted)

observed :: Observed (UnfoldStep (ListF Int) (List Int) (Either (List Int) (List Int))) (List Int)
observed = observeApo (insert newcomer) sorted
