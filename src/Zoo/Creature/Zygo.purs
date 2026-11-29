-- | The zygomorphism: a fold helped by a second, simpler fold running
-- | alongside it, whose result at each child the main algebra can read.
-- |
-- | The example, in both registers: the alternating sum of [1, 2, 3, 4],
-- | 1 − 2 + 3 − 4. A helper fold keeps the parity of what follows each
-- | element, and the main fold adds or subtracts accordingly.
module Zoo.Creature.Zygo
  ( creature
  , Parity(..)
  , numbers
  , parity
  , alternate
  , summed
  , observed
  ) where

import Prelude

import Data.Tuple (Tuple(..))
import Matryoshka (Algebra, GAlgebra, zygo)
import Zoo.Functor.List (List, ListF(..), fromArray)
import Zoo.Species (Colour(..), Creature, SchemeModule(..), Side(..), Species(..))
import Zoo.Trace.Observe (Observed, ZygoStep, observeZygo)

creature :: Creature
creature =
  { species: Zygo
  , scheme: "zygo"
  , home: FoldModule
  , title: "The Zygomorphism"
  , museumTitle: "Zygomorphism"
  , tagline: "A fold with a helper fold beside it"
  , colour: Colour "#2ECC71"
  , side: FoldSide
  }

data Parity
  = Even
  | Odd

derive instance Eq Parity

instance Show Parity where
  show = case _ of
    Even -> "even"
    Odd -> "odd"

numbers :: List Int
numbers = fromArray [ 1, 2, 3, 4 ]

-- | The helper: is the list from here on of even or odd length?
parity :: Algebra (ListF Int) Parity
parity = case _ of
  Nil -> Even
  Cons _ Even -> Odd
  Cons _ Odd -> Even

-- | Each element's sign is decided by the parity of what follows it, which
-- | the helper has already worked out for the rest of the list.
alternate :: GAlgebra (Tuple Parity) (ListF Int) Int
alternate = case _ of
  Nil -> 0
  Cons element (Tuple Odd total) -> total + element
  Cons element (Tuple Even total) -> total - element

summed :: Int
summed = zygo parity alternate numbers

observed :: Observed (ZygoStep Parity Int) Int
observed = observeZygo parity alternate numbers
