-- | Peano naturals: one layer is either zero or the successor of a
-- | smaller natural. `Mu NaturalF` is a finite natural number.
module Zoo.Functor.Natural
  ( NaturalF(..)
  , Natural
  , fromInt
  , toInt
  ) where

import Prelude

import Data.Array as Array
import Data.Eq (class Eq1)
import Data.Foldable (class Foldable)
import Data.Functor.Mu (Mu)
import Data.Traversable (class Traversable)
import Matryoshka (Algebra, cata, embed)

data NaturalF predecessor
  = Zero
  | Successor predecessor

derive instance Eq predecessor => Eq (NaturalF predecessor)
derive instance Eq1 NaturalF
derive instance Functor NaturalF
derive instance Foldable NaturalF
derive instance Traversable NaturalF

type Natural = Mu NaturalF

-- | Negative numbers have no Peano form; they become zero.
fromInt :: Int -> Natural
fromInt count = Array.foldr (\_ predecessor -> embed (Successor predecessor)) (embed Zero) (Array.replicate count unit)

toInt :: Natural -> Int
toInt = cata count
  where
  count :: Algebra NaturalF Int
  count = case _ of
    Zero -> 0
    Successor predecessor -> predecessor + 1
