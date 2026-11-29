-- | The hylomorphism: unfold, then fold, one layer at a time.
-- |
-- | The example, in both registers: merge sort. The coalgebra splits an
-- | array into halves; the algebra merges sorted halves. Each layer of the
-- | split tree is allocated and then consumed: the whole tree never exists
-- | at once.
module Zoo.Creature.Hylo
  ( creature
  , unsorted
  , split
  , merge
  , mergeSorted
  , sortedResult
  , observed
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Data.Unfoldable (unfoldr)
import Matryoshka (Algebra, Coalgebra, hylo)
import Zoo.Functor.Split (SplitF(..))
import Zoo.Species (Colour(..), Creature, SchemeModule(..), Side(..), Species(..))
import Zoo.Trace.Observe (HyloStep, Observed, observeHylo)

creature :: Creature
creature =
  { species: Hylo
  , scheme: "hylo"
  , home: RefoldModule
  , title: "The Hylomorphism"
  , museumTitle: "Hylomorphism"
  , tagline: "Unfolds then folds, never holding the whole middle"
  , colour: Colour "#845EC2"
  , side: Axis
  }

unsorted :: Array Int
unsorted = [ 5, 2, 4, 6, 1, 3 ]

split :: Coalgebra SplitF (Array Int)
split elements = case Array.uncons elements of
  Nothing -> Empty
  Just { head: only, tail: [] } -> Single only
  Just _ ->
    let half = Array.length elements / 2
    in Halves (Array.take half elements) (Array.drop half elements)

merge :: Algebra SplitF (Array Int)
merge = case _ of
  Empty -> []
  Single element -> [ element ]
  Halves left right -> mergeSorted left right

-- | Merge two sorted arrays into one.
mergeSorted :: Array Int -> Array Int -> Array Int
mergeSorted left right = unfoldr next { left, right }
  where
  next remaining = case Array.uncons remaining.left, Array.uncons remaining.right of
    Nothing, Nothing -> Nothing
    Just fromLeft, Nothing -> Just (Tuple fromLeft.head (remaining { left = fromLeft.tail }))
    Nothing, Just fromRight -> Just (Tuple fromRight.head (remaining { right = fromRight.tail }))
    Just fromLeft, Just fromRight
      | fromLeft.head <= fromRight.head -> Just (Tuple fromLeft.head (remaining { left = fromLeft.tail }))
      | otherwise -> Just (Tuple fromRight.head (remaining { right = fromRight.tail }))

sortedResult :: Array Int
sortedResult = hylo merge split unsorted

observed :: Observed (HyloStep SplitF (Array Int) (Array Int)) (Array Int)
observed = observeHylo merge split unsorted
