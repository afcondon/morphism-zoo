-- | The merge-sort tree: one layer is an empty run, a single element, or
-- | a split into two halves. Hylo unfolds an array into it and folds it
-- | back by merging, and the whole tree never exists at once.
module Zoo.Functor.Split
  ( SplitF(..)
  , splitLabel
  ) where

import Prelude

import Data.Eq (class Eq1)
import Data.Foldable (class Foldable)
import Data.Traversable (class Traversable)

data SplitF half
  = Empty
  | Single Int
  | Halves half half

derive instance Eq half => Eq (SplitF half)
derive instance Eq1 SplitF
derive instance Functor SplitF
derive instance Foldable SplitF
derive instance Traversable SplitF

splitLabel :: forall half. SplitF half -> String
splitLabel = case _ of
  Empty -> "∅"
  Single element -> show element
  Halves _ _ -> "split"
