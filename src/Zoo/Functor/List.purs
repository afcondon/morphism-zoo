-- | The list functor: one cell of a list of `element`s, with the rest of
-- | the list left abstract. `Mu (ListF element)` is a finite list.
-- |
-- | matryoshka ships no list pattern functor of its own (its tests define
-- | one, as here), so the Zoo defines this base functor. It is a functor,
-- | not a scheme: every scheme run over it is matryoshka's.
module Zoo.Functor.List
  ( ListF(..)
  , List
  , fromArray
  , toArray
  , cellLabel
  ) where

import Prelude

import Data.Array as Array
import Data.Eq (class Eq1)
import Data.Foldable (class Foldable)
import Data.Functor.Mu (Mu)
import Data.Traversable (class Traversable)
import Matryoshka (Algebra, cata, embed)

data ListF element rest
  = Nil
  | Cons element rest

derive instance (Eq element, Eq rest) => Eq (ListF element rest)
derive instance Eq element => Eq1 (ListF element)
derive instance Functor (ListF element)
derive instance Foldable (ListF element)
derive instance Traversable (ListF element)

type List element = Mu (ListF element)

fromArray :: forall element. Array element -> List element
fromArray = Array.foldr (\element rest -> embed (Cons element rest)) (embed Nil)

-- | A list back as an array: itself a fold.
toArray :: forall element. List element -> Array element
toArray = cata collect
  where
  collect :: Algebra (ListF element) (Array element)
  collect = case _ of
    Nil -> []
    Cons element rest -> Array.cons element rest

cellLabel :: forall element rest. Show element => ListF element rest -> String
cellLabel = case _ of
  Nil -> "Nil"
  Cons element _ -> show element
