-- | The catamorphism: fold a structure from the leaves up.
-- |
-- | The example, in both registers: evaluate (2 × 3) + (10 − 2).
module Zoo.Creature.Cata
  ( creature
  , expression
  , evaluate
  , evaluated
  , observed
  ) where

import Prelude hiding (add)

import Matryoshka (Algebra, cata)
import Zoo.Functor.Expression (Expression, ExpressionF(..), add, literal, multiply, subtract)
import Zoo.Species (Colour(..), Creature, SchemeModule(..), Side(..), Species(..))
import Zoo.Trace.Observe (FoldStep, Observed, observeCata)

creature :: Creature
creature =
  { species: Cata
  , scheme: "cata"
  , home: FoldModule
  , title: "The Catamorphism"
  , museumTitle: "Catamorphism"
  , tagline: "Folds a structure from the bottom up"
  , colour: Colour "#FF6B35"
  , side: FoldSide
  }

-- | (2 × 3) + (10 − 2)
expression :: Expression
expression = add (multiply (literal 2) (literal 3)) (subtract (literal 10) (literal 2))

-- | One layer at a time: the children arrive already evaluated.
evaluate :: Algebra ExpressionF Int
evaluate = case _ of
  Literal number -> number
  Add left right -> left + right
  Multiply left right -> left * right
  Subtract left right -> left - right

evaluated :: Int
evaluated = cata evaluate expression

observed :: Observed (FoldStep Int) Int
observed = observeCata evaluate expression
