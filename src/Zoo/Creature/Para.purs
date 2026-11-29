-- | The paramorphism: a fold whose algebra also sees each child as it was.
-- |
-- | The example, in both registers: print the cata creature's expression,
-- | (2 × 3) + (10 − 2), with only the parentheses it needs. Whether a child
-- | needs them depends on the child's own operator, which the algebra reads
-- | off the original child: something a catamorphism's algebra never sees.
module Zoo.Creature.Para
  ( creature
  , Precedence(..)
  , precedenceOf
  , print
  , printed
  , observed
  ) where

import Prelude hiding (add)

import Data.Tuple (Tuple(..))
import Matryoshka (GAlgebra, para, project)
import Zoo.Creature.Cata (expression)
import Zoo.Functor.Expression (Expression, ExpressionF(..))
import Zoo.Species (Colour(..), Creature, SchemeModule(..), Side(..), Species(..))
import Zoo.Trace.Observe (FoldStep, Observed, observePara)

creature :: Creature
creature =
  { species: Para
  , scheme: "para"
  , home: FoldModule
  , title: "The Paramorphism"
  , museumTitle: "Paramorphism"
  , tagline: "Folds, and remembers what each child looked like"
  , colour: Colour "#00B4A0"
  , side: FoldSide
  }

-- | How tightly an operator binds. The derived order is the binding order.
data Precedence
  = Additive
  | Multiplicative
  | Atomic

derive instance Eq Precedence
derive instance Ord Precedence

precedenceOf :: Expression -> Precedence
precedenceOf original = case project original of
  Literal _ -> Atomic
  Add _ _ -> Additive
  Subtract _ _ -> Additive
  Multiply _ _ -> Multiplicative

-- | Operators associate to the left, so a left child needs parentheses only
-- | when it binds more loosely than its parent; a right child also when it
-- | binds equally (`10 − (4 − 1)` is not `10 − 4 − 1`).
print :: GAlgebra (Tuple Expression) ExpressionF String
print = case _ of
  Literal number -> show number
  Add left right -> operands Additive " + " left right
  Subtract left right -> operands Additive " − " left right
  Multiply left right -> operands Multiplicative " × " left right
  where
  operands parent symbol (Tuple leftOriginal leftText) (Tuple rightOriginal rightText) =
    wrapWhen (precedenceOf leftOriginal < parent) leftText
      <> symbol
      <> wrapWhen (precedenceOf rightOriginal <= parent) rightText

  wrapWhen needed text
    | needed = "(" <> text <> ")"
    | otherwise = text

printed :: String
printed = para print expression

observed :: Observed (FoldStep String) String
observed = observePara print expression
