-- | The arithmetic expression functor: one layer of an expression tree,
-- | with its children left abstract. `Mu ExpressionF` is a whole tree.
-- |
-- | Cata evaluates it; para prints it. Both creatures fold the same tree.
module Zoo.Functor.Expression
  ( ExpressionF(..)
  , Expression
  , literal
  , add
  , multiply
  , subtract
  , operatorSymbol
  , layerLabel
  , written
  , kindName
  ) where

import Prelude hiding (add)

import Data.Eq (class Eq1)
import Data.Foldable (class Foldable)
import Data.Functor.Mu (Mu)
import Data.Traversable (class Traversable)
import Matryoshka (Algebra, cata, embed)

data ExpressionF child
  = Literal Int
  | Add child child
  | Multiply child child
  | Subtract child child

derive instance Eq child => Eq (ExpressionF child)
derive instance Eq1 ExpressionF
derive instance Functor ExpressionF
derive instance Foldable ExpressionF
derive instance Traversable ExpressionF

-- | A whole expression: the least fixed point of one layer.
type Expression = Mu ExpressionF

literal :: Int -> Expression
literal = embed <<< Literal

add :: Expression -> Expression -> Expression
add left right = embed (Add left right)

multiply :: Expression -> Expression -> Expression
multiply left right = embed (Multiply left right)

subtract :: Expression -> Expression -> Expression
subtract left right = embed (Subtract left right)

-- | The printed symbol of an operator layer (a literal has none).
operatorSymbol :: forall child. ExpressionF child -> String
operatorSymbol = case _ of
  Literal number -> show number
  Add _ _ -> "+"
  Multiply _ _ -> "×"
  Subtract _ _ -> "−"

-- | What a node of the tree is called on a plate: its operator or number.
layerLabel :: forall child. ExpressionF child -> String
layerLabel = operatorSymbol

-- | An expression as a reader would write it: every compound operand in
-- | parentheses, the whole expression without. A fold, of course.
written :: Expression -> String
written = _.text <<< cata write
  where
  write :: Algebra ExpressionF { text :: String, compound :: Boolean }
  write layer = case layer of
    Literal number -> { text: show number, compound: false }
    Add left right -> joined left right
    Multiply left right -> joined left right
    Subtract left right -> joined left right
    where
    joined left right =
      { text: operand left <> " " <> operatorSymbol layer <> " " <> operand right, compound: true }
    operand child
      | child.compound = "(" <> child.text <> ")"
      | otherwise = child.text

-- | What a layer is called in a sentence: "the sum (2 × 3) + 1".
kindName :: forall child. ExpressionF child -> String
kindName = case _ of
  Literal _ -> "number"
  Add _ _ -> "sum"
  Multiply _ _ -> "product"
  Subtract _ _ -> "difference"
