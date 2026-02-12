-- | The Morphism Zoo - Examples
-- |
-- | Concrete examples for each zoo inhabitant.
-- | Each example includes the algebra/coalgebra and a sample input.
module Zoo.Examples where

import Prelude

import Data.Tuple (Tuple(..), fst, snd)
import Zoo.Types (ExprF(..), ListF(..), NatF(..), TreeF(..), Fix(..), Expr, ListR, Nat, Tree, lit, add, mul, sub, nil, cons, zero, succ, leaf, branch)
import Zoo.Schemes (cata, ana, hylo, para, apo, Either(..), Cofree(..), extract, unwrap, histo, Free(..), futu)

-- =============================================================================
-- CATA Examples
-- =============================================================================

-- | Evaluate an expression tree.
-- | The classic catamorphism example.
evalAlgebra :: ExprF Int -> Int
evalAlgebra = case _ of
  LitF n -> n
  AddF a b -> a + b
  MulF a b -> a * b
  SubF a b -> a - b

eval :: Expr -> Int
eval = cata evalAlgebra

-- | Pretty-print an expression.
prettyAlgebra :: ExprF String -> String
prettyAlgebra = case _ of
  LitF n -> show n
  AddF a b -> "(" <> a <> " + " <> b <> ")"
  MulF a b -> "(" <> a <> " × " <> b <> ")"
  SubF a b -> "(" <> a <> " - " <> b <> ")"

pretty :: Expr -> String
pretty = cata prettyAlgebra

-- | Count nodes in a tree.
countAlgebra :: forall a. TreeF a Int -> Int
countAlgebra = case _ of
  LeafF _ -> 1
  BranchF l r -> 1 + l + r

countNodes :: forall a. Tree a -> Int
countNodes = cata countAlgebra

-- | Find depth of a tree.
depthAlgebra :: forall a. TreeF a Int -> Int
depthAlgebra = case _ of
  LeafF _ -> 0
  BranchF l r -> 1 + max l r

depth :: forall a. Tree a -> Int
depth = cata depthAlgebra

-- Example expression: (2 × 3) + (10 - 2) = 14
exampleExpr :: Expr
exampleExpr = add (mul (lit 2) (lit 3)) (sub (lit 10) (lit 2))

-- =============================================================================
-- ANA Examples
-- =============================================================================

-- | Build a list from n down to 1.
rangeCoalgebra :: Int -> ListF Int Int
rangeCoalgebra n
  | n <= 0 = NilF
  | otherwise = ConsF n (n - 1)

range :: Int -> ListR Int
range = ana rangeCoalgebra

-- | Build a balanced binary tree of depth n.
balancedCoalgebra :: Int -> TreeF Int Int
balancedCoalgebra n
  | n <= 0 = LeafF 0
  | otherwise = BranchF (n - 1) (n - 1)

balancedTree :: Int -> Tree Int
balancedTree = ana balancedCoalgebra

-- | Replicate a value n times.
replicateCoalgebra :: forall a. Tuple a Int -> ListF a (Tuple a Int)
replicateCoalgebra (Tuple _ 0) = NilF
replicateCoalgebra (Tuple x n) = ConsF x (Tuple x (n - 1))

replicate :: forall a. Int -> a -> ListR a
replicate n x = ana replicateCoalgebra (Tuple x n)

-- =============================================================================
-- HYLO Examples
-- =============================================================================

-- | Factorial via hylo: unfold to list, fold to product.
factorialHylo :: Int -> Int
factorialHylo = hylo productAlgebra rangeCoalgebra
  where
  productAlgebra :: ListF Int Int -> Int
  productAlgebra NilF = 1
  productAlgebra (ConsF n acc) = n * acc

-- | Sum of range via hylo.
sumRange :: Int -> Int
sumRange = hylo sumAlgebra rangeCoalgebra
  where
  sumAlgebra :: ListF Int Int -> Int
  sumAlgebra NilF = 0
  sumAlgebra (ConsF n acc) = n + acc

-- | Merge sort as a hylo (conceptually).
-- | Unfold: split list into halves
-- | Fold: merge sorted halves
-- | (Simplified version - actual implementation would need more machinery)

-- =============================================================================
-- PARA Examples
-- =============================================================================

-- | Factorial using paramorphism.
-- | We need access to n AND (n-1)! to compute n!
factorialPara :: Nat -> Int
factorialPara = para algebra
  where
  algebra :: NatF (Tuple Nat Int) -> Int
  algebra ZeroF = 1
  algebra (SuccF (Tuple original result)) = (natToInt original + 1) * result

-- Helper to convert Nat to Int
natToInt :: Nat -> Int
natToInt = cata alg
  where
  alg ZeroF = 0
  alg (SuccF n) = n + 1

-- | Tails of a list (needs access to original sublists).
-- | tails [1,2,3] = [[1,2,3], [2,3], [3], []]

-- =============================================================================
-- APO Examples
-- =============================================================================

-- | Insert into a sorted list, stopping when position found.
insertSorted :: Int -> ListR Int -> ListR Int
insertSorted x = apo coalgebra
  where
  coalgebra :: ListR Int -> ListF Int (Either (ListR Int) (ListR Int))
  coalgebra (Fix NilF) = ConsF x (Left nil)  -- End: insert here
  coalgebra t@(Fix (ConsF h rest))
    | x <= h = ConsF x (Left t)              -- Insert here, keep rest as-is
    | otherwise = ConsF h (Right rest)       -- Keep going

-- | Build list up to n, but stop early if we hit a condition.
buildUntil :: Int -> Int -> ListR Int
buildUntil limit n = apo coalgebra n
  where
  coalgebra :: Int -> ListF Int (Either (ListR Int) Int)
  coalgebra i
    | i <= 0 = NilF
    | i > limit = ConsF i (Left nil)  -- Stop! Use empty for rest
    | otherwise = ConsF i (Right (i - 1))

-- =============================================================================
-- HISTO Examples
-- =============================================================================

-- | Fibonacci via histomorphism.
-- | We need access to BOTH previous results (n-1 and n-2).
fibHisto :: Nat -> Int
fibHisto = histo algebra
  where
  algebra :: NatF (Cofree NatF Int) -> Int
  algebra ZeroF = 0
  algebra (SuccF cofree) =
    case unwrap cofree of
      ZeroF -> 1  -- fib(1) = 1
      SuccF cofree' -> extract cofree + extract cofree'  -- fib(n) = fib(n-1) + fib(n-2)

-- | Coin change problem (dynamic programming).
-- | How many ways to make change for n cents?

-- =============================================================================
-- Example Trees for Visualization
-- =============================================================================

-- | A nice example expression tree for cata visualization.
-- | (2 × 3) + (10 - 2) = 6 + 8 = 14
cataExample :: { expr :: Expr, result :: Int, steps :: Array String }
cataExample =
  { expr: exampleExpr
  , result: eval exampleExpr
  , steps:
      [ "Evaluate leaves: 2, 3, 10, 2"
      , "Compute (2 × 3) = 6, (10 - 2) = 8"
      , "Compute 6 + 8 = 14"
      ]
  }

-- | Range for ana visualization: 4 → [4, 3, 2, 1]
anaExample :: { seed :: Int, result :: String }
anaExample =
  { seed: 4
  , result: "4 → 3 → 2 → 1 → nil"
  }

-- | Factorial for hylo: 4 → 24
hyloExample :: { input :: Int, intermediate :: String, result :: Int }
hyloExample =
  { input: 4
  , intermediate: "[4, 3, 2, 1]"
  , result: factorialHylo 4
  }
