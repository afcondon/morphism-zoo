-- | The Morphism Zoo - Recursion Schemes
-- |
-- | The inhabitants of our zoo, each with their own personality:
-- |
-- |   cata  - The Folder      (collapses structure, bottom-up)
-- |   ana   - The Unfolder    (builds structure, top-down)
-- |   hylo  - The Transformer (unfold then fold, no intermediate)
-- |   para  - The Rememberer  (fold with access to original subtrees)
-- |   apo   - The Quitter     (unfold with early termination)
-- |   zygo  - The Helper      (fold with auxiliary fold)
-- |   histo - The Historian   (fold with access to all previous results)
-- |   futu  - The Prophet     (unfold with multiple steps at once)
module Zoo.Schemes where

import Prelude

import Data.Functor (class Functor)
import Data.Tuple (Tuple(..))
import Zoo.Types (Fix(..), unfix)

-- =============================================================================
-- CATA - The Catamorphism (Folder)
-- =============================================================================

-- | Catamorphism: fold a recursive structure bottom-up.
-- |
-- | The algebra (f a -> a) says: "given the results from all children,
-- | compute the result for this node."
-- |
-- | Visually: data flows UP from leaves to root.
-- |
-- |        ┌───┐
-- |        │ 14│ ← final result
-- |        └───┘
-- |        ╱   ╲
-- |    ┌───┐   ┌───┐
-- |    │ 6 │   │ 8 │ ← intermediate
-- |    └───┘   └───┘
-- |    ╱   ╲   ╱   ╲
-- |  [2]  [3] [10] [2] ← leaves (starting point)
cata :: forall f a. Functor f => (f a -> a) -> Fix f -> a
cata algebra = go
  where
  go (Fix fa) = algebra (map go fa)

-- =============================================================================
-- ANA - The Anamorphism (Unfolder)
-- =============================================================================

-- | Anamorphism: unfold a structure from a seed, top-down.
-- |
-- | The coalgebra (a -> f a) says: "given a seed, produce one layer
-- | of structure with new seeds for children."
-- |
-- | Visually: structure grows DOWN from root to leaves.
-- |
-- |      seed: 4
-- |         │
-- |         ▼
-- |       ┌───┐
-- |       │ 4 │ ← first layer
-- |       └─┬─┘
-- |         │
-- |       ┌───┐
-- |       │ 3 │ ← grows...
-- |       └─┬─┘
-- |         │
-- |       ┌───┐
-- |       │ 2 │
-- |       └─┬─┘
-- |         │
-- |       [nil] ← stops
ana :: forall f a. Functor f => (a -> f a) -> a -> Fix f
ana coalgebra = go
  where
  go seed = Fix (map go (coalgebra seed))

-- =============================================================================
-- HYLO - The Hylomorphism (Transformer)
-- =============================================================================

-- | Hylomorphism: unfold then fold, with no intermediate structure.
-- |
-- | Combines ana and cata, but the intermediate Fix f never materializes.
-- | This is how you get efficient recursive algorithms.
-- |
-- | Classic example: factorial
-- |   unfold: n -> [n, n-1, n-2, ..., 1]
-- |   fold:   product of the list
-- |
-- |   4 ──ana──▶ [4,3,2,1] ──cata──▶ 24
-- |
-- | But hylo fuses them - no list is ever built!
hylo :: forall f a b. Functor f => (f b -> b) -> (a -> f a) -> a -> b
hylo algebra coalgebra = go
  where
  go seed = algebra (map go (coalgebra seed))

-- =============================================================================
-- PARA - The Paramorphism (Rememberer)
-- =============================================================================

-- | Paramorphism: fold with access to original subtrees.
-- |
-- | The algebra (f (Tuple (Fix f) a) -> a) receives both:
-- |   - The original subtree (Fix f)
-- |   - The computed result (a)
-- |
-- | Useful when you need to "peek" at the original structure.
-- | Example: factorial where you need both n and (n-1)!
-- |
-- |        ┌───────────┐
-- |        │ result: a │
-- |        └───────────┘
-- |             ╱
-- |    ┌───────────────┐
-- |    │ (subtree, a)  │ ← both available!
-- |    └───────────────┘
para :: forall f a. Functor f => (f (Tuple (Fix f) a) -> a) -> Fix f -> a
para algebra = go
  where
  go t@(Fix fa) = algebra (map (\child -> Tuple child (go child)) fa)

-- =============================================================================
-- APO - The Apomorphism (Quitter)
-- =============================================================================

-- | Apomorphism: unfold with early termination.
-- |
-- | The coalgebra (a -> f (Either (Fix f) a)) can either:
-- |   - Right a: continue unfolding from seed a
-- |   - Left (Fix f): stop here with this complete subtree
-- |
-- | Useful for "unfold until condition, then use default."
-- |
-- |       seed
-- |         │
-- |      ┌──┴──┐
-- |      │     │
-- |   continue stop!
-- |      │     │
-- |      ▼   [preset]
-- |     ...
apo :: forall f a. Functor f => (a -> f (Either (Fix f) a)) -> a -> Fix f
apo coalgebra = go
  where
  go seed = Fix (map (either identity go) (coalgebra seed))

-- Either type (inline to avoid dependency)
data Either a b = Left a | Right b

either :: forall a b c. (a -> c) -> (b -> c) -> Either a b -> c
either f _ (Left a) = f a
either _ g (Right b) = g b

-- =============================================================================
-- ZYGO - The Zygomorphism (Helper)
-- =============================================================================

-- | Zygomorphism: fold with an auxiliary/helper fold running alongside.
-- |
-- | Two algebras run in parallel:
-- |   - Helper: f b -> b (computes auxiliary info)
-- |   - Main:   f (Tuple b a) -> a (uses both)
-- |
-- | Example: checking if expression is "simple" while evaluating it.
-- |
-- |    ┌─────────────────┐
-- |    │ (helper, main)  │
-- |    └─────────────────┘
-- |           ╱   ╲
-- |    both computed together
zygo :: forall f a b. Functor f => (f b -> b) -> (f (Tuple b a) -> a) -> Fix f -> a
zygo helper main = go
  where
  go (Fix fa) =
    let children = map go' fa
    in main children
  go' t@(Fix fa) =
    let children = map go' fa
    in Tuple (helper (map (\(Tuple b _) -> b) children))
             (main children)

-- =============================================================================
-- HISTO - The Histomorphism (Historian)
-- =============================================================================

-- | Histomorphism: fold with access to ALL previous results.
-- |
-- | Uses Cofree to remember the entire history of the computation.
-- | The algebra sees not just immediate children's results,
-- | but their children's results too, all the way down.
-- |
-- | Perfect for dynamic programming (Fibonacci, etc.)
-- |
-- |    ┌─────────────────┐
-- |    │ current result  │
-- |    └─────────────────┘
-- |           │
-- |    ┌──────┴──────┐
-- |    │ all history │ ← can look arbitrarily deep
-- |    └─────────────┘

-- Cofree: a value paired with a functor of more Cofrees
data Cofree f a = Cofree a (f (Cofree f a))

extract :: forall f a. Cofree f a -> a
extract (Cofree a _) = a

unwrap :: forall f a. Cofree f a -> f (Cofree f a)
unwrap (Cofree _ fa) = fa

histo :: forall f a. Functor f => (f (Cofree f a) -> a) -> Fix f -> a
histo algebra = extract <<< go
  where
  go (Fix fa) =
    let children = map go fa
    in Cofree (algebra children) children

-- =============================================================================
-- FUTU - The Futumorphism (Prophet)
-- =============================================================================

-- | Futumorphism: unfold multiple layers at once.
-- |
-- | The coalgebra produces a Free monad - can generate multiple
-- | layers of structure in one step, or stop early.
-- |
-- | Dual to histo (which sees multiple layers of the past).

-- Free: either done with a value, or more structure to unfold
data Free f a = Pure a | Roll (f (Free f a))

futu :: forall f a. Functor f => (a -> f (Free f a)) -> a -> Fix f
futu coalgebra = go
  where
  go seed = Fix (map toFix (coalgebra seed))

  toFix :: Free f a -> Fix f
  toFix (Pure a) = go a
  toFix (Roll fa) = Fix (map toFix fa)
