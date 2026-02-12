-- | The Morphism Zoo - Types
-- |
-- | Base functors and fixed points for our zoo inhabitants.
-- | We use simple, pedagogical definitions rather than depending on
-- | external recursion scheme libraries.
module Zoo.Types where

import Prelude

import Data.List (List)
import Data.Maybe (Maybe)

-- =============================================================================
-- Fixed Point
-- =============================================================================

-- | The fixed point of a functor - ties the recursive knot.
-- | Fix f ≅ f (Fix f)
newtype Fix f = Fix (f (Fix f))

unfix :: forall f. Fix f -> f (Fix f)
unfix (Fix f) = f

-- =============================================================================
-- Expression Functor
-- =============================================================================

-- | A simple expression language - perfect for demonstrating cata.
-- | The 'a' is the "hole" where recursion would go.
data ExprF a
  = LitF Int           -- Literal number
  | AddF a a           -- Addition
  | MulF a a           -- Multiplication
  | SubF a a           -- Subtraction

derive instance functorExprF :: Functor ExprF

-- | A complete expression tree
type Expr = Fix ExprF

-- Smart constructors for building expressions
lit :: Int -> Expr
lit n = Fix (LitF n)

add :: Expr -> Expr -> Expr
add a b = Fix (AddF a b)

mul :: Expr -> Expr -> Expr
mul a b = Fix (MulF a b)

sub :: Expr -> Expr -> Expr
sub a b = Fix (SubF a b)

-- =============================================================================
-- List Functor
-- =============================================================================

-- | List as a base functor - perfect for ana/hylo.
data ListF a r
  = NilF
  | ConsF a r

derive instance functorListF :: Functor (ListF a)

-- | A recursive list
type ListR a = Fix (ListF a)

nil :: forall a. ListR a
nil = Fix NilF

cons :: forall a. a -> ListR a -> ListR a
cons x xs = Fix (ConsF x xs)

-- =============================================================================
-- Natural Number Functor
-- =============================================================================

-- | Natural numbers as a functor - the simplest recursive type.
data NatF a
  = ZeroF
  | SuccF a

derive instance functorNatF :: Functor NatF

type Nat = Fix NatF

zero :: Nat
zero = Fix ZeroF

succ :: Nat -> Nat
succ n = Fix (SuccF n)

-- =============================================================================
-- Binary Tree Functor
-- =============================================================================

-- | Binary tree with values at leaves.
data TreeF a r
  = LeafF a
  | BranchF r r

derive instance functorTreeF :: Functor (TreeF a)

type Tree a = Fix (TreeF a)

leaf :: forall a. a -> Tree a
leaf x = Fix (LeafF x)

branch :: forall a. Tree a -> Tree a -> Tree a
branch l r = Fix (BranchF l r)

-- =============================================================================
-- Annotated Tree (for visualization)
-- =============================================================================

-- | A tree node annotated with computed values for display.
-- | Shows both the original value and any computed result.
type AnnotatedNode =
  { label :: String           -- Display label (operator or value)
  , original :: Maybe String  -- Original input (if applicable)
  , computed :: Maybe String  -- Computed result (if applicable)
  , depth :: Int              -- Depth in tree (for styling)
  , role :: NodeRole          -- What kind of node this is
  }

data NodeRole
  = Literal      -- A leaf/literal value
  | Operator     -- An operation node
  | Intermediate -- Intermediate computation
  | Result       -- Final result

derive instance eqNodeRole :: Eq NodeRole
