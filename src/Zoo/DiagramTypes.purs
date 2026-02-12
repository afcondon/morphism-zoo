-- | Zoo Diagram Data Types
-- |
-- | Pure data describing diagram structures. No coordinates, no styling.
-- | Layout algorithms compute positions, renderers apply the Zoo aesthetic.
module Zoo.DiagramTypes where

import Prelude

import Data.Foldable (foldr)
import Data.Maybe (Maybe)

-- =============================================================================
-- Node Types
-- =============================================================================

-- | What kind of thing is this node?
data NodeRole
  = Value       -- Leaf value (numbers, nil)
  | Operator    -- Internal operator (+, ×, -, etc.)
  | Seed        -- Starting seed for unfold
  | Intermediate -- Node being processed
  | Result      -- Final computed result

derive instance eqNodeRole :: Eq NodeRole

-- | A node in a diagram
type DiagramNode =
  { label :: String
  , role :: NodeRole
  , highlight :: Boolean  -- Should this node glow?
  }

-- | Smart constructors
val :: String -> DiagramNode
val s = { label: s, role: Value, highlight: false }

op :: String -> DiagramNode
op s = { label: s, role: Operator, highlight: false }

seed :: String -> DiagramNode
seed s = { label: s, role: Seed, highlight: false }

result :: String -> DiagramNode
result s = { label: s, role: Result, highlight: true }

-- | Highlight a node (make it glow)
glow :: DiagramNode -> DiagramNode
glow n = n { highlight = true }

-- =============================================================================
-- Tree Structure
-- =============================================================================

-- | A binary tree (for expression trees)
data BinTree a
  = Leaf a
  | Branch a (BinTree a) (BinTree a)

-- | Smart constructors for trees
leaf :: forall a. a -> BinTree a
leaf = Leaf

bin :: forall a. a -> BinTree a -> BinTree a -> BinTree a
bin = Branch

-- | Map over tree nodes
mapTree :: forall a b. (a -> b) -> BinTree a -> BinTree b
mapTree f (Leaf a) = Leaf (f a)
mapTree f (Branch a l r) = Branch (f a) (mapTree f l) (mapTree f r)

-- | Highlight all leaves
highlightLeaves :: BinTree DiagramNode -> BinTree DiagramNode
highlightLeaves (Leaf n) = Leaf (glow n)
highlightLeaves (Branch n l r) = Branch n (highlightLeaves l) (highlightLeaves r)

-- =============================================================================
-- List Structure
-- =============================================================================

-- | A list with explicit cons cells (for showing unfold/fold on lists)
data ConsList a
  = Nil
  | Cons a (ConsList a)

-- | Smart constructors
nil :: forall a. ConsList a
nil = Nil

cons :: forall a. a -> ConsList a -> ConsList a
cons = Cons

-- | Build from array
fromArray :: forall a. Array a -> ConsList a
fromArray = foldr Cons Nil

-- | Highlight the head
highlightHead :: ConsList DiagramNode -> ConsList DiagramNode
highlightHead Nil = Nil
highlightHead (Cons n rest) = Cons (glow n) rest

-- | Highlight the tail cell (the Nil or next Cons)
highlightTail :: ConsList DiagramNode -> ConsList DiagramNode
highlightTail Nil = Nil
highlightTail (Cons n Nil) = Cons n Nil  -- Can't highlight past end
highlightTail (Cons n rest) = Cons n (highlightHead rest)

-- =============================================================================
-- Diagram Structures
-- =============================================================================

-- | The structure being visualized
data DiagramStructure
  = ExprTree (BinTree DiagramNode)           -- Expression tree (cata example)
  | HorizList (ConsList DiagramNode)         -- Horizontal list
  | VertList (ConsList DiagramNode)          -- Vertical list
  | Sequence (Array DiagramNode)             -- Simple sequence with arrows
  | FusedArrow DiagramNode DiagramNode       -- Direct transformation (hylo fusion)
  | SplitPath                                -- For showing branching (apo, futu)
      { input :: DiagramNode
      , leftPath :: DiagramStructure
      , rightPath :: DiagramStructure
      }

-- =============================================================================
-- Panel (a single comic frame)
-- =============================================================================

-- | A panel in the comic strip
type Panel =
  { caption :: String              -- Speech bubble text
  , structure :: DiagramStructure  -- What to show
  , decorations :: Array Decoration -- Extra flourishes
  }

-- | Visual decorations (stars, etc.)
data Decoration
  = Star { x :: Number, y :: Number }  -- Celebration star
  | Sparkles                            -- General sparkle effect
  | Arrow { from :: String, to :: String, label :: Maybe String }  -- Labeled arrow

-- =============================================================================
-- Chapter (all panels for one morphism)
-- =============================================================================

type Chapter =
  { morphism :: String    -- "Catamorphism", "Anamorphism", etc.
  , tagline :: String     -- Short description
  , panels :: Array Panel
  }
