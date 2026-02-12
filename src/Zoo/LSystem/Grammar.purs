-- | Classic L-System Grammars
-- |
-- | A collection of well-known L-systems for demonstration.
-- | Each showcases different aspects of the formalism:
-- |
-- |   - Algae: Lindenmayer's original, simplest growth pattern
-- |   - Dragon: Space-filling fractal from paper folding
-- |   - Koch: Snowflake/curve, classic fractal
-- |   - Sierpinski: Triangle fractal
-- |   - FractalPlant: Bracketed, organic branching
-- |   - Hilbert: Space-filling, locality-preserving
module Zoo.LSystem.Grammar where

import Data.Map as Map
import Data.Tuple (Tuple(..))
import Zoo.LSystem.Types (LSystem)

-- =============================================================================
-- Lindenmayer's Algae (Original L-System)
-- =============================================================================

-- | The original L-system from Lindenmayer's 1968 paper.
-- | Models algae cell division.
-- |
-- | A represents a mature cell, B a young cell.
-- | Mature cells produce young cells; young cells mature.
-- |
-- | Iteration 0: A
-- | Iteration 1: AB
-- | Iteration 2: ABA
-- | Iteration 3: ABAAB
-- | Iteration 4: ABAABABA
-- |
-- | The length follows the Fibonacci sequence!
algae :: LSystem
algae =
  { name: "Algae"
  , axiom: "A"
  , rules: Map.fromFoldable
      [ Tuple 'A' "AB"
      , Tuple 'B' "A"
      ]
  , angle: 0.0  -- No turns, just growth pattern
  , description: "Lindenmayer's original (1968). Growth follows Fibonacci."
  }

-- =============================================================================
-- Dragon Curve
-- =============================================================================

-- | The Dragon Curve (Heighway Dragon).
-- | Created by folding a strip of paper repeatedly.
-- |
-- | F = draw forward
-- | + = turn left
-- | - = turn right
-- |
-- | Forms a space-filling fractal with no self-intersection.
dragonCurve :: LSystem
dragonCurve =
  { name: "Dragon Curve"
  , axiom: "F"
  , rules: Map.fromFoldable
      [ Tuple 'F' "F+G"
      , Tuple 'G' "F-G"
      ]
  , angle: 90.0
  , description: "Heighway Dragon. Fold paper, unfold to 90°."
  }

-- =============================================================================
-- Koch Curve / Snowflake
-- =============================================================================

-- | Koch Curve - the basis of the Koch Snowflake.
-- | Each straight segment is replaced by a kinked version.
-- |
-- | Start with a line, add a triangular bump in the middle.
-- | Repeat infinitely → infinite length, finite area.
kochCurve :: LSystem
kochCurve =
  { name: "Koch Curve"
  , axiom: "F"
  , rules: Map.fromFoldable
      [ Tuple 'F' "F+F--F+F"
      ]
  , angle: 60.0
  , description: "Koch curve. Infinite length, finite area."
  }

-- | Koch Snowflake - three Koch curves forming a closed shape.
kochSnowflake :: LSystem
kochSnowflake =
  { name: "Koch Snowflake"
  , axiom: "F--F--F"  -- Start with triangle
  , rules: Map.fromFoldable
      [ Tuple 'F' "F+F--F+F"
      ]
  , angle: 60.0
  , description: "Koch snowflake. Three Koch curves."
  }

-- =============================================================================
-- Sierpinski Triangle
-- =============================================================================

-- | Sierpinski Triangle (arrowhead variant).
-- | One of the classic fractals.
sierpinskiTriangle :: LSystem
sierpinskiTriangle =
  { name: "Sierpinski Triangle"
  , axiom: "F-G-G"
  , rules: Map.fromFoldable
      [ Tuple 'F' "F-G+F+G-F"
      , Tuple 'G' "GG"
      ]
  , angle: 120.0
  , description: "Sierpinski triangle via arrowhead curve."
  }

-- | Alternative Sierpinski using arrows.
sierpinskiArrowhead :: LSystem
sierpinskiArrowhead =
  { name: "Sierpinski Arrowhead"
  , axiom: "A"
  , rules: Map.fromFoldable
      [ Tuple 'A' "B-A-B"
      , Tuple 'B' "A+B+A"
      ]
  , angle: 60.0
  , description: "Sierpinski via arrowhead. A and B both draw."
  }

-- =============================================================================
-- Fractal Plant (Bracketed)
-- =============================================================================

-- | A simple fractal plant with branching.
-- |
-- | [ = save position and angle (push)
-- | ] = restore position and angle (pop)
-- |
-- | This creates organic-looking branching structures.
fractalPlant :: LSystem
fractalPlant =
  { name: "Fractal Plant"
  , axiom: "X"
  , rules: Map.fromFoldable
      [ Tuple 'X' "F+[[X]-X]-F[-FX]+X"
      , Tuple 'F' "FF"
      ]
  , angle: 25.0
  , description: "Bracketed plant with organic branching."
  }

-- | Simpler plant variant
simplePlant :: LSystem
simplePlant =
  { name: "Simple Plant"
  , axiom: "F"
  , rules: Map.fromFoldable
      [ Tuple 'F' "F[+F]F[-F]F"
      ]
  , angle: 25.7  -- ~π/7
  , description: "Simple bracketed plant."
  }

-- | Binary tree
binaryTree :: LSystem
binaryTree =
  { name: "Binary Tree"
  , axiom: "0"
  , rules: Map.fromFoldable
      [ Tuple '1' "11"
      , Tuple '0' "1[+0]-0"
      ]
  , angle: 45.0
  , description: "Binary branching tree."
  }

-- =============================================================================
-- Hilbert Curve
-- =============================================================================

-- | Hilbert Curve - space-filling with locality preservation.
-- | Points close in the 1D sequence are close in 2D.
-- | Useful for database indexing, image processing.
hilbertCurve :: LSystem
hilbertCurve =
  { name: "Hilbert Curve"
  , axiom: "A"
  , rules: Map.fromFoldable
      [ Tuple 'A' "+BF-AFA-FB+"
      , Tuple 'B' "-AF+BFB+FA-"
      ]
  , angle: 90.0
  , description: "Hilbert space-filling curve. Preserves locality."
  }

-- =============================================================================
-- Peano Curve
-- =============================================================================

-- | Peano Curve - the original space-filling curve (1890).
peanoCurve :: LSystem
peanoCurve =
  { name: "Peano Curve"
  , axiom: "F"
  , rules: Map.fromFoldable
      [ Tuple 'F' "F+F-F-F-F+F+F+F-F"
      ]
  , angle: 90.0
  , description: "Peano curve (1890). First space-filling curve."
  }

-- =============================================================================
-- Gosper Curve (Flowsnake)
-- =============================================================================

-- | Gosper Curve / Flowsnake - hexagonal space-filling.
gosperCurve :: LSystem
gosperCurve =
  { name: "Gosper Curve"
  , axiom: "A"
  , rules: Map.fromFoldable
      [ Tuple 'A' "A-B--B+A++AA+B-"
      , Tuple 'B' "+A-BB--B-A++A+B"
      ]
  , angle: 60.0
  , description: "Gosper curve (flowsnake). Hexagonal tiling."
  }

-- =============================================================================
-- Collection
-- =============================================================================

-- | All classic L-systems in order of complexity.
classicLSystems :: Array LSystem
classicLSystems =
  [ algae
  , kochCurve
  , kochSnowflake
  , dragonCurve
  , sierpinskiTriangle
  , sierpinskiArrowhead
  , simplePlant
  , fractalPlant
  , binaryTree
  , hilbertCurve
  , peanoCurve
  , gosperCurve
  ]

-- | Good starting examples (simple, visually interesting)
starterLSystems :: Array LSystem
starterLSystems =
  [ kochCurve
  , dragonCurve
  , fractalPlant
  ]
