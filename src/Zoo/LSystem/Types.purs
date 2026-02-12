-- | L-System Types
-- |
-- | Lindenmayer systems as a showcase for hylomorphisms and apomorphisms.
-- | An L-system is a textbook hylomorphism:
-- |   - Anamorphism: expand axiom by applying production rules
-- |   - Catamorphism: interpret expanded string as turtle graphics
-- |
-- | The apomorphism variant enables lazy/infinite generation:
-- |   - Stop expanding when viewport is filled
-- |   - Resume from where we left off when user scrolls
module Zoo.LSystem.Types where

import Prelude

import Data.Map (Map)
import Data.Maybe (Maybe)
import Data.Number (pi) as Number

-- =============================================================================
-- L-System Grammar
-- =============================================================================

-- | An L-system is defined by:
-- |   - An axiom (starting string)
-- |   - Production rules (character → replacement string)
-- |   - Interpretation parameters (angle for turns)
type LSystem =
  { name :: String
  , axiom :: String
  , rules :: Map Char String
  , angle :: Number        -- Turn angle in degrees
  , description :: String  -- For display
  }

-- | A single production rule: character → replacement
type Rule = { from :: Char, to :: String }

-- =============================================================================
-- Turtle State
-- =============================================================================

-- | The turtle's state during interpretation.
-- | Classic Logo-style turtle graphics.
type TurtleState =
  { x :: Number
  , y :: Number
  , angle :: Number      -- Current heading in radians
  , penDown :: Boolean   -- Whether to draw when moving
  }

-- | Initial turtle state (at origin, facing up)
initialTurtle :: TurtleState
initialTurtle =
  { x: 0.0
  , y: 0.0
  , angle: -Number.pi / 2.0  -- Facing up (negative Y in SVG coordinates)
  , penDown: true
  }

-- | Stack for bracket operations ([ and ])
-- | Pushing saves state, popping restores it.
type TurtleStack = Array TurtleState

-- =============================================================================
-- Output Segments
-- =============================================================================

-- | A line segment drawn by the turtle.
-- | These are the atoms of our visualization.
type Segment =
  { x1 :: Number
  , y1 :: Number
  , x2 :: Number
  , y2 :: Number
  , depth :: Int     -- Recursion depth (for coloring/thickness)
  }

-- | Bounds of all segments (for viewport calculations)
type Bounds =
  { minX :: Number
  , maxX :: Number
  , minY :: Number
  , maxY :: Number
  }

emptyBounds :: Bounds
emptyBounds =
  { minX: 0.0
  , maxX: 0.0
  , minY: 0.0
  , maxY: 0.0
  }

-- | Expand bounds to include a segment
expandBounds :: Bounds -> Segment -> Bounds
expandBounds b s =
  { minX: min b.minX (min s.x1 s.x2)
  , maxX: max b.maxX (max s.x1 s.x2)
  , minY: min b.minY (min s.y1 s.y2)
  , maxY: max b.maxY (max s.y1 s.y2)
  }

-- =============================================================================
-- Viewport for Lazy Generation
-- =============================================================================

-- | Viewport for determining when to stop lazy generation.
-- | The apomorphism uses this to know when "enough" has been generated.
type Viewport =
  { width :: Number
  , height :: Number
  , scrollY :: Number  -- Current scroll position
  }

-- | Check if bounds fill the viewport (with some margin)
viewportFilled :: Viewport -> Bounds -> Boolean
viewportFilled vp bounds =
  let
    visibleTop = vp.scrollY
    visibleBottom = vp.scrollY + vp.height
  in
    -- Consider viewport filled if bounds extend beyond visible area
    bounds.minY <= visibleTop && bounds.maxY >= visibleBottom

-- =============================================================================
-- Expansion State (for apomorphism)
-- =============================================================================

-- | State for the lazy expansion apomorphism.
-- | Tracks progress through expansion for resumability.
type ExpansionState =
  { currentString :: String     -- Current expanded string
  , iteration :: Int            -- Which expansion iteration we're on
  , segments :: Array Segment   -- Segments generated so far
  , bounds :: Bounds            -- Current bounds
  , continuation :: Maybe ContinuationState  -- Where to resume
  }

-- | Continuation for resumable generation.
-- | Stores enough info to pick up where we left off.
type ContinuationState =
  { remainingString :: String   -- Unprocessed portion of string
  , turtleState :: TurtleState  -- Turtle state at pause point
  , stack :: TurtleStack        -- Saved positions
  }

-- =============================================================================
-- Rendering Options
-- =============================================================================

-- | Configuration for how to render the L-system.
type RenderConfig =
  { stepLength :: Number      -- Base length for F commands
  , lengthScale :: Number     -- Scale factor per iteration (< 1 shrinks)
  , strokeWidth :: Number     -- Base stroke width
  , widthScale :: Number      -- Scale factor for stroke per depth
  , colorByDepth :: Boolean   -- Color segments by depth?
  }

defaultRenderConfig :: RenderConfig
defaultRenderConfig =
  { stepLength: 10.0
  , lengthScale: 0.5
  , strokeWidth: 2.0
  , widthScale: 0.8
  , colorByDepth: true
  }

-- =============================================================================
-- Helpers
-- =============================================================================

-- | Convert degrees to radians
toRadians :: Number -> Number
toRadians deg = deg * Number.pi / 180.0
