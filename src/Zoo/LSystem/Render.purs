-- | L-System SVG Rendering
-- |
-- | Convert segments to SVG elements for display.
-- | This is the final step: segments → DOM.
-- |
-- | Multiple rendering styles are provided:
-- |   - Simple lines (fast, minimal)
-- |   - Depth-colored lines (shows structure)
-- |   - Botanical style (organic, varying thickness)
module Zoo.LSystem.Render where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Int (toNumber)
import Data.Maybe (fromMaybe)
import Data.Number (pow, sqrt) as Number
import Zoo.LSystem.Types (Segment, Bounds, RenderConfig, expandBounds, emptyBounds)

-- =============================================================================
-- SVG Generation
-- =============================================================================

-- | Generate SVG path data for all segments.
-- | Uses a single path with M (move) and L (line) commands.
segmentsToPath :: Array Segment -> String
segmentsToPath segments =
  segments
    # map segmentToPath
    # Array.intercalate " "

-- | Single segment as SVG path commands
segmentToPath :: Segment -> String
segmentToPath s =
  "M " <> show s.x1 <> " " <> show s.y1 <> " " <>
  "L " <> show s.x2 <> " " <> show s.y2

-- =============================================================================
-- SVG Element Generation
-- =============================================================================

-- | SVG attributes as a simple record
type SVGAttrs =
  { stroke :: String
  , strokeWidth :: Number
  , fill :: String
  , strokeLinecap :: String
  }

defaultAttrs :: SVGAttrs
defaultAttrs =
  { stroke: "#2d5a27"      -- Forest green
  , strokeWidth: 1.5
  , fill: "none"
  , strokeLinecap: "round"
  }

-- | Generate a complete SVG string for segments.
-- | Includes viewBox calculation for proper scaling.
segmentsToSVG :: RenderConfig -> Array Segment -> String
segmentsToSVG _config segments =
  let
    bounds = calculateBounds segments
    padding = 20.0
    viewBox = boundsToViewBox bounds padding

    pathData = segmentsToPath segments
    attrs = defaultAttrs
  in
    "<svg xmlns=\"http://www.w3.org/2000/svg\" " <>
    "viewBox=\"" <> viewBox <> "\" " <>
    "style=\"width: 100%; height: 100%;\">\n" <>
    "  <path d=\"" <> pathData <> "\" " <>
    "stroke=\"" <> attrs.stroke <> "\" " <>
    "stroke-width=\"" <> show attrs.strokeWidth <> "\" " <>
    "fill=\"" <> attrs.fill <> "\" " <>
    "stroke-linecap=\"" <> attrs.strokeLinecap <> "\"/>\n" <>
    "</svg>"

-- =============================================================================
-- Depth-Colored Rendering
-- =============================================================================

-- | Color palette for depth visualization
depthColors :: Array String
depthColors =
  [ "#2d5a27"  -- Dark green (trunk)
  , "#3d7a37"
  , "#4d9a47"
  , "#5dba57"
  , "#6dda67"
  , "#7dfa77"  -- Light green (tips)
  , "#8dff87"
  , "#9dff97"
  ]

-- | Get color for a depth level
colorForDepth :: Int -> String
colorForDepth d =
  let idx = min d (Array.length depthColors - 1)
  in fromMaybe "#2d5a27" (Array.index depthColors idx)

-- | Width for a depth level (thinner as depth increases)
widthForDepth :: RenderConfig -> Int -> Number
widthForDepth config d =
  config.strokeWidth * Number.pow config.widthScale (toNumber d)

-- | Generate SVG with depth-colored segments.
-- | Each depth level gets its own path for different styling.
segmentsToColoredSVG :: RenderConfig -> Array Segment -> String
segmentsToColoredSVG config segments =
  let
    bounds = calculateBounds segments
    padding = 20.0
    viewBox = boundsToViewBox bounds padding

    -- Group segments by depth
    maxDepth = foldl (\m s -> max m s.depth) 0 segments
    depthGroups = Array.range 0 maxDepth # map \d ->
      Array.filter (\s -> s.depth == d) segments

    -- Generate path for each depth
    paths = Array.mapWithIndex (depthPath config) depthGroups
  in
    "<svg xmlns=\"http://www.w3.org/2000/svg\" " <>
    "viewBox=\"" <> viewBox <> "\" " <>
    "style=\"width: 100%; height: 100%;\">\n" <>
    Array.intercalate "\n" paths <>
    "\n</svg>"

-- | Generate path element for one depth level
depthPath :: RenderConfig -> Int -> Array Segment -> String
depthPath config depth segments =
  if Array.null segments then ""
  else
    let
      pathData = segmentsToPath segments
      color = colorForDepth depth
      width = widthForDepth config depth
    in
      "  <path d=\"" <> pathData <> "\" " <>
      "stroke=\"" <> color <> "\" " <>
      "stroke-width=\"" <> show width <> "\" " <>
      "fill=\"none\" " <>
      "stroke-linecap=\"round\"/>"

-- =============================================================================
-- Bounds Calculation
-- =============================================================================

-- | Calculate bounding box of all segments
calculateBounds :: Array Segment -> Bounds
calculateBounds = foldl expandBounds emptyBounds

-- | Convert bounds to SVG viewBox string
boundsToViewBox :: Bounds -> Number -> String
boundsToViewBox b padding =
  let
    x = b.minX - padding
    y = b.minY - padding
    w = (b.maxX - b.minX) + 2.0 * padding
    h = (b.maxY - b.minY) + 2.0 * padding
  in
    show x <> " " <> show y <> " " <> show w <> " " <> show h

-- =============================================================================
-- Animation Support
-- =============================================================================

-- | Generate SVG with animated drawing.
-- | Uses stroke-dasharray animation to reveal the path over time.
segmentsToAnimatedSVG :: RenderConfig -> Number -> Array Segment -> String
segmentsToAnimatedSVG _config durationSec segments =
  let
    bounds = calculateBounds segments
    padding = 20.0
    viewBox = boundsToViewBox bounds padding

    pathData = segmentsToPath segments
    -- Estimate path length (rough approximation)
    pathLength = estimatePathLength segments
  in
    "<svg xmlns=\"http://www.w3.org/2000/svg\" " <>
    "viewBox=\"" <> viewBox <> "\" " <>
    "style=\"width: 100%; height: 100%;\">\n" <>
    "  <style>\n" <>
    "    @keyframes draw {\n" <>
    "      to { stroke-dashoffset: 0; }\n" <>
    "    }\n" <>
    "    .animated-path {\n" <>
    "      stroke-dasharray: " <> show pathLength <> ";\n" <>
    "      stroke-dashoffset: " <> show pathLength <> ";\n" <>
    "      animation: draw " <> show durationSec <> "s linear forwards;\n" <>
    "    }\n" <>
    "  </style>\n" <>
    "  <path class=\"animated-path\" d=\"" <> pathData <> "\" " <>
    "stroke=\"#2d5a27\" " <>
    "stroke-width=\"1.5\" " <>
    "fill=\"none\" " <>
    "stroke-linecap=\"round\"/>\n" <>
    "</svg>"

-- | Estimate total path length
estimatePathLength :: Array Segment -> Number
estimatePathLength = foldl (\acc s -> acc + segmentLength s) 0.0
  where
  segmentLength s =
    let dx = s.x2 - s.x1
        dy = s.y2 - s.y1
    in Number.sqrt (dx * dx + dy * dy)

-- =============================================================================
-- Incremental Rendering (for lazy generation)
-- =============================================================================

-- | Render only new segments (for incremental updates).
-- | Returns a path element that can be appended to existing SVG.
newSegmentsToPath :: Array Segment -> String
newSegmentsToPath segments =
  let pathData = segmentsToPath segments
  in "<path d=\"" <> pathData <> "\" " <>
     "stroke=\"#2d5a27\" " <>
     "stroke-width=\"1.5\" " <>
     "fill=\"none\" " <>
     "stroke-linecap=\"round\"/>"
