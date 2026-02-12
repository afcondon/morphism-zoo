-- | Zoo Layout
-- |
-- | Compute positions for diagram structures.
-- | Takes pure data, outputs positioned nodes ready for rendering.
module Zoo.Layout where

import Prelude

import Data.Array as Array
import Data.Int (toNumber)
import Data.Foldable (foldl)
import Zoo.DiagramTypes

-- =============================================================================
-- Positioned Types
-- =============================================================================

-- | A node with computed position
type PositionedNode =
  { node :: DiagramNode
  , x :: Number
  , y :: Number
  , radius :: Number
  }

-- | A link between positioned nodes
type PositionedLink =
  { x1 :: Number
  , y1 :: Number
  , x2 :: Number
  , y2 :: Number
  }

-- | Fully laid out diagram
type LayoutResult =
  { nodes :: Array PositionedNode
  , links :: Array PositionedLink
  , width :: Number
  , height :: Number
  }

-- =============================================================================
-- Layout Configuration
-- =============================================================================

type LayoutConfig =
  { width :: Number
  , height :: Number
  , padding :: Number
  , nodeRadius :: Number
  , highlightRadius :: Number  -- Larger for glowing nodes
  }

defaultConfig :: LayoutConfig
defaultConfig =
  { width: 500.0
  , height: 420.0  -- Generous vertical space for tree links
  , padding: 55.0
  , nodeRadius: 30.0
  , highlightRadius: 40.0
  }

-- =============================================================================
-- Main Layout Function
-- =============================================================================

layoutDiagram :: LayoutConfig -> DiagramStructure -> LayoutResult
layoutDiagram config struct = case struct of
  ExprTree tree -> layoutBinTree config tree
  HorizList list -> layoutHorizList config list
  VertList list -> layoutVertList config list
  Sequence nodes -> layoutSequence config nodes
  FusedArrow from to -> layoutFusedArrow config from to
  SplitPath { input, leftPath, rightPath } ->
    layoutSplitPath config input leftPath rightPath

-- =============================================================================
-- Binary Tree Layout
-- =============================================================================

layoutBinTree :: LayoutConfig -> BinTree DiagramNode -> LayoutResult
layoutBinTree config tree =
  let
    -- Calculate tree dimensions
    depth = treeDepth tree
    leafCount = countLeaves tree

    -- Spacing
    usableWidth = config.width - 2.0 * config.padding
    usableHeight = config.height - 2.0 * config.padding
    levelHeight = usableHeight / toNumber depth

    -- Layout recursively
    positioned = layoutTreeNode config usableWidth levelHeight
                   (config.width / 2.0) (config.padding + config.nodeRadius)
                   tree
  in
    { nodes: positioned.nodes
    , links: positioned.links
    , width: config.width
    , height: config.height
    }

-- | Recursive tree layout
layoutTreeNode
  :: LayoutConfig
  -> Number        -- Width available
  -> Number        -- Level height
  -> Number        -- Center X
  -> Number        -- Y position
  -> BinTree DiagramNode
  -> { nodes :: Array PositionedNode, links :: Array PositionedLink }
layoutTreeNode config availWidth levelHeight cx cy tree = case tree of
  Leaf node ->
    { nodes: [ positionNode config node cx cy ]
    , links: []
    }

  Branch node left right ->
    let
      -- Position this node
      thisNode = positionNode config node cx cy

      -- Children positions
      childY = cy + levelHeight
      leftCx = cx - availWidth / 4.0
      rightCx = cx + availWidth / 4.0
      childWidth = availWidth / 2.0

      -- Recurse
      leftResult = layoutTreeNode config childWidth levelHeight leftCx childY left
      rightResult = layoutTreeNode config childWidth levelHeight rightCx childY right

      -- Links to children
      leftLink = { x1: cx, y1: cy + nodeR config node, x2: leftCx, y2: childY - nodeR config (treeRoot left) }
      rightLink = { x1: cx, y1: cy + nodeR config node, x2: rightCx, y2: childY - nodeR config (treeRoot right) }
    in
      { nodes: [ thisNode ] <> leftResult.nodes <> rightResult.nodes
      , links: [ leftLink, rightLink ] <> leftResult.links <> rightResult.links
      }

-- | Get root node of tree
treeRoot :: BinTree DiagramNode -> DiagramNode
treeRoot (Leaf n) = n
treeRoot (Branch n _ _) = n

-- | Tree depth
treeDepth :: forall a. BinTree a -> Int
treeDepth (Leaf _) = 1
treeDepth (Branch _ l r) = 1 + max (treeDepth l) (treeDepth r)

-- | Count leaves
countLeaves :: forall a. BinTree a -> Int
countLeaves (Leaf _) = 1
countLeaves (Branch _ l r) = countLeaves l + countLeaves r

-- =============================================================================
-- Horizontal List Layout
-- =============================================================================

layoutHorizList :: LayoutConfig -> ConsList DiagramNode -> LayoutResult
layoutHorizList config list =
  let
    nodes = consListToArray list
    count = Array.length nodes

    usableWidth = config.width - 2.0 * config.padding
    spacing = if count > 1
              then usableWidth / toNumber (count - 1)
              else 0.0

    cy = config.height / 2.0
    startX = config.padding

    positioned = Array.mapWithIndex
      (\i node -> positionNode config node (startX + toNumber i * spacing) cy)
      nodes

    -- Links between consecutive nodes
    links = if count > 1
            then Array.zipWith makeLink positioned (Array.drop 1 positioned)
            else []
  in
    { nodes: positioned
    , links: links
    , width: config.width
    , height: config.height
    }

consListToArray :: ConsList DiagramNode -> Array DiagramNode
consListToArray Nil = []
consListToArray (Cons n rest) = [ n ] <> consListToArray rest

-- =============================================================================
-- Vertical List Layout
-- =============================================================================

layoutVertList :: LayoutConfig -> ConsList DiagramNode -> LayoutResult
layoutVertList config list =
  let
    nodes = consListToArray list
    count = Array.length nodes

    usableHeight = config.height - 2.0 * config.padding
    spacing = if count > 1
              then usableHeight / toNumber (count - 1)
              else 0.0

    cx = config.width / 2.0
    startY = config.padding

    positioned = Array.mapWithIndex
      (\i node -> positionNode config node cx (startY + toNumber i * spacing))
      nodes

    links = if count > 1
            then Array.zipWith makeLink positioned (Array.drop 1 positioned)
            else []
  in
    { nodes: positioned
    , links: links
    , width: config.width
    , height: config.height
    }

-- =============================================================================
-- Sequence Layout (simple horizontal with arrows)
-- =============================================================================

layoutSequence :: LayoutConfig -> Array DiagramNode -> LayoutResult
layoutSequence config nodes =
  let
    count = Array.length nodes

    usableWidth = config.width - 2.0 * config.padding
    spacing = if count > 1
              then usableWidth / toNumber (count - 1)
              else 0.0

    cy = config.height / 2.0
    startX = if count == 1
             then config.width / 2.0
             else config.padding

    positioned = Array.mapWithIndex
      (\i node -> positionNode config node (startX + toNumber i * spacing) cy)
      nodes

    links = if count > 1
            then Array.zipWith makeLink positioned (Array.drop 1 positioned)
            else []
  in
    { nodes: positioned
    , links: links
    , width: config.width
    , height: config.height
    }

-- =============================================================================
-- Fused Arrow Layout (hylo visualization)
-- =============================================================================

layoutFusedArrow :: LayoutConfig -> DiagramNode -> DiagramNode -> LayoutResult
layoutFusedArrow config from to =
  let
    leftX = config.width * 0.25
    rightX = config.width * 0.75
    cy = config.height / 2.0

    fromPos = positionNode config from leftX cy
    toPos = positionNode config to rightX cy

    link = makeLink fromPos toPos
  in
    { nodes: [ fromPos, toPos ]
    , links: [ link ]
    , width: config.width
    , height: config.height
    }

-- =============================================================================
-- Split Path Layout (apo/futu visualization)
-- =============================================================================

layoutSplitPath :: LayoutConfig -> DiagramNode -> DiagramStructure -> DiagramStructure -> LayoutResult
layoutSplitPath config input leftPath rightPath =
  let
    -- Input on left
    inputPos = positionNode config input (config.width * 0.2) (config.height / 2.0)

    -- Layout sub-paths in right portion (simplified for now)
    -- A full implementation would recurse properly
    topY = config.height * 0.3
    botY = config.height * 0.7
    rightX = config.width * 0.7

    -- For now, just show the split visually
    topNode = positionNode config { label: "...", role: Intermediate, highlight: false } rightX topY
    botNode = positionNode config { label: "...", role: Intermediate, highlight: false } rightX botY

    links =
      [ { x1: inputPos.x + inputPos.radius, y1: inputPos.y, x2: topNode.x - topNode.radius, y2: topNode.y }
      , { x1: inputPos.x + inputPos.radius, y1: inputPos.y, x2: botNode.x - botNode.radius, y2: botNode.y }
      ]
  in
    { nodes: [ inputPos, topNode, botNode ]
    , links: links
    , width: config.width
    , height: config.height
    }

-- =============================================================================
-- Helpers
-- =============================================================================

-- | Position a node with appropriate radius
positionNode :: LayoutConfig -> DiagramNode -> Number -> Number -> PositionedNode
positionNode config node x y =
  { node: node
  , x: x
  , y: y
  , radius: nodeR config node
  }

-- | Node radius based on highlight state
nodeR :: LayoutConfig -> DiagramNode -> Number
nodeR config node =
  if node.highlight
  then config.highlightRadius
  else config.nodeRadius

-- | Make a link between two positioned nodes
makeLink :: PositionedNode -> PositionedNode -> PositionedLink
makeLink from to =
  { x1: from.x + from.radius
  , y1: from.y
  , x2: to.x - to.radius
  , y2: to.y
  }
