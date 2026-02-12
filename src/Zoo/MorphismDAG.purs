-- | Morphism DAG Navigator
-- |
-- | The relationships between recursion schemes as a directed acyclic graph.
-- | Uses Sugiyama layout from hylograph-graph and HATS for rendering.
module Zoo.MorphismDAG where

import Prelude

import Data.Array as Array
import Data.Graph.Layout (TreeLayout(..), LayoutConfig, LayoutNode, dagLayout)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set (Set)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Hylograph.HATS (Tree, elem, staticStr, staticNum)
import Hylograph.HATS.InterpreterTick (rerender)
import Hylograph.Internal.Selection.Types (ElementType(..))

-- =============================================================================
-- Morphism Data
-- =============================================================================

-- | The morphisms in the zoo
data Morphism
  = Cata | Ana | Hylo | Para | Apo | Histo | Futu | Zygo

derive instance eqMorphism :: Eq Morphism
derive instance ordMorphism :: Ord Morphism

instance showMorphism :: Show Morphism where
  show Cata = "cata"
  show Ana = "ana"
  show Hylo = "hylo"
  show Para = "para"
  show Apo = "apo"
  show Histo = "histo"
  show Futu = "futu"
  show Zygo = "zygo"

-- | All morphisms
allMorphisms :: Array Morphism
allMorphisms = [Cata, Ana, Hylo, Para, Apo, Histo, Futu, Zygo]

-- | The "extends" relationships
-- | para extends cata, apo extends ana, etc.
morphismEdges :: Map Morphism (Set Morphism)
morphismEdges = Map.fromFoldable
  [ Tuple Cata (Set.fromFoldable [Para, Hylo])  -- cata → para, cata → hylo
  , Tuple Ana (Set.fromFoldable [Apo, Hylo])    -- ana → apo, ana → hylo
  , Tuple Para (Set.fromFoldable [Histo, Zygo]) -- para → histo, para → zygo
  , Tuple Apo (Set.fromFoldable [Futu])         -- apo → futu
  ]

-- | Colors for each morphism
morphismColor :: Morphism -> String
morphismColor = case _ of
  Cata -> "#FF6B35"   -- orange
  Ana -> "#4D8BF5"    -- blue
  Hylo -> "#845EC2"   -- purple
  Para -> "#00B4A0"   -- teal
  Apo -> "#FF78AE"    -- pink
  Histo -> "#FFD93D"  -- yellow
  Futu -> "#FF6B35"   -- orange
  Zygo -> "#2ECC71"   -- green

-- | Text color (dark text on light backgrounds)
morphismTextColor :: Morphism -> String
morphismTextColor = case _ of
  Histo -> "#2D3436"  -- dark on yellow
  _ -> "white"

-- =============================================================================
-- Layout Configuration
-- =============================================================================

dagLayoutConfig :: LayoutConfig
dagLayoutConfig =
  { nodeWidth: 70.0          -- tighter vertical stacking
  , nodeHeight: 80.0         -- wider horizontal spread between layers
  , orientation: Horizontal  -- layers go left to right
  , reversed: true           -- but we want right to left (cata/ana on right)
  }

-- | Positioned morphism node
type PositionedMorphism =
  { morphism :: Morphism
  , x :: Number
  , y :: Number
  , layer :: Int
  }

-- | Compute positions for all morphisms using DAG layout
layoutMorphisms :: Array PositionedMorphism
layoutMorphisms =
  let
    layoutNodes = dagLayout dagLayoutConfig allMorphisms morphismEdges
  in
    layoutNodes <#> \node ->
      { morphism: node.id
      , x: node.x
      , y: node.y
      , layer: node.layer
      }

-- =============================================================================
-- HATS Rendering
-- =============================================================================

-- | Render the morphism DAG into a container
renderMorphismDAG :: String -> Maybe Morphism -> (Morphism -> Effect Unit) -> Effect Unit
renderMorphismDAG selector selected onClick = do
  let
    positioned = layoutMorphisms
    -- Compute bounding box for viewBox
    xs = positioned <#> _.x
    ys = positioned <#> _.y
    minX = fromMaybe 0.0 (Array.head $ Array.sort xs) - 50.0
    maxX = fromMaybe 0.0 (Array.last $ Array.sort xs) + 50.0
    minY = fromMaybe 0.0 (Array.head $ Array.sort ys) - 50.0
    maxY = fromMaybe 0.0 (Array.last $ Array.sort ys) + 50.0
    width = maxX - minX
    height = maxY - minY

    tree = dagTree positioned selected (minX) (minY) width height
  _ <- rerender selector tree
  pure unit

-- | Build the HATS tree for the DAG
dagTree :: Array PositionedMorphism -> Maybe Morphism -> Number -> Number -> Number -> Number -> Tree
dagTree positioned selected offX offY width height =
  elem SVG
    [ staticStr "viewBox" (show offX <> " " <> show offY <> " " <> show width <> " " <> show height)
    , staticStr "class" "morphism-dag-svg"
    , staticStr "width" "100%"
    , staticStr "preserveAspectRatio" "xMidYMid meet"
    ]
    [ -- Defs for arrowhead marker
      defsTree
    , -- Edges first (behind nodes)
      edgesTree positioned
    , -- Nodes
      nodesTree positioned selected
    ]

-- | SVG defs (arrowhead marker)
defsTree :: Tree
defsTree =
  elem Defs []
    [ elem Group
        [ staticStr "id" "dag-arrow" ]
        [ elem Path
            [ staticStr "d" "M0,0 L0,6 L9,3 z"
            , staticStr "fill" "#2D3436"
            ] []
        ]
    ]

-- | Render all edges
edgesTree :: Array PositionedMorphism -> Tree
edgesTree positioned =
  let
    posMap = Map.fromFoldable $ positioned <#> \p -> Tuple p.morphism p

    edges = Array.concatMap (\p ->
      let targets = fromMaybe Set.empty $ Map.lookup p.morphism morphismEdges
      in Array.mapMaybe (\target ->
           case Map.lookup target posMap of
             Nothing -> Nothing
             Just targetPos -> Just { from: p, to: targetPos }
         ) (Set.toUnfoldable targets)
    ) positioned
  in
    elem Group [ staticStr "class" "dag-edges" ]
      (edges <#> edgeTree)

-- | Render a single edge
edgeTree :: { from :: PositionedMorphism, to :: PositionedMorphism } -> Tree
edgeTree { from, to } =
  elem Line
    [ staticNum "x1" from.x
    , staticNum "y1" from.y
    , staticNum "x2" to.x
    , staticNum "y2" to.y
    , staticStr "stroke" "#2D3436"
    , staticNum "stroke-width" 2.0
    , staticStr "marker-end" "url(#dag-arrow)"
    ] []

-- | Render all nodes
nodesTree :: Array PositionedMorphism -> Maybe Morphism -> Tree
nodesTree positioned selected =
  elem Group [ staticStr "class" "dag-nodes" ]
    (positioned <#> \p -> nodeTree p (selected == Just p.morphism))

-- | Render a single node
nodeTree :: PositionedMorphism -> Boolean -> Tree
nodeTree pos isSelected =
  let
    radius = if isSelected then 22.0 else 18.0
    strokeWidth = if isSelected then 4.0 else 2.0
    color = morphismColor pos.morphism
    textColor = morphismTextColor pos.morphism
  in
    elem Group
      [ staticStr "class" ("dag-node" <> if isSelected then " selected" else "")
      , staticStr "cursor" "pointer"
      ]
      [ elem Circle
          [ staticNum "cx" pos.x
          , staticNum "cy" pos.y
          , staticNum "r" radius
          , staticStr "fill" color
          , staticStr "stroke" "#2D3436"
          , staticNum "stroke-width" strokeWidth
          ] []
      , elem Text
          [ staticNum "x" pos.x
          , staticNum "y" (pos.y + 4.0)
          , staticStr "text-anchor" "middle"
          , staticStr "font-family" "'Comic Sans MS', cursive"
          , staticNum "font-size" 10.0
          , staticStr "font-weight" "bold"
          , staticStr "fill" textColor
          , staticStr "stroke" "#2D3436"
          , staticNum "stroke-width" 0.5
          , staticStr "paint-order" "stroke fill"
          , staticStr "textContent" (show pos.morphism)
          ] []
      ]
