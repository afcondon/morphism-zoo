-- | Zoo Panel Renderer
-- |
-- | Bridges the pure data from Chapters to HATS rendering.
-- | Each panel gets its own SVG via the HATS interpreter.
module Zoo.PanelRenderer where

import Prelude

import Data.Array as Array
import Data.Foldable (for_)
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Hylograph.HATS (Tree, elem, staticStr, staticNum)
import Hylograph.HATS.InterpreterTick (rerender)
import Hylograph.Internal.Selection.Types (ElementType(..))
import Zoo.Chapters (allChapters)
import Zoo.DiagramTypes (Chapter, Panel, Decoration(..), NodeRole(..))
import Zoo.Layout (LayoutResult, PositionedNode, PositionedLink, layoutDiagram, defaultConfig)

-- =============================================================================
-- Zoo Color Palette
-- =============================================================================

zooOrange :: String
zooOrange = "#FF6B35"

zooTeal :: String
zooTeal = "#00B4A0"

zooPurple :: String
zooPurple = "#845EC2"

zooYellow :: String
zooYellow = "#FFD93D"

zooPink :: String
zooPink = "#FF78AE"

zooBlue :: String
zooBlue = "#4D8BF5"

zooCharcoal :: String
zooCharcoal = "#2D3436"

zooGreen :: String
zooGreen = "#2ECC71"

-- | Get color for node role
roleColor :: NodeRole -> String
roleColor = case _ of
  Value -> zooTeal
  Operator -> zooOrange
  Seed -> zooYellow
  Intermediate -> zooBlue
  Result -> zooPurple

-- =============================================================================
-- Chapter Lookup
-- =============================================================================

-- | Get a chapter by morphism name
getChapter :: String -> Chapter
getChapter name = case Array.find (\c -> c.morphism == name) allChapters of
  Nothing -> defaultChapter
  Just c -> c

defaultChapter :: Chapter
defaultChapter =
  { morphism: "Unknown"
  , tagline: "Morphism not found"
  , panels: []
  }

-- =============================================================================
-- Panel Rendering
-- =============================================================================

-- | Render all panels for a chapter into their containers
-- | Containers should have IDs: "panel-0", "panel-1", etc.
renderChapterPanels :: String -> Effect Unit
renderChapterPanels morphismName = do
  let chapter = getChapter morphismName
      indexedPanels = Array.mapWithIndex (\i p -> { index: i, panel: p }) chapter.panels
  for_ indexedPanels \{ index, panel } ->
    renderPanelToContainer ("#panel-" <> show index) panel

-- | Render a single panel into its container
renderPanelToContainer :: String -> Panel -> Effect Unit
renderPanelToContainer selector panel = do
  let layout = layoutDiagram defaultConfig panel.structure
  _ <- rerender selector (panelTree panel layout)
  pure unit

-- =============================================================================
-- Panel Tree Building
-- =============================================================================

-- | Build the complete panel tree
panelTree :: Panel -> LayoutResult -> Tree
panelTree panel layout =
  elem SVG
    [ staticStr "viewBox" ("0 0 " <> show layout.width <> " " <> show layout.height)
    , staticStr "class" "story-diagram"
    , staticStr "width" "100%"
    , staticStr "height" "100%"
    , staticStr "preserveAspectRatio" "xMidYMid meet"
    ]
    [ -- Links first (behind nodes)
      linksTree layout.links
    , -- Nodes
      nodesTree layout.nodes
    , -- Decorations (stars, sparkles)
      decorationsTree panel.decorations
    ]

-- =============================================================================
-- Links Rendering
-- =============================================================================

linksTree :: Array PositionedLink -> Tree
linksTree links =
  elem Group [ staticStr "class" "zoo-links" ]
    (map linkTree links)

linkTree :: PositionedLink -> Tree
linkTree link =
  elem Line
    [ staticNum "x1" link.x1
    , staticNum "y1" link.y1
    , staticNum "x2" link.x2
    , staticNum "y2" link.y2
    , staticStr "stroke" zooCharcoal
    , staticNum "stroke-width" 3.0
    ] []

-- =============================================================================
-- Nodes Rendering
-- =============================================================================

nodesTree :: Array PositionedNode -> Tree
nodesTree nodes =
  elem Group [ staticStr "class" "zoo-nodes" ]
    (map nodeTree nodes)

nodeTree :: PositionedNode -> Tree
nodeTree pos =
  let
    color = roleColor pos.node.role
    glowClass = if pos.node.highlight then " zoo-glow" else ""
  in
  elem Group
    [ staticStr "class" ("zoo-node" <> glowClass) ]
    [ -- Circle
      elem Circle
        [ staticNum "cx" pos.x
        , staticNum "cy" pos.y
        , staticNum "r" pos.radius
        , staticStr "fill" color
        , staticStr "stroke" zooCharcoal
        , staticNum "stroke-width" 3.0
        ]
        []
    , -- Label
      elem Text
        [ staticNum "x" pos.x
        , staticNum "y" (pos.y + 6.0)
        , staticStr "text-anchor" "middle"
        , staticStr "dominant-baseline" "middle"
        , staticStr "font-family" "'Comic Sans MS', cursive"
        , staticNum "font-size" (if pos.radius > 35.0 then 24.0 else 18.0)
        , staticStr "font-weight" "bold"
        , staticStr "fill" (if pos.node.role == Value then "white" else zooCharcoal)
        , staticStr "textContent" pos.node.label
        ] []
    ]

-- =============================================================================
-- Decorations Rendering
-- =============================================================================

decorationsTree :: Array Decoration -> Tree
decorationsTree decorations =
  elem Group [ staticStr "class" "zoo-decorations" ]
    (map decorationTree decorations)

decorationTree :: Decoration -> Tree
decorationTree = case _ of
  Star { x, y } -> starTree x y zooYellow
  Sparkles -> sparklesTree
  Arrow _ -> elem Group [] []  -- TODO: implement labeled arrows

-- | A celebration star
starTree :: Number -> Number -> String -> Tree
starTree cx cy color =
  let
    -- 5-pointed star path
    points = "M " <> show cx <> " " <> show (cy - 15.0)
          <> " L " <> show (cx + 4.0) <> " " <> show (cy - 5.0)
          <> " L " <> show (cx + 15.0) <> " " <> show (cy - 5.0)
          <> " L " <> show (cx + 6.0) <> " " <> show (cy + 3.0)
          <> " L " <> show (cx + 9.0) <> " " <> show (cy + 15.0)
          <> " L " <> show cx <> " " <> show (cy + 8.0)
          <> " L " <> show (cx - 9.0) <> " " <> show (cy + 15.0)
          <> " L " <> show (cx - 6.0) <> " " <> show (cy + 3.0)
          <> " L " <> show (cx - 15.0) <> " " <> show (cy - 5.0)
          <> " L " <> show (cx - 4.0) <> " " <> show (cy - 5.0)
          <> " Z"
  in
  elem Path
    [ staticStr "d" points
    , staticStr "fill" color
    , staticStr "stroke" zooCharcoal
    , staticNum "stroke-width" 2.0
    ] []

-- | Sparkle effect (multiple small stars)
sparklesTree :: Tree
sparklesTree =
  elem Group [ staticStr "class" "sparkles" ]
    [ starTree 150.0 40.0 zooPink
    , starTree 350.0 40.0 zooPink
    , starTree 250.0 30.0 zooYellow
    ]
