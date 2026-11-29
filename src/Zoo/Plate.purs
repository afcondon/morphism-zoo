-- | Plates: a frame of a trace drawn as a HATS tree.
-- |
-- | Each mark is keyed by its path, so drawing the next frame into the same
-- | container is a keyed update: a node that persists is the same element,
-- | one that appears enters, one that goes exits. Positions come from
-- | `DataViz.Layout.Hierarchy.Tree.treeSized`; nothing here places a mark.
module Zoo.Plate
  ( plate
  ) where

import Prelude

import Control.Comonad.Cofree (head, tail)
import Data.Array as Array
import Data.Foldable (maximum, minimum)
import Data.Int (toNumber)
import Data.List as List
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Time.Duration (Milliseconds(..))
import Data.Tree (mkTree)
import Data.Tree as Rose
import DataViz.Layout.Hierarchy.Tree (defaultTreeConfig, treeSized)
import Hylograph.HATS (Tree, elem, forEach, forEachWithGUP, staticStr, thunkedNum, thunkedStr) as HATS
import Hylograph.HATS (ElementType(..))
import Hylograph.Transition.Types (Easing(CubicOut), TransitionConfig)
import Zoo.Plate.Measure (haloRadius, layerGap, margin, nodeRadius, siblingGap)
import Zoo.Species (Colour(..))
import Zoo.Trace.Frame (Frame, Mark, Phase(..))
import Zoo.Trace.Path (pathKey)

-- | A mark with the position the layout gave it.
type Placed = { x :: Number, y :: Number, depth :: Int, mark :: Mark, leaf :: Boolean }

type Edge = { key :: String, from :: Placed, to :: Placed }

-- | Lay a frame's structure out as a tidy tree.
place :: Frame -> Rose.Tree Placed
place frame = treeSized config (const { width: 2.0 * nodeRadius, height: 2.0 * nodeRadius }) unplaced
  where
  unplaced = start frame.structure
  start node =
    mkTree { x: 0.0, y: 0.0, depth: 0, mark: head node, leaf: List.null (tail node) } (map start (tail node))
  leafCount = Array.length (Array.filter _.leaf (Array.fromFoldable unplaced))
  config = defaultTreeConfig
    { size = { width: toNumber (max 0 (leafCount - 1)) * (2.0 * nodeRadius + siblingGap), height: 0.0 }
    , layerSeparation = Just layerGap
    }

edgesOf :: Rose.Tree Placed -> Array Edge
edgesOf node =
  Array.concatMap
    (\child -> [ { key: pathKey (head child).mark.path, from: head node, to: head child } ] <> edgesOf child)
    (Array.fromFoldable (tail node))

-- | The plate for one frame, in one creature's colour.
plate :: Colour -> Frame -> HATS.Tree
plate (Colour colour) frame =
  HATS.elem SVG
    [ HATS.staticStr "viewBox" viewBox
    , HATS.staticStr "class" ("plate" <> if frame.step > 0 then " plate--running" else "")
    , HATS.staticStr "style" ("--creature: " <> colour)
    , HATS.staticStr "preserveAspectRatio" "xMidYMid meet"
    ]
    [ HATS.forEach "edges" Line edges _.key \edge ->
        HATS.elem Line
          [ HATS.thunkedNum "x1" edge.from.x
          , HATS.thunkedNum "y1" edge.from.y
          , HATS.thunkedNum "x2" edge.to.x
          , HATS.thunkedNum "y2" edge.to.y
          , HATS.thunkedStr "class" ("plate-edge plate-edge--" <> phaseName edge.to.mark.phase)
          ]
          []
    , HATS.forEachWithGUP "halos" Circle (Array.filter (\candidate -> candidate.mark.phase == Active) placed) key
        ( \at -> HATS.elem Circle
            [ HATS.thunkedNum "cx" at.x
            , HATS.thunkedNum "cy" at.y
            , HATS.thunkedNum "r" haloRadius
            , HATS.staticStr "class" "plate-halo"
            ]
            []
        )
        { enter: Just { attrs: [ HATS.staticStr "r" "0" ], transition: Just growing }
        , update: Just { attrs: [], transition: Just growing }
        , exit: Just { attrs: [ HATS.staticStr "r" "0" ], transition: Just growing }
        }
    , HATS.forEachWithGUP "nodes" Circle placed key
        ( \at -> HATS.elem Circle
            [ HATS.thunkedNum "cx" at.x
            , HATS.thunkedNum "cy" at.y
            , HATS.thunkedNum "r" nodeRadius
            , HATS.thunkedStr "class" (nodeClasses at)
            ]
            []
        )
        { enter: Just { attrs: [ HATS.staticStr "r" "0" ], transition: Just growing }
        , update: Just { attrs: [], transition: Just growing }
        , exit: Just { attrs: [ HATS.staticStr "r" "0" ], transition: Just growing }
        }
    , HATS.forEach "labels" Text placed key \at ->
        HATS.elem Text
          [ HATS.thunkedNum "x" at.x
          , HATS.thunkedNum "y" at.y
          , HATS.thunkedStr "class" (labelClasses at)
          , HATS.thunkedStr "textContent" (fromMaybe at.mark.label at.mark.value)
          ]
          []
    ]
  where
  laidOut = place frame
  placed = Array.fromFoldable laidOut
  edges = edgesOf laidOut
  key at = pathKey at.mark.path

  xs = _.x <$> placed
  ys = _.y <$> placed
  reach = nodeRadius + (haloRadius - nodeRadius) + margin
  left = fromMaybe 0.0 (minimum xs) - reach
  top = fromMaybe 0.0 (minimum ys) - reach
  width = fromMaybe 0.0 (maximum xs) + reach - left
  height = fromMaybe 0.0 (maximum ys) + reach - top
  viewBox = Array.intercalate " " (show <$> [ left, top, width, height ])

nodeClasses :: Placed -> String
nodeClasses at =
  "plate-node plate-node--" <> phaseName at.mark.phase
    <> (if at.leaf then " plate-node--leaf" else " plate-node--branch")
    <> (if at.depth == 0 then " plate-node--root" else "")

labelClasses :: Placed -> String
labelClasses at =
  "plate-label plate-label--" <> phaseName at.mark.phase
    <> (if at.leaf then " plate-label--leaf" else " plate-label--branch")

phaseName :: Phase -> String
phaseName = case _ of
  Pending -> "pending"
  Active -> "active"
  Done -> "done"
  Reused -> "reused"
  Discarded -> "discarded"

growing :: TransitionConfig
growing =
  { duration: Milliseconds 420.0
  , delay: Nothing
  , staggerDelay: Nothing
  , easing: Just CubicOut
  }
