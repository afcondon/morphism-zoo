-- | Plates: a frame of a trace drawn as a HATS tree.
-- |
-- | Each mark is keyed by its key (its path, unless a creature says
-- | otherwise), so drawing the next frame into the same container is a
-- | keyed update: a mark that persists is the same element and slides to
-- | its new place, one that appears enters, one that goes exits. Positions
-- | come from `DataViz.Layout.Hierarchy.Tree.treeSized`; nothing here places
-- | a mark. A rightward plate is the same layout with its axes exchanged.
module Zoo.Plate
  ( Orientation(..)
  , Values(..)
  , Style
  , plate
  ) where

import Prelude

import Control.Comonad.Cofree (head, tail)
import Data.Array as Array
import Data.Foldable (maximum, minimum)
import Data.Int (toNumber)
import Data.List as List
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Number (max) as Number
import Data.String as String
import Data.Time.Duration (Milliseconds(..))
import Data.Tree (mkTree)
import Data.Tree as Rose
import DataViz.Layout.Hierarchy.Tree (defaultTreeConfig, treeSized)
import Hylograph.HATS (ElementType(..))
import Hylograph.HATS (Tree, elem, forEachWithGUP, staticNum, staticStr, thunkedNum, thunkedStr) as HATS
import Hylograph.Transition.Types (Easing(CubicOut), TransitionConfig)
import Zoo.Plate.Measure (captionGap, captionHeight, characterWidth, haloRadius, layerGap, margin, nodeRadius, noteRise, shortText, siblingGap)
import Zoo.Species (Colour(..))
import Zoo.Trace.Frame (Frame, Mark, Phase(..), Role(..))
import Zoo.Trace.Path (root)

data Orientation
  = Downward
  | Rightward

derive instance Eq Orientation

-- | Where a short value goes: in the disc, replacing the label (cata's
-- | numbers rising up the tree), or beneath it, keeping the label (histo's
-- | memory beside the numbers it belongs to).
data Values
  = InDisc
  | BelowDisc

derive instance Eq Values

type Style = { orientation :: Orientation, values :: Values }

-- | A mark with the position the layout gave it.
type Placed =
  { x :: Number
  , y :: Number
  , depth :: Int
  , mark :: Mark
  , leaf :: Boolean
  , disc :: String
  , caption :: Maybe String
  }

type Edge = { key :: String, from :: Placed, to :: Placed }

-- | What goes in the disc, and what (if anything) goes beneath it.
lettering :: Values -> Mark -> { disc :: String, caption :: Maybe String }
lettering values current = case current.value of
  Just value
    | shortText value && values == InDisc -> { disc: value, caption: Nothing }
    | otherwise -> { disc: if shortText current.label then current.label else "", caption: Just value }
  Nothing
    | shortText current.label -> { disc: current.label, caption: Nothing }
    | otherwise -> { disc: "", caption: Just current.label }

-- | The box a node needs: its disc, widened and deepened for a caption.
boxOf :: Placed -> { width :: Number, height :: Number }
boxOf at = case at.caption of
  Just caption ->
    { width: Number.max (2.0 * nodeRadius) (toNumber (String.length caption) * characterWidth)
    , height: 2.0 * nodeRadius + captionHeight
    }
  Nothing -> { width: 2.0 * nodeRadius, height: 2.0 * nodeRadius }

-- | Lay a frame's structure out as a tidy tree.
place :: Style -> Frame -> Rose.Tree Placed
place { orientation, values } frame = exchange (treeSized config size unplaced)
  where
  unplaced = start frame.structure
  start node =
    let
      current = head node
      { disc, caption } = lettering values current
    in
      mkTree { x: 0.0, y: 0.0, depth: 0, mark: current, leaf: List.null (tail node), disc, caption } (map start (tail node))

  size at = case orientation of
    Downward -> boxOf at
    Rightward -> let box = boxOf at in { width: box.height, height: box.width }

  breadth = Array.length (Array.filter _.leaf (Array.fromFoldable unplaced))
  widest = fromMaybe (2.0 * nodeRadius) (maximum ((_.width <<< size) <$> Array.fromFoldable unplaced))
  config = defaultTreeConfig
    { size = { width: toNumber (max 0 (breadth - 1)) * (widest + siblingGap), height: 0.0 }
    , layerSeparation = Just layerGap
    }

  exchange = case orientation of
    Downward -> identity
    Rightward -> map \at -> at { x = at.y, y = at.x }

edgesOf :: Rose.Tree Placed -> Array Edge
edgesOf node =
  Array.concatMap
    ( \child ->
        (if visible (head node) && visible (head child) then [ { key: (head child).mark.key, from: head node, to: head child } ] else [])
          <> edgesOf child
    )
    (Array.fromFoldable (tail node))

visible :: Placed -> Boolean
visible at = at.mark.role /= Stage

-- | The plate for one frame, in one creature's colour.
plate :: Style -> Colour -> Frame -> HATS.Tree
plate style (Colour colour) frame =
  HATS.elem SVG
    [ HATS.staticStr "viewBox" viewBox
    -- Drawn at one pixel per unit, so a small structure is drawn small;
    -- CSS shrinks a wide one to fit (max-width: 100%).
    , HATS.staticNum "width" (right - left)
    , HATS.staticStr "class" ("plate plate--" <> orientationName style.orientation <> if frame.step > 0 then " plate--running" else "")
    , HATS.staticStr "style" ("--creature: " <> colour)
    , HATS.staticStr "preserveAspectRatio" "xMidYMid meet"
    ]
    [ HATS.forEachWithGUP "edges" Line edges _.key
        ( \edge -> HATS.elem Line
            [ HATS.thunkedNum "x1" edge.from.x
            , HATS.thunkedNum "y1" edge.from.y
            , HATS.thunkedNum "x2" edge.to.x
            , HATS.thunkedNum "y2" edge.to.y
            , HATS.thunkedStr "class" ("plate-edge plate-edge--" <> phaseName edge.to.mark.phase <> roleClass "plate-edge" edge.to.mark)
            ]
            []
        )
        { enter: Nothing, update: Just { attrs: [], transition: Just moving }, exit: Nothing }
    , HATS.forEachWithGUP "halos" Circle (Array.filter (\at -> at.mark.phase == Active) placed) key
        ( \at -> HATS.elem Circle
            [ HATS.thunkedNum "cx" at.x, HATS.thunkedNum "cy" at.y, HATS.thunkedNum "r" haloRadius, HATS.staticStr "class" "plate-halo" ]
            []
        )
        { enter: Just { attrs: [ HATS.staticStr "r" "0" ], transition: Just moving }
        , update: Just { attrs: [], transition: Just moving }
        , exit: Just { attrs: [ HATS.staticStr "r" "0" ], transition: Just moving }
        }
    , HATS.forEachWithGUP "nodes" Circle placed key
        ( \at -> HATS.elem Circle
            [ HATS.thunkedNum "cx" at.x
            , HATS.thunkedNum "cy" at.y
            , HATS.thunkedNum "r" nodeRadius
            , HATS.thunkedStr "class" (nodeClasses at)
            , HATS.thunkedStr "data-key" at.mark.key
            ]
            []
        )
        { enter: Just { attrs: [ HATS.staticStr "r" "0" ], transition: Just moving }
        , update: Just { attrs: [], transition: Just moving }
        , exit: Just { attrs: [ HATS.staticStr "r" "0" ], transition: Just moving }
        }
    , HATS.forEachWithGUP "labels" Text placed key
        ( \at -> HATS.elem Text
            [ HATS.thunkedNum "x" at.x
            , HATS.thunkedNum "y" at.y
            , HATS.thunkedStr "class" ("plate-label plate-label--" <> phaseName at.mark.phase <> leafClass "plate-label" at <> roleClass "plate-label" at.mark <> Array.foldMap (\tone -> " plate-label--" <> tone) at.mark.tones)
            , HATS.thunkedStr "textContent" at.disc
            ]
            []
        )
        { enter: Nothing, update: Just { attrs: [], transition: Just moving }, exit: Nothing }
    , HATS.forEachWithGUP "captions" Text (Array.filter (isJust <<< _.caption) placed) key
        ( \at -> HATS.elem Text
            [ HATS.thunkedNum "x" at.x
            , HATS.thunkedNum "y" (at.y + nodeRadius + captionGap)
            , HATS.thunkedStr "class" ("plate-caption-text plate-caption-text--" <> phaseName at.mark.phase <> roleClass "plate-caption-text" at.mark)
            , HATS.thunkedStr "textContent" (fromMaybe "" at.caption)
            ]
            []
        )
        { enter: Nothing, update: Just { attrs: [], transition: Just moving }, exit: Nothing }
    , HATS.forEachWithGUP "notes" Text (Array.filter (isJust <<< _.mark.note) placed) key
        ( \at -> HATS.elem Text
            [ HATS.thunkedNum "x" at.x
            , HATS.thunkedNum "y" (at.y - noteRise)
            , HATS.staticStr "class" "plate-note"
            , HATS.thunkedStr "textContent" (fromMaybe "" at.mark.note)
            ]
            []
        )
        { enter: Nothing, update: Just { attrs: [], transition: Just moving }, exit: Nothing }
    ]
  where
  laidOut = place style frame
  placed = Array.filter visible (Array.fromFoldable laidOut)
  edges = edgesOf laidOut
  key at = at.mark.key

  reach = haloRadius + margin
  left = fromMaybe 0.0 (minimum ((\at -> at.x - (boxOf at).width / 2.0) <$> placed)) - reach
  right = fromMaybe 0.0 (maximum ((\at -> at.x + (boxOf at).width / 2.0) <$> placed)) + reach
  top = fromMaybe 0.0 (minimum (_.y <$> placed)) - reach - (if Array.any (isJust <<< _.mark.note) placed then noteRise else 0.0)
  bottom = fromMaybe 0.0 (maximum ((\at -> at.y + (boxOf at).height - nodeRadius) <$> placed)) + reach
  viewBox = Array.intercalate " " (show <$> [ left, top, right - left, bottom - top ])

nodeClasses :: Placed -> String
nodeClasses at =
  "plate-node plate-node--" <> phaseName at.mark.phase
    <> leafClass "plate-node" at
    <> roleClass "plate-node" at.mark
    <> (if at.mark.path == root && at.mark.role == Cell then " plate-node--root" else "")
    <> Array.foldMap (\tone -> " plate-node--" <> tone) at.mark.tones

leafClass :: String -> Placed -> String
leafClass base at = if at.leaf then " " <> base <> "--leaf" else " " <> base <> "--branch"

roleClass :: String -> Mark -> String
roleClass base current = case current.role of
  Seed -> " " <> base <> "--seed"
  Cell -> ""
  Stage -> ""

orientationName :: Orientation -> String
orientationName = case _ of
  Downward -> "downward"
  Rightward -> "rightward"

phaseName :: Phase -> String
phaseName = case _ of
  Pending -> "pending"
  Active -> "active"
  Done -> "done"
  Reused -> "reused"
  Discarded -> "discarded"

moving :: TransitionConfig
moving =
  { duration: Milliseconds 480.0
  , delay: Nothing
  , staggerDelay: Nothing
  , easing: Just CubicOut
  }
