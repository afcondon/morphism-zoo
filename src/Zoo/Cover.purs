-- | The cover: the cast as a mirror. Folds on the left, unfolds on the
-- | right, refolds on the axis between them; each fold faces its dual.
-- |
-- | Where a creature sits comes from `hylograph-layout`: the creatures are
-- | hung on a scaffold tree (each side a tree along its specialisation
-- | edges, the fold side's branches in mirror order) and laid out by
-- | `Zoo.Plate.tidy`. The scaffold is not drawn. What is drawn as an edge
-- | is exactly `Zoo.Law.coverEdges`: an edge exists only because a law
-- | licenses it, and the test suite checks every such law.
module Zoo.Cover
  ( cover
  , drawnEdges
  ) where

import Prelude

import Control.Comonad.Cofree (head)
import Data.Array as Array
import Data.Foldable (maximum, minimum)
import Data.Int (toNumber)
import Data.List as List
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number (sqrt)
import Data.String (joinWith)
import Data.Tree (mkTree)
import Data.Tree as Rose
import Effect (Effect)
import Hylograph.HATS (ElementType(..))
import Hylograph.HATS (Tree, elem, forEach, onClick, staticStr, thunkedNum, thunkedStr, withBehaviors) as HATS
import Web.HTML (window)
import Web.HTML.Location (setHash)
import Web.HTML.Window (location)
import Zoo.Exhibit (exhibitOf)
import Zoo.Law (CoverEdge(..), coverEdges)
import Zoo.Plate (tidy)
import Zoo.Plate.Measure (coverLayerGap, haloRadius, margin, nodeRadius)
import Zoo.Route (Route(..), View(..), printRoute)
import Zoo.Species (Colour(..), Side(..), Species, allSpecies)

-- | A slot on the scaffold: a creature, or an invisible spacer.
data Slot
  = Creature Species
  | Spacer

derive instance Eq Slot

type Laid = { x :: Number, y :: Number, depth :: Int, slot :: Slot, key :: String }

type Point = { x :: Number, y :: Number }

sideOf :: Species -> Maybe Side
sideOf species = _.creature.side <$> exhibitOf species

-- | The species that specialise into this one on the same side.
specialisedFrom :: Species -> Array Species
specialisedFrom species = Array.mapMaybe from coverEdges
  where
  from = case _ of
    Specialises { simpler, general } | simpler == species && sideOf general == sideOf species -> Just general
    _ -> Nothing

-- | Each side is a tree along its specialisation edges, from the creature
-- | that nothing on its side specialises into.
sideTree :: Side -> Maybe (Rose.Tree Laid)
sideTree side = grow <$> Array.find isRoot members
  where
  members = Array.filter (\species -> sideOf species == Just side) allSpecies
  isRoot species = not (Array.any (\other -> Array.elem species (specialisedFrom other)) members)

  grow species =
    mkTree (laid (Creature species) (show species)) (List.fromFoldable (ordered (grow <$> specialisedFrom species)))

  -- The two sides are mirror images: unfold branches inner (larger)
  -- first, fold branches outer (smaller) first.
  ordered branches = case side of
    UnfoldSide -> Array.reverse (Array.sortWith size branches)
    _ -> Array.sortWith size branches

  size branch = Array.length (Array.fromFoldable branch)

-- | The axis: the refolds, one under another, `axisGap` layers apart, so
-- | each sits below the facing pairs it joins, and the lowest (dyna) sits
-- | below the zygo–gapo arc, clear of the curved edges that reach it.
axisTree :: Maybe (Rose.Tree Laid)
axisTree = Array.foldr hang Nothing (Array.filter (\species -> sideOf species == Just Axis) allSpecies)
  where
  hang species below =
    Just (mkTree (laid (Creature species) (show species)) (List.fromFoldable (spaced (axisGap - 1) <$> Array.fromFoldable below)))
  spaced count next
    | count <= 0 = next
    | otherwise = mkTree (laid Spacer ("spacer-" <> show count <> "-" <> (head next).key)) (List.singleton (spaced (count - 1) next))

-- | How many layers apart the refolds hang on the axis.
axisGap :: Int
axisGap = 3

laid :: Slot -> String -> Laid
laid slot key = { x: 0.0, y: 0.0, depth: 0, slot, key }

scaffold :: Rose.Tree Laid
scaffold =
  mkTree (laid Spacer "stage") (List.fromFoldable (Array.catMaybes [ sideTree FoldSide, axisTree, sideTree UnfoldSide ]))

placed :: Array { species :: Species, at :: Point }
placed = Array.mapMaybe creatureAt (Array.fromFoldable (tidy coverLayerGap (const box) scaffold))
  where
  box = { width: 2.0 * nodeRadius * 1.6, height: 2.0 * nodeRadius }
  creatureAt node = case node.slot of
    Creature species -> Just { species, at: { x: node.x, y: node.y } }
    Spacer -> Nothing

positionOf :: Species -> Maybe Point
positionOf species = _.at <$> Array.find (\entry -> entry.species == species) placed

-- -----------------------------------------------------------------------------
-- Edges

type Drawn = { key :: String, kind :: String, path :: String, arrow :: Maybe String }

-- | Every edge the cover draws, one per registry edge.
drawnEdges :: Array Drawn
drawnEdges = Array.mapMaybe draw coverEdges
  where
  draw = case _ of
    Specialises { simpler, general } -> do
      from <- positionOf simpler
      to <- positionOf general
      let curve = route straightFirst [ simpler, general ] from to
      pure
        { key: show simpler <> "-to-" <> show general
        , kind: "specialises"
        , path: curvePath curve
        , arrow: Just (arrowAt curve)
        }
    Duality { fold, unfold } -> do
      from <- positionOf fold
      to <- positionOf unfold
      let curve = route arcsFirst [ fold, unfold ] from to
      pure
        { key: show fold <> "-dual-" <> show unfold
        , kind: "duality"
        , path: curvePath curve
        , arrow: Nothing
        }

-- | A quadratic curve, trimmed at both ends to the discs' edges.
type Curve = { from :: Point, control :: Point, to :: Point }

-- | Bends to try, as fractions of the edge's length, perpendicular to it
-- | (negative bends upward for a left-to-right edge). Specialisation edges
-- | are straight when they can be; duality edges are arcs, so they read as
-- | a different kind of line.
straightFirst :: Array Number
straightFirst = [ 0.0, 0.1, -0.1, 0.2, -0.2, 0.3, -0.3, 0.4, -0.4, 0.5, -0.5, 0.6, -0.6 ]

arcsFirst :: Array Number
arcsFirst = [ -0.15, -0.2, -0.25, -0.3, -0.35, -0.4, -0.45, -0.5, 0.15, 0.2, 0.25, 0.3, 0.35, 0.4, 0.45, 0.5 ]

-- | The first bend whose curve keeps clear of every disc it does not join.
route :: Array Number -> Array Species -> Point -> Point -> Curve
route bends joined from to = case Array.find clear candidates of
  Just curve -> curve
  -- Nothing quite clears: take the curve that keeps farthest from the discs.
  Nothing -> fromMaybe (curveWith 0.0) (_.curve <$> Array.last (Array.sortWith _.clearance ((\curve -> { curve, clearance: clearance curve }) <$> candidates)))
  where
  dx = to.x - from.x
  dy = to.y - from.y
  curveWith bend =
    { from
    , control: { x: (from.x + to.x) / 2.0 - dy * bend, y: (from.y + to.y) / 2.0 + dx * bend }
    , to
    }
  others = Array.filter (\entry -> not (Array.elem entry.species joined)) placed
  candidates = curveWith <$> bends
  clear curve = clearance curve > nodeRadius + margin
  clearance curve = fromMaybe 1.0e9 (minimum (Array.concatMap (\t -> (\entry -> distance (pointAt curve t) entry.at) <$> others) samples))
  samples = (\index -> toNumber index / 40.0) <$> Array.range 1 39

pointAt :: Curve -> Number -> Point
pointAt { from, control, to } t =
  let
    u = 1.0 - t
  in
    { x: u * u * from.x + 2.0 * u * t * control.x + t * t * to.x
    , y: u * u * from.y + 2.0 * u * t * control.y + t * t * to.y
    }

distance :: Point -> Point -> Number
distance a b = sqrt ((a.x - b.x) * (a.x - b.x) + (a.y - b.y) * (a.y - b.y))

-- | Move a point a distance towards another.
toward :: Number -> Point -> Point -> Point
toward amount from target =
  let
    length = distance from target
    share = if length == 0.0 then 0.0 else amount / length
  in
    { x: from.x + (target.x - from.x) * share, y: from.y + (target.y - from.y) * share }

trimmed :: Curve -> Curve
trimmed curve = curve { from = toward nodeRadius curve.from curve.control, to = toward (nodeRadius + arrowLength) curve.to curve.control }

arrowLength :: Number
arrowLength = 12.0

curvePath :: Curve -> String
curvePath curve =
  let
    { from, control, to } = trimmed curve
  in
    joinWith " " [ "M", show from.x, show from.y, "Q", show control.x, show control.y, show to.x, show to.y ]

-- | An arrowhead at the general creature's disc, pointing along the curve.
arrowAt :: Curve -> String
arrowAt curve =
  let
    tip = toward nodeRadius curve.to curve.control
    base = toward arrowLength tip curve.control
    across = { x: -(base.y - tip.y) / 2.0, y: (base.x - tip.x) / 2.0 }
  in
    joinWith " "
      [ "M", show tip.x, show tip.y
      , "L", show (base.x + across.x), show (base.y + across.y)
      , "L", show (base.x - across.x), show (base.y - across.y)
      , "Z"
      ]

-- -----------------------------------------------------------------------------
-- The drawing

cover :: HATS.Tree
cover =
  HATS.elem SVG
    [ HATS.staticStr "viewBox" viewBox
    , HATS.staticStr "class" "cover-plate"
    , HATS.staticStr "preserveAspectRatio" "xMidYMid meet"
    ]
    [ HATS.forEach "edges" Path drawnEdges _.key \edge ->
        HATS.elem Path
          [ HATS.thunkedStr "d" edge.path
          , HATS.thunkedStr "class" ("cover-edge cover-edge--" <> edge.kind)
          , HATS.thunkedStr "data-edge" edge.key
          ]
          []
    , HATS.forEach "arrows" Path (Array.mapMaybe (\edge -> { key: edge.key, d: _ } <$> edge.arrow) drawnEdges) _.key \arrow ->
        HATS.elem Path [ HATS.thunkedStr "d" arrow.d, HATS.staticStr "class" "cover-arrow" ] []
    , HATS.forEach "creatures" Group exhibited (show <<< _.species) \entry ->
        HATS.withBehaviors [ HATS.onClick (visit entry.species) ] $
          HATS.elem Group [ HATS.staticStr "class" "dag-node cover-node", HATS.thunkedStr "data-species" (show entry.species) ]
            [ HATS.elem Circle
                [ HATS.thunkedNum "cx" entry.at.x
                , HATS.thunkedNum "cy" entry.at.y
                , HATS.thunkedNum "r" nodeRadius
                , HATS.thunkedStr "fill" (colourOf entry.exhibit)
                , HATS.staticStr "class" "cover-disc"
                ]
                []
            , HATS.elem Text
                [ HATS.thunkedNum "x" entry.at.x
                , HATS.thunkedNum "y" entry.at.y
                , HATS.staticStr "class" "cover-name"
                , HATS.thunkedStr "textContent" entry.exhibit.creature.scheme
                ]
                []
            ]
    ]
  where
  exhibited = Array.mapMaybe (\entry -> { species: entry.species, at: entry.at, exhibit: _ } <$> exhibitOf entry.species) placed
  colourOf exhibit = case exhibit.creature.colour of
    Colour colour -> colour
  reach = haloRadius + margin
  xs = _.at.x <$> placed
  ys = _.at.y <$> placed
  left = fromMaybe 0.0 (minimum xs) - reach
  top = fromMaybe 0.0 (minimum ys) - reach
  right = fromMaybe 0.0 (maximum xs) + reach
  bottom = fromMaybe 0.0 (maximum ys) + reach
  viewBox = joinWith " " (show <$> [ left, top, right - left, bottom - top ])

visit :: Species -> Effect Unit
visit species = window >>= location >>= setHash (printRoute (CreatureView species Story))
