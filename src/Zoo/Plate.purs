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
  , Family(..)
  , Style
  , Room
  , roomFor
  , tidy
  , Stage
  , stageFor
  , plate
  ) where

import Prelude

import Control.Comonad.Cofree (head, tail)
import Data.Array as Array
import Data.Foldable (maximum, minimum)
import Data.Int (toNumber)
import Data.List as List
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Number (max, min) as Number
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

-- | Folds and unfolds are coloured as two families, so the mirror reads:
-- | a fold's computed nodes turn the folds' pink, an unfold's grown cells
-- | the unfolds' blue-greys.
data Family
  = Folding
  | Unfolding

derive instance Eq Family

type Style = { orientation :: Orientation, values :: Values, family :: Family }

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

-- | Where a node's caption and note go, as offsets from its centre. On a
-- | downward tree both sit beneath the disc, caption first, and the edges to
-- | the children leave from beneath them, so lettering never crosses an
-- | edge. On a rightward chain, whose edges run through the discs' sides,
-- | the caption sits beneath and the note above.
type Lettered = { dx :: Number, dy :: Number, anchor :: String }

captionPlace :: Lettered
captionPlace = { dx: 0.0, dy: nodeRadius + captionGap, anchor: "middle" }

notePlace :: Orientation -> Maybe String -> Lettered
notePlace orientation caption = case orientation of
  Downward -> { dx: 0.0, dy: nodeRadius + captionGap + maybe 0.0 (const captionHeight) caption, anchor: "middle" }
  Rightward -> { dx: 0.0, dy: -noteRise, anchor: "middle" }

textWidth :: String -> Number
textWidth text = toNumber (String.length text) * characterWidth

-- | How far below its centre a node's drawing reaches: the disc, and on a
-- | downward tree whatever is lettered beneath it.
reachBelow :: Orientation -> Maybe String -> Maybe String -> Number
reachBelow orientation caption note =
  let
    lines = Array.length (Array.catMaybes [ caption, if orientation == Downward then note else Nothing ])
  in
    if lines == 0 then nodeRadius
    else nodeRadius + captionGap + toNumber (lines - 1) * captionHeight + captionHeight / 2.0

-- | The box a node needs, centred on it, in drawing axes.
boxOf :: Orientation -> Maybe String -> Maybe String -> { width :: Number, height :: Number }
boxOf orientation caption note =
  let
    widest = Array.foldl Number.max (2.0 * nodeRadius) (textWidth <$> Array.catMaybes [ caption, note ])
    above = case orientation of
      Downward -> nodeRadius
      Rightward -> maybe nodeRadius (const (noteRise + captionHeight / 2.0)) note
  in
    { width: widest, height: 2.0 * Number.max above (reachBelow orientation caption note) }

-- | The room each mark needs, taken over every frame it appears in, so the
-- | layout does not shift as captions and notes come and go.
type Room = Map.Map String { width :: Number, height :: Number }

roomFor :: Style -> Array Frame -> Room
roomFor style frames = Array.foldl widen Map.empty (Array.concatMap (Array.fromFoldable <<< _.structure) frames)
  where
  widen room current =
    let
      box = boxOf style.orientation (lettering style.values current).caption current.note
      larger old = { width: Number.max old.width box.width, height: Number.max old.height box.height }
    in
      Map.alter (Just <<< maybe box larger) current.key room

-- | Lay a frame's structure out as a tidy tree. `treeSized` scales its x
-- | axis to the width it is given, so the plate lays out twice: once at unit
-- | width, to learn where the layout puts each node relative to the others,
-- | then at the narrowest width at which no two neighbours' boxes touch.
place :: Style -> Room -> Frame -> Rose.Tree Placed
place { orientation, values } room frame = exchange (tidy layerGap size unplaced)
  where
  unplaced = start frame.structure
  start node =
    let
      current = head node
      { disc, caption } = lettering values current
    in
      mkTree { x: 0.0, y: 0.0, depth: 0, mark: current, leaf: List.null (tail node), disc, caption } (map start (tail node))

  drawnBox at = fromMaybe (boxOf orientation at.caption at.mark.note) (Map.lookup at.mark.key room)

  -- In layout axes: a rightward chain is laid out downward and exchanged.
  size at = case orientation of
    Downward -> drawnBox at
    Rightward -> let box = drawnBox at in { width: box.height, height: box.width }

  exchange = case orientation of
    Downward -> identity
    Rightward -> map \at -> at { x = at.y, y = at.x }

-- | A tidy tree, by `treeSized`, at the narrowest width at which no two
-- | neighbours on a layer touch. `treeSized` scales its x axis to the width
-- | it is given, so this lays out twice: once at unit width, to learn where
-- | the layout puts each node relative to the others, then at the width at
-- | which the tightest pair of neighbours is just far enough apart for their
-- | boxes and a gap.
tidy
  :: forall r
   . Number
  -> ({ x :: Number, y :: Number, depth :: Int | r } -> { width :: Number, height :: Number })
  -> Rose.Tree { x :: Number, y :: Number, depth :: Int | r }
  -> Rose.Tree { x :: Number, y :: Number, depth :: Int | r }
tidy gap size unplaced = layoutAt (fitted (layoutAt 1.0))
  where
  layoutAt width = treeSized (defaultTreeConfig { size = { width, height: 0.0 }, layerSeparation = Just gap }) size unplaced

  fitted unit =
    let
      layers = Array.groupAllBy (comparing _.depth) (Array.fromFoldable unit)
      needed layer =
        let ordered = Array.sortWith _.x (NonEmptyArray.toArray layer)
        in Array.zipWith
            (\left right -> ((size left).width / 2.0 + (size right).width / 2.0 + siblingGap) / Number.max smallest (right.x - left.x))
            ordered
            (Array.drop 1 ordered)
    in
      Array.foldl Number.max 0.0 (Array.concatMap needed layers)

  smallest = 1.0e-6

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
-- | The plate for one frame, in one creature's colour. Given a stage, the
-- | plate is drawn within it (a playback's fixed stage, so nothing rescales
-- | while stepping); otherwise within this frame's own extents.
plate :: Style -> Room -> Maybe Stage -> Colour -> Frame -> HATS.Tree
plate style room fixed (Colour colour) frame =
  HATS.elem SVG
    [ HATS.staticStr "viewBox" (stageViewBox stage)
    -- Drawn at one pixel per unit, so a small structure is drawn small;
    -- CSS shrinks a wide one to fit (max-width: 100%).
    , HATS.staticNum "width" stage.width
    , HATS.staticStr "class" ("plate plate--" <> orientationName style.orientation <> " plate--" <> familyName style.family <> if frame.step > 0 then " plate--running" else "")
    , HATS.staticStr "style" ("--creature: " <> colour)
    , HATS.staticStr "preserveAspectRatio" "xMidYMid meet"
    ]
    [ HATS.forEachWithGUP "edges" Line edges _.key
        ( \edge -> HATS.elem Line
            [ HATS.thunkedNum "x1" edge.from.x
            , HATS.thunkedNum "y1" (edge.from.y + if style.orientation == Downward then reachBelow Downward edge.from.caption edge.from.mark.note else 0.0)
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
            , HATS.thunkedStr "data-key" at.mark.key
            ]
            []
        )
        { enter: Nothing, update: Just { attrs: [], transition: Just moving }, exit: Nothing }
    , HATS.forEachWithGUP "captions" Text (Array.filter (isJust <<< _.caption) placed) key
        ( \at -> HATS.elem Text
            [ HATS.thunkedNum "x" (at.x + captionPlace.dx)
            , HATS.thunkedNum "y" (at.y + captionPlace.dy)
            , HATS.thunkedStr "text-anchor" captionPlace.anchor
            , HATS.thunkedStr "class" ("plate-caption-text plate-caption-text--" <> phaseName at.mark.phase <> roleClass "plate-caption-text" at.mark)
            , HATS.thunkedStr "textContent" (fromMaybe "" at.caption)
            , HATS.thunkedStr "data-key" at.mark.key
            ]
            []
        )
        { enter: Nothing, update: Just { attrs: [], transition: Just moving }, exit: Nothing }
    , HATS.forEachWithGUP "notes" Text (Array.filter (isJust <<< _.mark.note) placed) key
        ( \at -> HATS.elem Text
            [ HATS.thunkedNum "x" (at.x + (notePlace style.orientation at.caption).dx)
            , HATS.thunkedNum "y" (at.y + (notePlace style.orientation at.caption).dy)
            , HATS.thunkedStr "text-anchor" (notePlace style.orientation at.caption).anchor
            , HATS.staticStr "class" "plate-note"
            , HATS.thunkedStr "textContent" (fromMaybe "" at.mark.note)
            ]
            []
        )
        { enter: Nothing, update: Just { attrs: [], transition: Just moving }, exit: Nothing }
    ]
  where
  laidOut = place style room frame
  placed = Array.filter visible (Array.fromFoldable laidOut)
  edges = edgesOf laidOut
  key at = at.mark.key

  stage = fromMaybe (stageOf style room frame) fixed

-- | The rectangle a drawing occupies, in plate units.
type Stage = { left :: Number, top :: Number, width :: Number, height :: Number }

stageViewBox :: Stage -> String
stageViewBox stage = Array.intercalate " " (show <$> [ stage.left, stage.top, stage.width, stage.height ])

-- | One frame's extents: every mark's box, with room for its halo.
stageOf :: Style -> Room -> Frame -> Stage
stageOf style room frame =
  { left, top, width: right - left, height: bottom - top }
  where
  placed = Array.filter visible (Array.fromFoldable (place style room frame))
  reach = haloRadius + margin
  drawn at = fromMaybe (boxOf style.orientation at.caption at.mark.note) (Map.lookup at.mark.key room)
  left = fromMaybe 0.0 (minimum ((\at -> at.x - (drawn at).width / 2.0) <$> placed)) - reach
  right = fromMaybe 0.0 (maximum ((\at -> at.x + (drawn at).width / 2.0) <$> placed)) + reach
  top = fromMaybe 0.0 (minimum ((\at -> at.y - (drawn at).height / 2.0) <$> placed)) - reach
  bottom = fromMaybe 0.0 (maximum ((\at -> at.y + (drawn at).height / 2.0) <$> placed)) + reach

-- | A playback's fixed stage: the union of every frame's extents, computed
-- | once, so stepping never reflows or rescales the drawing.
stageFor :: Style -> Room -> Array Frame -> Stage
stageFor style room frames = case Array.uncons (stageOf style room <$> frames) of
  Nothing -> { left: 0.0, top: 0.0, width: 0.0, height: 0.0 }
  Just { head: first, tail: rest } -> Array.foldl union first rest
  where
  union a b =
    let
      left = Number.min a.left b.left
      top = Number.min a.top b.top
      right = Number.max (a.left + a.width) (b.left + b.width)
      bottom = Number.max (a.top + a.height) (b.top + b.height)
    in
      { left, top, width: right - left, height: bottom - top }

nodeClasses :: Placed -> String
nodeClasses at =
  "plate-node plate-node--" <> phaseName at.mark.phase
    <> leafClass "plate-node" at
    <> roleClass "plate-node" at.mark
    <> (if at.mark.path == root && at.mark.role == Cell then " plate-node--root" else "")
    <> Array.foldMap (\tone -> " plate-node--" <> tone) at.mark.tones
    <> (if isJust at.mark.value then " plate-node--valued" else "")

leafClass :: String -> Placed -> String
leafClass base at = if at.leaf then " " <> base <> "--leaf" else " " <> base <> "--branch"

roleClass :: String -> Mark -> String
roleClass base current = case current.role of
  Seed -> " " <> base <> "--seed"
  Cell -> ""
  Stage -> ""

familyName :: Family -> String
familyName = case _ of
  Folding -> "folding"
  Unfolding -> "unfolding"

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
