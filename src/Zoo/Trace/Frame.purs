-- | Frames: snapshots of keyed structures as a run proceeds.
-- |
-- | A trace is an array of frames: one before the run starts, then one
-- | after each step the run took. Each mark is a node, keyed by a stable
-- | identity (by default its path, never an array index), with a label, a
-- | phase and the value computed there so far. A frame may hold several
-- | structures side by side (apo's input and output lists) under an
-- | invisible `Stage` root.
-- |
-- | Frames are built by `replay`: a starting structure and one change per
-- | step. The changes are written by each creature from its observed run,
-- | using the small vocabulary of tree edits here.
module Zoo.Trace.Frame
  ( Phase(..)
  , Role(..)
  , Mark
  , Frame
  , mark
  , replay
  , structureOf
  , stage
  , rekey
  , edit
  , editPath
  , replaceSubtree
  , removeKeys
  , prune
  , foldFrames
  , FoldPicture
  , unfoldChange
  , marks
  , childrenOf
  , markAt
  , markKeyed
  , isLeaf
  , firstFrameWhere
  , lastFrame
  , activeMarks
  ) where

import Prelude

import Control.Comonad.Cofree (head, mkCofree, tail)
import Control.Comonad.Env.Trans (EnvT(..))
import Data.Array as Array
import Data.Foldable (class Foldable, find)
import Data.List as List
import Data.Maybe (Maybe(..))
import Data.Traversable (class Traversable)
import Data.Tree (Tree, mkTree)
import Data.Tuple (Tuple(..))
import Matryoshka (class Recursive, Algebra, cata)
import Zoo.Trace.Observe (FoldStep, UnfoldStep)
import Zoo.Trace.Path (Path, numberChildren, parent, pathKey, root, withPaths)

data Phase
  = Pending
  | Active
  | Done
  | Reused
  | Discarded

derive instance Eq Phase

-- | What a mark is: a node of a structure, a seed not yet unfolded, or the
-- | invisible root that holds several structures side by side.
data Role
  = Cell
  | Seed
  | Stage

derive instance Eq Role

type Mark =
  { key :: String
  , path :: Path
  , label :: String
  , phase :: Phase
  , role :: Role
  -- | The value computed at this node, if any.
  , value :: Maybe String
  -- | A short note beside the node (zygo's helper value, say).
  , note :: Maybe String
  -- | Extra classes for creature-specific accents ("recalled", "helper").
  , tones :: Array String
  }

-- | `step` is how many steps of the run have happened.
type Frame = { step :: Int, structure :: Tree Mark }

-- | A pending cell at a path, keyed by the path.
mark :: Path -> String -> Mark
mark path label =
  { key: pathKey path, path, label, phase: Pending, role: Cell, value: Nothing, note: Nothing, tones: [] }

-- | Frames from a starting structure and one change per step. Before each
-- | change, the previous step's `Active` marks become `Done` and transient
-- | tones are cleared, so a change only says what its own step did.
replay :: Tree Mark -> Array (Tree Mark -> Tree Mark) -> Array Frame
replay start changes =
  Array.mapWithIndex (\step structure -> { step, structure })
    (Array.cons start (Array.scanl (\structure change -> change (settle structure)) start changes))
  where
  settle = map \current ->
    current
      { phase = if current.phase == Active then Done else current.phase
      , tones = Array.filter (_ /= "recalled") current.tones
      }

-- | The pending marks of a recursive structure, labelled per node.
structureOf
  :: forall t f
   . Recursive t f
  => Traversable f
  => (Path -> f Unit -> String)
  -> t
  -> Tree Mark
structureOf label structure = cata layer (withPaths structure)
  where
  layer :: Algebra (EnvT Path f) (Tree Mark)
  layer (EnvT (Tuple path children)) = mkTree (mark path (label path (void children))) (List.fromFoldable children)

-- | Several structures side by side, under an invisible root. (Its path is
-- | the root path too; it is told apart by its role and its key.)
stage :: Array (Tree Mark) -> Tree Mark
stage structures = mkTree ((mark root "") { key = "stage", role = Stage }) (List.fromFoldable structures)

-- | Prefix every key of a structure, so two structures over the same paths
-- | (an input and an output) do not collide.
rekey :: String -> Tree Mark -> Tree Mark
rekey prefix = map \current -> current { key = prefix <> "." <> current.key }

-- | Change every mark with this key.
edit :: String -> (Mark -> Mark) -> Tree Mark -> Tree Mark
edit key change = map \current -> if current.key == key then change current else current

-- | Change every mark at this path.
editPath :: Path -> (Mark -> Mark) -> Tree Mark -> Tree Mark
editPath path change = map \current -> if current.path == path then change current else current

-- | Replace the subtree whose root has this key.
replaceSubtree :: String -> Tree Mark -> Tree Mark -> Tree Mark
replaceSubtree key replacement = go
  where
  go node
    | (head node).key == key = replacement
    | otherwise = mkCofree (head node) (map go (tail node))

-- | Drop every subtree whose root has one of these keys.
removeKeys :: Array String -> Tree Mark -> Tree Mark
removeKeys keys = go
  where
  go node = mkCofree (head node) (map go (List.filter (\child -> not (Array.elem (head child).key keys)) (tail node)))

-- | Drop the children of the node with this key (they have been consumed).
prune :: String -> Tree Mark -> Tree Mark
prune key = go
  where
  go node
    | (head node).key == key = mkCofree (head node) List.Nil
    | otherwise = mkCofree (head node) (map go (tail node))

-- | How a fold's frames are drawn: each node's label, how a value is
-- | shown, and which nodes the algebra reads at a step (histo's memory).
type FoldPicture f a =
  { label :: Path -> f Unit -> String
  , value :: a -> String
  , recalled :: Path -> Array Path
  }

-- | The frames of a fold: the structure is fixed, and each step turns one
-- | node `Active` with its value.
foldFrames
  :: forall t f a
   . Recursive t f
  => Traversable f
  => FoldPicture f a
  -> t
  -> Array (FoldStep a)
  -> Array Frame
foldFrames picture structure steps = replay (structureOf picture.label structure) (change <$> steps)
  where
  change step tree =
    Array.foldl recall (editPath step.path (_ { phase = Active, value = Just (picture.value step.result) }) tree)
      (picture.recalled step.path)

  recall tree path = editPath path (\current -> current { tones = Array.snoc current.tones "recalled" }) tree

-- | One step of a plain unfold: the seed at `step.path` becomes a cell, and
-- | each child of its layer becomes a seed waiting below it.
unfoldChange
  :: forall f seed
   . Traversable f
  => (f Unit -> String)
  -> (seed -> String)
  -> UnfoldStep f seed seed
  -> Tree Mark
  -> Tree Mark
unfoldChange label showSeed step =
  replaceSubtree (pathKey step.path)
    ( mkTree ((mark step.path (label (void step.layer))) { phase = Active })
        (List.fromFoldable (numberChildren step.path (\childPath childSeed -> mkTree ((mark childPath (showSeed childSeed)) { role = Seed }) List.Nil) step.layer))
    )

-- | Every mark of a frame, root first.
marks :: Frame -> Array Mark
marks frame = Array.fromFoldable frame.structure

markAt :: Path -> Frame -> Maybe Mark
markAt path frame = find (\current -> current.path == path && current.role /= Stage) (marks frame)

markKeyed :: String -> Frame -> Maybe Mark
markKeyed key frame = find (\current -> current.key == key) (marks frame)

-- | The marks whose parent is the given path, in order.
childrenOf :: Path -> Frame -> Array Mark
childrenOf path frame = Array.filter (\current -> parent current.path == Just path && current.role /= Stage) (marks frame)

isLeaf :: Mark -> Frame -> Boolean
isLeaf current frame = Array.null (childrenOf current.path frame)

activeMarks :: Frame -> Array Mark
activeMarks frame = Array.filter (\current -> current.phase == Active) (marks frame)

firstFrameWhere :: forall container. Foldable container => (Frame -> Boolean) -> container Frame -> Maybe Frame
firstFrameWhere = find

lastFrame :: Array Frame -> Maybe Frame
lastFrame = Array.last
