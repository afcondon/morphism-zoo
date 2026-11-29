-- | Frames: snapshots of a keyed structure as a run proceeds.
-- |
-- | A trace is an array of frames, one before the run starts and one after
-- | each application of the algebra. Each mark in a frame is a node of the
-- | structure, keyed by its path, with a label, a phase and the value
-- | computed there so far.
module Zoo.Trace.Frame
  ( Phase(..)
  , Mark
  , Frame
  , foldFrames
  , marks
  , childrenOf
  , markAt
  , firstFrameWhere
  , lastFrame
  , isLeaf
  ) where

import Prelude

import Control.Comonad.Env.Trans (EnvT(..))
import Data.Array as Array
import Data.Foldable (class Foldable, find)
import Data.List as List
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Traversable (class Traversable)
import Data.Tree (Tree, mkTree)
import Data.Tuple (Tuple(..))
import Matryoshka (class Recursive, Algebra, cata)
import Zoo.Trace.Observe (FoldStep)
import Zoo.Trace.Path (Path, parent, withPaths)

data Phase
  = Pending
  | Active
  | Done
  | Reused
  | Discarded

derive instance Eq Phase

type Mark =
  { path :: Path
  , label :: String
  , phase :: Phase
  , value :: Maybe String
  }

-- | `step` is how many applications of the algebra have happened.
type Frame = { step :: Int, structure :: Tree Mark }

-- | The frames of a fold: the structure is fixed, and each step turns one
-- | node `Active` with its value, the previous one `Done`.
foldFrames
  :: forall t f a
   . Recursive t f
  => Traversable f
  => (f Unit -> String)
  -> (a -> String)
  -> t
  -> Array (FoldStep a)
  -> Array Frame
foldFrames labelOf showValue structure steps =
  map frameAt (Array.range 0 (Array.length steps))
  where
  pending :: Tree Mark
  pending = cata layer (withPaths structure)

  layer :: Algebra (EnvT Path f) (Tree Mark)
  layer (EnvT (Tuple path children)) =
    mkTree { path, label: labelOf (void children), phase: Pending, value: Nothing } (List.fromFoldable children)

  reached :: Map.Map Path { index :: Int, result :: a }
  reached = Map.fromFoldable (Array.mapWithIndex (\index step -> Tuple step.path { index, result: step.result }) steps)

  frameAt :: Int -> Frame
  frameAt step = { step, structure: map (markFor step) pending }

  markFor step mark = case Map.lookup mark.path reached of
    Just { index, result }
      | index < step - 1 -> mark { phase = Done, value = Just (showValue result) }
      | index == step - 1 -> mark { phase = Active, value = Just (showValue result) }
    _ -> mark

-- | Every mark of a frame, root first.
marks :: Frame -> Array Mark
marks frame = Array.fromFoldable frame.structure

markAt :: Path -> Frame -> Maybe Mark
markAt path frame = find (\mark -> mark.path == path) (marks frame)

-- | The marks whose parent is the given path, in order.
childrenOf :: Path -> Frame -> Array Mark
childrenOf path frame = Array.filter (\mark -> parent mark.path == Just path) (marks frame)

isLeaf :: Mark -> Frame -> Boolean
isLeaf mark frame = Array.null (childrenOf mark.path frame)

firstFrameWhere :: forall container. Foldable container => (Frame -> Boolean) -> container Frame -> Maybe Frame
firstFrameWhere = find

lastFrame :: Array Frame -> Maybe Frame
lastFrame = Array.last
