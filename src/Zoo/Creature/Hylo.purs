-- | The hylomorphism: unfold, then fold, one layer at a time.
-- |
-- | The example, in both registers: merge sort. The coalgebra splits an
-- | array into halves; the algebra merges sorted halves. Each layer of the
-- | split tree is allocated and then consumed: the whole tree never exists
-- | at once.
module Zoo.Creature.Hylo
  ( creature
  , unsorted
  , split
  , merge
  , mergeSorted
  , sortedResult
  , observed
  , trace
  , exhibit
  , mostAlive
  , treeSize
  , stepTheScheme
  , stepExpandTheSynonyms
  , stepChooseTheFunctor
  , stepChooseTheSeed
  , stepChooseTheCarrier
  , stepSupplyTheAlgebra
  , stepSupplyTheCoalgebra
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (maximum)
import Data.List as List
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Tree (mkTree)
import Data.Tuple (Tuple(..))
import Data.Unfoldable (unfoldr)
import Matryoshka (Algebra, Coalgebra, hylo)
import Zoo.Functor.Split (SplitF(..), splitLabel)
import Zoo.Generated.Snippets (snippets)
import Zoo.Plate (Family(..), Orientation(..), Values(..))
import Zoo.Register (Exhibit, MuseumRegister, ZooRegister)
import Zoo.Species (Colour(..), Creature, SchemeModule(..), Side(..), Species(..), tenniel)
import Zoo.Story (derivation, stepFrames)
import Zoo.Trace.Frame (Frame, Phase(..), Role(..), edit, mark, marks, prune, replaceSubtree, replay)
import Zoo.Trace.Observe (HyloStep(..), Observed, observeHylo)
import Zoo.Trace.Path (child, numberChildren, pathKey, root)

creature :: Creature
creature =
  { species: Hylo
  , scheme: "hylo"
  , home: RefoldModule
  , title: "The Hylomorphism"
  , museumTitle: "Hylomorphism"
  , tagline: "Unfolds then folds, never holding the whole middle"
  , colour: Colour "#845EC2"
  , side: Axis
  , portrait: tenniel "hylo" "The Walrus and the Carpenter, with the oysters"
  }

unsorted :: Array Int
unsorted = [ 5, 2, 4, 6, 1, 3 ]

-- snippet:begin hylo-coalgebra
-- | Split an array into halves, down to single elements.
split :: Coalgebra SplitF (Array Int)
split elements = case Array.uncons elements of
  Nothing -> Empty
  Just { head: only, tail: [] } -> Single only
  Just _ ->
    let half = Array.length elements / 2
    in Halves (Array.take half elements) (Array.drop half elements)
-- snippet:end hylo-coalgebra

-- snippet:begin hylo-algebra
-- | Merge sorted halves back together.
merge :: Algebra SplitF (Array Int)
merge = case _ of
  Empty -> []
  Single element -> [ element ]
  Halves left right -> mergeSorted left right
-- snippet:end hylo-algebra

-- | Merge two sorted arrays into one.
mergeSorted :: Array Int -> Array Int -> Array Int
mergeSorted left right = unfoldr next { left, right }
  where
  next remaining = case Array.uncons remaining.left, Array.uncons remaining.right of
    Nothing, Nothing -> Nothing
    Just fromLeft, Nothing -> Just (Tuple fromLeft.head (remaining { left = fromLeft.tail }))
    Nothing, Just fromRight -> Just (Tuple fromRight.head (remaining { right = fromRight.tail }))
    Just fromLeft, Just fromRight
      | fromLeft.head <= fromRight.head -> Just (Tuple fromLeft.head (remaining { left = fromLeft.tail }))
      | otherwise -> Just (Tuple fromRight.head (remaining { right = fromRight.tail }))

-- snippet:begin hylo-run
sortedResult :: Array Int
sortedResult = hylo merge split unsorted
-- snippet:end hylo-run

observed :: Observed (HyloStep SplitF (Array Int) (Array Int)) (Array Int)
observed = observeHylo merge split unsorted

-- | Unfolding turns a seed into a node with seeds below it; folding gives a
-- | node its value and throws its children away.
trace :: Array Frame
trace = replay (seedAt root unsorted) (change <$> observed.steps)
  where
  seedAt path seed = mkTree ((mark path (show seed)) { role = Seed }) List.Nil

  change = case _ of
    Unfolded step ->
      replaceSubtree (pathKey step.path)
        (mkTree ((mark step.path (splitLabel step.layer)) { phase = Active }) (List.fromFoldable (numberChildren step.path seedAt step.layer)))
    Folded step ->
      edit (pathKey step.path) (_ { phase = Active, value = Just (show step.result) }) <<< prune (pathKey step.path)

-- | The most nodes of the split tree alive at any frame, and how many it
-- | has in all: read off the trace.
mostAlive :: Int
mostAlive = fromMaybe 0 (maximum (alive <$> trace))
  where
  alive frame = Array.length (Array.filter (\current -> current.role == Cell) (marks frame))

treeSize :: Int
treeSize = Array.length (Array.filter isUnfold observed.steps)
  where
  isUnfold = case _ of
    Unfolded _ -> true
    Folded _ -> false

-- snippet:begin hylo-derivation
-- | matryoshka's signature. There is no `t` in it at all: the structure in
-- | the middle is never handed over whole.
stepTheScheme :: forall f a b. Functor f => Algebra f b -> Coalgebra f a -> a -> b
stepTheScheme = hylo

-- | Expand both synonyms.
stepExpandTheSynonyms :: forall f a b. Functor f => (f b -> b) -> (a -> f a) -> a -> b
stepExpandTheSynonyms = stepTheScheme

-- | Choose the functor: one layer of the split tree, `SplitF`. Its instance
-- | discharges the constraint.
stepChooseTheFunctor :: forall a b. (SplitF b -> b) -> (a -> SplitF a) -> a -> b
stepChooseTheFunctor = stepExpandTheSynonyms

-- | The seed is an unsorted array: `a` is `Array Int`.
stepChooseTheSeed :: forall b. (SplitF b -> b) -> (Array Int -> SplitF (Array Int)) -> Array Int -> b
stepChooseTheSeed = stepChooseTheFunctor

-- | The result is a sorted array: `b` is `Array Int` too.
stepChooseTheCarrier :: (SplitF (Array Int) -> Array Int) -> (Array Int -> SplitF (Array Int)) -> Array Int -> Array Int
stepChooseTheCarrier = stepChooseTheSeed

-- | Supply the algebra, `merge`.
stepSupplyTheAlgebra :: (Array Int -> SplitF (Array Int)) -> Array Int -> Array Int
stepSupplyTheAlgebra = stepChooseTheCarrier merge

-- | Supply the coalgebra, `split`: a sort.
stepSupplyTheCoalgebra :: Array Int -> Array Int
stepSupplyTheCoalgebra = stepSupplyTheAlgebra split
-- snippet:end hylo-derivation

zoo :: ZooRegister
zoo =
  { panels: Array.catMaybes [ meet, downToOne, halfway, finally ]
  , algebra: snippets.hyloAlgebra { code = snippets.hyloCoalgebra.code <> "\n\n" <> snippets.hyloAlgebra.code }
  , replay: "Watch the tree grow and vanish: " <> show (Array.length observed.steps) <> " steps, and never more than "
      <> show mostAlive <> " of its " <> show treeSize <> " nodes at once."
  }
  where
  steps = stepFrames trace observed.steps

  meet = Array.head trace <#> \frame ->
    { frame
    , speech: "Sort " <> show unsorted <> " with hylo: split it in halves, then merge the halves back in order."
    }

  downToOne = Array.find (\(Tuple _ step) -> case step of
      Unfolded { layer: Single _ } -> true
      _ -> false) steps <#> \(Tuple frame step) ->
    { frame
    , speech: "Split, and split again, down to a single number: " <> case step of
        Unfolded { layer: Single element } -> show element <> "."
        _ -> "."
    }

  -- The left half merged while the right half is still a seed.
  halfway = Array.find (\(Tuple frame _) -> leftDoneRightWaiting frame) steps <#> \(Tuple frame _) ->
    { frame
    , speech: "The left half is merged, " <> valueAt (child root 0) frame
        <> ", and its tree is gone. The right half isn't even split yet. The whole tree never exists at once."
    }

  leftDoneRightWaiting frame =
    Array.any (\current -> current.path == child root 0 && current.value /= Nothing) (marks frame)
      && Array.any (\current -> current.path == child root 1 && current.role == Seed) (marks frame)

  valueAt path frame = case Array.find (\current -> current.path == path) (marks frame) >>= _.value of
    Just value -> value
    Nothing -> "?"

  finally = Array.last steps <#> \(Tuple frame _) ->
    { frame
    , speech: "Merged: " <> show sortedResult <> ". The split tree had " <> show treeSize <> " nodes, but never more than "
        <> show mostAlive <> " were alive at once."
    }

museum :: MuseumRegister
museum =
  { example: "Merge-sorting " <> show unsorted <> " gives " <> show sortedResult
  , code: [ snippets.hyloCoalgebra, snippets.hyloAlgebra, snippets.hyloRun ]
  , derivation: derivation creature.scheme snippets.hyloDerivation
  , punchline: "Hylo is an unfold whose every layer is folded as soon as its children are: each layer of the middle structure is allocated and then consumed, so the whole of it never exists at once."
  , plateCaption: "Plate X. The split tree grows down the left, is merged and thrown away, then grows down the right. Seeds are dashed."
  , notes:
      [ "PureScript is strict, so each layer of the split tree is really allocated: what never exists is the whole tree. The trace above counts `"
          <> show treeSize <> "` nodes unfolded in all, and at most `" <> show mostAlive <> "` alive at any step."
      ]
  }

exhibit :: Exhibit
exhibit = { creature, trace, style: { orientation: Downward, values: InDisc, family: Folding }, zoo, museum }
