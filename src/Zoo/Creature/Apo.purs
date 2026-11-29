-- | The apomorphism: an unfold that may hand back a finished structure
-- | instead of a seed, and stop.
-- |
-- | The example, in both registers: insert 5 into [2, 4, 7, 9]. Once 5 is
-- | placed, the tail [7, 9] is reused whole, not rebuilt.
module Zoo.Creature.Apo
  ( creature
  , sorted
  , newcomer
  , insert
  , inserted
  , observed
  , trace
  , exhibit
  , rows
  , suffixKey
  , outputKey
  , outputCell
  , leaf
  , copied
  , insertSeed
  , tailSeed
  , stepTheScheme
  , stepExpandTheCoalgebra
  , stepChooseTheList
  , stepTheFunctorFollows
  , stepChooseTheSeed
  , stepApplyTheCoalgebra
  ) where

import Prelude

import Control.Comonad.Cofree (head, tail)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (find)
import Data.Functor.Mu (Mu)
import Data.List as List
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Tree (Tree, mkTree)
import Data.String (joinWith)
import Data.Tuple (Tuple(..))
import Matryoshka (class Corecursive, GCoalgebra, apo, embed, project)
import Zoo.Functor.List (List, ListF(..), cellLabel, fromArray, toArray)
import Zoo.Generated.Snippets (snippets)
import Zoo.Plate (Family(..), Orientation(..), Values(..))
import Zoo.Register (Exhibit, MuseumRegister, ZooRegister)
import Zoo.Species (Colour(..), Creature, SchemeModule(..), Side(..), Species(..), tenniel)
import Zoo.Story (derivation, stepFrames)
import Zoo.Trace.Frame (Frame, Mark, Phase(..), Role(..), edit, mark, marks, rekey, removeKeys, replaceSubtree, replay, stage, structureOf)
import Zoo.Trace.Observe (Observed, UnfoldStep, observeApo)
import Zoo.Trace.Path (Path(..), child, pathKey, root)

creature :: Creature
creature =
  { species: Apo
  , scheme: "apo"
  , home: UnfoldModule
  , title: "The Apomorphism"
  , museumTitle: "Apomorphism"
  , tagline: "Unfolds, and can stop early with the rest already built"
  , colour: Colour "#FF78AE"
  , side: UnfoldSide
  , portrait: tenniel "apo" "The Cheshire Cat, grinning"
  }

sorted :: List Int
sorted = fromArray [ 2, 4, 7, 9 ]

newcomer :: Int
newcomer = 5

-- snippet:begin apo-coalgebra
-- | The seed is what is left of the sorted list. `Right` carries on
-- | unfolding; `Left` hands over a list that is already finished.
insert :: Int -> GCoalgebra (Either (List Int)) (ListF Int) (List Int)
insert element remaining = case project remaining of
  Nil -> Cons element (Left (embed Nil))
  Cons first rest
    | element <= first -> Cons element (Left remaining)
    | otherwise -> Cons first (Right rest)
-- snippet:end apo-coalgebra

-- snippet:begin apo-run
inserted :: Array Int
inserted = toArray (apo (insert newcomer) sorted)
-- snippet:end apo-run

observed :: Observed (UnfoldStep (ListF Int) (List Int) (Either (List Int) (List Int))) (List Int)
observed = observeApo (insert newcomer) sorted

-- | Two rows: the sorted list (keys `in.…`) and the list apo builds (keys
-- | `out.…`). A seed is a suffix of the input; when apo hands one over with
-- | `Left`, those very cells, keys and all, move into the output row.
trace :: Array Frame
trace = replay rows (change <$> observed.steps)
  where
  change step tree = case step.layer of
    Nil -> replaceSubtree (outputKey step.path) (leaf ((outputCell step.path "Nil") { phase = Active }) []) tree
    Cons element (Right rest) -> copied step.path element step.seed (insertSeed (child step.path 0) rest) tree
    Cons element (Left rest) ->
      let
        reused = map (_ { phase = Reused }) (fromMaybe (leaf (mark root "?") []) (subtreeKeyed (suffixKey rest) tree))
      in
        replaceSubtree (outputKey step.path)
          (leaf ((outputCell step.path (show element)) { phase = Active }) [ reused ])
          (removeKeys [ suffixKey rest ] tree)

-- | The starting rows: the sorted list (keys `in.…`) above, and a seed for
-- | the output (keys `out.…`) below.
rows :: Tree Mark
rows = stage [ input, insertSeed root sorted `leaf` [] ]
  where
  input = map (_ { tones = [ "input" ] }) (rekey "in" (structureOf (const cellLabel) sorted))

-- | The input cell where a suffix of the input starts.
suffixKey :: List Int -> String
suffixKey suffix = "in." <> pathKey (Path (Array.replicate (inputLength - Array.length (toArray suffix) - 1) 0))
  where
  inputLength = Array.length (toArray sorted) + 1

outputKey :: Path -> String
outputKey path = "out." <> pathKey path

outputCell :: Path -> String -> Mark
outputCell path label = (mark path label) { key = outputKey path }

leaf :: Mark -> Array (Tree Mark) -> Tree Mark
leaf current children = mkTree current (List.fromFoldable children)

-- | A seed of the insert: the newcomer, still looking for its place, and the
-- | rest of the sorted list it will be inserted into.
insertSeed :: Path -> List Int -> Mark
insertSeed path rest = (outputCell path (show newcomer)) { role = Seed, value = Just ("into " <> show (toArray rest)) }

-- | A seed that is only the rest of a list, still to be taken apart.
tailSeed :: Path -> List Int -> Mark
tailSeed path rest = (outputCell path "") { role = Seed, value = Just (show (toArray rest)) }

-- | One cell copied into the output from the input suffix it came from, with
-- | the given seed for the rest beneath it.
copied :: Path -> Int -> List Int -> Mark -> Tree Mark -> Tree Mark
copied path element suffix seed tree =
  replaceSubtree (outputKey path)
    (leaf ((outputCell path (show element)) { phase = Active }) [ leaf seed [] ])
    (edit (suffixKey suffix) (_ { phase = Discarded }) tree)

subtreeKeyed :: String -> Tree Mark -> Maybe (Tree Mark)
subtreeKeyed key node
  | (head node).key == key = Just node
  | otherwise = find (const true) (List.mapMaybe (subtreeKeyed key) (tail node))

-- snippet:begin apo-derivation
-- | matryoshka's signature: a coalgebra whose holes are `Either t a`: a
-- | finished `t` to hand over, or a seed `a` to go on with.
stepTheScheme :: forall t f a. Corecursive t f => GCoalgebra (Either t) f a -> a -> t
stepTheScheme = apo

-- | Expand the synonym: `GCoalgebra n f a` is `a -> f (n a)`.
stepExpandTheCoalgebra :: forall t f a. Corecursive t f => (a -> f (Either t a)) -> a -> t
stepExpandTheCoalgebra = stepTheScheme

-- | Choose the structure: `t` is `Mu (ListF Int)`, and it appears in the
-- | coalgebra too, as the finished rest.
stepChooseTheList :: forall f a. Corecursive (Mu (ListF Int)) f => (a -> f (Either (Mu (ListF Int)) a)) -> a -> Mu (ListF Int)
stepChooseTheList = stepExpandTheCoalgebra

-- | The fundep `t -> f` fixes `f` to `ListF Int`; the constraint is discharged.
stepTheFunctorFollows :: forall a. (a -> ListF Int (Either (Mu (ListF Int)) a)) -> a -> Mu (ListF Int)
stepTheFunctorFollows = stepChooseTheList

-- | Choose the seed: what is left of the sorted list, so `a` is the list type too.
stepChooseTheSeed :: (Mu (ListF Int) -> ListF Int (Either (Mu (ListF Int)) (Mu (ListF Int)))) -> Mu (ListF Int) -> Mu (ListF Int)
stepChooseTheSeed = stepTheFunctorFollows

-- | Give it the coalgebra for 5: from a sorted list, a sorted list with 5 in it.
stepApplyTheCoalgebra :: Mu (ListF Int) -> Mu (ListF Int)
stepApplyTheCoalgebra = stepChooseTheSeed (insert newcomer)
-- snippet:end apo-derivation

zoo :: ZooRegister
zoo =
  { panels: Array.catMaybes [ meet, copying, copyingAgain, handOver ]
  , algebra: snippets.apoCoalgebra
  , replay: "Watch it again: the last step doesn't copy " <> show reusedCount <> " cells, it moves them."
  }
  where
  steps = stepFrames trace observed.steps

  meet = Array.head trace <#> \frame ->
    { frame
    , speech: "A sorted list, " <> show (toArray sorted) <> ", and a newcomer, " <> show newcomer <> ". Apo builds a new list with " <> show newcomer <> " in its place."
    }

  copying = Array.index steps 0 >>= told
  copyingAgain = Array.index steps 1 >>= told
  handOver = Array.find isHandOver steps >>= told

  isHandOver (Tuple _ step) = case step.layer of
    Cons _ (Left _) -> true
    _ -> false

  told (Tuple frame step) = case step.layer of
    Cons element (Right _) -> Just
      { frame
      , speech: show element <> " is smaller than " <> show newcomer <> ", so apo copies " <> show element <> " and carries on with the rest."
      }
    Cons element (Left rest) -> Just
      { frame
      , speech: "Next comes " <> show (fromMaybe 0 (Array.head (toArray rest))) <> ", bigger than " <> show element <> ": "
          <> show element <> " goes here, and the rest, " <> show (toArray rest)
          <> ", is handed over whole. Not rebuilt: the very same cells slide across!"
      }
    Nil -> Nothing

  reusedCount = Array.length (Array.filter (\current -> current.phase == Reused && current.label /= "Nil") (maybe' (Array.last trace)))
  maybe' = case _ of
    Just frame -> marks frame
    Nothing -> []

museum :: MuseumRegister
museum =
  { example: "Inserting " <> show newcomer <> " into " <> show (toArray sorted) <> " gives " <> show inserted
  , code: [ snippets.apoCoalgebra, snippets.apoRun ]
  , derivation: derivation creature.scheme snippets.apoDerivation
  , punchline: "Apo is ana that may stop early: a `Left` hands over a structure that is already finished, so the rest is shared, not rebuilt."
  , plateCaption: "Plate V. Above, the sorted list; below, the list apo builds. Copied cells fade from the input; at the last step the tail moves down whole, the same cells it was."
  , notes:
      [ "The output shares its last " <> show (sharedCells trace) <> " cells with the input (`" <> joinWith ", " (sharedLabels trace) <> "` and the final `Nil`): apo built "
          <> show (Array.length observed.steps) <> " cells, where an unfold that copied everything would build " <> show (Array.length inserted + 1) <> "."
      ]
  }
  where
  finalMarks = case Array.last trace of
    Just frame -> marks frame
    Nothing -> []
  sharedCells _ = Array.length (Array.filter (\current -> current.phase == Reused) finalMarks)
  sharedLabels _ = _.label <$> Array.filter (\current -> current.phase == Reused && current.label /= "Nil") finalMarks

exhibit :: Exhibit
exhibit = { creature, trace, style: { orientation: Rightward, values: InDisc, family: Unfolding }, zoo, museum }
