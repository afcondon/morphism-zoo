-- | The anamorphism: unfold a structure from a seed, top down.
-- |
-- | The example, in both registers: count down from 4, giving [4, 3, 2, 1].
module Zoo.Creature.Ana
  ( creature
  , seed
  , countdown
  , counted
  , observed
  , trace
  , exhibit
  , stepTheScheme
  , stepExpandTheCoalgebra
  , stepChooseTheList
  , stepTheFunctorFollows
  , stepChooseTheSeed
  , stepApplyTheCoalgebra
  ) where

import Prelude

import Data.Array as Array
import Data.Functor.Mu (Mu)
import Data.Tuple (Tuple(..))
import Data.Tree (mkTree)
import Data.List as List
import Matryoshka (class Corecursive, Coalgebra, ana)
import Zoo.Functor.List (List, ListF(..), cellLabel, toArray)
import Zoo.Generated.Snippets (snippets)
import Zoo.Plate (Family(..), Orientation(..), Values(..))
import Zoo.Register (Exhibit, MuseumRegister, ZooRegister)
import Zoo.Species (Colour(..), Creature, SchemeModule(..), Side(..), Species(..), tenniel)
import Zoo.Story (declaredName, derivation, listed, stepFrames)
import Zoo.Trace.Frame (Frame, Role(..), mark, marks, replay, unfoldChange)
import Zoo.Trace.Observe (Observed, UnfoldStep, observeAna)
import Zoo.Trace.Path (root)

creature :: Creature
creature =
  { species: Ana
  , scheme: "ana"
  , home: UnfoldModule
  , title: "The Anamorphism"
  , museumTitle: "Anamorphism"
  , tagline: "Unfolds a structure from the top down"
  , colour: Colour "#4D8BF5"
  , side: UnfoldSide
  , portrait: tenniel "ana" "Alice and the Mouse in the pool of tears"
  }

seed :: Int
seed = 4

-- snippet:begin ana-coalgebra
-- | One layer from one seed: a cell, and the seed of the rest.
countdown :: Coalgebra (ListF Int) Int
countdown remaining
  | remaining <= 0 = Nil
  | otherwise = Cons remaining (remaining - 1)
-- snippet:end ana-coalgebra

-- snippet:begin ana-run
counted :: Array Int
counted = toArray (ana countdown seed :: List Int)
-- snippet:end ana-run

observed :: Observed (UnfoldStep (ListF Int) Int Int) (List Int)
observed = observeAna countdown seed

-- | A seed becomes a cell with a smaller seed beside it.
trace :: Array Frame
trace = replay (mkTree ((mark root (show seed)) { role = Seed }) List.Nil) (unfoldChange cellLabel show <$> observed.steps)

-- snippet:begin ana-derivation
-- | matryoshka's signature: any corecursive structure `t` with base functor
-- | `f`, and a coalgebra that grows one layer of `f` from a seed `a`.
stepTheScheme :: forall t f a. Corecursive t f => Coalgebra f a -> a -> t
stepTheScheme = ana

-- | Expand the synonym: a `Coalgebra f a` is a function `a -> f a`.
stepExpandTheCoalgebra :: forall t f a. Corecursive t f => (a -> f a) -> a -> t
stepExpandTheCoalgebra = stepTheScheme

-- | Choose the structure: `t` is `Mu (ListF Int)`, a finite list of numbers.
stepChooseTheList :: forall f a. Corecursive (Mu (ListF Int)) f => (a -> f a) -> a -> Mu (ListF Int)
stepChooseTheList = stepExpandTheCoalgebra

-- | The fundep `t -> f` fixes `f` to `ListF Int`; the constraint is discharged.
stepTheFunctorFollows :: forall a. (a -> ListF Int a) -> a -> Mu (ListF Int)
stepTheFunctorFollows = stepChooseTheList

-- | Choose the seed: a number to count down from, so `a` is `Int`.
stepChooseTheSeed :: (Int -> ListF Int Int) -> Int -> Mu (ListF Int)
stepChooseTheSeed = stepTheFunctorFollows

-- | Give it the coalgebra: from a number, a list.
stepApplyTheCoalgebra :: Int -> Mu (ListF Int)
stepApplyTheCoalgebra = stepChooseTheSeed countdown
-- snippet:end ana-derivation

zoo :: ZooRegister
zoo =
  { panels: Array.catMaybes [ meet, firstStep, growing, finally ]
  , algebra: snippets.anaCoalgebra
  , replay: "Watch it grow again: " <> show (Array.length observed.steps) <> " turns of " <> declaredName snippets.anaCoalgebra <> ", one cell each."
  }
  where
  steps = stepFrames trace observed.steps
  cells frame = _.label <$> Array.filter isCell (marks frame)
  isCell current = current.role == Cell && current.label /= "Nil"

  meet = Array.head trace <#> \frame ->
    { frame, speech: "I'm the seed " <> show seed <> ". Watch me grow into a list!" }

  firstStep = Array.head steps <#> \(Tuple frame step) ->
    { frame
    , speech: "The coalgebra looks at " <> show step.seed <> " and makes a cell, " <> cellOf step <> ", with a new seed for the rest: " <> seedOf step <> "."
    }

  growing = Array.index steps 2 <#> \(Tuple frame _) ->
    { frame, speech: "One cell and one smaller seed each time: " <> listed (cells frame) <> " so far." }

  finally = Array.last steps <#> \(Tuple frame step) ->
    { frame
    , speech: "At " <> show step.seed <> " the coalgebra says Nil, and the list is done: " <> show counted <> "."
    }

  cellOf step = case step.layer of
    Cons element _ -> show element
    Nil -> "Nil"

  seedOf step = case step.layer of
    Cons _ rest -> show rest
    Nil -> "none"

museum :: MuseumRegister
museum =
  { example: "Unfolding " <> show seed <> " into " <> show counted
  , code: [ snippets.anaCoalgebra, snippets.anaRun ]
  , derivation: derivation creature.scheme snippets.anaDerivation
  , punchline: "Ana is cata turned around: where an algebra folds one layer into a value, a coalgebra grows one layer from a seed, and ana says how to keep going."
  , plateCaption: "Plate IV. The unfold, one application of the coalgebra per frame. Each seed (dashed) becomes a cell and leaves a smaller seed beside it."
  , notes: []
  }

exhibit :: Exhibit
exhibit = { creature, trace, style: { orientation: Rightward, values: InDisc, family: Unfolding }, zoo, museum }
