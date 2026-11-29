-- | The futumorphism: an unfold whose coalgebra may emit several layers
-- | at once, built as a `Free` structure, before naming the next seed.
-- |
-- | The example, in both registers: run-length decode 3 a's and 2 b's into
-- | "aaabb". One seed, one whole run of letters.
module Zoo.Creature.Futu
  ( creature
  , Run
  , runs
  , decode
  , decoded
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

import Control.Monad.Free (Free, resume, wrap)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Functor.Mu (Mu)
import Data.List as List
import Data.Maybe (Maybe(..))
import Data.String (joinWith)
import Data.String.CodeUnits (fromCharArray, singleton)
import Data.Tree (Tree, mkTree)
import Data.Tuple (Tuple(..))
import Matryoshka (class Corecursive, GCoalgebra, futu)
import Zoo.Functor.List (List, ListF(..), toArray)
import Zoo.Generated.Snippets (snippets)
import Zoo.Plate (Family(..), Orientation(..), Values(..))
import Zoo.Register (Exhibit, MuseumRegister, ZooRegister)
import Zoo.Species (Colour(..), Creature, SchemeModule(..), Side(..), Species(..), tenniel)
import Zoo.Story (declaredName, derivation, stepFrames)
import Zoo.Trace.Frame (Frame, Mark, Phase(..), Role(..), activeMarks, mark, replaceSubtree, replay)
import Zoo.Trace.Observe (Observed, UnfoldStep, observeFutu)
import Zoo.Trace.Path (Path, child, pathKey, root)

creature :: Creature
creature =
  { species: Futu
  , scheme: "futu"
  , home: UnfoldModule
  , title: "The Futumorphism"
  , museumTitle: "Futumorphism"
  , tagline: "Unfolds several layers at once"
  , colour: Colour "#E07A5F"
  , side: UnfoldSide
  , portrait: tenniel "futu" "The Sheep knitting in the shop"
  }

type Run = { count :: Int, letter :: Char }

runs :: Array Run
runs = [ { count: 3, letter: 'a' }, { count: 2, letter: 'b' } ]

-- snippet:begin futu-coalgebra
-- | The first letter of a run is the layer; the rest of the run is emitted
-- | now, as `Free` layers, and only then is the next seed (`pure rest`)
-- | named. Empty runs are skipped, so every seed makes progress and the
-- | result is finite.
decode :: GCoalgebra (Free (ListF Char)) (ListF Char) (Array Run)
decode remaining = case Array.uncons (Array.dropWhile (\run -> run.count <= 0) remaining) of
  Nothing -> Nil
  Just { head: run, tail: rest } -> Cons run.letter (repeated (run.count - 1) run.letter (pure rest))
  where
  repeated count letter after =
    Array.foldr (\_ inner -> wrap (Cons letter inner)) after (Array.replicate count unit)
-- snippet:end futu-coalgebra

-- snippet:begin futu-run
decoded :: String
decoded = fromCharArray (toArray (futu decode runs))
-- snippet:end futu-run

observed :: Observed (UnfoldStep (ListF Char) (Array Run) (Free (ListF Char) (Array Run))) (List Char)
observed = observeFutu decode runs

-- | A seed's label: "3a 2b", or "∅" when nothing is left.
encoded :: Array Run -> String
encoded remaining = case Array.filter (\run -> run.count > 0) remaining of
  [] -> "∅"
  left -> joinWith " " ((\run -> show run.count <> singleton run.letter) <$> left)

-- | Each step turns one seed into every cell it emitted, all at once, with
-- | the next seed after them.
trace :: Array Frame
trace = replay (seedAt root runs) (change <$> observed.steps)
  where
  change step = replaceSubtree (pathKey step.path) (cellAt step.path step.layer)

  cellAt :: Path -> ListF Char (Free (ListF Char) (Array Run)) -> Tree Mark
  cellAt path = case _ of
    Nil -> mkTree ((mark path "Nil") { phase = Active }) List.Nil
    Cons letter emitted -> mkTree ((mark path (singleton letter)) { phase = Active }) (List.singleton (unfolded (child path 0) emitted))

  unfolded :: Path -> Free (ListF Char) (Array Run) -> Tree Mark
  unfolded path emitted = case resume emitted of
    Right next -> seedAt path next
    Left layer -> cellAt path layer

  seedAt path remaining = mkTree ((mark path (encoded remaining)) { role = Seed }) List.Nil

-- snippet:begin futu-derivation
-- | matryoshka's signature: a coalgebra whose holes are `Free f a`: any
-- | number of finished layers of `f`, with seeds at their tips.
stepTheScheme :: forall t f a. Corecursive t f => GCoalgebra (Free f) f a -> a -> t
stepTheScheme = futu

-- | Expand the synonym: `GCoalgebra n f a` is `a -> f (n a)`.
stepExpandTheCoalgebra :: forall t f a. Corecursive t f => (a -> f (Free f a)) -> a -> t
stepExpandTheCoalgebra = stepTheScheme

-- | Choose the structure: `t` is `Mu (ListF Char)`, a finite string of letters.
stepChooseTheList :: forall f a. Corecursive (Mu (ListF Char)) f => (a -> f (Free f a)) -> a -> Mu (ListF Char)
stepChooseTheList = stepExpandTheCoalgebra

-- | The fundep `t -> f` fixes `f` to `ListF Char`; the constraint is discharged.
stepTheFunctorFollows :: forall a. (a -> ListF Char (Free (ListF Char) a)) -> a -> Mu (ListF Char)
stepTheFunctorFollows = stepChooseTheList

-- | Choose the seed: the runs still to decode, so `a` is `Array Run`.
stepChooseTheSeed :: (Array Run -> ListF Char (Free (ListF Char) (Array Run))) -> Array Run -> Mu (ListF Char)
stepChooseTheSeed = stepTheFunctorFollows

-- | Give it the coalgebra: from runs, a string.
stepApplyTheCoalgebra :: Array Run -> Mu (ListF Char)
stepApplyTheCoalgebra = stepChooseTheSeed decode
-- snippet:end futu-derivation

zoo :: ZooRegister
zoo =
  { panels: Array.take 4 (Array.cons meet (Array.catMaybes (told <$> stepFrames trace observed.steps)))
  , algebra: snippets.futuCoalgebra
  , replay: "Watch it again: " <> show (Array.length observed.steps) <> " turns of " <> declaredName snippets.futuCoalgebra
      <> " make " <> show (Array.length (toArray observed.result) + 1) <> " cells."
  }
  where
  meet =
    { frame: { step: 0, structure: seedTree }
    , speech: "The seed says: " <> encoded runs <> ". Futu decodes it into letters."
    }
  seedTree = case Array.head trace of
    Just frame -> frame.structure
    Nothing -> mkTree (mark root "") List.Nil

  told (Tuple frame step) =
    let
      emitted = Array.filter (\current -> current.role == Cell && current.label /= "Nil") (activeMarks frame)
      letters = joinWith " " (_.label <$> emitted)
    in
      Just
        { frame
        , speech: case Array.length emitted of
            0 -> "The seed is empty: Nil, and the word is done: " <> decoded <> "."
            1 -> "One look at the seed " <> encoded step.seed <> ", one letter: " <> letters <> "."
            count -> "One look at the seed " <> encoded step.seed <> ", " <> show count <> " letters out at once: " <> letters
              <> ". Only then does futu name the next seed."
        }

museum :: MuseumRegister
museum =
  { example: "Decoding " <> encoded runs <> " gives " <> decoded
  , code: [ snippets.futuCoalgebra, snippets.futuRun ]
  , derivation: derivation creature.scheme snippets.futuDerivation
  , punchline: "Futu is ana whose coalgebra can see the future: it may lay down several layers in one go, as a Free structure, before saying where to carry on."
  , plateCaption: "Plate VI. Each frame is one application of the coalgebra; every cell it emitted lights at once."
  , notes:
      [ "Here `" <> show (Array.length observed.steps) <> "` applications of the coalgebra made `"
          <> show (Array.length (toArray observed.result) + 1) <> "` cells (the letters and `Nil`)."
      ]
  }

exhibit :: Exhibit
exhibit = { creature, trace, style: { orientation: Rightward, values: InDisc, family: Unfolding }, zoo, museum }
