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
  ) where

import Prelude

import Control.Monad.Free (Free, wrap)
import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits (fromCharArray)
import Matryoshka (GCoalgebra, futu)
import Zoo.Functor.List (List, ListF(..), toArray)
import Zoo.Species (Colour(..), Creature, SchemeModule(..), Side(..), Species(..))
import Zoo.Trace.Observe (Observed, UnfoldStep, observeFutu)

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
  }

type Run = { count :: Int, letter :: Char }

runs :: Array Run
runs = [ { count: 3, letter: 'a' }, { count: 2, letter: 'b' } ]

-- | The first letter of a run is the layer; the rest of the run is emitted
-- | now, as `Free` layers, and only then is the next seed (`pure rest`) named.
-- | Empty runs are skipped, so every seed makes progress and the result is
-- | finite.
decode :: GCoalgebra (Free (ListF Char)) (ListF Char) (Array Run)
decode remaining = case Array.uncons (Array.dropWhile (\run -> run.count <= 0) remaining) of
  Nothing -> Nil
  Just { head: run, tail: rest } -> Cons run.letter (repeated (run.count - 1) run.letter (pure rest))
  where
  repeated count letter after =
    Array.foldr (\_ inner -> wrap (Cons letter inner)) after (Array.replicate count unit)

decoded :: String
decoded = fromCharArray (toArray (futu decode runs))

observed :: Observed (UnfoldStep (ListF Char) (Array Run) (Free (ListF Char) (Array Run))) (List Char)
observed = observeFutu decode runs
