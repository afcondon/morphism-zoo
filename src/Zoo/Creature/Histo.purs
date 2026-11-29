-- | The histomorphism: a fold whose algebra can look back at every result
-- | computed below it, kept in a `Cofree` "memory".
-- |
-- | The example, in both registers: the Fibonacci number of 7, over Peano
-- | naturals. Each step reads the two results beneath it from the memory.
module Zoo.Creature.Histo
  ( creature
  , number
  , fibonacci
  , computed
  , observed
  ) where

import Prelude

import Control.Comonad.Cofree (Cofree, head, tail)
import Matryoshka (GAlgebra, histo)
import Zoo.Functor.Natural (Natural, NaturalF(..), fromInt)
import Zoo.Species (Colour(..), Creature, SchemeModule(..), Side(..), Species(..))
import Zoo.Trace.Observe (FoldStep, Observed, observeHisto)

creature :: Creature
creature =
  { species: Histo
  , scheme: "histo"
  , home: FoldModule
  , title: "The Histomorphism"
  , museumTitle: "Histomorphism"
  , tagline: "Folds with the whole history at hand"
  , colour: Colour "#FFD93D"
  , side: FoldSide
  }

number :: Natural
number = fromInt 7

-- | `head memory` is the result one step down; the memory's own tail holds
-- | the one below that.
fibonacci :: GAlgebra (Cofree NaturalF) NaturalF Int
fibonacci = case _ of
  Zero -> 0
  Successor memory -> case tail memory of
    Zero -> 1
    Successor older -> head memory + head older

computed :: Int
computed = histo fibonacci number

observed :: Observed (FoldStep Int) Int
observed = observeHisto fibonacci number
