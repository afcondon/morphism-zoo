-- | The dynamorphism: an unfold followed by a histomorphism. The real
-- | dynamic-programming scheme: the unfold lays out the subproblems, the
-- | fold solves each one by looking back at the ones already solved.
-- |
-- | The example, in both registers: how many ways are there to make 10
-- | from coins of 1, 2 and 5?
module Zoo.Creature.Dyna
  ( creature
  , coins
  , target
  , Ways
  , amounts
  , countWays
  , answer
  , observed
  ) where

import Prelude

import Control.Comonad.Cofree (Cofree, head, tail)
import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe)
import Matryoshka (Coalgebra, GAlgebra, dyna)
import Zoo.Functor.Natural (NaturalF(..))
import Zoo.Species (Colour(..), Creature, SchemeModule(..), Side(..), Species(..))
import Zoo.Trace.Observe (FoldStep, Observed, observeDyna)

creature :: Creature
creature =
  { species: Dyna
  , scheme: "dyna"
  , home: RefoldModule
  , title: "The Dynamorphism"
  , museumTitle: "Dynamorphism"
  , tagline: "Lays out the subproblems, then solves them from memory"
  , colour: Colour "#B565A7"
  , side: Axis
  }

coins :: Array Int
coins = [ 1, 2, 5 ]

target :: Int
target = 10

-- | The solved subproblem for one amount: `ways` at index k counts the ways
-- | to make `amount` from the first k + 1 coins.
type Ways = { amount :: Int, ways :: Array Int }

-- | Lay out the amounts from the target down to zero.
amounts :: Coalgebra NaturalF Int
amounts amount
  | amount <= 0 = Zero
  | otherwise = Successor (amount - 1)

-- | Ways to make this amount from the first k + 1 coins: the ways without
-- | coin k, plus the ways to make what is left after using coin k once,
-- | read back from memory.
countWays :: GAlgebra (Cofree NaturalF) NaturalF Ways
countWays = case _ of
  Zero -> { amount: 0, ways: map (const 1) coins }
  Successor memory ->
    let
      amount = (head memory).amount + 1
      withCoin index coin = case recall (coin - 1) memory of
        Just earlier -> fromMaybe 0 (Array.index earlier.ways index)
        Nothing -> 0
      ways = Array.foldl
        (\counted { index, coin } -> Array.snoc counted (fromMaybe 0 (Array.last counted) + withCoin index coin))
        []
        (Array.mapWithIndex (\index coin -> { index, coin }) coins)
    in
      { amount, ways }

-- | The solution `steps` amounts further down the memory, if there is one.
recall :: Int -> Cofree NaturalF Ways -> Maybe Ways
recall steps memory
  | steps <= 0 = Just (head memory)
  | otherwise = case tail memory of
      Zero -> Nothing
      Successor older -> recall (steps - 1) older

answer :: Int
answer = fromMaybe 0 (Array.last (dyna countWays amounts target).ways)

observed :: Observed (FoldStep Ways) Ways
observed = observeDyna countWays amounts target
