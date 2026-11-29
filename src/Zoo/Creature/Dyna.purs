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
  , trace
  , exhibit
  , stepTheScheme
  , stepExpandTheSynonyms
  , stepChooseTheFunctor
  , stepChooseTheSeed
  , stepChooseTheCarrier
  , stepSupplyTheAlgebra
  , stepSupplyTheCoalgebra
  ) where

import Prelude

import Control.Comonad.Cofree (Cofree, head, tail)
import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Tuple (Tuple(..))
import Matryoshka (Coalgebra, GAlgebra, ana, dyna)
import Zoo.Creature.Cata as Cata
import Zoo.Generated.Snippets (snippets)
import Zoo.Plate (Family(..), Orientation(..), Values(..))
import Zoo.Register (Exhibit, MuseumRegister, ZooRegister)
import Zoo.Story (valuesHeld, declaredName, derivation, listed, stepFrames, valueOf)
import Zoo.Trace.Frame (Memory(..), Frame, activeMarks, foldFrames, marks)
import Zoo.Trace.Path (Path(..), depth)
import Zoo.Functor.Natural (Natural, NaturalF(..))
import Zoo.Species (Colour(..), Creature, SchemeModule(..), Side(..), Species(..), tenniel)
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
  , portrait: tenniel "dyna" "The Mad Tea-Party"
  }

coins :: Array Int
coins = [ 1, 2, 5 ]

target :: Int
target = 10

-- | The solved subproblem for one amount: `ways` at index k counts the ways
-- | to make `amount` from the first k + 1 coins.
type Ways = { amount :: Int, ways :: Array Int }

-- snippet:begin dyna-coalgebra
-- | Lay out the amounts from the target down to zero.
amounts :: Coalgebra NaturalF Int
amounts amount
  | amount <= 0 = Zero
  | otherwise = Successor (amount - 1)
-- snippet:end dyna-coalgebra

-- snippet:begin dyna-algebra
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
-- snippet:end dyna-algebra

-- snippet:begin dyna-run
answer :: Int
answer = fromMaybe 0 (Array.last (dyna countWays amounts target).ways)
-- snippet:end dyna-run

observed :: Observed (FoldStep Ways) Ways
observed = observeDyna countWays amounts target

-- | The amounts, from the target down to zero, as the coalgebra lays them
-- | out; each step solves one, and the amounts it reads from memory (one
-- | coin's worth below, for each coin) are outlined.
trace :: Array Frame
trace = foldFrames { label: amountAt, value: \ways -> show (fromMaybe 0 (Array.last ways.ways)), recalled, memory: Keeps } laidOut observed.steps
  where
  -- The layers the coalgebra lays out, as one structure, to draw them.
  laidOut :: Natural
  laidOut = ana amounts target

  amountAt :: Path -> NaturalF Unit -> String
  amountAt path _ = show (target - depth path)

  recalled path = (\coin -> Path (Array.replicate (depth path + coin) 0)) <$> coins

-- snippet:begin dyna-derivation
-- | matryoshka's signature. Like hylo's, it has no `t`: the subproblems are
-- | laid out and solved one layer at a time.
stepTheScheme :: forall f a b. Functor f => GAlgebra (Cofree f) f b -> Coalgebra f a -> a -> b
stepTheScheme = dyna

-- | Expand both synonyms: the algebra's children come with a `Cofree` memory.
stepExpandTheSynonyms :: forall f a b. Functor f => (f (Cofree f b) -> b) -> (a -> f a) -> a -> b
stepExpandTheSynonyms = stepTheScheme

-- | Choose the functor: `NaturalF`, one amount after another. Its instance
-- | discharges the constraint.
stepChooseTheFunctor :: forall a b. (NaturalF (Cofree NaturalF b) -> b) -> (a -> NaturalF a) -> a -> b
stepChooseTheFunctor = stepExpandTheSynonyms

-- | The seed is the amount to make: `a` is `Int`.
stepChooseTheSeed :: forall b. (NaturalF (Cofree NaturalF b) -> b) -> (Int -> NaturalF Int) -> Int -> b
stepChooseTheSeed = stepChooseTheFunctor

-- | Each subproblem's answer is a `Ways`.
stepChooseTheCarrier :: (NaturalF (Cofree NaturalF Ways) -> Ways) -> (Int -> NaturalF Int) -> Int -> Ways
stepChooseTheCarrier = stepChooseTheSeed

-- | Supply the algebra, `countWays`.
stepSupplyTheAlgebra :: (Int -> NaturalF Int) -> Int -> Ways
stepSupplyTheAlgebra = stepChooseTheCarrier countWays

-- | Supply the coalgebra, `amounts`.
stepSupplyTheCoalgebra :: Int -> Ways
stepSupplyTheCoalgebra = stepSupplyTheAlgebra amounts
-- snippet:end dyna-derivation

zoo :: ZooRegister
zoo =
  { panels: Array.catMaybes [ meet, bottom, lookingBack, finally ]
  , algebra: snippets.dynaAlgebra
  , replay: "Watch the table fill: " <> show (Array.length observed.steps) <> " turns of " <> declaredName snippets.dynaAlgebra
      <> ", one per amount, each reading the ones it needs from memory."
  }
  where
  steps = stepFrames trace observed.steps

  meet = Array.head trace <#> \frame ->
    { frame
    , speech: "How many ways are there to make " <> show target <> " from coins of " <> listed (show <$> coins)
        <> "? First lay out every amount on the way: " <> show target <> " down to 0."
    }

  bottom = Array.head steps <#> \(Tuple frame step) ->
    { frame, speech: "Start at 0: there is " <> show (fromMaybe 0 (Array.last step.result.ways)) <> " way to make it (no coins at all)." }

  lookingBack = Array.find (\(Tuple _ step) -> step.result.amount == fromMaybe 0 (Array.last coins)) steps >>= \(Tuple frame _) -> told frame <#> \text ->
    { frame, speech: text }

  finally = Array.last steps >>= \(Tuple frame _) -> told frame <#> \text ->
    { frame, speech: text <> " Each amount was solved once." }

  told frame = do
    working <- Array.head (activeMarks frame)
    let reached = Array.filter (\current -> Array.elem "recalled" current.tones) (marks frame)
    pure
      ( "To make " <> working.label <> ", dyna reads back the amounts " <> listed (_.label <$> reached)
          <> " from its memory: " <> valueOf working <> " ways."
      )

museum :: MuseumRegister
museum =
  { example: "Ways to make " <> show target <> " from " <> listed (show <$> coins) <> ": " <> show answer
  , code: [ snippets.dynaCoalgebra, snippets.dynaAlgebra, snippets.dynaRun ]
  , derivation: derivation creature.scheme snippets.dynaDerivation
  , punchline: "Dyna is histo after ana: the coalgebra lays out the subproblems, and the algebra solves each with every smaller answer at hand. That is dynamic programming."
  , plateCaption: "Plate XI. The amounts from 10 down to 0; each is solved in turn, reading back one coin's worth below for each coin (outlined)."
  , notes:
      [ "Cata lets go of each child once its algebra has used it, and ends as `" <> show (valuesHeld Cata.trace)
          <> "` value; dyna keeps them all, and ends with `" <> show (valuesHeld trace) <> "` solved amounts in view. That memory is the point."
      , "`" <> show (Array.length observed.steps) <> "` applications of the algebra, one per amount from `" <> show target
          <> "` down to `0`. The steps of the coalgebra are not in the trace: dyna has no monadic variant, and a widened carrier only sees the algebra (GAPS.md)."
      ]
  }

exhibit :: Exhibit
exhibit = { creature, trace, style: { orientation: Rightward, values: BelowDisc, family: Folding }, zoo, museum }
