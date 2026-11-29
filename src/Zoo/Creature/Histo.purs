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
  , trace
  , exhibit
  , stepTheScheme
  , stepExpandTheAlgebra
  , stepChooseTheNumber
  , stepTheFunctorFollows
  , stepChooseTheCarrier
  , stepApplyTheAlgebra
  ) where

import Prelude

import Control.Comonad.Cofree (Cofree, head, tail)
import Data.Array as Array
import Data.Functor.Mu (Mu)
import Data.String (joinWith)
import Data.Tuple (Tuple(..))
import Matryoshka (class Recursive, GAlgebra, histo)
import Zoo.Functor.Natural (Natural, NaturalF(..), fromInt, toInt)
import Zoo.Creature.Cata as Cata
import Zoo.Generated.Snippets (snippets)
import Zoo.Plate (Family(..), Orientation(..), Values(..))
import Zoo.Register (Exhibit, MuseumRegister, ZooRegister)
import Zoo.Species (Colour(..), Creature, SchemeModule(..), Side(..), Species(..), tenniel)
import Zoo.Story (valuesHeld, declaredName, derivation, stepFrames, valueOf)
import Zoo.Trace.Frame (Memory(..), Frame, activeMarks, foldFrames, marks)
import Zoo.Trace.Observe (FoldStep, Observed, observeHisto)
import Zoo.Trace.Path (Path, child, depth)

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
  , portrait: tenniel "histo" "The Mock Turtle and the Gryphon"
  }

number :: Natural
number = fromInt 7

-- snippet:begin histo-algebra
-- | The memory's `head` is the result one step down; its own tail holds
-- | the one below that.
fibonacci :: GAlgebra (Cofree NaturalF) NaturalF Int
fibonacci = case _ of
  Zero -> 0
  Successor memory -> case tail memory of
    Zero -> 1
    Successor older -> head memory + head older
-- snippet:end histo-algebra

-- snippet:begin histo-run
computed :: Int
computed = histo fibonacci number
-- snippet:end histo-run

observed :: Observed (FoldStep Int) Int
observed = observeHisto fibonacci number

-- | The chain of successors, from 7 down to zero, labelled with the number
-- | each node stands for. The two memories the algebra reads are outlined.
trace :: Array Frame
trace = foldFrames { label: standsFor, value: show, recalled: twoBelow, memory: Keeps } number observed.steps
  where
  standsFor :: Path -> NaturalF Unit -> String
  standsFor path _ = show (toInt number - depth path)

  twoBelow path = [ child path 0, child (child path 0) 0 ]

-- snippet:begin histo-derivation
-- | matryoshka's signature: a `GAlgebra (Cofree f) f a`, whose children come
-- | with the whole memory of results beneath them.
stepTheScheme :: forall t f a. Recursive t f => GAlgebra (Cofree f) f a -> t -> a
stepTheScheme = histo

-- | Expand the synonym: `GAlgebra w f a` is `f (w a) -> a`, here with `w`
-- | the memory, `Cofree f`.
stepExpandTheAlgebra :: forall t f a. Recursive t f => (f (Cofree f a) -> a) -> t -> a
stepExpandTheAlgebra = stepTheScheme

-- | Choose the structure: `t` is `Mu NaturalF`, a Peano natural.
stepChooseTheNumber :: forall f a. Recursive (Mu NaturalF) f => (f (Cofree f a) -> a) -> Mu NaturalF -> a
stepChooseTheNumber = stepExpandTheAlgebra

-- | The fundep `t -> f` fixes `f` to `NaturalF`, in the memory too; the
-- | constraint is discharged.
stepTheFunctorFollows :: forall a. (NaturalF (Cofree NaturalF a) -> a) -> Mu NaturalF -> a
stepTheFunctorFollows = stepChooseTheNumber

-- | Choose the carrier: Fibonacci numbers, so `a` is `Int`.
stepChooseTheCarrier :: (NaturalF (Cofree NaturalF Int) -> Int) -> Mu NaturalF -> Int
stepChooseTheCarrier = stepTheFunctorFollows

-- | Give it the algebra.
stepApplyTheAlgebra :: Mu NaturalF -> Int
stepApplyTheAlgebra = stepChooseTheCarrier fibonacci
-- snippet:end histo-derivation

zoo :: ZooRegister
zoo =
  { panels: Array.catMaybes [ meet, bottom, lookingBack, finally ]
  , algebra: snippets.histoAlgebra
  , replay: "Watch the memory fill: " <> show (Array.length observed.steps) <> " turns of " <> declaredName snippets.histoAlgebra
      <> ", each answer kept for the ones above it."
  }
  where
  steps = stepFrames trace observed.steps

  meet = Array.head trace <#> \frame ->
    { frame
    , speech: "Which Fibonacci number is " <> show (toInt number) <> "? Here is " <> show (toInt number) <> " the Peano way: a chain of successors down to zero."
    }

  bottom = Array.head steps <#> \(Tuple frame step) ->
    { frame, speech: "Histo starts at the bottom: the Fibonacci number of 0 is " <> show step.result <> "." }

  lookingBack = Array.index steps 3 >>= \(Tuple frame _) -> told frame <#> \text ->
    { frame, speech: "Each step looks back into its memory, which keeps every answer so far: " <> text <> "." }

  finally = Array.last steps >>= \(Tuple frame _) -> told frame <#> \text ->
    { frame, speech: "At the top: " <> text <> ". Every answer below was remembered, never worked out twice." }

  told frame = do
    working <- Array.head (activeMarks frame)
    let recalled = Array.filter (\current -> Array.elem "recalled" current.tones) (marks frame)
    pure ("fib " <> working.label <> " = " <> joinWith " + " (valueOf <$> recalled) <> " = " <> valueOf working)

museum :: MuseumRegister
museum =
  { example: "The Fibonacci number of " <> show (toInt number) <> " is " <> show computed
  , code: [ snippets.histoAlgebra, snippets.histoRun ]
  , derivation: derivation creature.scheme snippets.histoDerivation
  , punchline: "Histo is cata with a memory: each child arrives as a Cofree of every result beneath it, so the algebra can look back as far as it likes. Cata is histo looking back no further than one step."
  , plateCaption: "Plate VIII. The memory fills from zero upwards; at each step the two results the algebra reads from it are outlined."
  , notes:
      [ "Cata lets go of each child once its algebra has used it, and ends as `" <> show (valuesHeld Cata.trace)
          <> "` value; histo keeps them all, and ends with `" <> show (valuesHeld trace) <> "` answers in view. That memory is the point."
      , "`" <> show (Array.length observed.steps) <> "` applications of the algebra for the Fibonacci number of `" <> show (toInt number)
          <> "`: one per number, because every earlier answer is in the memory."
      ]
  }

exhibit :: Exhibit
exhibit = { creature, trace, style: { orientation: Rightward, values: BelowDisc, family: Folding }, zoo, museum }
