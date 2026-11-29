-- | The zygomorphism: a fold helped by a second fold running alongside it,
-- | whose result at each child the main algebra can read.
-- |
-- | The example, in both registers: print (2 × 3) + ((10 − 2) × 0), leaving
-- | out every part that comes to zero. The printer's carrier is `String`, so
-- | it cannot tell what a part comes to; the helper fold, cata's own
-- | `evaluate`, works that out alongside it.
module Zoo.Creature.Zygo
  ( creature
  , expression
  , printNonZero
  , printed
  , observed
  , trace
  , exhibit
  , stepTheScheme
  , stepExpandTheAlgebras
  , stepChooseTheTree
  , stepTheFunctorFollows
  , stepChooseTheHelperCarrier
  , stepChooseTheCarrier
  , stepSupplyTheHelper
  , stepSupplyTheAlgebra
  ) where

import Prelude hiding (add)

import Data.Array as Array
import Data.Functor.Mu (Mu)
import Data.Maybe (Maybe(..), maybe)
import Data.String (Pattern(..), contains, joinWith)
import Data.Tuple (Tuple(..))
import Matryoshka (class Recursive, Algebra, GAlgebra, cata, zygo)
import Zoo.Creature.Cata (evaluate)
import Zoo.Functor.Expression (Expression, ExpressionF(..), add, layerLabel, literal, multiply, subtract, written)
import Zoo.Generated.Snippets (snippets)
import Zoo.Plate (Family(..), Orientation(..), Values(..))
import Zoo.Register (Exhibit, MuseumRegister, ZooRegister)
import Zoo.Species (Colour(..), Creature, SchemeModule(..), Side(..), Species(..), tenniel)
import Zoo.Story (declaredName, derivation, listed, previous, stepFrames)
import Zoo.Trace.Frame (Frame, Phase(..), childrenOf, consume, editPath, lastFrame, replay, structureOf)
import Zoo.Trace.Observe (Observed, ZygoStep, observeZygo)
import Zoo.Trace.Path (root, subtreeAt)

creature :: Creature
creature =
  { species: Zygo
  , scheme: "zygo"
  , home: FoldModule
  , title: "The Zygomorphism"
  , museumTitle: "Zygomorphism"
  , tagline: "A fold with a helper fold beside it"
  , colour: Colour "#2ECC71"
  , side: FoldSide
  , portrait: tenniel "zygo" "Alice at croquet, with the flamingo and the hedgehog"
  }

-- snippet:begin zygo-example
-- | The expression (2 × 3) + ((10 − 2) × 0): its right half comes to zero.
expression :: Expression
expression =
  add
    (multiply (literal 2) (literal 3))
    (multiply (subtract (literal 10) (literal 2)) (literal 0))
-- snippet:end zygo-example

-- snippet:begin zygo-algebra
-- | Each child arrives with what the helper fold (`evaluate`) made of it,
-- | and what this fold printed. A part that comes to zero is left out.
printNonZero :: GAlgebra (Tuple Int) ExpressionF String
printNonZero = case _ of
  Literal number -> show number
  Add (Tuple 0 _) (Tuple 0 _) -> "0"
  Add (Tuple 0 _) (Tuple _ right) -> right
  Add (Tuple _ left) (Tuple 0 _) -> left
  Add (Tuple _ left) (Tuple _ right) -> operand left <> " + " <> operand right
  Subtract (Tuple _ left) (Tuple 0 _) -> left
  Subtract (Tuple _ left) (Tuple _ right) -> operand left <> " − " <> operand right
  Multiply (Tuple 0 _) _ -> "0"
  Multiply _ (Tuple 0 _) -> "0"
  Multiply (Tuple _ left) (Tuple _ right) -> operand left <> " × " <> operand right
  where
  operand text
    | contains (Pattern " ") text = "(" <> text <> ")"
    | otherwise = text
-- snippet:end zygo-algebra

-- snippet:begin zygo-run
printed :: String
printed = zygo evaluate printNonZero expression
-- snippet:end zygo-run

observed :: Observed (ZygoStep Int String) String
observed = observeZygo evaluate printNonZero expression

-- | Each step prints one node; the helper values it was shown appear as
-- | notes on its children.
trace :: Array Frame
trace = replay (structureOf (const layerLabel) expression) (change <$> observed.steps)
  where
  -- The children are consumed; the helper's values for them are carried up
  -- with the result, as a note on the node that used them.
  change step tree =
    consume step.path
      (editPath step.path (_ { phase = Active, value = Just step.result, note = carried step.helpers }) tree)

  carried = case _ of
    [] -> Nothing
    helpers -> Just ("helper: " <> joinWith ", " (show <$> helpers))

-- snippet:begin zygo-derivation
-- | matryoshka's signature: a helper `Algebra f b`, and a main algebra whose
-- | children come paired with the helper's result.
stepTheScheme :: forall t f a b. Recursive t f => Algebra f b -> GAlgebra (Tuple b) f a -> t -> a
stepTheScheme = zygo

-- | Expand both synonyms.
stepExpandTheAlgebras :: forall t f a b. Recursive t f => (f b -> b) -> (f (Tuple b a) -> a) -> t -> a
stepExpandTheAlgebras = stepTheScheme

-- | Choose the structure: `t` is `Mu ExpressionF`.
stepChooseTheTree :: forall f a b. Recursive (Mu ExpressionF) f => (f b -> b) -> (f (Tuple b a) -> a) -> Mu ExpressionF -> a
stepChooseTheTree = stepExpandTheAlgebras

-- | The fundep `t -> f` fixes `f` to `ExpressionF`; the constraint is discharged.
stepTheFunctorFollows :: forall a b. (ExpressionF b -> b) -> (ExpressionF (Tuple b a) -> a) -> Mu ExpressionF -> a
stepTheFunctorFollows = stepChooseTheTree

-- | The helper evaluates, so its carrier `b` is `Int`.
stepChooseTheHelperCarrier :: forall a. (ExpressionF Int -> Int) -> (ExpressionF (Tuple Int a) -> a) -> Mu ExpressionF -> a
stepChooseTheHelperCarrier = stepTheFunctorFollows

-- | The main fold prints, so `a` is `String`.
stepChooseTheCarrier :: (ExpressionF Int -> Int) -> (ExpressionF (Tuple Int String) -> String) -> Mu ExpressionF -> String
stepChooseTheCarrier = stepChooseTheHelperCarrier

-- | Supply the helper: cata's own `evaluate`.
stepSupplyTheHelper :: (ExpressionF (Tuple Int String) -> String) -> Mu ExpressionF -> String
stepSupplyTheHelper = stepChooseTheCarrier evaluate

-- | Supply the main algebra: a printer from trees.
stepSupplyTheAlgebra :: Mu ExpressionF -> String
stepSupplyTheAlgebra = stepSupplyTheHelper printNonZero
-- snippet:end zygo-derivation

zoo :: ZooRegister
zoo =
  { panels: Array.catMaybes [ meet, firstOperator, zeroFound, finally ]
  , algebra: snippets.zygoAlgebra
  , replay: "Watch it again: " <> show (Array.length observed.steps) <> " turns of " <> declaredName snippets.zygoAlgebra
      <> ", each told by the helper what its children come to."
  }
  where
  steps = stepFrames trace observed.steps

  meet = Array.head trace <#> \frame ->
    { frame
    , speech: "This tree computes " <> written expression <> ". Zygo prints it, leaving out every part that comes to zero."
    }

  firstOperator = do
    { frame, step } <- framed (\step -> not (Array.null step.helpers))
    pure
      { frame
      , speech: "A string can't say what it comes to, so a helper fold works it out alongside: "
          <> helped frame step <> ". Nothing is zero, so this prints as " <> step.result <> "."
      }

  zeroFound = do
    { frame, step } <- framed (\step -> Array.elem 0 step.helpers && step.path /= root)
    pure
      { frame
      , speech: "Here the helper says " <> helped frame step <> ". Anything times zero is zero, so this part prints as " <> step.result <> "."
      }

  finally = do
    frame <- lastFrame trace
    { step } <- framed (\step -> step.path == root)
    pure
      { frame
      , speech: "At the top the helper says " <> helped frame step <> ", so the zero part is left out. What's left: "
          <> step.result <> ", which is still " <> show (cata evaluate expression) <> "."
      }

  framed wanted = Array.find (\(Tuple _ step) -> wanted step) steps <#> \(Tuple frame step) -> { frame, step }

  -- "2 is 2 and 3 is 3": each child's printed text, with the helper's value.
  helped frame step =
    listed
      ( Array.zipWith
          (\current helper -> sourceOf current <> " comes to " <> show helper)
          (childrenOf step.path (previous trace frame))
          step.helpers
      )

  -- A subtree is named by its source expression, never by what the main
  -- fold printed for it.
  sourceOf current = maybe current.label written (subtreeAt current.path expression)

museum :: MuseumRegister
museum =
  { example: "Printing " <> written expression <> " without its zero parts: " <> printed
  , code: [ snippets.zygoExample, snippets.zygoAlgebra, snippets.zygoRun ]
  , derivation: derivation creature.scheme snippets.zygoDerivation
  , punchline: "Zygo is a fold whose algebra may consult a second, simpler fold over the same structure, run in the same pass. Para is the special case whose helper rebuilds the original."
  , plateCaption: "Plate III. The printer folds up the tree; the helper's value for each child appears beside it as the printer reaches its parent."
  , notes: []
  }

exhibit :: Exhibit
exhibit = { creature, trace, style: { orientation: Downward, values: InDisc, family: Folding }, zoo, museum }
