-- | The catamorphism: fold a structure from the leaves up.
-- |
-- | The example, in both registers: evaluate (2 × 3) + (10 − 2).
module Zoo.Creature.Cata
  ( creature
  , expression
  , evaluate
  , evaluated
  , observed
  , trace
  , zoo
  , museum
  , stepTheScheme
  , stepExpandTheAlgebra
  , stepChooseTheTree
  , stepTheFunctorFollows
  , stepChooseTheCarrier
  , stepApplyTheAlgebra
  ) where

import Prelude hiding (add)

import Data.Array as Array
import Data.Functor.Mu (Mu)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String (joinWith)
import Matryoshka (class Recursive, Algebra, cata)
import Zoo.Functor.Expression (Expression, ExpressionF(..), add, layerLabel, literal, multiply, subtract, written)
import Zoo.Generated.Snippets (snippets)
import Zoo.Register (MuseumRegister, Panel, ZooRegister, DerivationStep)
import Zoo.Species (Colour(..), Creature, SchemeModule(..), Side(..), Species(..))
import Zoo.Trace.Frame (Frame, Mark, Phase(..), childrenOf, firstFrameWhere, foldFrames, isLeaf, lastFrame, marks)
import Zoo.Trace.Observe (FoldStep, Observed, observeCata)
import Zoo.Trace.Path (Path, root)

creature :: Creature
creature =
  { species: Cata
  , scheme: "cata"
  , home: FoldModule
  , title: "The Catamorphism"
  , museumTitle: "Catamorphism"
  , tagline: "Folds a structure from the bottom up"
  , colour: Colour "#FF6B35"
  , side: FoldSide
  }

-- snippet:begin cata-example
-- | The expression (2 × 3) + (10 − 2), built one layer at a time.
expression :: Expression
expression = add (multiply (literal 2) (literal 3)) (subtract (literal 10) (literal 2))
-- snippet:end cata-example

-- snippet:begin cata-algebra
-- | One layer at a time: the children arrive already evaluated.
evaluate :: Algebra ExpressionF Int
evaluate = case _ of
  Literal number -> number
  Add left right -> left + right
  Multiply left right -> left * right
  Subtract left right -> left - right
-- snippet:end cata-algebra

-- snippet:begin cata-run
evaluated :: Int
evaluated = cata evaluate expression
-- snippet:end cata-run

observed :: Observed (FoldStep Int) Int
observed = observeCata evaluate expression

-- | One frame before the fold, and one after each application of `evaluate`.
trace :: Array Frame
trace = foldFrames layerLabel show expression observed.steps

-- -----------------------------------------------------------------------------
-- The derivation. Each step is a binding whose type is that step's
-- signature, and whose body is the step before it: the compiler checks that
-- every step is an instance of the one above, all the way up to
-- matryoshka's own `cata`.

-- snippet:begin cata-derivation
-- | matryoshka's signature. Any recursive structure `t` whose base functor
-- | is `f`, and an algebra that folds one layer of `f` into an `a`.
stepTheScheme :: forall t f a. Recursive t f => Algebra f a -> t -> a
stepTheScheme = cata

-- | Expand the synonym: an `Algebra f a` is just a function `f a -> a`.
stepExpandTheAlgebra :: forall t f a. Recursive t f => (f a -> a) -> t -> a
stepExpandTheAlgebra = stepTheScheme

-- | Choose the structure: `t` is `Mu ExpressionF`, the least fixed point of
-- | one layer of expression, i.e. a finite expression tree.
stepChooseTheTree :: forall f a. Recursive (Mu ExpressionF) f => (f a -> a) -> Mu ExpressionF -> a
stepChooseTheTree = stepExpandTheAlgebra

-- | The class's functional dependency, `t -> f`, says the structure decides
-- | its functor: the instance `Recursive (Mu f) f` fixes `f` to `ExpressionF`,
-- | and the constraint is discharged.
stepTheFunctorFollows :: forall a. (ExpressionF a -> a) -> Mu ExpressionF -> a
stepTheFunctorFollows = stepChooseTheTree

-- | Choose the carrier: we fold to numbers, so `a` is `Int`.
stepChooseTheCarrier :: (ExpressionF Int -> Int) -> Mu ExpressionF -> Int
stepChooseTheCarrier = stepTheFunctorFollows

-- | Give it the algebra. What is left is a function from trees to numbers.
stepApplyTheAlgebra :: Mu ExpressionF -> Int
stepApplyTheAlgebra = stepChooseTheCarrier evaluate
-- snippet:end cata-derivation

-- -----------------------------------------------------------------------------
-- The Zoo register

-- | The algebra's name, as declared in its snippet.
algebraName :: String
algebraName = maybe "" _.name (Array.head snippets.cataAlgebra.declarations)

zoo :: ZooRegister
zoo =
  { panels: Array.catMaybes [ meetTheTree, firstOperator, otherBranch, finally ]
  , algebra: snippets.cataAlgebra
  , replay: "Watch it again, one step at a time: "
      <> show (Array.length observed.steps)
      <> " turns of " <> algebraName
      <> ", one for each node of the tree."
  }
  where
  meetTheTree :: Maybe Panel
  meetTheTree = Array.head trace <#> \frame ->
    { frame, speech: "Meet our expression tree! It computes " <> written expression <> "." }

  -- The first time the algebra works on an operator rather than a number.
  firstOperator :: Maybe Panel
  firstOperator = do
    frame <- firstFrameWhere (operatorActive (const true)) trace
    working <- active frame
    pure
      { frame
      , speech: "Cata walks down to the leaves first. "
          <> listed (valueOf <$> childrenOf working.path frame)
          <> " are already numbers, so "
          <> sum frame working
          <> "!"
      }

  -- The next operator below the root.
  otherBranch :: Maybe Panel
  otherBranch = do
    first <- firstOperator
    frame <- firstFrameWhere (\candidate -> candidate.step > first.frame.step && operatorActive (_ /= root) candidate) trace
    working <- active frame
    pure { frame, speech: "Then the other branch: " <> sum frame working <> "." }

  finally :: Maybe Panel
  finally = do
    frame <- lastFrame trace
    top <- Array.find (\mark -> mark.path == root) (marks frame)
    pure { frame, speech: "Finally: " <> sum frame top <> "! We folded the whole tree into one value!" }

  active :: Frame -> Maybe Mark
  active frame = Array.find (\mark -> mark.phase == Active) (marks frame)

  operatorActive :: (Path -> Boolean) -> Frame -> Boolean
  operatorActive wanted frame = case active frame of
    Just mark -> not (isLeaf mark frame) && wanted mark.path
    Nothing -> false

  -- "2 × 3 = 6": a node's operator between its children's values, and its own.
  sum :: Frame -> Mark -> String
  sum frame mark =
    joinWith (" " <> mark.label <> " ") (valueOf <$> childrenOf mark.path frame) <> " = " <> valueOf mark

  valueOf :: Mark -> String
  valueOf mark = fromMaybe mark.label mark.value

  listed :: Array String -> String
  listed items = case Array.unsnoc items of
    Just { init, last } | not (Array.null init) -> joinWith ", " init <> " and " <> last
    _ -> joinWith "" items

-- -----------------------------------------------------------------------------
-- The Museum register

museum :: MuseumRegister
museum =
  { example: "Evaluating " <> written expression <> " = " <> show evaluated
  , code: [ snippets.cataExample, snippets.cataAlgebra, snippets.cataRun ]
  , derivation: derivationSteps
  , punchline: "Separation of concerns: the algebra says what to do with one layer; cata says how to walk the tree."
  , plateCaption: "Plate I. The fold, one application of the algebra per frame. Values rise from the leaves to the root."
  }
  where
  derivationSteps :: Array DerivationStep
  derivationSteps = snippets.cataDerivation.declarations <#> \declaration ->
    { signature: declaration.signature
    , annotation: declaration.documentation
    , shownAs: maybe creature.scheme (const (creature.scheme <> " " <> algebraName)) (finalStep declaration.name)
    }

  finalStep :: String -> Maybe String
  finalStep name = case Array.last snippets.cataDerivation.declarations of
    Just last | last.name == name -> Just name
    _ -> Nothing
