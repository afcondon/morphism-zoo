-- | The paramorphism: a fold whose algebra also sees each child as it was.
-- |
-- | The example, in both registers: print the cata creature's expression,
-- | (2 × 3) + (10 − 2), with only the parentheses it needs. Whether a child
-- | needs them depends on the child's own operator, which the algebra reads
-- | off the original child: something a catamorphism's algebra never sees.
module Zoo.Creature.Para
  ( creature
  , Precedence(..)
  , precedenceOf
  , print
  , printed
  , observed
  , trace
  , exhibit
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
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), contains)
import Data.String as String
import Data.Tuple (Tuple(..))
import Matryoshka (class Recursive, GAlgebra, para, project)
import Zoo.Creature.Cata (expression)
import Zoo.Functor.Expression (Expression, ExpressionF(..), kindName, layerLabel, written)
import Zoo.Generated.Snippets (snippets)
import Zoo.Plate (Family(..), Orientation(..), Values(..))
import Zoo.Register (Exhibit, MuseumRegister, ZooRegister)
import Zoo.Species (Colour(..), Creature, Portrait(..), SchemeModule(..), Side(..), Species(..))
import Zoo.Story (declaredName, derivation, listed, previous, valueOf)
import Zoo.Trace.Frame (Memory(..), Frame, Mark, activeMarks, childrenOf, foldFrames, isLeaf, lastFrame, marks)
import Zoo.Trace.Observe (FoldStep, Observed, observePara)
import Zoo.Trace.Path (Path, child, root, subtreeAt)

creature :: Creature
creature =
  { species: Para
  , scheme: "para"
  , home: FoldModule
  , title: "The Paramorphism"
  , museumTitle: "Paramorphism"
  , tagline: "Folds, and remembers what each child looked like"
  , colour: Colour "#00B4A0"
  , side: FoldSide
  , portrait: PortraitToCome
  }

-- | How tightly an operator binds. The derived order is the binding order.
data Precedence
  = Additive
  | Multiplicative
  | Atomic

derive instance Eq Precedence
derive instance Ord Precedence

-- snippet:begin para-algebra
-- | Each child arrives twice: as it was (`Tuple original _`) and as it was
-- | printed. Operators associate to the left, so a left child needs
-- | parentheses when it binds more loosely than its parent, a right child
-- | also when it binds equally.
print :: GAlgebra (Tuple Expression) ExpressionF String
print = case _ of
  Literal number -> show number
  Add left right -> operands Additive " + " left right
  Subtract left right -> operands Additive " − " left right
  Multiply left right -> operands Multiplicative " × " left right
  where
  operands parent symbol (Tuple leftOriginal leftText) (Tuple rightOriginal rightText) =
    wrapWhen (precedenceOf leftOriginal < parent) leftText
      <> symbol
      <> wrapWhen (precedenceOf rightOriginal <= parent) rightText

  wrapWhen needed text
    | needed = "(" <> text <> ")"
    | otherwise = text

-- | Peek at the original child's own operator.
precedenceOf :: Expression -> Precedence
precedenceOf original = case project original of
  Literal _ -> Atomic
  Add _ _ -> Additive
  Subtract _ _ -> Additive
  Multiply _ _ -> Multiplicative
-- snippet:end para-algebra

-- snippet:begin para-run
printed :: String
printed = para print expression
-- snippet:end para-run

observed :: Observed (FoldStep String) String
observed = observePara print expression

-- | The algebra reads the original children, so they light up when it does.
trace :: Array Frame
trace = foldFrames { label: const layerLabel, value: identity, recalled: originals, memory: KeepsOriginals } expression observed.steps
  where
  originals :: Path -> Array Path
  originals path = [ child path 0, child path 1 ]

-- snippet:begin para-derivation
-- | matryoshka's signature. A `GAlgebra (Tuple t) f a` is an algebra whose
-- | children come paired with the subtree they were folded from.
stepTheScheme :: forall t f a. Recursive t f => GAlgebra (Tuple t) f a -> t -> a
stepTheScheme = para

-- | Expand the synonym: `GAlgebra w f a` is `f (w a) -> a`, here with `w` the
-- | pair `Tuple t`.
stepExpandTheAlgebra :: forall t f a. Recursive t f => (f (Tuple t a) -> a) -> t -> a
stepExpandTheAlgebra = stepTheScheme

-- | Choose the structure: `t` is `Mu ExpressionF`. Note that `t` appears
-- | inside the algebra too: the originals are whole expression trees.
stepChooseTheTree :: forall f a. Recursive (Mu ExpressionF) f => (f (Tuple (Mu ExpressionF) a) -> a) -> Mu ExpressionF -> a
stepChooseTheTree = stepExpandTheAlgebra

-- | The fundep `t -> f` fixes `f` to `ExpressionF`; the constraint is discharged.
stepTheFunctorFollows :: forall a. (ExpressionF (Tuple (Mu ExpressionF) a) -> a) -> Mu ExpressionF -> a
stepTheFunctorFollows = stepChooseTheTree

-- | Choose the carrier: we fold to text, so `a` is `String`.
stepChooseTheCarrier :: (ExpressionF (Tuple (Mu ExpressionF) String) -> String) -> Mu ExpressionF -> String
stepChooseTheCarrier = stepTheFunctorFollows

-- | Give it the algebra: a printer from trees.
stepApplyTheAlgebra :: Mu ExpressionF -> String
stepApplyTheAlgebra = stepChooseTheCarrier print
-- snippet:end para-derivation

zoo :: ZooRegister
zoo =
  { panels: Array.catMaybes [ meet, firstOperator, secondOperator, finally ]
  , algebra: snippets.paraAlgebra
  , replay: "Watch it again: " <> show (Array.length observed.steps) <> " turns of " <> declaredName snippets.paraAlgebra <> ". The original children light up each time the algebra peeks at them."
  }
  where
  meet = Array.head trace <#> \frame ->
    { frame
    , speech: "The same tree as cata's: " <> written expression <> ". Para prints it with as few parentheses as it can get away with."
    }

  operators = Array.filter (\frame -> Array.any (\working -> not (isLeaf working frame)) (activeMarks frame)) trace

  firstOperator = Array.head operators >>= telling
  secondOperator = Array.index operators 1 >>= telling

  telling frame = Array.head (activeMarks frame) <#> \working ->
    { frame
    , speech: "At " <> working.label <> ", para hands the algebra each child as it was, not just as it was printed. "
        <> verdicts frame working <> " So it prints " <> valueOf working <> "."
    }

  finally = do
    frame <- lastFrame trace
    top <- Array.find (\current -> current.path == root) (marks frame)
    pure
      { frame
      , speech: "At the top it peeks again. " <> verdicts frame top <> " The whole: " <> valueOf top <> "."
      }

  -- Which children the printed result put in parentheses, read off the result.
  verdicts :: Frame -> Mark -> String
  verdicts frame working =
    let
      children = childrenOf working.path (previous trace frame)
      wrapped current = contains (Pattern ("(" <> valueOf current <> ")")) (valueOf working)
      described current = case subtreeAt current.path expression of
        Just original -> "the " <> kindName (project original) <> " " <> written original
        Nothing -> current.label
    in
      case Array.partition wrapped children of
        { yes: [], no } -> "Its children, " <> listed (described <$> no) <> ", need no parentheses."
        { yes, no: [] } -> capitalised (listed (described <$> yes)) <> needs yes <> " parentheses."
        { yes, no } -> capitalised (listed (described <$> yes)) <> needs yes <> " parentheses; " <> listed (described <$> no) <> " doesn't."

  needs group = if Array.length group == 1 then " needs" else " need"

  capitalised text = case String.splitAt 1 text of
    { before, after } -> String.toUpper before <> after

museum :: MuseumRegister
museum =
  { example: "Printing " <> written expression <> " as " <> printed
  , code: [ snippets.paraAlgebra, snippets.paraRun ]
  , derivation: derivation creature.scheme snippets.paraDerivation
  , punchline: "Para is cata with a memory of the input: each child comes with the subtree it was folded from, so the algebra can ask what a child was, not only what it became."
  , plateCaption: "Plate II. The same fold as Plate I, printing instead of evaluating. At each step the original children the algebra consults are outlined."
  , notes: []
  }

exhibit :: Exhibit
exhibit = { creature, trace, style: { orientation: Downward, values: InDisc, family: Folding }, zoo, museum }
