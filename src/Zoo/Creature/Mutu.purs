-- | The mutumorphism: two folds holding hands, each reading the other's
-- | result at every child.
-- |
-- | The example, in both registers: is 4 even? Even-ness and odd-ness of a
-- | Peano natural, each defined by the other one step down.
module Zoo.Creature.Mutu
  ( creature
  , number
  , isOdd
  , isEven
  , answered
  , observed
  , trace
  , exhibit
  , applications
  , sharedApplications
  , stepTheScheme
  , stepExpandTheAlgebras
  , stepChooseTheNumber
  , stepTheFunctorFollows
  , stepChooseTheCarriers
  , stepSupplyTheFirst
  , stepSupplyTheSecond
  ) where

import Prelude

import Data.Array as Array
import Data.Functor.Mu (Mu)
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Matryoshka (class Recursive, GAlgebra, mutu)
import Zoo.Functor.Natural (Natural, NaturalF(..), fromInt, toInt)
import Zoo.Generated.Snippets (snippets)
import Zoo.Plate (Family(..), Orientation(..), Values(..))
import Zoo.Register (Exhibit, MuseumRegister, ZooRegister)
import Zoo.Species (Colour(..), Creature, SchemeModule(..), Side(..), Species(..), tenniel)
import Zoo.Story (derivation, stepFrames)
import Zoo.Trace.Frame (Frame, Phase(..), consume, editPath, regrow, replay, structureOf)
import Zoo.Trace.Observe (MutuStep(..), Observed, observeMutu)
import Zoo.Trace.Path (Path, depth)

creature :: Creature
creature =
  { species: Mutu
  , scheme: "mutu"
  , home: FoldModule
  , title: "The Mutumorphism"
  , museumTitle: "Mutumorphism"
  , tagline: "Two folds holding hands"
  , colour: Colour "#1B998B"
  , side: FoldSide
  , portrait: tenniel "mutu" "The Fish-Footman hands the Frog-Footman the invitation"
  }

number :: Natural
number = fromInt 4

-- snippet:begin mutu-algebras
-- | A successor is odd when its predecessor is even. Each child arrives as
-- | (even-ness, odd-ness) of the predecessor.
isOdd :: GAlgebra (Tuple Boolean) NaturalF Boolean
isOdd = case _ of
  Zero -> false
  Successor (Tuple predecessorIsEven _) -> predecessorIsEven

-- | A successor is even when its predecessor is odd. Each child arrives as
-- | (odd-ness, even-ness) of the predecessor.
isEven :: GAlgebra (Tuple Boolean) NaturalF Boolean
isEven = case _ of
  Zero -> true
  Successor (Tuple predecessorIsOdd _) -> predecessorIsOdd
-- snippet:end mutu-algebras

-- snippet:begin mutu-run
answered :: Boolean
answered = mutu isOdd isEven number
-- snippet:end mutu-run

observed :: Observed (MutuStep Boolean Boolean) Boolean
observed = observeMutu isOdd isEven number

-- | How many times the two algebras were applied, from the trace.
applications :: Int
applications = Array.length observed.steps

-- | How many a fold that shared its answers would need: each algebra once
-- | per node.
sharedApplications :: Int
sharedApplications = 2 * (toInt number + 1)

-- | Each step lights the node one algebra is working on, toned by which.
trace :: Array Frame
trace = replay input (change <$> observed.steps)
  where
  input = structureOf standsFor number

  standsFor :: Path -> NaturalF Unit -> String
  standsFor path _ = show (toInt number - depth path)

  -- Each step consumes the children it used. matryoshka's mutu then walks
  -- back down the input to ask again, so a consumed node can grow back.
  change = case _ of
    FirstAlgebra step -> applied step.path ("odd? " <> answer step.result) "first"
    SecondAlgebra step -> applied step.path ("even? " <> answer step.result) "second"

  applied path value tone tree =
    consume path (editPath path (_ { phase = Active, value = Just value, tones = [ tone ] }) (regrow input path tree))

answer :: Boolean -> String
answer = if _ then "yes" else "no"

-- snippet:begin mutu-derivation
-- | matryoshka's signature: two algebras, each of whose children come paired
-- | with the other's result.
stepTheScheme :: forall t f a b. Recursive t f => GAlgebra (Tuple a) f b -> GAlgebra (Tuple b) f a -> t -> a
stepTheScheme = mutu

-- | Expand both synonyms.
stepExpandTheAlgebras :: forall t f a b. Recursive t f => (f (Tuple a b) -> b) -> (f (Tuple b a) -> a) -> t -> a
stepExpandTheAlgebras = stepTheScheme

-- | Choose the structure: `t` is `Mu NaturalF`.
stepChooseTheNumber :: forall f a b. Recursive (Mu NaturalF) f => (f (Tuple a b) -> b) -> (f (Tuple b a) -> a) -> Mu NaturalF -> a
stepChooseTheNumber = stepExpandTheAlgebras

-- | The fundep `t -> f` fixes `f` to `NaturalF`; the constraint is discharged.
stepTheFunctorFollows :: forall a b. (NaturalF (Tuple a b) -> b) -> (NaturalF (Tuple b a) -> a) -> Mu NaturalF -> a
stepTheFunctorFollows = stepChooseTheNumber

-- | Both answer yes or no: `a` and `b` are `Boolean`.
stepChooseTheCarriers :: (NaturalF (Tuple Boolean Boolean) -> Boolean) -> (NaturalF (Tuple Boolean Boolean) -> Boolean) -> Mu NaturalF -> Boolean
stepChooseTheCarriers = stepTheFunctorFollows

-- | Supply the first algebra, `isOdd`.
stepSupplyTheFirst :: (NaturalF (Tuple Boolean Boolean) -> Boolean) -> Mu NaturalF -> Boolean
stepSupplyTheFirst = stepChooseTheCarriers isOdd

-- | Supply the second, `isEven`, whose answer is the result.
stepSupplyTheSecond :: Mu NaturalF -> Boolean
stepSupplyTheSecond = stepSupplyTheFirst isEven
-- snippet:end mutu-derivation

zoo :: ZooRegister
zoo =
  { panels: Array.catMaybes [ meet, bottom, again, finally ]
  , algebra: snippets.mutuAlgebras
  , replay: "Watch the two folds hand the question back and forth: " <> show applications <> " turns in all."
  }
  where
  steps = stepFrames trace observed.steps

  meet = Array.head trace <#> \frame ->
    { frame
    , speech: "Is " <> show (toInt number) <> " even? Two folds hold hands: is-even asks is-odd about the number below, and is-odd asks is-even."
    }

  bottom = Array.head steps <#> \(Tuple frame step) ->
    { frame, speech: "Down at 0 the answers are known: " <> said step <> "." }

  -- The first time an algebra is applied at a node it has already been
  -- applied at.
  again = do
    index <- Array.findIndex identity
      (Array.mapWithIndex (\position step -> Array.any (sameAs step) (Array.take position observed.steps)) observed.steps)
    frame <- Array.index trace (index + 1)
    step <- Array.index observed.steps index
    pure
      { frame
      , speech: "Here " <> said step <> " again: matryoshka's mutu asks the same question twice rather than remembering the answer."
      }

  finally = Array.last steps <#> \(Tuple frame _) ->
    { frame
    , speech: "Is " <> show (toInt number) <> " even? " <> answer answered <> ". It took " <> show applications <> " turns of the two algebras for "
        <> show (toInt number + 1) <> " numbers; sharing the answers would take " <> show sharedApplications <> "."
    }

  said = case _ of
    FirstAlgebra step -> "is-odd says " <> answer step.result <> " at " <> at step.path
    SecondAlgebra step -> "is-even says " <> answer step.result <> " at " <> at step.path

  at path = show (toInt number - depth path)

sameAs :: MutuStep Boolean Boolean -> MutuStep Boolean Boolean -> Boolean
sameAs = case _, _ of
  FirstAlgebra one, FirstAlgebra other -> one.path == other.path
  SecondAlgebra one, SecondAlgebra other -> one.path == other.path
  _, _ -> false

museum :: MuseumRegister
museum =
  { example: "Is " <> show (toInt number) <> " even? " <> answer answered
  , code: [ snippets.mutuAlgebras, snippets.mutuRun ]
  , derivation: derivation creature.scheme snippets.mutuDerivation
  , punchline: "Mutu ties two folds together, each reading the other's result one layer down. Zygo is the case where one of them never looks at the other."
  , plateCaption: "Plate IX. Every application of either algebra, in order. Turns of is-odd and is-even are toned differently; the same node lights again and again."
  , notes:
      [ "matryoshka's `mutu` recomputes. Its definition in `Matryoshka.Fold` re-runs both folds from every node over everything below it, instead of sharing the answers. The trace above counts `"
          <> show applications <> "` applications of the two algebras for the `" <> show (toInt number + 1)
          <> "` nodes of " <> show (toInt number) <> ", where a fold that shared its answers would need `" <> show sharedApplications
          <> "`. The cost doubles with every number added."
      ]
  }

exhibit :: Exhibit
exhibit = { creature, trace, style: { orientation: Rightward, values: BelowDisc, family: Folding }, zoo, museum }
