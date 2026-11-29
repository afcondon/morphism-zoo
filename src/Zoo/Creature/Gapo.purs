-- | The generalised apomorphism: an unfold that may hand its seed over to
-- | a helper unfold, which finishes the structure on its own.
-- |
-- | The example, in both registers: a mountain. The main coalgebra climbs
-- | 1, 2, 3; at the top it hands its seed (`Left`) to a helper coalgebra,
-- | which descends 2, 1.
module Zoo.Creature.Gapo
  ( creature
  , start
  , peak
  , descend
  , climb
  , mountain
  , observed
  , trace
  , exhibit
  , stepTheScheme
  , stepExpandTheCoalgebras
  , stepChooseTheList
  , stepTheFunctorFollows
  , stepChooseTheSeeds
  , stepSupplyTheHelper
  , stepSupplyTheCoalgebra
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Functor.Mu (Mu)
import Data.List as List
import Data.Tree (mkTree)
import Data.Tuple (Tuple(..))
import Matryoshka (class Corecursive, Coalgebra, GCoalgebra, gapo)
import Zoo.Functor.List (List, ListF(..), cellLabel, toArray)
import Zoo.Generated.Snippets (snippets)
import Zoo.Plate (Family(..), Orientation(..), Values(..))
import Zoo.Register (Exhibit, MuseumRegister, ZooRegister)
import Zoo.Species (Colour(..), Creature, Portrait(..), SchemeModule(..), Side(..), Species(..))
import Zoo.Story (declaredName, derivation, listed, stepFrames)
import Zoo.Trace.Frame (Frame, Phase(..), Role(..), mark, replaceSubtree, replay)
import Zoo.Trace.Observe (GapoSeed(..), GapoStep, Observed, observeGapo)
import Zoo.Trace.Path (numberChildren, pathKey, root)

creature :: Creature
creature =
  { species: Gapo
  , scheme: "gapo"
  , home: UnfoldModule
  , title: "The Generalised Apomorphism"
  , museumTitle: "Generalised Apomorphism"
  , tagline: "An unfold that hands over to a helper unfold"
  , colour: Colour "#A3D977"
  , side: UnfoldSide
  , portrait: PortraitToCome
  }

start :: Int
start = 1

peak :: Int
peak = 3

-- snippet:begin gapo-coalgebras
-- | The helper: walk down to the ground.
descend :: Coalgebra (ListF Int) Int
descend height
  | height <= 0 = Nil
  | otherwise = Cons height (height - 1)

-- | The main coalgebra: climb until the top, then hand the seed over (`Left`).
climb :: Int -> GCoalgebra (Either Int) (ListF Int) Int
climb top height
  | height < top = Cons height (Right (height + 1))
  | otherwise = Cons height (Left (height - 1))
-- snippet:end gapo-coalgebras

-- snippet:begin gapo-run
mountain :: Array Int
mountain = toArray (gapo descend (climb peak) start)
-- snippet:end gapo-run

observed :: Observed (GapoStep (ListF Int) Int Int) (List Int)
observed = observeGapo descend (climb peak) start

-- | Cells and seeds are toned by which coalgebra made them, or will.
trace :: Array Frame
trace = replay (seedAt root (MainSeed start)) (change <$> observed.steps)
  where
  change step =
    replaceSubtree (pathKey step.path)
      ( mkTree ((mark step.path (cellLabel step.layer)) { phase = Active, tones = [ toneOf step.seed ] })
          (List.fromFoldable (numberChildren step.path seedAt step.layer))
      )

  seedAt path seed = mkTree ((mark path (seedLabel seed)) { role = Seed, tones = [ toneOf seed ] }) List.Nil

  seedLabel = case _ of
    MainSeed height -> show height
    HelperSeed height -> show height

toneOf :: GapoSeed Int Int -> String
toneOf = case _ of
  MainSeed _ -> "main"
  HelperSeed _ -> "helper"

-- snippet:begin gapo-derivation
-- | matryoshka's signature: a helper `Coalgebra f b`, and a main coalgebra
-- | whose holes are `Either b a`: a seed for the helper, or one to go on with.
stepTheScheme :: forall t f a b. Corecursive t f => Coalgebra f b -> GCoalgebra (Either b) f a -> a -> t
stepTheScheme = gapo

-- | Expand both synonyms.
stepExpandTheCoalgebras :: forall t f a b. Corecursive t f => (b -> f b) -> (a -> f (Either b a)) -> a -> t
stepExpandTheCoalgebras = stepTheScheme

-- | Choose the structure: `t` is `Mu (ListF Int)`.
stepChooseTheList :: forall f a b. Corecursive (Mu (ListF Int)) f => (b -> f b) -> (a -> f (Either b a)) -> a -> Mu (ListF Int)
stepChooseTheList = stepExpandTheCoalgebras

-- | The fundep `t -> f` fixes `f` to `ListF Int`; the constraint is discharged.
stepTheFunctorFollows :: forall a b. (b -> ListF Int b) -> (a -> ListF Int (Either b a)) -> a -> Mu (ListF Int)
stepTheFunctorFollows = stepChooseTheList

-- | Both seeds are heights: `a` and `b` are `Int`.
stepChooseTheSeeds :: (Int -> ListF Int Int) -> (Int -> ListF Int (Either Int Int)) -> Int -> Mu (ListF Int)
stepChooseTheSeeds = stepTheFunctorFollows

-- | Supply the helper, `descend`.
stepSupplyTheHelper :: (Int -> ListF Int (Either Int Int)) -> Int -> Mu (ListF Int)
stepSupplyTheHelper = stepChooseTheSeeds descend

-- | Supply the main coalgebra, climbing to 3.
stepSupplyTheCoalgebra :: Int -> Mu (ListF Int)
stepSupplyTheCoalgebra = stepSupplyTheHelper (climb peak)
-- snippet:end gapo-derivation

zoo :: ZooRegister
zoo =
  { panels: Array.catMaybes [ meet, climbing, handOver, finally ]
  , algebra: snippets.gapoCoalgebras
  , replay: "Watch it again: " <> show (Array.length (Array.filter isMain observed.steps)) <> " turns of "
      <> declaredName (snippets.gapoCoalgebras { declarations = Array.drop 1 snippets.gapoCoalgebras.declarations })
      <> " climbing, then " <> show (Array.length (Array.filter (not <<< isMain) observed.steps)) <> " of "
      <> declaredName snippets.gapoCoalgebras <> " coming down."
  }
  where
  steps = stepFrames trace observed.steps
  isMain step = toneOf step.seed == "main"

  meet = Array.head trace <#> \frame ->
    { frame, speech: "We start at the foot of a mountain, at " <> show start <> ", and climb to " <> show peak <> "." }

  climbing = Array.index steps 1 <#> \(Tuple frame _) ->
    { frame, speech: "The main coalgebra climbs: " <> listed (show <$> Array.take 2 mountain) <> ", and on up." }

  handOver = Array.find (\(Tuple _ step) -> case step.layer of
      Cons _ (HelperSeed _) -> isMain step
      _ -> false) steps <#> \(Tuple frame step) ->
    { frame
    , speech: "At the top, " <> cellLabel step.layer <> ", it hands its seed to a helper with Left: from here the helper walks down."
    }

  finally = Array.last steps <#> \(Tuple frame _) ->
    { frame
    , speech: "The helper came down on its own, and the main coalgebra never saw it. The mountain: " <> show mountain <> "."
    }

museum :: MuseumRegister
museum =
  { example: "Climbing from " <> show start <> " to " <> show peak <> " and back: " <> show mountain
  , code: [ snippets.gapoCoalgebras, snippets.gapoRun ]
  , derivation: derivation creature.scheme snippets.gapoDerivation
  , punchline: "Gapo is apo with a helper: where apo hands over a finished rest, gapo hands over a seed for a second, simpler unfold. Apo is the case whose helper takes the original apart."
  , plateCaption: "Plate VII. The climb, then the descent. Cells and seeds of the main coalgebra are drawn in the creature's colour, those of the helper in grey-green."
  , notes: []
  }

exhibit :: Exhibit
exhibit = { creature, trace, style: { orientation: Rightward, values: InDisc, family: Unfolding }, zoo, museum }
