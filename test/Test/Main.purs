-- | The Zoo's test suite: the creatures' examples give their stated results,
-- | every observed run equals the plain matryoshka call, every law in the
-- | registry holds on its example and on generated inputs, and every edge
-- | on the cover is licensed by a passing law.
module Test.Main where

import Prelude hiding (add)

import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Foldable (all, any, for_, maximum)
import Data.List as List
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Data.String.CodeUnits (fromCharArray)
import Effect (Effect)
import Effect.Console (log)
import Effect.Exception (throw, try)
import Data.Either (isLeft)
import Data.Functor.Nu (Nu)
import Zoo.Lazy as Lazy
import Effect.Ref as Ref
import Data.Identity (Identity(..))
import Data.Newtype (unwrap)
import Matryoshka (ana, apo, cata, dyna, futu, gapo, histo, hylo, mutu, para, paraM, zygo)
import Random.LCG (randomSeed)
import Test.QuickCheck (Result(..), checkResults, quickCheckPure', (<?>))
import Test.QuickCheck.Gen (Gen, arrayOf, chooseInt, elements, oneOf, sized)
import Zoo.Creature.Ana as Ana
import Zoo.Creature.Apo as Apo
import Zoo.Creature.Cata as Cata
import Zoo.Creature.Dyna as Dyna
import Zoo.Creature.Futu as Futu
import Zoo.Creature.Gapo as Gapo
import Zoo.Creature.Histo as Histo
import Zoo.Creature.Hylo as Hylo
import Zoo.Creature.Mutu as Mutu
import Zoo.Creature.Para as Para
import Zoo.Creature.Zygo as Zygo
import Zoo.Functor.Expression (Expression, add, literal, multiply, subtract)
import Zoo.Functor.List (List, ListF, fromArray, toArray)
import Zoo.Functor.Network as Network
import Zoo.Functor.Natural (Natural, fromInt, toInt)
import Zoo.Law (CoverEdge, LawName(..), coverEdges, laws, snippetName)
import Zoo.Law.Equations (Equation(..), anaIsApo, anaIsFutu, anaIsGana, anaReflects, apoIsGana, apoIsGapo, apoReflects, cataIsGcata, cataIsHisto, cataIsPara, cataReflects, dynaIsHistoAfterAna, futuIsGana, futuReflects, gapoIsGana, gapoReflects, histoIsGcata, histoReflects, hyloIsCataAfterAna, paraIsGcata, paraIsZygo, paraReflects, zygoIsGcata, zygoIsMutu, zygoReflects)
import Zoo.Trace.Observe (HyloStep(..), observeCata, observeDyna, observeHisto, observeHylo, observeMutu, observePara, observeZygo, observeAna, observeApo, observeFutu, observeGapo)
import Zoo.Trace.Path (Path)

-- -----------------------------------------------------------------------------
-- Generators

expressions :: Gen Expression
expressions = sized \size -> grow (min 5 (size / 10 + 1))
  where
  grow depth
    | depth <= 0 = literal <$> chooseInt (-9) 20
    | otherwise = oneOf $ NonEmptyArray.cons' (literal <$> chooseInt (-9) 20)
        [ add <$> grow (depth - 1) <*> grow (depth - 1)
        , multiply <$> grow (depth - 1) <*> grow (depth - 1)
        , subtract <$> grow (depth - 1) <*> grow (depth - 1)
        ]

integers :: Gen (Array Int)
integers = arrayOf (chooseInt (-20) 20)

lists :: Gen (List Int)
lists = fromArray <$> integers

sortedLists :: Gen (List Int)
sortedLists = fromArray <<< Array.sort <$> integers

naturals :: Gen Natural
naturals = fromInt <$> chooseInt 0 12

seeds :: Gen Int
seeds = chooseInt (-2) 30

runs :: Gen (Array Futu.Run)
runs = arrayOf ({ count: _, letter: _ } <$> chooseInt (-1) 4 <*> elements (NonEmptyArray.cons' 'a' [ 'b', 'c' ]))

describeExpression :: Expression -> String
describeExpression = para Para.print

describeList :: List Int -> String
describeList = show <<< toArray

-- -----------------------------------------------------------------------------
-- Checks

-- | A check: does it hold on the creature's own example, and on generated
-- | inputs?
type Check = { onExample :: Boolean, generated :: Gen Result }

holds :: forall input output. Eq output => Equation (input -> output) -> input -> Boolean
holds (Equation sides) input = sides.left input == sides.right input

-- | An equation, checked on one example and on inputs from one generator.
equationCheck
  :: forall input output
   . Eq output
  => Equation (input -> output)
  -> input
  -> Gen input
  -> (input -> String)
  -> Check
equationCheck equation example generator describe =
  { onExample: holds equation example
  , generated: generator <#> \input -> holds equation input <?> ("fails on " <> describe input)
  }

-- | Every law in the registry has a check. This function is total in
-- | `LawName`, so the compiler refuses a law with no test.
checkLaw :: LawName -> Check
checkLaw = case _ of
  CataIsPara -> equationCheck (cataIsPara Cata.evaluate) Cata.expression expressions describeExpression
  ParaIsZygo -> equationCheck (paraIsZygo Para.print) Cata.expression expressions describeExpression
  ApoIsGapo ->
    { onExample: holds (apoIsGapo (Apo.insert Apo.newcomer)) Apo.sorted
    , generated: do
        element <- chooseInt (-20) 20
        list <- sortedLists
        pure $ holds (apoIsGapo (Apo.insert element)) list <?> ("fails inserting " <> show element <> " into " <> describeList list)
    }
  ZygoIsMutu -> equationCheck (zygoIsMutu Cata.evaluate Zygo.printNonZero) Zygo.expression expressions describeExpression
  CataIsHisto -> equationCheck (cataIsHisto Cata.evaluate) Cata.expression expressions describeExpression
  AnaIsApo -> equationCheck (anaIsApo Ana.countdown :: Equation (Int -> List Int)) Ana.seed seeds show
  AnaIsFutu -> equationCheck (anaIsFutu Ana.countdown :: Equation (Int -> List Int)) Ana.seed seeds show
  HyloIsCataAfterAna -> equationCheck (hyloIsCataAfterAna Hylo.merge Hylo.split) Hylo.unsorted integers show
  DynaIsHistoAfterAna -> equationCheck (dynaIsHistoAfterAna Dyna.countWays Dyna.amounts) Dyna.target seeds show
  CataReflects -> equationCheck (cataReflects :: Equation (Expression -> Expression)) Cata.expression expressions describeExpression
  AnaReflects -> equationCheck (anaReflects :: Equation (Expression -> Expression)) Cata.expression expressions describeExpression
  ParaReflects -> equationCheck (paraReflects :: Equation (Expression -> Expression)) Cata.expression expressions describeExpression
  ApoReflects -> equationCheck (apoReflects :: Equation (Expression -> Expression)) Cata.expression expressions describeExpression
  ZygoReflects -> equationCheck (zygoReflects Cata.evaluate :: Equation (Expression -> Expression)) Zygo.expression expressions describeExpression
  GapoReflects -> equationCheck (gapoReflects Gapo.descend :: Equation (List Int -> List Int)) (fromArray [ 1, 2, 3, 4 ]) lists describeList
  HistoReflects -> equationCheck (histoReflects :: Equation (Expression -> Expression)) Cata.expression expressions describeExpression
  FutuReflects -> equationCheck (futuReflects :: Equation (Expression -> Expression)) Cata.expression expressions describeExpression
  CataIsGcata -> equationCheck (cataIsGcata Cata.evaluate) Cata.expression expressions describeExpression
  ParaIsGcata -> equationCheck (paraIsGcata Para.print) Cata.expression expressions describeExpression
  ZygoIsGcata -> equationCheck (zygoIsGcata Cata.evaluate Zygo.printNonZero) Zygo.expression expressions describeExpression
  HistoIsGcata -> equationCheck (histoIsGcata Histo.fibonacci) Histo.number naturals (show <<< toInt)
  AnaIsGana -> equationCheck (anaIsGana Ana.countdown :: Equation (Int -> List Int)) Ana.seed seeds show
  ApoIsGana ->
    { onExample: holds (apoIsGana (Apo.insert Apo.newcomer)) Apo.sorted
    , generated: do
        element <- chooseInt (-20) 20
        list <- sortedLists
        pure $ holds (apoIsGana (Apo.insert element)) list <?> ("fails inserting " <> show element <> " into " <> describeList list)
    }
  GapoIsGana ->
    { onExample: holds (gapoIsGana Gapo.descend (Gapo.climb Gapo.peak) :: Equation (Int -> List Int)) Gapo.start
    , generated: do
        top <- chooseInt (-2) 10
        start <- chooseInt (-2) 10
        pure $ holds (gapoIsGana Gapo.descend (Gapo.climb top) :: Equation (Int -> List Int)) start
          <?> ("fails climbing from " <> show start <> " to " <> show top)
    }
  FutuIsGana -> equationCheck (futuIsGana Futu.decode :: Equation (Array Futu.Run -> List Char)) Futu.runs runs show

-- | A creature's stated result, and its observed run against the plain call.
type CreatureCheck = { name :: String, check :: Check }

creatureChecks :: Array CreatureCheck
creatureChecks =
  [ { name: "cata: (2 × 3) + (10 − 2) evaluates to 14, observed = plain"
    , check:
        { onExample: Cata.evaluated == 14 && Cata.observed.result == Cata.evaluated
        , generated: expressions <#> \expression ->
            (observeCata Cata.evaluate expression).result == cata Cata.evaluate expression
              <?> ("observed cata differs on " <> describeExpression expression)
        }
    }
  , { name: "para: prints 2 × 3 + (10 − 2), observed = plain"
    , check:
        { onExample: Para.printed == "2 × 3 + (10 − 2)" && Para.observed.result == Para.printed
        , generated: expressions <#> \expression ->
            (observePara Para.print expression).result == para Para.print expression
              <?> ("observed para differs on " <> describeExpression expression)
        }
    }
  , { name: "ana: countdown 4 gives [4,3,2,1], observed = plain"
    , check:
        { onExample: Ana.counted == [ 4, 3, 2, 1 ] && toArray Ana.observed.result == Ana.counted
        , generated: seeds <#> \seed ->
            toArray (observeAna Ana.countdown seed).result == toArray (ana Ana.countdown seed :: List Int)
              <?> ("observed ana differs on " <> show seed)
        }
    }
  , { name: "apo: inserting 5 into [2,4,7,9] gives [2,4,5,7,9], observed = plain"
    , check:
        { onExample: Apo.inserted == [ 2, 4, 5, 7, 9 ] && toArray Apo.observed.result == Apo.inserted
        , generated: do
            element <- chooseInt (-20) 20
            list <- sortedLists
            pure $ toArray (observeApo (Apo.insert element) list).result == toArray (apo (Apo.insert element) list)
              <?> ("observed apo differs inserting " <> show element)
        }
    }
  , { name: "histo: Fibonacci of 7 is 13, observed = plain"
    , check:
        { onExample: Histo.computed == 13 && Histo.observed.result == Histo.computed
        , generated: naturals <#> \number ->
            (observeHisto Histo.fibonacci number).result == histo Histo.fibonacci number
              <?> ("observed histo differs on " <> show (toInt number))
        }
    }
  , { name: "futu: decoding 3 a's and 2 b's gives aaabb, observed = plain"
    , check:
        { onExample: Futu.decoded == "aaabb" && fromCharArray (toArray Futu.observed.result) == Futu.decoded
        , generated: runs <#> \encoded ->
            toArray (observeFutu Futu.decode encoded).result == toArray (futu Futu.decode encoded :: List Char)
              <?> ("observed futu differs on " <> show encoded)
        }
    }
  , { name: "zygo: (2 × 3) + ((10 − 2) × 0) prints without its zero part as 2 × 3, observed = plain"
    , check:
        { onExample: Zygo.printed == "2 × 3" && Zygo.observed.result == Zygo.printed
        , generated: expressions <#> \expression ->
            (observeZygo Cata.evaluate Zygo.printNonZero expression).result == zygo Cata.evaluate Zygo.printNonZero expression
              <?> ("observed zygo differs on " <> describeExpression expression)
        }
    }
  , { name: "gapo: the mountain from 1 to 3 is [1,2,3,2,1], observed = plain"
    , check:
        { onExample: Gapo.mountain == [ 1, 2, 3, 2, 1 ] && toArray Gapo.observed.result == Gapo.mountain
        , generated: do
            top <- chooseInt (-2) 10
            start <- chooseInt (-2) 10
            pure $ toArray (observeGapo Gapo.descend (Gapo.climb top) start).result
              == toArray (gapo Gapo.descend (Gapo.climb top) start :: List Int)
              <?> ("observed gapo differs climbing from " <> show start <> " to " <> show top)
        }
    }
  , { name: "mutu: 4 is even, observed = plain"
    , check:
        { onExample: Mutu.answered && Mutu.observed.result == Mutu.answered
        , generated: naturals <#> \number ->
            (observeMutu Mutu.isOdd Mutu.isEven number).result == mutu Mutu.isOdd Mutu.isEven number
              && (observeMutu Mutu.isOdd Mutu.isEven number).result == (toInt number `mod` 2 == 0)
              <?> ("observed mutu differs on " <> show (toInt number))
        }
    }
  , { name: "hylo: merge sort of [5,2,4,6,1,3] is [1..6], observed = plain"
    , check:
        { onExample: Hylo.sortedResult == [ 1, 2, 3, 4, 5, 6 ] && Hylo.observed.result == Hylo.sortedResult
        , generated: integers <#> \unsorted ->
            (observeHylo Hylo.merge Hylo.split unsorted).result == hylo Hylo.merge Hylo.split unsorted
              && hylo Hylo.merge Hylo.split unsorted == Array.sort unsorted
              <?> ("observed hylo differs on " <> show unsorted)
        }
    }
  , { name: "hylo: the split tree is never all alive at once"
    , check:
        { onExample: neverWhole (observeHylo Hylo.merge Hylo.split Hylo.unsorted).steps
        , generated: chooseInt 3 40 <#> \size ->
            let unsorted = Array.range 1 size
            in neverWhole (observeHylo Hylo.merge Hylo.split unsorted).steps <?> ("whole tree alive for size " <> show size)
        }
    }
  , { name: "upstream: matryoshka 1.0.0 paraM still differs from para (GAPS.md; when this fails, paraM is fixed)"
    , check:
        { onExample: unwrap (paraM (Identity <<< Para.print) Cata.expression) /= Para.printed
        , generated: pure Success
        }
    }
  , { name: "dyna: 10 ways to make 10 from {1,2,5}, observed = plain"
    , check:
        { onExample: Dyna.answer == 10 && Dyna.observed.result == dyna Dyna.countWays Dyna.amounts Dyna.target
        , generated: seeds <#> \amount ->
            (observeDyna Dyna.countWays Dyna.amounts amount).result == dyna Dyna.countWays Dyna.amounts amount
              <?> ("observed dyna differs on " <> show amount)
        }
    }
  ]

-- | The most nodes of the split tree alive (unfolded, not yet folded) at any
-- | moment is less than the number of nodes it has in all.
neverWhole :: forall f seed b. Array (HyloStep f seed b) -> Boolean
neverWhole steps =
  let
    total = Array.length (Array.filter isUnfold steps)
    alive = Array.scanl live Set.empty steps
    most = fromMaybe 0 (maximum (Set.size <$> alive))
  in
    most < total
  where
  isUnfold = case _ of
    Unfolded _ -> true
    Folded _ -> false

  live :: Set.Set Path -> HyloStep f seed b -> Set.Set Path
  live current = case _ of
    Unfolded step -> Set.insert step.path current
    Folded step -> Set.delete step.path current

-- -----------------------------------------------------------------------------
-- Running

generatedRuns :: Int
generatedRuns = 100

-- | Run one check; report it; say whether it passed.
run :: String -> Check -> Effect Boolean
run name check = do
  seed <- randomSeed
  let
    summary = checkResults (quickCheckPure' seed generatedRuns check.generated)
    passed = check.onExample && summary.successes == summary.total
    firstFailure = case List.head summary.failures of
      Just failure -> " — " <> failure.message
      Nothing -> ""
  log $ (if passed then "  pass  " else "  FAIL  ")
    <> name
    <> " (example " <> (if check.onExample then "holds" else "FAILS")
    <> "; " <> show summary.successes <> "/" <> show summary.total <> " generated)"
    <> firstFailure
  pure passed

main :: Effect Unit
main = do
  failures <- Ref.new 0
  let
    record passed = unless passed (Ref.modify_ (_ + 1) failures)

  log "Creatures: stated results, and observed runs against plain matryoshka calls"
  for_ creatureChecks \{ name, check } -> run name check >>= record

  log "Strict and lazy"
  record =<< run "Nu: the naturals, unfolded for ever with Nu's own unfold, observe as [0,1,2,3,4]"
    { onExample: Lazy.observed == [ 0, 1, 2, 3, 4 ], generated: pure Success }
  -- The seed is read inside the action, so the endless build happens when
  -- `try` runs it, not when the action is built.
  seed <- Ref.new 0
  overflow <- try do
    start <- Ref.read seed
    let stream = ana Lazy.countUp start :: Nu (ListF Int)
    pure (Lazy.firstFew 1 stream)
  record =<< run "matryoshka's ana into Nu on an endless coalgebra never returns: it overflows (strictness)"
    { onExample: isLeft overflow, generated: pure Success }

  log "Networks (a base functor à la carte)"
  record =<< run "the MNIST network folds to five layers, widths 784 256 128 64 10"
    { onExample: map _.width (Network.layers Network.mnist) == [ 784, 256, 128, 64, 10 ]
    , generated: pure Success
    }
  record =<< run "its first dense layer holds 200,960 of 242,762 parameters"
    { onExample: map _.weights (Network.layers Network.mnist) == [ 0, 200960, 32896, 8256, 650 ]
        && Network.parameterCount Network.mnist == 242762
    , generated: pure Success
    }

  log "Laws in the registry"
  passedLaws <- Ref.new []
  for_ laws \law -> do
    passed <- run (snippetName law.name) (checkLaw law.name)
    record passed
    when passed (Ref.modify_ (_ <> [ law.name ]) passedLaws)

  log "Cover edges"
  passing <- Ref.read passedLaws
  let
    licensed :: CoverEdge -> Boolean
    licensed edge = any (\law -> Array.elem law.name passing && Array.elem edge law.edges) laws
    drawnFromRegistry = all (\law -> all (\edge -> Array.elem edge coverEdges) law.edges) laws
  everyEdgeLicensed <- run "every drawn edge has a passing law"
    { onExample: all licensed coverEdges, generated: pure Success }
  record everyEdgeLicensed
  everyLawDrawn <- run "every law with a cover edge is drawn"
    { onExample: drawnFromRegistry, generated: pure Success }
  record everyLawDrawn
  log $ "  (" <> show (Array.length coverEdges) <> " edges on the cover)"

  failed <- Ref.read failures
  if failed == 0 then log "All checks pass."
  else throw (show failed <> " check(s) failed")
