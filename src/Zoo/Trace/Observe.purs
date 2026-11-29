-- | Instrumentation of ALGEBRAS, never of schemes.
-- |
-- | Every function here runs a matryoshka scheme on a creature's own
-- | algebra or coalgebra, wrapped so that the run also reports what it did:
-- | one step per application of the (co)algebra, in the order matryoshka
-- | applied it, each tagged with the path of the node it was applied at.
-- |
-- | Three ways of observing, in the brief's order of preference (§5.1):
-- |
-- | 1. The monadic variant matryoshka ships (`cataM`, `anaM`, `apoM`,
-- |    `futuM`, `hyloM`), run in `Writer`: the log *is* the evaluation order.
-- | 2. For schemes with no monadic variant (`zygo`, `gapo`, `mutu`, `histo`,
-- |    `dyna`), and for `para`, whose `paraM` is wrong in matryoshka 1.0.0
-- |    (GAPS.md), a widened carrier that pairs each value with the steps that
-- |    produced it. For the folds, a node's steps are its children's steps
-- |    followed by its own: post-order, which is the order a strict fold
-- |    applies its algebra. For `gapo`, the unfold builds a tagged structure
-- |    whose pre-order is the order a strict unfold applies its coalgebra.
-- | 3. Node identity from `Zoo.Trace.Path`: a fold runs over the structure
-- |    labelled with paths (the base functor becomes `EnvT Path f`); an
-- |    unfold's seed carries its path.
-- |
-- | What licenses a picture drawn from these steps is the test that the
-- | observed run's result equals the plain matryoshka call (test/Test/Main).
module Zoo.Trace.Observe
  ( Observed
  , FoldStep
  , UnfoldStep
  , HyloStep(..)
  , ZygoStep
  , MutuStep(..)
  , GapoStep
  , GapoSeed(..)
  , observeCata
  , observePara
  , observeZygo
  , observeHisto
  , observeMutu
  , observeAna
  , observeApo
  , observeGapo
  , observeFutu
  , observeHylo
  , observeDyna
  ) where

import Prelude

import Control.Comonad.Cofree (Cofree, head, hoistCofree)
import Control.Comonad.Env.Trans (EnvT(..), runEnvT)
import Control.Monad.Free (Free, resume, wrap)
import Control.Monad.Writer (Writer, runWriter, tell)
import Data.Bifunctor (bimap)
import Data.Either (Either(..), either)
import Data.Foldable (foldMap)
import Data.Functor.Mu (Mu)
import Data.Traversable (class Traversable)
import Data.Tuple (Tuple(..), fst, snd)
import Matryoshka (class Corecursive, class Recursive, Algebra, Coalgebra, GAlgebra, GCoalgebra, anaM, apoM, cata, cataM, dyna, embed, futuM, gapo, histo, hyloM, mutu, para, zygo)
import Zoo.Trace.Path (Path, forgetPaths, numberChildren, root, withPaths)

-- | A result, and the steps that produced it, in evaluation order.
type Observed step result = { result :: result, steps :: Array step }

-- | One application of an algebra: at which node, and what it produced.
type FoldStep a = { path :: Path, result :: a }

-- | One application of a coalgebra: at which node, from which seed, and
-- | the layer it made, whose holes are what each child grows from.
type UnfoldStep :: (Type -> Type) -> Type -> Type -> Type
type UnfoldStep f seed hole = { path :: Path, seed :: seed, layer :: f hole }

-- | A hylomorphism's steps interleave the two halves.
data HyloStep f seed result
  = Unfolded (UnfoldStep f seed seed)
  | Folded (FoldStep result)

-- | A zygomorphism's main algebra, with the helper values it was shown.
type ZygoStep helper a = { path :: Path, result :: a, helpers :: Array helper }

-- | A mutumorphism runs two algebras; each step says which.
data MutuStep a b
  = FirstAlgebra (FoldStep b)
  | SecondAlgebra (FoldStep a)

-- | Which coalgebra of a generalised apomorphism grew this node.
data GapoSeed helperSeed mainSeed
  = HelperSeed helperSeed
  | MainSeed mainSeed

type GapoStep f helperSeed mainSeed = UnfoldStep f (GapoSeed helperSeed mainSeed) (GapoSeed helperSeed mainSeed)

toObserved :: forall step result. Tuple result (Array step) -> Observed step result
toObserved (Tuple result steps) = { result, steps }

layerOf :: forall tag f a. EnvT tag f a -> f a
layerOf = snd <<< runEnvT

-- -----------------------------------------------------------------------------
-- Folds

observeCata
  :: forall t f a
   . Recursive t f
  => Traversable f
  => Algebra f a
  -> t
  -> Observed (FoldStep a) a
observeCata algebra structure = toObserved $ runWriter $ cataM observed (withPaths structure)
  where
  observed :: EnvT Path f a -> Writer (Array (FoldStep a)) a
  observed (EnvT (Tuple path layer)) = do
    let result = algebra layer
    tell [ { path, result } ]
    pure result

-- | Observed through a widened carrier, not `paraM`: matryoshka 1.0.0's
-- | `paraM` pairs each child's result with its *parent* rather than with the
-- | child itself, so it computes something other than `para` (GAPS.md).
observePara
  :: forall t f a
   . Recursive t f
  => Corecursive t f
  => Traversable f
  => GAlgebra (Tuple t) f a
  -> t
  -> Observed (FoldStep a) a
observePara algebra structure = toObserved $ swap $ para observed (withPaths structure)
  where
  observed :: GAlgebra (Tuple (Cofree f Path)) (EnvT Path f) (Tuple (Array (FoldStep a)) a)
  observed (EnvT (Tuple path layer)) =
    let
      result = algebra (map (\(Tuple original (Tuple _ value)) -> Tuple (forgetPaths original) value) layer)
      earlier = foldMap (fst <<< snd) layer
    in
      Tuple (earlier <> [ { path, result } ]) result

observeZygo
  :: forall t f a b
   . Recursive t f
  => Traversable f
  => Algebra f b
  -> GAlgebra (Tuple b) f a
  -> t
  -> Observed (ZygoStep b a) a
observeZygo helper algebra structure =
  toObserved $ swap $ zygo (helper <<< layerOf) observed (withPaths structure)
  where
  observed :: GAlgebra (Tuple b) (EnvT Path f) (Tuple (Array (ZygoStep b a)) a)
  observed (EnvT (Tuple path layer)) =
    let
      result = algebra (map (map snd) layer)
      helpers = foldMap (\(Tuple helperValue _) -> [ helperValue ]) layer
      earlier = foldMap (fst <<< snd) layer
    in
      Tuple (earlier <> [ { path, result, helpers } ]) result

observeHisto
  :: forall t f a
   . Recursive t f
  => Traversable f
  => GAlgebra (Cofree f) f a
  -> t
  -> Observed (FoldStep a) a
observeHisto algebra structure = toObserved $ swap $ histo (historyObserver algebra) (withPaths structure)

-- | The widened carrier shared by histo and dyna: the history matryoshka
-- | hands over is over `EnvT Path f`, and is lowered back to `f` (and its
-- | values stripped of their steps) before the creature's algebra sees it.
historyObserver
  :: forall f a
   . Traversable f
  => GAlgebra (Cofree f) f a
  -> GAlgebra (Cofree (EnvT Path f)) (EnvT Path f) (Tuple (Array (FoldStep a)) a)
historyObserver algebra (EnvT (Tuple path layer)) =
  let
    history = map (hoistCofree layerOf <<< map snd) layer
    result = algebra history
    earlier = foldMap (fst <<< head) layer
  in
    Tuple (earlier <> [ { path, result } ]) result

-- | matryoshka's `mutu` recomputes: each node re-runs both folds over its
-- | children, so the steps show every application that really happened.
observeMutu
  :: forall t f a b
   . Recursive t f
  => Traversable f
  => GAlgebra (Tuple a) f b
  -> GAlgebra (Tuple b) f a
  -> t
  -> Observed (MutuStep a b) a
observeMutu first second structure = toObserved $ swap $ mutu observedFirst observedSecond (withPaths structure)
  where
  observedFirst
    :: GAlgebra (Tuple (Tuple (Array (MutuStep a b)) a)) (EnvT Path f) (Tuple (Array (MutuStep a b)) b)
  observedFirst (EnvT (Tuple path layer)) =
    let
      result = first (map (bimap snd snd) layer)
      earlier = foldMap (\(Tuple other own) -> fst other <> fst own) layer
    in
      Tuple (earlier <> [ FirstAlgebra { path, result } ]) result

  observedSecond
    :: GAlgebra (Tuple (Tuple (Array (MutuStep a b)) b)) (EnvT Path f) (Tuple (Array (MutuStep a b)) a)
  observedSecond (EnvT (Tuple path layer)) =
    let
      result = second (map (bimap snd snd) layer)
      earlier = foldMap (\(Tuple other own) -> fst other <> fst own) layer
    in
      Tuple (earlier <> [ SecondAlgebra { path, result } ]) result

swap :: forall a b. Tuple a b -> Tuple b a
swap (Tuple first second) = Tuple second first

-- -----------------------------------------------------------------------------
-- Unfolds

observeAna
  :: forall t f seed
   . Corecursive t f
  => Traversable f
  => Coalgebra f seed
  -> seed
  -> Observed (UnfoldStep f seed seed) t
observeAna coalgebra seed = toObserved $ runWriter $ anaM observed (Tuple root seed)
  where
  observed :: Tuple Path seed -> Writer (Array (UnfoldStep f seed seed)) (f (Tuple Path seed))
  observed (Tuple path current) = do
    let layer = coalgebra current
    tell [ { path, seed: current, layer } ]
    pure (numberChildren path Tuple layer)

observeApo
  :: forall t f seed
   . Corecursive t f
  => Traversable f
  => GCoalgebra (Either t) f seed
  -> seed
  -> Observed (UnfoldStep f seed (Either t seed)) t
observeApo coalgebra seed = toObserved $ runWriter $ apoM observed (Tuple root seed)
  where
  observed :: Tuple Path seed -> Writer (Array (UnfoldStep f seed (Either t seed))) (f (Either t (Tuple Path seed)))
  observed (Tuple path current) = do
    let layer = coalgebra current
    tell [ { path, seed: current, layer } ]
    pure (numberChildren path (\childPath -> map (Tuple childPath)) layer)

observeFutu
  :: forall t f seed
   . Corecursive t f
  => Traversable f
  => GCoalgebra (Free f) f seed
  -> seed
  -> Observed (UnfoldStep f seed (Free f seed)) t
observeFutu coalgebra seed = toObserved $ runWriter $ futuM observed (Tuple root seed)
  where
  observed :: Tuple Path seed -> Writer (Array (UnfoldStep f seed (Free f seed))) (f (Free f (Tuple Path seed)))
  observed (Tuple path current) = do
    let layer = coalgebra current
    tell [ { path, seed: current, layer } ]
    pure (numberChildren path numberFree layer)

-- | Paths for the seeds inside the layers a futu coalgebra emits at once.
numberFree :: forall f seed. Traversable f => Path -> Free f seed -> Free f (Tuple Path seed)
numberFree path emitted = case resume emitted of
  Right seed -> pure (Tuple path seed)
  Left layer -> wrap (numberChildren path numberFree layer)

-- | gapo has no monadic variant and its result is a plain structure, so the
-- | carrier that is widened is the structure itself: the unfold runs at
-- | `Mu (EnvT step f)`, each layer tagged with the step that made it.
observeGapo
  :: forall t f helperSeed mainSeed
   . Corecursive t f
  => Traversable f
  => Coalgebra f helperSeed
  -> GCoalgebra (Either helperSeed) f mainSeed
  -> mainSeed
  -> Observed (GapoStep f helperSeed mainSeed) t
observeGapo helper main seed =
  { result: cata strip tagged, steps: cata preorder tagged }
  where
  tagged :: Mu (EnvT (GapoStep f helperSeed mainSeed) f)
  tagged = gapo observedHelper observedMain (Tuple root seed)

  observedHelper :: Coalgebra (EnvT (GapoStep f helperSeed mainSeed) f) (Tuple Path helperSeed)
  observedHelper (Tuple path current) =
    let layer = helper current
    in EnvT (Tuple { path, seed: HelperSeed current, layer: map HelperSeed layer } (numberChildren path Tuple layer))

  observedMain
    :: GCoalgebra (Either (Tuple Path helperSeed)) (EnvT (GapoStep f helperSeed mainSeed) f) (Tuple Path mainSeed)
  observedMain (Tuple path current) =
    let
      layer = main current
      tag = { path, seed: MainSeed current, layer: map (either HelperSeed MainSeed) layer }
    in
      EnvT (Tuple tag (numberChildren path (\childPath -> bimap (Tuple childPath) (Tuple childPath)) layer))

  strip :: Algebra (EnvT (GapoStep f helperSeed mainSeed) f) t
  strip = embed <<< layerOf

  preorder :: Algebra (EnvT (GapoStep f helperSeed mainSeed) f) (Array (GapoStep f helperSeed mainSeed))
  preorder (EnvT (Tuple step children)) = [ step ] <> foldMap identity children

-- -----------------------------------------------------------------------------
-- Refolds

-- | hylo is functor-polymorphic, so the observed run uses the functor
-- | `EnvT Path f`: the coalgebra tags each layer with its path, and the
-- | algebra reads it. The log interleaves both halves in matryoshka's order.
observeHylo
  :: forall f seed b
   . Traversable f
  => Algebra f b
  -> Coalgebra f seed
  -> seed
  -> Observed (HyloStep f seed b) b
observeHylo algebra coalgebra seed = toObserved $ runWriter $ hyloM folded unfolded (Tuple root seed)
  where
  unfolded :: Tuple Path seed -> Writer (Array (HyloStep f seed b)) (EnvT Path f (Tuple Path seed))
  unfolded (Tuple path current) = do
    let layer = coalgebra current
    tell [ Unfolded { path, seed: current, layer } ]
    pure (EnvT (Tuple path (numberChildren path Tuple layer)))

  folded :: EnvT Path f b -> Writer (Array (HyloStep f seed b)) b
  folded (EnvT (Tuple path layer)) = do
    let result = algebra layer
    tell [ Folded { path, result } ]
    pure result

-- | dyna, like hylo, runs at `EnvT Path f`; its algebra's carrier is widened
-- | as histo's is. Only the algebra's steps are observed: the coalgebra's
-- | applications leave no trace in a pure carrier.
observeDyna
  :: forall f seed b
   . Traversable f
  => GAlgebra (Cofree f) f b
  -> Coalgebra f seed
  -> seed
  -> Observed (FoldStep b) b
observeDyna algebra coalgebra seed =
  toObserved $ swap $ dyna (historyObserver algebra) tagged (Tuple root seed)
  where
  tagged :: Coalgebra (EnvT Path f) (Tuple Path seed)
  tagged (Tuple path current) = EnvT (Tuple path (numberChildren path Tuple (coalgebra current)))
