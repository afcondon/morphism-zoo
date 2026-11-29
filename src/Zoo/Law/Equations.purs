-- | The laws, as compiled code.
-- |
-- | Each law is a value whose two sides the compiler has checked to have
-- | the same type, written in matryoshka's own names. The test suite
-- | instantiates each one at the creatures' algebras and checks that the
-- | two sides agree on the creature's example and on generated inputs. The
-- | text the Museum shows for a law is extracted from this file (between
-- | the `snippet` markers), so what is displayed is what was tested.
module Zoo.Law.Equations
  ( Equation(..)
  -- Specialisations: A is B with something fixed
  , cataIsPara
  , paraIsZygo
  , apoIsGapo
  , zygoIsMutu
  , cataIsHisto
  , anaIsApo
  , anaIsFutu
  , hyloIsCataAfterAna
  , dynaIsHistoAfterAna
  -- Reflections: the identity fold and the identity unfold, in mirror pairs
  , cataReflects
  , anaReflects
  , paraReflects
  , apoReflects
  , zygoReflects
  , gapoReflects
  , histoReflects
  , futuReflects
  -- The anatomy room: every generalised scheme is gcata or gana with a law
  , cataIsGcata
  , paraIsGcata
  , zygoIsGcata
  , histoIsGcata
  , anaIsGana
  , apoIsGana
  , gapoIsGana
  , futuIsGana
  -- The machines themselves
  , generalisedFold
  , generalisedUnfold
  ) where

import Prelude

import Control.Comonad (class Comonad)
import Control.Comonad.Cofree (Cofree, head)
import Control.Monad.Free (Free)
import Data.Either (Either(..))
import Data.Functor.Mu (Mu)
import Data.Identity (Identity(..))
import Data.Newtype (unwrap)
import Data.Tuple (Tuple, fst, snd)
import Matryoshka (class Corecursive, class Recursive, Algebra, Coalgebra, DistributiveLaw, GAlgebra, GCoalgebra, ana, apo, cata, distAna, distApo, distCata, distFutu, distGApo, distHisto, distPara, distZygo, dyna, embed, futu, gana, gapo, gcata, histo, hylo, mutu, para, project, zygo)

-- | Two expressions the law says are equal.
newtype Equation a = Equation { left :: a, right :: a }

-- -----------------------------------------------------------------------------
-- Specialisations

-- snippet:begin law-cata-is-para
cataIsPara :: forall t f a. Recursive t f => Algebra f a -> Equation (t -> a)
cataIsPara f = Equation
  { left: cata f
  , right: para (f <<< map snd)
  }
-- snippet:end law-cata-is-para

-- snippet:begin law-para-is-zygo
paraIsZygo :: forall t f a. Recursive t f => Corecursive t f => GAlgebra (Tuple t) f a -> Equation (t -> a)
paraIsZygo f = Equation
  { left: para f
  , right: zygo embed f
  }
-- snippet:end law-para-is-zygo

-- snippet:begin law-apo-is-gapo
apoIsGapo :: forall t f a. Recursive t f => Corecursive t f => GCoalgebra (Either t) f a -> Equation (a -> t)
apoIsGapo g = Equation
  { left: apo g
  , right: gapo project g
  }
-- snippet:end law-apo-is-gapo

-- snippet:begin law-zygo-is-mutu
zygoIsMutu :: forall t f a b. Recursive t f => Algebra f b -> GAlgebra (Tuple b) f a -> Equation (t -> a)
zygoIsMutu f g = Equation
  { left: zygo f g
  , right: mutu (f <<< map snd) g
  }
-- snippet:end law-zygo-is-mutu

-- snippet:begin law-cata-is-histo
cataIsHisto :: forall t f a. Recursive t f => Algebra f a -> Equation (t -> a)
cataIsHisto f = Equation
  { left: cata f
  , right: histo (f <<< map head)
  }
-- snippet:end law-cata-is-histo

-- snippet:begin law-ana-is-apo
anaIsApo :: forall t f a. Corecursive t f => Coalgebra f a -> Equation (a -> t)
anaIsApo g = Equation
  { left: ana g
  , right: apo (map Right <<< g)
  }
-- snippet:end law-ana-is-apo

-- snippet:begin law-ana-is-futu
anaIsFutu :: forall t f a. Corecursive t f => Coalgebra f a -> Equation (a -> t)
anaIsFutu g = Equation
  { left: ana g
  , right: futu (map pure <<< g)
  }
-- snippet:end law-ana-is-futu

-- snippet:begin law-hylo-is-cata-after-ana
hyloIsCataAfterAna :: forall f a b. Functor f => Algebra f b -> Coalgebra f a -> Equation (a -> b)
hyloIsCataAfterAna f g = Equation
  { left: hylo f g
  , right: cata f <<< (ana g :: a -> Mu f)
  }
-- snippet:end law-hylo-is-cata-after-ana

-- snippet:begin law-dyna-is-histo-after-ana
dynaIsHistoAfterAna :: forall f a b. Functor f => GAlgebra (Cofree f) f b -> Coalgebra f a -> Equation (a -> b)
dynaIsHistoAfterAna f g = Equation
  { left: dyna f g
  , right: histo f <<< (ana g :: a -> Mu f)
  }
-- snippet:end law-dyna-is-histo-after-ana

-- -----------------------------------------------------------------------------
-- Reflections. Each fold has an algebra that rebuilds its input unchanged,
-- and each unfold a coalgebra that takes it apart unchanged. The pairs are
-- mirror images, `embed` against `project`, the original child (`fst`)
-- against the finished rest (`Left`), and they are what licenses the
-- cover's duality edges.

-- snippet:begin law-cata-reflects
cataReflects :: forall t f. Recursive t f => Corecursive t f => Equation (t -> t)
cataReflects = Equation
  { left: cata embed
  , right: identity
  }
-- snippet:end law-cata-reflects

-- snippet:begin law-ana-reflects
anaReflects :: forall t f. Recursive t f => Corecursive t f => Equation (t -> t)
anaReflects = Equation
  { left: ana project
  , right: identity
  }
-- snippet:end law-ana-reflects

-- snippet:begin law-para-reflects
paraReflects :: forall t f. Recursive t f => Corecursive t f => Equation (t -> t)
paraReflects = Equation
  { left: para (embed <<< map fst)
  , right: identity
  }
-- snippet:end law-para-reflects

-- snippet:begin law-apo-reflects
apoReflects :: forall t f. Recursive t f => Corecursive t f => Equation (t -> t)
apoReflects = Equation
  { left: apo (map Left <<< project)
  , right: identity
  }
-- snippet:end law-apo-reflects

-- snippet:begin law-zygo-reflects
zygoReflects :: forall t f b. Recursive t f => Corecursive t f => Algebra f b -> Equation (t -> t)
zygoReflects helper = Equation
  { left: zygo helper (embed <<< map snd)
  , right: identity
  }
-- snippet:end law-zygo-reflects

-- snippet:begin law-gapo-reflects
gapoReflects :: forall t f b. Recursive t f => Corecursive t f => Coalgebra f b -> Equation (t -> t)
gapoReflects helper = Equation
  { left: gapo helper (map Right <<< project)
  , right: identity
  }
-- snippet:end law-gapo-reflects

-- snippet:begin law-histo-reflects
histoReflects :: forall t f. Recursive t f => Corecursive t f => Equation (t -> t)
histoReflects = Equation
  { left: histo (embed <<< map head)
  , right: identity
  }
-- snippet:end law-histo-reflects

-- snippet:begin law-futu-reflects
futuReflects :: forall t f. Recursive t f => Corecursive t f => Equation (t -> t)
futuReflects = Equation
  { left: futu (map pure <<< project)
  , right: identity
  }
-- snippet:end law-futu-reflects

-- -----------------------------------------------------------------------------
-- The anatomy room. matryoshka defines zygo, histo and futu this way; cata,
-- para, ana, apo and gapo it defines directly, so for those the equation is
-- a theorem about matryoshka, not its definition.

-- snippet:begin law-cata-is-gcata
cataIsGcata :: forall t f a. Recursive t f => Algebra f a -> Equation (t -> a)
cataIsGcata f = Equation
  { left: cata f
  , right: gcata distCata (f <<< map unwrap)
  }
-- snippet:end law-cata-is-gcata

-- snippet:begin law-para-is-gcata
paraIsGcata :: forall t f a. Recursive t f => Corecursive t f => GAlgebra (Tuple t) f a -> Equation (t -> a)
paraIsGcata f = Equation
  { left: para f
  , right: gcata distPara f
  }
-- snippet:end law-para-is-gcata

-- snippet:begin law-zygo-is-gcata
zygoIsGcata :: forall t f a b. Recursive t f => Algebra f b -> GAlgebra (Tuple b) f a -> Equation (t -> a)
zygoIsGcata f g = Equation
  { left: zygo f g
  , right: gcata (distZygo f) g
  }
-- snippet:end law-zygo-is-gcata

-- snippet:begin law-histo-is-gcata
histoIsGcata :: forall t f a. Recursive t f => GAlgebra (Cofree f) f a -> Equation (t -> a)
histoIsGcata f = Equation
  { left: histo f
  , right: gcata distHisto f
  }
-- snippet:end law-histo-is-gcata

-- snippet:begin law-ana-is-gana
anaIsGana :: forall t f a. Corecursive t f => Coalgebra f a -> Equation (a -> t)
anaIsGana g = Equation
  { left: ana g
  , right: gana distAna (map Identity <<< g)
  }
-- snippet:end law-ana-is-gana

-- snippet:begin law-apo-is-gana
apoIsGana :: forall t f a. Recursive t f => Corecursive t f => GCoalgebra (Either t) f a -> Equation (a -> t)
apoIsGana g = Equation
  { left: apo g
  , right: gana distApo g
  }
-- snippet:end law-apo-is-gana

-- snippet:begin law-gapo-is-gana
gapoIsGana :: forall t f a b. Corecursive t f => Coalgebra f b -> GCoalgebra (Either b) f a -> Equation (a -> t)
gapoIsGana f g = Equation
  { left: gapo f g
  , right: gana (distGApo f) g
  }
-- snippet:end law-gapo-is-gana

-- snippet:begin law-futu-is-gana
futuIsGana :: forall t f a. Corecursive t f => GCoalgebra (Free f) f a -> Equation (a -> t)
futuIsGana g = Equation
  { left: futu g
  , right: gana distFutu g
  }
-- snippet:end law-futu-is-gana

-- -----------------------------------------------------------------------------
-- The machines. Every generalised fold is `gcata` with a distributive law,
-- every generalised unfold `gana` with one.

-- snippet:begin anatomy-machines
-- | The one machine for folds. A comonad `w` carries extra context to each
-- | layer (the original, a helper's value, the whole history); the
-- | distributive law swaps a layer of `f` past `w`, so the context can be
-- | built one layer at a time; the algebra reads it.
generalisedFold :: forall t f w a. Recursive t f => Comonad w => DistributiveLaw f w -> GAlgebra w f a -> t -> a
generalisedFold = gcata

-- | The one machine for unfolds, its mirror image. A monad `n` carries what
-- | a coalgebra may emit besides a seed (a finished rest, a helper's seed,
-- | several layers at once); the distributive law swaps `n` past a layer
-- | of `f`.
generalisedUnfold :: forall t f n a. Corecursive t f => Monad n => DistributiveLaw n f -> GCoalgebra n f a -> a -> t
generalisedUnfold = gana
-- snippet:end anatomy-machines
