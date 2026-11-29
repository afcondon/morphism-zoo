-- | The cast, and the shape of the one record each creature keeps.
module Zoo.Species
  ( Species(..)
  , Side(..)
  , Colour(..)
  , SchemeModule(..)
  , moduleName
  , Creature
  , allSpecies
  , pursuitEntry
  ) where

import Prelude

-- | The eleven creatures, in page order: each fold beside its dual, the
-- | refolds last.
data Species
  = Cata
  | Ana
  | Para
  | Apo
  | Histo
  | Futu
  | Zygo
  | Gapo
  | Mutu
  | Hylo
  | Dyna

derive instance Eq Species
derive instance Ord Species

instance Show Species where
  show = case _ of
    Cata -> "Cata"
    Ana -> "Ana"
    Para -> "Para"
    Apo -> "Apo"
    Histo -> "Histo"
    Futu -> "Futu"
    Zygo -> "Zygo"
    Gapo -> "Gapo"
    Mutu -> "Mutu"
    Hylo -> "Hylo"
    Dyna -> "Dyna"

allSpecies :: Array Species
allSpecies = [ Cata, Ana, Para, Apo, Histo, Futu, Zygo, Gapo, Mutu, Hylo, Dyna ]

-- | Where a creature stands on the cover's mirror.
data Side
  = FoldSide
  | UnfoldSide
  | Axis

derive instance Eq Side

newtype Colour = Colour String

-- | The matryoshka module a scheme is exported from.
data SchemeModule
  = FoldModule
  | UnfoldModule
  | RefoldModule

derive instance Eq SchemeModule

moduleName :: SchemeModule -> String
moduleName = case _ of
  FoldModule -> "Matryoshka.Fold"
  UnfoldModule -> "Matryoshka.Unfold"
  RefoldModule -> "Matryoshka.Refold"

derive instance Eq Colour

-- | The one record of metadata per creature (§3.3 of the brief). A
-- | creature's dual is not recorded here: it is a theorem, and comes from
-- | the law registry (`Zoo.Law`).
type Creature =
  { species :: Species
  -- | The scheme's name as matryoshka exports it.
  , scheme :: String
  -- | The matryoshka module that exports it, for its Pursuit link.
  , home :: SchemeModule
  , title :: String
  , museumTitle :: String
  , tagline :: String
  , colour :: Colour
  , side :: Side
  }

-- | The scheme's entry on Pursuit, at the version the Zoo builds against.
pursuitEntry :: Creature -> String
pursuitEntry creature =
  "https://pursuit.purescript.org/packages/purescript-matryoshka/1.0.0/docs/"
    <> moduleName creature.home
    <> "#v:"
    <> creature.scheme

