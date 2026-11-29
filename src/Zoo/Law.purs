-- | The law registry: every law the Zoo states, and which edges of the
-- | cover it licenses.
-- |
-- | The cover draws an edge only because a law here names it, and the test
-- | suite checks every law here (its `checkLaw` is a total function of
-- | `LawName`, so the compiler refuses a law with no test). The laws
-- | themselves, as code, are in `Zoo.Law.Equations`.
module Zoo.Law
  ( LawName(..)
  , Room(..)
  , CoverEdge(..)
  , Definition(..)
  , Law
  , laws
  , coverEdges
  , dualOf
  , snippetName
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (findMap)
import Data.Maybe (Maybe(..))
import Zoo.Species (Species(..))

data LawName
  = CataIsPara
  | ParaIsZygo
  | ApoIsGapo
  | ZygoIsMutu
  | CataIsHisto
  | AnaIsApo
  | AnaIsFutu
  | HyloIsCataAfterAna
  | DynaIsHistoAfterAna
  | CataReflects
  | AnaReflects
  | ParaReflects
  | ApoReflects
  | ZygoReflects
  | GapoReflects
  | HistoReflects
  | FutuReflects
  | CataIsGcata
  | ParaIsGcata
  | ZygoIsGcata
  | HistoIsGcata
  | AnaIsGana
  | ApoIsGana
  | GapoIsGana
  | FutuIsGana

derive instance Eq LawName
derive instance Ord LawName

instance Show LawName where
  show = snippetName

-- | For an anatomy-room equation: is it how matryoshka 1.0.0 defines the
-- | scheme (read from its source), or a theorem the test suite checks?
data Definition
  = DefinedThisWay
  | ProvedEqual

derive instance Eq Definition

-- | Where in the museum a law is shown.
data Room
  = CoverRoom
  | AnatomyRoom Definition

derive instance Eq Room

-- | An edge on the cover. `Specialises` runs from the simpler creature to
-- | the one that generalises it, as the brief's table lists them: cata →
-- | para, because cata is para with the original children ignored.
-- | `Duality` joins a fold to the unfold it mirrors.
data CoverEdge
  = Specialises { simpler :: Species, general :: Species }
  | Duality { fold :: Species, unfold :: Species }

derive instance Eq CoverEdge
derive instance Ord CoverEdge

type Law = { name :: LawName, room :: Room, edges :: Array CoverEdge }

specialises :: Species -> Species -> CoverEdge
specialises simpler general = Specialises { simpler, general }

duality :: Species -> Species -> CoverEdge
duality fold unfold = Duality { fold, unfold }

laws :: Array Law
laws =
  [ { name: CataIsPara, room: CoverRoom, edges: [ specialises Cata Para ] }
  , { name: ParaIsZygo, room: CoverRoom, edges: [ specialises Para Zygo ] }
  , { name: ApoIsGapo, room: CoverRoom, edges: [ specialises Apo Gapo ] }
  , { name: ZygoIsMutu, room: CoverRoom, edges: [ specialises Zygo Mutu ] }
  , { name: CataIsHisto, room: CoverRoom, edges: [ specialises Cata Histo ] }
  , { name: AnaIsApo, room: CoverRoom, edges: [ specialises Ana Apo ] }
  , { name: AnaIsFutu, room: CoverRoom, edges: [ specialises Ana Futu ] }
  , { name: HyloIsCataAfterAna, room: CoverRoom, edges: [ specialises Cata Hylo, specialises Ana Hylo ] }
  , { name: DynaIsHistoAfterAna, room: CoverRoom, edges: [ specialises Histo Dyna, specialises Ana Dyna ] }
  , { name: CataReflects, room: CoverRoom, edges: [ duality Cata Ana ] }
  , { name: AnaReflects, room: CoverRoom, edges: [ duality Cata Ana ] }
  , { name: ParaReflects, room: CoverRoom, edges: [ duality Para Apo ] }
  , { name: ApoReflects, room: CoverRoom, edges: [ duality Para Apo ] }
  , { name: ZygoReflects, room: CoverRoom, edges: [ duality Zygo Gapo ] }
  , { name: GapoReflects, room: CoverRoom, edges: [ duality Zygo Gapo ] }
  , { name: HistoReflects, room: CoverRoom, edges: [ duality Histo Futu ] }
  , { name: FutuReflects, room: CoverRoom, edges: [ duality Histo Futu ] }
  , { name: CataIsGcata, room: AnatomyRoom ProvedEqual, edges: [] }
  , { name: ParaIsGcata, room: AnatomyRoom ProvedEqual, edges: [] }
  , { name: ZygoIsGcata, room: AnatomyRoom DefinedThisWay, edges: [] }
  , { name: HistoIsGcata, room: AnatomyRoom DefinedThisWay, edges: [] }
  , { name: AnaIsGana, room: AnatomyRoom ProvedEqual, edges: [] }
  , { name: ApoIsGana, room: AnatomyRoom ProvedEqual, edges: [] }
  , { name: GapoIsGana, room: AnatomyRoom ProvedEqual, edges: [] }
  , { name: FutuIsGana, room: AnatomyRoom DefinedThisWay, edges: [] }
  ]

-- | (zygo = gcata (distZygo f), histo = gcata distHisto and futu = gana
-- | distFutu are matryoshka's own definitions, in Matryoshka.Fold and
-- | Matryoshka.Unfold; cata, para, ana, apo and gapo it defines directly.)

-- | The cover's edges: exactly those some law licenses, each once.
coverEdges :: Array CoverEdge
coverEdges = Array.nub (Array.concatMap _.edges laws)

-- | A creature's dual, if a duality edge names one.
dualOf :: Species -> Maybe Species
dualOf species = findMap facing coverEdges
  where
  facing = case _ of
    Duality { fold, unfold }
      | fold == species -> Just unfold
      | unfold == species -> Just fold
      | otherwise -> Nothing
    Specialises _ -> Nothing

-- | The name of the law's code snippet, extracted from `Zoo.Law.Equations`.
snippetName :: LawName -> String
snippetName = case _ of
  CataIsPara -> "law-cata-is-para"
  ParaIsZygo -> "law-para-is-zygo"
  ApoIsGapo -> "law-apo-is-gapo"
  ZygoIsMutu -> "law-zygo-is-mutu"
  CataIsHisto -> "law-cata-is-histo"
  AnaIsApo -> "law-ana-is-apo"
  AnaIsFutu -> "law-ana-is-futu"
  HyloIsCataAfterAna -> "law-hylo-is-cata-after-ana"
  DynaIsHistoAfterAna -> "law-dyna-is-histo-after-ana"
  CataReflects -> "law-cata-reflects"
  AnaReflects -> "law-ana-reflects"
  ParaReflects -> "law-para-reflects"
  ApoReflects -> "law-apo-reflects"
  ZygoReflects -> "law-zygo-reflects"
  GapoReflects -> "law-gapo-reflects"
  HistoReflects -> "law-histo-reflects"
  FutuReflects -> "law-futu-reflects"
  CataIsGcata -> "law-cata-is-gcata"
  ParaIsGcata -> "law-para-is-gcata"
  ZygoIsGcata -> "law-zygo-is-gcata"
  HistoIsGcata -> "law-histo-is-gcata"
  AnaIsGana -> "law-ana-is-gana"
  ApoIsGana -> "law-apo-is-gana"
  GapoIsGana -> "law-gapo-is-gana"
  FutuIsGana -> "law-futu-is-gana"
