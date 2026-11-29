-- | Each law's code, as extracted from `Zoo.Law.Equations` (the code the
-- | test suite runs). Total in `LawName`: a law with no snippet does not
-- | compile.
module Zoo.LawText
  ( lawSnippet
  ) where

import Zoo.Generated.Snippets (Snippet, snippets)
import Zoo.Law (LawName(..))

lawSnippet :: LawName -> Snippet
lawSnippet = case _ of
  CataIsPara -> snippets.lawCataIsPara
  ParaIsZygo -> snippets.lawParaIsZygo
  ApoIsGapo -> snippets.lawApoIsGapo
  ZygoIsMutu -> snippets.lawZygoIsMutu
  CataIsHisto -> snippets.lawCataIsHisto
  AnaIsApo -> snippets.lawAnaIsApo
  AnaIsFutu -> snippets.lawAnaIsFutu
  HyloIsCataAfterAna -> snippets.lawHyloIsCataAfterAna
  DynaIsHistoAfterAna -> snippets.lawDynaIsHistoAfterAna
  CataReflects -> snippets.lawCataReflects
  AnaReflects -> snippets.lawAnaReflects
  ParaReflects -> snippets.lawParaReflects
  ApoReflects -> snippets.lawApoReflects
  ZygoReflects -> snippets.lawZygoReflects
  GapoReflects -> snippets.lawGapoReflects
  HistoReflects -> snippets.lawHistoReflects
  FutuReflects -> snippets.lawFutuReflects
  CataIsGcata -> snippets.lawCataIsGcata
  ParaIsGcata -> snippets.lawParaIsGcata
  ZygoIsGcata -> snippets.lawZygoIsGcata
  HistoIsGcata -> snippets.lawHistoIsGcata
  AnaIsGana -> snippets.lawAnaIsGana
  ApoIsGana -> snippets.lawApoIsGana
  GapoIsGana -> snippets.lawGapoIsGana
  FutuIsGana -> snippets.lawFutuIsGana
