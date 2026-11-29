-- | The anatomy room: the one machine beneath the generalised schemes.
-- |
-- | matryoshka builds a generalised fold from `gcata` and a distributive
-- | law, and a generalised unfold from `gana` and one. This room shows each
-- | fold and unfold written that way, as the code the test suite checks,
-- | and says honestly which of them matryoshka defines that way and which
-- | it defines directly, so that the equation is a theorem, tested.
module Zoo.Anatomy
  ( page
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Halogen.HTML as HH
import Halogen.HTML.Properties as HP
import Zoo.Exhibit (Exhibit)
import Zoo.Generated.Snippets (snippets)
import Zoo.Law (Definition(..), Law, Room(..), laws)
import Zoo.LawText (lawSnippet)
import Zoo.Museum (Navigation, backTo, prose, sidenav)
import Zoo.Route (Route(Cover))
import Zoo.Typeset (codeBlock, signature)

page :: forall action w. Navigation action -> Array Exhibit -> HH.HTML w action
page navigation exhibits =
  HH.main [ HP.class_ (HH.ClassName "chapter math-chapter anatomy-room") ]
    [ HH.div [ HP.class_ (HH.ClassName "museum-header") ]
        [ HH.span [ HP.class_ (HH.ClassName "museum-label") ] [ HH.text "The Anatomical Museum" ]
        , backTo Cover "back to the Zoo: the cover"
        ]
    , sidenav navigation exhibits Nothing
    , HH.div [ HP.class_ (HH.ClassName "math-page") ]
        ( [ HH.header [ HP.class_ (HH.ClassName "math-header") ]
              [ HH.h2 [ HP.class_ (HH.ClassName "math-title") ] [ HH.text "The Anatomy Room" ]
              , HH.p [ HP.class_ (HH.ClassName "math-tagline") ] [ HH.text "One machine beneath the folds, and its mirror beneath the unfolds" ]
              ]
          , HH.div [ HP.class_ (HH.ClassName "anatomy-machines") ]
              ( snippets.anatomyMachines.declarations <#> \declaration ->
                  HH.div [ HP.class_ (HH.ClassName "anatomy-machine") ]
                    [ signature declaration.body declaration.signature
                    , HH.p [ HP.class_ (HH.ClassName "step-annotation") ] (prose declaration.documentation)
                    ]
              )
          , HH.hr [ HP.class_ (HH.ClassName "math-rule") ]
          , HH.p [ HP.class_ (HH.ClassName "museum-note") ]
              [ HH.text "Below, each creature written as the machine and a distributive law. Every equation is checked by the test suite on the creature's example and on a hundred generated inputs. Under each, whether matryoshka 1.0.0 defines the scheme this way, or defines it directly so that the equation is a theorem about it." ]
          ]
            <> (equation <$> anatomyLaws)
        )
    ]
  where
  anatomyLaws = Array.mapMaybe definitionOf laws

  definitionOf :: Law -> Maybe { law :: Law, definition :: Definition }
  definitionOf law = case law.room of
    AnatomyRoom definition -> Just { law, definition }
    CoverRoom -> Nothing

  equation { law, definition } =
    HH.section [ HP.class_ (HH.ClassName "anatomy-equation") ]
      [ codeBlock "museum-code" (lawSnippet law.name)
      , HH.p [ HP.class_ (HH.ClassName ("anatomy-verdict anatomy-verdict--" <> verdictClass definition)) ]
          [ HH.text (verdict definition) ]
      ]

  verdict = case _ of
    DefinedThisWay -> "matryoshka defines it this way: this equation is its definition, checked here all the same."
    ProvedEqual -> "matryoshka defines it directly, not by the machine: this equation is a theorem, and the tests check it."

  verdictClass = case _ of
    DefinedThisWay -> "defined"
    ProvedEqual -> "proved"
