-- | The Morphism Zoo - Math Book View
-- |
-- | Tufte-inspired rendering of type substitution steps.
-- | Each morphism gets a page showing the usage code, general signature,
-- | and step-by-step specialization to a concrete example.
module Zoo.MathBook where

import Prelude

import Data.Array as Array
import Halogen.HTML as HH
import Halogen.HTML.Properties as HP
import Halogen as H
import Zoo.Substitutions (SubstitutionPage, Step)

-- =============================================================================
-- Render a full substitution page
-- =============================================================================

renderMathPage :: forall w i. SubstitutionPage -> HH.HTML w i
renderMathPage page =
  HH.div [ HP.class_ (H.ClassName "math-page") ]
    [ -- Header: small-caps title, italic tagline
      renderPageHeader page
    -- Usage code
    , HH.div [ HP.class_ (H.ClassName "math-section") ]
        [ HH.pre [ HP.class_ (H.ClassName "math-code") ]
            [ HH.code_ [ HH.text page.usageCode ] ]
        ]
    -- Thin rule
    , HH.hr [ HP.class_ (H.ClassName "math-rule") ]
    -- Substitution steps
    , renderSubstitutionBanner page
    , HH.div [ HP.class_ (H.ClassName "math-steps") ]
        (Array.mapWithIndex renderStep page.steps)
    -- Punchline
    , renderPunchline page.punchline
    ]

renderPageHeader :: forall w i. SubstitutionPage -> HH.HTML w i
renderPageHeader page =
  HH.header [ HP.class_ (H.ClassName "math-header") ]
    [ HH.h2 [ HP.class_ (H.ClassName "math-title") ]
        [ HH.text page.morphism ]
    , HH.p [ HP.class_ (H.ClassName "math-tagline") ]
        [ HH.text page.tagline ]
    , HH.p [ HP.class_ (H.ClassName "math-general") ]
        [ HH.code_ [ HH.text page.general ] ]
    ]

renderSubstitutionBanner :: forall w i. SubstitutionPage -> HH.HTML w i
renderSubstitutionBanner page =
  HH.div [ HP.class_ (H.ClassName "math-substitution-banner") ]
    [ HH.text page.example
    , HH.span [ HP.class_ (H.ClassName "banner-sep") ] [ HH.text "  |  " ]
    , HH.code [ HP.class_ (H.ClassName "banner-subs") ]
        [ HH.text page.substitutions ]
    ]

-- =============================================================================
-- Individual steps
-- =============================================================================

renderStep :: forall w i. Int -> Step -> HH.HTML w i
renderStep idx step =
  HH.div [ HP.class_ (H.ClassName "math-step") ]
    [ HH.div [ HP.class_ (H.ClassName "step-number") ]
        [ HH.text (show (idx + 1)) ]
    , HH.div [ HP.class_ (H.ClassName "step-content") ]
        [ HH.pre [ HP.class_ (H.ClassName "step-signature") ]
            [ HH.code_ [ HH.text step.signature ] ]
        , HH.p [ HP.class_ (H.ClassName "step-annotation") ]
            [ HH.text step.annotation ]
        ]
    ]

-- =============================================================================
-- Punchline
-- =============================================================================

renderPunchline :: forall w i. String -> HH.HTML w i
renderPunchline txt =
  HH.div [ HP.class_ (H.ClassName "math-punchline") ]
    [ HH.blockquote_
        [ HH.text txt ]
    ]
