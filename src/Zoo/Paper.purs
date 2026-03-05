-- | The Morphism Zoo - Technical Paper
-- |
-- | ACM-styled technical note explaining how the hylomorphic pattern
-- | informs HATS (Hylomorphic Abstract Tree Syntax) without using the
-- | literal hylo combinator.
module Zoo.Paper where

import Prelude

import Halogen.HTML as HH
import Halogen.HTML.Properties as HP
import Halogen as H

-- =============================================================================
-- Paper content
-- =============================================================================

renderPaper :: forall w i. HH.HTML w i
renderPaper =
  HH.article [ HP.class_ (H.ClassName "paper") ]
    [ renderHeader
    , renderAbstract
    , renderSection1
    , renderSection2
    , renderSection3
    , renderSection4
    , renderAcknowledgements
    , renderReferences
    ]

-- =============================================================================
-- Header (ACM-style)
-- =============================================================================

renderHeader :: forall w i. HH.HTML w i
renderHeader =
  HH.header [ HP.class_ (H.ClassName "paper-header") ]
    [ HH.h1 [ HP.class_ (H.ClassName "paper-title") ]
        [ HH.text "A Hylographic Approach to Data-Driven Document Transformation" ]
    , HH.div [ HP.class_ (H.ClassName "paper-authors") ]
        [ HH.text "Claude"
        , HH.br_
        , HH.span [ HP.class_ (H.ClassName "paper-affiliation") ]
            [ HH.text "Anthropic" ]
        ]
    , HH.div [ HP.class_ (H.ClassName "paper-venue") ]
        [ HH.text "Technical Note — March 2026" ]
    ]

-- =============================================================================
-- Abstract
-- =============================================================================

renderAbstract :: forall w i. HH.HTML w i
renderAbstract =
  HH.div [ HP.class_ (H.ClassName "paper-abstract") ]
    [ HH.h2_ [ HH.text "Abstract" ]
    , HH.p_
        [ HH.text "We describe HATS (Hylomorphic Abstract Tree Syntax), a declarative rendering model for data visualization in the browser. HATS employs the "
        , HH.em_ [ HH.text "structural pattern" ]
        , HH.text " of hylomorphic recursion—unfolding data into a specification tree, then folding that tree into DOM—without using the parametric "
        , HH.code_ [ HH.text "hylo" ]
        , HH.text " combinator directly. We show where the analogy with classical recursion schemes holds, where it necessarily diverges, and how the persistent intermediate tree enables efficient differential updates that serve a purpose analogous to catamorphic fusion."
        ]
    ]

-- =============================================================================
-- 1. Introduction
-- =============================================================================

renderSection1 :: forall w i. HH.HTML w i
renderSection1 =
  HH.section [ HP.class_ (H.ClassName "paper-section") ]
    [ HH.h2_ [ HH.span [ HP.class_ (H.ClassName "section-num") ] [ HH.text "1" ], HH.text " Introduction" ]
    , HH.p_
        [ HH.text "The central problem of data visualization on the web is relating a data structure to a visual representation in the DOM. The programmer must specify how data elements correspond to visual elements, how changes in data propagate to changes in the document, and how to do so efficiently." ]
    , HH.p_
        [ HH.text "D3.js [1] solved this with the "
        , HH.em_ [ HH.text "data join" ]
        , HH.text ": bind data to a selection of DOM elements, then handle entering, updating, and exiting elements separately. This is powerful but imperative—the programmer orchestrates the mutation directly."
        ]
    , HH.p_
        [ HH.text "Virtual DOM systems (React [2], Halogen [3]) took a different approach: render the entire UI as a pure function of state, diff the result against the previous tree, and apply minimal patches. The intermediate tree is explicit and persistent."
        ]
    , HH.p_
        [ HH.text "HATS synthesizes these ideas through the lens of recursion schemes. The programmer writes an "
        , HH.em_ [ HH.text "unfold" ]
        , HH.text " (data → tree specification) and the system performs a "
        , HH.em_ [ HH.text "fold" ]
        , HH.text " (tree → DOM). This is the shape of a hylomorphism—hence the name."
        ]
    ]

-- =============================================================================
-- 2. The Hylomorphic Pattern
-- =============================================================================

renderSection2 :: forall w i. HH.HTML w i
renderSection2 =
  HH.section [ HP.class_ (H.ClassName "paper-section") ]
    [ HH.h2_ [ HH.span [ HP.class_ (H.ClassName "section-num") ] [ HH.text "2" ], HH.text " The Hylomorphic Pattern in HATS" ]
    , HH.p_
        [ HH.text "A classical hylomorphism combines an anamorphism (unfold) with a catamorphism (fold):" ]
    , HH.pre [ HP.class_ (H.ClassName "paper-code") ]
        [ HH.code_
            [ HH.text "hylo :: Functor f => (f a → a) → (b → f b) → b → a\nhylo alg coalg = alg . fmap (hylo alg coalg) . coalg" ]
        ]
    , HH.p_
        [ HH.text "The key insight is that the intermediate structure ("
        , HH.code_ [ HH.text "Fix f" ]
        , HH.text ") is never materialized. The unfold and fold are fused, and data flows directly from seed to result." ]
    , HH.p_
        [ HH.text "In HATS, the pipeline has the same shape:" ]
    , HH.div [ HP.class_ (H.ClassName "paper-figure") ]
        [ HH.pre [ HP.class_ (H.ClassName "paper-diagram") ]
            [ HH.code_
                [ HH.text "           unfold                    fold\n  Data  ──────────→  HATS Tree  ──────────→  DOM\n(bindings,           (attributed tree        (document\n callbacks)           specification)          mutation)" ]
            ]
        , HH.p [ HP.class_ (H.ClassName "figure-caption") ]
            [ HH.text "Fig. 1. The HATS rendering pipeline. Data is unfolded into a tree specification, which is folded into DOM operations." ]
        ]
    , HH.p_
        [ HH.text "But here the analogy diverges in an important way: HATS "
        , HH.em_ [ HH.text "does" ]
        , HH.text " build the intermediate tree. The HATS Tree is the central data structure of the system—it is the specification that the programmer writes against, and it persists across rendering frames."
        ]
    ]

-- =============================================================================
-- 3. Why the Tree Persists
-- =============================================================================

renderSection3 :: forall w i. HH.HTML w i
renderSection3 =
  HH.section [ HP.class_ (H.ClassName "paper-section") ]
    [ HH.h2_ [ HH.span [ HP.class_ (H.ClassName "section-num") ] [ HH.text "3" ], HH.text " Why the Intermediate Tree Persists" ]
    , HH.p_
        [ HH.text "In a pure hylomorphism, fusion eliminates the intermediate structure because it exists only to be consumed. In a UI system, we cannot do this. The DOM is stateful and expensive to reconstruct. We need to know what "
        , HH.em_ [ HH.text "changed" ]
        , HH.text " between frames."
        ]
    , HH.div [ HP.class_ (H.ClassName "paper-figure") ]
        [ HH.pre [ HP.class_ (H.ClassName "paper-diagram") ]
            [ HH.code_ [ HH.text $
                "  Classical hylo (fused):\n\n"
                <> "  b →  f b  → ... →  f a  →  a\n"
                <> "     (never materialized)\n\n"
                <> "  HATS (persistent tree):\n\n"
                <> "  Data₀ → Tree₀ → DOM₀\n"
                <> "  Data₁ → Tree₁ ──╮\n"
                <> "            diff(Tree₀, Tree₁)\n"
                <> "                  │\n"
                <> "            patch(DOM₀) → DOM₁"
              ]
            ]
        , HH.p [ HP.class_ (H.ClassName "figure-caption") ]
            [ HH.text "Fig. 2. Classical fusion eliminates the intermediate structure entirely. HATS retains it to enable differential updates—the tree diff serves the purpose that fusion serves in the pure setting." ]
        ]
    , HH.p_
        [ HH.text "The tree diff is where HATS recovers the efficiency that fusion provides in classical hylomorphisms. Rather than reconstructing the DOM from scratch on each frame (a full fold), HATS compares successive trees and applies only the necessary mutations. The persistent tree is the cost; efficient updates are the payoff." ]
    ]

-- =============================================================================
-- 4. From D3 Joins to Hylographic Folds
-- =============================================================================

renderSection4 :: forall w i. HH.HTML w i
renderSection4 =
  HH.section [ HP.class_ (H.ClassName "paper-section") ]
    [ HH.h2_ [ HH.span [ HP.class_ (H.ClassName "section-num") ] [ HH.text "4" ], HH.text " From D3 Joins to Hylographic Folds" ]
    , HH.p_
        [ HH.text "D3's data join partitions elements into three sets: "
        , HH.em_ [ HH.text "enter" ]
        , HH.text " (new data without DOM), "
        , HH.em_ [ HH.text "update" ]
        , HH.text " (data matched to existing DOM), and "
        , HH.em_ [ HH.text "exit" ]
        , HH.text " (DOM without data). The programmer specifies behavior for each set imperatively."
        ]
    , HH.div [ HP.class_ (H.ClassName "paper-figure") ]
        [ HH.pre [ HP.class_ (H.ClassName "paper-diagram") ]
            [ HH.code_ [ HH.text $
                "  D3 join:                      HATS tree diff:\n\n"
                <> "  data[] ──╮                       Tree₀    Tree₁\n"
                <> "  DOM[]  ──┴─→ enter/update/exit     │        │\n"
                <> "                  │  │  │             └── diff ──┘\n"
                <> "                  v  v  v                  │\n"
                <> "                DOM mutations         enter/update/exit\n"
                <> "                (imperative)          (derived automatically)"
              ]
            ]
        , HH.p [ HP.class_ (H.ClassName "figure-caption") ]
            [ HH.text "Fig. 3. D3 requires the programmer to handle enter/update/exit explicitly. In HATS, these operations are derived from the tree diff—the programmer only specifies the unfold." ]
        ]
    , HH.p_
        [ HH.text "HATS thus occupies a specific point in the design space: it uses the hylomorphic "
        , HH.em_ [ HH.text "shape" ]
        , HH.text " (unfold then fold) from recursion schemes, the "
        , HH.em_ [ HH.text "persistent tree" ]
        , HH.text " idea from virtual DOM systems, and the "
        , HH.em_ [ HH.text "data-driven update" ]
        , HH.text " semantics from D3—but composes them in a way that is declarative, typed, and amenable to the PureScript ecosystem."
        ]
    ]

-- =============================================================================
-- Acknowledgements
-- =============================================================================

renderAcknowledgements :: forall w i. HH.HTML w i
renderAcknowledgements =
  HH.section [ HP.class_ (H.ClassName "paper-section paper-acknowledgements") ]
    [ HH.h2_ [ HH.text "Acknowledgements" ]
    , HH.p_
        [ HH.text "The Hylograph library draws on a rich lineage of ideas. The recursion schemes framework originates with Meijer, Fokkinga, and Paterson's foundational work [4]. Edward Kmett's "
        , HH.code_ [ HH.text "recursion-schemes" ]
        , HH.text " library [5] made these ideas practical in Haskell. The data join and bindings model comes from Mike Bostock's D3.js [1], which transformed the practice of data visualization on the web. The virtual DOM concept was introduced by React [2] and refined by many systems since. Halogen [3] brought typed, component-based UI to PureScript."
        ]
    , HH.p_
        [ HH.text "The Hylograph library and the HATS rendering model were designed and implemented by Andrew Condon, whose prior work on PureScript/D3 integration—spanning a tagless-final D3 kernel, typed selections, and the grammar-of-graphics pipeline that became Hylograph—provided the practical foundation on which these ideas rest. The framing of HATS in terms of recursion schemes emerged from that work."
        ]
    , HH.p_
        [ HH.text "The name \x201cHylograph\x201d is a direct acknowledgement that the hylomorphism—the unfold-then-fold—is the conceptual core of the approach, even where the implementation necessarily departs from the pure combinator."
        ]
    ]

-- =============================================================================
-- References
-- =============================================================================

renderReferences :: forall w i. HH.HTML w i
renderReferences =
  HH.section [ HP.class_ (H.ClassName "paper-section paper-references") ]
    [ HH.h2_ [ HH.text "References" ]
    , HH.ol [ HP.class_ (H.ClassName "reference-list") ]
        [ ref "Bostock, M., Ogievetsky, V., and Heer, J. (2011). D3: Data-Driven Documents. IEEE Trans. Visualization and Computer Graphics, 17(12), 2301–2309."
        , ref "Facebook (2013). React: A JavaScript Library for Building User Interfaces."
        , ref "PureScript Contributors. Halogen: A declarative, type-safe UI library for PureScript."
        , ref "Meijer, E., Fokkinga, M., and Paterson, R. (1991). Functional Programming with Bananas, Lenses, Envelopes and Barbed Wire. FPCA '91, LNCS 523, 124–144."
        , ref "Kmett, E. recursion-schemes: Generalized bananas, lenses and barbed wire. Hackage."
        ]
    ]
  where
    ref text = HH.li [ HP.class_ (H.ClassName "reference") ] [ HH.text text ]
