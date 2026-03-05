-- | The Morphism Zoo - Comic Strip Rendering
-- |
-- | Each morphism gets a 5-page storybook with big, legible diagrams.
module Zoo.Render where

import Prelude

import Halogen.HTML as HH
import Halogen.HTML.Properties as HP

-- =============================================================================
-- Zoo Color Palette
-- =============================================================================

type Color = String

zooOrange :: Color
zooOrange = "#FF6B35"

zooTeal :: Color
zooTeal = "#00B4A0"

zooPurple :: Color
zooPurple = "#845EC2"

zooYellow :: Color
zooYellow = "#FFD93D"

zooPink :: Color
zooPink = "#FF78AE"

zooBlue :: Color
zooBlue = "#4D8BF5"

zooCharcoal :: Color
zooCharcoal = "#2D3436"

zooGreen :: Color
zooGreen = "#2ECC71"

-- =============================================================================
-- SVG Helpers
-- =============================================================================

svgNS :: String
svgNS = "http://www.w3.org/2000/svg"

svg :: forall r w i. Array (HH.IProp r i) -> Array (HH.HTML w i) -> HH.HTML w i
svg = HH.elementNS (HH.Namespace svgNS) (HH.ElemName "svg")

g :: forall r w i. Array (HH.IProp r i) -> Array (HH.HTML w i) -> HH.HTML w i
g = HH.elementNS (HH.Namespace svgNS) (HH.ElemName "g")

circle :: forall r w i. Array (HH.IProp r i) -> HH.HTML w i
circle props = HH.elementNS (HH.Namespace svgNS) (HH.ElemName "circle") props []

text :: forall r w i. Array (HH.IProp r i) -> Array (HH.HTML w i) -> HH.HTML w i
text = HH.elementNS (HH.Namespace svgNS) (HH.ElemName "text")

line :: forall r w i. Array (HH.IProp r i) -> HH.HTML w i
line props = HH.elementNS (HH.Namespace svgNS) (HH.ElemName "line") props []

path :: forall r w i. Array (HH.IProp r i) -> HH.HTML w i
path props = HH.elementNS (HH.Namespace svgNS) (HH.ElemName "path") props []

rect :: forall r w i. Array (HH.IProp r i) -> HH.HTML w i
rect props = HH.elementNS (HH.Namespace svgNS) (HH.ElemName "rect") props []

attr :: forall r i. String -> String -> HH.IProp r i
attr = \name val -> HP.attr (HH.AttrName name) val

-- =============================================================================
-- Page Layout Helpers
-- =============================================================================

-- | A comic panel with speech bubble and diagram
panel :: forall w i. String -> HH.HTML w i -> HH.HTML w i
panel speech diagram =
  HH.div [ HP.class_ (HH.ClassName "comic-panel") ]
    [ HH.div [ HP.class_ (HH.ClassName "speech-bubble") ] [ HH.text speech ]
    , diagram
    ]

-- =============================================================================
-- CATAMORPHISM Panels
-- =============================================================================

cataPanels :: forall w i. Array (HH.HTML w i)
cataPanels =
  [ panel "Meet our expression tree! It computes (2 × 3) + (10 - 2)." renderCataTree1
  , panel "Cata starts at the leaves. Numbers are easy - they're already values!" renderCataTree2
  , panel "Now the magic happens: 2 × 3 = 6, and 10 - 2 = 8!" renderCataTree3
  , panel "Finally: 6 + 8 = 14! We folded the whole tree into one value!" renderCataTree4
  ]

renderCataTree1 :: forall w i. HH.HTML w i
renderCataTree1 =
  svg [ attr "viewBox" "0 0 500 320", attr "class" "story-diagram" ]
    [ renderEdge 250.0 60.0 130.0 150.0
    , renderEdge 250.0 60.0 370.0 150.0
    , renderBigNode 250.0 60.0 40.0 zooOrange "+"
    , renderEdge 130.0 150.0 70.0 250.0
    , renderEdge 130.0 150.0 190.0 250.0
    , renderBigNode 130.0 150.0 35.0 zooOrange "×"
    , renderEdge 370.0 150.0 310.0 250.0
    , renderEdge 370.0 150.0 430.0 250.0
    , renderBigNode 370.0 150.0 35.0 zooOrange "-"
    , renderBigNode 70.0 250.0 30.0 zooTeal "2"
    , renderBigNode 190.0 250.0 30.0 zooTeal "3"
    , renderBigNode 310.0 250.0 30.0 zooTeal "10"
    , renderBigNode 430.0 250.0 30.0 zooTeal "2"
    ]

renderCataTree2 :: forall w i. HH.HTML w i
renderCataTree2 =
  svg [ attr "viewBox" "0 0 500 320", attr "class" "story-diagram" ]
    [ g [ attr "opacity" "0.3" ]
        [ renderEdge 250.0 60.0 130.0 150.0
        , renderEdge 250.0 60.0 370.0 150.0
        , renderBigNode 250.0 60.0 40.0 zooOrange "+"
        , renderEdge 130.0 150.0 70.0 250.0
        , renderEdge 130.0 150.0 190.0 250.0
        , renderBigNode 130.0 150.0 35.0 zooOrange "×"
        , renderEdge 370.0 150.0 310.0 250.0
        , renderEdge 370.0 150.0 430.0 250.0
        , renderBigNode 370.0 150.0 35.0 zooOrange "-"
        ]
    , renderGlowNode 70.0 250.0 30.0 zooTeal "2"
    , renderGlowNode 190.0 250.0 30.0 zooTeal "3"
    , renderGlowNode 310.0 250.0 30.0 zooTeal "10"
    , renderGlowNode 430.0 250.0 30.0 zooTeal "2"
    , renderUpArrow 70.0 295.0
    , renderUpArrow 190.0 295.0
    , renderUpArrow 310.0 295.0
    , renderUpArrow 430.0 295.0
    ]

renderCataTree3 :: forall w i. HH.HTML w i
renderCataTree3 =
  svg [ attr "viewBox" "0 0 500 320", attr "class" "story-diagram" ]
    [ g [ attr "opacity" "0.3" ]
        [ renderEdge 250.0 60.0 130.0 150.0
        , renderEdge 250.0 60.0 370.0 150.0
        , renderBigNode 250.0 60.0 40.0 zooOrange "+"
        ]
    , renderEdge 130.0 150.0 70.0 250.0
    , renderEdge 130.0 150.0 190.0 250.0
    , renderGlowNode 130.0 150.0 38.0 zooPink "6"
    , renderBigNode 70.0 250.0 28.0 zooTeal "2"
    , renderBigNode 190.0 250.0 28.0 zooTeal "3"
    , renderEdge 370.0 150.0 310.0 250.0
    , renderEdge 370.0 150.0 430.0 250.0
    , renderGlowNode 370.0 150.0 38.0 zooPink "8"
    , renderBigNode 310.0 250.0 28.0 zooTeal "10"
    , renderBigNode 430.0 250.0 28.0 zooTeal "2"
    , renderUpArrow 130.0 100.0
    , renderUpArrow 370.0 100.0
    ]

renderCataTree4 :: forall w i. HH.HTML w i
renderCataTree4 =
  svg [ attr "viewBox" "0 0 500 320", attr "class" "story-diagram" ]
    [ g [ attr "opacity" "0.2" ]
        [ renderEdge 250.0 60.0 130.0 150.0
        , renderEdge 250.0 60.0 370.0 150.0
        , renderEdge 130.0 150.0 70.0 250.0
        , renderEdge 130.0 150.0 190.0 250.0
        , renderEdge 370.0 150.0 310.0 250.0
        , renderEdge 370.0 150.0 430.0 250.0
        , renderBigNode 70.0 250.0 28.0 zooTeal "2"
        , renderBigNode 190.0 250.0 28.0 zooTeal "3"
        , renderBigNode 310.0 250.0 28.0 zooTeal "10"
        , renderBigNode 430.0 250.0 28.0 zooTeal "2"
        , renderBigNode 130.0 150.0 35.0 zooPink "6"
        , renderBigNode 370.0 150.0 35.0 zooPink "8"
        ]
    , renderGlowNode 250.0 60.0 55.0 zooPurple "14"
    , renderStar 180.0 40.0 zooYellow
    , renderStar 320.0 40.0 zooYellow
    , renderStar 250.0 130.0 zooYellow
    ]

-- =============================================================================
-- ANAMORPHISM Panels
-- =============================================================================

anaPanels :: forall w i. Array (HH.HTML w i)
anaPanels =
  [ panel "I'm the number 4. Watch me grow into a list!" renderAnaSeed
  , panel "The coalgebra looks at 4 and says: 'ConsF 4, then try 3!'" renderAnaStep1
  , panel "Each step adds an element and shrinks the seed by one." renderAnaStep2
  , panel "When seed hits 0, we stop with NilF. Our list is complete!" renderAnaFinal
  ]

renderAnaSeed :: forall w i. HH.HTML w i
renderAnaSeed =
  svg [ attr "viewBox" "0 0 500 250", attr "class" "story-diagram" ]
    [ renderGlowNode 250.0 120.0 60.0 zooYellow "4"
    , text [ attr "x" "250", attr "y" "210", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "24", attr "fill" zooCharcoal ]
        [ HH.text "seed" ]
    ]

renderAnaStep1 :: forall w i. HH.HTML w i
renderAnaStep1 =
  svg [ attr "viewBox" "0 0 500 250", attr "class" "story-diagram" ]
    [ renderGlowNode 120.0 120.0 45.0 zooBlue "4"
    , renderHorizArrow 175.0 120.0 245.0 120.0
    , renderBigNode 300.0 120.0 40.0 zooYellow "3"
    , text [ attr "x" "210", attr "y" "90", attr "text-anchor" "middle", attr "font-family" "'Courier New', monospace", attr "font-size" "16", attr "fill" zooCharcoal ]
        [ HH.text "ConsF" ]
    , text [ attr "x" "300", attr "y" "185", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "16", attr "fill" zooCharcoal ]
        [ HH.text "next seed" ]
    ]

renderAnaStep2 :: forall w i. HH.HTML w i
renderAnaStep2 =
  svg [ attr "viewBox" "0 0 500 250", attr "class" "story-diagram" ]
    [ renderGlowNode 70.0 120.0 35.0 zooBlue "4"
    , renderHorizArrow 110.0 120.0 150.0 120.0
    , renderBigNode 190.0 120.0 35.0 zooBlue "3"
    , renderHorizArrow 230.0 120.0 270.0 120.0
    , renderBigNode 310.0 120.0 35.0 zooBlue "2"
    , renderHorizArrow 350.0 120.0 390.0 120.0
    , renderBigNode 430.0 120.0 35.0 zooYellow "1"
    , text [ attr "x" "430", attr "y" "185", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "14", attr "fill" zooCharcoal ]
        [ HH.text "keep going..." ]
    ]

renderAnaFinal :: forall w i. HH.HTML w i
renderAnaFinal =
  svg [ attr "viewBox" "0 0 500 250", attr "class" "story-diagram" ]
    [ renderBigNode 60.0 120.0 32.0 zooBlue "4"
    , renderHorizArrow 97.0 120.0 123.0 120.0
    , renderBigNode 160.0 120.0 32.0 zooBlue "3"
    , renderHorizArrow 197.0 120.0 223.0 120.0
    , renderBigNode 260.0 120.0 32.0 zooBlue "2"
    , renderHorizArrow 297.0 120.0 323.0 120.0
    , renderBigNode 360.0 120.0 32.0 zooBlue "1"
    , renderHorizArrow 397.0 120.0 423.0 120.0
    , rect [ attr "x" "430", attr "y" "100", attr "width" "40", attr "height" "40", attr "fill" zooTeal, attr "stroke" zooCharcoal, attr "stroke-width" "3", attr "rx" "8" ]
    , text [ attr "x" "450", attr "y" "125", attr "text-anchor" "middle", attr "dominant-baseline" "central", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "16", attr "font-weight" "bold", attr "fill" "white" ]
        [ HH.text "[]" ]
    , text [ attr "x" "250", attr "y" "200", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "22", attr "fill" zooCharcoal ]
        [ HH.text "[4, 3, 2, 1]" ]
    , renderStar 100.0 70.0 zooYellow
    , renderStar 400.0 70.0 zooYellow
    ]

-- =============================================================================
-- HYLOMORPHISM Panels
-- =============================================================================

hyloPanels :: forall w i. Array (HH.HTML w i)
hyloPanels =
  [ panel "What's 4 factorial? Let's find out with hylo!" renderHyloChallenge
  , panel "We could unfold into a list, then fold with multiplication..." renderHyloConceptual
  , panel "But hylo is clever - it never builds the intermediate list!" renderHyloFused
  , panel "4! = 24. No list was harmed in this computation!" renderHyloResult
  ]

renderHyloChallenge :: forall w i. HH.HTML w i
renderHyloChallenge =
  svg [ attr "viewBox" "0 0 500 250", attr "class" "story-diagram" ]
    [ renderGlowNode 180.0 120.0 55.0 zooYellow "4"
    , text [ attr "x" "270", attr "y" "130", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "50", attr "fill" zooCharcoal ] [ HH.text "!" ]
    , text [ attr "x" "320", attr "y" "130", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "40", attr "fill" zooCharcoal ] [ HH.text "= ?" ]
    ]

renderHyloConceptual :: forall w i. HH.HTML w i
renderHyloConceptual =
  svg [ attr "viewBox" "0 0 500 280", attr "class" "story-diagram" ]
    [ renderBigNode 50.0 80.0 35.0 zooYellow "4"
    , renderHorizArrow 95.0 80.0 135.0 80.0
    , text [ attr "x" "115", attr "y" "60", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "14", attr "fill" zooOrange ] [ HH.text "ana" ]
    , g [ attr "opacity" "0.5" ]
        [ renderBigNode 175.0 80.0 25.0 zooBlue "4"
        , line [ attr "x1" "200", attr "y1" "80", attr "x2" "220", attr "y2" "80", attr "stroke" zooCharcoal, attr "stroke-width" "2" ]
        , renderBigNode 245.0 80.0 25.0 zooBlue "3"
        , line [ attr "x1" "270", attr "y1" "80", attr "x2" "290", attr "y2" "80", attr "stroke" zooCharcoal, attr "stroke-width" "2" ]
        , renderBigNode 315.0 80.0 25.0 zooBlue "2"
        , line [ attr "x1" "340", attr "y1" "80", attr "x2" "360", attr "y2" "80", attr "stroke" zooCharcoal, attr "stroke-width" "2" ]
        , renderBigNode 385.0 80.0 25.0 zooBlue "1"
        ]
    , renderHorizArrow 420.0 80.0 460.0 80.0
    , text [ attr "x" "440", attr "y" "60", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "14", attr "fill" zooPurple ] [ HH.text "cata" ]
    , text [ attr "x" "480", attr "y" "85", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "24", attr "fill" zooCharcoal ] [ HH.text "?" ]
    , text [ attr "x" "280", attr "y" "140", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "14", attr "font-style" "italic", attr "fill" zooCharcoal ] [ HH.text "(building an intermediate list)" ]
    , text [ attr "x" "250", attr "y" "220", attr "text-anchor" "middle", attr "font-family" "'Courier New', monospace", attr "font-size" "16", attr "fill" zooCharcoal ] [ HH.text "hylo = cata . ana" ]
    ]

renderHyloFused :: forall w i. HH.HTML w i
renderHyloFused =
  svg [ attr "viewBox" "0 0 500 250", attr "class" "story-diagram" ]
    [ renderGlowNode 100.0 100.0 45.0 zooYellow "4"
    , path [ attr "d" "M 155 100 C 220 40, 320 160, 385 100", attr "fill" "none", attr "stroke" zooPurple, attr "stroke-width" "5", attr "stroke-dasharray" "10,5" ]
    , text [ attr "x" "270", attr "y" "55", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "18", attr "fill" zooPurple ] [ HH.text "hylo magic!" ]
    , renderGlowNode 420.0 100.0 45.0 zooPurple "?"
    , g [ attr "opacity" "0.25" ]
        [ renderBigNode 180.0 180.0 18.0 zooBlue "4"
        , renderBigNode 220.0 180.0 18.0 zooBlue "3"
        , renderBigNode 260.0 180.0 18.0 zooBlue "2"
        , renderBigNode 300.0 180.0 18.0 zooBlue "1"
        ]
    , line [ attr "x1" "160", attr "y1" "165", attr "x2" "320", attr "y2" "195", attr "stroke" "#E74C3C", attr "stroke-width" "4" ]
    , line [ attr "x1" "160", attr "y1" "195", attr "x2" "320", attr "y2" "165", attr "stroke" "#E74C3C", attr "stroke-width" "4" ]
    , text [ attr "x" "240", attr "y" "230", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "14", attr "fill" "#E74C3C" ] [ HH.text "no intermediate!" ]
    ]

renderHyloResult :: forall w i. HH.HTML w i
renderHyloResult =
  svg [ attr "viewBox" "0 0 500 250", attr "class" "story-diagram" ]
    [ renderBigNode 120.0 110.0 40.0 zooYellow "4"
    , text [ attr "x" "200", attr "y" "120", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "45", attr "fill" zooCharcoal ] [ HH.text "!" ]
    , text [ attr "x" "240", attr "y" "120", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "45", attr "fill" zooCharcoal ] [ HH.text "=" ]
    , renderGlowNode 340.0 110.0 55.0 zooPurple "24"
    , renderStar 270.0 50.0 zooYellow
    , renderStar 410.0 50.0 zooYellow
    , renderStar 340.0 190.0 zooYellow
    , renderStar 420.0 140.0 zooPink
    , renderStar 260.0 150.0 zooPink
    , text [ attr "x" "250", attr "y" "220", attr "text-anchor" "middle", attr "font-family" "'Courier New', monospace", attr "font-size" "16", attr "fill" zooCharcoal ] [ HH.text "4 × 3 × 2 × 1 = 24" ]
    ]

-- =============================================================================
-- PARAMORPHISM Panels
-- =============================================================================

paraPanels :: forall w i. Array (HH.HTML w i)
paraPanels =
  [ panel "Para is like cata, but it remembers where it came from!" renderParaIntro
  , panel "Let's compute 'tails' - all suffixes of a list." renderParaExample
  , panel "At each step, we see BOTH the computed value AND the original tail!" renderParaProcess
  , panel "Para gives us memory - we can peek at the original structure!" renderParaResult
  ]

renderParaIntro :: forall w i. HH.HTML w i
renderParaIntro =
  svg [ attr "viewBox" "0 0 500 280", attr "class" "story-diagram" ]
    [ text [ attr "x" "250", attr "y" "40", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "20", attr "fill" zooCharcoal ] [ HH.text "cata sees:" ]
    , renderBigNode 150.0 100.0 35.0 zooPink "result"
    , text [ attr "x" "250", attr "y" "160", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "20", attr "fill" zooCharcoal ] [ HH.text "para sees:" ]
    , renderBigNode 120.0 220.0 35.0 zooPink "result"
    , text [ attr "x" "200", attr "y" "225", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "24", attr "fill" zooCharcoal ] [ HH.text "+" ]
    , renderBigNode 280.0 220.0 35.0 zooTeal "original"
    , renderStar 380.0 200.0 zooYellow
    , text [ attr "x" "400", attr "y" "230", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "14", attr "fill" zooCharcoal ] [ HH.text "bonus!" ]
    ]

renderParaExample :: forall w i. HH.HTML w i
renderParaExample =
  svg [ attr "viewBox" "0 0 500 280", attr "class" "story-diagram" ]
    [ text [ attr "x" "250", attr "y" "40", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "18", attr "fill" zooCharcoal ] [ HH.text "tails [1,2,3] = ?" ]
    , renderBigNode 100.0 120.0 30.0 zooBlue "1"
    , renderHorizArrow 135.0 120.0 165.0 120.0
    , renderBigNode 200.0 120.0 30.0 zooBlue "2"
    , renderHorizArrow 235.0 120.0 265.0 120.0
    , renderBigNode 300.0 120.0 30.0 zooBlue "3"
    , renderHorizArrow 335.0 120.0 365.0 120.0
    , rect [ attr "x" "375", attr "y" "105", attr "width" "30", attr "height" "30", attr "fill" zooTeal, attr "stroke" zooCharcoal, attr "stroke-width" "2", attr "rx" "5" ]
    , text [ attr "x" "390", attr "y" "125", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "14", attr "fill" "white" ] [ HH.text "[]" ]
    , text [ attr "x" "250", attr "y" "200", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "16", attr "fill" zooCharcoal ] [ HH.text "We want: [[1,2,3], [2,3], [3], []]" ]
    ]

renderParaProcess :: forall w i. HH.HTML w i
renderParaProcess =
  svg [ attr "viewBox" "0 0 500 300", attr "class" "story-diagram" ]
    [ text [ attr "x" "250", attr "y" "30", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "16", attr "fill" zooCharcoal ] [ HH.text "At element 2, para sees:" ]
    , text [ attr "x" "100", attr "y" "80", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "14", attr "fill" zooPink ] [ HH.text "computed:" ]
    , text [ attr "x" "100", attr "y" "110", attr "font-family" "'Courier New', monospace", attr "font-size" "14", attr "fill" zooCharcoal ] [ HH.text "[[3], []]" ]
    , text [ attr "x" "300", attr "y" "80", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "14", attr "fill" zooTeal ] [ HH.text "original tail:" ]
    , text [ attr "x" "300", attr "y" "110", attr "font-family" "'Courier New', monospace", attr "font-size" "14", attr "fill" zooCharcoal ] [ HH.text "[3]" ]
    , line [ attr "x1" "50", attr "y1" "140", attr "x2" "450", attr "y2" "140", attr "stroke" zooCharcoal, attr "stroke-width" "2", attr "stroke-dasharray" "5,5" ]
    , text [ attr "x" "250", attr "y" "180", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "16", attr "fill" zooCharcoal ] [ HH.text "So we can build [2,3] from the original!" ]
    , renderGlowNode 250.0 240.0 40.0 zooGreen "[2,3]"
    ]

renderParaResult :: forall w i. HH.HTML w i
renderParaResult =
  svg [ attr "viewBox" "0 0 500 280", attr "class" "story-diagram" ]
    [ text [ attr "x" "250", attr "y" "50", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "20", attr "fill" zooCharcoal ] [ HH.text "tails [1,2,3] =" ]
    , text [ attr "x" "250", attr "y" "120", attr "text-anchor" "middle", attr "font-family" "'Courier New', monospace", attr "font-size" "22", attr "fill" zooPurple ] [ HH.text "[[1,2,3], [2,3], [3], []]" ]
    , renderStar 80.0 100.0 zooYellow
    , renderStar 420.0 100.0 zooYellow
    , text [ attr "x" "250", attr "y" "200", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "16", attr "fill" zooCharcoal ] [ HH.text "Para remembers the original structure!" ]
    ]

-- =============================================================================
-- APOMORPHISM Panels
-- =============================================================================

apoPanels :: forall w i. Array (HH.HTML w i)
apoPanels =
  [ panel "Apo is like ana, but it can take shortcuts!" renderApoIntro
  , panel "Let's insert 5 into a sorted list [2, 4, 7, 9]." renderApoExample
  , panel "When we find the spot, we don't need to rebuild the rest!" renderApoProcess
  , panel "Apo can return 'done, use this subtree' or 'keep going'!" renderApoResult
  ]

renderApoIntro :: forall w i. HH.HTML w i
renderApoIntro =
  svg [ attr "viewBox" "0 0 500 280", attr "class" "story-diagram" ]
    [ text [ attr "x" "250", attr "y" "40", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "18", attr "fill" zooCharcoal ] [ HH.text "ana must rebuild everything:" ]
    , g [ attr "transform" "translate(50, 60)" ]
        [ renderBigNode 50.0 40.0 25.0 zooBlue "a"
        , renderHorizArrow 80.0 40.0 110.0 40.0
        , renderBigNode 140.0 40.0 25.0 zooBlue "b"
        , renderHorizArrow 170.0 40.0 200.0 40.0
        , renderBigNode 230.0 40.0 25.0 zooBlue "c"
        , renderHorizArrow 260.0 40.0 290.0 40.0
        , text [ attr "x" "320", attr "y" "45", attr "font-size" "20" ] [ HH.text "..." ]
        ]
    , text [ attr "x" "250", attr "y" "150", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "18", attr "fill" zooCharcoal ] [ HH.text "apo can say 'stop, reuse this!':" ]
    , g [ attr "transform" "translate(50, 170)" ]
        [ renderBigNode 50.0 40.0 25.0 zooBlue "a"
        , renderHorizArrow 80.0 40.0 110.0 40.0
        , renderGlowNode 160.0 40.0 35.0 zooGreen "reuse!"
        ]
    ]

renderApoExample :: forall w i. HH.HTML w i
renderApoExample =
  svg [ attr "viewBox" "0 0 500 280", attr "class" "story-diagram" ]
    [ text [ attr "x" "250", attr "y" "40", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "18", attr "fill" zooCharcoal ] [ HH.text "insert 5 into [2, 4, 7, 9]" ]
    , renderBigNode 80.0 120.0 28.0 zooBlue "2"
    , renderHorizArrow 113.0 120.0 147.0 120.0
    , renderBigNode 180.0 120.0 28.0 zooBlue "4"
    , renderHorizArrow 213.0 120.0 247.0 120.0
    , renderBigNode 280.0 120.0 28.0 zooBlue "7"
    , renderHorizArrow 313.0 120.0 347.0 120.0
    , renderBigNode 380.0 120.0 28.0 zooBlue "9"
    , renderHorizArrow 413.0 120.0 447.0 120.0
    , rect [ attr "x" "455", attr "y" "105", attr "width" "30", attr "height" "30", attr "fill" zooTeal, attr "stroke" zooCharcoal, attr "stroke-width" "2", attr "rx" "5" ]
    , renderGlowNode 250.0 200.0 35.0 zooYellow "5"
    , text [ attr "x" "310", attr "y" "210", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "16", attr "fill" zooCharcoal ] [ HH.text "goes here!" ]
    ]

renderApoProcess :: forall w i. HH.HTML w i
renderApoProcess =
  svg [ attr "viewBox" "0 0 500 280", attr "class" "story-diagram" ]
    [ text [ attr "x" "250", attr "y" "35", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "16", attr "fill" zooCharcoal ] [ HH.text "2 < 5? Keep going... 4 < 5? Keep going..." ]
    , renderBigNode 80.0 100.0 25.0 zooPink "2"
    , renderHorizArrow 110.0 100.0 140.0 100.0
    , renderBigNode 170.0 100.0 25.0 zooPink "4"
    , renderHorizArrow 200.0 100.0 230.0 100.0
    , text [ attr "x" "250", attr "y" "130", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "18", attr "fill" zooCharcoal ] [ HH.text "7 > 5! Insert here!" ]
    , renderGlowNode 310.0 100.0 30.0 zooYellow "5"
    , renderHorizArrow 345.0 100.0 375.0 100.0
    , g [ attr "opacity" "0.6" ]
        [ rect [ attr "x" "385", attr "y" "80", attr "width" "100", attr "height" "40", attr "fill" zooGreen, attr "stroke" zooCharcoal, attr "stroke-width" "3", attr "rx" "10" ]
        , text [ attr "x" "435", attr "y" "105", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "14", attr "fill" "white" ] [ HH.text "[7,9]" ]
        ]
    , text [ attr "x" "435", attr "y" "150", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "12", attr "fill" zooGreen ] [ HH.text "reused!" ]
    , line [ attr "x1" "50", attr "y1" "180", attr "x2" "450", attr "y2" "180", attr "stroke" zooCharcoal, attr "stroke-width" "2", attr "stroke-dasharray" "5,5" ]
    , text [ attr "x" "250", attr "y" "220", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "16", attr "fill" zooCharcoal ] [ HH.text "No need to rebuild [7,9] - just reuse it!" ]
    ]

renderApoResult :: forall w i. HH.HTML w i
renderApoResult =
  svg [ attr "viewBox" "0 0 500 280", attr "class" "story-diagram" ]
    [ text [ attr "x" "250", attr "y" "50", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "20", attr "fill" zooCharcoal ] [ HH.text "Result: [2, 4, 5, 7, 9]" ]
    , renderBigNode 80.0 130.0 28.0 zooBlue "2"
    , renderHorizArrow 113.0 130.0 147.0 130.0
    , renderBigNode 180.0 130.0 28.0 zooBlue "4"
    , renderHorizArrow 213.0 130.0 247.0 130.0
    , renderGlowNode 280.0 130.0 28.0 zooYellow "5"
    , renderHorizArrow 313.0 130.0 347.0 130.0
    , renderBigNode 380.0 130.0 28.0 zooBlue "7"
    , renderHorizArrow 413.0 130.0 447.0 130.0
    , renderBigNode 480.0 130.0 28.0 zooBlue "9"
    , renderStar 150.0 80.0 zooYellow
    , renderStar 350.0 80.0 zooYellow
    , text [ attr "x" "250", attr "y" "220", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "16", attr "fill" zooCharcoal ] [ HH.text "Efficient insertion with early exit!" ]
    ]

-- =============================================================================
-- HISTOMORPHISM Panels
-- =============================================================================

histoPanels :: forall w i. Array (HH.HTML w i)
histoPanels =
  [ panel "Histo remembers ALL previous results, not just the last one!" renderHistoIntro
  , panel "Perfect for Fibonacci! We need fib(n-1) AND fib(n-2)." renderHistoExample
  , panel "Histo carries a 'cofree comonad' - a history of all results!" renderHistoProcess
  , panel "With full history, we can look back as far as we need!" renderHistoResult
  ]

renderHistoIntro :: forall w i. HH.HTML w i
renderHistoIntro =
  svg [ attr "viewBox" "0 0 500 280", attr "class" "story-diagram" ]
    [ text [ attr "x" "250", attr "y" "40", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "18", attr "fill" zooCharcoal ] [ HH.text "cata sees immediate children:" ]
    , renderBigNode 200.0 90.0 30.0 zooPink "a"
    , renderBigNode 300.0 90.0 30.0 zooPink "b"
    , text [ attr "x" "250", attr "y" "160", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "18", attr "fill" zooCharcoal ] [ HH.text "histo sees EVERYTHING:" ]
    , renderBigNode 100.0 220.0 25.0 zooPink "a"
    , renderBigNode 180.0 220.0 25.0 zooPink "b"
    , renderBigNode 260.0 220.0 25.0 zooPink "c"
    , renderBigNode 340.0 220.0 25.0 zooPink "d"
    , renderBigNode 420.0 220.0 25.0 zooPink "..."
    , path [ attr "d" "M 100 195 Q 260 170 420 195", attr "fill" "none", attr "stroke" zooYellow, attr "stroke-width" "3" ]
    , text [ attr "x" "260", attr "y" "165", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "14", attr "fill" zooYellow ] [ HH.text "full history!" ]
    ]

renderHistoExample :: forall w i. HH.HTML w i
renderHistoExample =
  svg [ attr "viewBox" "0 0 500 280", attr "class" "story-diagram" ]
    [ text [ attr "x" "250", attr "y" "40", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "18", attr "fill" zooCharcoal ] [ HH.text "Fibonacci: fib(n) = fib(n-1) + fib(n-2)" ]
    , text [ attr "x" "250", attr "y" "100", attr "text-anchor" "middle", attr "font-family" "'Courier New', monospace", attr "font-size" "16", attr "fill" zooCharcoal ] [ HH.text "0, 1, 1, 2, 3, 5, 8, 13, 21..." ]
    , text [ attr "x" "250", attr "y" "160", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "16", attr "fill" zooCharcoal ] [ HH.text "To compute fib(5), we need:" ]
    , renderGlowNode 180.0 220.0 35.0 zooBlue "fib(4)"
    , text [ attr "x" "250", attr "y" "225", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "24", attr "fill" zooCharcoal ] [ HH.text "+" ]
    , renderGlowNode 320.0 220.0 35.0 zooBlue "fib(3)"
    ]

renderHistoProcess :: forall w i. HH.HTML w i
renderHistoProcess =
  svg [ attr "viewBox" "0 0 500 280", attr "class" "story-diagram" ]
    [ text [ attr "x" "250", attr "y" "35", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "16", attr "fill" zooCharcoal ] [ HH.text "The history chain (Cofree):" ]
    , renderBigNode 70.0 100.0 28.0 zooPink "0"
    , line [ attr "x1" "98", attr "y1" "100", attr "x2" "122", attr "y2" "100", attr "stroke" zooCharcoal, attr "stroke-width" "2" ]
    , renderBigNode 150.0 100.0 28.0 zooPink "1"
    , line [ attr "x1" "178", attr "y1" "100", attr "x2" "202", attr "y2" "100", attr "stroke" zooCharcoal, attr "stroke-width" "2" ]
    , renderBigNode 230.0 100.0 28.0 zooPink "1"
    , line [ attr "x1" "258", attr "y1" "100", attr "x2" "282", attr "y2" "100", attr "stroke" zooCharcoal, attr "stroke-width" "2" ]
    , renderBigNode 310.0 100.0 28.0 zooPink "2"
    , line [ attr "x1" "338", attr "y1" "100", attr "x2" "362", attr "y2" "100", attr "stroke" zooCharcoal, attr "stroke-width" "2" ]
    , renderGlowNode 390.0 100.0 28.0 zooPink "3"
    , line [ attr "x1" "418", attr "y1" "100", attr "x2" "442", attr "y2" "100", attr "stroke" zooCharcoal, attr "stroke-width" "2" ]
    , text [ attr "x" "460", attr "y" "105", attr "font-size" "20" ] [ HH.text "?" ]
    , text [ attr "x" "70", attr "y" "145", attr "text-anchor" "middle", attr "font-size" "12" ] [ HH.text "fib(0)" ]
    , text [ attr "x" "150", attr "y" "145", attr "text-anchor" "middle", attr "font-size" "12" ] [ HH.text "fib(1)" ]
    , text [ attr "x" "230", attr "y" "145", attr "text-anchor" "middle", attr "font-size" "12" ] [ HH.text "fib(2)" ]
    , text [ attr "x" "310", attr "y" "145", attr "text-anchor" "middle", attr "font-size" "12" ] [ HH.text "fib(3)" ]
    , text [ attr "x" "390", attr "y" "145", attr "text-anchor" "middle", attr "font-size" "12" ] [ HH.text "fib(4)" ]
    , text [ attr "x" "460", attr "y" "145", attr "text-anchor" "middle", attr "font-size" "12" ] [ HH.text "fib(5)" ]
    , path [ attr "d" "M 460 170 Q 420 200 390 175", attr "fill" "none", attr "stroke" zooYellow, attr "stroke-width" "3", attr "marker-end" "url(#arrow)" ]
    , path [ attr "d" "M 460 175 Q 380 220 310 150", attr "fill" "none", attr "stroke" zooYellow, attr "stroke-width" "3", attr "marker-end" "url(#arrow)" ]
    , text [ attr "x" "250", attr "y" "240", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "14", attr "fill" zooCharcoal ] [ HH.text "We can reach back to fib(4)=3 and fib(3)=2!" ]
    ]

renderHistoResult :: forall w i. HH.HTML w i
renderHistoResult =
  svg [ attr "viewBox" "0 0 500 280", attr "class" "story-diagram" ]
    [ text [ attr "x" "250", attr "y" "50", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "20", attr "fill" zooCharcoal ] [ HH.text "fib(5) = 3 + 2 = 5" ]
    , renderBigNode 180.0 130.0 40.0 zooPink "3"
    , text [ attr "x" "250", attr "y" "140", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "30", attr "fill" zooCharcoal ] [ HH.text "+" ]
    , renderBigNode 320.0 130.0 40.0 zooPink "2"
    , text [ attr "x" "400", attr "y" "140", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "30", attr "fill" zooCharcoal ] [ HH.text "=" ]
    , renderGlowNode 450.0 130.0 40.0 zooPurple "5"
    , renderStar 130.0 100.0 zooYellow
    , renderStar 370.0 100.0 zooYellow
    , text [ attr "x" "250", attr "y" "230", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "16", attr "fill" zooCharcoal ] [ HH.text "Histo: perfect for dynamic programming!" ]
    ]

-- =============================================================================
-- FUTUMORPHISM Panels
-- =============================================================================

futuPanels :: forall w i. Array (HH.HTML w i)
futuPanels =
  [ panel "Futu can unfold MULTIPLE layers at once!" renderFutuIntro
  , panel "Let's generate pairs: 1,1,2,2,3,3,4,4..." renderFutuExample
  , panel "Futu uses 'Free' - it can yield many layers before recursing!" renderFutuProcess
  , panel "Each step produces TWO elements, not just one!" renderFutuResult
  ]

renderFutuIntro :: forall w i. HH.HTML w i
renderFutuIntro =
  svg [ attr "viewBox" "0 0 500 280", attr "class" "story-diagram" ]
    [ text [ attr "x" "250", attr "y" "40", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "18", attr "fill" zooCharcoal ] [ HH.text "ana produces one layer:" ]
    , renderBigNode 200.0 90.0 30.0 zooBlue "x"
    , renderHorizArrow 235.0 90.0 280.0 90.0
    , text [ attr "x" "310", attr "y" "95", attr "font-size" "20" ] [ HH.text "..." ]
    , text [ attr "x" "250", attr "y" "160", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "18", attr "fill" zooCharcoal ] [ HH.text "futu can produce MANY layers:" ]
    , renderBigNode 140.0 220.0 30.0 zooBlue "x"
    , renderHorizArrow 175.0 220.0 205.0 220.0
    , renderBigNode 240.0 220.0 30.0 zooBlue "y"
    , renderHorizArrow 275.0 220.0 305.0 220.0
    , renderBigNode 340.0 220.0 30.0 zooBlue "z"
    , renderHorizArrow 375.0 220.0 405.0 220.0
    , text [ attr "x" "430", attr "y" "225", attr "font-size" "20" ] [ HH.text "..." ]
    , path [ attr "d" "M 140 185 L 340 185", attr "fill" "none", attr "stroke" zooYellow, attr "stroke-width" "3" ]
    , text [ attr "x" "240", attr "y" "175", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "12", attr "fill" zooYellow ] [ HH.text "one step!" ]
    ]

renderFutuExample :: forall w i. HH.HTML w i
renderFutuExample =
  svg [ attr "viewBox" "0 0 500 280", attr "class" "story-diagram" ]
    [ text [ attr "x" "250", attr "y" "40", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "18", attr "fill" zooCharcoal ] [ HH.text "Generate: 1,1,2,2,3,3,4,4..." ]
    , text [ attr "x" "250", attr "y" "100", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "16", attr "fill" zooCharcoal ] [ HH.text "With ana, we'd need complex state." ]
    , text [ attr "x" "250", attr "y" "160", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "16", attr "fill" zooCharcoal ] [ HH.text "With futu, we emit TWO at a time!" ]
    , g [ attr "transform" "translate(100, 180)" ]
        [ renderGlowNode 50.0 50.0 30.0 zooBlue "1"
        , renderGlowNode 120.0 50.0 30.0 zooBlue "1"
        , path [ attr "d" "M 50 15 L 120 15", attr "fill" "none", attr "stroke" zooYellow, attr "stroke-width" "3" ]
        , text [ attr "x" "85", attr "y" "10", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "12", attr "fill" zooYellow ] [ HH.text "pair!" ]
        , renderHorizArrow 155.0 50.0 195.0 50.0
        , renderBigNode 230.0 50.0 25.0 zooPink "2"
        , renderBigNode 280.0 50.0 25.0 zooPink "2"
        , text [ attr "x" "320", attr "y" "55", attr "font-size" "20" ] [ HH.text "..." ]
        ]
    ]

renderFutuProcess :: forall w i. HH.HTML w i
renderFutuProcess =
  svg [ attr "viewBox" "0 0 500 280", attr "class" "story-diagram" ]
    [ text [ attr "x" "250", attr "y" "35", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "16", attr "fill" zooCharcoal ] [ HH.text "Futu uses Free to return multiple layers:" ]
    , text [ attr "x" "100", attr "y" "90", attr "font-family" "'Courier New', monospace", attr "font-size" "14", attr "fill" zooCharcoal ] [ HH.text "Free ConsF 1" ]
    , text [ attr "x" "100", attr "y" "115", attr "font-family" "'Courier New', monospace", attr "font-size" "14", attr "fill" zooCharcoal ] [ HH.text "  (Free ConsF 1" ]
    , text [ attr "x" "100", attr "y" "140", attr "font-family" "'Courier New', monospace", attr "font-size" "14", attr "fill" zooCharcoal ] [ HH.text "    (Pure 2))" ]
    , text [ attr "x" "350", attr "y" "100", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "14", attr "fill" zooCharcoal ] [ HH.text "Two 1s, then" ]
    , text [ attr "x" "350", attr "y" "125", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "14", attr "fill" zooCharcoal ] [ HH.text "recurse with 2!" ]
    , line [ attr "x1" "50", attr "y1" "170", attr "x2" "450", attr "y2" "170", attr "stroke" zooCharcoal, attr "stroke-width" "2", attr "stroke-dasharray" "5,5" ]
    , renderBigNode 100.0 220.0 28.0 zooBlue "1"
    , renderBigNode 160.0 220.0 28.0 zooBlue "1"
    , renderHorizArrow 193.0 220.0 227.0 220.0
    , renderBigNode 260.0 220.0 28.0 zooBlue "2"
    , renderBigNode 320.0 220.0 28.0 zooBlue "2"
    , renderHorizArrow 353.0 220.0 387.0 220.0
    , text [ attr "x" "420", attr "y" "225", attr "font-size" "20" ] [ HH.text "..." ]
    ]

renderFutuResult :: forall w i. HH.HTML w i
renderFutuResult =
  svg [ attr "viewBox" "0 0 500 280", attr "class" "story-diagram" ]
    [ text [ attr "x" "250", attr "y" "50", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "20", attr "fill" zooCharcoal ] [ HH.text "pairs 4 = [1,1,2,2,3,3,4,4]" ]
    , renderBigNode 60.0 130.0 25.0 zooBlue "1"
    , renderBigNode 110.0 130.0 25.0 zooBlue "1"
    , renderBigNode 170.0 130.0 25.0 zooBlue "2"
    , renderBigNode 220.0 130.0 25.0 zooBlue "2"
    , renderBigNode 280.0 130.0 25.0 zooBlue "3"
    , renderBigNode 330.0 130.0 25.0 zooBlue "3"
    , renderBigNode 390.0 130.0 25.0 zooBlue "4"
    , renderBigNode 440.0 130.0 25.0 zooBlue "4"
    , renderStar 140.0 80.0 zooYellow
    , renderStar 360.0 80.0 zooYellow
    , text [ attr "x" "250", attr "y" "210", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "16", attr "fill" zooCharcoal ] [ HH.text "Futu: chunked generation made easy!" ]
    ]

-- =============================================================================
-- ZYGOMORPHISM Panels
-- =============================================================================

zygoPanels :: forall w i. Array (HH.HTML w i)
zygoPanels =
  [ panel "Zygo runs TWO folds in parallel - one helps the other!" renderZygoIntro
  , panel "Is this list a palindrome? We need length AND equality checks." renderZygoExample
  , panel "Helper fold counts length, main fold checks both ends!" renderZygoProcess
  , panel "Two folds cooperating: the power of zygomorphism!" renderZygoResult
  ]

renderZygoIntro :: forall w i. HH.HTML w i
renderZygoIntro =
  svg [ attr "viewBox" "0 0 500 280", attr "class" "story-diagram" ]
    [ text [ attr "x" "250", attr "y" "40", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "18", attr "fill" zooCharcoal ] [ HH.text "Two algebras working together:" ]
    , text [ attr "x" "150", attr "y" "100", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "16", attr "fill" zooOrange ] [ HH.text "Helper Fold" ]
    , renderBigNode 150.0 150.0 35.0 zooOrange "h"
    , text [ attr "x" "350", attr "y" "100", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "16", attr "fill" zooPurple ] [ HH.text "Main Fold" ]
    , renderBigNode 350.0 150.0 35.0 zooPurple "m"
    , path [ attr "d" "M 190 150 C 230 120, 270 120, 310 150", attr "fill" "none", attr "stroke" zooYellow, attr "stroke-width" "4", attr "marker-end" "url(#arrow)" ]
    , text [ attr "x" "250", attr "y" "115", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "14", attr "fill" zooYellow ] [ HH.text "informs" ]
    , text [ attr "x" "250", attr "y" "230", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "16", attr "fill" zooCharcoal ] [ HH.text "Main sees helper's result at each step!" ]
    ]

renderZygoExample :: forall w i. HH.HTML w i
renderZygoExample =
  svg [ attr "viewBox" "0 0 500 280", attr "class" "story-diagram" ]
    [ text [ attr "x" "250", attr "y" "40", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "18", attr "fill" zooCharcoal ] [ HH.text "isPalindrome [1,2,1] = ?" ]
    , renderBigNode 150.0 120.0 30.0 zooBlue "1"
    , renderHorizArrow 185.0 120.0 215.0 120.0
    , renderBigNode 250.0 120.0 30.0 zooBlue "2"
    , renderHorizArrow 285.0 120.0 315.0 120.0
    , renderBigNode 350.0 120.0 30.0 zooBlue "1"
    , text [ attr "x" "250", attr "y" "200", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "16", attr "fill" zooCharcoal ] [ HH.text "Helper: count length" ]
    , text [ attr "x" "250", attr "y" "230", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "16", attr "fill" zooCharcoal ] [ HH.text "Main: check first = last" ]
    ]

renderZygoProcess :: forall w i. HH.HTML w i
renderZygoProcess =
  svg [ attr "viewBox" "0 0 500 300", attr "class" "story-diagram" ]
    [ text [ attr "x" "250", attr "y" "30", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "14", attr "fill" zooCharcoal ] [ HH.text "Processing [1, 2, 1]:" ]
    , text [ attr "x" "80", attr "y" "70", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "14", attr "fill" zooOrange ] [ HH.text "helper" ]
    , text [ attr "x" "80", attr "y" "95", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "12", attr "fill" zooCharcoal ] [ HH.text "(length)" ]
    , renderBigNode 180.0 80.0 25.0 zooOrange "3"
    , renderBigNode 260.0 80.0 25.0 zooOrange "2"
    , renderBigNode 340.0 80.0 25.0 zooOrange "1"
    , renderBigNode 420.0 80.0 25.0 zooOrange "0"
    , text [ attr "x" "80", attr "y" "160", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "14", attr "fill" zooPurple ] [ HH.text "main" ]
    , text [ attr "x" "80", attr "y" "185", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "12", attr "fill" zooCharcoal ] [ HH.text "(check)" ]
    , renderBigNode 180.0 170.0 25.0 zooPurple "?"
    , renderBigNode 260.0 170.0 25.0 zooPurple "?"
    , renderBigNode 340.0 170.0 25.0 zooPurple "T"
    , renderBigNode 420.0 170.0 25.0 zooPurple "T"
    , path [ attr "d" "M 180 105 L 180 140", attr "fill" "none", attr "stroke" zooYellow, attr "stroke-width" "2", attr "marker-end" "url(#arrow)" ]
    , path [ attr "d" "M 260 105 L 260 140", attr "fill" "none", attr "stroke" zooYellow, attr "stroke-width" "2", attr "marker-end" "url(#arrow)" ]
    , text [ attr "x" "250", attr "y" "250", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "14", attr "fill" zooCharcoal ] [ HH.text "Main uses length to know when to compare!" ]
    ]

renderZygoResult :: forall w i. HH.HTML w i
renderZygoResult =
  svg [ attr "viewBox" "0 0 500 280", attr "class" "story-diagram" ]
    [ text [ attr "x" "250", attr "y" "50", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "20", attr "fill" zooCharcoal ] [ HH.text "isPalindrome [1,2,1] = True!" ]
    , renderBigNode 150.0 130.0 35.0 zooBlue "1"
    , text [ attr "x" "200", attr "y" "135", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "24", attr "fill" zooCharcoal ] [ HH.text "=" ]
    , renderBigNode 250.0 130.0 35.0 zooBlue "1"
    , text [ attr "x" "310", attr "y" "135", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "24", attr "fill" zooGreen ] [ HH.text "✓" ]
    , renderGlowNode 400.0 130.0 40.0 zooGreen "T"
    , renderStar 100.0 100.0 zooYellow
    , renderStar 450.0 100.0 zooYellow
    , text [ attr "x" "250", attr "y" "220", attr "text-anchor" "middle", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" "16", attr "fill" zooCharcoal ] [ HH.text "Zygo: two heads are better than one!" ]
    ]

-- =============================================================================
-- Shared Rendering Primitives
-- =============================================================================

renderBigNode :: forall w i. Number -> Number -> Number -> Color -> String -> HH.HTML w i
renderBigNode x y r color label =
  g []
    [ circle [ attr "cx" (show x), attr "cy" (show y), attr "r" (show r), attr "fill" color, attr "stroke" zooCharcoal, attr "stroke-width" "3" ]
    , text [ attr "x" (show x), attr "y" (show y), attr "text-anchor" "middle", attr "dominant-baseline" "central", attr "font-family" "'Comic Sans MS', cursive", attr "font-size" (show (r * 0.85)), attr "font-weight" "bold", attr "fill" (if color == zooYellow then zooCharcoal else "white"), attr "stroke" zooCharcoal, attr "stroke-width" "2", attr "paint-order" "stroke fill" ]
        [ HH.text label ]
    ]

renderGlowNode :: forall w i. Number -> Number -> Number -> Color -> String -> HH.HTML w i
renderGlowNode x y r color label =
  g []
    [ circle [ attr "cx" (show x), attr "cy" (show y), attr "r" (show (r + 10.0)), attr "fill" color, attr "opacity" "0.3" ]
    , renderBigNode x y r color label
    ]

renderEdge :: forall w i. Number -> Number -> Number -> Number -> HH.HTML w i
renderEdge x1 y1 x2 y2 =
  line [ attr "x1" (show x1), attr "y1" (show y1), attr "x2" (show x2), attr "y2" (show y2), attr "stroke" zooCharcoal, attr "stroke-width" "4", attr "stroke-linecap" "round" ]

renderHorizArrow :: forall w i. Number -> Number -> Number -> Number -> HH.HTML w i
renderHorizArrow x1 y1 x2 y2 =
  g []
    [ line [ attr "x1" (show x1), attr "y1" (show y1), attr "x2" (show x2), attr "y2" (show y2), attr "stroke" zooCharcoal, attr "stroke-width" "3" ]
    , path [ attr "d" ("M " <> show (x2 - 10.0) <> " " <> show (y2 - 8.0) <> " L " <> show x2 <> " " <> show y2 <> " L " <> show (x2 - 10.0) <> " " <> show (y2 + 8.0)), attr "fill" "none", attr "stroke" zooCharcoal, attr "stroke-width" "3" ]
    ]

renderUpArrow :: forall w i. Number -> Number -> HH.HTML w i
renderUpArrow x y =
  g []
    [ line [ attr "x1" (show x), attr "y1" (show y), attr "x2" (show x), attr "y2" (show (y - 25.0)), attr "stroke" zooPurple, attr "stroke-width" "3" ]
    , path [ attr "d" ("M " <> show (x - 8.0) <> " " <> show (y - 17.0) <> " L " <> show x <> " " <> show (y - 25.0) <> " L " <> show (x + 8.0) <> " " <> show (y - 17.0)), attr "fill" "none", attr "stroke" zooPurple, attr "stroke-width" "3" ]
    ]

renderStar :: forall w i. Number -> Number -> Color -> HH.HTML w i
renderStar x y color =
  text [ attr "x" (show x), attr "y" (show y), attr "text-anchor" "middle", attr "font-size" "28", attr "fill" color ] [ HH.text "★" ]

