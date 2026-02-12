-- | Zoo Chapters - Pure Data
-- |
-- | Each morphism's comic strip as pure data.
-- | No coordinates, no rendering - just structure and captions.
module Zoo.Chapters where

import Prelude
import Data.Maybe (Maybe(..))
import Zoo.DiagramTypes

-- =============================================================================
-- CATAMORPHISM
-- =============================================================================

-- | The expression tree: (2 × 3) + (10 - 2)
exprTree :: BinTree DiagramNode
exprTree =
  bin (op "+")
    (bin (op "×") (leaf (val "2")) (leaf (val "3")))
    (bin (op "-") (leaf (val "10")) (leaf (val "2")))

-- | Same tree with leaves highlighted (step 2)
exprTreeLeavesGlow :: BinTree DiagramNode
exprTreeLeavesGlow = highlightLeaves exprTree

-- | Tree with computed intermediate values
exprTreeStep3 :: BinTree DiagramNode
exprTreeStep3 =
  bin (op "+")
    (bin (glow $ result "6") (leaf (val "2")) (leaf (val "3")))
    (bin (glow $ result "8") (leaf (val "10")) (leaf (val "2")))

-- | Final result
exprTreeFinal :: BinTree DiagramNode
exprTreeFinal =
  bin (glow $ result "14")
    (bin (result "6") (leaf (val "2")) (leaf (val "3")))
    (bin (result "8") (leaf (val "10")) (leaf (val "2")))

cataChapter :: Chapter
cataChapter =
  { morphism: "Catamorphism"
  , tagline: "Folding a structure into a value"
  , panels:
      [ { caption: "Meet our expression tree! It computes (2 × 3) + (10 - 2)."
        , structure: ExprTree exprTree
        , decorations: []
        }
      , { caption: "Cata starts at the leaves. Numbers are easy - they're already values!"
        , structure: ExprTree exprTreeLeavesGlow
        , decorations: []
        }
      , { caption: "Now the magic happens: 2 × 3 = 6, and 10 - 2 = 8!"
        , structure: ExprTree exprTreeStep3
        , decorations: []
        }
      , { caption: "Finally: 6 + 8 = 14! We folded the whole tree into one value!"
        , structure: ExprTree exprTreeFinal
        , decorations: [ Star { x: 100.0, y: 50.0 }, Star { x: 400.0, y: 50.0 } ]
        }
      ]
  }

-- =============================================================================
-- ANAMORPHISM
-- =============================================================================

anaChapter :: Chapter
anaChapter =
  { morphism: "Anamorphism"
  , tagline: "Unfolding a seed into a structure"
  , panels:
      [ { caption: "I'm the number 4. Watch me grow into a list!"
        , structure: Sequence [ glow (seed "4") ]
        , decorations: []
        }
      , { caption: "The coalgebra looks at 4 and says: 'ConsF 4, then try 3!'"
        , structure: Sequence [ glow (val "4"), seed "3" ]
        , decorations: []
        }
      , { caption: "Each step adds an element and shrinks the seed by one."
        , structure: Sequence [ val "4", val "3", val "2", glow (seed "1") ]
        , decorations: []
        }
      , { caption: "When seed hits 0, we stop with NilF. Our list is complete!"
        , structure: HorizList (fromArray [ val "4", val "3", val "2", val "1" ])
        , decorations: [ Star { x: 100.0, y: 70.0 }, Star { x: 400.0, y: 70.0 } ]
        }
      ]
  }

-- =============================================================================
-- HYLOMORPHISM
-- =============================================================================

hyloChapter :: Chapter
hyloChapter =
  { morphism: "Hylomorphism"
  , tagline: "Unfold then fold - but fused!"
  , panels:
      [ { caption: "What's 4 factorial? Let's find out with hylo!"
        , structure: Sequence [ glow (seed "4"), op "!" ]
        , decorations: []
        }
      , { caption: "We could unfold into a list, then fold with multiplication..."
        , structure: Sequence [ seed "4", val "→", val "[4,3,2,1]", val "→", op "?" ]
        , decorations: []
        }
      , { caption: "But hylo is clever - it never builds the intermediate list!"
        , structure: FusedArrow (glow (seed "4")) (glow (result "?"))
        , decorations: [ Sparkles ]
        }
      , { caption: "4! = 24. No list was harmed in this computation!"
        , structure: FusedArrow (seed "4") (glow (result "24"))
        , decorations: [ Star { x: 150.0, y: 50.0 }, Star { x: 350.0, y: 50.0 } ]
        }
      ]
  }

-- =============================================================================
-- PARAMORPHISM
-- =============================================================================

paraChapter :: Chapter
paraChapter =
  { morphism: "Paramorphism"
  , tagline: "Fold with original context"
  , panels:
      [ { caption: "Para is like cata, but at each step you can peek at what's left!"
        , structure: HorizList (fromArray [ val "a", val "b", glow (val "c"), val "d" ])
        , decorations: []
        }
      , { caption: "Computing tails: at 'c', I can see both 'c' AND [c,d]!"
        , structure: HorizList (fromArray [ val "a", val "b", glow (val "c"), glow (val "d") ])
        , decorations: []
        }
      , { caption: "Regular fold only sees recursive results. Para sees the original too."
        , structure: Sequence [ val "input", op "→", glow (val "both!") ]
        , decorations: []
        }
      , { caption: "Result: [[a,b,c,d], [b,c,d], [c,d], [d], []]"
        , structure: Sequence [ glow (result "tails") ]
        , decorations: [ Star { x: 250.0, y: 50.0 } ]
        }
      ]
  }

-- =============================================================================
-- APOMORPHISM
-- =============================================================================

apoChapter :: Chapter
apoChapter =
  { morphism: "Apomorphism"
  , tagline: "Unfold with early exit"
  , panels:
      [ { caption: "Apo is like ana, but can stop early and paste in a result!"
        , structure: Sequence [ glow (seed "start") ]
        , decorations: []
        }
      , { caption: "At each step, we can say 'keep going' (Left) or 'I'm done!' (Right)"
        , structure: SplitPath
            { input: seed "n"
            , leftPath: Sequence [ val "continue..." ]
            , rightPath: Sequence [ glow (result "done!") ]
            }
        , decorations: []
        }
      , { caption: "Insert 'x' into sorted [1,3,5]: compare, skip, compare, INSERT!"
        , structure: Sequence [ val "1", val "2", glow (val "x"), val "3", val "5" ]
        , decorations: []
        }
      , { caption: "We didn't rebuild the whole list - just spliced in where needed!"
        , structure: HorizList (fromArray [ val "1", glow (val "2"), val "3", val "5" ])
        , decorations: [ Star { x: 200.0, y: 50.0 } ]
        }
      ]
  }

-- =============================================================================
-- HISTOMORPHISM
-- =============================================================================

histoChapter :: Chapter
histoChapter =
  { morphism: "Histomorphism"
  , tagline: "Fold with memory of the past"
  , panels:
      [ { caption: "Histo remembers ALL previous results, not just the last one!"
        , structure: Sequence [ val "past", val "past", glow (val "now") ]
        , decorations: []
        }
      , { caption: "Computing Fibonacci: fib(n) needs fib(n-1) AND fib(n-2)!"
        , structure: Sequence [ glow (val "1"), glow (val "1"), val "→", result "2" ]
        , decorations: []
        }
      , { caption: "Histo's Cofree comonad keeps the whole history available."
        , structure: Sequence [ val "1", val "1", glow (val "2"), val "→", result "3" ]
        , decorations: []
        }
      , { caption: "fib(6) = 8, and we had access to every previous fib along the way!"
        , structure: Sequence [ val "1", val "1", val "2", val "3", val "5", glow (result "8") ]
        , decorations: [ Star { x: 100.0, y: 50.0 }, Star { x: 400.0, y: 50.0 } ]
        }
      ]
  }

-- =============================================================================
-- FUTUMORPHISM
-- =============================================================================

futuChapter :: Chapter
futuChapter =
  { morphism: "Futumorphism"
  , tagline: "Unfold multiple steps at once"
  , panels:
      [ { caption: "Futu can generate MULTIPLE layers of structure in one step!"
        , structure: Sequence [ glow (seed "seed"), val "→", val "many!" ]
        , decorations: []
        }
      , { caption: "Regular ana: one step → one layer. Futu: one step → several!"
        , structure: SplitPath
            { input: glow (seed "n")
            , leftPath: Sequence [ val "layer1", val "layer2", val "layer3" ]
            , rightPath: Sequence []
            }
        , decorations: []
        }
      , { caption: "Exchanging coins: one 15¢ → nickel + dime in ONE step!"
        , structure: Sequence [ glow (val "15¢"), val "→", val "5¢", val "+", val "10¢" ]
        , decorations: []
        }
      , { caption: "Futu's Free comonad lets us plan ahead into the future!"
        , structure: Sequence [ val "5¢", val "10¢", glow (result "done") ]
        , decorations: [ Star { x: 250.0, y: 50.0 }, Sparkles ]
        }
      ]
  }

-- =============================================================================
-- ZYGOMORPHISM
-- =============================================================================

zygoChapter :: Chapter
zygoChapter =
  { morphism: "Zygomorphism"
  , tagline: "Two folds, one traversal"
  , panels:
      [ { caption: "Zygo runs TWO folds at once - the helper feeds the main fold!"
        , structure: Sequence [ val "data", val "→", glow (val "fold₁"), val "+", glow (val "fold₂") ]
        , decorations: []
        }
      , { caption: "Example: Check if list is perfect (all same, and count them)"
        , structure: HorizList (fromArray [ val "a", val "a", val "a" ])
        , decorations: []
        }
      , { caption: "Fold 1: Count elements. Fold 2: Check all same (uses count!)"
        , structure: Sequence [ glow (val "count=3"), val "→", glow (val "allSame?") ]
        , decorations: []
        }
      , { caption: "Two birds, one traversal! Perfect = (3, True)"
        , structure: Sequence [ glow (result "(3, ✓)") ]
        , decorations: [ Star { x: 200.0, y: 50.0 }, Star { x: 300.0, y: 50.0 } ]
        }
      ]
  }

-- =============================================================================
-- All Chapters
-- =============================================================================

allChapters :: Array Chapter
allChapters =
  [ cataChapter
  , anaChapter
  , hyloChapter
  , paraChapter
  , apoChapter
  , histoChapter
  , futuChapter
  , zygoChapter
  ]
