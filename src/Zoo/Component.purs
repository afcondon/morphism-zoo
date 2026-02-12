-- | The Morphism Zoo - Main Component
-- |
-- | A children's book of recursion schemes. Each morphism is a chapter,
-- | shown as a full comic strip. Tabs let you flip between chapters.
-- |
-- | Panel diagrams are rendered via HATS into container divs.
module Zoo.Component where

import Prelude

import Data.Array as Array
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import Effect.Aff.Class (class MonadAff)
import Effect.Class (class MonadEffect, liftEffect)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Zoo.Chapters (allChapters)
import Zoo.DiagramTypes (Chapter)
import Zoo.MorphismDAG as DAG
import Zoo.PanelRenderer (renderChapterPanels)

-- =============================================================================
-- Types
-- =============================================================================

data Morphism = Cata | Ana | Hylo | Para | Apo | Histo | Futu | Zygo

derive instance eqMorphism :: Eq Morphism

type State =
  { currentMorphism :: Morphism
  , signatureRevealed :: Boolean
  }

data Action
  = Initialize
  | SelectMorphism Morphism
  | RevealSignature

-- =============================================================================
-- Component
-- =============================================================================

component :: forall query input output m. MonadAff m => H.Component query input output m
component = H.mkComponent
  { initialState: \_ -> { currentMorphism: Cata, signatureRevealed: false }
  , render
  , eval: H.mkEval $ H.defaultEval
      { handleAction = handleAction
      , initialize = Just Initialize
      }
  }

handleAction :: forall output m. MonadEffect m => Action -> H.HalogenM State Action () output m Unit
handleAction = case _ of
  Initialize -> do
    state <- H.get
    liftEffect $ renderChapterPanels (morphismName state.currentMorphism)

  SelectMorphism m -> do
    H.modify_ _ { currentMorphism = m, signatureRevealed = false }
    liftEffect $ renderChapterPanels (morphismName m)

  RevealSignature ->
    H.modify_ _ { signatureRevealed = true }

-- | Convert Morphism ADT to chapter name string
morphismName :: Morphism -> String
morphismName = case _ of
  Cata -> "Catamorphism"
  Ana -> "Anamorphism"
  Hylo -> "Hylomorphism"
  Para -> "Paramorphism"
  Apo -> "Apomorphism"
  Histo -> "Histomorphism"
  Futu -> "Futumorphism"
  Zygo -> "Zygomorphism"

-- | Get the current chapter data
currentChapter :: Morphism -> Chapter
currentChapter m = case Array.find (\c -> c.morphism == morphismName m) allChapters of
  Nothing -> { morphism: "Unknown", tagline: "", panels: [] }
  Just c -> c

-- =============================================================================
-- Render
-- =============================================================================

render :: forall m. State -> H.ComponentHTML Action () m
render state =
  let chapter = currentChapter state.currentMorphism
  in
  HH.div [ HP.class_ (H.ClassName "zoo-book") ]
    [ renderHeader
    , renderMorphismDAG state.currentMorphism
    , renderChapter chapter state.signatureRevealed state.currentMorphism
    ]

renderHeader :: forall w i. HH.HTML w i
renderHeader =
  HH.header [ HP.class_ (H.ClassName "book-header") ]
    [ HH.h1_ [ HH.text "The Morphism Zoo" ]
    , HH.p [ HP.class_ (H.ClassName "subtitle") ]
        [ HH.text "A friendly guide to recursion schemes" ]
    ]

-- =============================================================================
-- Morphism DAG Navigation
-- =============================================================================

svgNS :: String
svgNS = "http://www.w3.org/2000/svg"

svg_ :: forall r w i. Array (HH.IProp r i) -> Array (HH.HTML w i) -> HH.HTML w i
svg_ = HH.elementNS (HH.Namespace svgNS) (HH.ElemName "svg")

g_ :: forall r w i. Array (HH.IProp r i) -> Array (HH.HTML w i) -> HH.HTML w i
g_ = HH.elementNS (HH.Namespace svgNS) (HH.ElemName "g")

circle_ :: forall r w i. Array (HH.IProp r i) -> HH.HTML w i
circle_ props = HH.elementNS (HH.Namespace svgNS) (HH.ElemName "circle") props []

text_ :: forall r w i. Array (HH.IProp r i) -> Array (HH.HTML w i) -> HH.HTML w i
text_ = HH.elementNS (HH.Namespace svgNS) (HH.ElemName "text")

line_ :: forall r w i. Array (HH.IProp r i) -> HH.HTML w i
line_ props = HH.elementNS (HH.Namespace svgNS) (HH.ElemName "line") props []

path_ :: forall r w i. Array (HH.IProp r i) -> HH.HTML w i
path_ props = HH.elementNS (HH.Namespace svgNS) (HH.ElemName "path") props []

defs_ :: forall r w i. Array (HH.IProp r i) -> Array (HH.HTML w i) -> HH.HTML w i
defs_ = HH.elementNS (HH.Namespace svgNS) (HH.ElemName "defs")

marker_ :: forall r w i. Array (HH.IProp r i) -> Array (HH.HTML w i) -> HH.HTML w i
marker_ = HH.elementNS (HH.Namespace svgNS) (HH.ElemName "marker")

svgAttr :: forall r i. String -> String -> HH.IProp r i
svgAttr = \name val -> HP.attr (HH.AttrName name) val

-- | The morphism DAG - positions computed by Sugiyama layout algorithm
renderMorphismDAG :: forall m. Morphism -> H.ComponentHTML Action () m
renderMorphismDAG current =
  let
    positioned = DAG.layoutMorphisms
    posMap = Map.fromFoldable $ positioned <#> \p -> Tuple p.morphism p

    -- Compute viewBox from positions
    xs = positioned <#> _.x
    ys = positioned <#> _.y
    padding = 50.0
    minX = fromMaybe 0.0 (Array.head $ Array.sort xs) - padding
    maxX = fromMaybe 0.0 (Array.last $ Array.sort xs) + padding
    minY = fromMaybe 0.0 (Array.head $ Array.sort ys) - padding
    maxY = fromMaybe 0.0 (Array.last $ Array.sort ys) + padding
    width = maxX - minX
    height = maxY - minY
    viewBox = show minX <> " " <> show minY <> " " <> show width <> " " <> show height

    -- Generate edges from morphismEdges
    edges = Array.concatMap (\p ->
      let targets = fromMaybe Set.empty $ Map.lookup p.morphism DAG.morphismEdges
      in Array.mapMaybe (\target ->
           Map.lookup target posMap <#> \targetPos -> { from: p, to: targetPos }
         ) (Set.toUnfoldable targets)
    ) positioned

    -- Map DAG.Morphism to Component.Morphism
    toComponentMorphism :: DAG.Morphism -> Morphism
    toComponentMorphism = case _ of
      DAG.Cata -> Cata
      DAG.Ana -> Ana
      DAG.Hylo -> Hylo
      DAG.Para -> Para
      DAG.Apo -> Apo
      DAG.Histo -> Histo
      DAG.Futu -> Futu
      DAG.Zygo -> Zygo
  in
  HH.nav [ HP.class_ (H.ClassName "morphism-dag") ]
    [ svg_ [ svgAttr "viewBox" viewBox, svgAttr "class" "dag-svg" ]
        ([ defs_ []
            [ marker_ [ svgAttr "id" "arrowhead", svgAttr "markerWidth" "10", svgAttr "markerHeight" "7", svgAttr "refX" "9", svgAttr "refY" "3.5", svgAttr "orient" "auto" ]
                [ path_ [ svgAttr "d" "M0,0 L0,7 L10,3.5 z", svgAttr "fill" "#2D3436" ] ]
            ]
        ] <>
        -- Edges (drawn first, behind nodes)
        (edges <#> \e -> dagEdge e.from.x e.from.y e.to.x e.to.y) <>
        -- Nodes (clickable)
        (positioned <#> \p ->
          dagNode (toComponentMorphism p.morphism) current p.x p.y
            (DAG.morphismColor p.morphism) (show p.morphism)))
    , HH.p [ HP.class_ (H.ClassName "dag-hint") ]
        [ HH.text "Click a morphism to explore. Arrows show \"extends\" relationships." ]
    ]

dagEdge :: forall w i. Number -> Number -> Number -> Number -> HH.HTML w i
dagEdge x1 y1 x2 y2 =
  line_ [ svgAttr "x1" (show x1), svgAttr "y1" (show y1), svgAttr "x2" (show x2), svgAttr "y2" (show y2), svgAttr "stroke" "#2D3436", svgAttr "stroke-width" "2", svgAttr "marker-end" "url(#arrowhead)" ]

dagNode :: forall m. Morphism -> Morphism -> Number -> Number -> String -> String -> H.ComponentHTML Action () m
dagNode morph current x y color label =
  g_ [ svgAttr "class" ("dag-node" <> if morph == current then " active" else ""), svgAttr "cursor" "pointer", HE.onClick \_ -> SelectMorphism morph ]
    [ circle_ [ svgAttr "cx" (show x), svgAttr "cy" (show y), svgAttr "r" (if morph == current then "28" else "24"), svgAttr "fill" color, svgAttr "stroke" "#2D3436", svgAttr "stroke-width" (if morph == current then "4" else "2") ]
    , text_ [ svgAttr "x" (show x), svgAttr "y" (show (y + 4.0)), svgAttr "text-anchor" "middle", svgAttr "font-family" "'Comic Sans MS', cursive", svgAttr "font-size" "12", svgAttr "font-weight" "bold", svgAttr "fill" (if color == "#FFD93D" then "#2D3436" else "white"), svgAttr "stroke" "#2D3436", svgAttr "stroke-width" "0.5", svgAttr "paint-order" "stroke fill" ]
        [ HH.text label ]
    ]

-- =============================================================================
-- Chapter Content
-- =============================================================================

renderChapter :: forall m. Chapter -> Boolean -> Morphism -> H.ComponentHTML Action () m
renderChapter chapter revealed morph =
  HH.main [ HP.class_ (H.ClassName "chapter") ]
    [ HH.h2 [ HP.class_ (H.ClassName "chapter-title") ]
        [ HH.text ("The " <> chapter.morphism) ]
    , HH.p [ HP.class_ (H.ClassName "chapter-tagline") ]
        [ HH.text chapter.tagline ]
    , HH.div [ HP.class_ (H.ClassName "comic-strip") ]
        (renderPanelContainers chapter)
    , renderCodeSection morph revealed
    ]

-- | Render container divs for each panel
-- | HATS will render the actual diagrams into these containers
renderPanelContainers :: forall w i. Chapter -> Array (HH.HTML w i)
renderPanelContainers chapter =
  Array.mapWithIndex renderPanelContainer chapter.panels
  where
  renderPanelContainer i panel =
    HH.div [ HP.class_ (H.ClassName "comic-panel") ]
      [ HH.div [ HP.class_ (H.ClassName "speech-bubble") ]
          [ HH.text panel.caption ]
      , HH.div
          [ HP.id ("panel-" <> show i)
          , HP.class_ (H.ClassName "panel-diagram")
          ]
          []  -- HATS renders into this container
      ]

-- =============================================================================
-- Code Section with Signature Reveal
-- =============================================================================

renderCodeSection :: forall m. Morphism -> Boolean -> H.ComponentHTML Action () m
renderCodeSection morph revealed =
  HH.section [ HP.class_ (H.ClassName "code-section") ]
    [ HH.h3_ [ HH.text "The Code" ]
    , HH.div [ HP.class_ (H.ClassName "code-example") ]
        [ HH.h4_ [ HH.text "Using it:" ]
        , HH.pre [ HP.class_ (H.ClassName "code-block usage") ]
            [ HH.code_ [ HH.text (usageCode morph) ] ]
        ]
    , HH.div [ HP.class_ (H.ClassName ("signature-container" <> if revealed then " revealed" else "")) ]
        [ if revealed
            then HH.div [ HP.class_ (H.ClassName "signature-revealed") ]
                   [ HH.h4_ [ HH.text "The type signature:" ]
                   , HH.pre [ HP.class_ (H.ClassName "code-block signature") ]
                       [ HH.code_ [ HH.text (signatureCode morph) ] ]
                   , HH.p [ HP.class_ (H.ClassName "signature-explained") ]
                       [ HH.text (signatureExplanation morph) ]
                   ]
            else HH.div [ HP.class_ (H.ClassName "signature-egg") ]
                   [ HH.button
                       [ HP.class_ (H.ClassName "egg-button")
                       , HE.onClick \_ -> RevealSignature
                       ]
                       [ HH.span [ HP.class_ (H.ClassName "egg-icon") ] [ HH.text "🥚" ]
                       , HH.span [ HP.class_ (H.ClassName "egg-text") ]
                           [ HH.text "Reveal the type signature" ]
                       ]
                   ]
        ]
    ]

usageCode :: Morphism -> String
usageCode = case _ of
  Cata -> """-- Evaluate an expression tree
eval :: Expr -> Int
eval = cata $ case _ of
  LitF n     -> n
  AddF x y   -> x + y
  MulF x y   -> x * y
  SubF x y   -> x - y"""

  Ana -> """-- Build a countdown list from n to 1
countdown :: Int -> List Int
countdown = ana $ \\n ->
  if n <= 0
    then NilF
    else ConsF n (n - 1)"""

  Hylo -> """-- Factorial: unfold to list, fold with multiply
-- But the list is never actually built!
factorial :: Int -> Int
factorial = hylo multiply countdown
  where
  multiply NilF = 1
  multiply (ConsF n acc) = n * acc"""

  Para -> """-- Get all suffixes: [1,2,3] -> [[1,2,3],[2,3],[3],[]]
tails :: List a -> List (List a)
tails = para $ case _ of
  NilF -> [[]]
  ConsF x (Tuple originalTail results) ->
    (x : originalTail) : results"""

  Apo -> """-- Insert into sorted list, reusing the tail
insert :: Int -> List Int -> List Int
insert n = apo $ \\xs -> case xs of
  x:rest | n > x -> ConsF x (Right rest)  -- keep going
  _              -> ConsF n (Left xs)     -- done! reuse xs"""

  Histo -> """-- Fibonacci with full history
fib :: Nat -> Int
fib = histo $ case _ of
  ZeroF -> 0
  SuccF (Cofree _ ZeroF) -> 1
  SuccF (Cofree a (SuccF (Cofree b _))) -> a + b"""

  Futu -> """-- Generate pairs: 1,1,2,2,3,3...
pairs :: Int -> List Int
pairs = futu $ \\n ->
  if n <= 0 then NilF
  else ConsF n           -- first n
         (Free (ConsF n  -- second n
           (Pure (n+1))))  -- then recurse with n+1"""

  Zygo -> """-- Check palindrome using length as helper
isPalindrome :: Eq a => List a -> Bool
isPalindrome = zygo len check
  where
  len NilF = 0
  len (ConsF _ n) = n + 1
  check NilF = True
  check (ConsF x (Tuple len (rest, ok))) =
    ok && (len <= 1 || x == last rest)"""

signatureCode :: Morphism -> String
signatureCode = case _ of
  Cata -> "cata :: Functor f => (f a -> a) -> Fix f -> a"
  Ana -> "ana :: Functor f => (a -> f a) -> a -> Fix f"
  Hylo -> "hylo :: Functor f => (f b -> b) -> (a -> f a) -> a -> b"
  Para -> "para :: Functor f => (f (Tuple (Fix f) a) -> a) -> Fix f -> a"
  Apo -> "apo :: Functor f => (a -> f (Either (Fix f) a)) -> a -> Fix f"
  Histo -> "histo :: Functor f => (f (Cofree f a) -> a) -> Fix f -> a"
  Futu -> "futu :: Functor f => (a -> f (Free f a)) -> a -> Fix f"
  Zygo -> "zygo :: Functor f => (f b -> b) -> (f (Tuple b a) -> a) -> Fix f -> a"

signatureExplanation :: Morphism -> String
signatureExplanation = case _ of
  Cata -> "An algebra (f a -> a) collapses one layer. Cata applies it bottom-up until the whole tree becomes a single value."
  Ana -> "A coalgebra (a -> f a) expands one layer. Ana applies it repeatedly, growing structure from a seed."
  Hylo -> "A coalgebra unfolds, an algebra folds. Hylo does both — but the compiler fuses them, skipping the intermediate structure!"
  Para -> "Like cata, but the algebra receives a Tuple: the recursive result AND the original subtree, giving you memory."
  Apo -> "Like ana, but the coalgebra can return Either: Left to stop early and reuse existing structure, Right to keep going."
  Histo -> "Like cata, but the algebra receives a Cofree: the result decorated with ALL previous results in a chain."
  Futu -> "Like ana, but the coalgebra can return Free: multiple layers of structure before needing to recurse again."
  Zygo -> "Two algebras: a helper (f b -> b) and a main (f (Tuple b a) -> a). The helper's result informs each step of the main fold."
