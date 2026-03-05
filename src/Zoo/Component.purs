-- | The Morphism Zoo - Main Component
-- |
-- | A children's book of recursion schemes. Pages slide left/right
-- | with peek edges showing adjacent pages.
module Zoo.Component where

import Prelude

import Data.Array as Array
import Data.Graph.Layout (TreeLayout(..), dagLayout)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Class (class MonadEffect, liftEffect)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Halogen.Subscription as HS
import Zoo.MathBook as MB
import Zoo.Paper as Paper
import Zoo.Render as R
import Zoo.Substitutions as Sub

-- =============================================================================
-- Types
-- =============================================================================

data Morphism = Cata | Ana | Hylo | Para | Apo | Histo | Futu | Zygo

derive instance eqMorphism :: Eq Morphism
derive instance ordMorphism :: Ord Morphism

instance showMorphism :: Show Morphism where
  show Cata = "cata"
  show Ana = "ana"
  show Hylo = "hylo"
  show Para = "para"
  show Apo = "apo"
  show Histo = "histo"
  show Futu = "futu"
  show Zygo = "zygo"

-- | The ordered sequence of morphism pages (after the cover)
pageOrder :: Array Morphism
pageOrder = [Cata, Ana, Hylo, Para, Apo, Zygo, Histo, Futu]

totalPages :: Int
totalPages = 1 + Array.length pageOrder + 1  -- cover + morphisms + museum invite

data View = StoryView | MathView Morphism | PaperView

derive instance eqView :: Eq View

type State =
  { currentPage :: Int    -- 0 = cover, 1..8 = morphisms
  , view :: View
  }

data Action
  = GoToPage Int
  | SwitchView View
  | Initialize
  | RestoreState Int String

-- =============================================================================
-- Component
-- =============================================================================

foreign import scrollToTop :: Effect Unit
foreign import pushState :: Int -> String -> Effect Unit
foreign import onPopState :: (Int -> String -> Effect Unit) -> Effect Unit

component :: forall query input output m. MonadEffect m => H.Component query input output m
component = H.mkComponent
  { initialState: \_ -> { currentPage: 0, view: StoryView }
  , render
  , eval: H.mkEval $ H.defaultEval
      { handleAction = handleAction
      , initialize = Just Initialize
      }
  }

viewToString :: View -> String
viewToString StoryView = "story"
viewToString (MathView m) = "math:" <> show m
viewToString PaperView = "paper"

stringToView :: String -> View
stringToView s = case s of
  "math:cata" -> MathView Cata
  "math:ana" -> MathView Ana
  "math:hylo" -> MathView Hylo
  "math:para" -> MathView Para
  "math:apo" -> MathView Apo
  "math:histo" -> MathView Histo
  "math:futu" -> MathView Futu
  "math:zygo" -> MathView Zygo
  "paper" -> PaperView
  _ -> StoryView

handleAction :: forall output m. MonadEffect m => Action -> H.HalogenM State Action () output m Unit
handleAction = case _ of
  Initialize -> do
    emitter <- H.liftEffect $ HS.create
    H.liftEffect $ onPopState \page view -> HS.notify emitter.listener (RestoreState page view)
    void $ H.subscribe emitter.emitter
  GoToPage n -> do
    let page = clamp 0 (totalPages - 1) n
    H.modify_ _ { currentPage = page, view = StoryView }
    liftEffect $ pushState page (viewToString StoryView)
    liftEffect scrollToTop
  SwitchView v -> do
    st <- H.get
    H.modify_ _ { view = v }
    liftEffect $ pushState st.currentPage (viewToString v)
    liftEffect scrollToTop
  RestoreState page viewStr -> do
    H.modify_ _ { currentPage = clamp 0 (totalPages - 1) page, view = stringToView viewStr }
    liftEffect scrollToTop

-- =============================================================================
-- Render
-- =============================================================================

render :: forall m. State -> H.ComponentHTML Action () m
render state = case state.view of
  PaperView ->
    HH.div [ HP.class_ (H.ClassName "zoo-book paper-mode") ]
      [ renderPaperView ]
  MathView morph ->
    HH.div [ HP.class_ (H.ClassName "zoo-book math-mode") ]
      [ renderMathChapter morph ]
  StoryView ->
    HH.div [ HP.class_ (H.ClassName "zoo-book") ]
      [ HH.div [ HP.class_ (H.ClassName "book-viewport") ]
          [ -- Left peek
            if state.currentPage > 0
            then HH.div
                   [ HP.class_ (H.ClassName "page-peek peek-left")
                   , HE.onClick \_ -> GoToPage (state.currentPage - 1)
                   ]
                   [ renderPageContent (state.currentPage - 1) ]
            else HH.text ""
          -- Current page
          , HH.div [ HP.class_ (H.ClassName "page-current") ]
              [ renderPageContent state.currentPage ]
          -- Right peek
          , if state.currentPage < totalPages - 1
            then HH.div
                   [ HP.class_ (H.ClassName "page-peek peek-right")
                   , HE.onClick \_ -> GoToPage (state.currentPage + 1)
                   ]
                   [ renderPageContent (state.currentPage + 1) ]
            else HH.text ""
          ]
      ]

-- | Render the content of a page by index
-- | 0 = cover, 1..8 = morphisms, 9 = museum invite
renderPageContent :: forall m. Int -> H.ComponentHTML Action () m
renderPageContent 0 = renderCover
renderPageContent n
  | n == totalPages - 1 = renderMuseumInvite
  | otherwise = case Array.index pageOrder (n - 1) of
      Just morph -> renderChapter morph
      Nothing -> HH.text ""

-- =============================================================================
-- Cover Page
-- =============================================================================

renderCover :: forall m. H.ComponentHTML Action () m
renderCover =
  HH.div [ HP.class_ (H.ClassName "book-page cover-page") ]
    [ HH.div [ HP.class_ (H.ClassName "cover-content") ]
        [ HH.h1 [ HP.class_ (H.ClassName "cover-title") ]
            [ HH.text "The Morphism Zoo" ]
        , HH.p [ HP.class_ (H.ClassName "cover-subtitle") ]
            [ HH.text "A friendly guide to recursion schemes" ]
        , HH.div [ HP.class_ (H.ClassName "cover-dag") ]
            [ renderMorphismDAG Nothing ]
        , HH.p [ HP.class_ (H.ClassName "cover-hint") ]
            [ HH.text "tap a creature to visit its page" ]
        , HH.p [ HP.class_ (H.ClassName "cover-museum-link") ]
            [ HH.span
                [ HP.class_ (H.ClassName "museum-link-text")
                , HE.onClick \_ -> SwitchView (MathView Cata)
                ]
                [ HH.text "visit the Anatomical Museum" ]
            , HH.span [ HP.class_ (H.ClassName "cover-link-sep") ]
                [ HH.text " or " ]
            , HH.span
                [ HP.class_ (H.ClassName "museum-link-text")
                , HE.onClick \_ -> SwitchView PaperView
                ]
                [ HH.text "read the Hylograph Paper" ]
            ]
        ]
    ]

-- =============================================================================
-- Museum Invite Page (bridge between Zoo and Anatomical Museum)
-- =============================================================================

renderMuseumInvite :: forall m. H.ComponentHTML Action () m
renderMuseumInvite =
  HH.div [ HP.class_ (H.ClassName "book-page museum-invite-page") ]
    [ HH.div [ HP.class_ (H.ClassName "museum-invite-content") ]
        [ HH.p [ HP.class_ (H.ClassName "museum-invite-prelude") ]
            [ HH.text "Now you\x2019ve met all the creatures of" ]
        , HH.h2 [ HP.class_ (H.ClassName "museum-invite-zoo-name") ]
            [ HH.text "The Morphism Zoo" ]
        , HH.div [ HP.class_ (H.ClassName "museum-invite-divider") ] []
        , HH.p [ HP.class_ (H.ClassName "museum-invite-question") ]
            [ HH.text "Would you like to see what they look like on the inside?" ]
        , HH.h1 [ HP.class_ (H.ClassName "museum-invite-title") ]
            [ HH.text "The Anatomical Museum" ]
        , HH.p [ HP.class_ (H.ClassName "museum-invite-subtitle") ]
            [ HH.text "Type signatures, substitutions & the algebra beneath" ]
        , HH.div [ HP.class_ (H.ClassName "museum-invite-enter") ]
            [ HH.button
                [ HP.class_ (H.ClassName "math-button museum-enter-button")
                , HE.onClick \_ -> SwitchView (MathView Cata)
                ]
                [ HH.text "Enter the Museum" ]
            ]
        ]
    ]

-- =============================================================================
-- Chapter Page (morphism story)
-- =============================================================================

renderChapter :: forall m. Morphism -> H.ComponentHTML Action () m
renderChapter morph =
  let color = morphismColor morph
  in
    HH.div [ HP.class_ (H.ClassName "book-page chapter-page") ]
      [ HH.header [ HP.class_ (H.ClassName "chapter-header") ]
          [ HH.h2 [ HP.class_ (H.ClassName "chapter-title"), HP.style ("color: " <> color) ]
              [ HH.text (morphismTitle morph) ]
          , HH.p [ HP.class_ (H.ClassName "chapter-tagline") ]
              [ HH.text (morphismTagline morph) ]
          ]
      , HH.div [ HP.class_ (H.ClassName "comic-strip") ]
          (renderPanels morph)
      , HH.div [ HP.class_ (H.ClassName "algebra-link") ]
          [ HH.button
              [ HP.class_ (H.ClassName "math-button")
              , HE.onClick \_ -> SwitchView (MathView morph)
              ]
              [ HH.text "See the anatomy" ]
          ]
      ]

-- =============================================================================
-- Math Book View
-- =============================================================================

renderMathChapter :: forall m. Morphism -> H.ComponentHTML Action () m
renderMathChapter morph =
    HH.main [ HP.class_ (H.ClassName "chapter math-chapter") ]
      [ HH.div [ HP.class_ (H.ClassName "museum-header") ]
          [ HH.span [ HP.class_ (H.ClassName "museum-label") ]
              [ HH.text "The Anatomical Museum" ]
          ]
      , HH.nav [ HP.class_ (H.ClassName "museum-sidenav") ]
          ( (pageOrder <#> \m ->
              let
                pageIdx = fromMaybe 0 $ Array.findIndex (_ == m) pageOrder
                isCurrent = m == morph
                color = morphismColor m
              in
                HH.div [ HP.class_ (H.ClassName ("sidenav-entry" <> if isCurrent then " active" else "")) ]
                  [ HH.button
                      [ HP.class_ (H.ClassName "sidenav-prefix")
                      , HP.style ("--morph-color: " <> color)
                      , HE.onClick \_ -> SwitchView (MathView m)
                      ]
                      [ HH.text (morphismPrefix m) ]
                  , HH.button
                      [ HP.class_ (H.ClassName "sidenav-suffix")
                      , HP.style ("--morph-color: " <> color)
                      , HE.onClick \_ -> GoToPage (pageIdx + 1)
                      ]
                      [ HH.text "morphism" ]
                  ]
            )
          <> [ HH.div [ HP.class_ (H.ClassName "sidenav-divider") ]
                 [ HH.text "❧" ]
             , HH.div [ HP.class_ (H.ClassName "sidenav-entry") ]
                 [ HH.button
                     [ HP.class_ (H.ClassName "sidenav-paper-link")
                     , HE.onClick \_ -> SwitchView PaperView
                     ]
                     [ HH.text "The Hylograph" ]
                 ]
             ]
          )
      , MB.renderMathPage (morphismSubPage morph)
      , if morph == Hylo
        then HH.div [ HP.class_ (H.ClassName "museum-paper-badge") ]
          [ HH.button
              [ HP.class_ (H.ClassName "paper-badge-btn")
              , HE.onClick \_ -> SwitchView PaperView
              ]
              [ HH.text "paper" ]
          ]
        else HH.text ""
      ]

-- =============================================================================
-- Paper View
-- =============================================================================

renderPaperView :: forall m. H.ComponentHTML Action () m
renderPaperView =
  HH.main [ HP.class_ (H.ClassName "paper-chapter") ]
    [ HH.div [ HP.class_ (H.ClassName "paper-nav-header") ]
        [ HH.button
            [ HP.class_ (H.ClassName "paper-back-btn")
            , HE.onClick \_ -> SwitchView (MathView Futu)
            ]
            [ HH.text "Back to the Museum" ]
        , HH.button
            [ HP.class_ (H.ClassName "paper-back-btn")
            , HE.onClick \_ -> SwitchView StoryView
            ]
            [ HH.text "Back to the Zoo" ]
        ]
    , Paper.renderPaper
    ]

morphismSubPage :: Morphism -> Sub.SubstitutionPage
morphismSubPage = case _ of
  Cata -> Sub.cataPage
  Ana -> Sub.anaPage
  Hylo -> Sub.hyloPage
  Para -> Sub.paraPage
  Apo -> Sub.apoPage
  Histo -> Sub.histoPage
  Futu -> Sub.futuPage
  Zygo -> Sub.zygoPage

-- =============================================================================
-- Morphism metadata
-- =============================================================================

morphismPrefix :: Morphism -> String
morphismPrefix = case _ of
  Cata -> "Cata"
  Ana -> "Ana"
  Hylo -> "Hylo"
  Para -> "Para"
  Apo -> "Apo"
  Histo -> "Histo"
  Futu -> "Futu"
  Zygo -> "Zygo"

morphismTitle :: Morphism -> String
morphismTitle = case _ of
  Cata -> "The Catamorphism"
  Ana -> "The Anamorphism"
  Hylo -> "The Hylomorphism"
  Para -> "The Paramorphism"
  Apo -> "The Apomorphism"
  Histo -> "The Histomorphism"
  Futu -> "The Futumorphism"
  Zygo -> "The Zygomorphism"

morphismTagline :: Morphism -> String
morphismTagline = case _ of
  Cata -> "Folds a structure from the bottom up"
  Ana -> "Unfolds a structure from the top down"
  Hylo -> "Unfolds then folds — but never builds the middle!"
  Para -> "Folds with memory of the original"
  Apo -> "Unfolds with the power of early exit"
  Histo -> "Folds with full history at each step"
  Futu -> "Unfolds multiple layers at once"
  Zygo -> "Two folds working together"

-- =============================================================================
-- Comic Strip Panels
-- =============================================================================

renderPanels :: forall w i. Morphism -> Array (HH.HTML w i)
renderPanels = case _ of
  Cata -> R.cataPanels
  Ana -> R.anaPanels
  Hylo -> R.hyloPanels
  Para -> R.paraPanels
  Apo -> R.apoPanels
  Histo -> R.histoPanels
  Futu -> R.futuPanels
  Zygo -> R.zygoPanels

-- =============================================================================
-- Morphism DAG (Sugiyama layout via hylograph-graph)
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

allMorphisms :: Array Morphism
allMorphisms = [Cata, Ana, Hylo, Para, Apo, Histo, Futu, Zygo]

morphismEdges :: Map.Map Morphism (Set.Set Morphism)
morphismEdges = Map.fromFoldable
  [ Tuple Cata (Set.fromFoldable [Para, Hylo])
  , Tuple Ana  (Set.fromFoldable [Apo, Hylo])
  , Tuple Para (Set.fromFoldable [Histo, Zygo])
  , Tuple Apo  (Set.fromFoldable [Futu])
  ]

layoutMorphisms :: Array { id :: Morphism, x :: Number, y :: Number, layer :: Int }
layoutMorphisms = dagLayout
  { nodeWidth: 100.0
  , nodeHeight: 110.0
  , orientation: Horizontal
  , reversed: true
  }
  allMorphisms
  morphismEdges

morphismColor :: Morphism -> String
morphismColor = case _ of
  Cata -> "#FF6B35"
  Ana -> "#4D8BF5"
  Hylo -> "#845EC2"
  Para -> "#00B4A0"
  Apo -> "#FF78AE"
  Histo -> "#FFD93D"
  Futu -> "#FF6B35"
  Zygo -> "#2ECC71"

-- | Render the DAG. selected=Nothing on cover, Just m on chapter pages.
renderMorphismDAG :: forall m. Maybe Morphism -> H.ComponentHTML Action () m
renderMorphismDAG selected =
  let
    positioned = layoutMorphisms
    posMap = Map.fromFoldable $ positioned <#> \p -> Tuple p.id p

    xs = positioned <#> _.x
    ys = positioned <#> _.y
    pad = 65.0
    minX = fromMaybe 0.0 (Array.head $ Array.sort xs) - pad
    maxX = fromMaybe 0.0 (Array.last $ Array.sort xs) + pad
    minY = fromMaybe 0.0 (Array.head $ Array.sort ys) - pad
    maxY = fromMaybe 0.0 (Array.last $ Array.sort ys) + pad
    vw = maxX - minX
    vh = maxY - minY
    viewBox = show minX <> " " <> show minY <> " " <> show vw <> " " <> show vh

    edges = Array.concatMap (\p ->
      let targets = fromMaybe Set.empty $ Map.lookup p.id morphismEdges
      in Array.mapMaybe (\target ->
           case Map.lookup target posMap of
             Nothing -> Nothing
             Just tp -> Just { from: p, to: tp }
         ) (Set.toUnfoldable targets)
    ) positioned
  in
    svg_ [ svgAttr "viewBox" viewBox, svgAttr "class" "dag-svg" ]
      ( [ defs_ []
            [ marker_ [ svgAttr "id" "arrowhead", svgAttr "markerWidth" "10", svgAttr "markerHeight" "7", svgAttr "refX" "9", svgAttr "refY" "3.5", svgAttr "orient" "auto" ]
                [ path_ [ svgAttr "d" "M0,0 L0,7 L10,3.5 z", svgAttr "fill" "#2D3436" ] ]
            ]
        ]
      <> (edges <#> \e -> dagEdge e.from.x e.from.y e.to.x e.to.y)
      <> (positioned <#> \p -> dagNode p.id selected p.x p.y (morphismColor p.id) (show p.id))
      )

dagEdge :: forall w i. Number -> Number -> Number -> Number -> HH.HTML w i
dagEdge x1 y1 x2 y2 =
  line_ [ svgAttr "x1" (show x1), svgAttr "y1" (show y1), svgAttr "x2" (show x2), svgAttr "y2" (show y2), svgAttr "stroke" "#2D3436", svgAttr "stroke-width" "2.5", svgAttr "stroke-linecap" "round", svgAttr "marker-end" "url(#arrowhead)" ]

dagNode :: forall m. Morphism -> Maybe Morphism -> Number -> Number -> String -> String -> H.ComponentHTML Action () m
dagNode morph selected x y color label =
  let
    isSelected = selected == Just morph
    textColor = if color == "#FFD93D" then "#2D3436" else "white"
    pageIdx = fromMaybe 0 $ Array.findIndex (_ == morph) pageOrder
  in
    g_ [ svgAttr "class" ("dag-node" <> if isSelected then " active" else ""), svgAttr "cursor" "pointer", HE.onClick \_ -> GoToPage (pageIdx + 1) ]
      [ circle_ [ svgAttr "cx" (show x), svgAttr "cy" (show y), svgAttr "r" (if isSelected then "34" else "28"), svgAttr "fill" color, svgAttr "stroke" "#2D3436", svgAttr "stroke-width" (if isSelected then "4" else "3") ]
      , text_ [ svgAttr "x" (show x), svgAttr "y" (show (y + 5.0)), svgAttr "text-anchor" "middle", svgAttr "font-family" "'Comic Sans MS', cursive", svgAttr "font-size" "14", svgAttr "font-weight" "bold", svgAttr "fill" textColor, svgAttr "stroke" "#2D3436", svgAttr "stroke-width" "0.5", svgAttr "paint-order" "stroke fill" ]
          [ HH.text label ]
      ]
