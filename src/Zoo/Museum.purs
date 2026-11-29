-- | The Museum register: a creature's anatomical page, after Tufte.
-- |
-- | Its signature and every derivation step are set by Sigil from compiled
-- | bindings; its code by Specimen from compiled snippets; its plate is the
-- | same trace the Zoo draws, with a scrubber.
module Zoo.Museum
  ( page
  , Navigation
  , sidenav
  , prose
  , backTo
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), split)
import Effect.Aff.Class (class MonadAff)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Sigil.Parse (parseToRenderType)
import Zoo.Derivation (Change(..), changes, tellsMoreThan)
import Zoo.Exhibit (Exhibit)
import Zoo.Law (CoverEdge(..), dualOf, laws)
import Zoo.LawText (lawSnippet)
import Zoo.Route (Reel(..), Route(..), printRoute)
import Zoo.Zoo (watchLink)
import Zoo.Lazy (sidebarsFor)
import Zoo.Transformation (transformationsFor)
import Zoo.PlateView as PlateView
import Zoo.Register (DerivationStep)
import Zoo.Slots (Slots, plateSlot)
import Zoo.Species (Colour(..), Species, pursuitEntry)
import Zoo.Typeset (codeBlock, renderedType, signature)

type Navigation action =
  { toMuseum :: Species -> action
  , toZoo :: Species -> action
  , toAnatomy :: action
  }

page
  :: forall action m
   . MonadAff m
  => Navigation action
  -> Array Exhibit
  -> Exhibit
  -> H.ComponentHTML action Slots m
page navigation exhibits exhibit =
  HH.main [ HP.class_ (HH.ClassName "chapter math-chapter") ]
    [ HH.div [ HP.class_ (HH.ClassName "museum-header") ]
        [ HH.span [ HP.class_ (HH.ClassName "museum-label") ] [ HH.text "The Anatomical Museum" ]
        , backTo (ZooPage exhibit.creature.species) ("back to the Zoo: " <> exhibit.creature.title)
        ]
    , sidenav navigation exhibits (Just exhibit.creature.species)
    , HH.div [ HP.class_ (HH.ClassName "math-page") ]
        [ HH.header [ HP.class_ (HH.ClassName "math-header") ]
            [ HH.h2 [ HP.class_ (HH.ClassName "math-title") ] [ HH.text exhibit.creature.museumTitle ]
            , HH.p [ HP.class_ (HH.ClassName "math-tagline") ] [ HH.text exhibit.creature.tagline ]
            , HH.div [ HP.class_ (HH.ClassName "math-general") ] general
            ]
        , HH.div [ HP.class_ (HH.ClassName "math-section") ]
            (codeBlock "museum-code" <$> exhibit.museum.code)
        , HH.hr [ HP.class_ (HH.ClassName "math-rule") ]
        , HH.div [ HP.class_ (HH.ClassName "museum-plate") ]
            ( still plateContainer exhibit.creature.colour exhibit.style exhibit.trace (Just exhibit.museum.plateCaption)
                <> [ watchLink (MuseumPlayback exhibit.creature.species PlateReel) ("watch-museum-" <> exhibit.creature.scheme) "Watch the plate, step by step" ]
            )
        , HH.div [ HP.class_ (HH.ClassName "museum-transformations") ] (transformation <$> transformationsFor exhibit.creature.species)
        , HH.hr [ HP.class_ (HH.ClassName "math-rule") ]
        , HH.div [ HP.class_ (HH.ClassName "math-substitution-banner") ]
            [ HH.text exhibit.museum.example ]
        , HH.div [ HP.class_ (HH.ClassName "math-steps") ]
            (Array.mapWithIndex step exhibit.museum.derivation)
        , HH.div [ HP.class_ (HH.ClassName "museum-notes") ]
            (exhibit.museum.notes <#> \note -> HH.p [ HP.class_ (HH.ClassName "museum-note") ] (prose note))
        , relatives
        , duality
        , HH.div_ (sidebarOf <$> sidebarsFor exhibit.creature.species)
        , HH.div [ HP.class_ (HH.ClassName "math-punchline") ]
            [ HH.blockquote_ (prose exhibit.museum.punchline) ]
        , colophon
        ]
    ]
  where
  plateContainer = "museum-" <> exhibit.creature.scheme <> "-plate"

  general = case Array.head exhibit.museum.derivation of
    Just first -> [ signature exhibit.creature.scheme first.signature ]
    Nothing -> []

  step :: Int -> DerivationStep -> H.ComponentHTML action Slots m
  step index current =
    HH.div [ HP.class_ (HH.ClassName "math-step") ]
      [ HH.div [ HP.class_ (HH.ClassName "step-number") ] [ HH.text (show (index + 1)) ]
      , HH.div [ HP.class_ (HH.ClassName "step-content") ]
          ( [ HH.div [ HP.class_ (HH.ClassName "step-signature") ] [ signature current.shownAs current.signature ]
            , HH.p [ HP.class_ (HH.ClassName "step-annotation") ] (prose current.annotation)
            ]
              <> changeList (Array.index exhibit.museum.derivation (index - 1)) current
          )
      ]

  -- One law, animated (Zoo.Transformation): the law's code, then the plate
  -- that becomes the other creature's, with its scrubber.
  transformation one =
    HH.section [ HP.class_ (HH.ClassName "museum-transformation") ]
      ( [ HH.p [ HP.class_ (HH.ClassName "museum-note") ] [ HH.text "One law, animated: the plate above becomes another creature's, by the law below." ]
        , codeBlock "museum-code" one.law
        ]
          <> still ("transformation-" <> one.name) one.colour one.style one.frames (Just one.caption)
          <> [ watchLink (MuseumPlayback exhibit.creature.species (MorphReel one.name)) ("watch-morph-" <> one.name) "Watch the law, step by step" ]
      )

  -- The first frame of a trace, still: the playback has the rest.
  still container colour style frames caption = case Array.head frames of
    Just frame ->
      [ HH.slot_ plateSlot container PlateView.component
          { container, colour, style, sizing: frames, frame, caption }
      ]
    Nothing -> []

  -- A sidebar: a short essay with compiled code.
  sidebarOf one =
    HH.aside [ HP.class_ (HH.ClassName "museum-sidebar") ]
      ( [ HH.h3 [ HP.class_ (HH.ClassName "museum-sidebar-title") ] [ HH.text one.title ] ]
          <> (one.paragraphs <#> \paragraph -> HH.p [ HP.class_ (HH.ClassName "museum-note") ] (prose paragraph))
          <> (codeBlock "museum-code" <$> one.code)
      )

  -- The specialisation laws that join this creature to its relatives on the
  -- cover, each as the code the test suite runs.
  relatives =
    let
      related = Array.filter (\law -> Array.any mentionsThis law.edges) laws
      mentionsThis = case _ of
        Specialises edge -> edge.simpler == exhibit.creature.species || edge.general == exhibit.creature.species
        Duality _ -> false
    in
      if Array.null related then HH.text ""
      else
        HH.section [ HP.class_ (HH.ClassName "museum-relatives") ]
          ( [ HH.p_ [ HH.text "Its relatives, by laws the test suite checks on the example and on a hundred generated inputs:" ] ]
              <> (codeBlock "museum-code" <<< lawSnippet <<< _.name <$> related)
          )

  -- The creature's dual, and the pair of tested laws that licenses the edge.
  duality = case dualOf exhibit.creature.species of
    Nothing -> HH.text ""
    Just dual ->
      let
        licensing = Array.filter (\law -> Array.any (isDualityWith dual) law.edges) laws
      in
        HH.section [ HP.class_ (HH.ClassName "museum-duality") ]
          ( [ HH.p_
                [ HH.text ("Its dual is " <> nameOf dual <> ". Each has a law that rebuilds its input unchanged, and the two laws are mirror images, ")
                , HH.code_ [ HH.text "embed" ]
                , HH.text " against "
                , HH.code_ [ HH.text "project" ]
                , HH.text ": that tested pair is what draws the edge between them on the cover."
                ]
            ]
              <> (codeBlock "museum-code" <<< lawSnippet <<< _.name <$> licensing)
          )

  isDualityWith dual = case _ of
    Duality { fold, unfold } -> (fold == dual && unfold == exhibit.creature.species) || (unfold == dual && fold == exhibit.creature.species)
    Specialises _ -> false

  nameOf species = case Array.find (\other -> other.creature.species == species) exhibits of
    Just other -> other.creature.scheme
    Nothing -> show species

  colophon =
    HH.footer [ HP.class_ (HH.ClassName "museum-colophon") ]
      [ HH.p_
          [ HH.text "Every scheme on these pages is "
          , HH.a [ HP.href "https://pursuit.purescript.org/packages/purescript-matryoshka" ] [ HH.text "matryoshka" ]
          , HH.text "'s own (SlamData, Apache-2.0, now maintained in purescript-contrib), run as it ships. "
          , HH.a [ HP.href (pursuitEntry exhibit.creature) ] [ HH.text (exhibit.creature.scheme <> " on Pursuit") ]
          , HH.text "."
          ]
      ]

-- | What the step changed, read off the two signatures.
changeList :: forall w i. Maybe DerivationStep -> DerivationStep -> Array (HH.HTML w i)
changeList previous current = case previous, parseToRenderType current.signature of
  Just before, Just after -> case parseToRenderType before.signature of
    Just earlier ->
      let found = Array.filter (tellsMoreThan current.annotation) (changes earlier after)
      in
        if Array.null found then []
        else [ HH.ul [ HP.class_ (HH.ClassName "step-changes") ] (describe <$> found) ]
    Nothing -> []
  _, _ -> []
  where
  describe = case _ of
    Substituted variable instance_ ->
      HH.li [ HP.class_ (HH.ClassName "step-change step-change--substituted") ]
        [ HH.var_ [ HH.text variable ], HH.text " ↦ ", renderedType instance_ ]
    Expanded synonym ->
      HH.li [ HP.class_ (HH.ClassName "step-change step-change--expanded") ]
        [ HH.text "the synonym ", HH.code_ [ HH.text synonym ], HH.text " is expanded" ]
    Discharged className ->
      HH.li [ HP.class_ (HH.ClassName "step-change step-change--discharged") ]
        [ HH.text "the constraint ", HH.code_ [ HH.text className ], HH.text " is discharged" ]
    Supplied argument ->
      HH.li [ HP.class_ (HH.ClassName "step-change step-change--supplied") ]
        [ HH.text "the argument ", renderedType argument, HH.text " is supplied" ]

-- | The way back out of the Museum: a plain link, so the browser's own back
-- | and forward work as well.
backTo :: forall w i. Route -> String -> HH.HTML w i
backTo route words =
  HH.a [ HP.class_ (HH.ClassName "museum-back"), HP.href (printRoute route) ]
    [ HH.span [ HP.class_ (HH.ClassName "museum-back-arrow") ] [ HH.text "←" ], HH.text (" " <> words) ]

-- | Prose from a doc comment, with `backticked` spans set as code.
prose :: forall w i. String -> Array (HH.HTML w i)
prose text = Array.mapWithIndex piece (split (Pattern "`") text)
  where
  piece index part
    | index `mod` 2 == 1 = HH.code_ [ HH.text part ]
    | otherwise = HH.text part

sidenav :: forall action w. Navigation action -> Array Exhibit -> Maybe Species -> HH.HTML w action
sidenav navigation exhibits current =
  HH.nav [ HP.class_ (HH.ClassName "museum-sidenav") ]
    ( (exhibits <#> \exhibit ->
        let
          Colour colour = exhibit.creature.colour
          prefix = Array.head (split (Pattern "morphism") exhibit.creature.museumTitle)
        in
          HH.div
            [ HP.class_ (HH.ClassName ("sidenav-entry" <> if Just exhibit.creature.species == current then " active" else "")) ]
            [ HH.button
                [ HP.class_ (HH.ClassName "sidenav-prefix")
                , HP.style ("--morph-color: " <> colour)
                , HE.onClick \_ -> navigation.toMuseum exhibit.creature.species
                ]
                [ HH.text (case prefix of
                    Just text -> text
                    Nothing -> exhibit.creature.museumTitle) ]
            , HH.button
                [ HP.class_ (HH.ClassName "sidenav-suffix")
                , HP.style ("--morph-color: " <> colour)
                , HE.onClick \_ -> navigation.toZoo exhibit.creature.species
                ]
                [ HH.text "morphism" ]
            ]
      )
        <> [ HH.div [ HP.class_ (HH.ClassName "sidenav-divider") ] [ HH.text "❧" ]
           , HH.div [ HP.class_ (HH.ClassName ("sidenav-entry" <> if current == Nothing then " active" else "")) ]
               [ HH.button [ HP.class_ (HH.ClassName "sidenav-paper-link"), HE.onClick \_ -> navigation.toAnatomy ]
                   [ HH.text "The anatomy room" ]
               ]
           ]
    )
