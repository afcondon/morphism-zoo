-- | One law, animated: a plate becoming another, by keyed morph.
-- |
-- | The law `para f = zygo embed f` says para is zygo whose helper rebuilds
-- | the original; its mirror image, `apo g = gapo project g`, says apo is
-- | gapo whose helper takes the original apart. Each transformation is three
-- | frames drawn into one plate: the first creature's finished run, the
-- | helper arriving, and the second creature's finished run. The frames
-- | share keys, so what persists stays the same element and what differs
-- | visibly moves, enters or leaves. Both runs are observed matryoshka runs,
-- | and both sides of each law are tested in the suite.
module Zoo.Transformation
  ( Transformation
  , transformationsFor
  , paraBecomesZygo
  , apoBecomesGapo
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..))
import Data.Tree (Tree)
import Matryoshka (embed, project)
import Zoo.Creature.Apo as Apo
import Zoo.Creature.Cata (expression)
import Zoo.Creature.Para as Para
import Zoo.Functor.Expression (layerLabel, written)
import Zoo.Functor.List (List, ListF(..))
import Zoo.Generated.Snippets (Snippet, snippets)
import Zoo.Plate (Family(..), Orientation(..), Style, Values(..))
import Zoo.Species (Colour, Species(..))
import Zoo.Trace.Frame (Frame, Mark, Phase(..), edit, editPath, ghostBelow, replaceSubtree, replay, structureOf)
import Zoo.Trace.Observe (GapoSeed(..), GapoStep, Observed, observeGapo, observeZygo)
import Zoo.Trace.Path (child, root, subtreeAt)

type Transformation =
  { name :: String
  , title :: String
  -- | What is said at each of its frames.
  , lines :: Array String
  , law :: Snippet
  , frames :: Array Frame
  , style :: Style
  , colour :: Colour
  , caption :: String
  }

-- | The transformations a creature's Museum page shows.
transformationsFor :: Species -> Array Transformation
transformationsFor = case _ of
  Para -> [ paraBecomesZygo ]
  Apo -> [ apoBecomesGapo ]
  _ -> []

finalStructure :: Array Frame -> Maybe (Tree Mark)
finalStructure frames = _.structure <$> Array.last frames

framed :: Array (Tree Mark) -> Array Frame
framed = Array.mapWithIndex \step structure -> { step, structure }

-- -----------------------------------------------------------------------------
-- para f = zygo embed f

-- | Para's finished print, each child noting the original it was handed;
-- | the helper arriving, the same notes now the values of a helper that
-- | rebuilds each subtree; zygo with `embed`'s finished print. The printed
-- | text never changes: that is the law.
paraBecomesZygo :: Transformation
paraBecomesZygo =
  { name: "para-becomes-zygo"
  , title: "para f = zygo embed f"
  , lines:
      [ "Para: each child handed to the algebra as it was (faint), and as it was printed."
      , "The same originals, now the values of a helper fold, embed, that rebuilds each subtree."
      , "Zygo with embed as its helper: the same printed result, node for node."
      ]
  , law: snippets.lawParaIsZygo
  , frames: framed (Array.catMaybes [ noted "as it was: " "para" <$> paraFinal, noted "embed: " "zygo" <$> paraFinal, zygoFinal ])
  , style: { orientation: Downward, values: InDisc, family: Folding }
  , colour: Para.creature.colour
  , caption: "Para becoming zygo with embed as its helper. The originals para keeps in view (faint) become the values of a helper fold that rebuilds each subtree; the printed result stays the same."
  }
  where
  paraFinal = finalStructure Para.trace

  -- zygo with `embed` as its helper, observed: each step notes on the
  -- children the subtrees the helper rebuilt for them.
  zygoRun = observeZygo embed Para.print expression
  zygoFinal = finalStructure (replay (structureOf (const layerLabel) expression) (change <$> zygoRun.steps))
  -- The printed values are consumed as para's are; what stays below each
  -- node is what the helper rebuilt, as a ghost.
  change step tree =
    ghostBelow step.path
      ( foldl
          (\current { index, rebuilt } -> editPath (child step.path index) (_ { note = Just ("embed: " <> written rebuilt), tones = [ "zygo" ] }) current)
          (editPath step.path (_ { phase = Done, value = Just step.result, tones = [ "zygo" ] }) tree)
          (Array.mapWithIndex (\index rebuilt -> { index, rebuilt }) step.helpers)
      )

  noted :: String -> String -> Tree Mark -> Tree Mark
  noted prefix tone = map \current ->
    current
      { phase = Done
      , tones = Array.nub (Array.snoc (Array.filter (\existing -> existing /= "para" && existing /= "zygo") current.tones) tone)
      , note =
          if current.path == root then Nothing
          else (\original -> prefix <> written original) <$> subtreeAt current.path expression
      }

-- -----------------------------------------------------------------------------
-- apo g = gapo project g

-- | Apo's finished insert, its tail the very cells of the input; gapo with
-- | `project` as its helper, at the moment of hand-over, the tail back in the
-- | input where it never left; gapo's finished insert, the tail copied cell
-- | by cell. The values are the same: that is the law. The cells are not:
-- | apo shares, gapo with project rebuilds.
apoBecomesGapo :: Transformation
apoBecomesGapo =
  { name: "apo-becomes-gapo"
  , title: "apo g = gapo project g"
  , lines:
      [ "Apo: the tail [7, 9] handed over whole, the very cells of the input."
      , "Gapo with project as its helper, at the hand-over: the tail is still in the input."
      , "Gapo's helper has taken the tail apart and built it again: equal values, new cells."
      ]
  , law: snippets.lawApoIsGapo
  , frames: framed (Array.catMaybes [ finalStructure Apo.trace, handOver, finalStructure gapoFrames ])
  , style: { orientation: Rightward, values: InDisc, family: Unfolding }
  , colour: Apo.creature.colour
  , caption: "Apo becoming gapo with project as its helper. Apo hands over the tail [7, 9] whole; gapo's helper takes the same tail apart and builds it again, cell by cell. Equal lists, different cells."
  }
  where
  gapoRun :: Observed (GapoStep (ListF Int) (List Int) (List Int)) (List Int)
  gapoRun = observeGapo project (Apo.insert Apo.newcomer) Apo.sorted
  gapoFrames = replay Apo.rows (change <$> gapoRun.steps)

  -- The frame just after the main coalgebra hands its seed to the helper.
  handOver = do
    index <- Array.findIndex handsOver gapoRun.steps
    _.structure <$> Array.index gapoFrames (index + 1)

  handsOver step = case step.seed, step.layer of
    MainSeed _, Cons _ (HelperSeed _) -> true
    _, _ -> false

  change step tree = case step.seed, step.layer of
    MainSeed suffix, Cons element (MainSeed rest) -> Apo.copied step.path element suffix (Apo.insertSeed (child step.path 0) rest) tree
    MainSeed _, Cons element (HelperSeed rest) ->
      replaceSubtree (Apo.outputKey step.path)
        (Apo.leaf ((Apo.outputCell step.path (show element)) { phase = Active })
          [ Apo.leaf ((Apo.tailSeed (child step.path 0) rest) { tones = [ "helper" ] }) [] ])
        tree
    HelperSeed suffix, Cons element next ->
      editTone (Apo.outputKey step.path) (Apo.copied step.path element suffix (helperSeed (child step.path 0) next) tree)
    HelperSeed suffix, Nil ->
      replaceSubtree (Apo.outputKey step.path) (Apo.leaf ((Apo.outputCell step.path "Nil") { phase = Active, tones = [ "helper" ] }) [])
        (edit (Apo.suffixKey suffix) (_ { phase = Discarded }) tree)
    MainSeed _, Nil -> replaceSubtree (Apo.outputKey step.path) (Apo.leaf ((Apo.outputCell step.path "Nil") { phase = Active }) []) tree

  editTone key = edit key (_ { tones = [ "helper" ] })

  helperSeed path = case _ of
    HelperSeed rest -> (Apo.tailSeed path rest) { tones = [ "helper" ] }
    MainSeed rest -> Apo.insertSeed path rest
