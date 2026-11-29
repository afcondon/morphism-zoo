-- | Small helpers for telling a creature's story from its trace and its
-- | compiled source.
module Zoo.Story
  ( listed
  , derivation
  , declaredName
  , valueOf
  , stepFrames
  , previous
  , valuesHeld
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.String (Pattern(..), joinWith, split)
import Data.Tuple (Tuple)
import Zoo.Generated.Snippets (Snippet)
import Zoo.Register (DerivationStep)
import Zoo.Trace.Frame (Frame, Mark, marks)

-- | "2, 3 and 10".
listed :: Array String -> String
listed items = case Array.unsnoc items of
  Just { init, last } | not (Array.null init) -> joinWith ", " init <> " and " <> last
  _ -> joinWith "" items

-- | The name a snippet declares first (an algebra's name, say).
declaredName :: Snippet -> String
declaredName snippet = maybe "" _.name (Array.head snippet.declarations)

-- | A derivation from a snippet of step bindings. Each step is shown as the
-- | scheme applied to whatever arguments the steps so far have supplied,
-- | read off the step bodies (`stepSupplyTheAlgebra = stepBefore evaluate`).
derivation :: String -> Snippet -> Array DerivationStep
derivation scheme snippet =
  Array.scanl next { signature: "", annotation: "", shownAs: scheme } snippet.declarations
  where
  stepNames = _.name <$> snippet.declarations
  next before declaration =
    { signature: declaration.signature
    , annotation: declaration.documentation
    , shownAs: before.shownAs <> joinWith "" ((" " <> _) <$> supplied declaration.body)
    }
  -- The words after the step the body specialises: the arguments supplied.
  supplied body = case Array.uncons (Array.filter (_ /= "") (split (Pattern " ") body)) of
    Just { head, tail } | Array.elem head stepNames -> tail
    _ -> []

-- | A mark's value, or its label when it has none yet.
valueOf :: Mark -> String
valueOf current = fromMaybe current.label current.value

-- | Each frame after the first, paired with the step that produced it.
stepFrames :: forall step. Array Frame -> Array step -> Array (Tuple Frame step)
stepFrames frames steps = Array.zip (Array.drop 1 frames) steps

-- | The frame before this one, where a consuming fold's children were
-- | still in view; the frame itself if it is the first.
previous :: Array Frame -> Frame -> Frame
previous frames frame = fromMaybe frame (Array.index frames (frame.step - 1))

-- | How many values the last frame holds: one for a fold that consumes, all
-- | of them for a fold with memory.
valuesHeld :: Array Frame -> Int
valuesHeld frames = maybe 0 (\frame -> Array.length (Array.filter (\current -> isJust current.value) (marks frame))) (Array.last frames)
