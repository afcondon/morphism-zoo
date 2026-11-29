-- | The two registers a creature is told in, as data.
-- |
-- | Everything here is produced by the creature's module from its trace and
-- | its compiled source: the Zoo's panels are frames of the trace, and every
-- | number in a speech bubble comes from a frame; the Museum's code comes from
-- | the generated snippets.
module Zoo.Register
  ( Panel
  , ZooRegister
  , MuseumRegister
  , DerivationStep
  , Exhibit
  ) where

import Zoo.Generated.Snippets (Snippet)
import Zoo.Plate (Style)
import Zoo.Species (Creature)
import Zoo.Trace.Frame (Frame)

-- | A comic panel: a frame of the trace and what is said about it.
type Panel = { frame :: Frame, speech :: String }

type ZooRegister =
  { panels :: Array Panel
  -- | The one block of code the Zoo shows, on the last panel.
  , algebra :: Snippet
  -- | What the bubble over the scrubbed replay says.
  , replay :: String
  }

-- | One step of a derivation: its signature (from the compiled binding) and
-- | what changed (from the binding's doc comment).
type DerivationStep = { signature :: String, annotation :: String, shownAs :: String }

type MuseumRegister =
  { example :: String
  , code :: Array Snippet
  , derivation :: Array DerivationStep
  , punchline :: String
  , plateCaption :: String
  -- | Paragraphs beside the derivation (with `backticked` code), each
  -- | written from the trace or the registry where it states a fact.
  , notes :: Array String
  }

-- | A creature told in both registers.
type Exhibit =
  { creature :: Creature
  , trace :: Array Frame
  , style :: Style
  , zoo :: ZooRegister
  , museum :: MuseumRegister
  }
