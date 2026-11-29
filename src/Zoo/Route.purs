-- | Where the reader is: the cover, the anatomy room, or one of the three
-- | views of a creature (its story, its reel, its anatomy). Routes live in
-- | the URL's hash, so the browser's back button and a pasted link both
-- | work.
-- |
-- | The routes of the book before the three views (`#/zoo/<c>`,
-- | `#/museum/<c>`, their `/play` routes and `#/museum`) still parse, to the
-- | page that now holds what they showed; `printRoute` only ever writes the
-- | new ones, so the app can tell an old link from a new one and replace it.
module Zoo.Route
  ( Route(..)
  , View(..)
  , Reel(..)
  , ViewKind(..)
  , allViewKinds
  , kindOf
  , viewOfKind
  , viewKindName
  , parseRoute
  , printRoute
  , speciesSlug
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), split, stripPrefix, toLower)
import Zoo.Species (Species, allSpecies)

-- | What Watch plays: the creature's plate, or one of its law-transformation
-- | morphs, by name.
data Reel
  = PlateReel
  | MorphReel String

derive instance Eq Reel

-- | The three views of a creature, all at the same level.
data View
  = Story
  | Watch Reel
  | Anatomy

derive instance Eq View

-- | A view without its reel: what the Story · Watch · Anatomy switch names.
data ViewKind
  = StoryKind
  | WatchKind
  | AnatomyKind

derive instance Eq ViewKind

allViewKinds :: Array ViewKind
allViewKinds = [ StoryKind, WatchKind, AnatomyKind ]

kindOf :: View -> ViewKind
kindOf = case _ of
  Story -> StoryKind
  Watch _ -> WatchKind
  Anatomy -> AnatomyKind

-- | The view a switch (or another creature) opens: Watch opens at the
-- | creature's own plate, since another creature's morphs are not this one's.
viewOfKind :: ViewKind -> View
viewOfKind = case _ of
  StoryKind -> Story
  WatchKind -> Watch PlateReel
  AnatomyKind -> Anatomy

viewKindName :: ViewKind -> String
viewKindName = case _ of
  StoryKind -> "Story"
  WatchKind -> "Watch"
  AnatomyKind -> "Anatomy"

data Route
  = Cover
  | AnatomyRoom
  | CreatureView Species View

derive instance Eq Route

speciesSlug :: Species -> String
speciesSlug = toLower <<< show

speciesFromSlug :: String -> Maybe Species
speciesFromSlug slug = Array.find (\species -> speciesSlug species == slug) allSpecies

printRoute :: Route -> String
printRoute = case _ of
  Cover -> "#/"
  AnatomyRoom -> "#/museum/anatomy"
  CreatureView species view -> "#/" <> speciesSlug species <> "/" <> case view of
    Story -> "story"
    Watch PlateReel -> "watch"
    Watch (MorphReel name) -> "watch/" <> name
    Anatomy -> "anatomy"

parseRoute :: String -> Route
parseRoute hash = fromMaybe Cover do
  path <- stripPrefix (Pattern "#/") hash
  case split (Pattern "/") path of
    [ "museum", "anatomy" ] -> Just AnatomyRoom
    [ slug, "story" ] -> view slug Story
    [ slug, "watch" ] -> view slug (Watch PlateReel)
    [ slug, "watch", name ] -> view slug (Watch (MorphReel name))
    [ slug, "anatomy" ] -> view slug Anatomy
    -- The old book's routes, kept working.
    [ "zoo", slug ] -> view slug Story
    [ "zoo", slug, "play" ] -> view slug (Watch PlateReel)
    [ "museum" ] -> Just Cover
    [ "museum", slug ] -> view slug Anatomy
    [ "museum", slug, "play" ] -> view slug (Watch PlateReel)
    [ "museum", slug, "play", name ] -> view slug (Watch (MorphReel name))
    _ -> Nothing
  where
  view slug which = (\species -> CreatureView species which) <$> speciesFromSlug slug
