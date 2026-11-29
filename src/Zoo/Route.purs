-- | Where the reader is: a page of the book, a room of the museum, or a
-- | playback open over either. Routes live in the URL's hash, so the
-- | browser's back button and a pasted link both work; opening a playback
-- | pushes a route, so Back closes it, and reloading it opens it again.
module Zoo.Route
  ( Route(..)
  , Reel(..)
  , parseRoute
  , printRoute
  , beneath
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), split, stripPrefix, toLower)
import Zoo.Species (Species, allSpecies)

-- | What a Museum playback plays: the creature's plate, or one of its
-- | law-transformation morphs, by name.
data Reel
  = PlateReel
  | MorphReel String

derive instance Eq Reel

data Route
  = Cover
  | ZooPage Species
  | MuseumInvite
  | MuseumPage Species
  | AnatomyRoom
  | ZooPlayback Species
  | MuseumPlayback Species Reel

derive instance Eq Route

speciesSlug :: Species -> String
speciesSlug = toLower <<< show

speciesFromSlug :: String -> Maybe Species
speciesFromSlug slug = Array.find (\species -> speciesSlug species == slug) allSpecies

printRoute :: Route -> String
printRoute = case _ of
  Cover -> "#/"
  ZooPage species -> "#/zoo/" <> speciesSlug species
  MuseumInvite -> "#/museum"
  MuseumPage species -> "#/museum/" <> speciesSlug species
  AnatomyRoom -> "#/museum/anatomy"
  ZooPlayback species -> "#/zoo/" <> speciesSlug species <> "/play"
  MuseumPlayback species PlateReel -> "#/museum/" <> speciesSlug species <> "/play"
  MuseumPlayback species (MorphReel name) -> "#/museum/" <> speciesSlug species <> "/play/" <> name

parseRoute :: String -> Route
parseRoute hash = fromMaybe Cover do
  path <- stripPrefix (Pattern "#/") hash
  case split (Pattern "/") path of
    [ "zoo", slug ] -> ZooPage <$> speciesFromSlug slug
    [ "zoo", slug, "play" ] -> ZooPlayback <$> speciesFromSlug slug
    [ "museum" ] -> Just MuseumInvite
    [ "museum", "anatomy" ] -> Just AnatomyRoom
    [ "museum", slug ] -> MuseumPage <$> speciesFromSlug slug
    [ "museum", slug, "play" ] -> (\species -> MuseumPlayback species PlateReel) <$> speciesFromSlug slug
    [ "museum", slug, "play", name ] -> (\species -> MuseumPlayback species (MorphReel name)) <$> speciesFromSlug slug
    _ -> Nothing

-- | The page a playback is open over (a page is beneath itself).
beneath :: Route -> Route
beneath = case _ of
  ZooPlayback species -> ZooPage species
  MuseumPlayback species _ -> MuseumPage species
  other -> other
