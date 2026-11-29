-- | Where the reader is: a page of the book, or a room of the museum.
-- | Routes live in the URL's hash, so the browser's back button and a
-- | pasted link both work.
module Zoo.Route
  ( Route(..)
  , parseRoute
  , printRoute
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), stripPrefix, toLower)
import Zoo.Species (Species, allSpecies)

data Route
  = Cover
  | ZooPage Species
  | MuseumInvite
  | MuseumPage Species
  | AnatomyRoom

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

parseRoute :: String -> Route
parseRoute hash = fromMaybe Cover do
  path <- stripPrefix (Pattern "#/") hash
  case stripPrefix (Pattern "zoo/") path, stripPrefix (Pattern "museum/") path of
    Just slug, _ -> ZooPage <$> speciesFromSlug slug
    _, Just "anatomy" -> Just AnatomyRoom
    _, Just slug -> MuseumPage <$> speciesFromSlug slug
    Nothing, Nothing
      | path == "museum" -> Just MuseumInvite
      | otherwise -> Nothing
