-- | The sizes a plate is drawn at. These are dimensions, not positions:
-- | every position on a plate comes from `hylograph-layout`, which is given
-- | these sizes (a caption's position is its node's, moved down by these).
module Zoo.Plate.Measure
  ( nodeRadius
  , haloRadius
  , layerGap
  , siblingGap
  , margin
  , captionGap
  , captionHeight
  , characterWidth
  , noteRise
  , shortText
  , coverLayerGap
  ) where

import Prelude

import Data.String as String

-- | The radius of a node's disc.
nodeRadius :: Number
nodeRadius = 30.0

-- | The glow around the node a step is working on.
haloRadius :: Number
haloRadius = 42.0

-- | Space between the bottom of one layer and the top of the next.
layerGap :: Number
layerGap = 34.0

-- | Space between neighbouring discs.
siblingGap :: Number
siblingGap = 28.0

-- | Room left around the drawing inside the plate.
margin :: Number
margin = 16.0

-- | From a disc's edge to the middle of its caption.
captionGap :: Number
captionGap = 20.0

-- | The height a caption line takes up.
captionHeight :: Number
captionHeight = 30.0

-- | The width of one character of a caption, for sizing a node's box.
characterWidth :: Number
characterWidth = 11.0

-- | How far above a disc's centre its note sits.
noteRise :: Number
noteRise = 44.0

-- | Text that fits inside a disc.
shortText :: String -> Boolean
shortText text = String.length text <= 3

-- | Space between the cover's rows, room for the arcs between duals.
coverLayerGap :: Number
coverLayerGap = 90.0
