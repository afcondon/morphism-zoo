-- | The sizes a plate is drawn at. These are dimensions, not positions:
-- | every position on a plate comes from `hylograph-layout`, which is given
-- | these sizes.
module Zoo.Plate.Measure
  ( nodeRadius
  , haloRadius
  , layerGap
  , siblingGap
  , margin
  ) where

-- | The radius of a node's disc.
nodeRadius :: Number
nodeRadius = 30.0

-- | The glow around the node the algebra is working on.
haloRadius :: Number
haloRadius = 42.0

-- | Vertical space between the bottom of one layer and the top of the next.
layerGap :: Number
layerGap = 34.0

-- | Horizontal space between neighbouring discs.
siblingGap :: Number
siblingGap = 28.0

-- | Room left around the drawing inside the plate.
margin :: Number
margin = 16.0
