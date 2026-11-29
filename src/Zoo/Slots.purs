module Zoo.Slots
  ( Slots
  , plateSlot
  , drawingSlot
  ) where

import Type.Proxy (Proxy(..))
import Zoo.HatsView as HatsView
import Zoo.PlateView as PlateView

type Slots = ( plate :: PlateView.Slot, drawing :: HatsView.Slot )

plateSlot :: Proxy "plate"
plateSlot = Proxy

drawingSlot :: Proxy "drawing"
drawingSlot = Proxy
