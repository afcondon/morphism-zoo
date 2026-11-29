module Zoo.Slots
  ( Slots
  , plateSlot
  ) where

import Type.Proxy (Proxy(..))
import Zoo.PlateView as PlateView

type Slots = ( plate :: PlateView.Slot )

plateSlot :: Proxy "plate"
plateSlot = Proxy
