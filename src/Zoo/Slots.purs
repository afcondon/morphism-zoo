module Zoo.Slots
  ( Slots
  , plateSlot
  , drawingSlot
  , playbackSlot
  ) where

import Type.Proxy (Proxy(..))
import Zoo.HatsView as HatsView
import Zoo.PlateView as PlateView
import Zoo.Playback as Playback

type Slots = ( plate :: PlateView.Slot, drawing :: HatsView.Slot, playback :: Playback.Slot )

plateSlot :: Proxy "plate"
plateSlot = Proxy

drawingSlot :: Proxy "drawing"
drawingSlot = Proxy

playbackSlot :: Proxy "playback"
playbackSlot = Proxy
