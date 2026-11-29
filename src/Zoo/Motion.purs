-- | Motion: ticking a plate's transitions, or not, for a reader who has
-- | asked for reduced motion.
module Zoo.Motion
  ( prefersReducedMotion
  , animate
  ) where

import Prelude

import Effect (Effect)
import Effect.Ref as Ref
import Hylograph.HATS.Transitions (HATSTransitions, TransitionResult(..), tickTransitions)
import Hylograph.Transition.Coordinator (Coordinator, TickResult(..))
import Hylograph.Transition.Coordinator as Coordinator

foreign import prefersReducedMotionImpl :: Effect Boolean

prefersReducedMotion :: Effect Boolean
prefersReducedMotion = prefersReducedMotionImpl

-- | Hand a rerender's transitions to the coordinator, or, with reduced
-- | motion, finish them at once: the frame changes without tweening.
animate :: Boolean -> Coordinator -> HATSTransitions -> Effect Unit
animate reduced coordinator transitions
  -- With reduced motion, one tick longer than any transition finishes them.
  | reduced = void (tickTransitions 1.0e9 transitions)
  | otherwise = do
      current <- Ref.new transitions
      void $ Coordinator.register coordinator
        { tick: \elapsed -> do
            running <- Ref.read current
            tickTransitions elapsed running >>= case _ of
              Complete -> pure Completed
              Running next -> Ref.write next current $> StillRunning
        , onComplete: pure unit
        }
