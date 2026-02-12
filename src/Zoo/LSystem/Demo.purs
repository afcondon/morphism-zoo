-- | L-System Demo
-- |
-- | Simple demo to test the L-system implementation.
-- | Generates SVG output for classic L-systems.
module Zoo.LSystem.Demo where

import Prelude

import Data.Array as Array
import Effect (Effect)
import Effect.Console (log)
import Zoo.LSystem.Grammar (dragonCurve, fractalPlant, kochCurve, kochSnowflake)
import Zoo.LSystem.Schemes (render)
import Zoo.LSystem.Render (segmentsToSVG, segmentsToColoredSVG)
import Zoo.LSystem.Types (defaultRenderConfig)

-- =============================================================================
-- Demo Functions
-- =============================================================================

-- | Render a Koch curve at 4 iterations
demoKoch :: Effect Unit
demoKoch = do
  let segments = render 4 kochCurve defaultRenderConfig
  let svg = segmentsToSVG defaultRenderConfig segments
  log $ "Koch Curve (4 iterations, " <> show (Array.length segments) <> " segments):"
  log svg

-- | Render Koch snowflake
demoSnowflake :: Effect Unit
demoSnowflake = do
  let segments = render 3 kochSnowflake defaultRenderConfig
  let svg = segmentsToSVG defaultRenderConfig segments
  log $ "Koch Snowflake (3 iterations):"
  log svg

-- | Render dragon curve
demoDragon :: Effect Unit
demoDragon = do
  let segments = render 10 dragonCurve defaultRenderConfig
  let svg = segmentsToSVG defaultRenderConfig segments
  log $ "Dragon Curve (10 iterations):"
  log svg

-- | Render fractal plant with depth coloring
demoPlant :: Effect Unit
demoPlant = do
  let config = defaultRenderConfig { stepLength = 5.0, lengthScale = 0.6 }
  let segments = render 5 fractalPlant config
  let svg = segmentsToColoredSVG config segments
  log $ "Fractal Plant (5 iterations, depth-colored):"
  log svg

-- | Run all demos
runDemos :: Effect Unit
runDemos = do
  log "=== L-System Demos ==="
  log ""
  demoKoch
  log ""
  demoSnowflake
  log ""
  demoDragon
  log ""
  demoPlant
  log ""
  log "=== Done ==="
