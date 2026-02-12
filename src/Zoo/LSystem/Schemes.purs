-- | L-System Recursion Schemes
-- |
-- | The heart of the L-system visualization: expressing expansion and
-- | interpretation as recursion schemes.
-- |
-- | ## The Hylomorphism
-- |
-- | An L-system rendering is a textbook hylomorphism:
-- |
-- |   data → unfold (ana) → intermediate structure → fold (cata) → result
-- |   seed → expand rules → expanded string → interpret turtle → segments
-- |
-- | In category theory terms:
-- |   hylo = cata ∘ ana
-- |   render = interpret ∘ expand
-- |
-- | ## The Apomorphism
-- |
-- | For lazy/infinite generation, we use an apomorphism - an unfold that
-- | can terminate early by providing a pre-computed result:
-- |
-- |   apo :: (a → f (Either (Fix f) a)) → a → Fix f
-- |
-- | The coalgebra can return:
-- |   - Right a: continue unfolding
-- |   - Left (Fix f): stop here with this result
-- |
-- | This lets us stop expanding when the viewport is filled.
module Zoo.LSystem.Schemes where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Int (toNumber) as Int
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number (cos, pow, sin) as Number
import Data.String.CodeUnits as String
import Zoo.LSystem.Types (ExpansionState, LSystem, RenderConfig, Segment, TurtleStack, TurtleState, Viewport, emptyBounds, expandBounds, initialTurtle, toRadians, viewportFilled)

-- =============================================================================
-- The Anamorphism: Expand Grammar
-- =============================================================================

-- | Expand an L-system string by one iteration.
-- | This is the coalgebra for our unfold.
-- |
-- | For each character:
-- |   - If there's a production rule, apply it
-- |   - Otherwise, keep the character unchanged
expandOnce :: LSystem -> String -> String
expandOnce sys str =
  String.toCharArray str
    # map (\c -> fromMaybe (String.singleton c) (Map.lookup c sys.rules))
    # Array.fold

-- | Expand an L-system n times.
-- | This is ana applied n times (iterated anamorphism).
-- |
-- | expand 0 sys = sys.axiom
-- | expand n sys = expandOnce sys (expand (n-1) sys)
expand :: Int -> LSystem -> String
expand n sys = iterate n (expandOnce sys) sys.axiom
  where
  iterate :: forall a. Int -> (a -> a) -> a -> a
  iterate 0 _ x = x
  iterate m f x = iterate (m - 1) f (f x)

-- =============================================================================
-- The Catamorphism: Interpret as Turtle Graphics
-- =============================================================================

-- | Turtle command - the intermediate representation
data TurtleCmd
  = Forward           -- F, A, B, etc. - draw forward
  | TurnLeft          -- + - turn left by angle
  | TurnRight         -- - - turn right by angle
  | Push              -- [ - save state
  | Pop               -- ] - restore state
  | NoOp              -- Unknown character

-- | Parse a character into a turtle command.
-- | This is the interpretation mapping.
parseCmd :: Char -> TurtleCmd
parseCmd = case _ of
  'F' -> Forward
  'G' -> Forward  -- Some L-systems use G as a second forward
  'A' -> Forward  -- Variables that draw
  'B' -> Forward
  '0' -> Forward
  '1' -> Forward
  '+' -> TurnLeft
  '-' -> TurnRight
  '[' -> Push
  ']' -> Pop
  _   -> NoOp

-- | Interpretation state during the fold.
type InterpState =
  { turtle :: TurtleState
  , stack :: TurtleStack
  , segments :: Array Segment
  , depth :: Int
  }

initialState :: InterpState
initialState =
  { turtle: initialTurtle
  , stack: []
  , segments: []
  , depth: 0
  }

-- | Execute one turtle command.
-- | This is the algebra for our fold.
-- |
-- | The algebra (TurtleCmd × State) → State says:
-- | "Given a command and current state, produce new state"
executeCmd :: Number -> Number -> TurtleCmd -> InterpState -> InterpState
executeCmd angle stepLength cmd state = case cmd of
  Forward ->
    let
      -- Calculate new position
      newX = state.turtle.x + stepLength * Number.cos state.turtle.angle
      newY = state.turtle.y + stepLength * Number.sin state.turtle.angle

      -- Create segment if pen is down
      segment = { x1: state.turtle.x
                , y1: state.turtle.y
                , x2: newX
                , y2: newY
                , depth: state.depth
                }

      newSegments = if state.turtle.penDown
                    then Array.snoc state.segments segment
                    else state.segments

      newTurtle = state.turtle { x = newX, y = newY }
    in
      state { turtle = newTurtle, segments = newSegments }

  TurnLeft ->
    state { turtle = state.turtle { angle = state.turtle.angle - toRadians angle } }

  TurnRight ->
    state { turtle = state.turtle { angle = state.turtle.angle + toRadians angle } }

  Push ->
    state { stack = Array.cons state.turtle state.stack
          , depth = state.depth + 1
          }

  Pop ->
    case Array.uncons state.stack of
      Nothing -> state  -- Stack underflow - ignore
      Just { head, tail } ->
        state { turtle = head
              , stack = tail
              , depth = max 0 (state.depth - 1)
              }

  NoOp -> state

-- | Interpret a string as turtle commands, producing segments.
-- | This is the catamorphism: fold the string into a result.
-- |
-- | interpret angle stepLength str = foldl (flip (executeCmd angle stepLength ∘ parseCmd)) initialState (toCharArray str)
interpret :: Number -> Number -> String -> Array Segment
interpret angle stepLength str =
  let
    chars = String.toCharArray str
    cmds = map parseCmd chars
    finalState = foldl (flip (executeCmd angle stepLength)) initialState cmds
  in
    finalState.segments

-- =============================================================================
-- The Hylomorphism: Expand then Interpret
-- =============================================================================

-- | Render an L-system: expand n times, then interpret.
-- | This is the hylomorphism: hylo = cata ∘ ana
-- |
-- | Note: In a true hylomorphism, the intermediate structure (expanded string)
-- | is never materialized - it's fused away. Here we do materialize it for
-- | clarity, but a production version could use streaming.
render :: Int -> LSystem -> RenderConfig -> Array Segment
render iterations sys config =
  let
    -- Ana: expand the grammar
    expanded = expand iterations sys

    -- Cata: interpret as turtle graphics
    -- Scale step length by iteration to keep size manageable
    scaledStep = config.stepLength * Number.pow config.lengthScale (Int.toNumber iterations)
  in
    interpret sys.angle scaledStep expanded

-- =============================================================================
-- The Apomorphism: Lazy Expansion
-- =============================================================================

-- | Either type for apomorphism
-- | Left = stop with this result, Right = continue
data LSystemEither a b = Stop a | Continue b

-- | Lazy expansion that stops when viewport is filled.
-- | This is the apomorphism: an unfold with early termination.
-- |
-- | The coalgebra returns:
-- |   - Continue state: keep expanding
-- |   - Stop segments: we're done, here's the result
expandLazy :: LSystem -> RenderConfig -> Viewport -> ExpansionState -> Array Segment
expandLazy sys config viewport = go
  where
  go :: ExpansionState -> Array Segment
  go state
    -- Check if we should stop
    | viewportFilled viewport state.bounds = state.segments
    -- Check iteration limit (safety valve)
    | state.iteration > 10 = state.segments
    -- Otherwise, expand one more iteration
    | otherwise =
        let
          -- Expand the string
          newString = expandOnce sys state.currentString

          -- Interpret to get segments
          scaledStep = config.stepLength * Number.pow config.lengthScale (Int.toNumber state.iteration)
          newSegments = interpret sys.angle scaledStep newString

          -- Compute new bounds
          newBounds = foldl expandBounds state.bounds newSegments

          -- New state
          newState =
            { currentString: newString
            , iteration: state.iteration + 1
            , segments: newSegments
            , bounds: newBounds
            , continuation: Nothing  -- Could store resumption point
            }
        in
          go newState

-- | Initial expansion state from an L-system
initialExpansion :: LSystem -> ExpansionState
initialExpansion sys =
  { currentString: sys.axiom
  , iteration: 0
  , segments: []
  , bounds: emptyBounds
  , continuation: Nothing
  }

-- | Render lazily until viewport is filled
renderLazy :: LSystem -> RenderConfig -> Viewport -> Array Segment
renderLazy sys config viewport =
  expandLazy sys config viewport (initialExpansion sys)

-- =============================================================================
-- Parametric Drift (Bonus: Variation as you scroll)
-- =============================================================================

-- | L-system with parameters that can drift.
type ParametricLSystem =
  { base :: LSystem
  , angleDrift :: Number -> Number   -- scroll position → angle modifier
  , lengthDrift :: Number -> Number  -- scroll position → length modifier
  }

-- | Apply drift to create a varied L-system
applyDrift :: ParametricLSystem -> Number -> LSystem
applyDrift psys scrollY =
  psys.base { angle = psys.base.angle + psys.angleDrift scrollY }

-- | Render with drift applied
renderWithDrift :: ParametricLSystem -> Int -> RenderConfig -> Number -> Array Segment
renderWithDrift psys iterations config scrollY =
  let driftedSys = applyDrift psys scrollY
  in render iterations driftedSys config

