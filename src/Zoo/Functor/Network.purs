-- | A neural network's layers as a base functor assembled from parts:
-- | one functor per kind of layer, joined by `Coproduct` (Swierstra's
-- | "data types à la carte"). It is the Zoo's one base functor that is not
-- | written as a single `data` declaration, and the only one that says
-- | each kind of node can be defined, and folded, on its own.
-- |
-- | A dense layer states only its own width. The width it reads from is the
-- | width of the layer before it, so a mismatch between neighbouring layers
-- | cannot be written. The fold that works the widths out is a `cata` whose
-- | carrier is a function (`Int -> …`). A bottom-up fold delivers a value
-- | that flows top-down because what each layer hands upward is "give me
-- | the width above you and I will finish the job".
-- |
-- | Brought here 2026-11-30 from the hylograph-nn showcase (archived),
-- | where a dense layer also took its input width as a number that was
-- | never checked.
module Zoo.Functor.Network
  ( InputF(..)
  , DenseF(..)
  , OutputF(..)
  , NetworkF
  , Network
  , input
  , dense
  , output
  , LayerKind(..)
  , Layer
  , layers
  , parameterCount
  , mnist
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (class Foldable, sum)
import Data.Functor.Coproduct (Coproduct, coproduct, left, right)
import Data.Functor.Mu (Mu)
import Data.Traversable (class Traversable)
import Matryoshka (Algebra, cata, embed)

-- | Where the data comes in: its width, then the rest of the network.
data InputF next = InputF Int next

-- | A fully connected layer: its own width, then the rest of the network.
data DenseF next = DenseF Int next

-- | The last layer: its width. Nothing follows it.
data OutputF :: Type -> Type
data OutputF next = OutputF Int

derive instance Functor InputF
derive instance Foldable InputF
derive instance Traversable InputF
derive instance Functor DenseF
derive instance Foldable DenseF
derive instance Traversable DenseF
derive instance Functor OutputF
derive instance Foldable OutputF
derive instance Traversable OutputF

-- | One layer of a network, of any of the three kinds.
type NetworkF = Coproduct InputF (Coproduct DenseF OutputF)

type Network = Mu NetworkF

input :: Int -> Network -> Network
input width rest = embed (left (InputF width rest))

dense :: Int -> Network -> Network
dense width rest = embed (right (left (DenseF width rest)))

output :: Int -> Network
output width = embed (right (right (OutputF width)))

data LayerKind = Input | Dense | Output

derive instance Eq LayerKind

instance Show LayerKind where
  show = case _ of
    Input -> "Input"
    Dense -> "Dense"
    Output -> "Output"

-- | A layer once its neighbours are known: its kind, its width, and how
-- | many weights feed it (one per incoming connection plus a bias per unit).
type Layer = { kind :: LayerKind, width :: Int, weights :: Int }

-- | The layers in order, by one `cata`. The carrier takes the width of the
-- | layer above, so each layer's weights can be counted as it is folded.
layers :: Network -> Array Layer
layers network = cata step network 0
  where
  step :: Algebra NetworkF (Int -> Array Layer)
  step = coproduct fromInput (coproduct fromDense fromOutput)

  fromInput (InputF width rest) _ =
    Array.cons { kind: Input, width, weights: 0 } (rest width)

  fromDense (DenseF width rest) above =
    Array.cons { kind: Dense, width, weights: (above + 1) * width } (rest width)

  fromOutput (OutputF width) above =
    [ { kind: Output, width, weights: (above + 1) * width } ]

parameterCount :: Network -> Int
parameterCount = sum <<< map _.weights <<< layers

-- | The classic MNIST digit classifier, 784 → 256 → 128 → 64 → 10. Of its
-- | 242,762 parameters, 200,960 (83%) feed the first dense layer, which a
-- | drawing of circles and lines shows as no heavier than the rest.
mnist :: Network
mnist =
  input 784
    $ dense 256
    $ dense 128
    $ dense 64
    $ output 10
