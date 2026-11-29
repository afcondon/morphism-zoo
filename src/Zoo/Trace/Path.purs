-- | Node identity: a node's path from the root, never its array index.
-- |
-- | A path survives a structure growing, shrinking or being reused, which
-- | is what lets a plate key its marks and animate one frame into the next.
module Zoo.Trace.Path
  ( Path(..)
  , root
  , child
  , parent
  , depth
  , pathKey
  , numberChildren
  , withPaths
  , forgetPaths
  , subtreeAt
  ) where

import Prelude

import Control.Comonad.Cofree (Cofree, mkCofree)
import Control.Comonad.Env.Trans (EnvT, runEnvT)
import Control.Monad.State (evalState, get, put)
import Data.Array as Array
import Data.Foldable (class Foldable)
import Data.Maybe (Maybe)
import Data.String (joinWith)
import Data.Tuple (snd)
import Data.Traversable (class Traversable, traverse)
import Matryoshka (class Corecursive, class Recursive, Algebra, cata, embed, project)

-- | The child indices from the root down. The root is the empty path.
newtype Path = Path (Array Int)

derive instance Eq Path
derive instance Ord Path
derive newtype instance Show Path

root :: Path
root = Path []

child :: Path -> Int -> Path
child (Path steps) index = Path (Array.snoc steps index)

parent :: Path -> Maybe Path
parent (Path steps) = Path <<< _.init <$> Array.unsnoc steps

depth :: Path -> Int
depth (Path steps) = Array.length steps

-- | A path as a DOM key: `r`, `r.0`, `r.0.1`, …
pathKey :: Path -> String
pathKey (Path steps) = joinWith "." (Array.cons "r" (show <$> steps))

-- | Give each child of one layer its path, in the functor's traversal
-- | order (for a derived `Traversable`, the order the fields are declared).
numberChildren
  :: forall f a b
   . Traversable f
  => Path
  -> (Path -> a -> b)
  -> f a
  -> f b
numberChildren path name layer = evalState (traverse step layer) 0
  where
  step item = do
    index <- get
    put (index + 1)
    pure (name (child path index) item)

-- | Label every node of a structure with its path. This is a fold, run by
-- | matryoshka's `cata`, into a function that is waiting for the path its
-- | node will be given from above.
-- |
-- | (matryoshka's own `annotateTopDown` cannot do this: it passes the same
-- | starting value to every node, so siblings could never tell themselves
-- | apart. See GAPS.md.)
withPaths :: forall t f. Recursive t f => Traversable f => t -> Cofree f Path
withPaths structure = cata label structure root
  where
  label :: Algebra f (Path -> Cofree f Path)
  label children path = mkCofree path (numberChildren path (\childPath awaiting -> awaiting childPath) children)

-- | Drop the paths again: the labelled structure folded back into the plain one.
forgetPaths :: forall t f. Corecursive t f => Traversable f => Cofree f Path -> t
forgetPaths = cata strip
  where
  strip :: Algebra (EnvT Path f) t
  strip = embed <<< snd <<< runEnvT

-- | The subtree at a path, if there is one: what a node was in the input.
subtreeAt :: forall t f. Recursive t f => Foldable f => Path -> t -> Maybe t
subtreeAt (Path steps) structure = Array.foldM down structure steps
  where
  down current index = Array.index (Array.fromFoldable (project current)) index
