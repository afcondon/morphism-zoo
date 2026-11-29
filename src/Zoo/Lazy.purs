-- | Strict and lazy: the Museum's sidebar on the two fixed points.
-- |
-- | PureScript is strict, so a structure built by an unfold into `Mu` must
-- | be finite: every layer is built before the unfold returns. `fixed-points`
-- | also ships `Nu`, the greatest fixed point, which holds a seed and a
-- | coalgebra and is observed one layer at a time, so it may go on for ever.
-- | matryoshka 1.0.0 gives both `Mu` and `Nu` instances of `Recursive` and
-- | `Corecursive`.
-- |
-- | The sidebar's one infinite unfold is built with `Nu`'s own `unfold` and
-- | observed with matryoshka's `project`. It is not built with matryoshka's
-- | `ana`: `ana` builds through `embed`, which asks for every layer at once,
-- | and on a coalgebra that never stops it never returns (the test suite
-- | checks that it overflows; GAPS.md).
module Zoo.Lazy
  ( Sidebar
  , sidebarsFor
  , countUp
  , naturals
  , firstFew
  , observed
  ) where

import Prelude

import Data.Functor.Nu (Nu, unfold)
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Data.Unfoldable (unfoldr)
import Matryoshka (Coalgebra, project)
import Zoo.Functor.List (ListF(..))
import Zoo.Generated.Snippets (Snippet, snippets)
import Zoo.Species (Species(..))

type Sidebar = { title :: String, paragraphs :: Array String, code :: Array Snippet }

-- snippet:begin lazy-naturals
-- | Count up from a seed, for ever: a coalgebra with no `Nil`.
countUp :: Coalgebra (ListF Int) Int
countUp number = Cons number (number + 1)

-- | `Nu`'s own `unfold` keeps the seed and the coalgebra; nothing is built.
naturals :: Nu (ListF Int)
naturals = unfold 0 countUp

-- | Look at the first few layers, one at a time, with matryoshka's `project`.
firstFew :: Int -> Nu (ListF Int) -> Array Int
firstFew count stream = unfoldr next { count, stream }
  where
  next remaining
    | remaining.count <= 0 = Nothing
    | otherwise = case project remaining.stream of
        Nil -> Nothing
        Cons number rest -> Just (Tuple number { count: remaining.count - 1, stream: rest })
-- snippet:end lazy-naturals

observed :: Array Int
observed = firstFew 5 naturals

sidebar :: Sidebar
sidebar =
  { title: "Strict and lazy: Mu and Nu"
  , paragraphs:
      [ "PureScript is strict. An unfold into `Mu`, the least fixed point, builds every layer before it returns, so the seed must run out: `Mu` is finite data, safe to fold. That is why every unfold in this zoo stops."
      , "`fixed-points` also ships `Nu`, the greatest fixed point. A `Nu` holds a seed and a coalgebra and makes a layer only when one is asked for, so it may go on for ever: safe to unfold, and observed a layer at a time. matryoshka 1.0.0 gives both `Mu` and `Nu` instances of `Recursive` and `Corecursive`."
      , "Below, the natural numbers, for ever, built with `Nu`'s own `unfold`. Observing the first five layers gives "
          <> show observed
          <> ". Built with matryoshka's `ana` instead, the same stream would never return: `ana` builds through `embed`, which wants every layer at once. The test suite checks that it overflows."
      ]
  , code: [ snippets.lazyNaturals ]
  }

-- | The pages that carry the sidebar: the two unfolds that build lists.
sidebarsFor :: Species -> Array Sidebar
sidebarsFor = case _ of
  Ana -> [ sidebar ]
  Futu -> [ sidebar ]
  _ -> []
