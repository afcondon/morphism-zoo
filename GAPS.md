# GAPS

Library gaps met while rebuilding the Zoo: what the Zoo needed, what was
found, the smallest API that would serve, and what was done. Nothing here was
worked around with a private copy of a library function or a hand-placed
coordinate.

## matryoshka 1.0.0

### `paraM` pairs each child with its parent, not with itself — bug

**Found.** `Matryoshka.Fold.paraM`:

```purescript
paraM f = go
  where
  go t = f =<< traverse (map (Tuple t) <<< go) (project t)
```

`Tuple t` closes over the *parent* `t`, so every child's result arrives
paired with its parent node instead of the child. Pure `para` gets it right
(`g t = Tuple t (go t)`). On the para creature's example the algebra sees
the wrong "original" child and prints `2 × (3) + (10 − (2))` instead of
`2 × 3 + (10 − 2)`.

**Smallest fix.** `go t = f =<< traverse (\child -> Tuple child <$> go child) (project t)`.

**Done.** The Zoo observes `para` through a widened carrier over pure `para`
instead (`Zoo.Trace.Observe.observePara`). The test suite carries a sentinel,
"upstream: matryoshka 1.0.0 paraM still differs from para", which will fail
the day `paraM` is fixed, as a prompt to go back to the monadic route. An
upstream PR is Andrew's call.

### `annotateTopDown` never threads its accumulator — bug

**Found.**

```purescript
annotateTopDown f z = go
  where
  go t = let ft = project t in mkCofree (f z ft) (map go ft)
```

`z` is the starting value at every depth; nothing computed at a parent
reaches its children. And even if it did, every child of a node would get
the same value, so siblings could never be told apart.

**Needed.** A path label per node (§5.1, option 3).

**Done.** `Zoo.Trace.Path.withPaths` labels nodes with a `cata` into
`Path -> Cofree f Path`, numbering children with `traverse` in `State`.

**Smallest fix upstream.** `go z t = let ft = project t; a = f z ft in mkCofree a (map (go a) ft)`.
A per-child variant needs a `TraversableWithIndex`-style hook; out of scope.

### `universe` is always empty — bug (not used by the Zoo)

`universe t = universe =<< children t` never includes `t`, so on a leaf it
is `Nil` and therefore everywhere. Should be `t : (universe =<< children t)`.
Found while reading `Matryoshka.Fold`; recorded so it is not lost.

### `mutu` recomputes: exponential in depth — behaviour worth showing

`mutu f g = g <<< map go <<< project where go x = Tuple (mutu g f x) (mutu f g x)`
re-runs both folds from every node. On the mutu creature's example (is 4
even? five nodes) the two algebras are applied **31** times, not 10. The
observed trace shows every application, so the mutu plate (phase 3) will
show the recomputation honestly. A sharing definition (`gcata` with a
pairing distributive law, or `cata` into a pair) would be linear; whether to
say so on the page, and whether to raise it upstream, is Andrew's call.

### No monadic variants for `zygo`, `gapo`, `mutu`, `histo`, `dyna`

Expected, and the brief planned for it: these are observed through widened
carriers (§5.1, option 2). `gapo`'s result is a plain structure, so its
carrier is the structure itself, unfolded at `Mu (EnvT step f)` and read
back in pre-order. `dyna`'s coalgebra applications cannot be observed this
way (only its algebra's are); if the dyna plate needs them, `ghyloM` with
`distHisto`/`distAna` is the route to try in phase 3.

### No list or natural-number pattern functors

matryoshka ships only `CoEnvT`; its own tests define `ListF`. The Zoo
defines `ListF`, `NaturalF`, `ExpressionF` and `SplitF` in `Zoo.Functor.*`.
These are base functors, not schemes.
