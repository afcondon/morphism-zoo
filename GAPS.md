# GAPS

Library gaps met while rebuilding the Zoo: what the Zoo needed, what was
found, the smallest API that would serve, and what was done. Nothing here was
worked around with a private copy of a library function or a hand-placed
coordinate.

## matryoshka 1.0.0

### `paraM` pairs each child with its parent, not with itself — bug

**To file.** purescript-contrib/purescript-matryoshka v1.0.0,
`src/Matryoshka/Fold.purs:225`. Repro: the para creature's `print` algebra
run by `paraM` in `Identity` on `(2 × 3) + (10 − 2)` (test sentinel in
`test/Test/Main.purs`).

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
the day `paraM` is fixed, as a prompt to go back to the monadic route. Not
filed upstream: Andrew's call.

### `annotateTopDown` never threads its accumulator — bug

**To file.** v1.0.0, `src/Matryoshka/Fold.purs:351`.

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

v1.0.0, `src/Matryoshka/Fold.purs:383`. `universe t = universe =<< children t` never includes `t`, so on a leaf it
is `Nil` and therefore everywhere. Should be `t : (universe =<< children t)`.
Found while reading `Matryoshka.Fold`; recorded so it is not lost.

### `mutu` recomputes: exponential in depth — behaviour worth showing

`mutu f g = g <<< map go <<< project where go x = Tuple (mutu g f x) (mutu f g x)`
(v1.0.0, `src/Matryoshka/Fold.purs:314`) re-runs both folds from every
node. On the mutu creature's example (is 4 even? five nodes) the two
algebras are applied **31** times, not 10 (2^(n+1) − 1 for n). The observed
trace shows every application: the mutu plate has 31 frames, and the
Museum page states the count, read from the trace. A sharing definition (`cata` into a pair) would be linear. Not raised
upstream: Andrew's call.

### dyna's coalgebra steps are not observed — how the plate copes

The dyna plate has to show the amounts the coalgebra lays out, but the
widened carrier only sees the algebra. The plate draws them from
`ana amounts target` — matryoshka's `ana` on the creature's own coalgebra,
a second run made only to have the layers to draw — and the Museum page
says the coalgebra's steps are not in the trace.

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

### `ana` into `Nu` cannot build an infinite structure — found in phase 4

(A new entry; the entries above are unchanged.)

**To file.** v1.0.0: `ana` (`src/Matryoshka/Unfold.purs`, `go a = embed (go <$> f a)`)
builds through `embed`, and the `Corecursive (Nu f) f` instance
(`src/Matryoshka/Class/Corecursive.purs`, `embed = flip unfold (map observe)`)
needs every child layer built first. In strict PureScript, `ana` on a
coalgebra that never stops therefore never returns into `Nu` either: it
overflows the stack. The test suite checks this ("matryoshka's ana into Nu
on an endless coalgebra never returns: it overflows").

**Needed.** The strict/lazy sidebar's one infinite unfold.

**Done.** The sidebar builds it with `fixed-points`' own `Data.Functor.Nu.unfold`
and observes it with matryoshka's `project`, and says why on the page.
Smallest fix upstream: build `Nu` lazily in `ana` (an `anaNu` that is
`unfold`), or document that only `Nu`'s `unfold` is lazy.

## Hylograph libraries

### Sigil: no identity for a type variable in its layout — gap, logged

**Needed.** §5.3: stepping through a derivation should animate the
substituted variable turning into its instance (`f` into `ExpressionF`), by
rendering Sigil's SVG as HATS with keyed marks.

**Found.** `Sigil.Svg.Types.LayoutNode` carries position, text and style but
no key, and `Sigil.Hats.toTree` emits plain positional `elem`s. Two layouts
of two steps cannot be matched mark to mark, so there is nothing to key a
transition on.

**Smallest API.** An optional `key :: Maybe String` on `LText`/`LGroup`
(for a type variable: its name and occurrence index), and `toTree`
emitting keyed folds where keys are present.

**Done (fallback, static).** Each Museum step lists what changed, worked out
by `Zoo.Derivation.changes` from the two compiled signatures as Sigil parses
them: `f ↦ ExpressionF`, "the synonym Algebra is expanded", "the constraint
Recursive is discharged", "the argument … is supplied". The signatures are
set by `Sigil.Html.renderSignature`.

### Sigil: `RenderType` had no `Eq` — fixed upstream

`derive instance Eq RenderType` (purescript-sigil `049b4f0`), so two parsed
types can be compared. Not yet published; the Zoo builds Sigil from the
sibling checkout.

### Specimen: no way to typeset a fragment — fixed upstream

`Specimen.Render.renderFragment :: Array Block -> HTML` (specimen
`b9755bf`): the rows of `renderDocument` without the module header and
foot. The Zoo sets every code block with it.

### Specimen: its stylesheet styles `html, body` — gap, logged

`public/style.css` sets the font family (Inter), weight (300) and background
of `html, body`, so any page that embeds Specimen output inherits them.
The Zoo loads Specimen's stylesheet first and restates its own `body`
(including `font-weight: 400`). Smallest fix: scope those rules to
`main#specimen`. Not changed here because it changes Specimen's own site.

The picture-book skin needed nothing else: it is CSS over Specimen's own
class names and custom properties (`--gutter`, `--accent`, …), in
`public/style.css` under "The picture-book skin for Specimen".

### Specimen: the marginalia pull-quote is styled by fixed values — minor

A declaration's doc comment becomes an editorial pull-quote (cream block,
accent circle, serif drop cap) unless it is very short. Its background,
border and circle are fixed values in `.row > .marginalia`, not custom
properties, so a themed page restyles them by overriding those selectors
(the Zoo does, for both skins: plain prose with an accented first letter).
CSS over Specimen's class names, as the brief allows; recorded because a
`--marginalia-*` set of custom properties would make the next theme free.

### HATS: the update phase mishandled `textContent` — fixed upstream

**Found (phase 2, logged; fixed in phase 3).** `InterpreterTick`'s update
phase skips numeric-looking attributes when applying the template and
interpolates them instead, and treated `textContent` like any other
attribute. So under a GUP update transition a label changing from a
non-number to a number ("×" to "6") was never updated at all (skipped as
numeric; no transition, because its old value is not a number), and a
numeric label would count through fractions.

**Needed (phase 3).** Apo's reused tail slides to a new place, so its labels
need update transitions on `x`/`y` while their text stays exact.

**Done.** purescript-hylograph-selection `29d7eb0`: `textContent` is always
set at once and never interpolated. The Zoo builds HATS from the sibling
checkout; not yet published.

### hylograph-transitions: a started Coordinator never stops on its own — gap, logged

`Coordinator.runFrame` reschedules itself whether or not any consumer is
registered ("keep running, consumers may be added later"), so every plate
keeps a `requestAnimationFrame` loop alive while it is on the page (six on
a Zoo page). Each plate stops its coordinator when it is finalized. Smallest
fix: stop scheduling when the consumer list empties and restart in
`register`. Not changed here: it is a behaviour change in a shared library.

### hylograph-layout: `treeSized` scales x to a width the caller must guess — gap, worked within

`treeSized` computes size-aware relative positions, then scales the x axis
to `config.size.width`, so the caller must know the tree's natural width to
keep boxes from overlapping (too small) or spreading (too large).
`Zoo.Plate.tidy` lays out twice: at unit width, then at the narrowest width
at which every pair of neighbours on a layer is far enough apart for their
boxes and a gap, a width read off the first layout's own positions.
Smallest API: an option to keep the layout's natural pixel scale.

### HATS: no SVG `marker` element — minor

`ElementType` has no `Marker`, so the cover's arrowheads are drawn as small
`Path` triangles computed from each edge's end tangent, rather than one
`marker-end` definition.

### hylograph-layout: `treeSized` wants placeholder coordinates in its input — minor

`treeSized` takes `Tree { x, y, depth | r }` and overwrites `x`, `y` and
`depth`, so the caller fills them with `0.0`. Those two literals are the
only coordinates typed in `Zoo.Plate`; every drawn position comes from the
layout. It also centres x on `[-width/2, width/2]` for a width the caller
must choose; the plate sizes it from the leaf count and derives its viewBox
from the laid-out extents. Smallest API: an entry point
`Tree a -> Tree { x, y, depth, datum :: a }`.

### Sigil: a signature's constraints sit at the end of a full-width leader — worked within, CSS only

**Found (§11.4).** `.sig-full` is a block as wide as its container, and its
preamble (`.sig-preamble`) is a flex row: the quantifier, a dotted leader
that takes all the free space (`.sig-leader { flex: 1 }`), then the
constraints. In a wide column, as in the anatomy room, the constraints end
up far right on a long leader, and the 12–13px fixed sizes in `sigil.css`
make them small beside the body.

**Done.** CSS over Sigil's own class names, in `public/style.css` ("The
anatomy room's two machines"): the machines' `.sig-full` is
`width: fit-content`, so the leader runs only as far as the body line, and
the quantifier and constraints are set at 16px. Sigil's `.sig-fitted` class
does the width part already, but `renderSignature` has no way to ask for
it. Smallest API: a `fitted :: Boolean` (or `className`) option that
`renderSignature` puts on `.sig-full`, and font sizes in `em` so a page's
size carries through.

## Halogen

### `Halogen.HTML.Properties.ARIA` has no `current` — minor

The top bar marks the current creature and view with `aria-current="page"`,
set with `HP.attr (AttrName "aria-current")`. Not an ecosystem library;
recorded so the plain attribute is not mistaken for a workaround.
