# The Morphism Zoo

**Visit it at [zoo.hylograph.net](https://zoo.hylograph.net).**

Recursion schemes, as [matryoshka](https://pursuit.purescript.org/packages/purescript-matryoshka)
ships them. Every creature has three views, all at the same level:

- **Story** (`#/<creature>/story`), the picture book, in two columns: the
  portrait, large, with the title, caption and credit beneath it, stays in
  view on the left while the explanation (comic panels, speech bubbles, the
  algebra in the picture-book skin) scrolls on the right; on a narrow
  screen the two stack.
- **Watch** (`#/<creature>/watch[/<reel>]`), the room between the two
  wings: the creature's run stepped through on a fixed stage, with the
  Museum's law transformations listed under it as further reels.
- **Anatomy** (`#/<creature>/anatomy`), the Anatomical Museum, after Tufte:
  the creature's signature, its code, a still plate, and a numbered
  derivation from matryoshka's signature down to the concrete one.

One top bar sits over every view: the title (to the cover), the eleven
creatures as dots in book order, and the Story · Watch · Anatomy switch.
A dot keeps the view, the switch keeps the creature; ← and → move between
creatures on Story and Anatomy, and step the reel on Watch. The cover (the
mirror, and the way into the Museum) and the anatomy room
(`#/museum/anatomy`) are pages of their own. The old routes (`#/zoo/<c>`,
`#/museum/<c>`, their `/play` routes, `#/museum`) are replaced in place by
the routes they now mean.

Portraits are data, one row per species in `Zoo.Portraits` (source,
description, caption, credit), so a later commission replaces the table,
not code. They are John Tenniel's *Alice* illustrations (`public/plates/`,
sources in `public/plates/CREDITS.md`; nine creatures, with para and gapo
still to come), shown as line art multiplied over a wash of the creature's
colour; the Jabberwock keeps the reptile house. The scans stay as they
came; the page uses the 900px copies in `public/plates/web/` (`make
plates`).

Everything on screen is computed or compiled: the plates are frames of an
observed matryoshka run, drawn by HATS with layout from hylograph-layout;
every number in a bubble comes from a frame; every line of code is extracted
from compiled source and set by Sigil (signatures) or Specimen (code
blocks); the cover's arrows (phase 4) come from a registry of tested laws.

The rebuild's brief is `docs/kb/plans/morphism-zoo-rebuild.md` in the
afc-work docs repo. All five phases are done: the eleven creatures in both
registers; the cover, a mirror of folds and unfolds whose arrows are drawn
from the law registry; one law animated (para becoming zygo with `embed`,
and its mirror, apo becoming gapo with `project`); the strict/lazy sidebar
(`Mu` and `Nu`); and the anatomy room (every generalised scheme as `gcata`
or `gana` with its distributive law). The reptile house (chrono, codyna,
prepro, postpro, elgot) is a labelled placeholder on the cover.

## Layout

```
src/Zoo/Functor/*        base functors: ExpressionF, ListF, NaturalF, SplitF;
                         NetworkF, assembled by Coproduct (à la carte), not
                         yet on a creature's page
src/Zoo/Creature/*       one module per creature: example, (co)algebra,
                         result, metadata record, trace, both registers,
                         compiled derivation steps
src/Zoo/Trace/Path       node identity (paths), by a cata into Cofree f Path
src/Zoo/Trace/Observe    algebra instrumentation over matryoshka's own schemes
src/Zoo/Trace/Frame      traces as frames of keyed marks
src/Zoo/Law, Law/Equations   the law registry; the laws as compiled values
src/Zoo/Plate            Frame -> HATS tree (layout: treeSized)
src/Zoo/PlateView        a still plate in Halogen (the first frame)
src/Zoo/Playback         a trace stepped through (the Watch view): controls
                         on top, a fixed stage, the keyboard
src/Zoo/Motion           ticking transitions, or not (prefers-reduced-motion)
src/Zoo/Route            the routes: cover, anatomy room, creature × view;
                         the old routes parse to the new
src/Zoo/Navigation       the top bar, the previous / next foot, watch links
src/Zoo/Portraits        the two sets of portraits, and the switch between them
src/Zoo/App              the shell: one route, one page, old links replaced
src/Zoo/Zoo, Museum      the Story and Anatomy views
src/Zoo/Cover            the mirror cover: layout by tidy, edges from the registry
src/Zoo/Anatomy          the anatomy room
src/Zoo/Transformation   one law, animated (two mirrored keyed morphs)
src/Zoo/Lazy             the strict/lazy sidebar (Mu and Nu)
src/Zoo/HatsView         a HATS drawing hosted in Halogen
src/Zoo/Derivation       what changed between two derivation steps
src/Zoo/Story            telling helpers: derivations from compiled steps, lists
src/Zoo/LawText          each law's compiled code, for the Museum
src/Zoo/Generated/Snippets   GENERATED by tools/snippets.mjs
test/Test/Main           results, observed = plain, laws (quickcheck), edges
check.mjs                headless Chrome: every creature × view (navigation
                         in reach without scrolling), every reel and frame,
                         the cover, the anatomy room, redirects, lettering
                         collisions, the morphs
GAPS.md                  library gaps met, and what was done about each
```

## Build

```bash
make              # snippets, build, test, bundle
make check-snippets   # fails if Generated/Snippets.purs is stale
make test         # spago test
make bundle       # public/bundle.js (with Specimen's stylesheet), plus Sigil's
make check        # node check.mjs (serves public/ on 127.0.0.1:4314, then stops)
```

Sigil, sigil-hats, HATS (hylograph-selection), hylograph-layout and
Specimen are built from their sibling checkouts (`spago.yaml`), so the Zoo
needs `purescript-hylograph-libs/` and `code-typography/specimen/` beside
`purescript-hylograph-showcases/`.

Those dependencies are local paths rather than registry packages, so a
fresh clone of this repository builds only with those checkouts beside it.

## Serve

It is entirely static: run `npx serve public -p 3014`, or `make check` to
look at it and leave nothing running. It is live at
[zoo.hylograph.net](https://zoo.hylograph.net), deployed from
`cloudflare-sites/zoo/`.

## Pictures

The portraits are John Tenniel's illustrations for the *Alice* books
(1865, 1871) and for Thomas James's Aesop (1848). All are public domain.
Sources for each are in [`public/plates/CREDITS.md`](public/plates/CREDITS.md).

## Further reading

- Tim Williams, *Recursion Schemes by Example*, a talk to the London
  Haskell User Group, March 2013. [Slides and code](https://github.com/willtim/recursion-schemes).
- Minh Nguyen, *Modelling Neural Networks with Recursion Schemes*, a
  master's thesis at the University of Bristol.
- [matryoshka on Pursuit](https://pursuit.purescript.org/packages/purescript-matryoshka),
  the library every scheme on these pages is taken from.
