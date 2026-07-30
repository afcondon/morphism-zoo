# The Morphism Zoo

A friendly guide to recursion schemes — cata, ana, hylo, para, apo,
zygo, histo, futu — in two registers over the same material:

- **The Zoo** (the cover, and a page per creature) — a children's-book
  treatment. Each scheme is worked as a picture-story: meet the
  expression tree, watch it fold from the leaves up, arrive at the
  answer. Comic Neue, speech bubbles, coloured creatures.
- **The Anatomical Museum** — the same eight schemes typeset as a Tufte
  paper. Type signature, code, and a numbered derivation that
  substitutes the general signature down to the concrete one. STIX Two
  Text, sidenav, browser history navigation.

Plus **The Hylograph** — the technical paper.

The cover DAG is drawn with `hylograph-graph`; the rest is Halogen.

## Build

```bash
spago bundle          # -> public/bundle.js  (module Zoo.Main)
```

`public/index.html` and `public/style.css` are hand-authored and not
generated.

## Serve

```bash
cd public && python3 -m http.server 3014
```

## Deploy

Entirely static — no backend, no API, nothing to keep running. The built
`public/` is copied into `cloudflare-sites/zoo/` and served from there.

## A note on the L-system

Early versions carried a `Zoo.LSystem.*` module set behind a
hylograph-drawn treatment of the zoo. That approach was abandoned —
matching the quality of the hand-drawn plates was an unreasonable amount
of work — and the modules were deleted in `68517ae`, the commit that
introduced the children's-book and museum versions. They remain
recoverable from `68517ae^` if ever wanted. The polyglot blog imported
them and was silently broken from that commit until 2026-07-30, when the
dangling reference was cut.
