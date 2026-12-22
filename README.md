# purescript-hylograph-onion

> **Part of [Hylograph](https://hylograph.net)**, a PureScript library system for building interactive data visualizations. Hylograph provides declarative tree construction, scales, layout algorithms, graph algorithms and force simulation. Rendering, scales, layouts and this package are pure PureScript with no JavaScript visualization dependency; force simulation is the exception, taking its force calculations from `d3-force`. See [hylograph.net](https://hylograph.net) for documentation, guides, and examples.

Watercolour, pen-plotter, and hand-coloured finishes for data visualization. Marks that look painted rather than plotted, produced by pure seeded geometry and rendered as ordinary HATS trees.

Live demo as part of the [suite of Hylograph library demos](https://afcondon.github.io/purescript-hylograph-demos/) — three pages:

| | |
|---|---|
| [**Catalogue**](https://afcondon.github.io/purescript-hylograph-demos/onion/catalogue.html) | Ten visual encoding dimensions, one varying at a time |
| [**Recipes**](https://afcondon.github.io/purescript-hylograph-demos/onion/recipes.html) | How a mark *behaves* — animated reveals, wet-on-wet, plotter rules, determinism |
| [**Les Mis**](https://afcondon.github.io/purescript-hylograph-demos/onion/lesmis.html) | The co-occurrence graph in plotter style |

## Installation

```bash
spago install hylograph-onion
```

## Overview

Four layers, each usable on its own:

| Module | What it does |
|---|---|
| `Onion.Prng` | Pure seeded LCG — `next`, `range`, `gaussian`, `split` |
| `Onion.Shape` | Base geometry — regular polygons, stars, ellipse blobs |
| `Onion.Watercolour` | Polygon deform-and-stack (Tyler Hobbs method) |
| `Onion.Plotter` | Pen-plotter line treatment — wobble, subdivision, overshoot |
| `Onion.Hats` | Bridge to HATS — turns pre-computed geometry into `Tree` |

```purescript
import Onion.Hats (mkBlob, blobTree)
import Onion.Shape (regularPolygon)

let { blob } = mkBlob { layers: 24, depth: 5, displacement: 0.16 }
                      seed (regularPolygon 100.0 100.0 60.0 9)
in blobTree "wash" "#254a6f" blob
```

## A blob is a keyed data join

The one structural fact worth knowing, because everything animated follows
from it. **A watercolour mark is not one shape** — it is an ordered stack of
20–30 deformed variants at `1/layers` opacity, and `blobTree` renders that
stack as a *keyed HATS join*.

So an animated reveal needs no tweening and no separate animation model. Give
the join a `GUPSpec` whose enter phase carries a staggered transition, and the
layers arrive one per `staggerDelay × index` — the mark paints itself, in the
order a brush lays pigment down. `indexedVariants` and `variantKey` are
exported so you can build the join with your own template.

The Recipes page above is the worked example.

## Two things that will cost you time

**`PlotterConfig.wobble` is not in pixels.** It scales `Prng.gaussian`, which
is a Bates(3) variate with stddev ≈ 0.167 — so real displacement is about
`wobble / 6` px. `defaultPlotter`'s `0.8` yields **±0.13 px, measured**, which
is invisible at any normal scale. Try **4–10**. The failure mode is nasty: a
plotted line renders identically to a plain SVG stroke, so it reads as
"`plotLine` is broken" rather than "that number is six times too small".

**Everything is deterministic, and that is the point.** `Seed` is an `Int` and
every generator is pure, so the same seed gives the same marks on every load —
which is what makes these usable in a one-pass screen capture. Use
`Prng.split` when you want a family of marks to differ from each other while
the family as a whole stays reproducible.

## Demo

The demo lives in the sibling [`purescript-hylograph-demos`](https://github.com/afcondon/purescript-hylograph-demos) repo, under `onion/`, alongside every other Hylograph library demo:

```bash
cd ../purescript-hylograph-demos
spago bundle -p hylograph-demo-onion     # from the workspace root, not from onion/
python3 -m http.server 4187 -d onion/public
```

Bundle from the workspace root: relative `path:` dependencies resolve against
the current working directory, so `cd onion && spago bundle` silently
misresolves the sibling checkouts.

## Changes

**0.2.0** is for hylograph-selection 2.0 and needs it (`forEach` no longer
takes an element type). Nothing in this library's own API changes, but a
blob's paths are no longer wrapped in a `g` of their own: they are children
of whatever you put the blob in.

## License

See the Hylograph ecosystem for licensing.
