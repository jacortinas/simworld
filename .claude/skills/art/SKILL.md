---
name: art
description: Make or change any simworld graphic (colonist hair, hats, clothes, faces, colors; trees, items, walls, ground, icons). Load BEFORE touching looks.edn, graphics.edn or src/sim/art. Covers the style, the drawing kit, how to add variety, and the check-and-look loop.
---

# simworld art

Everything is drawn by us, as vector shapes in code and EDN. Never import an asset
pack, and never edit a PNG: `graphics/*.png` is build output. The bar is RimWorld's
own art: readable at a glance, one hand throughout, endless variety.

## Where things live

| file | what |
|---|---|
| `resources/defs/looks.edn` | every colonist part and color, as data |
| `src/sim/art/person.clj` | composes a colonist from parts (runs in the game) |
| `src/sim/art/things.clj` | drawing functions for objects, ground and icons |
| `src/sim/art/ink.clj` | shapes, colors and THE shading rule, `part!` |
| `src/sim/art/forge.clj` | the image registry, the automatic review, the sheet |
| `src/sim/render/rock.clj` | mountain rock, computed per pixel from the map (not in the sheet: judge it in a game frame) |
| `resources/defs/graphics.edn` | which image a thing uses, and how its variant is picked |

## The loop

1. Change the data or the drawing function.
2. `(art!)` in the REPL, or headless:
   `mise exec -- clojure -M:dev -e "(require 'user) (prn (user/art!)) (shutdown-agents)"`
   It rebuilds the PNGs, returns `:problems`, and writes `.snapshots/art-sheet.png`.
3. Fix every problem, then LOOK at the sheet. The small copies are normal zoom: judge
   those first.
4. Look again in a real frame. A part that is fine alone can clash with a hat, a beard,
   or the ground.
5. For a batch, have a fresh reviewer (another agent or model, shown only the picture)
   list what looks wrong. You will not see your own mistakes.
6. Run the suite. It fails on stale PNGs, parts that leave the canvas, and parts that
   look like one that already exists.

## The style

- 128 units per tile, y down, rendered at 128 px per tile, which is what the closest zoom
  shows: a unit is one pixel. At normal zoom a tile has 40 px, so nothing thinner than 3
  units can be made out there. People are drawn in three sizes (`sim.render.detail`).
- Solid objects go through `ink/part!`: warm near-black outline, flat body, cool shadow
  lower right, warm light upper left. Do not hand-shade around it.
- Silhouette first. If the small copy is mush, fix the outline, not the detail.
- Few, large marks. Three hair strands read as hair, twelve read as noise.
- Muted colors. Saturation is for things the player must notice: food, fire, flowers.
- Ground is quiet: sparse marks at low alpha, no outlines. Smoke has no outline either.
- Tall things grow up from the bottom of their cell and leave a margin at the edges.
- Randomness comes from the cell index only, so a rebuild changes nothing.

## Adding a colonist part

Add an entry to `looks.edn`. New colonists can roll it at once; existing ones keep
their stored look.

- Canvas: head y 17 to 67 around x 64, shoulders 60, hem 98, feet 117.
- Draw `:south`, `:east` and `:north`. West is east mirrored.
- Paths are absolute `M L C Q Z` only; anything else throws.
- `:marks` are drawn in the part's own color pushed toward ink (positive) or white
  (negative), so one drawing works in every color.
- Hair must cover the top of all heads (from y 9 to 11) and frame the face, not hide
  it: eyes are at y 45. A hat hides hair above its `:brim`.
- Clothes are cut from the body outline by `:from :to :grow :flare :open :pattern`, so
  one entry fits every body. Do not draw a shirt shape.
- A color is just `{:layer :cloth :rgb [r g b]}`.

## Adding an object

1. A function `[g i]` in `things.clj`; `i` is the variant.
2. A line in `forge/images`: `:grid [cols rows]`, `:cell [w h]` in units.
   `:fills? true` only for art meant to touch its cell's edges.
3. A line in `graphics.edn` with the same `:grid` and a `:pick`: `:seed` (varies by
   place), `:links` (joins neighbours, always `[4 4]`), `:stack` (one, few, pile),
   `:time` (animation). Furniture bigger than one cell is one picture over its whole
   footprint: `:whole? true`. A bed also names its blanket under `:cover`, which is
   drawn over whoever sleeps in it.

Prefer more variants of what is on screen most over more kinds of things.
