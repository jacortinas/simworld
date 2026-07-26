# fonts/

Drop the UI typeface here as **`ui.ttf`**.

`sim.render.fonts` rasterizes that one file into three sizes (`:small` 12,
`:body` 15, `:title` 20) with FreeType at window creation. Nothing else in the
codebase names a font, so swapping the face is a file swap with no code change.

If `ui.ttf` is absent the game still runs: every size degrades to libGDX's
built-in `BitmapFont` and a single line is logged saying so. That is deliberate,
so the font pipeline could ship before the face was chosen.

Two rules worth knowing before picking one:

- Generation happens at the target pixel size, and the fonts are never scaled
  up. A pixel face wants integer sizes; a smooth face is fine as-is.
- On a HiDPI display the generator supersamples by the backbuffer ratio and
  scales back down, so text stays texel-dense. That is automatic.

The one tuning knob is the atlas filter (Nearest by default). If a smooth face
reads jagged, switch both filters to Linear in `sim.render.fonts`.

This directory sits at the repo root next to `32rogues/` and `graphics/`, which
is where libGDX's `internal` file resolution looks first.
