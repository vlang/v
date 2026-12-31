# text

A pure V font and text module: load a font, shape it, lay it out, measure it and
rasterize it into coverage bitmaps.

`text` is a vendored subset of [HarfAra](https://github.com/harfara/harfara),
which replaces FreeType, HarfBuzz, Pango, fontconfig, fontstash and stb_truetype
per part. The subset keeps the parts the V graphics stack needs and drops the
authoring, inspection and subsetting tools.

## Upstream

- Repository: https://github.com/harfara/harfara
- Vendored commit: `f760164274e42eb25e47ae0a1c025e13ba4dec48`
- Version: v0.2.0

## Licence

- The HarfAra code is MIT; the text is in `LICENSE-harfara`.
- The generated tables under `ucd/` are derived from the Unicode Character
  Database and stay under the Unicode licence; see `ucd/LICENSE-UNICODE.txt`.

## Modules

| Module | What it does |
| --- | --- |
| `text` | Small facade: `TextSystem`, `TextStyle`, `Line`, `Metrics`, `layout`, `wrap`, `measure` |
| `text.easy` | Convenience layer over shaping and layout |
| `text.font` | sfnt/TTC/WOFF containers, cmap, metrics, outlines, GSUB/GPOS, colour, variable fonts |
| `text.shape` | Normalization, bidi, joining, fallback, glyph selection, case mapping |
| `text.layout` | Paragraph layout, kerning, line breaking, wrapping, measurement, alignment |
| `text.raster` | Coverage bitmap types and the pure V scanline fill |
| `text.ucd` | Generated Unicode Character Database tables |
WOFF2 font loading uses `x.compress.brotli` from the V standard library.

## What is not vendored

Subsetting, inspection, source and Glyphs readers, validation, font building and
instancing, Graphite, colour-font authoring, IFT, the FEA compiler and the test
corpus. Copy them from upstream only when a caller needs them.

## Rasterizer

`raster/fill.v` is a pure V scanline fill: outlines are flattened adaptively,
split into spans per scanline and integrated exactly per column. It was adapted
from the span-fill structure of `vlib/x/ttf/render_bmp.v` in the V tree.
`font/stbtt.c.v` keeps its historical name and public API but no longer calls
stb_truetype.

CID-keyed CFF1 fonts are not yet supported. Loading a face with unreadable
CFF1 outlines returns an error rather than silently rendering empty glyphs.

## Memory without a garbage collector

Built with `-gc none`, alone or with `-ownership`, the module releases the
scratch it allocates while it shapes, lays out, measures and rasterizes. Under
`-ownership` the standard library keeps V's value semantics, so it frees that
scratch itself. What a call answers belongs to the caller:

- `Line.glyphs`, and the `Line.text` of each line `TextSystem.wrap` splits off.
  `TextSystem.layout` keeps the string it was given as `Line.text`.
- `GlyphBitmap.coverage` from `rasterize_glyph`.

An `-ownership` program drops these at scope exit. Without it, free them with
`unsafe { x.free() }`. Loading a font and the font's caches stay allocated for
as long as the program runs.

The hot paths avoid three things that copy under `-ownership`: a table view
that is returned or bound to a local (`Sfnt.table_data` returns one; slice
`data` with `Sfnt.table_span` right in the call instead), a `Reader` over a
view, and `for x in` over elements that hold arrays (index the list instead).
`text_allocations_test.c.v` and `text_ownership_allocations_test.c.v` count
the blocks a glyph and a line leave behind. Keep these changes when syncing.

## Syncing with upstream

1. Fetch the upstream commit you want.
2. Copy the module directories you keep: `font shape layout raster ucd easy`.
3. Rewrite `import harfara.` to `import text.` and `import harfara` to
   `import text` in the copied files.
4. Update the commit in this file.
5. Run `v fmt -verify vlib/text` and `v test vlib/text`.

Do not copy upstream `_test.v` files or `testdata/`; this module has its own
tests in `vlib/text/*_test.v` and in the submodules it tests.
