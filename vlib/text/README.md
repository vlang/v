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

## Syncing with upstream

1. Fetch the upstream commit you want.
2. Copy the module directories you keep: `font shape layout raster ucd easy`.
3. Rewrite `import harfara.` to `import text.` and `import harfara` to
   `import text` in the copied files.
4. Update the commit in this file.
5. Run `v fmt -verify vlib/text` and `v test vlib/text`.

Do not copy upstream `_test.v` files or `testdata/`; this module has its own
tests in `vlib/text/*_test.v` and in the submodules it tests.
