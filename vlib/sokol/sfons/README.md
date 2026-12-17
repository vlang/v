## Description

`sokol.sfons` renders text with `text.shape`, `text.layout`, `sokol.gfx` and
`sokol.sgl`. The implementation is in V.

`create(width, height, flags)` returns a `&sfons.Context` with a glyph atlas.
Both dimensions must be powers of two up to 8192. The atlas origin is always
the top left. The `flags` argument remains for compatibility.

Use `rgba(r, g, b, a)` to pack a color. Call `flush(ctx)` once per frame
before `sgl.draw()` to upload changes to the atlas. Call `destroy(ctx)` before
shutting down `sokol.sgl` and `sokol.gfx`.
