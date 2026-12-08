## Description

`sokol.sfons` binds sokol_fontstash, which drives `fontstash` text atlases
through `sokol.gfx`. `create(width, height, flags)` returns a
`&fontstash.Context`, `flush(ctx)` uploads and draws the pending text, and
`destroy(ctx)` frees it. `rgba(r, g, b, a)` packs a color.

`C.sfons_desc_t` and `C.sfons_allocator_t` mirror the C configuration
structs. Drawing requires an active `sokol.gfx` pass, so no standalone
example is shown here.
