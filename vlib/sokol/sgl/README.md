## Description

`sokol.sgl` binds [sokol_gl](https://github.com/floooh/sokol), an
immediate-mode drawing API on top of `sokol.gfx` for 2D-style primitives.
Start a primitive with one of the `begin_*` functions (`begin_points`,
`begin_lines`, `begin_line_strip`, `begin_triangles`, `begin_triangle_strip`,
`begin_quads`), set colors with `c1i`, `c3b`, `c3f`, `c4b` or `c4f`, and
finish with `draw()`.

Contexts are managed with `default_context()`, `context_make_pipeline`,
`context_draw`, `context_error` and `destroy_context`; texturing is toggled
with `enable_texture` and `disable_texture`.

Drawing requires an active `sokol.gfx` pass and a configured context, so no
standalone example is shown here; see `examples/sokol` in the V repository for
complete programs.
