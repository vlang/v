## Description

`sokol.gfx` binds [sokol_gfx](https://github.com/floooh/sokol), a
cross-platform 3D graphics API. The bindings cover:

- resources: `Buffer`, `Image`, `Shader`, `Pipeline`, `Sampler` and their
  `create_*` / `destroy_*` functions,
- rendering passes: `begin_pass`, `end_pass`, `commit`, `Pass`, `PassAction`,
- state and bindings: `apply_pipeline`, `apply_bindings`, `apply_uniforms`,
  `apply_viewport`, `apply_scissor_rect`,
- draw calls: `draw`, plus `append_buffer` for dynamic vertex data,
- helpers: `is_valid()`, `flush()`, the frame statistics toggles and
  `version`.

```v
import sokol.gfx

fn main() {
	println('sokol_gfx binding version: ${gfx.version}')
	println(gfx.is_valid())
}
```
