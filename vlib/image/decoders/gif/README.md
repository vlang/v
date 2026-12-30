## Description

`image.decoders.gif` decodes GIF images, including animated ones.
When restoring the background, both animation APIs use the disposed frame's transparency.

- `decode(data)` returns the first frame as a `common.Image`.
- `decode_animation(data)` returns all frames as a `common.Animation`.
- `new_gif_player(data)` returns a `GifPlayer` for stepping through an
  animation: `frame_count()`, `canvas_width()`, `canvas_height()`,
  `loop_count()`, `delay_ms(i)`, `step()` (returns the next frame's pixels)
  and `reset()`; `free()` releases it.

```v
import image.decoders.gif
import os

fn main() {
	data := os.read_bytes('image.gif') or { return }
	img := gif.decode(data) or { panic(err) }
	println('${img.width}x${img.height}')
}
```
