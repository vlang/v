## Description

`sokol` is a thin wrapper around [sokol](https://github.com/floooh/sokol),
which in turn is a library of "Simple STB-style cross-platform libraries
for C and C++, written in C.", that provide access to graphics/audio/input
processing.

Each `.h` file in the sokol source code is well-documented as can be seen here:

[sokol_audio.h](https://github.com/floooh/sokol/blob/master/sokol_audio.h)

## Module dependencies

Import `sokol.sgl` to use the immediate-mode drawing API, or `sokol.sfons` for its font renderer.
These modules import their graphics and drawing dependencies and include the native headers in
dependency order. Applications do not need an extra `sokol.sapp` import to establish that order.

## Migrating from fontstash

`sfons.create` now returns `&sfons.Context`. Change explicit `&fontstash.Context`
annotations to `&sfons.Context` and use `sfons.Align` and `sfons.invalid` for this
renderer. The standalone `fontstash` module still exposes the C library. Its
contexts cannot be passed to `sfons.flush` or `sfons.destroy`.

Atlas dimensions must be positive and at most 8192 pixels per side. Initial
dimensions must also be powers of two. Invalid dimensions make `expand_atlas`
and `reset_atlas` return zero without modifying the current atlas.

Call `sfons.flush(ctx)` after recording text and before `sgl.draw()` each frame.
If the atlas grows, earlier draws keep their original texture until `gfx.commit()`.
The next flush or resize releases those textures. Call `sfons.destroy(ctx)` before
shutting down the renderer to release any remaining textures.

## Font measurements

`sfons.Context.text_bounds` uses the same alignment as `draw_text`. Its four values
are the left, top, right and bottom coordinates in pixels, with y increasing downward.
`line_bounds` returns the aligned line top and the top plus the font's line height.
The default alignment places the left edge at x and the baseline at y.

## Native input and pixel format values

`gfx.PixelFormatInfo` includes `compressed` and `bytes_per_pixel`. The latter is an `i32`,
matching the native C field, and is zero for compressed formats. Compressed formats require
block-based storage calculations instead of multiplying this field by the pixel count.

`sapp.TouchPoint.identifier` is a pointer-width `uint`. `sapp.MouseButton.invalid` has the
native sentinel value `0x100`; the left, right and middle buttons have values 0, 1 and 2.

## Remote control and media keys

On Android, the D-pad sends arrow keys. Its center button, Enter and numpad Enter all
send `.enter`. Menu and Escape send `.menu` and `.escape`. Key events include modifiers
and report repeated presses through `key_repeat`.

The first Android Back press sends an Escape key-down followed immediately by key-up.
Call `sapp.consume_event()` during that key-down to keep the app open. Otherwise Back
closes the app. Holding Back does not repeat the sequence.

On Android, X11 and Wayland, `sapp.run()` and `gg.Context.run()` report `.media_play_pause`,
`.media_stop`, `.media_next`, `.media_previous`, `.media_rewind` and `.media_fast_forward`.
Separate Play and Pause buttons both send `.media_play_pause`.

## Windows graphics backend

On Windows, sokol uses OpenGL by default. Compile with `-d sokol_d3d11` to opt in
to the D3D11 backend:

```sh
v -d sokol_d3d11 examples/gg/minimal.v
```

This selects `SOKOL_D3D11` and links D3D11/DXGI without changing the default
Windows OpenGL path. Screenshot/readback uses the selected backend, but real
D3D11 pixel correctness should be validated on Windows.

The selected backend clears conflicting Sokol backend macros inherited through `CFLAGS`,
including `SOKOL_WGPU`. Neither Windows backend requires WebGPU headers.

## Example from `@VEXEROOT/examples/sokol/sounds/simple_sin_tones.v`

```v cgen
import time
import math
import sokol.audio

const sw = time.new_stopwatch()
const sw_start_ms = sw.elapsed().milliseconds()

@[inline]
fn sintone(periods int, frame int, num_frames int) f32 {
	return math.sinf(f32(periods) * (2 * math.pi) * f32(frame) / f32(num_frames))
}

fn my_audio_stream_callback(buffer &f32, num_frames i32, num_channels i32) {
	frame_count := int(num_frames)
	channel_count := int(num_channels)
	ms := sw.elapsed().milliseconds() - sw_start_ms
	unsafe {
		mut soundbuffer := buffer
		for frame := 0; frame < frame_count; frame++ {
			for ch := 0; ch < channel_count; ch++ {
				idx := frame * channel_count + ch
				if ms < 250 {
					soundbuffer[idx] = 0.5 * sintone(20, frame, frame_count)
				} else if ms < 300 {
					soundbuffer[idx] = 0.5 * sintone(25, frame, frame_count)
				} else if ms < 1500 {
					soundbuffer[idx] *= sintone(22, frame, frame_count)
				} else {
					soundbuffer[idx] = 0.5 * sintone(25, frame, frame_count)
				}
			}
		}
	}
}

fn main() {
	audio.setup(
		stream_cb: my_audio_stream_callback
	)
	time.sleep(2000 * time.millisecond)
	audio.shutdown()
}
```

## Troubleshooting sokol apps

A common problem, if you draw a lot of primitive elements in the same frame,
is that there is a chance that your program can exceed the maximum
allowed amount of vertices and commands, imposed by `sokol`.

The symptom is that your frame will be suddenly black, after it
becomes more complex.

Sokol's default for vertices is 131072.
Sokol's default for commands is 32768.

To solve that, you can try adding these lines at the top of your program:
`#flag -D_SGL_DEFAULT_MAX_VERTICES=4194304`
`#flag -D_SGL_DEFAULT_MAX_COMMANDS=65536`
You can see an example of that in:
https://github.com/vlang/v/blob/master/examples/gg/examples/gg/many_thousands_of_circles_overriding_max_vertices.v

Another approach to that problem, is to draw everything yourself in a streaming
texture, then upload that streaming texture as a single draw command to the GPU.
You can see an example of that done in:
https://github.com/vlang/v/blob/master/examples/gg/random.v
and in:
https://github.com/vlang/v/blob/master/examples/gg/random_stars.v

A third approach, is to only upload your changing inputs to the GPU, and do all
the calculations and drawing there in shaders.
