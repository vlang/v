## Description

`gg` is V's simple graphics module.
It is currently implemented using `sokol`, and makes easy creating
apps that just need a way to draw simple 2D shapes, and to react to
user's keyboard/mouse input.

On macOS, the default backend uses Metal shaders and requires an available Metal device. If a
virtual machine does not provide GPU access, `gg` stops during initialization with a message
explaining that no Metal device is available.

With `ui_mode: true`, call `context.refresh_ui()` to request a redraw. The C backend accepts
requests from any thread and preserves requests made while a frame is being drawn. Drawing and
the trailing frames after a refresh are handled by the frame thread.

On JavaScript canvases, `draw_text` applies both alignments at the supplied coordinates.
The default CSS family is `sans-serif`, and `mono: true` selects `monospace`.

Text drawing temporarily selects the font shader and restores the previously selected render
pipeline afterward, including for translucent text. On Android, resizing or rotating the window
recomputes `Context.scale` to fit the configured design dimensions to the new framebuffer.

Use `ft.add_font_file(path)` to load a font before drawing text with `TextCfg.family` set to
that path. It returns the font ID or `none` if loading fails. Reusing the same path keeps the
same ID and any fallback fonts added to `ft.font_sets[id]` for the lifetime of that `gg.FT`.

Drawing coordinates use logical pixels. Configured line lengths, thicknesses, dash spacing,
and ellipse radii scale with `Context.scale`, including rotated ellipses. A configured line
starts at its first endpoint and clips its final dash at the second endpoint. On macOS,
`native_rendering` draws both axis-aligned and diagonal lines on the native Cocoa surface.

`Context.scissor_rectf()` rounds positive clip edges outward to framebuffer pixels, including
subpixel clips. Clips with zero or negative width or height remain empty.

For GPU filled rectangles, an integer-positioned dimension of one logical pixel is aligned
to framebuffer pixels at fractional DPI scales. Its thickness is the display scale rounded
to the nearest whole pixel, with a minimum of one pixel, independent of its starting position.
For example, at 150% scaling both one-unit-wide rectangles at `x: 47` and `x: 50` are two
framebuffer pixels wide. This also applies to `draw_rect_filled_no_context()`.
Snapped dimensions stay within the scaled rectangle's enclosing pixel bounds, preserving their
full thickness at the framebuffer's right and bottom edges.
Reversing a rectangle's width or height preserves its pixel coverage. Logical scissor bounds
enclose the scaled rectangle and use the same alignment for one-unit dimensions, so a matching
`scissor_rect()` preserves the full rectangle. Nonpositive scissor dimensions produce an empty clip.

## Image buffers and cache IDs

Image loaders produce four-channel RGBA pixels. When initializing an `Image` directly with
`init_sokol_image()`, provide non-null RGBA data; missing data or another channel count leaves the
image uninitialized. `update_pixel_data()` ignores null buffers and images with nonpositive
width, height or channel count. A valid update buffer must contain the full image's pixel data.

For a manually initialized image, `Image.nr_mipmaps` limits the total number of levels, including
its base image. Set it to `1` before `init_sokol_image()` to generate no extra levels, or below one
for as many levels as the image dimensions and backend permit. Initialization records the actual
level count in that field. Generated levels use a box filter; their temporary CPU buffer is freed
after GPU upload.

Cache IDs start at zero, which is a valid `draw_image_with_config(img_id: 0)` selection, including
native macOS rendering. Out-of-range lookups return independent `Image{ok: false}` placeholders.
Removing an image keeps its cache slot and ID while marking it invalid, preserving other IDs.

## Example

```v cgen
module main

import gg

fn main() {
	mut context := gg.new_context(
		bg_color:     gg.rgb(174, 198, 255)
		width:        600
		height:       400
		window_title: 'Polygons'
		frame_fn:     frame
	)
	context.run()
}

fn frame(mut ctx gg.Context) {
	ctx.begin()
	ctx.draw_convex_poly([f32(100.0), 100.0, 200.0, 100.0, 300.0, 200.0, 200.0, 300.0, 100.0, 300.0], gg.blue)
	ctx.draw_poly_empty([f32(50.0), 50.0, 70.0, 60.0, 90.0, 80.0, 70.0, 110.0], gg.black)
	ctx.draw_triangle_filled(450, 142, 530, 280, 370, 280, gg.red)
	ctx.end()
}
```

## 3D drawing

`gg` stays a 2D-first library, but it can render simple depth-tested 3D.
Set `depth: true` in `gg.Config` to request a depth buffer, then bracket 3D
drawing between `ctx.begin_3d(camera)` and `ctx.end_3d()`:

```v cgen
module main

import gg

fn main() {
	mut ctx := gg.new_context(
		width:        640
		height:       480
		window_title: '3D cube'
		depth:        true
		frame_fn:     frame
	)
	ctx.run()
}

fn frame(data voidptr) {
	ctx := unsafe { &gg.Context(data) }
	ctx.begin()
	mut camera := gg.Camera3D{}
	camera.orbit(30, 20, 7)
	ctx.set_camera(camera)
	ctx.begin_3d() or { panic(err.msg()) }
	ctx.draw_cube(gg.Vec3{0, 0, 0}, gg.Vec3{2, 2, 2}, gg.red)
	ctx.end_3d()
	ctx.end()
}
```

`Camera3D` has `position`, `target`, `up`, `fovy`, `near`, `far` and a
`projection` of `.perspective` or `.orthographic`. `camera.orbit(yaw, pitch,
distance)` places the camera around its target using degrees;
`orbit_by(dx, dy, zoom)` handles mouse drag and scroll, `fly(...)` handles
first-person movement, and `cam.update(mode, ctx, dt)` drives a camera directly
from gg input state with `.orbital`, `.first_person`, `.free` or `.custom`.
The math types work on every backend; the drawing methods live in `.c.v` files
and use the Sokol renderer. 3D drawing uses depth testing with backface culling;
`ctx.end_3d()` restores the regular 2D
painter-order pipelines, so HUD and text can be drawn afterwards.

The built-in primitives are `draw_cube()`, `draw_cube_wires()`, `draw_plane()`,
`draw_grid()`, `draw_line_3d()`, `draw_sphere()` and `draw_cylinder()`;
wireframe variants include `draw_cube_wires()` and `draw_mesh_wires()`. For
custom geometry, `Mesh3D` plus `gen_mesh_cube/plane/sphere/cylinder` and
`ctx.draw_mesh()` draw indexed triangles with a position, rotation and scale.
Call `ctx.set_camera(cam)` once to make 3D helpers use it; `ctx.ray_from_mouse(e)`,
`ctx.pick_at(e, colliders)`, `ray_mesh()` and `world_to_screen()` build on it.
`Model3D` + `load_model()` + `ctx.draw_model()` bundle geometry, material and
transform into one draw. `Material3D` adds a directional `Light3D`, fog and an
optional texture; `draw_material_mesh()` and `draw_billboard()` render them.
Lighting and fog are baked into vertex colors, so no custom shader is needed.
`draw_axes()`, `draw_aabb()` and `debug_mode3d()` add one-call debug overlays;
`draw_text_3d()` anchors a label at a world position. More primitives are
tracked in https://github.com/vlang/v/issues/32523. See `examples/gg/3d_cube.v`,
`3d_material.v`, `3d_picking.v` and `3d_debug.v`.
`examples/gg/3d_textured_cube.v` switches between a textured and a flat-colored
cube with the space bar.
`load_mesh_obj()` loads a static Wavefront `.obj`. `load_mesh_gltf()` reads a
glTF 2.0 `.gltf` (embedded/base64 or external buffers) and `load_mesh_glb()`
reads the binary `.glb` form; both return static mesh primitives with float
attributes and 8/16/32-bit indices. Neither loader reads skins, animations or
texture images.
`mat4_from_m4()` and `mat4_to_m4()` bridge `gg.m4.Mat4` and the matrix type
used by `gg/render`. `m4` applies matrices to row vectors while `gg/render`
uses column vectors, so the helpers transform the basis vectors instead of
copying the 16 floats; this keeps `m4.mul_vec()` and the render matrix
equivalent.

## CPU rendering

`gg` can draw without a window or GPU: `ctx.render_cpu(w, h, clear_color)`
rasterizes the recorded 2D commands into a `render.Frame` with a pixel buffer
and `save_ppm()`. `ctx.render_cpu_3d(w, h, clear_color, camera)` adds a depth
buffer, so the same 3D camera, meshes, lighting and fog render to memory. Both
work with a `Context` created normally; the GPU window is simply never opened.
Depth-tested CPU drawing rejects fragments behind the camera or past the far
plane, and interpolates texture coordinates with perspective correction.

## Multi-Window Applications

`gg.App` is an additive multi-window facade for programs that need to manage
more than one native window from the same `gg` application. It is opt-in and is
compiled only when the program is built with `-d gg_multiwindow`.
`examples/gg/multiwindow.v` is the interactive example:

```sh
v -d gg_multiwindow run examples/gg/multiwindow.v
```

The existing single-window `gg.Context` API and behavior are unchanged. A normal
`import gg` program that uses `gg.new_context()` does not load the native
multi-window implementation. Without `-d gg_multiwindow`, the opt-in API surface
is a non-render compatibility stub: accidental `gg.App` calls report a clear
"compile with `-d gg_multiwindow`" error instead of pulling in `x.multiwindow`
or native backend code.

Users normally import only `gg`. [`x.multiwindow`](../x/multiwindow/README.md)
is the lower-level lifecycle, window and render-surface layer used by the facade,
and is available for backend or direct-control callers. Use `backend: .auto` for
native applications. It selects the appropriate platform backend at
runtime/build time, falling back only when a native backend is unavailable.
On Linux, X11 native windows are opt-in with `-d x_multiwindow_x11`; Wayland
remains opt-in with `-d sokol_wayland`. Tests and headless tools can request
`backend: .mock` explicitly; the lower-level `.mock` path remains
dependency-light and does not link X11/EGL/OpenGL by default.

The basic lifecycle is:

```v
import gg

fn main() {
	mut app := gg.new_app(backend: .auto)!
	defer {
		app.stop() or {}
	}

	main_window := app.create_window(
		title:  'Main'
		width:  800
		height: 600
	)!

	app.run(
		event_fn: fn (event gg.WindowEvent, mut app gg.App) ! {
			match event.kind {
				.window_close_requested {
					app.destroy_window(event.window)!
				}
				.window_destroyed {
					if app.window_ids()!.len == 0 {
						app.stop()!
					}
				}
				else {}
			}
		}
	)!

	_ = main_window
}
```

Lifecycle-only applications can run with just `event_fn`; they do not require a
renderer. `frame_fn` and `draw_window()` require an already render-capable app;
they do not re-run `.auto` backend selection. Programs that plan to render
should use `gg.new_app(require_renderer: true)` or verify
`app.capabilities().explicit_swapchain` before rendering. Linux X11 rendering,
including under Xvfb, needs both flags:

```sh
xvfb-run -a v -d gg_multiwindow -d x_multiwindow_x11 run examples/gg/multiwindow.v
```

`AppConfig.app_id` supplies the native application identity (currently the
Wayland `xdg_toplevel` app id). A modal `WindowConfig` must name a live `owner`
from the same app; ownerless modal windows are rejected before native
allocation, whether hidden or visible. Destroying an owner destroys its complete
owned-window tree child-first; `stop()` uses the same child-before-owner order
for every remaining window. Destroying the final window does not stop the app
automatically, so event loops should call `app.stop()` explicitly.
For every destroyed descendant, pending clipboard and portal requests are
cancelled and portal leases are invalidated during sealing, before any teardown
result can be delivered. Their service cancellations precede readback
cancellation and the final `window_destroyed` event in the canonical queue;
teardown replay does not duplicate those terminals.
After a window generation is sealed, state/capability queries and new service,
readback, and native-borrow admissions fail as stale. Already admitted work
follows the terminal or cancellation flow, and queued terminals remain
deliverable.

Within a render frame, `WindowContext.with_swapchain_sgl()` and `with_offscreen_sgl()`
submit the drawing commands from a successful callback to the selected target before
returning. Renderer errors propagate through the managed pass cleanup.

`examples/gg/multiwindow_render_runtime.v` is an unattended CI probe, not an
interactive launch target. Backend lanes compile it with `-d gg_multiwindow`
plus `-d x_multiwindow_x11`, `-d sokol_wayland`, `-d sokol_metal`, or
`-d sokol_d3d11` as appropriate, and select the matching backend through
`V_MULTIWINDOW_PROBE_BACKEND`. A process-tree watchdog supplies the private
parent gate, enforces the deadline, and checks process cleanup. After all window
and renderer cleanup succeeds, the probe emits
`{"example":"multiwindow_render_runtime","status":"PASS","cleanup":"complete"}`.

### Multi-Window Events

`gg.App.run()` dispatches all four ordered event families: lifecycle through
`event_fn`, input through `input_fn`, native service results through
`window_service_fn`, and readback terminals through `readback_fn`. Lifecycle
events use `gg.WindowEvent` and cover created, resized, close-requested and
destroyed windows. Input events use `gg.WindowInputEvent`, which adds the target
`gg.WindowId` to the normal `gg.Event` payload so existing key, mouse, scroll,
focus and window-state event fields keep the same gg-facing types.
If any of the four queue callbacks returns an error, `run()` reinserts the
current event and every untouched suffix event in their original order. All
four handlers must therefore be idempotent, not only readback handlers.
For native multi-window events, `gg.Event.frame_count` is assigned by the
underlying multi-window owner poll cycle so events collected by the same
`app.poll_events()` call share a frame count.

`input_fn` has the `gg.AppInputFn` shape:

```v ignore
fn (event gg.WindowInputEvent, mut app gg.App) !
```

For manual owner loops, call `app.poll_events()` and then either
`app.drain_window_queued_events()` or a specialized drain. The canonical drain
returns lifecycle, input, service, and readback envelopes in exact global
acceptance order. `drain_events()`, `drain_input_events()`, and
`drain_window_service_events()` each consume only a contiguous prefix of their
own family; if another family is at the head, they return empty without skipping
it. There is deliberately no separate gg readback drain: consume readbacks via
`readback_fn` in `run()` or `.readback` entries from the canonical drain.

Input support is capability-driven. Check `app.capabilities()` before relying
on a class of native events: `input_events`, `mouse_events`, `keyboard_events`,
`text_events`, `focus_events`, `drop_events` and `touch_events` report what the
selected backend can actually deliver. `cursor_shapes` reports whether
`app.set_window_cursor(id, shape)` can update native hover cursor feedback, and
is independent from interactive move/resize support. `interactive_move_resize`
reports whether the runtime backend has the native handles needed for
`app.begin_window_move(id)` and `app.begin_window_resize(id, edge)`;
individual calls can still fail when the platform requires a recent user-action
serial. `native_decorations` reports whether native/server-side window
decorations are effective for the running backend. Plain capability probes do
not necessarily open a display, so runtime globals are authoritative only after
`gg.new_app()` via `app.capabilities()`; on Wayland that includes `wl_touch` for
touch, `wl_data_device` for drops, seats for interactive move/resize, and
xdg-decoration negotiation for native decorations. Wayland cursor-shape
reporting is stricter: `cursor_shapes` is true only after a
`wp_cursor_shape_device_v1` has been created for the active `wl_pointer`.
Wayland requests server-side decorations through xdg-decoration when available;
the compositor's `configure(mode)` decides the effective `server_side` or
`client_side` mode. If `server_side` is refused or xdg-decoration is
unavailable, apps and examples may draw a client-side fallback. Wayland cursor
shape feedback uses `wp_cursor_shape_manager_v1` when the compositor exposes it
and the seat has a pointer; cursor theme selection remains compositor-side.
`wl_cursor_theme` client-side fallback is not implemented, so
`app.capabilities()` reports `cursor_shapes == false` on Wayland compositors
that do not advertise cursor-shape-v1. Wayland uses fractional-scale-v1 only
when viewporter is also present; otherwise framebuffer metrics follow integer
`wl_output` scale.
Backends must leave unsupported
classes false instead of emulating partial support. Current native backends route
window-scoped mouse, keyboard, focus, resize and iconified/restored events where
the platform implementation supports them. `drop_events` is true on native
backends that clone dropped file paths into `WindowInputEvent.dropped_files`;
`touch_events` is true only where native touch input is wired. Win32 reports the
`WM_TOUCH` began/moved/ended states; AppKit also reports cancelled touches from
`touchesCancelledWithEvent:`. Clipboard paste is reported as an event signal;
clipboard contents are not carried by `WindowInputEvent`. X11 text uses
XIM/XIC with `Xutf8LookupString`. X11 file drops accept inline or bounded
1 MiB ICCCM INCR XDND `text/uri-list` transfers, refresh their timeout only on
progress, never publish a partial drop, and safely finish even if the source
window disappears.
Wayland text uses xkb keymap/state for key-press characters, and Wayland file
drops use `wl_data_device`/`wl_data_offer` `text/uri-list`. A drop exactly at
the byte limit is accepted only after EOF confirms that no extra byte remains;
neither Linux text path implements full IME/composed text yet.

### Window Services and Native Borrows

Services are capability-first. Query `window_operation_capability(window,
operation)` on the running app immediately before an optional call. The runtime
answer is authoritative: `.conditional` can still require compositor support,
window configuration, or a recent user action. `.asynchronous` means the call
is not synchronously authoritative; it does not promise a later queued result.
Check `.state_observable` before waiting for a state observation. Wayland
minimize is asynchronous with `state_observable == false`, so no resulting
minimized-state observation is guaranteed. Use `window_state()` for the latest
observed state and `monitor_ids()` plus `monitor_info()` for generation-checked
monitor snapshots. Full observations can authoritatively clear membership;
partial state observations preserve the last known ids. Monitor names are
descriptive, not stable identities. X11 root work-area/current-desktop changes
refresh the complete monitor projection while failed refreshes preserve the
last snapshot. Win32 keeps the app-level monitor projection current even while
the app has no managed windows and refreshes it before the next first window.
Window membership observations contain only ids in the currently available
public monitor snapshot; staged native monitor and metrics updates become
visible together.

Clipboard reads and writes return `ClipboardRequestId`; match it with the
terminal `.clipboard` `WindowServiceEvent`. Portal export returns
`PortalParentRequestId`; a ready event contains both an opaque identifier and a
`PortalParentLeaseId`. Keep the lease alive for the external consumer and call
`release_portal_parent()` explicitly afterward. Native X11 identifiers start
with `x11:` and Wayland xdg-foreign-v2 identifiers start with `wayland:`. Treat
everything after the prefix as opaque. Wayland clipboard uses the seat data
device, writes require a recent input serial, and portal export requires
xdg-foreign-v2. If preparing a replacement Wayland clipboard source fails
before selection submission, the previously published clipboard value remains
unchanged. A compositor clipboard send already accepted by Wayland uses its own
bounded text snapshot and can finish after replacement or source cancellation.
Each active X11 clipboard read has an isolated native conversion requestor, so
late inline, failure, or INCR replies cannot complete a later request; failure
to start a queued conversion is delivered as its terminal failure.
Replies to external X11 requestors, including INCR chunks, use a checked
connection so an expired requestor fails that transfer without affecting later
clipboard work.
For X11 INCR reads, the advertised length is a lower bound; actual growth is
accepted only within the per-request and aggregate clipboard byte limits.
Queued clipboard terminal payloads share a 16 MiB, 64-operation bound across
backends and remain charged until their service events are delivered or
discarded.

`with_native_window()` is callback-only. Inside its callback, invoke exactly
the accessor matching `app.capabilities().backend`:

- `with_win32`: HWND;
- `with_appkit`: NSWindow pointer;
- `with_x11`: Display pointer and X11 Window;
- `with_wayland`: wl_display and wl_surface pointers.

`NativeWindowLease` expires when the outer `with_native_window()` callback
returns. A backend handle expires sooner, when its nested `lease.with_*`
callback returns. Never store, return, or use either authority after its own
callback lifetime.

Window and managed-image readbacks are asynchronous. `WindowReadbackConfig{}`
captures the full target; `rect` requests a positive, fully contained region in
framebuffer coordinates. Every request admits and enqueues one terminal result
as `.ready`, `.cancelled`, or `.failed`, but a callback failure can replay that
same queued result until acknowledgment; handlers must be idempotent. Ready
results own top-left RGBA8 bytes, an explicit stride, dimensions, and the
producing `submitted_frame`; cancellation/failure does not carry pixels.
Pending and queued readbacks share a 256 MiB, 64-operation bound. A producer
reserves its tight RGBA8 size before allocation or capture, and that storage
remains charged until the terminal event is delivered or discarded.
Pending requests are cancelled during window/app teardown.
`app.capabilities().readback` is only the backend-wide availability summary for
the current renderer (Mock has its deterministic window path; AppKit requires a
ready Metal renderer). `window_readback_capabilities()` reports per-window path
availability. The request still validates app/window ownership, same-window
image scope, single-sample 2D render-target eligibility, and rectangle bounds.

The compact end-to-end example is:

```sh
v -d gg_multiwindow run examples/gg/multiwindow_services.v
```

It gates operations on runtime capabilities, queries state and monitors,
correlates clipboard/portal request ids, releases portal leases, uses a scoped
native borrow, and requests readback only when available.

Runtime support differs by backend:

| Backend | Service summary |
| --- | --- |
| Mock | Deterministic state, monitors, clipboard, portal, and readback for tests; native borrow is unsupported. |
| X11 | Native state/monitors, clipboard, portal (`x11:`), scoped borrow, and native window capture; focus is available only when the live server advertises EWMH `_NET_ACTIVE_WINDOW`, its request is asynchronous, and authoritative state comes from `FocusIn`/`FocusOut`. Position and supported window-manager minimize/maximize/fullscreen/restore requests are also asynchronous; root-coordinate observations triggered by `ConfigureNotify` and native WM-state property events are authoritative. Mouse-lock centers are refreshed after resize. Other EWMH, mouse-lock, and rendered-image support also depend on the live server/renderer. |
| Wayland | Runtime-global-driven state/monitors, clipboard, portal (`wayland:`), scoped borrow, and mouse lock; focus/raise/position are unsupported. Hide/show remapping preserves configured metadata, ownership, constraints, decorations, and maximize/fullscreen intent; show fails hidden and retryable when no fresh compositor configure is available. Show/minimize/maximize/restore/fullscreen/mouse-lock are asynchronous, but minimize is not state-observable, so callers are not guaranteed a resulting minimized-state observation. Rendered readback requires the active GL path. |
| AppKit | Native state/monitors, scoped borrow, clipboard, window operations, and titlebar appearance as reported by the live bridge; portal is unsupported and readback requires active Metal. |
| Win32 | Native state/monitors (including zero-window observation), scoped borrow, clipboard, and standard window operations; focus/mouse lock are conditional. Focus loss releases mouse lock transactionally, retaining an error and retrying without a false unlocked observation if cleanup fails. Maximize depends on window configuration; fullscreen and restore become unsupported if the native fullscreen state is unknown. Portal/readback are currently unsupported. |

This table is orientation only. Always prefer the live per-window capability
over backend-name assumptions. Relative mouse lock on Wayland, for example,
requires both relative-pointer and pointer-constraints globals.

The multi-window event queue is separate from legacy `gg.Context` callbacks.
Normal single-window applications keep using the existing `event_fn`,
`keydown_fn`, `move_fn`, `scroll_fn` and related callbacks on `gg.Context`, and
do not import or initialize `x.multiwindow`.

`gg.App` manages native windows through `x.multiwindow`. The lower-level
`x.multiwindow` layer owns native lifetimes and the owner queue; `gg.App` owns
`sokol.gfx`/`sokol.sgl` renderer state only after rendering is initialized.
Create, run, stop and render from the owner thread. Background threads should
schedule owner-side work with `app.post()` or `app.try_post()` and let the run
loop drain it. A `gg.App` render owner cannot coexist with an active legacy
`gg.Context` renderer owner in the same process, but the legacy `gg.Context` API
remains available for normal single-window programs.

The public facade maps `gg.App`/`WindowId`, `WindowEvent`, `WindowInputEvent`,
`WindowServiceEvent`, `WindowReadbackResult`, and `WindowQueuedEvent` to the
corresponding `x.multiwindow` app/id, lifecycle, input, service, readback, and
queued-envelope types. Likewise, `window_state`, `monitor_ids`,
`window_operation_capability`, and `drain_window_queued_events` map to the
lower-level `service_*` queries and `drain_queued_events`. Keep application code
on the gg side unless it deliberately needs the low-level backend layer; opaque
ids, leases, and native handles are not interchangeable across the facade.

### Per-Window Render API

With `-d gg_multiwindow`, `WindowConfig` provides per-window clear color,
redraw mode, sample count, and init/frame/cleanup callbacks. Callback contexts
provide immutable metrics and target snapshots, bounded frame/pass authority,
app- and window-scoped managed resource IDs, pass methods, and the recording
subset of `WindowSglContext`. `RunConfig` also provides app-resource lifecycle
callbacks for resources shared by multiple windows.

Multi-window render targets support exactly `sample_count: 1`. A different
sample count is rejected when a renderer is required or active. With an X11 or
Wayland GL renderer active, `request_window_capture()` reads the framebuffer
owned by `gg` after drawing and publishes it only after the producing frame is
submitted. `request_image_readback()` reads a managed single-sample 2D render
target. Without an active X11 renderer, window capture falls back to the native
`XGetImage` path; that path reflects the X server drawable and cannot guarantee
frame-exact compositor presentation under XWayland. Neither path is desktop or
compositor capture. Results are owned top-left RGBA8 values delivered through
`RunConfig.readback_fn` and support bounded pixel regions. Query
`window_readback_capabilities()` before either operation. AppKit exposes the
same asynchronous contract when its Metal renderer and private pre-present
hook are active; GLCore33 and rendererless AppKit builds report unsupported.
Win32 readback remains unsupported in this tranche.

Managed IDs are scoped to their app and, where applicable, their window. Stale,
foreign, or expired IDs and callback leases return errors instead of exposing
raw `gfx.Environment`, `gfx.Swapchain`, native drawable, command-buffer, or
present authority. Rendering uses owner-thread batches, backend-issued ready
credits, late target acquisition, ordered finalization, and one global commit
per submitted batch.

Renderer behavior is exercised in the dedicated X11, Wayland, AppKit, and Win32
CI lanes. Those lanes set `VGG_MULTIWINDOW_RUNTIME_PROBES=1`,
`VGG_MULTIWINDOW_RUNTIME_BACKEND`, and `V_MULTIWINDOW_PROBE_BACKEND`; compile
with the matching native flag; and run tests and probes through the process-tree
watchdog. The checks cover multi-window submission, resource cleanup and
replacement, stale leases, callback-driven teardown, recovery, and native fault
paths. A normal legacy `gg.Context` import remains isolated from
`x.multiwindow` and native multi-window backend dependencies. The implementation
follows the V-vendored Sokol revision and matching pinned
[sokol_gfx.h](https://raw.githubusercontent.com/floooh/sokol/c0e0563/sokol_gfx.h)
and [sokol_gl.h](https://raw.githubusercontent.com/floooh/sokol/c0e0563/util/sokol_gl.h)
contracts.

## Troubleshooting

A common problem, if you draw a lot of primitive elements in the same
frame, is that there is a chance that your program can exceed the maximum
allowed amount of vertices and commands, imposed by `sokol`.
The symptom is that your frame will be suddenly black, after it becomes more complex.
Sokol's default for vertices is 131072.
Sokol's default for commands is 32768.

To solve that, you can try adding these lines at the top of your program:
`#flag -D_SGL_DEFAULT_MAX_VERTICES=4194304`
`#flag -D_SGL_DEFAULT_MAX_COMMANDS=65536`
You can see an example of that in:
https://github.com/vlang/v/blob/master/examples/gg/many_thousands_of_circles_overriding_max_vertices.v

Another approach is to use several draw passes, and limit the amount
of draw calls that you make in each, demonstrated in:
https://github.com/vlang/v/blob/master/examples/gg/many_thousands_of_circles.v

Another approach to that problem, is to draw everything yourself in a streaming
texture, then upload that streaming texture as a single draw command to the GPU.
You can see an example of that done in:
https://github.com/vlang/v/blob/master/examples/gg/random.v
and in:
https://github.com/vlang/v/blob/master/examples/gg/random_stars.v

A third approach, is to only upload your changing inputs to the GPU, and do all
the calculations and drawing there in shaders.

`color_from_string` accepts CSS hexadecimal colors in `#RGB`, `#RGBA`, `#RRGGBB`, and
`#RRGGBBAA` forms. Short forms repeat each digit; alpha is the last component. Invalid
hexadecimal digits or lengths return black, as do unknown color names.

## Addon modules (opt-in)

`gg` keeps a small core for windows, drawing, cameras, math and 3D. Larger
helpers live in opt-in submodules imported explicitly, so `import gg` alone does
not pull in JSON or audio dependencies. This also lets core `gg` compile on the
wasm backend. The addon modules are:

```v
import gg
import gg.anim
import gg.game
import gg.fx
import gg.debug
import gg.loaders
```

All data and simulation helpers are pure V. Drawing and audio-device helpers
are native only, as with the rest of `gg`; the current JavaScript compatibility
backend does not expose `gg`'s drawing calls.

### Animation and procedural (`gg.anim`)

- `Easing` and `ease(t, kind)` provide the Robert Penner curve family: quad,
  cubic, quart, quint, sine, expo, circ, back, elastic and bounce, with in,
  out and in-out variants. Input is clamped to `[0, 1]`.
- `Tween[T]` and `new_tween()` interpolate any type over time. Pass a blend
  function: `lerp_f32`, `lerp_color`, `lerp_vec2`, `lerp_vec3`, or your own.
  `looping`, `easing`, `progress()`, `value()` and `reset()` are available.
- `Timeline` fires named cues once as time advances; `Spring` gives damped
  motion for cameras and UI.
- `Noise` is a seeded generator with `value2d()`, `perlin2d()` and `fbm2d()`.
- Curves: `catmull_rom()`, `sample_catmull()`, `bezier2()`, `catmull_tangent()`
  and `resample_polyline()`.
- Colors: `color_to_hsl()`/`hsl_to_color()`, `color_to_hsv()`/`hsv_to_color()`,
  `palette_gradient()` and four starter palettes.
- Clips: `Joint`, `AnimKey`, `AnimTrack`, `AnimClip` and `AnimPlayer` provide
  step/linear keyframe sampling, looping and per-joint poses.

### Game helpers (`gg.game`)

- Collision: `Rect`, `Circle` and `AABB` overlap tests, `point_in_polygon()`,
  `rect_mtv()` separation, sphere/box tests and `ray_aabb()`.
- `InputState` tracks held keys and buttons plus press/release edges and named
  action bindings. Feed it from `event_fn`, then call `end_frame()` after
  gameplay reads it. `Gamepad` is a backend-neutral state container.
- `FixedStep`, `FrameStats` and `StateMachine` cover the main loop.
- `TileMap` offers tile access, solid tests and rect/circle collision; `draw()`
  is native only. `GridPathfinder` and `grid_from_tilemap()` provide A*.
- Geometry: `closest_point_on_segment`, `segments_intersect`, `polygon_area`,
  `polygon_centroid` and `convex_hull`. Mesh generators `gen_mesh_lathe`,
  `gen_mesh_extrude` and `gen_mesh_tube` build indexed `gg.Mesh3D` values.
- 3D math: `Sphere`, `Plane`, `Triangle`, `OBB` with separating-axis overlap,
  `Frustum` built from a perspective camera, and an `Octree` broadphase.
- Procedural generation: `LSystem`, `turtle_segments()`, `voronoi_cells()`,
  `generate_maze()` and `cellular_step()`.

### Advanced (`gg.fx`)

- `ParticleEmitter` simulates pooled particles with rate, lifetime, speed,
  spread, gravity, drag and color fade.
- CPU post-processing: `post_grayscale`, `post_brightness`, `post_contrast`,
  `post_saturate`, `post_invert`, `post_vignette`, `post_box_blur`,
  `post_tonemap` and `post_bloom` on interleaved RGBA8 buffers.
- Audio: `dsp_gain`, `dsp_fade`, `dsp_normalize`, `dsp_generate_sine`,
  `dsp_lowpass`, `dsp_mix_into`, `dsp_to_stereo` and `SoundVoice` with volume,
  pan and looping for native playback through `mix_voices`.
- UI/charts: `UITheme`, `ui_panel`, `ui_button`, `ui_slider`, `ui_toggle`,
  `ui_hud`, `draw_line_chart` and `draw_bar_chart`.
- `PassChain` applies named CPU post-processing passes in order, like a small
  EffectComposer for RGBA8 buffers.

### Tooling (`gg.debug`, `gg.loaders`)

- `DebugLog` is a bounded on-screen console, `FrameGraph` records frame times,
  and `Gizmos` queues lines, circles, rectangles and crosses.
- `SaveStore` offers typed accessors, generic JSON values, JSON serialization
  and `save()`/`load_save_store()` file helpers.
- `gg.scene` adds an opt-in `Node` hierarchy with `find`/`traverse`, a typed
  `Signal[T]` observer bus, and an `App` container for composable systems with
  init/frame/cleanup hooks.
- `load_mesh_obj`, `load_mesh_gltf`, `load_mesh_glb` and `load_model` load
  static meshes; skins and animation clips are intentionally not imported.

### Extended opt-in modules

- `gg.gpu` exposes `ShaderSource` and `ShaderMaterial` uniform slots, plus a
  native `create_shader()` that builds a sokol shader from GLSL sources. It
  requires an initialized `sokol.gfx` context.
- `gg.loaders` can import glTF skins (`load_gltf_skin`) and animation clips
  (`load_gltf_clips`) into the `gg.anim` clip model. Only FLOAT accessors and
  data-URI/external buffers are supported.
- `gg.physics` provides sphere rigid bodies, gravity and sphere/floor contact
  resolution. Full rigid-body rotation and joint constraints are not included.
- `gg.splat` has both paths: `rasterize` is a pure-V CPU renderer for headless
  and web targets, while `GpuSplatRenderer` projects clouds into instanced
  Gaussian quads drawn with sokol on native targets.
- `gg.texture` parses KTX2 headers, maps Vulkan format ids and decodes DXT1,
  ETC1 (full individual/differential modes with intensity modifiers), all
  eight BC7 modes (including CEM endpoint component counts) and ASTC void
  extents (LDR/HDR) plus 4x4, 5x5, 6x6 and 8x8 LDR blocks via
  `decode_astc_sized`. It also generates RGBA mipmaps.
- `gg.xr` derives left/right stereo cameras from a head camera and provides
  side-by-side viewports. Headset tracking belongs to your XR runtime.
- `gg.ecs` provides generation-counted entities, sparse-set `Storage[T]`
  components and `Transform`.
- `gg.physics` now adds box/capsule colliders, X-axis sweep-and-prune
  broadphase, distance/spring joints and a character controller.
- `gg.netcode` offers a byte packet stream, snapshot interpolation and a
  native UDP peer with sequence/ack headers. JS/WASM have no transport.
- `gg.spatial` adds gain/pan/filter buses, a positional voice with distance
  attenuation, and looping streams. Compressed audio decoding is not included.
- `gg.hdr` now has wide-gamut color-space conversion, 3D LUTs and auto-exposure;
  `gg.raytrace` adds temporal accumulation and bilateral denoising.
- `gg.gpu` exposes fullscreen tonemap/blur/bloom shaders and an instanced GPU
  particle renderer (native only). `gg.texture` adds ETC1, BC7 and ASTC decode
  plus mipmaps.
- CPU/GPU parity: `gg.fx` CPU filters pair with `gg.gpu` fullscreen passes;
  `gg.splat` has CPU and sokol GPU renderers; `gg.hdr` float render targets
  feed GPU post chains; `gg.raytrace` has both a general CPU path tracer and
  a sokol `GpuTracer` that ray marches small sphere scenes on the GPU.
- `gg.loaders.load_scene_gltf` imports meshes, materials, nodes with TRS,
  cameras, images and KHR punctual lights in one pass.
- `gg.raytrace` is a pure-V CPU path tracer. `Scene` stores spheres,
  triangles, materials and a BVH; `Ray`/`Hit` carry normals and UVs; materials
  support diffuse, metal, dielectric and emissive responses. `Renderer` traces
  a `gg.Camera3D` into a `gg.hdr` HDRImage with multi-sample anti-aliasing and
  recursive bounces, then tone maps through `gg.hdr`. `add_mesh` imports
  `gg.Mesh3D` geometry. `GpuTracer` provides a sokol GPU path for simple
  sphere scenes; the CPU tracer remains the general implementation.
- `gg.hdr` adds linear-light HDR rendering helpers: `ColorHDR` (f32 components
  that may exceed 1), float RGBA buffers with exposure, ACES/Reinhard tone
  mapping and bloom, and Radiance RGBE `.hdr` read/write (`decode_rgbe`,
  `load_rgbe`, `encode_rgbe`, `save_rgbe`). Native builds also get
  `FloatRenderTarget` for `.rgba16f`/`.rgba32f` offscreen passes. The CPU API
  is pure V; file I/O uses `os`, which currently has WASM backend limitations
  in this checkout, and native float targets need a live `sokol.gfx` context.

Starter examples are `examples/gg/anim_base.v`, `procedural_base.v`,
`game_base.v`, `advanced_base.v`, `tooling_base.v`, `extended_base.v`,
`hdr_base.v` and `raytrace_base.v`.
The interpolation math
used by the addons is in `vlib/math`: `interp`, `ema`, `gradient`, `linspace`,
`arange` and `activation`. Custom GPU shader slots and full post-processing
passes remain outside `gg`; use `gg/render` and `RenderTexture2D` directly.