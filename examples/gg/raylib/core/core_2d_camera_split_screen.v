module main

// raylib [core] example - 2d camera split screen
// Two players, each with its own Camera2D, rendered side by side.
// PORT NOTE: raylib uses two RenderTexture2Ds and composites them. gg's
// set_viewport provides the same side-by-side result directly, so no
// offscreen passes are needed here. Each view installs a viewport-sized
// projection (mirroring begin_2d with the view size); using the full-window
// projection with a half-width viewport would compress geometry by half.

import gg
import math

const screen_width = 800
const screen_height = 440
const player_size = f32(40)
const half_width = screen_width / 2

const ray_white = gg.Color{245, 245, 245, 255}
const light_gray = gg.Color{200, 200, 200, 255}
const translucent_white = gg.Color{245, 245, 245, 153}
const maroon = gg.Color{128, 0, 0, 255}
const dark_blue = gg.Color{0, 82, 172, 255}

struct App {
mut:
	gg   &gg.Context = unsafe { nil }
	p1   gg.Vec2     = gg.Vec2{200, 200}
	p2   gg.Vec2     = gg.Vec2{250, 200}
	cam1 gg.Camera2D
	cam2 gg.Camera2D
}

fn main() {
	mut app := &App{}
	app.cam1 = gg.default_camera2d()
	app.cam2 = gg.default_camera2d()
	app.cam1.offset = gg.Vec2{200, 200}
	app.cam2.offset = gg.Vec2{200, 200}
	app.gg = gg.new_context(
		width:        screen_width
		height:       screen_height
		window_title: 'raylib [core] example - 2d camera split screen'
		bg_color:     ray_white
		frame_fn:     frame
		user_data:    app
	)
	app.gg.run()
}

fn frame(data voidptr) {
	mut app := unsafe { &App(data) }
	ctx := app.gg

	if ctx.pressed_keys[int(gg.KeyCode.s)] {
		app.p1.y += 3
	} else if ctx.pressed_keys[int(gg.KeyCode.w)] {
		app.p1.y -= 3
	}
	if ctx.pressed_keys[int(gg.KeyCode.d)] {
		app.p1.x += 3
	} else if ctx.pressed_keys[int(gg.KeyCode.a)] {
		app.p1.x -= 3
	}
	if ctx.pressed_keys[int(gg.KeyCode.up)] {
		app.p2.y -= 3
	} else if ctx.pressed_keys[int(gg.KeyCode.down)] {
		app.p2.y += 3
	}
	if ctx.pressed_keys[int(gg.KeyCode.right)] {
		app.p2.x += 3
	} else if ctx.pressed_keys[int(gg.KeyCode.left)] {
		app.p2.x -= 3
	}
	app.cam1.target = app.p1
	app.cam2.target = app.p2

	ctx.begin()
	ctx.set_viewport(0, 0, half_width, screen_height)
	draw_world(ctx, app, 1)
	ctx.set_viewport(half_width, 0, half_width, screen_height)
	draw_world(ctx, app, 2)
	ctx.set_viewport(0, 0, ctx.width, ctx.height)

	ctx.draw_rect(x: half_width - 2, y: 0, w: 4, h: screen_height, color: light_gray)
	ctx.end()
}

// begin_2d_viewport mirrors ctx.begin_2d(cam) but builds the orthographic
// projection from the active viewport/target size (w x h) instead of the
// full window. A half-width viewport with the full-window projection would
// compress horizontal geometry by half; end the scope with ctx.end_2d(),
// which restores the default window projection.
fn begin_2d_viewport(ctx &gg.Context, cam gg.Camera2D, w int, h int) {
	z := if cam.zoom == 0 { f32(1) } else { cam.zoom }
	rad := cam.rotation * f32(math.pi) / 180.0
	mut r := ctx.r
	r.matrix_mode_projection()
	r.load_identity()
	r.ortho(0, f32(w), f32(h), 0, -1, 1)
	r.translate(cam.offset.x, cam.offset.y, 0)
	r.rotate(rad, 0, 0, 1)
	r.scale(z, z, 1)
	r.translate(-cam.target.x, -cam.target.y, 0)
	r.matrix_mode_modelview()
	r.load_identity()
	r.matrix_mode_texture()
	r.load_identity()
}

fn draw_world(ctx &gg.Context, app &App, view int) {
	if view == 1 {
		begin_2d_viewport(ctx, app.cam1, half_width, screen_height)
	} else {
		begin_2d_viewport(ctx, app.cam2, half_width, screen_height)
	}
	for i in 0 .. int(screen_width / player_size) + 1 {
		x := f32(i) * player_size
		ctx.draw_line(x, 0, x, screen_height, light_gray)
	}
	for i in 0 .. int(screen_height / player_size) + 1 {
		y := f32(i) * player_size
		ctx.draw_line(0, y, screen_width, y, light_gray)
	}
	for i in 0 .. int(screen_width / player_size) {
		for j in 0 .. int(screen_height / player_size) {
			ctx.draw_text(int(10 + player_size * i), int(15 + player_size * j), '[${i},${j}]',
				size:  10
				color: light_gray
			)
		}
	}
	ctx.draw_rect(x: app.p1.x, y: app.p1.y, w: player_size, h: player_size, color: gg.red)
	ctx.draw_rect(x: app.p2.x, y: app.p2.y, w: player_size, h: player_size, color: gg.blue)
	ctx.end_2d()

	ctx.draw_rect(x: 0, y: 0, w: half_width, h: 30, color: translucent_white)
	if view == 1 {
		ctx.draw_text(10, 10, 'PLAYER1: W/S/A/D to move', size: 10, color: maroon)
	} else {
		ctx.draw_text(10, 10, 'PLAYER2: UP/DOWN/LEFT/RIGHT to move',
			size:  10
			color: dark_blue
		)
	}
}
