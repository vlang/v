module main

// Port of raylib textures_fog_of_war.c
// PORT NOTE: the 25x15 fog map is kept as a CPU buffer and uploaded through
// a streaming image each frame, so no render texture (and no multipass
// submit) is needed; drawing it needs no target-sized projection either.
// The bilinear fog smoothing comes from the texture filter on the image.
import gg

const fog_raywhite = gg.Color{245, 245, 245, 255}
const fog_blue = gg.Color{0, 121, 241, 255}
const fog_darkblue = gg.Color{0, 42, 141, 255}

const map_tile_size = 32
const player_size = 16
const visibility = 2

struct App {
mut:
	ctx       &gg.Context = unsafe { nil }
	buf       []u8
	fog_idx   int = -1
	tile_ids  []u8
	tile_fog  []u8
	tiles_x   int = 25
	tiles_y   int = 15
	player_x  f32 = 180
	player_y  f32 = 130
	player_tx int
	player_ty int
}

fn init(data voidptr) {
	mut app := unsafe { &App(data) }
	app.tile_ids = []u8{len: app.tiles_x * app.tiles_y}
	app.tile_fog = []u8{len: app.tiles_x * app.tiles_y}
	for i in 0 .. app.tile_ids.len {
		app.tile_ids[i] = u8(i % 2)
	}
	app.buf = []u8{len: app.tiles_x * app.tiles_y * 4}
	app.fog_idx = app.ctx.new_streaming_image(app.tiles_x, app.tiles_y, 4, gg.StreamingImageConfig{})
	app.upload_fog()
}

// upload_fog writes the fog states into the retained CPU buffer (opaque where
// unseen, translucent where seen, transparent where visible) and uploads it.
fn (mut app App) upload_fog() {
	for ty in 0 .. app.tiles_y {
		for tx in 0 .. app.tiles_x {
			state := app.tile_fog[ty * app.tiles_x + tx]
			i := (ty * app.tiles_x + tx) * 4
			unsafe {
				app.buf[i] = 0
				app.buf[i + 1] = 0
				app.buf[i + 2] = 0
				app.buf[i + 3] = if state == 0 {
					255
				} else if state == 2 {
					204
				} else {
					0
				}
			}
		}
	}
	app.ctx.update_pixel_data(app.fog_idx, app.buf.data)
}

fn frame(data voidptr) {
	mut app := unsafe { &App(data) }
	if app.ctx.pressed_keys[gg.KeyCode.right] {
		app.player_x += 5
	}
	if app.ctx.pressed_keys[gg.KeyCode.left] {
		app.player_x -= 5
	}
	if app.ctx.pressed_keys[gg.KeyCode.down] {
		app.player_y += 5
	}
	if app.ctx.pressed_keys[gg.KeyCode.up] {
		app.player_y -= 5
	}
	map_w := f32(app.tiles_x * map_tile_size)
	map_h := f32(app.tiles_y * map_tile_size)
	if app.player_x < 0 { app.player_x = 0 }
	if app.player_x + player_size > map_w { app.player_x = map_w - player_size }
	if app.player_y < 0 { app.player_y = 0 }
	if app.player_y + player_size > map_h { app.player_y = map_h - player_size }

	for i in 0 .. app.tile_fog.len {
		if app.tile_fog[i] == 1 {
			app.tile_fog[i] = 2
		}
	}
	app.player_tx = int((app.player_x + f32(map_tile_size) / 2) / map_tile_size)
	app.player_ty = int((app.player_y + f32(map_tile_size) / 2) / map_tile_size)
	mut y := app.player_ty - visibility
	for y < app.player_ty + visibility {
		mut x := app.player_tx - visibility
		for x < app.player_tx + visibility {
			if x >= 0 && x < app.tiles_x && y >= 0 && y < app.tiles_y {
				app.tile_fog[y * app.tiles_x + x] = 1
			}
			x++
		}
		y++
	}

	// Refresh the small fog map on the CPU and upload it; no render-texture
	// pass (and no target-sized projection) is needed for a 25x15 buffer.
	app.upload_fog()

	app.ctx.begin()
	for ty in 0 .. app.tiles_y {
		for tx in 0 .. app.tiles_x {
			fx := f32(tx * map_tile_size)
			fy := f32(ty * map_tile_size)
			c := if app.tile_ids[ty * app.tiles_x + tx] == 0 {
				fog_blue
			} else {
				gg.Color{0, 121, 241, 230}
			}
			app.ctx.draw_rect_filled(fx, fy, map_tile_size, map_tile_size, c)
			app.ctx.draw_rect_empty(fx, fy, map_tile_size, map_tile_size, gg.Color{0, 42, 141, 128})
		}
	}
	app.ctx.draw_rect_filled(app.player_x, app.player_y, player_size, player_size, gg.red)
	if app.fog_idx >= 0 {
		app.ctx.draw_image_by_id(0, 0, map_w, map_h, app.fog_idx)
	}
	app.ctx.draw_text(10, 10, 'Current tile: [${app.player_tx},${app.player_ty}]',
		size:  20
		color: fog_raywhite
	)
	app.ctx.draw_text(10, 425, 'ARROW KEYS to move', size: 20, color: fog_raywhite)
	app.ctx.end()
}

fn main() {
	mut app := &App{}
	app.ctx = gg.new_context(
		width:        800
		height:       450
		window_title: 'raylib [textures] example - fog of war'
		user_data:    app
		init_fn:      init
		frame_fn:     frame
		bg_color:     fog_raywhite
		depth:        true
	)
	app.ctx.run()
}
