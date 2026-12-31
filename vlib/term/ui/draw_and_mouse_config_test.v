module ui

import os

const capture_probe = 'ui-stdout-capture'

// with_captured_stdout returns everything that `action` writes to stdout.
// On Windows `print` goes through the console handle whenever stdout is a
// terminal, so a capture is only possible once stdout is redirected. The
// self-test below detects that case instead of failing every assertion.
fn with_captured_stdout(action fn ()) string {
	flush_stdout()
	mut capture := os.stdio_capture() or { panic(err) }
	action()
	flush_stdout()
	lines, _ := capture.finish()
	return lines.join('')
}

fn stdout_is_capturable() bool {
	capturable := with_captured_stdout(fn () {
		print(capture_probe)
	}) == capture_probe
	$if windows {
		if !capturable {
			eprintln('Skipping terminal output assertion: Windows console output bypasses stdout capture')
		}
	} $else {
		assert capturable, 'stdout capture self-test failed'
	}
	return capturable
}

fn test_context_defaults() {
	ctx := Context{}
	assert ctx.frame_count == 0
	assert ctx.window_width == 0
	assert ctx.window_height == 0
	assert !ctx.paused
	assert !ctx.enable_rgb
	assert ctx.enable_ansi256
	assert !ctx.enable_su
	assert ctx.supports_alternate_buffer
	assert ctx.supports_sgr_mouse
	assert ctx.supports_sync_updates
	assert ctx.supports_window_title
}

fn test_config_defaults() {
	cfg := Config{}
	assert cfg.buffer_size == 256
	assert cfg.frame_rate == 30
	assert !cfg.use_x11
	assert !cfg.hide_cursor
	assert !cfg.capture_events
	assert !cfg.mouse_enabled
	assert !cfg.skip_init_checks
	assert cfg.use_alternate_buffer
	assert cfg.reset.len == 11
}

@[manualfree]
fn assert_print_buffer(ctx &Context, expected string) {
	// Borrow the buffer only for this comparison. Like flush, avoid freeing it under -autofree.
	actual := if ctx.print_buf.len == 0 {
		''
	} else {
		unsafe { tos(ctx.print_buf.data, ctx.print_buf.len) }
	}
	assert actual == expected
}

fn test_write_ignores_an_empty_string() {
	mut ctx := Context{}
	ctx.write('')
	assert ctx.print_buf.len == 0
}

fn test_write_appends_to_the_print_buffer() {
	mut ctx := Context{}
	ctx.write('ab')
	ctx.write('cd')
	assert_print_buffer(ctx, 'abcd')
}

fn test_set_cursor_position_writes_row_then_column() {
	mut ctx := Context{}
	ctx.set_cursor_position(3, 7)
	assert_print_buffer(ctx, '\x1b[7;3H')
}

fn test_bold_sets_the_sgr_bold_attribute() {
	mut ctx := Context{}
	ctx.bold()
	assert_print_buffer(ctx, '\x1b[1m')
}

fn test_cursor_visibility_uses_the_dectcem_parameter() {
	mut ctx := Context{}
	ctx.show_cursor()
	ctx.hide_cursor()
	assert_print_buffer(ctx, '\x1b[?25h\x1b[?25l')
}

fn test_the_resets_restore_the_defaults() {
	mut ctx := Context{}
	ctx.reset()
	ctx.reset_color()
	ctx.reset_bg_color()
	assert_print_buffer(ctx, '\x1b[0m\x1b[39m\x1b[49m')
}

fn test_clear_erases_the_screen_and_the_scrollback() {
	mut ctx := Context{}
	ctx.clear()
	assert_print_buffer(ctx, '\x1b[2J\x1b[3J')
}

fn test_draw_point_positions_the_cursor_then_writes_a_space() {
	mut ctx := Context{}
	ctx.draw_point(2, 4)
	assert_print_buffer(ctx, '\x1b[4;2H ')
}

fn test_draw_text_positions_the_cursor_then_writes_the_string() {
	mut ctx := Context{}
	ctx.draw_text(1, 2, 'abc')
	assert_print_buffer(ctx, '\x1b[2;1Habc')
}

fn test_draw_line_of_equal_rows_is_one_position_and_spaces() {
	mut ctx := Context{}
	ctx.draw_line(0, 3, 5, 3)
	assert_print_buffer(ctx, '\x1b[3;0H      ')
}

fn test_draw_line_walks_every_point_of_the_segment() {
	mut ctx := Context{}
	ctx.draw_line(0, 0, 3, 3)
	assert_print_buffer(ctx, '\x1b[0;0H \x1b[1;1H \x1b[2;2H \x1b[3;3H ')
}

fn test_draw_line_walks_backwards_too() {
	mut ctx := Context{}
	ctx.draw_line(3, 3, 0, 0)
	assert_print_buffer(ctx, '\x1b[3;3H \x1b[2;2H \x1b[1;1H \x1b[0;0H ')
}

fn test_draw_dashed_line_skips_every_other_point() {
	mut ctx := Context{}
	ctx.draw_dashed_line(0, 0, 4, 4)
	assert_print_buffer(ctx, '\x1b[0;0H \x1b[2;2H \x1b[4;4H ')
}

fn test_draw_rect_fills_every_row() {
	mut ctx := Context{}
	ctx.draw_rect(0, 0, 2, 2)
	assert_print_buffer(ctx, '\x1b[0;0H   \x1b[1;0H   \x1b[2;0H   ')
}

fn test_draw_empty_rect_draws_the_four_edges() {
	mut ctx := Context{}
	ctx.draw_empty_rect(0, 0, 2, 2)
	assert_print_buffer(ctx, '\x1b[0;0H   \x1b[2;0H   \x1b[0;0H \x1b[1;0H \x1b[2;0H \x1b[0;2H \x1b[1;2H \x1b[2;2H ')
}

fn test_draw_empty_dashed_rect_draws_dashed_edges() {
	mut ctx := Context{}
	ctx.draw_empty_dashed_rect(0, 0, 3, 3)
	assert_print_buffer(ctx, '\x1b[0;0H \x1b[0;2H \x1b[0;0H \x1b[2;0H \x1b[3;1H \x1b[3;3H \x1b[1;3H \x1b[3;3H ')
}

fn test_horizontal_separator_spans_the_window_width() {
	mut ctx := Context{}
	ctx.window_width = 5
	ctx.horizontal_separator(2)
	assert_print_buffer(ctx, '\x1b[2;0H-----')
}

fn test_horizontal_separator_of_a_zero_width_window_writes_no_separator() {
	mut ctx := Context{}
	ctx.horizontal_separator(0)
	assert_print_buffer(ctx, '\x1b[0;0H')
}

fn test_flush_writes_the_buffer_and_clears_it() {
	mut ctx := Context{}
	ctx.write('x')
	if !stdout_is_capturable() {
		return
	}
	flush_stdout()
	mut capture := os.stdio_capture() or { panic(err) }
	ctx.flush()
	flush_stdout()
	lines, _ := capture.finish()
	assert lines.join('') == 'x'
	assert ctx.print_buf.len == 0
}

fn test_flush_of_an_empty_buffer_writes_nothing() {
	if !stdout_is_capturable() {
		return
	}
	mut ctx := Context{}
	flush_stdout()
	mut capture := os.stdio_capture() or { panic(err) }
	ctx.flush()
	flush_stdout()
	lines, _ := capture.finish()
	assert lines.join('') == ''
	assert ctx.print_buf.len == 0
}

fn test_set_window_title_writes_an_osc_sequence() {
	if !stdout_is_capturable() {
		return
	}
	mut ctx := Context{}
	flush_stdout()
	mut capture := os.stdio_capture() or { panic(err) }
	ctx.set_window_title('v')
	flush_stdout()
	lines, _ := capture.finish()
	assert lines.join('') == '\x1b]0;v\x07'
}

fn test_set_window_title_writes_nothing_when_the_title_is_unsupported() {
	if !stdout_is_capturable() {
		return
	}
	mut ctx := Context{}
	ctx.supports_window_title = false
	flush_stdout()
	mut capture := os.stdio_capture() or { panic(err) }
	ctx.set_window_title('v')
	flush_stdout()
	lines, _ := capture.finish()
	assert lines.join('') == ''
}

fn test_color_table_holds_the_sixteen_ansi_colours_first() {
	assert color_table.len == 256
	assert color_table[0] == 0x000000
	assert color_table[1] == 0x800000
	assert color_table[2] == 0x008000
	assert color_table[3] == 0x808000
	assert color_table[4] == 0x000080
	assert color_table[5] == 0x800080
	assert color_table[6] == 0x008080
	assert color_table[7] == 0xc0c0c0
	assert color_table[8] == 0x808080
	assert color_table[9] == 0xff0000
	assert color_table[10] == 0x00ff00
	assert color_table[11] == 0xffff00
	assert color_table[12] == 0x0000ff
	assert color_table[13] == 0xff00ff
	assert color_table[14] == 0x00ffff
	assert color_table[15] == 0xffffff
}

fn test_color_table_holds_the_six_by_six_by_six_cube() {
	assert color_table[16] == 0x000000
	assert color_table[17] == 0x00005f
	assert color_table[21] == 0x0000ff
	assert color_table[22] == 0x005f00
	assert color_table[46] == 0x00ff00
	assert color_table[196] == 0xff0000
	assert color_table[201] == 0xff00ff
	assert color_table[231] == 0xffffff
}

fn test_color_table_holds_twenty_four_greys() {
	assert color_table[232] == 0x080808
	assert color_table[233] == 0x121212
	assert color_table[255] == 0xeeeeee
	for i in 0 .. 24 {
		level := 8 + i * 10
		assert color_table[232 + i] == (u32(level) << 16) | (u32(level) << 8) | u32(level)
	}
}

fn test_color_hex_pads_every_component_to_two_digits() {
	assert Color{}.hex() == '#000000'
	assert Color{
		r: 1
		g: 2
		b: 3
	}.hex() == '#010203'
	assert Color{
		r: 0
		g: 255
		b: 0
	}.hex() == '#00ff00'
	assert Color{
		r: 255
		g: 255
		b: 255
	}.hex() == '#ffffff'
}

fn test_rgb2ansi_returns_the_palette_index_of_an_exact_match() {
	assert rgb2ansi(255, 0, 0) == 196
	assert rgb2ansi(0, 255, 0) == 46
	assert rgb2ansi(0, 0, 255) == 21
	assert rgb2ansi(255, 255, 0) == 226
	assert rgb2ansi(255, 0, 255) == 201
	assert rgb2ansi(0, 255, 255) == 51
	assert rgb2ansi(255, 255, 255) == 231
	assert rgb2ansi(0, 0, 0) == 16
}

fn test_rgb2ansi_approximates_when_no_palette_entry_matches() {
	assert rgb2ansi(1, 2, 3) == 16
	assert rgb2ansi(0, 128, 0) == 28
	assert rgb2ansi(90, 0, 0) == 52
	assert rgb2ansi(0, 0, 47) == 16
	assert rgb2ansi(0, 0, 48) == 17
	assert rgb2ansi(115, 0, 0) == 52
	assert rgb2ansi(116, 0, 0) == 88
	assert rgb2ansi(95, 135, 175) == 67
}

fn test_rgb2ansi_maps_greys_onto_the_greyscale_ramp() {
	assert rgb2ansi(128, 128, 128) == 244
	assert rgb2ansi(95, 95, 95) == 59
	assert rgb2ansi(16, 16, 16) == 233
}

fn test_rgb2ansi_clamps_near_white_greys_to_the_greyscale_ramp() {
	for level in 240 .. 255 {
		idx := rgb2ansi(level, level, level)
		assert idx >= 232 && idx <= 255, 'grey ${level} mapped to ${idx}'
	}
	assert rgb2ansi(254, 254, 254) == 255
}

fn test_rgb2basic_ansi_picks_the_nearest_of_the_first_eight_colours() {
	assert rgb2basic_ansi(0, 0, 0) == 0
	assert rgb2basic_ansi(255, 0, 0) == 1
	assert rgb2basic_ansi(0, 255, 0) == 2
	assert rgb2basic_ansi(0, 0, 255) == 4
	assert rgb2basic_ansi(255, 255, 255) == 7
	assert rgb2basic_ansi(95, 135, 175) == 6
}

fn test_set_color_writes_a_24_bit_sequence_when_rgb_is_enabled() {
	mut ctx := Context{}
	ctx.enable_rgb = true
	ctx.set_color(Color{
		r: 12
		g: 34
		b: 56
	})
	ctx.set_bg_color(Color{
		r: 1
		g: 2
		b: 3
	})
	assert_print_buffer(ctx, '\x1b[38;2;12;34;56m\x1b[48;2;1;2;3m')
}

fn test_set_color_writes_a_256_colour_sequence_by_default() {
	mut ctx := Context{}
	ctx.set_color(Color{
		r: 255
		g: 0
		b: 0
	})
	ctx.set_bg_color(Color{
		r: 0
		g: 0
		b: 255
	})
	assert_print_buffer(ctx, '\x1b[38;5;196m\x1b[48;5;21m')
}

fn test_set_color_falls_back_to_the_basic_palette() {
	mut ctx := Context{}
	ctx.enable_ansi256 = false
	ctx.set_color(Color{
		r: 255
		g: 0
		b: 0
	})
	ctx.set_bg_color(Color{
		r: 0
		g: 0
		b: 255
	})
	assert_print_buffer(ctx, '\x1b[31m\x1b[44m')
}

fn test_mouse_tracking_is_disabled_by_default() {
	cfg := Config{}
	assert !cfg.mouse_enabled
}

fn test_mouse_tracking_can_be_enabled_explicitly() {
	cfg := Config{
		mouse_enabled: true
	}
	assert cfg.mouse_enabled
}
