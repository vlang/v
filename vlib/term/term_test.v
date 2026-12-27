module term

import os
import strings

fn test_get_terminal_size() {
	cols, _ := get_terminal_size()
	assert cols > 0
}

fn test_h_divider() {
	divider := h_divider('-')
	assert divider.len > 0
	assert divider[0] == `-`
	assert divider[divider.len - 1] == `-`
}

fn test_h_divider_multiple_characters() {
	xdivider := h_divider('abc')
	assert xdivider.len > 0
	assert xdivider.contains('abcabc')
}

fn test_header() {
	divider := h_divider('-')
	term_width := divider.len
	assert term_width > 0
	empty_header := header('', '-')
	short_header := header('reasonable header', '-')
	very_long_header := header(['abc'].repeat(500).join(' '), '-')
	very_long_header_2 := header(['abcd'].repeat(500).join(' '), '-')
	/*
	eprintln(divider)
	eprintln(empty_header)
	eprintln(short_header)
	eprintln(header('another longer header', '_-/\\'))
	eprintln(header('another longer header', '-'))
	eprintln(header('short', '-'))
	eprintln(header('12345', '-'))
	eprintln(header('1234', '-'))
	eprintln(header('123', '-'))
	eprintln(header('12', '-'))
	eprintln(header('1', '-'))
	eprintln(very_long_header)
	eprintln(divider)
	eprintln(very_long_header_2)
	eprintln(header(['abcd'].repeat(500).join(' '), '_-/\\'))
	eprintln(header(['abcd'].repeat(500).join(' '), '_-//'))
	eprintln(header('1', '_-/\\\/'))
	eprintln(header('12', '_-/\\\/'))
	eprintln(header('123', '_-/\\\/'))
	eprintln(header('1234', '_-/\\/\\'))
	eprintln(header('', '-'))
	*/
	assert term_width == empty_header.len
	assert term_width == short_header.len
	assert term_width == very_long_header.len
	assert term_width == very_long_header_2.len
	assert term_width == header('1234', '_-/\\/\\').len
}

fn test_get_cursor_position() {
	original_position := get_cursor_position()!
	cursor_position_1 := get_cursor_position()!
	assert original_position.x == cursor_position_1.x
	assert original_position.y == cursor_position_1.y

	set_cursor_position(
		x: 10
		y: 11
	)
	cursor_position_2 := get_cursor_position()!

	set_cursor_position(
		x: 5
		y: 6
	)
	cursor_position_3 := get_cursor_position()!

	set_cursor_position(original_position)
	eprintln('original_position: ${original_position}')
	eprintln('cursor_position_2: ${cursor_position_2}')
	eprintln('cursor_position_3: ${cursor_position_3}')
	// 0,0 is returned on dumb terminals
	if cursor_position_2.x == 0 && cursor_position_2.y == 0 {
		return
	}
	if cursor_position_3.x == 0 && cursor_position_3.y == 0 {
		return
	}
	assert cursor_position_2.x == 10
	assert cursor_position_2.y == 11
	assert cursor_position_3.x == 5
	assert cursor_position_3.y == 6
}

fn test_set_terminal_title() {
	// do not change the current terminal title outside of CI:
	if os.getenv('CI') != 'true' {
		return
	}
	set_terminal_title('v is awesome!')
	dump(@FILE)
	assert true
}

fn test_set_tab_title() {
	// do not change the current terminal tab title outside of CI:
	if os.getenv('CI') != 'true' {
		return
	}
	set_tab_title('v is awesome!')
	dump(@FILE)
	assert true
}

fn test_strip_ansi() {
	string_list := [
		'abc',
		bold('abc'),
		yellow('abc'),
		bold(red('abc')),
		strikethrough(inverse(dim(bold(bright_bg_blue('abc'))))),
	]
	for s in string_list {
		assert strip_ansi(s) == 'abc'
	}
}

fn test_write_color() {
	mut sb := strings.new_builder(100)
	writeln_color(mut sb, 'hello')
	writeln_color(mut sb, 'hello', fg: .red)
	writeln_color(mut sb, 'hello', bg: .cyan)
	writeln_color(mut sb, 'hello', styles: [.bold, .italic, .underline], fg: .red, bg: .cyan)
	writeln_color(mut sb, 'hello', custom: '38;5;214')

	output := sb.str()
	println(output)

	assert output.contains('\x1b[0m')
	assert output.contains('\x1b[31m')
	assert output.contains('\x1b[46m')
	assert output.contains('\x1b[1;3;4;31;46m')
	assert output.contains('\x1b[38;5;214m')
}

const capture_marker = 'term-stdout-capture'

// capture_stdout returns everything that `action` writes to stdout.
// On Windows `print` goes through the console handle whenever stdout is a
// terminal, so a capture is only possible once stdout is redirected. The
// self-test below detects that case instead of failing every assertion.
fn capture_stdout(action fn ()) string {
	flush_stdout()
	mut capture := os.stdio_capture() or { panic(err) }
	action()
	flush_stdout()
	lines, _ := capture.finish()
	return lines.join('')
}

fn stdout_is_capturable() bool {
	capturable := capture_stdout(fn () {
		print(capture_marker)
	}) == capture_marker
	$if windows {
		if !capturable {
			eprintln('Skipping terminal output assertion: Windows console output bypasses stdout capture')
		}
	} $else {
		assert capturable, 'stdout capture self-test failed'
	}
	return capturable
}

fn assert_terminal_output(expected string, action fn ()) {
	if !stdout_is_capturable() {
		return
	}
	assert capture_stdout(action) == expected
}

fn test_set_cursor_position_writes_row_semicolon_column() {
	assert_terminal_output('\x1b[11;10H', fn () {
		set_cursor_position(Coord{
			x: 10
			y: 11
		})
	})
	assert_terminal_output('\x1b[0;0H', fn () {
		set_cursor_position(Coord{})
	})
}

fn test_move_writes_the_count_before_the_direction() {
	assert_terminal_output('\x1b[3A', fn () {
		move(3, 'A')
	})
	assert_terminal_output('\x1b[1D', fn () {
		move(1, 'D')
	})
}

fn test_cursor_helpers_each_pick_their_own_direction() {
	assert_terminal_output('\x1b[3A', fn () {
		cursor_up(3)
	})
	assert_terminal_output('\x1b[4B', fn () {
		cursor_down(4)
	})
	assert_terminal_output('\x1b[5C', fn () {
		cursor_forward(5)
	})
	assert_terminal_output('\x1b[6D', fn () {
		cursor_back(6)
	})
}

fn test_erase_display_writes_the_parameter_before_j() {
	assert_terminal_output('\x1b[0J', fn () {
		erase_display('0')
	})
	assert_terminal_output('\x1b[1J', fn () {
		erase_display('1')
	})
	assert_terminal_output('\x1b[2J', fn () {
		erase_display('2')
	})
}

fn test_erase_display_helpers_each_pick_their_own_parameter() {
	assert_terminal_output('\x1b[0J', fn () {
		erase_toend()
	})
	assert_terminal_output('\x1b[1J', fn () {
		erase_tobeg()
	})
	assert_terminal_output('\x1b[3J', fn () {
		erase_del_clear()
	})
}

fn test_erase_clear_homes_the_cursor_and_clears_the_screen() {
	assert_terminal_output('\x1b[H\x1b[J', fn () {
		erase_clear()
	})
}

fn test_erase_line_writes_the_parameter_before_k() {
	assert_terminal_output('\x1b[0K', fn () {
		erase_line('0')
	})
	assert_terminal_output('\x1b[2K', fn () {
		erase_line('2')
	})
}

fn test_erase_line_helpers_each_pick_their_own_parameter() {
	assert_terminal_output('\x1b[0K', fn () {
		erase_line_toend()
	})
	assert_terminal_output('\x1b[1K', fn () {
		erase_line_tobeg()
	})
	assert_terminal_output('\x1b[2K', fn () {
		erase_line_clear()
	})
}

fn test_cursor_visibility_uses_the_dectcem_parameter() {
	assert_terminal_output('\x1b[?25h', fn () {
		show_cursor()
	})
	assert_terminal_output('\x1b[?25l', fn () {
		hide_cursor()
	})
}

fn test_clear_previous_line_returns_one_line_and_erases_it() {
	assert_terminal_output('\r\x1b[1A\x1b[2K', fn () {
		clear_previous_line()
	})
}

fn test_key_bytes_leave_later_keys_pending() {
	$if !windows && !js {
		mut p := os.pipe()!
		defer { p.close() }
		os.fd_write(p.write_fd, 'abé\x1b[Ax\x1béx')
		assert read_key_bytes(p.read_fd) == 97
		assert read_key_bytes(p.read_fd) == 98
		assert read_key_bytes(p.read_fd) == 0xa9c3
		assert read_key_bytes(p.read_fd) == 0x415b1b
		assert read_key_bytes(p.read_fd) == 120
		assert read_key_bytes(p.read_fd) == 0xa9c31b
		assert read_key_bytes(p.read_fd) == 120
		assert !os.fd_is_pending(p.read_fd)
	}
}
