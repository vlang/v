module ui

import os

fn test_terminal_capabilities_disable_xterm_features_for_linux_console() {
	caps := terminal_capabilities_for('linux')
	assert !caps.enable_ansi256
	assert !caps.supports_alternate_buffer
	assert !caps.supports_sgr_mouse
	assert !caps.supports_sync_updates
	assert !caps.supports_window_title
}

fn test_terminal_capabilities_keep_xterm_defaults() {
	caps := terminal_capabilities_for('xterm-256color')
	assert caps.enable_ansi256
	assert caps.supports_alternate_buffer
	assert caps.supports_sgr_mouse
	assert caps.supports_sync_updates
	assert caps.supports_window_title
}

fn test_get_cursor_position_reads_valid_row_column_data() ! {
	unsafe {
		original_stdin_fd := C.dup(C.STDIN_FILENO)
		if original_stdin_fd == -1 {
			return error('error duplicating stdin: ${C.strerror(C.errno)}')
		}
		defer {
			C.dup2(original_stdin_fd, C.STDIN_FILENO)
			C.close(original_stdin_fd)
		}
		mut pipe := os.pipe()!

		fake_cursor_pos_data := '\033[45;70R'
		written_bytes := pipe.write_string(fake_cursor_pos_data)!
		if written_bytes == -1 {
			pipe.close()
			return error('error writing into pipe: ${C.strerror(C.errno)}')
		}

		C.close(pipe.write_fd)

		if C.dup2(pipe.read_fd, C.STDIN_FILENO) == -1 {
			C.close(pipe.read_fd)
			return error('error redirecting stdin with dup2: ${C.strerror(C.errno)}')
		}

		C.close(pipe.read_fd)

		cursor_pos_x, cursor_pos_y := get_cursor_position()
		assert cursor_pos_x == 45
		assert cursor_pos_y == 70
	}
}

fn test_get_cursor_position_reads_empty_position_data() ! {
	unsafe {
		original_stdin_fd := C.dup(C.STDIN_FILENO)
		if original_stdin_fd == -1 {
			return error('error duplicating stdin: ${C.strerror(C.errno)}')
		}
		defer {
			C.dup2(original_stdin_fd, C.STDIN_FILENO)
			C.close(original_stdin_fd)
		}
		mut pipe := os.pipe()!

		fake_cursor_pos_data := ''
		written_bytes := pipe.write_string(fake_cursor_pos_data)!
		if written_bytes == -1 {
			pipe.close()
			return error('error writing into pipe: ${C.strerror(C.errno)}')
		}

		C.close(pipe.write_fd)

		if C.dup2(pipe.read_fd, C.STDIN_FILENO) == -1 {
			C.close(pipe.read_fd)
			return error('error redirecting stdin with dup2: ${C.strerror(C.errno)}')
		}

		C.close(pipe.read_fd)

		cursor_pos_x, cursor_pos_y := get_cursor_position()
		assert cursor_pos_x == -1
		assert cursor_pos_y == -1
	}
}

fn test_escape_sequence_parses_csi_u_plain_key() {
	seq := '\x1b[97;1u'
	event, len := escape_sequence(seq)
	assert len == seq.len
	assert event.typ == .key_down
	assert event.code == .a
	assert event.modifiers.is_empty()
	assert event.utf8 == seq
}

fn test_escape_sequence_parses_csi_u_plain_key_without_modifier_param() {
	seq := '\x1b[27u'
	event, len := escape_sequence(seq)
	assert len == seq.len
	assert event.typ == .key_down
	assert event.code == .escape
	assert event.modifiers.is_empty()
	assert event.utf8 == seq
}

fn test_escape_sequence_parses_csi_u_modified_key() {
	seq := '\x1b[97;5u'
	event, len := escape_sequence(seq)
	assert len == seq.len
	assert event.typ == .key_down
	assert event.code == .a
	assert event.modifiers.has(.ctrl)
	assert !event.modifiers.has(.shift)
	assert !event.modifiers.has(.alt)
	assert event.utf8 == seq
}

fn test_escape_sequence_parses_csi_u_key_release() {
	seq := '\x1b[97;1:3u'
	event, len := escape_sequence(seq)
	assert len == seq.len
	assert event.typ == .key_up
	assert event.code == .a
	assert event.modifiers.is_empty()
	assert event.utf8 == seq
}

fn test_escape_sequence_parses_csi_u_key_repeat_with_text() {
	seq := '\x1b[97;1:2;97u'
	event, len := escape_sequence(seq)
	assert len == seq.len
	assert event.typ == .key_down
	assert event.code == .a
	assert event.ascii == `a`
	assert event.utf8 == 'a'
}

fn test_escape_sequence_parses_csi_u_shifted_text_with_associated_text() {
	seq := '\x1b[97;2;65u'
	event, len := escape_sequence(seq)
	assert len == seq.len
	assert event.typ == .key_down
	assert event.code == .a
	assert event.ascii == `A`
	assert event.modifiers == .shift
	assert event.utf8 == 'A'
}

fn test_escape_sequence_parses_csi_u_enter_key() {
	seq := '\x1b[13;1u'
	event, len := escape_sequence(seq)
	assert len == seq.len
	assert event.typ == .key_down
	assert event.code == .enter
	assert event.utf8 == seq
}

fn test_escape_sequence_parses_modify_other_keys_sequence() {
	seq := '\x1b[27;3;97~'
	event, len := escape_sequence(seq)
	assert len == seq.len
	assert event.typ == .key_down
	assert event.code == .a
	assert event.modifiers == .alt
	assert event.utf8 == seq
}

fn test_escape_sequence_parses_modified_special_key_sequence() {
	seq := '\x1b[3;5~'
	event, len := escape_sequence(seq)
	assert len == seq.len
	assert event.typ == .key_down
	assert event.code == .delete
	assert event.modifiers == .ctrl
	assert event.utf8 == seq
}

fn test_escape_sequence_parses_modified_special_key_release_sequence() {
	seq := '\x1b[1;5:3A'
	event, len := escape_sequence(seq)
	assert len == seq.len
	assert event.typ == .key_up
	assert event.code == .up
	assert event.modifiers == .ctrl
	assert event.utf8 == seq
}

fn test_character_events_preserve_text_and_modifiers() {
	for input in ['\x01', 'A', 'a', '\t', '\n'] {
		event := single_char(input)
		multi, length := multi_char(input)
		assert length == input.len
		assert event.typ == .key_down
		assert event.ascii == input[0]
		assert event.utf8 == input
		assert multi.typ == event.typ
		assert multi.ascii == event.ascii
		assert multi.utf8 == input
		assert multi.code == event.code
		assert multi.modifiers == event.modifiers
		if input == '\x01' {
			assert event.code == .a
			assert event.modifiers == .ctrl
		} else if input == 'A' {
			assert event.code == .a
			assert event.modifiers == .shift
		} else {
			assert event.modifiers.is_empty()
			assert event.code == unsafe { KeyCode(input[0]) }
		}
	}
}

fn test_escape_sequence_parses_tilde_home_and_end() {
	for param in ['7', '8', '1', '4'] {
		expected := if param in ['7', '1'] { KeyCode.home } else { KeyCode.end }
		seq := '\x1b[${param}~'
		event, len := escape_sequence(seq)
		assert len == seq.len
		assert event.code == expected
		assert event.modifiers.is_empty()
		modified := '\x1b[${param};5~'
		ctrl, ctrl_len := escape_sequence(modified)
		assert ctrl_len == modified.len
		assert ctrl.code == expected
		assert ctrl.modifiers == .ctrl
	}
}

fn test_run_reports_non_terminal_setup_failure() {
	if os.is_atty(0) != 0 && os.is_atty(1) != 0 { return }
	mut app := init(Config{})
	app.run() or {
		assert err.msg() == 'not running under a TTY'
		return
	}
	assert false
}

struct InputEvents {
mut:
	items []Event
}

fn test_parse_events_splits_text_before_escape_sequences() {
	mut events := &InputEvents{}
	mut ctx := Context{
		cfg: Config{
			event_fn: fn [mut events] (event &Event, _ voidptr) {
				events.items << *event
			}
		}
	}
	ctx.read_buf = 'a\x1b[Abé\x1b[<0;12;9Mz'.bytes()
	ctx.parse_events()
	assert events.items.len == 5
	assert events.items[0].code == .a
	assert events.items[0].utf8 == 'a'
	assert events.items[1].code == .up
	assert events.items[2].utf8 == 'bé'
	assert events.items[3].typ == .mouse_down
	assert events.items[3].button == .left
	assert events.items[4].utf8 == 'z'
	assert ctx.read_buf.len == 0
}

fn test_sgr_wheel_directions_and_modifiers() {
	for index, direction in [Direction.down, .up, .left, .right] {
		for modifier in [0, 16] {
			seq := '\x1b[<${64 + index + modifier};12;9M'
			event, length := escape_sequence(seq)
			assert length == seq.len
			assert event.typ == .mouse_scroll
			assert event.direction == direction
			assert event.modifiers.has(.ctrl) == (modifier == 16)
			assert event.x == 12 && event.y == 9
		}
	}
}
