module ui

fn test_restore_screen_sequence_shows_cursor_only_when_hidden() {
	for alternate in [false, true] {
		screen := if alternate { '\x1b[2J\x1b[3J\x1b[?1049l' } else { '' }
		assert restore_screen_sequence(&Config{ use_alternate_buffer: alternate }) == screen
		hidden := &Config{
			use_alternate_buffer: alternate
			hide_cursor:          true
		}
		assert restore_screen_sequence(hidden) == screen + '\x1b[?25h'
	}
}

fn key_event_with_char(c rune) C.KEY_EVENT_RECORD {
	mut e := C.KEY_EVENT_RECORD{}
	unsafe {
		e.uChar.UnicodeChar = c
	}
	return e
}

fn test_key_code_for_char_maps_ascii_characters() {
	assert key_code_for_char(key_event_with_char(`a`)) == .a
	assert key_code_for_char(key_event_with_char(rune(0x1B))) == .escape
}

fn test_key_code_for_char_ignores_non_ascii_characters() {
	// characters with a 0x1B low byte, like `创` (U+521B) and `唛` (U+551B),
	// previously produced fake .escape key events
	assert key_code_for_char(key_event_with_char(rune(0x521B))) == .null
	assert key_code_for_char(key_event_with_char(rune(0x551B))) == .null
	// `é` (U+00E9) previously mapped to an invalid KeyCode value
	assert key_code_for_char(key_event_with_char(rune(0xE9))) == .null
}

fn test_windows_initial_window_size() {
	mut ctx := Context{}
	ctx.init_window_size()
	assert ctx.window_width > 0 && ctx.window_height > 0
}

struct WindowsKeyEvents {
mut:
	items []Event
}

fn test_windows_key_events_have_no_resize_dimensions() {
	mut events := &WindowsKeyEvents{}
	mut ctx := Context{
		cfg: Config{
			event_fn: fn [mut events] (event &Event, _ voidptr) {
				events.items << *event
			}
		}
	}
	for i in 0 .. 2 {
		mut record := C.INPUT_RECORD{ EventType: u16(C.KEY_EVENT) }
		// KEY_EVENT selects the key member of the Windows input record union.
		unsafe {
			record.Event.KeyEvent = C.KEY_EVENT_RECORD{
				bKeyDown:          1 - i
				wVirtualKeyCode:   65
				dwControlKeyState: 0x10
			}
		}
		ctx.read_buf[i] = record
	}
	ctx.dispatch_events(2)
	assert events.items.map(it.typ) == [EventType.key_down, .key_up]
	for event in events.items {
		assert event.code == .a && event.modifiers.has(.shift)
		assert event.width == 0 && event.height == 0
	}
}

fn test_windows_horizontal_wheel_direction() {
	// Microsoft: a positive high word of dwButtonState means the wheel was
	// rotated to the right, otherwise to the left. MOUSE_HWHEELED is 0x0008.
	assert hwheel_direction(120) == .right
	assert hwheel_direction(-120) == .left
	assert hwheel_direction(0) == .left
}
