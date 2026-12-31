// Copyright (c) 2020-2024 Raúl Hernández. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
@[has_globals]
module ui

import os
import term
import time

const buf_size = 64

__global ctx_ptr = &Context(unsafe { nil })

__global stdin_at_startup = u32(0)

struct ExtraContext {
mut:
	stdin_handle  C.HANDLE
	stdout_handle C.HANDLE
	read_buf      [buf_size]C.INPUT_RECORD
	mouse_down    MouseButton
}

fn restore_screen_sequence(cfg &Config) string {
	// Leave the alternate buffer before restoring the cursor on the main screen.
	screen := if cfg.use_alternate_buffer { '\x1b[2J\x1b[3J\x1b[?1049l' } else { '' }
	return if cfg.hide_cursor { screen + '\x1b[?25h' } else { screen }
}

fn restore_terminal_state() {
	if ctx_ptr != 0 {
		sequence := restore_screen_sequence(ctx_ptr.cfg)
		if sequence != '' {
			print(sequence)
			flush_stdout()
		}
		C.SetConsoleMode(ctx_ptr.stdin_handle, stdin_at_startup)
	}
	load_title()
	os.flush()
}

// init initializes the Windows console and records its current window dimensions.
pub fn init(cfg Config) &Context {
	mut ctx := &Context{
		cfg: cfg
	}
	// get the standard input handle
	stdin_handle := C.GetStdHandle(C.STD_INPUT_HANDLE)
	stdout_handle := C.GetStdHandle(C.STD_OUTPUT_HANDLE)
	if stdin_handle == C.INVALID_HANDLE_VALUE {
		panic('could not get stdin handle')
	}
	// Save the current input mode with the SDK DWORD pointer type.
	if !C.GetConsoleMode(stdin_handle, unsafe { &C.DWORD(&stdin_at_startup) }) {
		panic('could not get stdin console mode')
	}

	// enable extended input flags (see https://stackoverflow.com/a/46802726)
	mut input_mode := u32(C.ENABLE_EXTENDED_FLAGS) | u32(C.ENABLE_WINDOW_INPUT)
	if ctx.cfg.mouse_enabled {
		input_mode |= u32(C.ENABLE_MOUSE_INPUT)
	}
	// enable window input and optionally mouse input events.
	// set all flags in a single call, since each SetConsoleMode call replaces
	// the previous input mode completely, instead of extending it.
	if !C.SetConsoleMode(stdin_handle, input_mode) {
		panic('could not set raw input mode')
	}
	// store the current title, so restore_terminal_state can get it back
	save_title()

	if ctx.cfg.use_alternate_buffer {
		// switch to the alternate buffer
		print('\x1b[?1049h')
		// clear the terminal and set the cursor to the origin
		print('\x1b[2J\x1b[3J\x1b[1;1H')
		flush_stdout()
	}

	if ctx.cfg.hide_cursor {
		ctx.hide_cursor()
		ctx.flush()
	}

	if ctx.cfg.window_title != '' {
		print('\x1b]0;${ctx.cfg.window_title}\a')
		flush_stdout()
	}

	ctx_ptr = ctx
	at_exit(restore_terminal_state) or {}
	for code in ctx.cfg.reset {
		os.signal_opt(code, fn (_ os.Signal) {
			mut c := ctx_ptr
			if c != 0 {
				c.cleanup()
			}
			exit(0)
		}) or {}
	}

	ctx.stdin_handle = stdin_handle
	ctx.stdout_handle = stdout_handle
	ctx.init_window_size()
	return ctx
}

fn (mut ctx Context) init_window_size() {
	ctx.window_width, ctx.window_height = term.get_terminal_size()
}

// run starts the windows console or restarts if it was paused.
pub fn (mut ctx Context) run() ! {
	frame_time := 1_000_000 / ctx.cfg.frame_rate
	mut init_called := false
	mut sw := time.new_stopwatch(auto_start: false)
	mut sleep_len := 0
	for {
		if !init_called {
			ctx.init()
			init_called = true
		}
		if sleep_len > 0 {
			time.sleep(sleep_len * time.microsecond)
		}
		if !ctx.paused {
			sw.restart()
			if ctx.cfg.event_fn != none {
				ctx.parse_events()
			}
			ctx.frame()
			sw.pause()
			e := sw.elapsed().microseconds()
			sleep_len = frame_time - int(e)
			ctx.frame_count++
		}
	}
}

// key_code_for_char maps the character of a key event that did not match
// any of the known virtual key codes to a KeyCode.
fn key_code_for_char(e C.KEY_EVENT_RECORD) KeyCode {
	// non-ASCII characters (e.g. from CJK IME input) have no ASCII
	// representation; mapping their low byte to a KeyCode would
	// produce fake control keys like .escape
	if unsafe { e.uChar.UnicodeChar } > 0x7F {
		return KeyCode.null
	}
	return unsafe { KeyCode(e.uChar.AsciiChar) }
}

// hwheel_direction maps the high word of dwButtonState for MOUSE_HWHEELED:
// Microsoft documents a positive value as the wheel rotated to the right, and any
// other value as rotated to the left.
fn hwheel_direction(delta i16) Direction {
	return if delta > 0 {
		Direction.right
	} else {
		Direction.left
	}
}

// Windows reports both button presses and releases with zero event flags.
fn (mut ctx Context) mouse_button_event(state int) (EventType, MouseButton) {
	if state == 0 {
		button := ctx.mouse_down
		ctx.mouse_down = .unknown
		return EventType.mouse_up, button
	}
	ctx.mouse_down = match state {
		1 { MouseButton.left }
		2 { MouseButton.right }
		else { MouseButton.middle }
	}
	return EventType.mouse_down, ctx.mouse_down
}

fn (mut ctx Context) parse_events() {
	nr_events := u32(0)
	// Both SDK calls write DWORD values into this 32-bit counter.
	if !C.GetNumberOfConsoleInputEvents(ctx.stdin_handle, unsafe { &C.DWORD(&nr_events) }) {
		panic('could not get number of events in stdin')
	}
	if nr_events < 1 {
		return
	}

	// print('${nr_events} | ')
	if !C.ReadConsoleInput(ctx.stdin_handle, &ctx.read_buf[0], buf_size, unsafe { &C.DWORD(&nr_events) }) {
		panic('could not read from stdin')
	}
	ctx.dispatch_events(nr_events)
}

fn (mut ctx Context) dispatch_events(nr_events u32) {
	for i in 0 .. nr_events {
		// print('E ')
		match int(ctx.read_buf[i].EventType) {
			C.KEY_EVENT {
				e := unsafe { ctx.read_buf[i].Event.KeyEvent }
				ch := e.wVirtualKeyCode
				ascii := unsafe { e.uChar.AsciiChar }
				code := match int(ch) {
					C.VK_BACK { KeyCode.backspace }
					C.VK_RETURN { KeyCode.enter }
					C.VK_PRIOR { KeyCode.page_up }
					14...20 { KeyCode.null }
					C.VK_NEXT { KeyCode.page_down }
					C.VK_END { KeyCode.end }
					C.VK_HOME { KeyCode.home }
					C.VK_LEFT { KeyCode.left }
					C.VK_UP { KeyCode.up }
					C.VK_RIGHT { KeyCode.right }
					C.VK_DOWN { KeyCode.down }
					C.VK_INSERT { KeyCode.insert }
					C.VK_DELETE { KeyCode.delete }
					65...90 { unsafe { KeyCode(ch + 32) } } // letters
					91...93 { KeyCode.null } // special keys
					96...105 { unsafe { KeyCode(ch - 48) } } // numpad numbers
					112...135 { unsafe { KeyCode(ch + 178) } } // f1 - f24
					else { key_code_for_char(e) }
				}

				mut modifiers := unsafe { Modifiers(0) }
				if e.dwControlKeyState & (0x1 | 0x2) != 0 {
					modifiers.set(.alt)
				}
				if e.dwControlKeyState & (0x4 | 0x8) != 0 {
					modifiers.set(.ctrl)
				}
				if e.dwControlKeyState & 0x10 != 0 {
					modifiers.set(.shift)
				}

				event_type := if e.bKeyDown == 0 {
					EventType.key_up
				} else {
					EventType.key_down
				}
				repeat_count := if event_type == .key_down && e.wRepeatCount > 0 {
					int(e.wRepeatCount)
				} else {
					1
				}
				for _ in 0 .. repeat_count {
					mut event := &Event{
						typ:       event_type
						modifiers: modifiers
						code:      code
						ascii:     ascii
						utf8:      unsafe { e.uChar.UnicodeChar.str() }
					}
					ctx.event(event)
				}
			}
			C.MOUSE_EVENT {
				e := unsafe { ctx.read_buf[i].Event.MouseEvent }
				sb_info := C.CONSOLE_SCREEN_BUFFER_INFO{}
				if !C.GetConsoleScreenBufferInfo(ctx.stdout_handle, &sb_info) {
					panic('could not get screenbuffer info')
				}
				x := e.dwMousePosition.X + 1
				y := int(e.dwMousePosition.Y) - sb_info.srWindow.Top + 1
				mut modifiers := unsafe { Modifiers(0) }
				if e.dwControlKeyState & (0x1 | 0x2) != 0 {
					modifiers.set(.alt)
				}
				if e.dwControlKeyState & (0x4 | 0x8) != 0 {
					modifiers.set(.ctrl)
				}
				if e.dwControlKeyState & 0x10 != 0 {
					modifiers.set(.shift)
				}
				// TODO: handle capslock/numlock/etc?? events exist for those keys
				match int(e.dwEventFlags) {
					C.MOUSE_MOVED {
						mut button := match int(e.dwButtonState) {
							0 { MouseButton.unknown }
							1 { MouseButton.left }
							2 { MouseButton.right }
							else { MouseButton.middle }
						}

						typ := if e.dwButtonState == 0 {
							if ctx.mouse_down != .unknown {
								button = ctx.mouse_down
								ctx.mouse_down = .unknown
								EventType.mouse_up
							} else {
								EventType.mouse_move
							}
						} else {
							EventType.mouse_drag
						}
						ctx.event(&Event{
							typ:       typ
							x:         x
							y:         y
							button:    button
							modifiers: modifiers
						})
					}
					C.MOUSE_WHEELED {
						ctx.event(&Event{
							typ:       .mouse_scroll
							direction: if i16(e.dwButtonState >> 16) < 0 {
								Direction.up
							} else {
								Direction.down
							}
							x:         x
							y:         y
							modifiers: modifiers
						})
					}
					0x0008 { // C.MOUSE_HWHEELED
						ctx.event(&Event{
							typ:       .mouse_scroll
							direction: hwheel_direction(i16(e.dwButtonState >> 16))
							x:         x
							y:         y
							modifiers: modifiers
						})
					}
					0, C.DOUBLE_CLICK {
						typ, button := ctx.mouse_button_event(int(e.dwButtonState))
						ctx.event(&Event{
							typ:       typ
							x:         x
							y:         y
							button:    button
							modifiers: modifiers
						})
					}
					else {}
				}
			}
			C.WINDOW_BUFFER_SIZE_EVENT {
				// e := unsafe { ctx.read_buf[i].Event.WindowBufferSizeEvent }
				sb := C.CONSOLE_SCREEN_BUFFER_INFO{}
				if !C.GetConsoleScreenBufferInfo(ctx.stdout_handle, &sb) {
					panic('could not get screenbuffer info')
				}
				w := sb.srWindow.Right - sb.srWindow.Left + 1
				h := sb.srWindow.Bottom - sb.srWindow.Top + 1
				utf8 := '(${ctx.window_width}, ${ctx.window_height}) -> (${w}, ${h})'
				if w != ctx.window_width || h != ctx.window_height {
					ctx.window_width, ctx.window_height = w, h
					mut event := &Event{
						typ:    .resized
						width:  ctx.window_width
						height: ctx.window_height
						utf8:   utf8
					}
					ctx.event(event)
				}
			}
			// C.MENU_EVENT {
			// 	e := unsafe { ctx.read_buf[i].Event.MenuEvent }
			// }
			// C.FOCUS_EVENT {
			// 	e := unsafe { ctx.read_buf[i].Event.FocusEvent }
			// }
			else {}
		}
	}
}

@[inline]
fn save_title() {
	// restore the previously saved terminal title
	print('\x1b[22;0t')
	flush_stdout()
}

@[inline]
fn load_title() {
	// restore the previously saved terminal title
	print('\x1b[23;0t')
	flush_stdout()
}
