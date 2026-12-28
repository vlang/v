// Copyright (c) 2020-2024 Raúl Hernández. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module ui

import os
import strings
import time
import term.termios

#include <signal.h>

fn C.raise(sig i32) i32
fn C._exit(status i32)

$if macos {
	fn C.sigemptyset(set &u32)
	fn C.sigaddset(set &u32, signum i32) i32
	fn C.sigprocmask(how i32, set &u32, oldset &u32) i32
} $else {
	@[typedef]
	pub struct C.sigset_t {}

	fn C.sigemptyset(set &C.sigset_t)
	fn C.sigaddset(set &C.sigset_t, signum i32) i32
	fn C.sigprocmask(how i32, set &C.sigset_t, oldset &C.sigset_t) i32
}

fn set_signal_mask(how i32, sig i32) {
	$if macos {
		mut mask := u32(0)
		// `mask` is a stack-local sigset_t; `how` updates only `sig` on this thread.
		unsafe {
			C.sigemptyset(&mask)
			C.sigaddset(&mask, sig)
			C.sigprocmask(how, &mask, nil)
		}
	} $else {
		mut mask := C.sigset_t{}
		// `mask` is a stack-local sigset_t; `how` updates only `sig` on this thread.
		unsafe {
			C.sigemptyset(&mask)
			C.sigaddset(&mask, sig)
			C.sigprocmask(how, &mask, nil)
		}
	}
}

pub struct C.winsize {
	ws_row u16
	ws_col u16
}

const termios_at_startup = get_termios()

const kitty_keyboard_flags = 0b10 | 0b1000 | 0b10000

@[inline]
fn get_termios() termios.Termios {
	mut t := termios.Termios{}
	termios.tcgetattr(C.STDIN_FILENO, mut t)
	return t
}

@[inline]
fn get_terminal_size() (u16, u16) {
	winsz := C.winsize{}
	termios.ioctl(0, u64(termios.flag(C.TIOCGWINSZ)), voidptr(&winsz))
	return winsz.ws_row, winsz.ws_col
}

fn suspend_terminal(_ os.Signal) {
	restore_terminal_state()
	// Catching SIGTSTP replaces its default stop action. SIGCONT resumes the UI.
	C.raise(C.SIGSTOP)
}

fn restore_terminal_state() {
	termios_reset()
	mut c := ctx_ptr
	if unsafe { c != 0 } {
		c.paused = true
		load_title()
	}
	os.flush()
}

fn (mut ctx Context) apply_terminal_mode() ! {
	// store the current title, so restore_terminal_state can get it back
	save_title()

	if !ctx.cfg.skip_init_checks && !(os.is_atty(C.STDIN_FILENO) != 0
		&& os.is_atty(C.STDOUT_FILENO) != 0) {
		return error('not running under a TTY')
	}

	mut tios := get_termios()

	if ctx.cfg.capture_events {
		// Set raw input mode by unsetting ICANON and ECHO,
		// as well as disable e.g. ctrl+c and ctrl.z
		tios.c_iflag &=
			termios.invert(termios.flag(int(C.IGNBRK) | int(C.BRKINT) | int(C.PARMRK) | int(C.IXON)))
		tios.c_lflag &=
			termios.invert(termios.flag(int(C.ICANON) | int(C.ISIG) | int(C.ECHO) | int(C.IEXTEN) | int(C.TOSTOP)))
	} else {
		// Set raw input mode by unsetting ICANON and ECHO
		tios.c_lflag &= termios.invert(termios.flag(int(C.ICANON) | int(C.ECHO)))
	}

	if ctx.cfg.hide_cursor {
		ctx.hide_cursor()
		ctx.flush()
	}

	if ctx.cfg.window_title != '' {
		print('\x1b]0;${ctx.cfg.window_title}\a')
		flush_stdout()
	}

	if !ctx.cfg.skip_init_checks {
		// prevent blocking during the feature detections, but allow enough time for the terminal
		// to send back the relevant input data
		tios.c_cc[C.VTIME] = 1
		tios.c_cc[C.VMIN] = 0
		termios.tcsetattr(C.STDIN_FILENO, C.TCSAFLUSH, mut tios)
		ctx.check_sync_updates()
		// feature-test rgb (truecolor) support
		ctx.enable_rgb = supports_truecolor()
	}
	// Prevent stdin from blocking by making its read time 0
	tios.c_cc[C.VTIME] = 0
	tios.c_cc[C.VMIN] = 0
	termios.tcsetattr(C.STDIN_FILENO, C.TCSAFLUSH, mut tios)
	if ctx.cfg.mouse_enabled {
		// enable mouse input
		print('\x1b[?1003h\x1b[?1006h')
		flush_stdout()
	}
	if ctx.cfg.use_alternate_buffer {
		// switch to the alternate buffer
		print('\x1b[?1049h')
		flush_stdout()
		// clear the terminal and set the cursor to the origin
		print('\x1b[2J\x1b[3J\x1b[1;1H')
		flush_stdout()
	}
	if ctx.cfg.capture_events {
		// Ask supporting terminals to report press/repeat/release in CSI-u form.
		print('\x1b[>${kitty_keyboard_flags}u')
		flush_stdout()
	}
	ctx.window_height, ctx.window_width = get_terminal_size()
	os.flush()
}

fn (mut ctx Context) termios_setup() ! {
	ctx.apply_terminal_mode()!

	// Reset console on exit
	at_exit(restore_terminal_state) or {}
	// Native signal numbers can differ from os.Signal values on BSD.
	suspend_sig := unsafe { os.Signal(C.SIGTSTP) }
	resume_sig := unsafe { os.Signal(C.SIGCONT) }
	os.signal_opt(suspend_sig, suspend_terminal) or {}
	os.signal_opt(resume_sig, fn (_ os.Signal) {
		mut c := ctx_ptr
		if unsafe { c != 0 } {
			c.apply_terminal_mode() or { panic(err) }
			mut event := &Event{
				typ:    .resized
				width:  c.window_width
				height: c.window_height
			}
			c.paused = false
			c.event(event)
		}
	}) or {}
	for code in ctx.cfg.reset {
		os.signal_opt(code, fn (sig os.Signal) {
			sig_num := i32(sig)
			// Block SIGTTOU before restoring terminal attributes so a backgrounded
			// process calling `tcsetattr()` does not suspend mid-cleanup.
			set_signal_mask(C.SIG_BLOCK, C.SIGTTOU)
			mut c := ctx_ptr
			if unsafe { c != 0 } {
				c.cleanup()
			}
			restore_terminal_state()
			// Stop-default signals would suspend instead of terminating if re-raised
			// under SIG_DFL (and SIGCONT would reapply terminal mode before `_exit`),
			// so exit immediately with `128 + sig`. Use native C constants so BSD
			// signal numbers match even where `os.Signal` uses Linux numbering.
			if sig_num == i32(C.SIGTSTP) || sig_num == i32(C.SIGTTIN) || sig_num == i32(C.SIGTTOU) {
				C._exit(128 + sig_num)
			}
			// Restore default disposition and unblock `sig` so `raise()` ends the process
			// synchronously by that signal (skipping `at_exit` and avoiding UB on returning
			// from fault handlers). If a custom reset signal defaults to Ignore (e.g. SIGURG),
			// `_exit` ensures the paused app exits instead of hanging.
			unsafe { C.signal(sig_num, C.SIG_DFL) }
			set_signal_mask(C.SIG_UNBLOCK, sig_num)
			C.raise(sig_num)
			C._exit(128 + sig_num)
		}) or {}
	}

	os.signal_opt(.winch, fn (_ os.Signal) {
		mut c := ctx_ptr
		if unsafe { c != 0 } {
			c.window_height, c.window_width = get_terminal_size()

			mut event := &Event{
				typ:    .resized
				width:  c.window_width
				height: c.window_height
			}
			c.event(event)
		}
	}) or {}
}

fn (mut ctx Context) check_sync_updates() {
	ctx.enable_su = false
	sx, sy := get_cursor_position()
	if sx < 0 {
		return
	}
	print('${bsu}${esu}')
	flush_stdout()
	ex, ey := get_cursor_position()
	if ex < 0 {
		return
	}
	if sx == ex && sy == ey {
		// The terminal either ignored or handled the sequence.
		ctx.enable_su = true
	} else {
		ctx.draw_line(sx, sy, ex, ey)
		ctx.set_cursor_position(sx, sy)
		ctx.flush()
	}
}

fn read_terminal_reply() string {
	mut buf := [24]u8{}
	n := int(C.read(C.STDIN_FILENO, &buf[0], sizeof(buf)))
	if n <= 0 {
		return ''
	}
	return buf[..n].bytestr()
}

// get_cursor_position converts the terminal's row and column to drawing coordinates (x, y).
fn get_cursor_position() (int, int) {
	print('\033[6n')
	flush_stdout()
	s := read_terminal_reply()
	if s.len < 6 || !s.starts_with('\x1b[') || !s.ends_with('R') {
		return -1, -1
	}
	parts := s[2..s.len - 1].split(';')
	if parts.len != 2 {
		return -1, -1
	}
	row := parts[0].parse_uint(10, 16) or { return -1, -1 }
	col := parts[1].parse_uint(10, 16) or { return -1, -1 }
	if row == 0 || col == 0 {
		return -1, -1
	}
	return int(col), int(row)
}

fn supports_truecolor() bool {
	// faster/simpler, but less reliable, check
	if os.getenv('COLORTERM') in ['truecolor', '24bit'] {
		return true
	}
	// set the bg color to some arbitrary value (#010203), assumed not to be the default
	print('\x1b[48:2:1:2:3m')
	flush_stdout()
	// andquery the current color
	print('\x1bP\$qm\x1b\\')
	flush_stdout()
	return read_terminal_reply().contains('1:2:3')
}

fn termios_reset() {
	// C.TCSANOW ??
	mut startup := termios_at_startup
	termios.tcsetattr(C.STDIN_FILENO, C.TCSAFLUSH, mut startup)
	c := ctx_ptr
	if unsafe { c != 0 } && c.cfg.capture_events {
		// Pop the keyboard mode stack before leaving the current screen.
		print('\x1b[<u')
	}
	print('\x1b[?1003l\x1b[?1006l\x1b[?25h')
	flush_stdout()
	if unsafe { c != 0 } && c.cfg.use_alternate_buffer {
		print('\x1b[?1049l')
	}
	os.flush()
}

///////////////////////////////////////////
// TODO: do multiple sleep/read cycles, rather than one big one
fn (mut ctx Context) termios_loop() {
	frame_time := 1_000_000 / ctx.cfg.frame_rate
	mut init_called := false
	mut sw := time.new_stopwatch(auto_start: false)
	mut sleep_len := 0
	for {
		if !init_called {
			ctx.init()
			init_called = true
		}
		// println('SLEEPING: ${sleep_len}')
		if sleep_len > 0 {
			time.sleep(sleep_len * time.microsecond)
		}
		if !ctx.paused {
			sw.restart()
			if ctx.cfg.event_fn != none {
				ctx.read_terminal_input(C.STDIN_FILENO)
				if ctx.read_buf.len > 0 {
					ctx.parse_events()
				}
			}
			ctx.frame()
			sw.pause()
			e := sw.elapsed().microseconds()
			sleep_len = frame_time - int(e)

			ctx.frame_count++
		}
	}
}

fn write_terminal_frame(fd int, s string) {
	mut offset := 0
	for offset < s.len {
		// Only pass the unwritten suffix of the frame to write.
		n := unsafe { int(C.write(fd, s.str + offset, s.len - offset)) }
		if n > 0 {
			offset += n
			continue
		}
		if n == 0 {
			return
		}
		errno := C.errno
		if errno == C.EINTR {
			continue
		}
		if errno == C.EAGAIN || errno == C.EWOULDBLOCK {
			time.sleep(time.millisecond)
			continue
		}
		return
	}
}

fn (mut ctx Context) read_terminal_input(fd int) {
	remaining := ctx.read_buf.cap - ctx.read_buf.len
	if remaining <= 0 {
		return
	}
	// Read only into the unused part of the input buffer.
	n := unsafe { C.read(fd, &u8(ctx.read_buf.data) + ctx.read_buf.len, remaining) }
	if n > 0 {
		ctx.resize_arr(ctx.read_buf.len + n)
	}
}

fn (mut ctx Context) parse_events() {
	// Stop this from getting stuck in rare cases where something isn't parsed correctly
	mut nr_iters := 0
	for ctx.read_buf.len > 0 {
		nr_iters++
		if nr_iters > 100 {
			ctx.shift(1)
		}
		mut event := &Event(unsafe { nil })
		if ctx.read_buf[0] == 0x1b {
			e, len := escape_sequence(ctx.read_buf.bytestr())
			event = unsafe { e }
			ctx.shift(len)
		} else {
			if ctx.read_all_bytes {
				e, len := multi_char(ctx.read_buf.bytestr())
				event = unsafe { e }
				ctx.shift(len)
			} else {
				event = single_char(ctx.read_buf.bytestr())
				ctx.shift(1)
			}
		}
		if unsafe { event != 0 } {
			ctx.event(event)
			nr_iters = 0
		}
	}
}

// key_code_and_modifiers normalizes Ctrl-letter and Shift-letter key codes.
fn key_code_and_modifiers(ch u8) (KeyCode, Modifiers) {
	match ch {
		// Do not treat tab or enter as Ctrl+i or Ctrl+j.
		1...8, 11...26 { return unsafe { KeyCode(96 | ch) }, .ctrl }
		65...90 { return unsafe { KeyCode(32 | ch) }, .shift }
		else { return unsafe { KeyCode(ch) }, unsafe { Modifiers(0) } }
	}
}

fn single_char(buf string) &Event {
	ch := buf[0]
	code, modifiers := key_code_and_modifiers(ch)
	return &Event{
		typ:       .key_down
		ascii:     ch
		code:      code
		modifiers: modifiers
		utf8:      ch.ascii_str()
	}
}

fn multi_char(buf string) (&Event, int) {
	// Leave the next key or mouse report for escape_sequence.
	esc := buf.index_u8(0x1b)
	text := if esc < 0 { buf } else { buf[..esc] }
	ch := buf[0]
	code, modifiers := key_code_and_modifiers(ch)
	return &Event{
		typ:       .key_down
		ascii:     ch
		code:      code
		modifiers: modifiers
		utf8:      text
	}, text.len
}

// Gets an entire, independent escape sequence from the buffer
// Normally, this just means reading until the first letter, but there are some exceptions...
fn escape_end(buf string) int {
	mut i := 0
	for {
		if i + 1 == buf.len {
			return buf.len
		}

		if buf[i].is_letter() || buf[i] == `~` {
			if buf[i] == `O` && i + 2 <= buf.len {
				n := buf[i + 1]
				if (n >= `A` && n <= `D`) || (n >= `P` && n <= `S`) || n == `F` || n == `H` {
					return i + 2
				}
			}
			return i + 1
			// escape hatch to avoid potential issues/crashes, although ideally this should never eval to true
		} else if buf[i + 1] == 0x1b {
			return i + 1
		}
		i++
	}
	// this point should be unreachable
	assert false
}

@[inline]
fn modifiers_from_report_param(param int) Modifiers {
	flags := if param > 0 { param - 1 } else { 0 }
	mut modifiers := unsafe { Modifiers(0) }
	if flags & 0b001 != 0 {
		modifiers.set(.shift)
	}
	if flags & 0b010 != 0 {
		modifiers.set(.alt)
	}
	if flags & 0b100 != 0 {
		modifiers.set(.ctrl)
	}
	return modifiers
}

@[inline]
fn key_event_type_from_report_param(param int) EventType {
	return match param {
		3 { .key_up }
		else { .key_down }
	}
}

@[inline]
fn parse_key_report_param(param string) (Modifiers, EventType) {
	if param.len == 0 {
		return unsafe { Modifiers(0) }, EventType.key_down
	}
	parts := param.split(':')
	modifiers := modifiers_from_report_param(parts[0].int())
	event_type := if parts.len > 1 {
		key_event_type_from_report_param(parts[1].int())
	} else {
		EventType.key_down
	}
	return modifiers, event_type
}

fn utf8_from_reported_text(param string) string {
	if param.len == 0 {
		return ''
	}
	mut builder := strings.new_builder(param.len)
	for part in param.split(':') {
		codepoint := part.int()
		if codepoint <= 0 || codepoint > 0x10ffff {
			continue
		}
		builder.write_string(utf32_to_str(u32(codepoint)))
	}
	return builder.str()
}

@[inline]
fn event_from_reported_key(codepoint int, raw string, modifiers Modifiers, event_type EventType, text string) &Event {
	mut utf8 := raw
	if text.len > 0 {
		utf8 = text
	}
	mut ascii := u8(0)
	if text.len == 1 {
		ascii = text[0]
	}
	if codepoint <= 0 || codepoint > 0x10ffff {
		return &Event{
			typ:       event_type
			ascii:     ascii
			utf8:      utf8
			modifiers: modifiers
		}
	}
	if codepoint <= 255 {
		ch := u8(codepoint)
		if ch == `\r` {
			return &Event{
				typ:       event_type
				ascii:     ch
				code:      .enter
				utf8:      utf8
				modifiers: modifiers
			}
		}
		base := single_char(ch.ascii_str())
		event_ascii := if ascii != 0 { ascii } else { base.ascii }
		return &Event{
			typ:       event_type
			ascii:     event_ascii
			code:      base.code
			utf8:      utf8
			modifiers: base.modifiers | modifiers
		}
	}
	return &Event{
		typ:       event_type
		ascii:     ascii
		utf8:      utf8
		modifiers: modifiers
	}
}

fn parse_csi_u_key_sequence(single string, buf string) &Event {
	if buf.len < 4 || buf[0] != `[` || buf[buf.len - 1] != `u` {
		return unsafe { nil }
	}
	parts := buf[1..buf.len - 1].split(';')
	if parts.len < 1 || parts.len > 3 {
		return unsafe { nil }
	}
	codepoint := parts[0].split(':')[0].int()
	mut modifiers := unsafe { Modifiers(0) }
	mut event_type := EventType.key_down
	if parts.len > 1 {
		modifiers, event_type = parse_key_report_param(parts[1])
	}
	text := if parts.len > 2 { utf8_from_reported_text(parts[2]) } else { '' }
	return event_from_reported_key(codepoint, single, modifiers, event_type, text)
}

fn parse_modify_other_keys_sequence(single string, buf string) &Event {
	if buf.len < 7 || buf[0] != `[` || buf[buf.len - 1] != `~` {
		return unsafe { nil }
	}
	parts := buf[1..buf.len - 1].split(';')
	if parts.len != 3 || parts[0] != '27' {
		return unsafe { nil }
	}
	return event_from_reported_key(parts[2].int(), single,
		modifiers_from_report_param(parts[1].int()), .key_down, '')
}

@[inline]
fn key_code_from_csi_final(final u8) KeyCode {
	return match final {
		`A` { .up }
		`B` { .down }
		`C` { .right }
		`D` { .left }
		`F` { .end }
		`H` { .home }
		`P` { .f1 }
		`Q` { .f2 }
		`R` { .f3 }
		`S` { .f4 }
		else { .null }
	}
}

@[inline]
fn key_code_from_tilde_param(param string) KeyCode {
	return match param {
		'1', '7' { .home }
		'2' { .insert }
		'3' { .delete }
		'4', '8' { .end }
		'5' { .page_up }
		'6' { .page_down }
		'11' { .f1 }
		'12' { .f2 }
		'13' { .f3 }
		'14' { .f4 }
		'15' { .f5 }
		'17' { .f6 }
		'18' { .f7 }
		'19' { .f8 }
		'20' { .f9 }
		'21' { .f10 }
		'23' { .f11 }
		'24' { .f12 }
		else { .null }
	}
}

fn parse_csi_modified_key_sequence(buf string) (KeyCode, Modifiers, EventType, bool) {
	if buf.len < 5 || buf[0] != `[` {
		return KeyCode.null, unsafe { Modifiers(0) }, EventType.key_down, false
	}
	final := buf[buf.len - 1]
	params := buf[1..buf.len - 1].split(';')
	if params.len != 2 {
		return KeyCode.null, unsafe { Modifiers(0) }, EventType.key_down, false
	}
	modifiers, event_type := parse_key_report_param(params[1])
	if final == `~` {
		code := key_code_from_tilde_param(params[0])
		return code, modifiers, event_type, code != .null
	}
	code := key_code_from_csi_final(final)
	return code, modifiers, event_type, code != .null
}

fn escape_sequence(buf_ string) (&Event, int) {
	end := escape_end(buf_)
	single := buf_[..end] // read until the end of the sequence
	buf := single[1..] // skip the escape character

	if buf.len == 0 {
		return &Event{
			typ:   .key_down
			ascii: 27
			code:  .escape
			utf8:  single
		}, 1
	}

	if buf.len == 1 {
		c := single_char(buf)
		mut modifiers := c.modifiers
		modifiers.set(.alt)
		return &Event{
			typ:       c.typ
			ascii:     c.ascii
			code:      c.code
			utf8:      single
			modifiers: modifiers
		}, 2
	}
	// ----------------
	//   Mouse events
	// ----------------
	// Documentation: https://invisible-island.net/xterm/ctlseqs/ctlseqs.html#h2-Mouse-Tracking
	if buf.len > 2 && buf[1] == `<` {
		split := buf[2..].split(';')
		if split.len < 3 {
			return &Event(unsafe { nil }), 0
		}

		typ, x, y := split[0].int(), split[1].int(), split[2].int()
		lo := typ & 0b00011
		hi := typ & 0b11100

		mut modifiers := unsafe { Modifiers(0) }
		if hi & 4 != 0 {
			modifiers.set(.shift)
		}
		if hi & 8 != 0 {
			modifiers.set(.alt)
		}
		if hi & 16 != 0 {
			modifiers.set(.ctrl)
		}

		match typ {
			0...31 {
				last := buf[buf.len - 1]
				button := if lo < 3 { unsafe { MouseButton(lo + 1) } } else { MouseButton.unknown }
				event := if last == `m` || lo == 3 {
					EventType.mouse_up
				} else {
					EventType.mouse_down
				}

				return &Event{
					typ:       event
					x:         x
					y:         y
					button:    button
					modifiers: modifiers
					utf8:      single
				}, end
			}
			32...63 {
				button, event := if lo < 3 {
					unsafe { MouseButton(lo + 1), EventType.mouse_drag }
				} else {
					MouseButton.unknown, EventType.mouse_move
				}

				return &Event{
					typ:       event
					x:         x
					y:         y
					button:    button
					modifiers: modifiers
					utf8:      single
				}, end
			}
			64...95 {
				direction := match lo {
					0 { Direction.down }
					1 { Direction.up }
					2 { Direction.left }
					else { Direction.right }
				}
				return &Event{
					typ:       .mouse_scroll
					x:         x
					y:         y
					direction: direction
					modifiers: modifiers
					utf8:      single
				}, end
			}
			else {
				return &Event{
					typ:  .unknown
					utf8: single
				}, end
			}
		}
	}
	// ----------------------------
	//   Special key combinations
	// ----------------------------

	e := parse_csi_u_key_sequence(single, buf)
	if unsafe { e != nil } {
		return e, end
	}
	e2 := parse_modify_other_keys_sequence(single, buf)
	if unsafe { e2 != nil } {
		return e2, end
	}

	mut code := KeyCode.null
	mut modifiers := unsafe { Modifiers(0) }
	mut event_type := EventType.key_down
	match buf {
		'[A', 'OA' { code = .up }
		'[B', 'OB' { code = .down }
		'[C', 'OC' { code = .right }
		'[D', 'OD' { code = .left }
		'[5~', '[[5~' { code = .page_up }
		'[6~', '[[6~' { code = .page_down }
		'[F', 'OF', '[4~', '[8~', '[[8~' { code = .end }
		'[H', 'OH', '[1~', '[7~', '[[7~' { code = .home }
		'[2~' { code = .insert }
		'[3~' { code = .delete }
		'OP', '[11~' { code = .f1 }
		'OQ', '[12~' { code = .f2 }
		'OR', '[13~' { code = .f3 }
		'OS', '[14~' { code = .f4 }
		'[15~' { code = .f5 }
		'[17~' { code = .f6 }
		'[18~' { code = .f7 }
		'[19~' { code = .f8 }
		'[20~' { code = .f9 }
		'[21~' { code = .f10 }
		'[23~' { code = .f11 }
		'[24~' { code = .f12 }
		else {}
	}

	if buf == '[Z' {
		code = .tab
		modifiers.set(.shift)
	}

	if code == .null {
		parsed_code, parsed_modifiers, parsed_event_type, ok := parse_csi_modified_key_sequence(buf)
		if ok {
			code = parsed_code
			modifiers = parsed_modifiers
			event_type = parsed_event_type
		}
	}

	return &Event{
		typ:       event_type
		code:      code
		utf8:      single
		modifiers: modifiers
	}, end
}
