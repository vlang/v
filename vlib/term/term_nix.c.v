module term

import os
import term.termios
import time

pub struct C.winsize {
pub:
	ws_row    u16
	ws_col    u16
	ws_xpixel u16
	ws_ypixel u16
}

fn C.ioctl(fd i32, request u64, args ...voidptr) i32

// get_terminal_size returns the terminal width and height, defaulting missing
// dimensions to 80 columns and 25 rows.
pub fn get_terminal_size() (int, int) {
	if os.is_atty(1) <= 0 || os.getenv('TERM') == 'dumb' {
		return default_columns_size, default_rows_size
	}
	w := C.winsize{}
	if unsafe { C.ioctl(1, u64(C.TIOCGWINSZ), &w) } < 0 {
		return default_columns_size, default_rows_size
	}
	return terminal_dimensions(w.ws_col, w.ws_row)
}

fn terminal_dimensions(width u16, height u16) (int, int) {
	cols := if width == 0 { default_columns_size } else { int(width) }
	rows := if height == 0 { default_rows_size } else { int(height) }
	return cols, rows
}

// get_cursor_position returns a Coord containing the current cursor position.
pub fn get_cursor_position() !Coord {
	if os.is_atty(1) <= 0 || os.getenv('TERM') == 'dumb' {
		return Coord{0, 0}
	}

	mut old_state := termios.Termios{}
	if termios.tcgetattr(0, mut old_state) != 0 {
		return os.last_error()
	}
	defer {
		// restore the old terminal state:
		termios.tcsetattr(0, C.TCSANOW, mut old_state)
	}

	mut state := termios.Termios{}
	if termios.tcgetattr(0, mut state) != 0 {
		return os.last_error()
	}

	state.c_lflag &= termios.invert(termios.flag(int(C.ICANON) | int(C.ECHO)))
	termios.tcsetattr(0, C.TCSANOW, mut state)

	print('\e[6n')
	flush_stdout()

	mut x := 0
	mut y := 0
	mut stage := u8(0)

	// ESC [ YYY `;` XXX `R`

	for {
		w := unsafe { C.getchar() }
		if w < 0 {
			return error_with_code('Failed to read from stdin', 888)
		} else if w == `[` || w == `;` {
			stage++
		} else if `0` <= w && w <= `9` {
			match stage {
				// converting string values to int:
				1 { y = y * 10 + int(w - `0`) }
				2 { x = x * 10 + int(w - `0`) }
				else {}
			}
		} else if w == `R` {
			break
		}
	}
	return Coord{x, y}
}

// set_terminal_title change the terminal title (usually that is the containing terminal window title).
pub fn set_terminal_title(title string) bool {
	if os.is_atty(1) <= 0 || os.getenv('TERM') == 'dumb' {
		return false
	}
	print('\033]0;')
	print(title)
	print('\007')
	flush_stdout()
	return true
}

// set_tab_title changes the terminal *tab title*, for terminal emulators like Konsole, that support several tabs.
pub fn set_tab_title(title string) bool {
	if os.is_atty(1) <= 0 || os.getenv('TERM') == 'dumb' {
		return false
	}
	print('\033]30;')
	print(title)
	print('\007')
	flush_stdout()
	return true
}

// clear clears current terminal screen.
pub fn clear() bool {
	if os.is_atty(1) <= 0 || os.getenv('TERM') == 'dumb' {
		return false
	}
	print('\x1b[2J')
	print('\x1b[H')
	flush_stdout()
	return true
}

// supports_sixel returns `true` if the terminal supports Sixel graphics
//
// For more info on the sixel format:
// See https://en.wikipedia.org/wiki/Sixel
// See https://www.digiater.nl/openvms/decus/vax90b1/krypton-nasa/all-about-sixels.text
// For more info on terminal support:
// See https://www.arewesixelyet.com
pub fn supports_sixel() bool {
	if os.is_atty(1) <= 0 || os.getenv('TERM') == 'dumb' {
		return false
	}
	if os.getenv('TERM') == 'yaft' {
		return true
	}

	mut old_state := termios.Termios{}
	if termios.tcgetattr(0, mut old_state) != 0 {
		return false
	}
	defer {
		// restore the old terminal state:
		termios.tcsetattr(0, C.TCSANOW, mut old_state)
	}

	mut state := termios.Termios{}
	if termios.tcgetattr(0, mut state) != 0 {
		return false
	}

	state.c_lflag &= termios.invert(termios.flag(int(C.ICANON) | int(C.ECHO)))
	termios.tcsetattr(0, C.TCSANOW, mut state)

	// Send a "Query Device Code"
	print('\e[c')
	flush_stdout()

	// Terminal answers with a "Report Device Code" in the format `\e[<code>`
	mut buf := []u8{cap: 64} // xterm's output can be long
	for {
		w := unsafe { C.getchar() }
		if w < 0 {
			return false
		} else if w == `c` {
			break
		} else {
			buf << u8(w)
		}
	}
	sa := buf.bytestr().all_after('?').split(';')
	// returns `true` if the digit literal "4" is found in a "slot" in the response, before the ending `c`.
	return '4' in sa
}

// graphics_num_colors returns the number of color registers the terminal
// graphic attribute is set to use. This can be useful to know if the terminal
// is configured to support Sixel graphics.
//
// See "CSI ? Pi ; Pa ; Pv S" from https://invisible-island.net/xterm/ctlseqs/ctlseqs.html
pub fn graphics_num_colors() u16 {
	if os.is_atty(1) <= 0 || os.getenv('TERM') == 'dumb' {
		return 0
	}

	if os.getenv('TERM') == 'yaft' {
		return 256
	}

	mut old_state := termios.Termios{}
	if termios.tcgetattr(0, mut old_state) != 0 {
		return 0
	}
	defer {
		// restore the old terminal state:
		termios.tcsetattr(0, C.TCSANOW, mut old_state)
	}

	mut state := termios.Termios{}
	if termios.tcgetattr(0, mut state) != 0 {
		return 0
	}

	state.c_lflag &= termios.invert(termios.flag(int(C.ICANON) | int(C.ECHO)))
	termios.tcsetattr(0, C.TCSANOW, mut state)

	// Send "CSI ? Pi ; Pa ; Pv S"
	print('\e[?1;1;0S')
	flush_stdout()

	mut buf := []u8{cap: 20}
	for {
		w := unsafe { C.getchar() }
		if w < 0 {
			return 0
		} else if w == `S` {
			break
		} else if w == `;` {
			buf.clear()
		} else {
			buf << u8(w)
		}
	}
	return buf.bytestr().u16()
}

// enable_echo enable/disable echo input characters.
pub fn enable_echo(enable bool) {
	mut state := termios.Termios{}
	termios.tcgetattr(0, mut state)
	if enable {
		state.c_lflag |= C.ECHO
	} else {
		state.c_lflag &= ~C.ECHO
	}
	termios.tcsetattr(0, C.TCSANOW, mut state)
}

// KeyPressedParams contains the optional parameters that you can pass to key_pressed.
@[params]
pub struct KeyPressedParams {
pub mut:
	blocking bool // whether to wait for a pressed key
	echo     bool // whether to output the pressed key to stdout
}

// key_pressed gives back a single character, read from the standard input.
// It returns -1 on error or no character in non-blocking mode. UTF-8 bytes and
// terminal escape sequences are packed with the first byte in the low bits.
pub fn key_pressed(params KeyPressedParams) i64 {
	mut state := termios.Termios{}
	if termios.tcgetattr(0, mut state) != 0 {
		return -1
	}
	mut old_state := state
	defer {
		// restore the old terminal state:
		termios.tcsetattr(0, C.TCSANOW, mut old_state)
	}

	// disable line by line input
	state.c_lflag &= ~C.ICANON

	if params.echo {
		state.c_lflag |= C.ECHO
	} else {
		state.c_lflag &= ~C.ECHO
	}
	termios.tcsetattr(0, C.TCSANOW, mut state)

	for {
		if os.fd_is_pending(0) {
			return read_key_bytes(0)
		}
		if !params.blocking {
			// in non-blocking mode, we need to return immediately
			return -1
		}
		time.sleep(1 * time.millisecond)
	}

	return -1
}

fn read_key_bytes(fd int) i64 {
	mut first := u8(0)
	n := C.read(fd, &first, 1)
	if n <= 0 { return n }
	mut result := i64(first)
	mut limit := if first == 0x1b { 8 } else { utf8_char_len(first) }
	for i := 1; i < limit; i++ {
		if !os.fd_is_pending(fd) { break }
		mut ch := u8(0)
		if C.read(fd, &ch, 1) != 1 { break }
		result |= i64(ch) << (i * 8)
		if first == 0x1b {
			// CSI and SS3 introduce a sequence with a final byte.
			if i == 1 {
				if ch !in [`[`, `O`] {
					// Alt prefixes a single character, possibly multibyte.
					limit = 1 + utf8_char_len(ch)
				}
			} else if ch >= 0x40 && ch <= 0x7e {
				break
			}
		}
	}
	return result
}
