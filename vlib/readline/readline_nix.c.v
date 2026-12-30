// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
//
// Serves as more advanced input method
// based on the work of https://github.com/AmokHuginnsson/replxx
//
module readline

import term.termios
import term
import encoding.utf8.east_asian

#include <signal.h>

// Action defines what actions to be executed.
enum Action {
	eof
	interrupt
	nothing
	insert_character
	commit_line
	delete_left
	delete_right
	delete_word_left
	delete_line
	move_cursor_left
	move_cursor_right
	move_cursor_start
	move_cursor_end
	move_cursor_word_left
	move_cursor_word_right
	history_previous
	history_next
	overwrite
	clear_screen
	suspend
	completion
}

// enable_raw_mode enables the raw mode of the terminal.
// In raw mode all key presses are directly sent to the program and no interpretation is done.
// Please note that `enable_raw_mode` clears the `ISIG` flag, so CTRL + C does
// not deliver the `SIGINT` signal to the process.
// For a method that does not clear `ISIG`, please see `enable_raw_mode_nosig`.
pub fn (mut r Readline) enable_raw_mode() {
	if termios.tcgetattr(0, mut r.orig_termios) != 0 {
		r.is_tty = false
		r.is_raw = false
		return
	}
	mut raw := r.orig_termios
	// println('> r.orig_termios: ${r.orig_termios}')
	// println('>            raw: ${raw}')
	raw.c_iflag &=
		termios.invert(termios.flag(int(C.BRKINT) | int(C.ICRNL) | int(C.INPCK) | int(C.ISTRIP) | int(C.IXON)))
	raw.c_cflag |= termios.flag(C.CS8)
	raw.c_lflag &=
		termios.invert(termios.flag(int(C.ECHO) | int(C.ICANON) | int(C.IEXTEN) | int(C.ISIG)))
	raw.c_cc[C.VMIN] = u8(1)
	raw.c_cc[C.VTIME] = u8(0)
	termios.tcsetattr(0, C.TCSADRAIN, mut raw)
	// println('>   after    raw: ${raw}')
	r.is_raw = true
	r.is_tty = true
}

// enable_raw_mode_nosig enables the raw mode of the terminal.
// In raw mode all key presses are directly sent to the program and no interpretation is done.
// Please note that `enable_raw_mode_nosig` keeps the `ISIG` flag, so CTRL + C
// delivers the `SIGINT` signal as opposed to `enable_raw_mode`.
pub fn (mut r Readline) enable_raw_mode_nosig() {
	if termios.tcgetattr(0, mut r.orig_termios) != 0 {
		r.is_tty = false
		r.is_raw = false
		return
	}
	mut raw := r.orig_termios
	raw.c_iflag &=
		termios.invert(termios.flag(int(C.BRKINT) | int(C.ICRNL) | int(C.INPCK) | int(C.ISTRIP) | int(C.IXON)))
	raw.c_cflag |= termios.flag(C.CS8)
	raw.c_lflag &= termios.invert(termios.flag(int(C.ECHO) | int(C.ICANON) | int(C.IEXTEN)))
	raw.c_cc[C.VMIN] = u8(1)
	raw.c_cc[C.VTIME] = u8(0)
	termios.tcsetattr(0, C.TCSADRAIN, mut raw)
	r.is_raw = true
	r.is_tty = true
}

// disable_raw_mode disables the raw mode of the terminal.
// For a description of raw mode please see the `enable_raw_mode` method.
pub fn (mut r Readline) disable_raw_mode() {
	if r.is_raw {
		termios.tcsetattr(0, C.TCSADRAIN, mut r.orig_termios)
		r.is_raw = false
	}
}

// read_char reads a single character.
pub fn (r Readline) read_char() !int {
	return int(term.utf8_getchar() or { return error('failed to read character') })
}

// read_line_utf8 blocks execution in a loop and awaits user input
// characters from a terminal until `EOF`, `Ctrl+C` or `Enter` is encountered
// in the input stream.
// read_line_utf8 returns the complete UTF-8 input line as an UTF-32 encoded `[]rune` or
// an error if the line is empty or Ctrl+C interrupts input.
// The `prompt` `string` is output as a prefix text for the input capturing.
// read_line_utf8 is the main method of the `readline` module and `Readline` struct.
pub fn (mut r Readline) read_line_utf8(prompt string) ![]rune {
	r.current = []rune{}
	r.cursor = 0
	r.cursor_row_offset = 0
	r.prompt = prompt
	r.search_index = 0
	r.prompt_offset = get_prompt_offset(prompt)
	if r.previous_lines.len <= 1 {
		r.previous_lines << []rune{}
		r.previous_lines << []rune{}
	} else {
		r.previous_lines[0] = []rune{}
	}
	if !r.is_raw {
		r.enable_raw_mode()
	}
	print(r.prompt)
	mut action := Action.nothing
	for {
		flush_stdout()
		c := r.read_char() or {
			r.disable_raw_mode()
			return err
		}
		action = r.analyse(c)
		if r.execute(action, c) {
			break
		}
	}
	r.previous_lines[0] = []rune{}
	r.search_index = 0
	r.disable_raw_mode()
	if action == .interrupt {
		return error('interrupted')
	}
	if r.current.len == 0 {
		return error('empty line')
	}
	r.current = strip_line_ending(r.current)
	return r.current
}

// read_line does the same as `read_line_utf8` but returns user input as a `string`.
// (As opposed to `[]rune` returned by `read_line_utf8`).
pub fn (mut r Readline) read_line(prompt string) !string {
	s := r.read_line_utf8(prompt)!
	return s.string()
}

// read_line_utf8 blocks execution in a loop and awaits user input
// characters from a terminal until `EOF`, `Ctrl+C` or `Enter` is encountered
// in the input stream.
// read_line_utf8 returns the complete UTF-8 input line as an UTF-32 encoded `[]rune` or
// an error if the line is empty or Ctrl+C interrupts input.
// The `prompt` `string` is output as a prefix text for the input capturing.
// read_line_utf8 is the main method of the `readline` module and `Readline` struct.
// NOTE that this version of `read_line_utf8` is a standalone function without
// persistent functionalities (e.g. history).
pub fn read_line_utf8(prompt string) ![]rune {
	mut r := Readline{}
	s := r.read_line_utf8(prompt)!
	return s
}

// read_line does the same as `read_line_utf8` but returns user input as a `string`.
// (As opposed to `[]rune` as returned by `read_line_utf8`).
// NOTE that this version of `read_line` is a standalone function without
// persistent functionalities (e.g. history).
pub fn read_line(prompt string) !string {
	mut r := Readline{}
	s := r.read_line(prompt)!
	return s
}

// analyse returns an `Action` based on the type of input byte given in `c`.
fn (mut r Readline) analyse(c int) Action {
	if c > 255 {
		return Action.insert_character
	}
	match u8(c) {
		`\0`, 0x4 {
			return .eof
		} // NUL, End of Transmission
		0x3 {
			return .interrupt
		} // Ctrl+C
		`\n`, `\r` {
			return .commit_line
		}
		`\t` {
			return .completion
		}
		`\f` {
			return .clear_screen
		} // CTRL + L
		`\b`, 127 {
			return .delete_left
		} // BS, DEL
		27 {
			return r.analyse_control()
		} // ESC
		21 {
			return .delete_line
		} // CTRL + U
		23 {
			return .delete_word_left
		} // CTRL + W
		1 {
			return .move_cursor_start
		} // ^A
		5 {
			return .move_cursor_end
		} // ^E
		26 {
			return .suspend
		} // CTRL + Z, SUB
		else {
			if c >= ` ` {
				return Action.insert_character
			}
			return Action.nothing
		}
	}
}

// analyse_control returns an `Action` for the escape sequence after an ESC.
// The whole sequence is read, so the rest of a sequence that isn't known
// (such as shift with an arrow) isn't inserted as characters.
fn (mut r Readline) analyse_control() Action {
	mut seq := []u8{}
	for {
		c := r.read_char() or { return .nothing }
		if c < 32 && c != 27 {
			return r.analyse(c)
		}
		if c > 0x7f {
			return .nothing
		}
		seq << u8(c)
		if escape_sequence_complete(seq) {
			break
		}
	}
	return escape_sequence_action(seq.bytestr())
}

// escape_sequence_complete returns true when `seq` (the bytes after an ESC) is
// a whole escape sequence: a CSI sequence (`[`) ends with a byte from `@` to
// `~`, an SS3 sequence (`O`) has one more byte, an ESC is a prefix for the
// sequence after it (alt or option with an arrow in some terminals), and
// anything else is one byte (alt with a key).
fn escape_sequence_complete(seq []u8) bool {
	// Only one extra ESC prefixes an arrow. Stop malformed input without
	// recursively re-reading prefixes or buffering an unbounded CSI sequence.
	if seq.len >= 32 {
		return true
	}
	start := if seq.len > 0 && seq[0] == 27 { 1 } else { 0 }
	if seq.len <= start {
		return false
	}
	return match seq[start] {
		`[` { seq.len > start + 1 && (seq.last() < 0x20 || seq.last() >= 0x40) }
		`O` { seq.len == start + 2 }
		else { true }
	}
}

// escape_sequence_action returns the `Action` for an escape sequence `seq` (the
// bytes after an ESC). Terminals send different sequences for the same keys:
// - Home and End are `[H` and `[F`, `OH` and `OF`, `[1~` and `[4~`, or `[7~`
//   and `[8~`. The arrows can also be `OA` to `OD`.
// - Ctrl with left or right (`[1;5D` and `[1;5C`) moves by word, and so does
//   alt or option with left or right, which is `[1;3D` and `[1;3C`, `b` and `f`
//   (like emacs, and the default of the macOS Terminal), or an ESC before
//   `[D` and `[C`.
fn escape_sequence_action(seq string) Action {
	return match seq {
		'[A', 'OA' { .history_previous }
		'[B', 'OB' { .history_next }
		'[C', 'OC' { .move_cursor_right }
		'[D', 'OD' { .move_cursor_left }
		'[H', 'OH', '[1~', '[7~' { .move_cursor_start }
		'[F', 'OF', '[4~', '[8~' { .move_cursor_end }
		'[3~' { .delete_right }
		'[2~' { .overwrite }
		'[1;5C', '[1;3C', 'f', '\x1b[C' { .move_cursor_word_right }
		'[1;5D', '[1;3D', 'b', '\x1b[D' { .move_cursor_word_left }
		else { .nothing }
	}
}

// execute executes the corresponding methods on `Readline` based on `a Action` and `c int` arguments.
fn (mut r Readline) execute(a Action, c int) bool {
	// Only consecutive Tabs share a prefix and candidate offset.
	if a != .completion {
		r.completion_clear()
	}
	match a {
		.eof { return r.eof() }
		.interrupt { return r.interrupt() }
		.insert_character { r.insert_character(c) }
		.commit_line { return r.commit_line() }
		.delete_left { r.delete_character() }
		.delete_right { r.suppr_character() }
		.delete_line { r.delete_line() }
		.delete_word_left { r.delete_word_left() }
		.move_cursor_left { r.move_cursor_left() }
		.move_cursor_right { r.move_cursor_right() }
		.move_cursor_start { r.move_cursor_start() }
		.move_cursor_end { r.move_cursor_end() }
		.move_cursor_word_left { r.move_cursor_word_left() }
		.move_cursor_word_right { r.move_cursor_word_right() }
		.history_previous { r.history_previous() }
		.history_next { r.history_next() }
		.overwrite { r.switch_overwrite() }
		.clear_screen { r.clear_screen() }
		.suspend { r.suspend() }
		.completion { r.completion() }
		else {}
	}

	return false
}

// get_screen_columns returns the number of columns (`width`) in the terminal.
fn get_screen_columns() int {
	ws := Winsize{}
	cols := if unsafe { C.ioctl(1, C.TIOCGWINSZ, &ws) } == -1 { 80 } else { int(ws.ws_col) }
	return if cols > 0 { cols } else { 80 }
}

// shift_cursor warps the cursor to `xpos` with `yoffset`.
fn shift_cursor(xpos int, yoffset int) {
	if yoffset != 0 {
		if yoffset > 0 {
			term.cursor_down(yoffset)
		} else {
			term.cursor_up(-yoffset)
		}
	}
	// Absolute X position
	print('\x1b[${xpos + 1}G')
}

// calculate_screen_position returns a position `[x, y]int` based on various terminal attributes.
fn calculate_screen_position(x_in int, y_in int, width int, char_count int, inp []int) []int {
	screen_columns := if width > 0 { width } else { 80 }
	mut out := inp.clone()
	mut x := x_in
	mut y := y_in
	out[0] = x
	out[1] = y
	for chars_remaining := char_count; chars_remaining > 0; {
		chars_this_row := if (x + chars_remaining) < screen_columns {
			chars_remaining
		} else {
			screen_columns - x
		}
		out[0] = x + chars_this_row
		out[1] = y
		chars_remaining -= chars_this_row
		x = 0
		y++
	}
	if out[0] == screen_columns {
		out[0] = 0
		out[1]++
	}
	return out
}

// get_prompt_offset computes the length of the `prompt` `string` argument.
fn get_prompt_offset(prompt string) int {
	mut len := 0
	for i := 0; i < prompt.len; i++ {
		if prompt[i] == `\e` {
			for ; i < prompt.len && prompt[i] != `m`; i++ {
			}
		} else {
			len = len + 1
		}
	}
	return prompt.len - len
}

// prompt_width is the number of columns that a line of the prompt takes on the
// screen. ANSI escape codes, such as the codes that color the prompt, take no
// columns.
fn prompt_width(prompt_line string) int {
	return east_asian.display_width(term.strip_ansi(prompt_line), 1)
}

// refresh_line redraws the current line, including the prompt.
fn (mut r Readline) refresh_line() {
	mut end_of_input := [0, 0]
	last_prompt_line := if r.prompt.contains('\n') {
		r.prompt.all_after_last('\n')
	} else {
		r.prompt
	}
	last_prompt_width := prompt_width(last_prompt_line)
	current_width := east_asian.display_width(r.current.string(), 1)
	cursor_prefix_width := east_asian.display_width(r.current[..r.cursor].string(), 1)

	end_of_input = calculate_screen_position(last_prompt_width, 0, get_screen_columns(),
		current_width, end_of_input)
	end_of_input[1] += r.current.filter(it == `\n`).len
	mut cursor_pos := [0, 0]
	cursor_pos = calculate_screen_position(last_prompt_width, 0, get_screen_columns(),
		cursor_prefix_width, cursor_pos)
	shift_cursor(0, -r.cursor_row_offset)
	term.erase_toend()
	print(last_prompt_line)
	print(r.display_text())
	if end_of_input[0] == 0 && end_of_input[1] > 0 {
		print('\n')
	}
	shift_cursor(cursor_pos[0], -(end_of_input[1] - cursor_pos[1]))
	r.cursor_row_offset = cursor_pos[1]
}

// display_text is the line being edited as it's printed: the text itself, or
// what highlight_callback returns for it.
fn (r Readline) display_text() string {
	text := r.current.string()
	if r.highlight_callback == unsafe { nil } {
		return text
	}
	return r.highlight_callback(text)
}

// interrupt discards the unfinished line without recording it in history.
fn (mut r Readline) interrupt() bool {
	r.current = []rune{}
	r.cursor = 0
	if r.is_tty {
		r.refresh_line()
		println('')
	}
	return true
}

// eof ends the line *without* a newline.
fn (mut r Readline) eof() bool {
	r.previous_lines.insert(1, r.current)
	r.cursor = r.current.len
	if r.is_tty {
		r.refresh_line()
	}
	return true
}

// insert_character inserts the character `c` at current cursor position.
fn (mut r Readline) insert_character(c int) {
	if !r.overwrite || r.cursor == r.current.len {
		r.current.insert(r.cursor, c)
	} else {
		r.current[r.cursor] = rune(c)
	}
	r.cursor++
	// Refresh the line to add the new character
	if r.is_tty {
		r.refresh_line()
	}
}

// Removes the character behind cursor.
fn (mut r Readline) delete_character() {
	if r.cursor <= 0 {
		return
	}
	r.cursor--
	r.current.delete(r.cursor)
	r.refresh_line()
}

fn (mut r Readline) delete_word_left() {
	if r.cursor == 0 || r.current.len == 0 {
		return
	}

	orig_cursor := r.cursor
	for r.cursor > 0 && r.current[r.cursor - 1] == ` ` {
		r.cursor--
	}
	for r.cursor > 0 && r.current[r.cursor - 1] != ` ` {
		r.cursor--
	}
	r.current.delete_many(r.cursor, orig_cursor - r.cursor)
	r.refresh_line()
}

fn (mut r Readline) delete_line() {
	r.current = []
	r.cursor = 0
	r.refresh_line()
}

// suppr_character removes (suppresses) the character in front of the cursor.
fn (mut r Readline) suppr_character() {
	if r.cursor >= r.current.len {
		return
	}
	r.current.delete(r.cursor)
	r.refresh_line()
}

// commit_line adds a line break and then stops the main loop.
fn (mut r Readline) commit_line() bool {
	r.previous_lines.insert(1, r.current)
	r.current << `\n`
	r.cursor = r.current.len
	if r.is_tty {
		r.refresh_line()
		println('')
	}
	return true
}

// move_cursor_left moves the cursor relative one cell to the left.
fn (mut r Readline) move_cursor_left() {
	if r.cursor > 0 {
		r.cursor--
		r.refresh_line()
	}
}

// move_cursor_right moves the cursor relative one cell to the right.
fn (mut r Readline) move_cursor_right() {
	if r.cursor < r.current.len {
		r.cursor++
		r.refresh_line()
	}
}

// move_cursor_start moves the cursor to the beginning of the current line.
fn (mut r Readline) move_cursor_start() {
	r.cursor = 0
	r.refresh_line()
}

// move_cursor_end moves the cursor to the end of the current line.
fn (mut r Readline) move_cursor_end() {
	r.cursor = r.current.len
	r.refresh_line()
}

// is_break_character returns true if the character is considered as a word-breaking character.
fn (r Readline) is_break_character(c string) bool {
	break_characters := ' \t\v\f\a\b\r\n`~!@#$%^&*()-=+[{]}\\|;:\'",<.>/?'
	return break_characters.contains(c)
}

// move_cursor_word_left moves the cursor relative one word length worth to the left.
fn (mut r Readline) move_cursor_word_left() {
	if r.cursor > 0 {
		for ; r.cursor > 0 && r.is_break_character(r.current[r.cursor - 1].str()); r.cursor-- {
		}
		for ; r.cursor > 0 && !r.is_break_character(r.current[r.cursor - 1].str()); r.cursor-- {
		}
		r.refresh_line()
	}
}

// move_cursor_word_right moves the cursor relative one word length worth to the right.
fn (mut r Readline) move_cursor_word_right() {
	if r.cursor < r.current.len {
		for ; r.cursor < r.current.len && r.is_break_character(r.current[r.cursor].str()); r.cursor++ {
		}
		for ; r.cursor < r.current.len && !r.is_break_character(r.current[r.cursor].str()); r.cursor++ {
		}
		r.refresh_line()
	}
}

// switch_overwrite toggles Readline `overwrite` mode on/off.
fn (mut r Readline) switch_overwrite() {
	r.overwrite = !r.overwrite
}

// clear_screen clears the current terminal window contents and positions the cursor at top left.
fn (mut r Readline) clear_screen() {
	term.set_cursor_position(x: 1, y: 1)
	term.erase_clear()
	r.refresh_line()
}

// history_previous sets current line to the content of the previous line in the history buffer.
fn (mut r Readline) history_previous() {
	if r.search_index + 2 >= r.previous_lines.len {
		return
	}
	if r.search_index == 0 {
		r.previous_lines[0] = r.current
	}
	r.search_index++
	prev_line := r.previous_lines[r.search_index]
	if r.skip_empty && prev_line == [] {
		r.history_previous()
	} else {
		r.current = prev_line.clone()
		r.cursor = r.current.len
		r.refresh_line()
	}
}

// history_next sets current line to the content of the next line in the history buffer.
fn (mut r Readline) history_next() {
	if r.search_index <= 0 {
		return
	}
	r.search_index--
	r.current = r.previous_lines[r.search_index].clone()
	r.cursor = r.current.len
	r.refresh_line()
}

// completion implements the tab completion feature
fn (mut r Readline) completion() {
	// check if completion is used
	if r.completion_list.len == 0 && r.completion_callback == unsafe { nil } {
		return
	}
	// use last prefix for completion or current input
	prefix := if r.last_prefix_completion.len > 0 { r.last_prefix_completion } else { r.current }
	if prefix.len == 0 {
		return
	}
	// filtering by prefix
	opts := if r.completion_list.len > 0 {
		sprefix := prefix.string()
		r.completion_list.filter(it.starts_with(sprefix))
	} else if r.completion_callback != unsafe { nil } {
		r.completion_callback(prefix.string())
	} else {
		[]string{}
	}
	if opts.len == 0 {
		r.completion_clear()
		return
	}

	// moving for next possible completion match using saved prefix
	if r.last_prefix_completion.len != 0 {
		if opts.len > r.last_completion_offset + 1 {
			r.last_completion_offset += 1
		} else {
			// reset for initial option in completion list
			r.last_completion_offset = 0
		}
	} else {
		// save current prefix before tab'ing
		r.last_prefix_completion = r.current
	}

	// set the text to the current completion match in the completion list
	r.current = opts[r.last_completion_offset].runes()
	r.cursor = r.current.len
	r.refresh_line()
}

// completion_clear resets the completion state
fn (mut r Readline) completion_clear() {
	r.last_prefix_completion.clear()
	r.last_completion_offset = 0
}

// suspend stops the program and the other processes in its process group, like
// a terminal does for Ctrl+Z when it is not in raw mode.
fn (mut r Readline) suspend() {
	r.disable_raw_mode()
	// The parent can be `v` (in the same group) or the shell (in another one),
	// so it must not be stopped by its process id.
	C.kill(0, C.SIGTSTP)
	r.enable_raw_mode()
	r.refresh_line()
	if r.is_tty {
		r.refresh_line()
	}
}
