@[has_globals]
module term

import os
import strings.textscanner

const default_columns_size = 80
const default_rows_size = 25

// Coord - used by term.get_cursor_position and term.set_cursor_position.
pub struct Coord {
pub mut:
	x int
	y int
}

__global can_show_color_on_stdout_cache = 0
__global can_show_color_on_stderr_cache = 0

// can_show_color_on_stdout returns true, if colors are allowed in stdout.
// It returns false otherwise, including when `NO_COLOR` is set and not empty,
// unless `VCOLORS=always` is set.
pub fn can_show_color_on_stdout() bool {
	match can_show_color_on_stdout_cache {
		1 { return true }
		-1 { return false }
		else {}
	}

	status := supports_escape_sequences(1) && !no_color_requested()
	can_show_color_on_stdout_cache = if status { 1 } else { -1 }
	return status
}

// can_show_color_on_stderr returns true, if colors are allowed in stderr.
// It returns false otherwise, including when `NO_COLOR` is set and not empty,
// unless `VCOLORS=always` is set.
pub fn can_show_color_on_stderr() bool {
	match can_show_color_on_stderr_cache {
		1 { return true }
		-1 { return false }
		else {}
	}

	status := supports_escape_sequences(2) && !no_color_requested()
	can_show_color_on_stderr_cache = if status { 1 } else { -1 }
	return status
}

// failed returns a bold white on red version of the string `s`.
// If colors are not allowed, returns the string `s`
pub fn failed(s string) string {
	if can_show_color_on_stdout() {
		return bg_red(bold(white(s)))
	}
	return s
}

// ok_message returns a colored string with green color.
// If colors are not allowed, returns a given string.
pub fn ok_message(s string) string {
	if can_show_color_on_stdout() {
		return green('${s}')
	}
	return s
}

// fail_message returns a colored string with red color.
// If colors are not allowed, returns a given string.
pub fn fail_message(s string) string {
	return failed('${s}')
}

// warn_message returns a colored string with yellow color.
// If colors are not allowed, returns a given string.
pub fn warn_message(s string) string {
	if can_show_color_on_stdout() {
		return bright_yellow('${s}')
	}
	return s
}

// colorize returns a colored string by running the specified `cfn` over the message `s`, but only if colored stdout is supported by the terminal.
// Example: term.colorize(term.yellow, 'the message')
pub fn colorize(cfn fn (string) string, s string) string {
	if can_show_color_on_stdout() {
		return cfn(s)
	}
	return s
}

// ecolorize returns a colored string by running the specified `cfn` over the message `s`, but only if colored stderr is supported by the terminal.
// Example: term.ecolorize(term.bright_red, 'the message')
pub fn ecolorize(cfn fn (string) string, s string) string {
	if can_show_color_on_stderr() {
		return cfn(s)
	}
	return s
}

// strip_ansi removes ANSI sequences, including CSI parameters and character set selections.
pub fn strip_ansi(text string) string {
	// This is a port of https://github.com/kilobyte/colorized-logs/blob/master/ansi2txt.c
	// \e, [, 1, m, a, b, c, \e, [, 2, 2, m => abc
	mut input := textscanner.new(text)
	mut output := []u8{cap: text.len}
	mut ch := 0
	for ch != -1 {
		ch = input.next()
		if ch == 27 {
			ch = input.next()
			if ch == `[` {
				for {
					ch = input.next()
					if ch >= 0x20 && ch <= 0x3f {
						continue
					}
					break
				}
			} else if ch == `]` {
				for {
					ch = input.next()
					if ch == -1 || ch == 7 {
						break
					}
					if ch == 27 {
						ch = input.next()
						break
					}
				}
			} else {
				// Character set selections may contain multiple intermediate bytes.
				for ch >= 0x20 && ch <= 0x2f {
					ch = input.next()
				}
			}
		} else if ch != -1 {
			output << u8(ch)
		}
	}
	return output.bytestr()
}

// fit_columns clips a title or partial divider at a grapheme boundary.
// Keep complete ANSI sequences, including resets after the visible prefix.
fn fit_columns(text string, cols int) (string, int) {
	plain := printable_text(text)
	width := utf8_str_visible_length(plain)
	if width <= cols {
		return text, width
	}
	mut used := 0
	mut end := 0
	for cluster in plain.graphemes() {
		size := utf8_str_visible_length(cluster)
		if used + size > cols {
			break
		}
		used += size
		end += cluster.len
	}
	if plain.len == text.len {
		return text[..end], used
	}
	mut out := []u8{cap: end}
	mut i := 0
	for i < text.len {
		if text[i] == 0x1b {
			next := skip_ansi(text, i)
			out << text[i..next].bytes()
			i = next
		} else {
			if end > 0 {
				out << text[i]
				end--
			}
			i++
		}
	}
	return out.bytestr(), used
}

fn divider_columns(divider string, cols int) string {
	width := printable_len(divider)
	if width == 0 {
		return ' '.repeat(cols)
	}
	full := divider.repeat(cols / width)
	rest := cols % width
	if rest == 0 {
		return full
	}
	tail, used := fit_columns(divider, rest)
	return full + tail + ' '.repeat(rest - used)
}

// h_divider fills the terminal width with a repeating divider or spaces.
pub fn h_divider(divider string) string {
	cols, _ := get_terminal_size()
	return divider_columns(divider, cols)
}

// header_left returns a horizontal divider with the title near the left edge.
pub fn header_left(text string, divider string) string {
	cols, _ := get_terminal_size()
	return header_columns(text, divider, cols, true)
}

// header returns a horizontal divider with the title centered by display width.
pub fn header(text string, divider string) string {
	cols, _ := get_terminal_size()
	return header_columns(text, divider, cols, false)
}

fn header_columns(text string, divider string, cols int, left bool) string {
	if text.len == 0 && !left {
		return divider_columns(divider, cols)
	}
	if cols < 5 {
		title, used := fit_columns(text, cols)
		return title + ' '.repeat(cols - used)
	}
	prefix := if left { int_min(4, cols - 4) } else { 1 }
	title, used := fit_columns(text, cols - prefix - 3)
	spare := cols - used - 2
	start := if left { prefix } else { spare / 2 }
	return divider_columns(divider, start) + ' ' + title + ' ' + divider_columns(divider, spare - start)
}

// no_color_requested reports whether the `NO_COLOR` environment variable asks for output
// without color (see https://no-color.org). An explicit `VCOLORS=always` still wins.
@[manualfree]
fn no_color_requested() bool {
	no_color := os.getenv('NO_COLOR')
	vcolors_override := os.getenv('VCOLORS')
	defer {
		// Both environment strings are owned locals and do not escape.
		unsafe {
			no_color.free()
			vcolors_override.free()
		}
	}
	return no_color != '' && vcolors_override != 'always'
}

// supports_escape_sequences returns true, if `fd` can show ANSI escape sequences.
// It follows `VCOLORS=always|never` and `TERM=dumb`, but not `NO_COLOR`, which is only about
// color. Use `can_show_color_on_stdout`/`can_show_color_on_stderr` to decide about colors.
@[manualfree]
pub fn supports_escape_sequences(fd int) bool {
	vcolors_override := os.getenv('VCOLORS')
	defer {
		unsafe { vcolors_override.free() }
	}
	if vcolors_override == 'always' {
		return true
	}
	if vcolors_override == 'never' {
		return false
	}
	env_term := os.getenv('TERM')
	defer {
		unsafe { env_term.free() }
	}
	if env_term == 'dumb' {
		return false
	}
	$if windows {
		env_conemu := os.getenv('ConEmuANSI')
		defer {
			unsafe { env_conemu.free() }
		}
		if env_conemu == 'ON' {
			return true
		}
		// 4 is enable_virtual_terminal_processing
		return (os.is_atty(fd) & 0x0004) > 0
	} $else {
		return os.is_atty(fd) > 0
	}
}
