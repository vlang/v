module term

fn test_h_divider_spans_the_terminal_width() {
	cols, _ := get_terminal_size()
	assert h_divider('-').len == cols
	assert h_divider('').len == cols
	assert h_divider('abc').len == cols
	assert h_divider('=_').len == cols
}

fn test_h_divider_of_a_single_character_divider_repeats_that_character() {
	line := h_divider('-')
	assert line == '-'.repeat(line.len)
}

fn test_h_divider_of_an_empty_divider_is_spaces() {
	cols, _ := get_terminal_size()
	assert h_divider('') == ' '.repeat(cols)
}

fn test_h_divider_of_a_multi_character_divider_repeats_the_whole_unit() {
	cols, _ := get_terminal_size()
	if cols < 6 {
		return
	}
	line := h_divider('abc')
	assert line.contains('abcabc')
	assert line[..cols - cols % 3] == 'abc'.repeat(cols / 3)
}

fn test_header_of_an_empty_text_is_the_divider_line() {
	assert header('', '-') == h_divider('-')
	assert header('', '') == h_divider('')
}

fn test_header_centres_the_text_between_divider_characters() {
	cols, _ := get_terminal_size()
	line := header('TEXT', '=')
	assert line.len == cols
	start := line.index(' TEXT ') or {
		assert false, 'header does not centre TEXT: ${line}'
		return
	}
	assert line[..start].trim('=') == ''
	assert line[start + 6..].trim('=') == ''
}

fn test_header_truncates_a_text_that_is_wider_than_the_terminal() {
	cols, _ := get_terminal_size()
	long_text := '0123456789'.repeat(20)
	line := header(long_text, '-')
	assert line.len == cols
	assert !line.contains(long_text)
}

fn test_header_left_puts_a_four_character_divider_before_the_text() {
	cols, _ := get_terminal_size()
	line := header_left('TITLE', '=')
	assert line.len == cols
	assert line.starts_with('==== TITLE ')
	assert line[4] == ` `
	assert line.ends_with('=')
	assert line.trim('=') == ' TITLE '
}

fn test_header_left_of_an_empty_divider_uses_spaces() {
	cols, _ := get_terminal_size()
	line := header_left('TITLE', '')
	assert line.len == cols
	assert line.starts_with('     TITLE ')
	assert line.trim(' ') == 'TITLE'
}

fn test_header_left_measures_the_plain_text_but_prints_the_marked_up_one() {
	plain := header_left('TITLE', '=')
	marked := header_left(bold('TITLE'), '=')
	// the escape codes are not part of the width calculation
	assert marked.len == plain.len + 9
	assert marked.contains(bold('TITLE'))
}

fn test_strip_ansi_removes_a_csi_sequence_ending_in_a_final_byte() {
	assert strip_ansi('\x1b[2Jabc') == 'abc'
	assert strip_ansi('\x1b[?25labc') == 'abc'
	assert strip_ansi('\x1b[1;1Hxy') == 'xy'
	assert strip_ansi('a\x1b[0mb\x1b[0mc') == 'abc'
}

fn test_strip_ansi_removes_an_osc_sequence() {
	assert strip_ansi('\x1b]0;title\x07abc') == 'abc'
	assert strip_ansi('\x1b]0;title\x1b\\abc') == 'abc'
}

fn test_strip_ansi_removes_a_charset_selection_prefix() {
	assert strip_ansi('\x1bMabc') == 'abc'
	assert strip_ansi('\x1b%Gabc') == 'abc'
}

fn test_strip_ansi_leaves_an_unterminated_osc_nothing_to_emit() {
	// the rest of the string is part of the sequence, since it is never ended
	assert strip_ansi('\x1b]0;12abc') == ''
}

// NOTE: `\x1b(B` is a complete charset selection escape, but strip_ansi only
// consumes the ESC and the `(`, so the following byte survives. printable_len
// skips all three bytes, so the two disagree on this input.
fn test_strip_ansi_keeps_the_byte_after_an_unrecognised_escape() {
	assert strip_ansi('\x1b(Babc') == 'Babc'
	assert strip_ansi('\x1bXabc') == 'abc'
}

fn test_strip_ansi_leaves_plain_text_alone() {
	assert strip_ansi('') == ''
	assert strip_ansi('plain text') == 'plain text'
	assert strip_ansi('a\x1b') == 'a'
	assert strip_ansi('abc\x1b[') == 'abc'
	assert strip_ansi('\x1b[') == ''
}

fn test_strip_ansi_removes_the_codes_of_every_colour_helper() {
	messages := [red('x'), bg_blue('x'), bold(italic('x')), underline('x'),
		strikethrough(inverse(dim('x'))), rgb(1, 2, 3, 'x'), bg_rgb(4, 5, 6, 'x'), hex(0x010203, 'x'),
		bg_hex(0x040506, 'x'), reset('x'), gray('x'), bright_white(bright_bg_black('x')), failed('x')]
	for s in messages {
		assert strip_ansi(s) == 'x', s
	}
}

fn test_strip_ansi_keeps_the_padding_around_a_highlighted_command() {
	assert strip_ansi(highlight_command('v run')) == ' v run '
}

fn test_can_show_color_is_stable_across_repeated_calls() {
	assert can_show_color_on_stdout() == can_show_color_on_stdout()
	assert can_show_color_on_stderr() == can_show_color_on_stderr()
}

fn test_colorize_only_wraps_the_message_when_stdout_supports_colour() {
	supported := can_show_color_on_stdout()
	assert colorize(red, 'hi') == if supported { red('hi') } else { 'hi' }
	assert colorize(bold, 'hi') == if supported { bold('hi') } else { 'hi' }
}

fn test_ecolorize_only_wraps_the_message_when_stderr_supports_colour() {
	supported := can_show_color_on_stderr()
	assert ecolorize(red, 'hi') == if supported { red('hi') } else { 'hi' }
	assert ecolorize(bright_red, 'hi') == if supported { bright_red('hi') } else { 'hi' }
}

fn test_the_message_helpers_follow_the_stdout_capability() {
	supported := can_show_color_on_stdout()
	assert ok_message('hi') == if supported { green('hi') } else { 'hi' }
	assert warn_message('hi') == if supported { bright_yellow('hi') } else { 'hi' }
	assert failed('hi') == if supported { bg_red(bold(white('hi'))) } else { 'hi' }
}

fn test_fail_message_is_failed() {
	assert fail_message('boom') == failed('boom')
}

fn test_message_helpers_return_the_message_unchanged_when_colour_is_off() {
	if can_show_color_on_stdout() {
		return
	}
	assert failed('boom') == 'boom'
	assert ok_message('good') == 'good'
	assert warn_message('careful') == 'careful'
	assert fail_message('bad') == 'bad'
	assert colorize(red, 'msg') == 'msg'
}
