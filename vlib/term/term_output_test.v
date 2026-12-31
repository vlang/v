module term

import strings

const esc = '\x1b['

fn test_format_esc_wraps_a_single_code() {
	assert format_esc('0') == '${esc}0m'
	assert format_esc('31') == '${esc}31m'
	assert format_esc('1;31') == '${esc}1;31m'
}

fn test_format_wraps_msg_between_open_and_close() {
	assert format('hi', '9', '29') == '${esc}9mhi${esc}29m'
	assert format('hi', '', '') == '${esc}mhi${esc}m'
}

fn test_format_rgb_embeds_the_24_bit_color() {
	assert format_rgb(0, 255, 0, 'hi', '38', '39') == '${esc}38;2;0;255;0mhi${esc}39m'
	assert format_rgb(255, 128, 0, 'x', '48', '49') == '${esc}48;2;255;128;0mx${esc}49m'
}

fn test_rgb_sets_the_foreground() {
	assert rgb(0, 255, 0, 'hi') == '${esc}38;2;0;255;0mhi${esc}39m'
	assert rgb(255, 0, 0, 'x') == '${esc}38;2;255;0;0mx${esc}39m'
}

fn test_bg_rgb_sets_the_background() {
	assert bg_rgb(255, 0, 0, 'hi') == '${esc}48;2;255;0;0mhi${esc}49m'
	assert bg_rgb(0, 0, 255, 'x') == '${esc}48;2;0;0;255mx${esc}49m'
}

fn test_hex_splits_the_color_into_rgb_components() {
	assert hex(0x00FF00, 'hi') == '${esc}38;2;0;255;0mhi${esc}39m'
	assert hex(0xFF8000, 'x') == '${esc}38;2;255;128;0mx${esc}39m'
	assert hex(0x0000FF, 'hi') == '${esc}38;2;0;0;255mhi${esc}39m'
}

fn test_bg_hex_splits_the_color_into_rgb_components() {
	assert bg_hex(0x0000FF, 'hi') == '${esc}48;2;0;0;255mhi${esc}49m'
	assert bg_hex(0x00FF00, 'x') == '${esc}48;2;0;255;0mx${esc}49m'
}

fn test_reset_clears_all_attributes() {
	assert reset('hi') == '${esc}0mhi${esc}0m'
}

fn test_bold_and_dim() {
	assert bold('hi') == '${esc}1mhi${esc}22m'
	assert dim('hi') == '${esc}2mhi${esc}22m'
}

fn test_italic_and_underline() {
	assert italic('hi') == '${esc}3mhi${esc}23m'
	assert underline('hi') == '${esc}4mhi${esc}24m'
}

fn test_blink_styles() {
	assert slow_blink('hi') == '${esc}5mhi${esc}25m'
	assert rapid_blink('hi') == '${esc}6mhi${esc}26m'
}

fn test_inverse_and_hidden() {
	assert inverse('hi') == '${esc}7mhi${esc}27m'
	assert hidden('hi') == '${esc}8mhi${esc}28m'
}

fn test_strikethrough() {
	assert strikethrough('hi') == '${esc}9mhi${esc}29m'
}

fn test_foreground_colors() {
	assert black('hi') == '${esc}30mhi${esc}39m'
	assert red('hi') == '${esc}31mhi${esc}39m'
	assert green('hi') == '${esc}32mhi${esc}39m'
	assert yellow('hi') == '${esc}33mhi${esc}39m'
	assert blue('hi') == '${esc}34mhi${esc}39m'
	assert magenta('hi') == '${esc}35mhi${esc}39m'
	assert cyan('hi') == '${esc}36mhi${esc}39m'
	assert white('hi') == '${esc}37mhi${esc}39m'
}

fn test_background_colors() {
	assert bg_black('hi') == '${esc}40mhi${esc}49m'
	assert bg_red('hi') == '${esc}41mhi${esc}49m'
	assert bg_green('hi') == '${esc}42mhi${esc}49m'
	assert bg_yellow('hi') == '${esc}43mhi${esc}49m'
	assert bg_blue('hi') == '${esc}44mhi${esc}49m'
	assert bg_magenta('hi') == '${esc}45mhi${esc}49m'
	assert bg_cyan('hi') == '${esc}46mhi${esc}49m'
	assert bg_white('hi') == '${esc}47mhi${esc}49m'
}

fn test_bright_foreground_colors_close_on_the_default_foreground() {
	assert bright_black('hi') == '${esc}90mhi${esc}39m'
	assert bright_red('hi') == '${esc}91mhi${esc}39m'
	assert bright_green('hi') == '${esc}92mhi${esc}39m'
	assert bright_yellow('hi') == '${esc}93mhi${esc}39m'
	assert bright_blue('hi') == '${esc}94mhi${esc}39m'
	assert bright_magenta('hi') == '${esc}95mhi${esc}39m'
	assert bright_cyan('hi') == '${esc}96mhi${esc}39m'
	assert bright_white('hi') == '${esc}97mhi${esc}39m'
}

fn test_bright_background_colors() {
	assert bright_bg_black('hi') == '${esc}100mhi${esc}49m'
	assert bright_bg_red('hi') == '${esc}101mhi${esc}49m'
	assert bright_bg_green('hi') == '${esc}102mhi${esc}49m'
	assert bright_bg_yellow('hi') == '${esc}103mhi${esc}49m'
	assert bright_bg_blue('hi') == '${esc}104mhi${esc}49m'
	assert bright_bg_magenta('hi') == '${esc}105mhi${esc}49m'
	assert bright_bg_cyan('hi') == '${esc}106mhi${esc}49m'
	assert bright_bg_white('hi') == '${esc}107mhi${esc}49m'
}

fn test_gray_is_an_alias_for_bright_black() {
	assert gray('hi') == bright_black('hi')
	assert gray('hi') == '${esc}90mhi${esc}39m'
}

fn test_highlight_command_wraps_the_command_in_spaces_and_two_colors() {
	assert highlight_command('v run') == '${esc}97m${esc}46m v run ${esc}49m${esc}39m'
}

fn test_write_color_without_any_config_passes_the_text_through() {
	mut sb := strings.new_builder(16)
	write_color(mut sb, 'hi', ColorConfig{})
	assert sb.str() == 'hi'
}

fn test_write_color_joins_style_fg_and_bg_codes() {
	mut sb := strings.new_builder(64)
	write_color(mut sb, 'hi', styles: [.bold, .italic], fg: .red, bg: .cyan)
	assert sb.str() == '${esc}1;3;31;46mhi${esc}0m'
}

fn test_write_color_honours_a_custom_code() {
	mut sb := strings.new_builder(64)
	write_color(mut sb, 'hi', custom: '38;5;214')
	assert sb.str() == '${esc}38;5;214mhi${esc}0m'
}

fn test_write_color_uses_the_numeric_value_of_each_style() {
	mut sb := strings.new_builder(64)
	write_color(mut sb, 'hi', styles: [.dim, .underline, .blink, .reverse])
	assert sb.str() == '${esc}2;4;5;7mhi${esc}0m'
}

fn test_writeln_color_appends_a_newline() {
	mut sb := strings.new_builder(64)
	writeln_color(mut sb, 'hi', fg: .red)
	assert sb.str() == '${esc}31mhi${esc}0m\n'
}

fn test_writeln_color_without_config_still_terminates_the_line() {
	mut sb := strings.new_builder(16)
	writeln_color(mut sb, 'hi', ColorConfig{})
	assert sb.str() == 'hi\n'
}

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

fn test_strip_ansi_removes_an_osc_sequence_with_a_non_digit_payload() {
	assert strip_ansi('\x1b]abc\x07link') == 'link'
	assert strip_ansi('\x1b]abc\x1b\\link') == 'link'
	assert strip_ansi('\x1b]abc') == ''
}

fn test_strip_ansi_leaves_an_unterminated_osc_nothing_to_emit() {
	// the rest of the string is part of the sequence, since it is never ended
	assert strip_ansi('\x1b]0;12abc') == ''
}

fn test_strip_ansi_consumes_charset_selection_and_keeps_unknown_escape_payload() {
	assert strip_ansi('\x1b(Babc') == 'abc'
	assert strip_ansi('\x1bZabc') == 'abc'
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

fn test_printable_len_graphemes() {
	// plain ASCII
	assert printable_len('') == 0
	assert printable_len('abc') == 3

	// wide CJK
	assert printable_len('世界') == 4

	// combining mark
	assert printable_len('\u006E\u0303') == 1

	// ZWJ emoji sequences
	assert printable_len('\U0001F3F3\uFE0F\u200D\U0001F308') == 2 // flag + ZWJ + rainbow
	assert printable_len('👩🏽‍💻') == 2 // woman + skin tone + ZWJ + laptop

	// Thai with combining vowels / tone marks
	assert printable_len('ห์') == 1
	assert printable_len('ปีเตอร์') == 5
}

fn test_printable_len_ansi_sgr() {
	assert printable_len('\x1b[31mred\x1b[0m') == 3
	assert printable_len('\x1b[1;32mbold green\x1b[0m') == 10
	assert printable_len('a\x1b[0mb\x1b[0mc') == 3

	// only escapes
	assert printable_len('\x1b[31m') == 0
	assert printable_len('\x1b[0m\x1b[1m') == 0
}

fn test_printable_len_ansi_osc() {
	// OSC 8 hyperlink, BEL-terminated
	assert printable_len('\x1b]8;;https://example.com\x07link\x1b]8;;\x07') == 4

	// OSC 8 hyperlink, ST-terminated
	assert printable_len('\x1b]8;;https://example.com\x1b\\link\x1b]8;;\x1b\\') == 4
}

fn test_printable_len_ansi_other() {
	// two-byte escapes
	assert printable_len('\x1bMabc') == 3 // reverse index
	assert printable_len('\x1b7abc\x1b8') == 3 // save/restore cursor

	// CSI with non-SGR final byte
	assert printable_len('\x1b[2Jhello') == 5 // clear screen
	assert printable_len('\x1b[1;1Hxy') == 2 // cursor home

	// DCS
	assert printable_len('\x1bPq#0;2;0;0;0\x1b\\abc') == 3

	// APC / PM
	assert printable_len('\x1b_apc\x1b\\xy') == 2
	assert printable_len('\x1b^pm\x1b\\xy') == 2
}

fn test_printable_len_ansi_inside_cluster() {
	// escape between base char and combining mark
	assert printable_len('\u006E\x1b[31m\u0303\x1b[0m') == 1

	// escape between ZWJ components
	assert printable_len('\U0001F3F3\x1b[0m\uFE0F\u200D\U0001F308') == 2

	// escape before a wide char
	assert printable_len('\x1b[31m世\x1b[0m') == 2
}

fn test_printable_len_unterminated_ansi() {
	// unterminated sequences consume to end; no crash
	assert printable_len('abc\x1b[') == 3
	assert printable_len('abc\x1b]8;;url') == 3
	assert printable_len('\x1b') == 0
	assert printable_len('\x1b[') == 0
}

fn test_printable_len_ansi_intermediate_bytes() {
	assert printable_len('\x1b(Babc') == 3
	assert printable_len('\x1b#8abc') == 3
	assert printable_len('abc\x1b(') == 3
	assert printable_len('\x1b(') == 0
}

fn test_printable_len_uses_existing_string_width_rules() {
	for text in ['a\n', '\r\n', '\t', '🇦🇺'] {
		assert printable_len('\x1b[31m' + text + '\x1b[0m') == utf8_str_visible_length(text)
	}
}

fn test_utf8_len_counts_the_leading_zero_bits() {
	assert utf8_len(0x00) == 7
	assert utf8_len(0x01) == 7
	assert utf8_len(0x02) == 6
	assert utf8_len(0x04) == 5
	assert utf8_len(0x08) == 4
	assert utf8_len(0x10) == 3
	assert utf8_len(0x20) == 2
	assert utf8_len(0x40) == 1
	assert utf8_len(0x80) == 0
	assert utf8_len(0xC0) == 0
	assert utf8_len(0xFF) == 0
}

fn test_utf8_len_agrees_with_a_leading_zero_count_for_every_byte() {
	for b in 0 .. 256 {
		mut expected := 0
		for shift := 7; shift >= 0; shift-- {
			if (b & (1 << shift)) != 0 {
				break
			}
			expected++
		}
		// an all zero byte has eight leading zeros, but the count saturates
		if expected > 7 {
			expected = 7
		}
		assert utf8_len(u8(b)) == expected, 'byte ${b}'
	}
}

fn test_utf8_len_of_the_complemented_lead_byte_gives_the_sequence_length() {
	// utf8_getchar passes u8(~c), so the leading zero bits of the complement
	// are the leading one bits of the lead byte.
	assert utf8_len(u8(~0x00)) == 0
	assert utf8_len(u8(~0x7F)) == 0
	assert utf8_len(u8(~0x80)) == 1
	assert utf8_len(u8(~0xC0)) == 2
	assert utf8_len(u8(~0xDF)) == 2
	assert utf8_len(u8(~0xE0)) == 3
	assert utf8_len(u8(~0xEF)) == 3
	assert utf8_len(u8(~0xF0)) == 4
	assert utf8_len(u8(~0xF7)) == 4
	assert utf8_len(u8(~0xFF)) == 7
}

fn test_utf8_len_separates_every_class_of_lead_byte() {
	for b in 0 .. 256 {
		len := utf8_len(u8(~b))
		assert len <= 7, 'byte ${b}'
		if b < 0x80 {
			assert len == 0, 'plain byte ${b}'
		} else if b < 0xC0 {
			assert len == 1, 'continuation byte ${b}'
		} else if b < 0xE0 {
			assert len == 2, 'two byte lead ${b}'
		} else if b < 0xF0 {
			assert len == 3, 'three byte lead ${b}'
		} else {
			assert len >= 4, 'four byte lead ${b}'
		}
	}
}

fn test_unicode_dividers_fill_the_terminal() {
	cols, _ := get_terminal_size()
	assert h_divider('─') == '─'.repeat(cols)
	assert printable_len(header_left('世界', '─')) == cols
	assert printable_len(header('Überschrift', '─')) == cols
}

fn test_headers_measure_visible_text() {
	cols, _ := get_terminal_size()
	assert printable_len(header('Überschrift äöü', '=')) == cols
	assert strip_ansi(header(green('ok'), '=')) == header('ok', '=')
	assert printable_len(header_left('世界', '=')) == cols
}

fn test_header_fits_narrow_terminals_and_clips_complete_graphemes() {
	assert header_columns('test', '=', 2, false) == 'te'
	assert header_columns('test', '=', 3, false) == 'tes'
	assert header_columns('世界', '=', 3, false) == '世 '
	assert header_columns(green('世界'), '=', 6, false) == '= ' + green('世') + ' ='
	assert header_columns('n\u0303abc', '─', 5, false) == '─ n\u0303 ─'
	assert divider_columns('界', 5) == '界界 '
	assert divider_columns('─=', 3) == '─=─'
}

fn test_terminal_dimensions_use_independent_defaults() {
	$if !windows && !js {
		cols, rows := terminal_dimensions(0, 0)
		assert cols == 80
		assert rows == 25
		narrow, default_rows := terminal_dimensions(3, 0)
		assert narrow == 3
		assert default_rows == 25
		default_cols, tall := terminal_dimensions(0, 50)
		assert default_cols == 80
		assert tall == 50
	}
}

fn test_strip_ansi_parameters_and_intermediate_bytes() {
	assert strip_ansi('\x1b[38:2::255:0:0mred\x1b[0m') == 'red'
	assert strip_ansi('a\x1b[>4mb\x1b[1 qc') == 'abc'
	assert strip_ansi('\x1b(B\x1b[mplain') == 'plain'
	assert strip_ansi('π\x1b%Gλ') == 'πλ'
}

fn test_strip_ansi_removes_control_strings() {
	for intro in ['P', 'X', '^', '_'] {
		text := 'a\x1b${intro}Gi=1;AAAA\x07more\x1b\\b'
		assert strip_ansi(text) == 'ab'
		assert printable_len(text) == 2
		assert strip_ansi('a\x1b${intro}unfinished') == 'a'
	}
}
