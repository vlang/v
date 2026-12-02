import toml

// A basic string with a Unicode escape followed by exactly 10 characters to
// its end (the closing quote not counted) made the checker slice one past
// the string and panic. The backslash is built at run time so that no V
// string literal takes the escape.
fn escaped(rest string) string {
	return 'a = "' + '\\' + rest + '"'
}

fn test_an_escape_ten_characters_from_the_end() {
	assert toml.parse_text(escaped('U0001F600a'))!.value('a').string() == '😀a'
	assert toml.parse_text(escaped('u00E9abcde'))!.value('a').string() == 'éabcde'
	if _ := toml.parse_text(escaped('u12reabcde')) {
		assert false, 'an escape that is not hexadecimal was accepted'
	}
}

// A short escape followed by exactly four hex digits at its string's end
// lost them: the decoder skipped to the string's end.
fn test_hex_digits_after_a_short_escape() {
	assert toml.parse_text(escaped('u00E9cafe'))!.value('a').string() == 'écafe'
	assert toml.parse_text(escaped('u0041BCDE'))!.value('a').string() == 'ABCDE'
}

fn test_escapes_at_every_distance_from_the_end() {
	tails := 'abcdefghijkl'
	for esc, ch in {
		'u00E9':     'é'
		'U0001F600': '😀'
	} {
		for k in 0 .. tails.len + 1 {
			got := toml.parse_text(escaped(esc + tails[..k]))!.value('a').string()
			assert got == ch + tails[..k], '${esc} followed by ${k} characters: ${got}'
		}
	}
	for k in 0 .. tails.len + 1 {
		if _ := toml.parse_text(escaped('u12re' + tails[..k])) {
			assert false, 'u12re followed by ${k} characters was accepted'
		}
	}
}
