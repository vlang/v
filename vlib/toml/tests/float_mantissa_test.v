import toml

// The part of a float before its exponent may only hold digits, underscores and
// at most one decimal point followed by a digit (TOML 1.0, "Float").
fn test_letters_before_the_exponent_are_rejected() {
	for literal in ['1fe0', '9abe7', '7be-1', '12fe3', '-1fe0', '+1ae2', '1_ae2', '1.5fe0'] {
		if _ := toml.parse_text('x = ${literal}') {
			assert false, '`${literal}` should be rejected'
		}
	}
}

fn test_decimal_point_before_an_uppercase_exponent_is_rejected() {
	for literal in ['9.E9', '9.e9', '-1.E2', '+1.E+2'] {
		if _ := toml.parse_text('x = ${literal}') {
			assert false, '`${literal}` should be rejected'
		}
	}
}

fn test_valid_floats_with_an_exponent_still_parse() ! {
	doc := toml.parse_text('a = 1e5\nb = -1E2\nc = +1.5E+3\nd = 1_000e2\ne = 6.626e-34\nf = 5e+22')!
	assert doc.value('a').f64() == 1e5
	assert doc.value('b').f64() == -1e2
	assert doc.value('c').f64() == 1.5e3
	assert doc.value('d').f64() == 1e5
	assert doc.value('e').f64() == 6.626e-34
	assert doc.value('f').f64() == 5e22
}
