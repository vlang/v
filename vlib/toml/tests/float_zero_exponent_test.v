import toml

// A float may have `0` as its integer part followed directly by an exponent, as in
// `0e2`. A leading zero is still rejected when it is followed by more digits, and an
// exponent needs at least one digit.
fn test_zero_with_exponent_is_a_valid_float() {
	for literal in ['0e2', '+0e2', '-0e2', '0E2', '0e-1', '0e+05', '0e1_0', '0.0e2'] {
		doc := toml.parse_text('x = ${literal}') or {
			assert false, '`${literal}` should be a valid float: ${err.msg()}'
			return
		}
		assert doc.value('x').f64() == 0.0, literal
	}
}

fn test_leading_zero_or_invalid_exponent_is_rejected() {
	for literal in ['00e2', '01e2', '+00e2', '-01e2', '0_0e2', '00.5e1', '0e', '1e', '-1e', '1E',
		'0e_1', '0ea', '0eF', '0e1b', '0e0x1', '1ex', '1e+2a', '0e+_1', '0E-', '1e+'] {
		if _ := toml.parse_text('x = ${literal}') {
			assert false, '`${literal}` should be rejected'
		}
	}
}

fn test_hexadecimal_e_is_not_an_exponent() ! {
	doc := toml.parse_text('x = 0x1e\ny = 0xE_a')!
	assert doc.value('x').int() == 30
	assert doc.value('y').int() == 234
}
