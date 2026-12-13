enum Color {
	red
	green
	blue
}

fn Color.from_string(x string) Color {
	return Color.red
}

fn test_enum_custom_static_from_string() {
	ret := Color.from_string('abc')
	assert ret == Color.red
}

enum Traffic {
	rx_bytes
	tx_bytes
}

fn (t Traffic) str() string {
	return match t {
		.rx_bytes { 'rx-bytes' }
		.tx_bytes { 'tx-bytes' }
	}
}

fn Traffic.from_string(s string) ?Traffic {
	return match s {
		'rx-bytes' { .rx_bytes }
		'tx-bytes' { .tx_bytes }
		else { none }
	}
}

fn test_custom_enum_from_string_and_str() {
	traffic := Traffic.from_string('rx-bytes') or { return }
	assert Traffic.rx_bytes.str() == 'rx-bytes'
	assert '${traffic}' == 'rx-bytes'
	assert '${Traffic.rx_bytes}' == 'rx-bytes'
}
