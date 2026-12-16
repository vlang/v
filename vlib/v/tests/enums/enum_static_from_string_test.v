enum Color1 {
	unknown
	red
	green
	blue
}

enum Color2 as i64 {
	unknown
	red
	blue = 123456789012345
	green
}

enum Example {
	exam1
	exam2
}

fn test_enum_static_from_string() {
	color11 := Color1.from_string('red')?
	println(color11)
	assert color11 == Color1.red

	color12 := Color1.from_string('blue')?
	println(color12)
	assert color12 == Color1.blue

	color13 := Color1.from_string('aaaaa') or { Color1.unknown }
	println(color13)
	assert color13 == Color1.unknown

	color21 := Color2.from_string('red')?
	println(color21)
	assert color21 == Color2.red

	color22 := Color2.from_string('green')?
	println(color22)
	assert color22 == Color2.green

	color23 := Color2.from_string('bbbbb') or { Color2.unknown }
	println(color23)
	assert color23 == Color2.unknown
}

fn test_enum_static_from_string_if_guard_match() {
	str := 'exam1'
	mut matched := ''
	if value := Example.from_string(str) {
		match value {
			.exam1 { matched = 'exam1' }
			.exam2 { matched = 'exam2' }
		}
	}
	assert matched == 'exam1'
}

enum ForwardedChoice {
	zero
	one
	two = 7
}

enum ForwardedWideChoice as i64 {
	zero
	large = 123456789012345
}

fn parse_forwarded_choice(value string) !ForwardedChoice {
	return ForwardedChoice.from(value)
}

fn parse_forwarded_wide_choice(value string) !ForwardedWideChoice {
	return ForwardedWideChoice.from(value)
}

fn test_forwarded_enum_from_string_preserves_success_value() {
	assert parse_forwarded_choice('zero')! == .zero
	assert parse_forwarded_choice('one')! == .one
	assert parse_forwarded_choice('two')! == .two
	assert parse_forwarded_wide_choice('large')! == .large
}

fn test_forwarded_enum_from_string_preserves_error() {
	parse_forwarded_choice('invalid') or {
		assert err.msg() == 'invalid value'
		assert err.code() == 0
		return
	}
	assert false
}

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
