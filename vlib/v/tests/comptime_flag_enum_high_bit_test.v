import json2

@[flag]
enum HighBitFlag {
	low  = 0
	high = 31
}

struct HighBitHolder {
	f HighBitFlag
}

fn test_reflected_high_flag_matches_named_member() {
	$for member in HighBitFlag.values {
		$if member.name == 'high' {
			assert member.value == HighBitFlag.high
			assert u32(member.value) == u32(1) << 31
		}
	}
}

fn high_bit_name_of(val HighBitFlag) string {
	$for member in HighBitFlag.values {
		if member.value == val {
			return member.name
		}
	}
	return 'none'
}

fn high_bit_generic_name_of[T](val T) string {
	$for member in T.values {
		if member.value == val {
			return member.name
		}
	}
	return 'none'
}

fn test_reflected_high_flag_matches_runtime_values() {
	assert high_bit_name_of(.high) == 'high'
	assert high_bit_name_of(.low) == 'low'
	assert high_bit_generic_name_of(HighBitFlag.high) == 'high'
	val := HighBitFlag.high
	mut found := ''
	$for member in HighBitFlag.values {
		if member.value == val {
			found = member.name
		}
	}
	assert found == 'high'
}

fn test_high_flag_runtime_value_matches_named_member() {
	val := HighBitFlag.high
	assert val == HighBitFlag.high
	assert u32(val) == u32(1) << 31
	matched := match val {
		.high { 'high' }
		else { 'else' }
	}
	assert matched == 'high'
	both := HighBitFlag.low | HighBitFlag.high
	assert both == (HighBitFlag.low | HighBitFlag.high)
	assert both.has(.high)
}

fn test_high_flag_json2_round_trip() {
	assert json2.encode(HighBitHolder{ f: .high }) == '{"f":"high"}'
	assert json2.encode(HighBitFlag.high) == '"high"'
	decoded := json2.decode[HighBitHolder]('{"f":"high"}')!
	assert decoded.f == .high
}
