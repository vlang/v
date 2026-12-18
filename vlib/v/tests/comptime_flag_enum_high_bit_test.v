@[flag]
enum HighBitFlag {
	low  = 0
	high = 31
}

fn test_reflected_high_flag_matches_named_member() {
	$for member in HighBitFlag.values {
		$if member.name == 'high' {
			assert member.value == HighBitFlag.high
			assert u32(member.value) == u32(1) << 31
		}
	}
}
