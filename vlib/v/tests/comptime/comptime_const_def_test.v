const buf_size = $if true {
	2
} $else {
	1
}

fn test_comptime_constant_sets_fixed_array_size() {
	mut buf := [buf_size]u8{}
	assert buf.len == 2
}

const x = $d('x', true)

fn test_comptime_if_reads_custom_flag_constant() {
	a := $if x {
		1
	} $else {
		0
	}
	assert a == 1
}
