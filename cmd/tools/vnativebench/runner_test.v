module vnativebench

fn test_comparison_requires_complete_baseline_and_matching_outputs() {
	baseline := Variant{ spec: 'c', checksum: '42', samples: [1.0, 2.0] }
	candidate := Variant{ spec: 'arm64', checksum: '42', samples: [1.0, 1.0] }
	assert comparison_baseline([baseline, candidate], 'c', 2, 'fib')! == [1.0, 2.0]
	partial := Variant{ ...baseline, skipped: true, samples: [1.0] }
	assert comparison_baseline([partial, candidate], 'c', 2, 'fib')!.len == 0
	mismatch := Variant{ ...candidate, checksum: '21' }
	if _ := comparison_baseline([baseline, mismatch], 'c', 2, 'fib') {
		assert false
	} else {
		assert err.msg().contains('checksum mismatch')
	}
}

fn test_cachegrind_totals_before_subtotals() {
	values := parse_cachegrind_summary('==33== D1 misses: 12,345 (12,000 rd + 345 wr)\n==33== Mispredicts: 300 (280 cond + 20 ind)')
	assert values.len == 2
	assert values[0].value == 12345
	assert values[1].value == 300
}

fn test_apple_size_output_has_no_filename() {
	values := parse_size_output('__TEXT __DATA __OBJC others dec hex\n1915112 45560 0 4295749456 4297710128 10029da30')
	assert values.len == 1
	assert values[0].value == 1915112
	assert values[0].source == 'size:__TEXT'
}
