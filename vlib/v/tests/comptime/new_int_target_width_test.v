fn test_new_int_matches_target_int_width() {
	$if new_int ? {
		$if x64 {
			assert sizeof(int) == 8
			assert int(2147483647) + int(1) == i64(2147483648)
			assert int(-5) >>> 1 == u64(9223372036854775805)
			assert min_int == min_i64
			assert max_int == max_i64
		}
	} $else {
		assert sizeof(int) == 4
	}
}
