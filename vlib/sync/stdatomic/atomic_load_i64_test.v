module stdatomic

fn test_load_i64_reads_the_stored_value() {
	mut value := i64(0)
	store_i64(&value, -7)
	assert load_i64(&value) == -7
	store_i64(&value, min_i64)
	assert load_i64(&value) == min_i64, 'load_i64 must keep the sign'
}
