import math.stats

fn test_freq_u64() {
	data := [u64(1), 3, 3, max_u64, 3]
	assert stats.freq(data, u64(3)) == 3
	assert stats.freq(data, max_u64) == 1
	assert stats.freq(data, u64(2)) == 0
	assert stats.freq([]u64{}, u64(1)) == 0
}

fn test_mode_large_int_input() {
	// 256 or more integers take the frequency-map path
	mut data := []int{len: 256, init: index}
	data << 7
	data << 7
	assert stats.mode(data) == 7
}

fn test_mode_large_i64_input() {
	mut data := []i64{len: 256, init: i64(index)}
	data << i64(-5)
	data << i64(-5)
	assert stats.mode(data) == i64(-5)
}
