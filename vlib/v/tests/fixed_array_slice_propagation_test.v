fn test_fixed_array_slice_propagation() {
	mut a := [10, 20, 30]!
	middle := a[1..3]!
	prefix := a[..2]!
	suffix := a[1..]!
	empty := a[2..2]!
	assert middle == [20, 30]
	assert prefix == [10, 20]
	assert suffix == [20, 30]
	assert empty.len == 0
	assert middle.len == 2
	a[1] = 99
	assert middle == [20, 30]
	assert a[1..3] == [99, 30]
}

fn test_fixed_array_string_slice_propagation() {
	words := ['one', 'two', 'three']!
	assert words[1..]! == ['two', 'three']
}

fn fixed_prefix(n int) ![]int {
	a := [1, 2]!
	return a[..n]!
}

fn test_slice_bounds_failure_propagates() {
	assert fixed_prefix(2)! == [1, 2]
	assert (fixed_prefix(3) or { [42] }) == [42]
	a := [1, 2]
	n := 3
	assert (a[..n] or { [43] }) == [43]
	assert (a[1..0] or { [44] }) == [44]
}
