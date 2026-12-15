// vtest vflags: -autofree -gc none -d track_heap
module big

#include "@VEXEROOT/vlib/math/big/testdata/arithmetic_heap_tracking.h"

fn C.big_heap_start()
fn C.big_heap_stop()
fn C.big_heap_live_count() int
fn C.big_heap_live_bytes() u64

// An odd value needs no shift; the result must still own its digits under -autofree.
fn odd_shift_to_set_bit_owns_digits() bool {
	x := integer_from_i64(13)
	y, n := x.rsh_to_set_bit()
	return n == 0 && y == x && y.digits.data != x.digits.data
}

fn unshifted_values_own_digits() bool {
	x := integer_from_i64(-21)
	y := x.right_shift(0)
	zero := Integer{
		digits: []u64{cap: 4}
	}
	shifted_zero := zero.right_shift(3)
	return y == x && y.digits.data != x.digits.data && shifted_zero.signum == 0
		&& shifted_zero.digits.len == 0
}

fn check_released(name string, valid bool) {
	remaining := C.big_heap_live_count()
	bytes := C.big_heap_live_bytes()
	C.big_heap_stop()
	assert valid
	assert remaining == 0, '${name} retained ${remaining} allocations (${bytes} bytes)'
}

fn test_odd_shift_to_set_bit_releases_independent_digits() {
	C.big_heap_start()
	check_released('odd rsh_to_set_bit', odd_shift_to_set_bit_owns_digits())
}

fn test_unshifted_right_shift_releases_independent_digits() {
	C.big_heap_start()
	check_released('right_shift(0)', unshifted_values_own_digits())
}

fn test_shift_to_set_bit_callers() {
	x := integer_from_i64(13 << 5)
	y, n := x.rsh_to_set_bit()
	assert n == 5 && y == integer_from_i64(13)
	assert integer_from_int(12).gcd_binary(integer_from_int(18)) == integer_from_int(6)
	assert integer_from_int(15).gcd_binary(integer_from_int(25)) == integer_from_int(5)
	// A multi-digit exponent with an even, non power of two modulus uses `mont_even`.
	exponent := one_int.left_shift(64) + one_int
	assert exponent.digits.len > 1
	assert integer_from_int(7).big_mod_pow(exponent, integer_from_int(12))! == integer_from_int(7)
	assert integer_from_int(5).big_mod_pow(exponent, integer_from_int(24))! == integer_from_int(5)
}
