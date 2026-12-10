// vtest vflags: -autofree -gc none -d track_heap
module big

#include "@VEXEROOT/vlib/math/big/testdata/arithmetic_heap_tracking.h"

fn C.big_heap_start()
fn C.big_heap_stop()
fn C.big_heap_live_count() int
fn C.big_heap_live_bytes() u64

fn add_without_printing() bool {
	a := integer_from_i64(1000000000000)
	b := integer_from_i64(7)
	c := a + b
	return c.signum == 1 && c.digits.len == 1 && c.digits[0] == u64(1000000000007)
}

fn add_with_printing() bool {
	a := integer_from_i64(1000000000000)
	b := integer_from_i64(7)
	c := a + b
	println(c)
	return c.signum == 1 && c.digits.len == 1 && c.digits[0] == u64(1000000000007)
}

fn print_zero_integer() bool {
	// Exercise the static decimal string without constructing a global constant copy.
	value := Integer{}
	println(value)
	return value.signum == 0 && value.digits.len == 0
}

fn add_unequal_digit_lengths() bool {
	a := integer_from_i64(i64(1) << 61)
	b := integer_from_i64(7)
	c := a + b
	d := b + a
	return c.signum == 1 && c.digits.len == 2 && c.digits[0] == 7 && c.digits[1] == 2
		&& d.signum == 1 && d.digits.len == 2 && d.digits[0] == 7 && d.digits[1] == 2
}

fn add_and_subtract_opposite_orders() bool {
	a := integer_from_i64(i64(1) << 61)
	b := integer_from_i64(7)
	c := a - b
	d := b - a
	negative := integer_from_i64(-(i64(1) << 61))
	e := b + negative
	f := negative + b
	return c.signum == 1 && c.digits.len == 2 && c.digits[0] == max_digit - 6
		&& c.digits[1] == 1 && d.signum == -1 && d.digits.len == 2
		&& d.digits[0] == max_digit - 6 && d.digits[1] == 1 && e.signum == -1
		&& e.digits.len == 2 && e.digits[0] == max_digit - 6 && e.digits[1] == 1
		&& f.signum == -1 && f.digits.len == 2 && f.digits[0] == max_digit - 6
		&& f.digits[1] == 1
}

fn powers_preserve_the_base() bool {
	base := integer_from_i64(3)
	for exponent in 0 .. 14 {
		value := base.pow(u32(exponent))
		mut expected := u64(1)
		for _ in 0 .. exponent {
			expected *= 3
		}
		if value.signum != 1 || value.digits.len != 1 || value.digits[0] != expected
			|| base.signum != 1 || base.digits.len != 1 || base.digits[0] != 3 {
			return false
		}
	}
	return true
}

fn test_integer_powers_release_owned_digits_and_preserve_the_base() {
	C.big_heap_start()
	valid := powers_preserve_the_base()
	remaining := C.big_heap_live_count()
	bytes := C.big_heap_live_bytes()
	C.big_heap_stop()
	assert valid
	assert remaining == 0, 'powers retained ${remaining} allocations (${bytes} bytes)'
}

fn test_integer_addition_releases_owned_digits() {
	C.big_heap_start()
	valid := add_without_printing()
	remaining := C.big_heap_live_count()
	bytes := C.big_heap_live_bytes()
	C.big_heap_stop()
	assert valid
	assert remaining == 0, 'addition retained ${remaining} allocations (${bytes} bytes)'
}

fn test_integer_addition_with_printing_releases_owned_digits() {
	C.big_heap_start()
	valid := add_with_printing()
	remaining := C.big_heap_live_count()
	bytes := C.big_heap_live_bytes()
	C.big_heap_stop()
	assert valid
	assert remaining == 0, 'addition and printing retained ${remaining} allocations (${bytes} bytes)'
}

fn test_integer_addition_of_unequal_lengths_releases_owned_digits() {
	C.big_heap_start()
	valid := add_unequal_digit_lengths()
	remaining := C.big_heap_live_count()
	bytes := C.big_heap_live_bytes()
	C.big_heap_stop()
	assert valid
	assert remaining == 0, 'unequal lengths retained ${remaining} allocations (${bytes} bytes)'
}

fn test_integer_subtraction_releases_owned_digits() {
	C.big_heap_start()
	valid := add_and_subtract_opposite_orders()
	remaining := C.big_heap_live_count()
	bytes := C.big_heap_live_bytes()
	C.big_heap_stop()
	assert valid
	assert remaining == 0, 'subtraction retained ${remaining} allocations (${bytes} bytes)'
}

fn test_integer_zero_printing_keeps_literal_storage_valid() {
	C.big_heap_start()
	valid := print_zero_integer()
	remaining := C.big_heap_live_count()
	bytes := C.big_heap_live_bytes()
	C.big_heap_stop()
	assert valid
	assert remaining == 0, 'zero printing retained ${remaining} allocations (${bytes} bytes)'
}
