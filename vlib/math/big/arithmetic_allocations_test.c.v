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

fn decimal_string_keeps_input_valid(value int, expected string) bool {
	integer := integer_from_int(value)
	text := integer.str()
	return text == expected && integer.int() == value
}

fn multi_limb_decimal_string_keeps_input_valid() bool {
	integer := integer_from_i64(i64(1) << 61)
	text := integer.str()
	return text == '2305843009213693952' && integer.signum == 1
		&& integer.digits.len == 2 && integer.digits[0] == 0 && integer.digits[1] == 2
}

fn padded_decimal_string_keeps_input_valid() bool {
	integer := Integer{
		digits: [u64(1234), 0, 0]
		signum: 1
	}
	text := integer.str()
	return text == '1234' && integer.digits.len == 3 && integer.digits[0] == 1234
		&& integer.digits[1] == 0 && integer.digits[2] == 0
}

fn integer_matches_small_value(integer Integer, expected int) bool {
	if expected == 0 {
		return integer.signum == 0 && integer.digits.len == 0
	}
	sign := if expected < 0 { -1 } else { 1 }
	magnitude := u64(if expected < 0 { -expected } else { expected })
	return integer.signum == sign && integer.digits.len == 1 && integer.digits[0] == magnitude
}

fn integer_power_keeps_base_valid(value int, exponent u32, expected int) bool {
	base := integer_from_int(value)
	power := base.pow(exponent)
	next := base.pow(exponent + 1)
	return integer_matches_small_value(power, expected)
		&& integer_matches_small_value(next, expected * value)
		&& integer_matches_small_value(base, value)
}

fn multi_limb_integer_power_keeps_base_valid() bool {
	base := integer_from_int(2)
	power := base.pow(121)
	return base.int() == 2 && power.signum == 1 && power.digits.len == 3
		&& power.digits[0] == 0 && power.digits[1] == 0 && power.digits[2] == 2
}

fn large_decimal_power_keeps_base_valid(exponent u32, delta int) bool {
	base := integer_from_int(10)
	power := base.pow(exponent)
	offset := integer_from_int(delta)
	value := power + offset
	text := value.str()
	length := int(exponent) + if delta < 0 { 0 } else { 1 }
	if base.int() != 10 || power.signum != 1 || value.signum != 1 || text.len != length {
		return false
	}
	for i in 0 .. text.len {
		expected := if delta < 0 {
			`9`
		} else if i == 0 || (delta > 0 && i == text.len - 1) {
			`1`
		} else {
			`0`
		}
		if text[i] != expected {
			return false
		}
	}
	return true
}

fn check_decimal_string_allocations(value int, expected string) {
	C.big_heap_start()
	valid := decimal_string_keeps_input_valid(value, expected)
	remaining := C.big_heap_live_count()
	bytes := C.big_heap_live_bytes()
	C.big_heap_stop()
	assert valid
	assert remaining == 0, 'decimal string retained ${remaining} allocations (${bytes} bytes)'
}

fn test_integer_decimal_strings_release_temporary_storage() {
	check_decimal_string_allocations(1234, '1234')
	check_decimal_string_allocations(-1234, '-1234')
	check_decimal_string_allocations(0, '0')
}

fn test_integer_multi_limb_decimal_string_releases_temporary_storage() {
	C.big_heap_start()
	valid := multi_limb_decimal_string_keeps_input_valid()
	remaining := C.big_heap_live_count()
	bytes := C.big_heap_live_bytes()
	C.big_heap_stop()
	assert valid
	assert remaining == 0, 'multi-limb decimal string retained ${remaining} allocations (${bytes} bytes)'
}

fn test_integer_padded_decimal_string_releases_temporary_storage() {
	C.big_heap_start()
	valid := padded_decimal_string_keeps_input_valid()
	remaining := C.big_heap_live_count()
	bytes := C.big_heap_live_bytes()
	C.big_heap_stop()
	assert valid
	assert remaining == 0, 'padded decimal string retained ${remaining} allocations (${bytes} bytes)'
}

fn check_integer_power_allocations(value int, exponent u32, expected int) {
	C.big_heap_start()
	valid := integer_power_keeps_base_valid(value, exponent, expected)
	remaining := C.big_heap_live_count()
	bytes := C.big_heap_live_bytes()
	C.big_heap_stop()
	assert valid
	assert remaining == 0, '${value}^${exponent} retained ${remaining} allocations (${bytes} bytes)'
}

fn test_integer_power_releases_temporary_storage() {
	check_integer_power_allocations(10, 3, 1000)
	check_integer_power_allocations(2, 0, 1)
	check_integer_power_allocations(2, 1, 2)
	check_integer_power_allocations(2, 2, 4)
	check_integer_power_allocations(2, 8, 256)
	check_integer_power_allocations(3, 13, 1594323)
	check_integer_power_allocations(-3, 3, -27)
	check_integer_power_allocations(-3, 8, 6561)
	check_integer_power_allocations(0, 0, 1)
	check_integer_power_allocations(0, 3, 0)
	check_integer_power_allocations(1, 13, 1)
	check_integer_power_allocations(-1, 13, -1)
}

fn test_integer_multi_limb_power_releases_temporary_storage() {
	C.big_heap_start()
	valid := multi_limb_integer_power_keeps_base_valid()
	remaining := C.big_heap_live_count()
	bytes := C.big_heap_live_bytes()
	C.big_heap_stop()
	assert valid
	assert remaining == 0, 'multi-limb power retained ${remaining} allocations (${bytes} bytes)'
}

fn test_integer_recursive_decimal_string_releases_temporary_storage() {
	for exponent in [u32(300), 1000]! {
		for delta in [-1, 0, 1]! {
			C.big_heap_start()
			valid := large_decimal_power_keeps_base_valid(exponent, delta)
			remaining := C.big_heap_live_count()
			bytes := C.big_heap_live_bytes()
			C.big_heap_stop()
			assert valid
			assert remaining == 0, 'decimal string of 10^${exponent} + ${delta} retained ${remaining} allocations (${bytes} bytes)'
		}
	}
}
