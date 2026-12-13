// Function parameters and return values of an enum with a backing type must keep
// its storage: a 64 bit value used to be truncated to `int`, and a `mut` parameter
// of a `u8` enum used to write an `int` over the fields after it.

enum Wide as u64 {
	low  = 1
	high = 9223372036854775808
}

enum Small as u8 {
	a = 1
	b = 200
}

struct Fields {
mut:
	small Small
	next  u8 = 7
	more  u8 = 9
}

fn wide_value(w Wide) u64 {
	return u64(w)
}

fn wide_result() Wide {
	return .high
}

fn set_wide(mut w Wide) {
	w = .high
}

fn set_small(mut s Small) {
	s = .b
}

fn generic_value[T](value T) u64 {
	return u64(value)
}

fn test_wide_enum_params_and_results() {
	assert wide_value(.high) == 9223372036854775808
	assert wide_result() == .high
	mut w := Wide.low
	set_wide(mut w)
	assert w == .high
	assert generic_value(Wide.high) == 9223372036854775808
}

fn test_mut_param_of_narrow_enum_keeps_the_next_fields() {
	mut fields := Fields{}
	set_small(mut fields.small)
	assert fields.small == .b
	assert fields.next == 7
	assert fields.more == 9
}

// A pointer to an enum with a narrow backing type must address only the enum's
// own storage. Typed as `int*`, a store through it overwrote the next field.
enum Narrow as u16 {
	a = 1
	b = 2
}

struct Packed {
mut:
	key  Narrow
	next u16
}

fn first_key(mut items []Packed) ?&Narrow {
	if items.len == 0 {
		return none
	}
	return unsafe { &items[0].key }
}

fn test_store_through_a_narrow_enum_pointer_keeps_the_next_field() {
	mut item := Packed{
		key:  .b
		next: 7
	}
	mut key := &item.key
	unsafe {
		*key = .a
	}
	assert item.key == .a
	assert item.next == 7
}

fn test_option_of_a_narrow_enum_pointer() {
	mut items := [Packed{
		key:  .b
		next: 9
	}]
	key := first_key(mut items) or { panic('expected a key') }
	assert *key == .b
	unsafe {
		*key = .a
	}
	assert items[0].key == .a
	assert items[0].next == 9
	mut empty := []Packed{}
	if _ := first_key(mut empty) {
		assert false
	}
}

enum WidePower as u64 {
	big = u64(2) ** u64(40)
}

enum CopiedWidePower as u64 {
	big = u64(WidePower.big)
}

@[comptime]
fn wide_enum_power(base u64, exponent u64) u64 {
	return base ** exponent
}

enum HelperWidePower as u64 {
	big = wide_enum_power(2, 40)
}

enum CopiedHelperWidePower as u64 {
	big = u64(HelperWidePower.big)
}

enum SignedPower as i64 {
	negative = i64(-2) ** i64(33)
}

enum CopiedSignedPower as i64 {
	negative = i64(SignedPower.negative)
}

fn test_copied_enum_power_keeps_all_64_bits() {
	assert u64(WidePower.big) == u64(1) << 40
	assert u64(CopiedWidePower.big) == u64(1) << 40
	assert u64(CopiedHelperWidePower.big) == u64(1) << 40
	assert i64(CopiedSignedPower.negative) == -8589934592
	mut values := []u64{}
	$for member in CopiedWidePower.values {
		values << u64(member.value)
		$if member.value != 1099511627776 {
			$compile_error('copied wide power lost bits in checker metadata')
		}
	}
	assert values == [u64(1) << 40]
}
