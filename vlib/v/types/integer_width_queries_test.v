module types

import v.flat

// integer_precision reports the logical width and signedness used by range and
// overflow checks. The checks below pin every branch: platform int, fixed
// widths, the dedicated isize/usize/rune descriptors, aliases, and the none
// case for non-integer values.
fn test_integer_precision_reports_width_and_signedness() {
	saved_bits := platform_int_bits()
	defer {
		set_platform_int_bits(saved_bits)
	}
	set_platform_int_bits(64)
	cases := [Type(int_), Type(i8_), Type(i16_), Type(i32_), Type(i64_), Type(u8_), Type(u16_),
		Type(u32_), Type(u64_), Type(i128_), Type(u128_), Type(rune_), Type(isize_), Type(usize_)]
	expected_widths := [64, 8, 16, 32, 64, 8, 16, 32, 64, 128, 128, 32, 64, 64]
	expected_signed := [true, true, true, true, true, false, false, false, false, true, false,
		true, true, false]
	for i, typ in cases {
		width, signed := integer_precision(&typ) or {
			assert false, '${typ.name()} should have an integer precision'
			continue
		}
		assert width == expected_widths[i], typ.name()
		assert signed == expected_signed[i], typ.name()
	}
	// The platform int follows the selected target width.
	set_platform_int_bits(32)
	for typ in [Type(int_), Type(isize_), Type(usize_)] {
		width, _ := integer_precision(&typ) or {
			assert false
			continue
		}
		assert width == 32, typ.name()
	}
	// Non-integer values have no precision.
	for typ in [Type(bool_), Type(f32_), Type(f64_), Type(string_)] {
		width, signed := integer_precision(&typ) or { continue }
		assert false, '${typ.name()} unexpectedly has precision ${width}, ${signed}'
	}
}

fn test_integer_precision_unwraps_alias_chains() {
	inner := Type(Alias{
		name_id:   flat.source_type_id('Inner')
		base_type: &Type(Primitive{
			props: .integer | .unsigned
			size:  24
		})
	})
	outer := Type(Alias{
		name_id:   flat.source_type_id('Outer')
		base_type: &inner
	})
	width, signed := integer_precision(&outer) or {
		assert false
		return
	}
	assert width == 24
	assert !signed
}

// A custom width is any integer width outside the standard scalar set, also
// when it is reached through an alias.
fn test_custom_integer_detection_through_aliases() {
	for size in [u16(1), 7, 9, 24, 33, 63, 65, 129] {
		custom := Type(Primitive{
			props: .integer
			size:  size
		})
		assert is_custom_integer(&custom), '${size}'
		aliased := Type(Alias{
			name_id:   flat.source_type_id('Width${size}')
			base_type: &custom
		})
		assert is_custom_integer(&aliased), '${size}'
	}
	for size in [u16(0), 8, 16, 32, 64, 128] {
		standard := Type(Primitive{
			props: .integer
			size:  size
		})
		assert !is_custom_integer(&standard), '${size}'
	}
	assert !is_custom_integer(&Type(string_))
}

// Packed storage is only used for custom widths whose whole-byte size is not a
// natural machine width: 24 bits is 3 bytes, 9 bits is 2 bytes (unpacked).
fn test_is_packed_integer_selects_non_native_byte_sizes() {
	for size, packed in {
		u16(1):  false // 1 byte
		u16(7):  false // 1 byte
		u16(9):  false // 2 bytes
		u16(24): true // 3 bytes
		u16(33): true // 5 bytes
		u16(63): false // rounds up to 8 bytes, a native width
		u16(64): false // 8 bytes is a native width
		u16(65): true // 9 bytes
	} {
		typ := Type(Primitive{
			props: .integer
			size:  size
		})
		assert is_packed_integer(&typ) == packed, '${size}'
	}
	// Standard integers and non-integers are never packed.
	assert !is_packed_integer(&Type(int_))
	assert !is_packed_integer(&Type(f32_))
	assert !is_packed_integer(&Type(string_))
}

fn test_packed_bytes_rounds_bits_up_to_bytes() {
	one_bit := &Type(Primitive{
		props: .integer
		size:  1
	})
	seven_bits := &Type(Primitive{
		props: .integer
		size:  7
	})
	assert ArrayFixed{
		len:       0
		elem_type: one_bit
	}.packed_bytes() == 0
	assert ArrayFixed{
		len:       1
		elem_type: one_bit
	}.packed_bytes() == 1
	assert ArrayFixed{
		len:       8
		elem_type: one_bit
	}.packed_bytes() == 1
	assert ArrayFixed{
		len:       9
		elem_type: one_bit
	}.packed_bytes() == 2
	assert ArrayFixed{
		len:       3
		elem_type: seven_bits
	}.packed_bytes() == 3
	// The platform int uses its selected width.
	assert ArrayFixed{
		len:       2
		elem_type: &Type(int_)
	}.packed_bytes() == 2 * platform_int_bits() / 8
	// A non-integer element has no packed size.
	assert ArrayFixed{
		len:       4
		elem_type: &Type(f32_)
	}.packed_bytes() == 0
}

// custom_integer_widths lists the distinct nonstandard widths interned by a
// checker in sorted order, and stays empty without an interner or custom widths.
fn test_custom_integer_widths_collects_interned_widths() {
	assert TypeChecker{}.custom_integer_widths() == []int{}
	mut a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	assert tc.custom_integer_widths() == []int{}
	tc.parse_type(flat.source_type_id('u7'))
	tc.parse_type(flat.source_type_id('i24'))
	tc.parse_type(flat.source_type_id('u7'))
	assert tc.custom_integer_widths() == [7, 24]
	// Standard widths are not reported.
	tc.parse_type(flat.source_type_id('int'))
	tc.parse_type(flat.source_type_id('u8'))
	assert tc.custom_integer_widths() == [7, 24]
}

// width_can_widen is the implicit-conversion rule: same signedness widens
// monotonically, and only unsigned values fit into a wider signed one.
fn test_width_can_widen_follows_signedness() {
	assert width_can_widen(&Type(i8_), &Type(i64_))
	assert !width_can_widen(&Type(i64_), &Type(i8_))
	assert width_can_widen(&Type(u8_), &Type(u16_))
	assert !width_can_widen(&Type(u16_), &Type(u8_))
	assert width_can_widen(&Type(u8_), &Type(i16_))
	assert !width_can_widen(&Type(u16_), &Type(i8_))
	assert !width_can_widen(&Type(i8_), &Type(u16_))
	assert width_can_widen(&Type(i8_), &Type(i8_))
	assert !width_can_widen(&Type(f32_), &Type(int_))
	assert !width_can_widen(&Type(int_), &Type(string_))
}
