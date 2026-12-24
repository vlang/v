module types

import v.flat

fn test_platform_int_spelling_follows_target_and_portable_mode() {
	saved_bits := platform_int_bits()
	defer {
		set_platform_int_bits(saved_bits)
	}
	set_platform_int_bits(64)
	assert platform_int_bits() == 64
	assert platform_int_c_spelling() == 'i64'
	set_platform_int_bits(32)
	assert platform_int_bits() == 32
	assert platform_int_c_spelling() == 'i32'
	// Any non-32 bit request selects the 64-bit spelling.
	set_platform_int_bits(16)
	assert platform_int_bits() == 64
	// Portable C spells int with its own name but keeps the checked width.
	set_portable_platform_int()
	assert platform_int_c_spelling() == portable_int_c_type
	assert platform_int_bits() == 64
}

fn test_builtin_type_returns_none_for_unknown_names() {
	assert builtin_type('int')? == Type(int_)
	assert builtin_type('u8')? == Type(u8_)
	assert builtin_type('missing') == none
	assert builtin_type('') == none
}

fn test_integer_type_or_unknown_resolves_custom_and_packed_widths() {
	custom := builtin_type_value('u7')
	if custom is Primitive {
		assert custom.props == .integer | .unsigned
		assert custom.size == 7
	} else {
		assert false, 'u7 should be a Primitive'
	}
	signed := builtin_type_value('i9')
	if signed is Primitive {
		assert signed.props == .integer
		assert signed.size == 9
	} else {
		assert false, 'i9 should be a Primitive'
	}
	// A zero width spelling is not a number, so it stays unknown.
	assert builtin_type_value('u0') is Unknown
	assert builtin_type_value('nope') is Unknown
	packed := builtin_type_value(flat.packed_array_name('4', 'u8'))
	if packed is ArrayFixed {
		assert packed.len == 4
		assert packed.is_packed
		assert packed.elem_type is Primitive
	} else {
		assert false, 'a packed array spelling should be an ArrayFixed'
	}
}
