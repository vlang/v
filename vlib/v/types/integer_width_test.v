module types

fn test_integer_width_storage_and_interner() {
	mut table := new_type_interner()
	for bits, bytes in {
		1:     1
		7:     1
		9:     2
		24:    3
		33:    5
		65:    9
		129:   17
		256:   32
		257:   33
		65535: 8192
	} {
		for props in [Properties.integer, Properties.integer | .unsigned] {
			p := Primitive{ props: props, size: u16(bits) }
			assert p.storage_bytes() == bytes
			assert p.is_custom_integer()
			value := Type(p)
			id, got := table.intern_locked(value, semantic_type_hash(value))
			table.remember_canonical_type(value, table.entries[int(id)])
			assert *got == value
			assert *table.recent_canonical_type(value).typ == value
		}
	}
}

fn test_wide_custom_integer_float_mix() {
	u24_type := Type(Primitive{ props: .integer | .unsigned, size: 24 })
	u65_type := Type(Primitive{ props: .integer | .unsigned, size: 65 })
	u192_type := Type(Primitive{ props: .integer | .unsigned, size: 192 })
	f64_type := Type(f64_)
	f32_type := Type(f32_)
	assert !is_wide_custom_integer(u24_type)
	assert !is_wide_custom_integer(Type(i128_))
	assert !is_wide_custom_integer(Type(u128_))
	assert is_wide_custom_integer(u65_type)
	assert is_wide_custom_integer(u192_type)
	assert !is_unsupported_float_custom_integer_mix(u24_type, f64_type)
	assert !is_unsupported_float_custom_integer_mix(Type(i128_), f64_type)
	assert is_unsupported_float_custom_integer_mix(u65_type, f64_type)
	assert is_unsupported_float_custom_integer_mix(f32_type, u65_type)
	assert is_unsupported_float_custom_integer_mix(u192_type, f64_type)
	assert !is_unsupported_float_custom_integer_mix(u65_type, u192_type)
}
