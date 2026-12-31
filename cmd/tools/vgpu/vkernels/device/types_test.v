module device

fn check_type_test(input string) TypeTest {
	mut src := input.bytes()
	src << [u8(0), 0, 0, 0]
	mut tokens := []Token{len: src.len}
	tokenize(src, mut tokens, 0, u32(input.len))
	// The first two tokens are the parameter name and its concrete argument.
	return type_test(src, tokens, 2, 0, 1)
}

fn test_optional_sum_type_identity() {
	for id in [u32(0), 1, 65535] {
		t := optional_sum_base + id
		assert optional_sum(t)
		assert optional_sum_payload(t) == sum_value_base + id
	}
	assert !optional_sum(optional_sum_base - 1)
	assert !optional_sum(optional_sum_base + 65536)
}

fn test_constant_reference_preserves_declaration() {
	record_base := record_ref_base - 65536
	for id in [u32(0), 1, 65535] {
		assert constant_reference(sum_value_base + id, record_base, false) == sum_ref_base + id
		assert constant_reference(sum_ref_base + id, record_base, false) == 0
		assert constant_reference(record_base + id, record_base, true) == record_ref_base + id
		assert constant_reference(record_base + id, record_base, false) == 0
	}
	assert constant_reference(1, record_base, false) == 0
	assert constant_reference(2 * sum_value_base, record_base, false) == 0
}

fn test_concrete_predicates() {
	assert check_type_test('T int T is int') == TypeTest{5, true}
	assert check_type_test('T u64 T is uint') == TypeTest{5, false}
	assert check_type_test('T rune T !is int') == TypeTest{6, true}
	assert check_type_test('T u8 T is $int') == TypeTest{6, true}
	assert check_type_test('T f64 T is $float') == TypeTest{6, true}
	assert check_type_test('T voidptr T !in [rune, $pointer]') == TypeTest{11, false}
	assert check_type_test('T bool T in [int, string]') == TypeTest{9, false}
	assert check_type_test('T int u32 is u32') == TypeTest{5, true}
	for bad in ['T int T is $unknown', 'T u8 T is', 'T uint T in []', 'T u8 T in [u8',
		'T u8 T in [u8, unknown]', 'T bool Other is bool'] {
		assert check_type_test(bad).next == 0, bad
	}
}

fn test_overlapping_union_fields() {
	mut code := ArrayCode{ code: []u32{len: 12}, limit: 12 }
	for member in [u32(1), 2, 4, 8, 1 | signed_member, 2 | signed_member] {
		union_store(mut code, union_member | member)
		union_load(mut code, union_member | member)
	}
	assert code.err == 0
	assert code.code == [u32(0x39000001), 0x39400000, 0x79000001, 0x79400000, 0xb9000001, 0xb9400000,
		0xf9000001, 0xf9400000, 0x39000001, 0x39800000, 0x79000001, 0x79800000]
}

fn test_reference_links() {
	assert !record_link(record_link_base - 1)
	assert record_link(record_link_base)
	assert record_link(record_link_limit - 1)
	assert !record_link(record_link_limit)
	assert link_target(record_link_base + 37) == record_ref_base + 37
	input := '&q.head &(*link).next &q.items[0] *link = item'
	mut src := input.bytes()
	src << [u8(0), 0, 0, 0]
	mut tokens := []Token{len: src.len}
	tokenize(src, mut tokens, 0, u32(input.len))
	assert link_address(tokens, 0) == LinkAddress{1, 3, false}
	assert link_address(tokens, 4) == LinkAddress{7, 10, true}
	assert link_address(tokens, 11).base == 0
	assert !indirect_store(tokens, 6)
	assert indirect_store(tokens, 18)
}

fn test_reference_instructions() {
	mut a := ArrayCode{ code: []u32{len: 5}, limit: 5 }
	link_field_address(mut a, 0, false)
	assert a.pc == 0
	link_field_address(mut a, 3, true)
	load_reference(mut a)
	store_reference(mut a, 0)
	store_reference(mut a, 2)
	assert a.code == [u32(0xf9400000), 0x91006000, 0xf9400000, 0xf9000020, 0xf9000820]
	assert a.err == 0
	store_reference(mut a, 0)
	assert a.err == 11
}

fn test_inner_map_keeps_element_and_key_types_separate() {
	for key in 0 .. 4 {
		for element in [u32(1), 11, (1 << 17) | 3] {
			packed := element | (u32(key) << inner_key_shift)
			assert inner_map_offset(packed) == (u32(key) * map_key_unit) | element
		}
	}
	for flags in [map_enum_flag, map_record_flag, map_enum_flag | map_record_flag] {
		assert inner_map_offset(flags | 0xffff) == flags | 0xffff
	}
}

fn test_map_reference_preserves_map_type() {
	assert !map_reference(alias_pointer_limit - 1)
	assert !map_reference(map_ref_limit)
	for value in [u32(2) * map_key_unit + 1, 6 * map_key_unit + 65535] {
		assert map_reference(map_ref_base + value)
		assert map_read_type(map_ref_base + value) == value
		assert map_read_type(value) == value
	}
}

fn test_alias_key_keeps_the_declaration_id_and_value_type() {
	for id in [u32(0), 42, 65535] {
		for kind in [u32(1), 2, 3, alias_last] {
			for list in [false, true] {
				offset := alias_key_offset(id, kind, list)
				assert offset < alias_key_slots
				assert offset & 65535 == id
				assert alias_key_value(offset) == if list { array_unit + kind } else { kind }
			}
		}
	}
}
