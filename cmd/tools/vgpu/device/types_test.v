module device

fn check_type_test(input string) TypeTest {
	mut src := input.bytes()
	src << [u8(0), 0, 0, 0]
	mut tokens := []Token{len: src.len}
	tokenize(src, mut tokens, 0, u32(input.len))
	// The first two tokens are the parameter name and its concrete argument.
	return type_test(src, tokens, 2, 0, 1)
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
