enum WHex {
	a = 0x001
	b = 0x010
	c = 0x100
}

enum WDecimal {
	a = 1
	b = 16
	c = 256
}

const ca = 1
const cb = 16
const cc = 256

fn test_enum_hex() {
	assert ca == int(WDecimal.a)
	assert cb == int(WDecimal.b)
	assert cc == int(WDecimal.c)
	assert int(WHex.a) == ca
	assert int(WHex.b) == cb
	assert int(WHex.c) == cc
	assert int(WHex.a) == int(WDecimal.a)
	assert int(WHex.b) == int(WDecimal.b)
	assert int(WHex.c) == int(WDecimal.c)
}

enum Nums as u8 {
	one
	two
	three = 0xff
}

enum Nums2 as u32 {
	one
	two
	three = 0xFFFFFFFF
}

enum Nums3 as u64 {
	one
	two
	three = 0xFFFFFFFFFFFFFFFF
}

fn test_max_unsigned_enum_values() {
	mut a := Nums.one
	assert a == Nums.one
	assert int(Nums.three) == 0xff
	assert Nums.three == unsafe { Nums(255) }

	assert u64(Nums2.three) == 0xFFFFFFFF
	assert u64(Nums3.three) == 0xFFFFFFFFFFFFFFFF
}

const expected_foo_value = $if macos { 1 } $else { 0 }

enum Foo {
	foo = $if macos { 1 } $else { 0 }
	bar
}

fn test_enum_values_from_comptime_if_expr() {
	assert int(Foo.foo) == expected_foo_value
	assert int(Foo.bar) == expected_foo_value + 1
}
