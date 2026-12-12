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

const expected_hex_001 = 1
const expected_hex_010 = 16
const expected_hex_100 = 256

fn test_enum_hex() {
	assert expected_hex_001 == int(WDecimal.a)
	assert expected_hex_010 == int(WDecimal.b)
	assert expected_hex_100 == int(WDecimal.c)
	assert int(WHex.a) == expected_hex_001
	assert int(WHex.b) == expected_hex_010
	assert int(WHex.c) == expected_hex_100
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

enum SmallEnum as i8 {
	a = -1
	b = -4
	c
	d = 5
	e
}

struct SmallEnumWrap {
	value SmallEnum
}

enum BigEnum as u64 {
	a = 0xABCD_EF09_1234_5678
	b = 0xFFFF_FFFF_FFFF_FFF0
	c
	d = 5
	e
}

enum BigIEnum as i64 {
	a = -999_999_999_999
	b = -900_000_000_000
	c
	d = 900_000_000_000
	e
}

fn test_small_enum() {
	dump(sizeof(SmallEnum))
	assert sizeof(SmallEnum) == 1
	assert sizeof(SmallEnumWrap) == 1
	dump(i8(SmallEnum.a))
	dump(i8(SmallEnum.b))
	dump(i8(SmallEnum.c))
	dump(i8(SmallEnum.d))
	dump(i8(SmallEnum.e))
	assert i8(SmallEnum.a) == -1
	assert i8(SmallEnum.b) == -4
	assert i8(SmallEnum.c) == -3
	assert i8(SmallEnum.d) == 5
	assert i8(SmallEnum.e) == 6
}

fn test_big_enum() {
	assert sizeof(BigIEnum) == 8
	assert BigEnum.a.str() == 'a'
	assert BigEnum.b.str() == 'b'
	assert BigEnum.c.str() == 'c'
	assert BigEnum.d.str() == 'd'
	assert BigEnum.e.str() == 'e'
	dump(u64(BigEnum.a))
	dump(u64(BigEnum.b))
	dump(u64(BigEnum.c))
	dump(u64(BigEnum.d))
	dump(u64(BigEnum.e))
	assert sizeof(BigEnum) == 8
	assert u64(BigEnum.a) == 0xABCD_EF09_1234_5678
	assert u64(BigEnum.b) == 0xFFFF_FFFF_FFFF_FFF0
	assert u64(BigEnum.c) == 0xFFFF_FFFF_FFFF_FFF1
	assert u64(BigEnum.d) == 5
	assert u64(BigEnum.e) == 6
}

fn test_big_ienum() {
	assert sizeof(BigIEnum) == 8
	assert BigIEnum.a.str() == 'a'
	assert BigIEnum.b.str() == 'b'
	assert BigIEnum.c.str() == 'c'
	assert BigIEnum.d.str() == 'd'
	assert BigIEnum.e.str() == 'e'
	dump(i64(BigIEnum.a))
	dump(i64(BigIEnum.b))
	dump(i64(BigIEnum.c))
	dump(i64(BigIEnum.d))
	dump(i64(BigIEnum.e))
	assert sizeof(BigIEnum) == 8
	assert i64(BigIEnum.a) == -999999999999
	assert i64(BigIEnum.b) == -900000000000
	assert i64(BigIEnum.c) == -899999999999
	assert i64(BigIEnum.d) == 900000000000
	assert i64(BigIEnum.e) == 900000000001
}
