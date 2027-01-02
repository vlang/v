struct IntegerRecord {
	value u129
	delta i17
}

fn keep_integer[T](value T) T {
	return value
}

fn widen_integer(a u24, b u32) u32 {
	return a + b
}

fn carry_integer(n u256) u256 {
	return n
}

fn test_integer_width_and_storage() {
	assert bitsof(i1) == 1
	assert bitsof(u24) == 24
	assert bitsof(u128) == 128
	assert bitsof(i65535) == 65535
	assert sizeof(i1) == 1
	assert sizeof(u24) == 3
	assert sizeof(i48) == 6
	assert sizeof(u129) == 17
	assert sizeof(i257) == 33
	assert sizeof(u65535) == 8192
	assert typeof(u7(3)).name == 'u7'
	assert typeof(i257(-1) >>> 1).name == 'u257'
	assert typeof(u24(1) + u32(2)).name == 'u32'
	assert keep_integer(u129(2)) == 2
}

fn test_integer_local_names() {
	i1 := 5
	u1 := i1 + 1
	assert u1 == 6
}

fn test_small_unsigned_width_arithmetic() {
	for x in 0 .. 32 {
		a := u5(x)
		for y in 0 .. 32 {
			b := u5(y)
			assert int(a + b) == (x + y) & 31
			assert int(a - b) == (x - y) & 31
			assert int(a * b) == (x * y) & 31
			if y != 0 {
				assert int(a / b) == x / y
				assert int(a % b) == x % y
			}
			assert (a < b) == (x < y)
			assert int(a ^ b) == x ^ y
			assert int(a & b) == x & y
			assert int(a | b) == x | y
		}
	}
}

fn as_signed_five_bits(value int) int {
	return ((value + 16) & 31) - 16
}

fn test_small_signed_width_arithmetic() {
	for x in -16 .. 16 {
		a := i5(x)
		assert int(-a) == as_signed_five_bits(-x)
		assert int(~a) == ~x
		for y in -16 .. 16 {
			b := i5(y)
			assert int(a + b) == as_signed_five_bits(x + y)
			assert int(a - b) == as_signed_five_bits(x - y)
			assert int(a * b) == as_signed_five_bits(x * y)
			if y != 0 {
				assert int(a / b) == as_signed_five_bits(x / y)
				assert int(a % b) == x % y
			}
			assert (a < b) == (x < y)
		}
	}
}

fn test_promoted_compact_arithmetic() {
	a := i32(-9)
	b := u24(2)
	assert a / b == -4
	assert a % b == -1
	assert b / a == 0
	assert b % a == 2
	assert a < b
	assert b > a
	c := u24(0xffffff)
	assert a / c == 0
	assert c / a == -1864135
	assert a < c
	assert c > a
}

fn test_mixed_sign_integer_ordering() {
	for x in -64 .. 64 {
		a := i7(x)
		for y in 0 .. 128 {
			b := u7(y)
			assert (a < b) == (x < y)
			assert (a >= b) == (x >= y)
			assert (b > a) == (y > x)
			assert (b <= a) == (y <= x)
		}
	}
	s := i24(-1)
	u := u24(0xffffff)
	assert s < u
	assert u > s
	wide := u129(1) << 128
	negative := i65(-1)
	assert negative < wide
	assert wide > negative
	assert wide > i65(7)
	assert (u128(1) << 127) > negative
	assert i129(-1) < u129(0)
	assert i129(0) < wide
}

fn test_integer_power_wraps_at_declared_width() {
	a := u7(6)
	assert a ** 3 == 88
	assert a ** 0 == 1
	assert a ** 128 == 0
	b := i7(6)
	assert b ** 3 == -40
	assert -b ** 2 == -36
	assert (-b) ** 2 == 36
	assert i7(-1) ** (-3) == -1
	assert b ** (-2) == 0
	assert u65(0x100000000) ** 2 == u65(1) << 64
	assert u65(0x100000000) ** 3 == 0
	assert u129(2) ** 128 == u129(1) << 128
	mut compact := u24(4096)
	compact **= 2
	assert compact == 0
	mut values := [u7(6), u7(5)]
	values[0] **= 3
	assert values[0] == 88
	assert values[1] == 5
	mut packed := [3]u7{packed: true}
	packed[0] = 127
	packed[1] = 6
	packed[2] = 127
	packed[1] **= 3
	assert packed[0] == 127
	assert packed[1] == 88
	assert packed[2] == 127
}

fn test_integer_carries_and_shifts() {
	mut a := u24(0xff_ffff)
	a++
	assert a == 0
	a += 5
	assert widen_integer(a, 2) == 7
	assert i48(-10) >> 36 == -1
	assert u1(1) + u1(1) == 0
	assert i1(-1) + i1(-1) == 0
	assert u65(0x1ffffffffffffffff) + 1 == 0
	assert (u256(1) << 255) * 2 == 0
	assert (u256(1) << 100) * (u256(1) << 100) == u256(1) << 200
	assert u256(123) == carry_integer(123)
	assert u256(-1) > 0
	assert i256(-1) < 0
	assert u256(u128(1) << 100) == (u256(1) << 100)
	assert u128(u256(1) << 100) == (u128(1) << 100)
	assert u65(1) + u128(1) == u128(2)
	assert u64(i7(-1)) == ~u64(0)
	assert i257(i7(-1)) == -1
	assert i7(i257(-1)) == -1
	assert (u65535(1) << 65534) >> 65534 == 1
}

fn test_multiword_division_and_formatting() {
	power := u256(0x100000000000000000000000000000000)
	assert power.str() == '340282366920938463463374607431768211456'
	assert power / (u256(1) << 64) == (u256(1) << 64)
	assert (power - 1) % (u256(1) << 64) == u256(18446744073709551615)
	mut b := i257(-1234567)
	b *= 5
	assert b / 5 == i257(-1234567)
	assert b % 100 == -35
	assert (-b).str() == '6172835'
	assert (b >> 2).str() == '-1543209'
	assert (b >>> 250) == 127
	assert '${b}' == '-6172835'
	a := u24(0x800000)
	assert '${a:08x}' == '00800000'
	assert a.hex() == '800000'
	assert u65(5).bin() == '101'
}

fn test_integer_in_containers() {
	obj := IntegerRecord{ value: u129(7) }
	assert obj.value == 7
	assert obj.delta == 0
	mut list := [u129(7), u129(8)]
	list[0] += 3
	assert list[0] == 10
	mut m := map[u256]string{}
	m[u256(0)] = 'low'
	m[u256(1) << 192] = 'high'
	assert m[u256(0)] == 'low'
	assert m[u256(1) << 192] == 'high'
}

struct Compact {
	before u8
	value  u24
	after  u8
}

fn test_compact_integer_storage_and_packed_arrays() {
	assert sizeof(u24) == 3
	assert sizeof(i17) == 3
	assert sizeof(u129) == 17
	assert sizeof(Compact) == 5
	assert sizeof([8]u7) == 8
	assert sizeof([8]u7{packed: true}) == 7
	mut a := [8]u7{packed: true}
	assert a.len == 8
	for i in 0 .. 8 { a[i] = u7(i * 13 + 1) }
	for i in 0 .. 8 {
		assert int(a[i]) == i * 13 + 1
	}
	a[3]++
	a[6] += 5
	assert a[3] == 41
	assert a[6] == 84
	assert a[7] == 92
	for index, value in a {
		assert value == a[index]
	}
	assert a.str() == '[1, 14, 27, 41, 53, 66, 84, 92]'
	mut b := []i9{len: 4, packed: true}
	b[2] = i9(-200)
	b[1] = 100
	assert b[2] == -200
	assert b[1] == 100
	mut c := [3]u65{packed: true}
	c[1] = u65(1) << 64
	assert c[1] == u65(1) << 64
	assert c[2] == 0
	mut d := [u24(1), u24(16777215), u24(4)]
	d[1] += 5
	assert d[1] == 4
	assert d[0] == 1
	assert d[2] == 4
}

struct PackedRow {
mut:
	flag u8
	cols [8]u7{packed: true}
	last u8
}

fn read_packed(a [8]u7{packed: true}) u7 {
	return a[3]
}

fn test_integer_arrays_in_records_and_parameters() {
	assert sizeof(PackedRow) == 9
	mut r := PackedRow{}
	r.cols[3] = 77
	assert read_packed(r.cols) == 77
	mut other := []u7{len: 8, packed: true}
	other[3] = 101
	assert sizeof(other) == 7
	assert other.len == 8
	assert read_packed(other) == 101
	assert r.last == 0
	assert r.cols[2] == 0
	mut seq := [3]u24{}
	seq[0] = 16777215
	seq[0]++
	assert seq[0] == 0
	assert seq[1] == 0
	assert sizeof([3]u24) == 9
	x := u24(3)
	y := u32(4)
	assert x + y == 7
	assert i17(-55555) >> 3 == -6945
	assert u24(1) << 19 == 0x80000
	assert u24(16777215).hex() == 'ffffff'
}

type Count = u24

const boundary = u129(1) << 100

fn optional_integer(value u24) ?u24 {
	if value == 0 { return none }
	return value
}

fn integer_result(value i129) !i129 {
	if value == 0 { return error('zero') }
	return value
}

fn increment_integer[T](a T) T { return a + T(1) }

fn test_integer_alias_generic_option_result_and_conversion_boundaries() {
	assert boundary == u129(1) << 100
	n := Count(0xffffff)
	assert n + 1 == 0
	assert int(n) == 0xffffff
	assert increment_integer(u24(0xffffff)) == 0
	assert increment_integer(u257(0)) == 1
	n1 := optional_integer(7) or { panic('bad') }
	assert n1 == 7
	n2 := integer_result(-5) or { panic(err) }
	assert n2 == -5
	assert u24(u65(-1)) == u24(-1)
	assert u65(u24(-1)) == 16777215
	assert i65(i24(-1)) == -1
	assert i24(-123).str() == '-123'
	assert u129(0x1ffffffffffffffffffffffffffffffff).hex() == '1ffffffffffffffffffffffffffffffff'
}

fn test_integer_stride_map_keys_and_packed_byte_boundary() {
	mut pixels := [5]u24{}
	pixels[1] = 0xff0000
	pixels[2] = 0x00ff00
	pixels[3] = 0x0000ff
	pixels[1] += 0x010000
	assert pixels[1] == 0
	assert pixels[2] == u24(0x00ff00)
	assert pixels[3] == u24(0xff)
	assert sizeof(pixels) == 15
	mut m := map[u24]string{}
	m[u24(0x10000)] = 'one'
	m[u24(0x20000)] = 'two'
	assert m[u24(0x10000)] == 'one'
	assert m[u24(0x20000)] == 'two'
	mut z := [16]u1{packed: true}
	z[7] = 1
	z[8] = 1
	z[7] ^= 1
	assert z[8] == 1
	assert z[7] == 0
	assert sizeof(z) == 2
}

fn compact_to_float(value i24) f64 {
	return f64(value)
}

fn float_to_compact(value f64) i24 {
	return i24(value)
}

fn test_float_compact_integer_conversions() {
	assert compact_to_float(i24(-123)) == -123.0
	assert float_to_compact(-123.75) == i24(-123)
	value := u24(16777215)
	assert f32(value) == 16777215.0
	assert u24(f64(value)) == value
}

struct FloatConstRecord {
	x f64
}

const const_u24_add_f64 = 1.5 + u24(1)
const const_u24_lt_f64 = 1.5 < u24(2)
const const_u24_to_f64 = f64(u24(1))
const const_u24_to_f32 = f32(u24(1))
const const_u24_fixed_f64 = [1.5, u24(1)]!
const const_u24_struct_f64 = FloatConstRecord{
	x: u24(1)
}
const const_u24_sum = u24(1) + u24(2)

fn test_float_compact_integer_operations() {
	assert const_u24_add_f64 == 2.5
	assert const_u24_lt_f64
	assert const_u24_to_f64 == 1.0
	assert const_u24_to_f32 == f32(1.0)
	assert const_u24_fixed_f64[0] == 1.5 && const_u24_fixed_f64[1] == 1.0
	assert const_u24_struct_f64.x == 1.0
	assert const_u24_sum == u24(3)

	mut list := [1.5]
	list << u24(1)
	list << i24(-2)
	list << u7(3)
	list << Count(4)
	list << [u24(5), u24(6)]
	assert list == [1.5, 1.0, -2.0, 3.0, 4.0, 5.0, 6.0]
	assert [1.5, u24(2)] == [1.5, 2.0]
	assert [f32(1.5), u24(2)] == [f32(1.5), f32(2.0)]
	fixed := [1.5, u24(2)]!
	assert fixed[0] == 1.5 && fixed[1] == 2.0

	mut x := 1.5
	x += u24(2)
	assert x == 3.5
	x -= i24(-1)
	assert x == 4.5
	x *= u24(2)
	assert x == 9.0
	x /= u24(3)
	assert x == 3.0
	x **= u24(2)
	assert x == 9.0

	assert 1.5 + u24(1) == 2.5
	assert u24(1) + 1.5 == 2.5
	assert x + u24(1) == 10.0
	assert u24(1) + x == 10.0
	assert 1.5 - i24(-2) == 3.5
	assert 1.5 * u24(3) == 4.5
	assert 3.0 / u24(2) == 1.5
	assert 1.5 ** u24(2) == 2.25
	assert -i24(2) ** 2.0 == -4.0
	assert (-i24(2)) ** 2.0 == 4.0
	assert f32(1.5) + u24(1) == f32(2.5)

	assert 1.0 == u24(1)
	assert 1.5 != u24(1)
	assert 1.5 < u24(2)
	assert u24(2) > 1.5
	assert u24(1) in 0.0..2.0

	m := {
		'a': 1.5
		'b': u24(2)
		'c': u7(3)
		'd': Count(4)
	}
	assert m['a'] == 1.5
	assert m['b'] == 2.0
	assert m['c'] == 3.0
	assert m['d'] == 4.0

	mut calls := [0]
	next_u24 := fn [mut calls] () u24 {
		calls[0]++
		return u24(2)
	}
	sum := 1.5 + next_u24()
	assert sum == 3.5
	assert calls[0] == 1
}

fn test_compact_integer_indices() {
	index := u24(1)
	mut dynamic := [11, 22, 33]
	mut fixed := [3]int{}
	mut packed := [3]u7{packed: true}
	assert dynamic[index] == 22
	dynamic[index] = 44
	fixed[index] = dynamic[index]
	packed[index] = 45
	assert fixed[index] == 44
	assert int(packed[index]) == 45
}
