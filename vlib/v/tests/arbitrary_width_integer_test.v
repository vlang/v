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
	assert sizeof(u24) == 4
	assert sizeof(i48) == 8
	assert sizeof(u129) == 24
	assert sizeof(i257) == 40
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
