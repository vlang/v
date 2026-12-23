import math
import net.conv

fn test_htonf32_is_an_involution() {
	assert conv.htonf32(conv.htonf32(f32(1.0))) == f32(1.0)
	assert conv.htonf32(conv.htonf32(f32(0.5))) == f32(0.5)
	assert conv.htonf32(conv.htonf32(f32(-2.5))) == f32(-2.5)
	assert conv.htonf32(conv.htonf32(f32(3.14159))) == f32(3.14159)
}

fn test_htonf64_is_an_involution() {
	assert conv.htonf64(conv.htonf64(1.0)) == 1.0
	assert conv.htonf64(conv.htonf64(1.5)) == 1.5
	assert conv.htonf64(conv.htonf64(-2.5)) == -2.5
	assert conv.htonf64(conv.htonf64(3.14159)) == 3.14159
}

// htonf32 must swap the bytes of the IEEE 754 pattern on a little endian host.
fn test_htonf32_swaps_the_pattern_bytes() {
	$if little_endian {
		assert math.f32_bits(conv.htonf32(f32(1.0))) == u32(0x0000803f)
		assert math.f32_bits(conv.htonf32(f32(0.5))) == u32(0x0000003f)
		assert conv.htonf32(f32(1.0)) != f32(1.0)
	} $else {
		assert conv.htonf32(f32(1.0)) == f32(1.0)
		assert conv.htonf32(f32(0.5)) == f32(0.5)
	}
}

// htonf64 must swap the bytes of the IEEE 754 pattern on a little endian host.
fn test_htonf64_swaps_the_pattern_bytes() {
	$if little_endian {
		assert math.f64_bits(conv.htonf64(1.0)) == u64(0x000000000000f03f)
		assert math.f64_bits(conv.htonf64(-2.5)) == u64(0x00000000000004c0)
		assert conv.htonf64(1.0) != 1.0
	} $else {
		assert conv.htonf64(1.0) == 1.0
		assert conv.htonf64(-2.5) == -2.5
	}
}

fn check[T](f fn (a T) T, finv fn (b T) T, x T) {
	a := f(x)
	b := finv(a)
	assert b == x
	// eprintln('> x: ${x:10} | a: ${a:10} | b: ${b:10}')
	$if little_endian {
		assert a != b
	}
	$if big_endian {
		assert a == b
	}
}

fn test_hton64_ntoh64() {
	assert 0 == conv.hton64(0)
	assert 0 == conv.ntoh64(0)
	assert 0xFFFF_FFFF_FFFF_FFFF == conv.ntoh64(0xFFFF_FFFF_FFFF_FFFF)
	assert 0xFFFF_FFFF_FFFF_FFFF == conv.hton64(0xFFFF_FFFF_FFFF_FFFF)
	for x in [u64(1), 2, 128, 65536, 2147483648] {
		check(conv.hton64, conv.ntoh64, x)
	}
}

fn test_hton32_ntoh32() {
	assert 0 == conv.hton32(0)
	assert 0 == conv.ntoh32(0)
	assert 0xFFFF_FFFF == conv.ntoh32(0xFFFF_FFFF)
	assert 0x0101_0101 == conv.hton32(0x0101_0101)
	for x in [u32(1), 2, 128, 65536, 2147483648] {
		check(conv.hton32, conv.ntoh32, x)
	}
}

fn test_hton16_ntoh16() {
	assert 0 == conv.hton16(0)
	assert 0 == conv.ntoh16(0)
	assert 0xFFFF == conv.ntoh16(0xFFFF)
	assert 0x0101 == conv.hton16(0x0101)
	for x in [u16(1), 2, 128, 65534] {
		check(conv.hton16, conv.ntoh16, x)
	}
}

fn test_varinttou64_u64tovarint() {
	b0 := conv.u64tovarint(0)!
	assert b0 == [u8(0)]
	b1 := conv.u64tovarint(1)!
	assert b1 == [u8(1)]
	mp := {
		u64(128):         [u8(0b01000000), 0b10000000]
		1024:             [u8(0b01000100), 0b00000000]
		0xffff:           [u8(0b10000000), 0, 0xff, 0xff]
		u64(1) << 62 - 1: [u8(0xff), 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff]
	}
	for k, v in mp {
		println('${k:b}:${v}')
		n, len := conv.varinttou64(v)!
		assert n == k
		assert int(len) == v.len
		rn := conv.u64tovarint(k)!
		assert rn == v
	}
	// 2^62 has no 8 byte encoding left, so it is rejected, not silently lost:
	// its top bit would be overwritten by the msb marker and it decoded back as 0
	if _ := conv.u64tovarint(u64(1) << 62) {
		assert false, '2^62 must not be encodable'
	}
}

fn test_reverse_bytes_u64() {
	assert 0 == conv.reverse_bytes_u64(0)
	assert 0xFFFF_FFFF_FFFF_FFFF == conv.reverse_bytes_u64(0xFFFF_FFFF_FFFF_FFFF)
	assert 0x12345678ABCDEF00 == conv.reverse_bytes_u64(0x00EFCDAB78563412)
}

fn test_reverse_bytes_u32() {
	assert 0 == conv.reverse_bytes_u32(0)
	assert 0xFFFF_FFFF == conv.reverse_bytes_u32(0xFFFF_FFFF)
	assert 0x12345678 == conv.reverse_bytes_u32(0x78563412)
}

fn test_reverse_bytes_u16() {
	assert 0 == conv.reverse_bytes_u16(0)
	assert 0xFFFF == conv.reverse_bytes_u16(0xFFFF)
	assert 0x1234 == conv.reverse_bytes_u16(0x3412)
}
