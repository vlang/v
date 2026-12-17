import hash

fn test_wyhash64_c_full_width_product_vectors() {
	assert hash.wyhash64_c(0, 0) == u64(0xbc956e8ecb2e6e19)
	assert hash.wyhash64_c(1, 0) == u64(0x030f406543ebc24d)
	assert hash.wyhash64_c(u64(1) << 32, 0) == u64(0x25d2c2d96b9881fd)
	assert hash.wyhash64_c(u64(1) << 44, 0) == u64(0x8a487489aaf8d7a5)
	assert hash.wyhash64_c(u64(1) << 63, 0) == u64(0x4c52593c8f813c32)
	assert hash.wyhash64_c(u64(0xffffffffffffffff), 0) == u64(0xbbadee89d92e665d)
	assert hash.wyhash64_c(u64(0x2d358dccaa6c78a5), 0) == u64(0xd08e4d32cfdd8d08)
	assert hash.wyhash64_c(u64(0x2d358dccaa6c78a5), 1) == u64(0xb982ce5d6c11b5e2)
	assert hash.wyhash64_c(0, u64(0x8bb84b93962eacc9)) == u64(0x6c1b23bc04f3e311)
	assert hash.wyhash64_c(1, u64(0x8bb84b93962eacc9)) == u64(0xd3810d578c364f45)
}

fn wymum_reference(a u64, b u64) u64 {
	full := u128(a) * u128(b)
	return u64(full >> 64) ^ u64(full)
}

// wymum is documented as "multiply and mix of a and b", which is exactly the
// 128 bit product's high word xor its low word.
fn test_wymum_matches_u128_product() {
	for a in [u64(0), 1, 2, 0xff, 0x1234567890abcdef, u64(1) << 32, u64(1) << 63,
		u64(18446744073709551615)]! {
		for b in [u64(0), 1, 0x0fedcba098765432, u64(1) << 32, u64(18446744073709551615)]! {
			assert hash.wymum(a, b) == wymum_reference(a, b)
		}
	}
}

fn test_wymum_is_commutative() {
	for a in [u64(1), 0xdeadbeef, u64(1) << 40, u64(18446744073709551615)]! {
		for b in [u64(3), 0xfeedface, u64(1) << 33, u64(18446744073709551614)]! {
			assert hash.wymum(a, b) == hash.wymum(b, a)
		}
	}
}

fn test_wymum_zero_operands() {
	assert hash.wymum(0, 0) == 0
	assert hash.wymum(0, u64(12345)) == 0
	assert hash.wymum(u64(12345), 0) == 0
	assert hash.wymum(u64(18446744073709551615), u64(18446744073709551615)) == u64(18446744073709551615)
}
