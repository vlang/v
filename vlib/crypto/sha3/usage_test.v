module sha3

fn test_api_call() {
	input := 'abc'.bytes()

	// Digest generation
	mut digest_224 := new_digest(rate_224, size_224)!
	mut digest_256 := new_digest(rate_256, size_256)!
	mut digest_384 := new_digest(rate_384, size_384)!
	mut digest_512 := new_digest(rate_512, size_512)!
	mut digest_keccak_224 := new_digest(rate_224, size_224, padding: .keccak)!
	mut digest_keccak_256 := new_digest(rate_256, size_256, padding: .keccak)!
	mut digest_keccak_384 := new_digest(rate_384, size_384, padding: .keccak)!
	mut digest_keccak_512 := new_digest(rate_512, size_512, padding: .keccak)!

	// Result should be same as shortened version
	assert digest_224 == new224()!
	assert digest_256 == new256()!
	assert digest_384 == new384()!
	assert digest_512 == new512()!
	assert digest_keccak_256 == new256keccak()!
	assert digest_keccak_512 == new512keccak()!

	// Should not panic
	digest_224.write(input)!
	digest_256.write(input)!
	digest_384.write(input)!
	digest_512.write(input)!
	digest_keccak_224.write(input)!
	digest_keccak_256.write(input)!
	digest_keccak_384.write(input)!
	digest_keccak_512.write(input)!

	// Result should be same as shortened version
	assert digest_224.checksum() == sum224(input)
	assert digest_256.checksum() == sum256(input)
	assert digest_384.checksum() == sum384(input)
	assert digest_512.checksum() == sum512(input)
	assert digest_keccak_224.checksum().len == size_224
	assert digest_keccak_256.checksum() == keccak256(input)
	assert digest_keccak_384.checksum().len == size_384
	assert digest_keccak_512.checksum() == keccak512(input)

	for size in 1 .. 65 {
		// Digest generation
		mut digest_xof_128 := new_digest(xof_rate_128, size, padding: .xof)!
		mut digest_xof_256 := new_digest(xof_rate_256, size, padding: .xof)!

		// Result should be same as shortened version
		assert digest_xof_128 == new_xof_digest(xof_rate_128, size)!
		assert digest_xof_256 == new_xof_digest(xof_rate_256, size)!
		assert digest_xof_128 == new128xof(size)!
		assert digest_xof_256 == new256xof(size)!

		// Should not panic
		digest_xof_128.write(input)!
		digest_xof_256.write(input)!
	}

	// Should be AbsorptionRateError
	if _ := new_digest(rate_224, size_256) {
		assert false, 'new_digest(sha3.rate_224, sha3.size_256) should be error'
	}
	if _ := new_digest(rate_224, size_256, padding: .keccak) {
		assert false, 'new_digest(sha3.rate_224, sha3.size_256, padding: .keccak) should be error'
	}
	if _ := new_digest(0, size_256) {
		assert false, 'new_digest(0, sha3.size_256) should be error'
	}
	if _ := new_digest(0, size_256, padding: .keccak) {
		assert false, 'new_digest(0, sha3.size_256, padding: .keccak) should be error'
	}

	// Should be HashSizeError
	if _ := new_digest(rate_256, -1) {
		assert false, 'new_digest(sha3.rate_256, -1) should be error'
	}
	if _ := new_digest(rate_256, -1, padding: .keccak) {
		assert false, 'new_digest(sha3.rate_256, -1, padding: .keccak) should be error'
	}
	if _ := new_digest(rate_256, 100) {
		assert false, 'new_digest(sha3.rate_256, -1) should be error'
	}
	if _ := new_digest(rate_256, 100, padding: .keccak) {
		assert false, 'new_digest(sha3.rate_256, -1, padding: .keccak) should be error'
	}

	// Should be XOFSizeError
	if _ := new128xof(-1) {
		assert false, 'new128xof(-1) should be error'
	}
	if _ := new256xof(-1) {
		assert false, 'new256xof(-1) should be error'
	}
	// Shoud be XOFRateError
	if _ := new_xof_digest(0, size_256) {
		assert false, 'new_xof_digest(0, sha3.size_256) should be error'
	}
}

fn test_digest_hashes_a_second_message() {
	abc := 'abc'.bytes()
	xyz := 'xyz'.bytes()
	ab := abc[..2]
	expected_abc := sum256(abc)
	// a checksum must leave the digest reusable: the next message hashes
	// on its own, and further writes do not panic
	mut d := new256() or { panic(err) }
	d.write(abc) or { panic(err) }
	assert d.checksum() == expected_abc
	d.write(xyz) or { panic(err) }
	assert d.checksum() == sum256(xyz)
	d.write(ab[..1]) or { panic(err) }
	d.write(ab[1..]) or { panic(err) }
	assert d.checksum() == sum256(ab)
	// reset restores the initial state explicitly too
	d.write(abc) or { panic(err) }
	d.reset()
	d.write(abc) or { panic(err) }
	assert d.checksum() == expected_abc
}

fn test_digest_reset_boundaries_and_variants() {
	input := []u8{len: rate_224 * 3 + 1, init: u8(index)}
	discard := 'discard'.bytes()
	for size, rate in {
		size_224: rate_224
		size_256: rate_256
		size_384: rate_384
		size_512: rate_512
	} {
		for padding in [Padding.sha3, .keccak] {
			mut d := new_digest(rate, size, padding: padding)!
			for length in [0, rate - 1, rate, rate + 1, rate * 3 + 1] {
				data := input[..length]
				mut fresh := new_digest(rate, size, padding: padding)!
				fresh.write(data)!
				d.write(data[..length / 2])!
				d.write(data[length / 2..])!
				assert d.checksum() == fresh.checksum()
			}
			d.write(discard)!
			d.reset()
			mut fresh := new_digest(rate, size, padding: padding)!
			empty := fresh.checksum()
			assert d.checksum() == empty
			assert d.checksum() == empty
		}
	}
	// Extended-output digests preserve their output size and absorption rate on reset.
	mut xof := new128xof(xof_rate_128 * 2 + 1)!
	message := 'message'.bytes()
	xof.write(message)!
	first := xof.checksum()
	xof.write(message)!
	assert xof.checksum() == first
}
