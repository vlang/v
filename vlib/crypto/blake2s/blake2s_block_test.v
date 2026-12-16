module blake2s

import encoding.hex

// from RFC-7693 Appendix B
const expected_m_results = [u32(0x00636261), 0x00000000, 0x00000000, 0x00000000, 0x00000000,
	0x00000000, 0x00000000, 0x00000000, 0x00000000, 0x00000000, 0x00000000, 0x00000000, 0x00000000,
	0x00000000, 0x00000000, 0x00000000]

// from RFC-7693 Appendix B
const expected_v_initial_results = [u32(0x6b08e647), 0xbb67ae85, 0x3c6ef372, 0xa54ff53a, 0x510e527f,
	0x9b05688c, 0x1f83d9ab, 0x5be0cd19, 0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a, 0x510e527c,
	0x9b05688c, 0xe07c2654, 0x5be0cd19]

// from RFC-7693 Appendix B
const expected_v_results = [
	[u32(0x16a3242e), 0xd7b5e238, 0xce8ce24b, 0x927aede1, 0xa7b430d9, 0x93a4a14e, 0xa44e7c31,
		0x41d4759b, 0x95bf33d3, 0x9a99c181, 0x608a3a6b, 0xb666383e, 0x7a8dd50f, 0xbe378ed7, 0x353d1ee6,
		0x3bb44c6b],
	[u32(0x3ae30fe3), 0x0982a96b, 0xe88185b4, 0x3e339b16, 0xf24338cd, 0x0e66d326, 0xe005ed0c,
		0xd591a277, 0x180b1f3a, 0xfcf43914, 0x30db62d6, 0x4847831c, 0x7f00c58e, 0xfb847886, 0xc544e836,
		0x524ab0e2],
	[u32(0x7a3be783), 0x997546c1, 0xd45246df, 0xedb5f821, 0x7f98a742, 0x10e864e2, 0xd4ab70d0,
		0xc63cb1ab, 0x6038da9e, 0x414594b0, 0xf2c218b5, 0x8da0dcb7, 0xd7cd7af5, 0xab4909df, 0x85031a52,
		0xc4edfc98],
	[u32(0x2a8b8cb7), 0x1aca82b2, 0x14045d7f, 0xcc7258ed, 0x383cf67c, 0xe090e7f9, 0x3025d276,
		0x57d04de4, 0x994bacf0, 0xf0982759, 0xf17ee300, 0xd48fc2d5, 0xdc854c10, 0x523898a9, 0xc03a0f89,
		0x47d6cd88],
	[u32(0xc4aa2ddb), 0x111343a3, 0xd54a700a, 0x574a00a9, 0x857d5a48, 0xb1e11989, 0x6f5c52df,
		0xdd2c53a3, 0x678e5f8e, 0x9718d4e9, 0x622cb684, 0x92976076, 0x0e41a517, 0x359dc2be, 0x87a87ddd,
		0x643f9cec],
	[u32(0x3453921c), 0xd7595ee1, 0x592e776d, 0x3ed6a974, 0x4d997cb3, 0xde9212c3, 0x35adf5c9,
		0x9916fd65, 0x96562e89, 0x4ead0792, 0xebfc2712, 0x2385f5b2, 0xf34600fb, 0xd7bc20fb, 0xeb452a7b,
		0xece1aa40],
	[u32(0xbe851b2d), 0xa85f6358, 0x81e6fc3b, 0x0bb28000, 0xfa55a33a, 0x87be1fad, 0x4119370f,
		0x1e2261aa, 0xa1318fd3, 0xf4329816, 0x071783c2, 0x6e536a8d, 0x9a81a601, 0xe7ec80f1, 0xacc09948,
		0xf849a584],
	[u32(0x07e5b85a), 0x069cc164, 0xf9de3141, 0xa56f4680, 0x9e440ad2, 0x9ab659ea, 0x3c84b971,
		0x21dbd9cf, 0x46699f8c, 0x765257ec, 0xaf1d998c, 0x75e4c3b6, 0x523878dc, 0x30715015, 0x397fee81,
		0x4f1fa799],
	[u32(0x435148c4), 0xa5aa2d11, 0x4b354173, 0xd543bc9e, 0xbda2591c, 0xbf1d2569, 0x4fcb3120,
		0x707ada48, 0x565b3fde, 0x32c9c916, 0xeaf4a1ab, 0xb1018f28, 0x8078d978, 0x68ade4b5, 0x9778fda3,
		0x2863b92e],
	[u32(0xd9c994aa), 0xcfec3aa6, 0x700d0ab2, 0x2c38670e, 0xaf6a1f66, 0x1d023ef3, 0x1d9ec27d,
		0x945357a5, 0x3e9ffebd, 0x969fe811, 0xef485e21, 0xa632797a, 0xdeef082e, 0xaf3d80e1, 0x4e86829b,
		0x4deafd3a],
]

// from RFC-7693 Appendix B
const expected_h_results = [u32(0x8c5e8c50), 0xe2147c32, 0xa32ba7e1, 0x2f45eb4e, 0x208b4537,
	0x293ad69e, 0x4c9b994d, 0x82596786]

fn test_mixing_function_g() {
	mut d := new256() or {
		assert false, 'unable to create new 256 bit hash digest: ${err}'
		return
	}

	// set up the message blocks with the value 'abc'
	// the firet block will have the 3 bytes of the text to hash
	// and the rest of the first block and the other 15 blocks
	// will be all zeros.  d.m[1..16] should already be zero.
	d.m[0] = 0x00636261

	// indicate that we have 3 bytes in the message block
	d.t += 3

	// indicate that the message block contains the end of the
	// text being hashed.
	f := true

	// initialize the working vector from the digest and IV values
	mut v := [16]u32{}
	for i in 0 .. 8 {
		v[i] = d.h[i]
		v[i + 8] = iv[i]
	}

	// fold in the 64-bit message length
	v[12] ^= u32(d.t & 0x00000000ffffffff)
	v[13] ^= u32(d.t >> 32)

	// and flip the bits in v[14] because this is the end of the
	// text being hashed.
	if f {
		v[14] = ~v[14]
	}

	for i in 0 .. 16 {
		assert v[i] == expected_v_initial_results[i], 'expeccted expected_v_initial_results[${i}] ${expected_v_initial_results[i]:08x} actual v[${i}] ${v[i]:08x}'
	}

	for i in 0 .. 16 {
		assert d.m[i] == expected_m_results[i], 'expeccted expected_m_results[${i}] ${expected_m_results[i]:08x} actual d.m[${i}] ${d.m[i]:08x}'
	}

	for r in 0 .. expected_v_results.len {
		d.mixing_round(mut v, sigma[r])

		for i in 0 .. 16 {
			assert v[i] == expected_v_results[r][i], 'expeccted expected_v_results[${r}][${i}] ${expected_v_results[r][i]:08x} actual v[${i}] ${v[i]:08x}'
		}
	}

	d.h[0] = d.h[0] ^ v[0] ^ v[8]
	d.h[1] = d.h[1] ^ v[1] ^ v[9]
	d.h[2] = d.h[2] ^ v[2] ^ v[10]
	d.h[3] = d.h[3] ^ v[3] ^ v[11]
	d.h[4] = d.h[4] ^ v[4] ^ v[12]
	d.h[5] = d.h[5] ^ v[5] ^ v[13]
	d.h[6] = d.h[6] ^ v[6] ^ v[14]
	d.h[7] = d.h[7] ^ v[7] ^ v[15]

	for i in 0 .. 8 {
		assert d.h[i] == expected_h_results[i], 'expeccted expected_h_results[${i}] ${expected_h_results[i]:08x} actual d.h[${i}] ${d.h[i]:08x}'
	}
}

// Coverage for the blake2s convenience surface that blake2s_test.v does not
// reach: the 128/160/224-bit constructors and one-shot hashes, every keyed
// variant, new_digest parameter handling, and Digest.str.
//
// The 256-bit unkeyed row for "abc" is the vector published in RFC 7693
// Appendix A. Every other expectation was measured with this compiler and then
// confirmed against CPython 3.13's hashlib.blake2s, an independent RFC 7693
// implementation, so the table is a cross-implementation check rather than a
// recording of this compiler's output.

const abc_input = 'abc'
// The digest methods only read the bytes of these shared fixtures.
const abc_bytes = unsafe { abc_input.str.vbytes(abc_input.len) }
const empty_bytes = []u8{}

// UnkeyedVector is one (digest size, input, digest) triple. `input` is hex.
struct UnkeyedVector {
	size   int
	input  string
	output string
}

// KeyedVector adds the hex encoded MAC key.
struct KeyedVector {
	size   int
	input  string
	key    string
	output string
}

// BoundaryVector is a digest over `len` bytes of the pattern from `pattern`.
struct BoundaryVector {
	len    int
	output string
}

const unkeyed_vectors = [
	UnkeyedVector{
		size:   size256
		input:  ''
		output: '69217a3079908094e11121d042354a7c1f55b6482ca1a51e1b250dfd1ed0eef9'
	},
	// RFC 7693 Appendix A.
	UnkeyedVector{
		size:   size256
		input:  '616263'
		output: '508c5e8c327c14e2e1a72ba34eeb452f37458b209ed63a294d999b4c86675982'
	},
	UnkeyedVector{
		size:   size224
		input:  '616263'
		output: '0b033fc226df7abde29f67a05d3dc62cf271ef3dfea4d387407fbd55'
	},
	UnkeyedVector{
		size:   size160
		input:  '616263'
		output: '5ae3b99be29b01834c3b508521ede60438f8de17'
	},
	UnkeyedVector{
		size:   size128
		input:  '616263'
		output: 'aa4938119b1dc7b87cbad0ffd200d0ae'
	},
	UnkeyedVector{
		size:   size256
		input:  '00'
		output: 'e34d74dbaf4ff4c6abd871cc220451d2ea2648846c7757fbaac82fe51ad64bea'
	},
	UnkeyedVector{
		size:   size256
		input:  '0001020304050607'
		output: 'c7e887b546623635e93e0495598f1726821996c2377705b93a1f636f872bfa2d'
	},
	UnkeyedVector{
		size:   size256
		input:  '54686520717569636b2062726f776e20666f78206a756d7073206f76657220746865206c617a7920646f67'
		output: '606beeec743ccbeff6cbcdf5d5302aa855c256c29b88c8ed331ea1a6bf3c8812'
	},
	UnkeyedVector{
		size:   size224
		input:  '54686520717569636b2062726f776e20666f78206a756d7073206f76657220746865206c617a7920646f67'
		output: 'e4e5cb6c7cae41982b397bf7b7d2d9d1949823ae78435326e8db4912'
	},
	UnkeyedVector{
		size:   size160
		input:  '54686520717569636b2062726f776e20666f78206a756d7073206f76657220746865206c617a7920646f67'
		output: '5a604fec9713c369e84b0ed68daed7d7504ef240'
	},
	UnkeyedVector{
		size:   size128
		input:  '54686520717569636b2062726f776e20666f78206a756d7073206f76657220746865206c617a7920646f67'
		output: '96fd07258925748a0d2fb1c8a1167a73'
	},
]

const keyed_vectors = [
	KeyedVector{
		size:   size256
		input:  '616263'
		key:    '6b'
		output: 'b34bf0a0fd9106b51f4067e3b0e35e4dd53de2073d06d55e2db96786a2bbdc79'
	},
	KeyedVector{
		size:   size224
		input:  '616263'
		key:    '6b'
		output: '57987259db58a3d9085d9a71dc4c3f8a50711b282900d1f1ce279bad'
	},
	KeyedVector{
		size:   size160
		input:  '616263'
		key:    '6b'
		output: '8a598b6c353f80828a44668da0f6d0a082f9bf5e'
	},
	KeyedVector{
		size:   size128
		input:  '616263'
		key:    '6b'
		output: 'f335237426ff5582d0c607ef240684b5'
	},
	KeyedVector{
		size:   size256
		input:  '616263'
		key:    '000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f'
		output: 'a281f725754969a702f6fe36fc591b7def866e4b70173ece402fc01c064d6b65'
	},
	KeyedVector{
		size:   size224
		input:  '616263'
		key:    '000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f'
		output: '68d9475f85fbe4cc53eba9b10c318cdd3b063150f3d7418ec0ffd5be'
	},
	KeyedVector{
		size:   size160
		input:  '616263'
		key:    '000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f'
		output: '3a2bef77b62bbf673ccf403ad0f8d2110e3147b9'
	},
	KeyedVector{
		size:   size128
		input:  '616263'
		key:    '000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f'
		output: '61ba5f165c194692e09d12520cc4c74a'
	},
	KeyedVector{
		size:   size256
		input:  ''
		key:    '6b'
		output: 'e4db13614567e4ed83bed1b46d4d51717081c2eaf18d4b71fd85d487b9572929'
	},
	KeyedVector{
		size:   size128
		input:  ''
		key:    '000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f'
		output: '9536f9b267655743dee97b8a670f9f53'
	},
	KeyedVector{
		size:   size256
		input:  '54686520717569636b2062726f776e20666f78206a756d7073206f76657220746865206c617a7920646f67'
		key:    '6b6579'
		output: 'eec94d00b8c9d214636adfad587bc9c75f271d7a64d9639ef2e959f94da468e6'
	},
	KeyedVector{
		size:   size224
		input:  '54686520717569636b2062726f776e20666f78206a756d7073206f76657220746865206c617a7920646f67'
		key:    '6b6579'
		output: 'e15c7bd304eeb5c610257c7a2804c8dd55be18f64ac2093bcb0da12c'
	},
	KeyedVector{
		size:   size160
		input:  '54686520717569636b2062726f776e20666f78206a756d7073206f76657220746865206c617a7920646f67'
		key:    '6b6579'
		output: 'b232657c51a5783677064dbe373fc04a0e608c16'
	},
	KeyedVector{
		size:   size128
		input:  '54686520717569636b2062726f776e20666f78206a756d7073206f76657220746865206c617a7920646f67'
		key:    '6b6579'
		output: 'f7e1470b0b9afb58dcbafccb1b8b8530'
	},
]

// block_size is 64, so these lengths straddle every write path boundary.
const boundary_vectors = [
	BoundaryVector{
		len:    1
		output: 'e34d74dbaf4ff4c6abd871cc220451d2ea2648846c7757fbaac82fe51ad64bea'
	},
	BoundaryVector{
		len:    63
		output: 'e57cb79487dd57902432b250733813bd96a84efce59f650fac26e6696aefafc3'
	},
	BoundaryVector{
		len:    64
		output: '56f34e8b96557e90c1f24b52d0c89d51086acf1b00f634cf1dde9233b8eaaa3e'
	},
	BoundaryVector{
		len:    65
		output: '1b53ee94aaf34e4b159d48de352c7f0661d0a40edff95a0b1639b4090e974472'
	},
	BoundaryVector{
		len:    127
		output: 'f18417b39d617ab1c18fdf91ebd0fc6d5516bb34cf39364037bce81fa04cecb1'
	},
	BoundaryVector{
		len:    128
		output: '1fa877de67259d19863a2a34bcc6962a2b25fcbf5cbecd7ede8f1fa36688a796'
	},
	BoundaryVector{
		len:    129
		output: '5bd169e67c82c2c2e98ef7008bdf261f2ddf30b1c00f9e7f275bb3e8a28dc9a2'
	},
	BoundaryVector{
		len:    200
		output: '6d244e1a06ce4ef578dd0f63aff0936706735119ca9c8d22d86c801414ab9741'
	},
]

// pattern returns `n` bytes whose value at index i is i mod 256.
fn pattern(n int) []u8 {
	mut b := []u8{len: n}
	for i in 0 .. n {
		b[i] = u8(i)
	}
	return b
}

fn decode_hex(s string) []u8 {
	return hex.decode(s) or { panic('bad hex "${s}": ${err}') }
}

fn sum_with_size(data []u8, size int) []u8 {
	return match size {
		size128 { sum128(data) }
		size160 { sum160(data) }
		size224 { sum224(data) }
		size256 { sum256(data) }
		else { panic('unexpected digest size ${size}') }
	}
}

fn pmac_with_size(data []u8, key []u8, size int) []u8 {
	return match size {
		size128 { pmac128(data, key) }
		size160 { pmac160(data, key) }
		size224 { pmac224(data, key) }
		size256 { pmac256(data, key) }
		else { panic('unexpected digest size ${size}') }
	}
}

fn digest_with_size(key []u8, size int) !&Digest {
	return match size {
		size128 { new_pmac128(key)! }
		size160 { new_pmac160(key)! }
		size224 { new_pmac224(key)! }
		size256 { new_pmac256(key)! }
		else { panic('unexpected digest size ${size}') }
	}
}

fn test_unkeyed_vectors() {
	for v in unkeyed_vectors {
		got := sum_with_size(decode_hex(v.input), v.size)
		assert got.len == v.size, 'input ${v.input}: got ${got.len} bytes, want ${v.size}'
		assert got.hex() == v.output, 'input ${v.input} size ${v.size}'
	}
}

fn test_keyed_vectors() {
	for v in keyed_vectors {
		got := pmac_with_size(decode_hex(v.input), decode_hex(v.key), v.size)
		assert got.len == v.size, 'input ${v.input}: got ${got.len} bytes, want ${v.size}'
		assert got.hex() == v.output, 'input ${v.input} key ${v.key} size ${v.size}'
	}
}

fn test_block_boundary_lengths() {
	input := pattern(boundary_vectors.last().len)
	for v in boundary_vectors {
		got := sum256(input[..v.len])
		assert got.len == size256
		assert got.hex() == v.output, 'length ${v.len}'
	}
}

fn test_multi_block_input() {
	// 100000 bytes exercises the streaming loop well past the last block flush.
	big := []u8{len: 100_000, init: u8(index)}
	got := sum256(big)
	assert got.hex() == '306171e0afc389321a65792391173662539d7a859bf19ab0f7c4b500edd42b48'
}

fn test_named_digest_constructors_match_sum() {
	for v in unkeyed_vectors {
		data := decode_hex(v.input)
		mut d := match v.size {
			size128 { new128()! }
			size160 { new160()! }
			size224 { new224()! }
			size256 { new256()! }
			else { panic('unexpected digest size ${v.size}') }
		}
		d.write(data)!
		assert d.checksum() == sum_with_size(data, v.size), 'input ${v.input} size ${v.size}'
	}
}

fn test_named_keyed_digest_constructors_match_pmac() {
	for v in keyed_vectors {
		data := decode_hex(v.input)
		key := decode_hex(v.key)
		mut d := digest_with_size(key, v.size)!
		d.write(data)!
		assert d.checksum() == pmac_with_size(data, key, v.size), 'input ${v.input} size ${v.size}'
	}
}

fn test_new_digest_matches_named_constructors() {
	for size in [size128, size160, size224, size256]! {
		mut named := match size {
			size128 { new128()! }
			size160 { new160()! }
			size224 { new224()! }
			else { new256()! }
		}
		named.write(abc_bytes)!

		mut generic := new_digest(u8(size), empty_bytes)!
		generic.write(abc_bytes)!

		want := named.checksum()
		got := generic.checksum()
		assert got == want, 'digest size ${size}'
		assert got == sum_with_size(abc_bytes, size), 'digest size ${size}'
	}
}

fn test_new_digest_matches_keyed_constructors() {
	abc := 'abc'.bytes()
	key := decode_hex('000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f')
	for size in [size128, size160, size224, size256] {
		mut generic := new_digest(u8(size), key)!
		generic.write(abc)!
		assert generic.checksum() == pmac_with_size(abc, key, size), 'digest size ${size}'
	}
}

fn test_new_digest_accepts_every_size_1_to_32() {
	for size in 1 .. size256 + 1 {
		mut d := new_digest(u8(size), empty_bytes)!
		d.write(abc_bytes)!
		assert d.checksum().len == size, 'digest size ${size}'
	}
	mut one := new_digest(1, empty_bytes)!
	one.write(abc_bytes)!
	assert one.checksum() == [u8(0x0d)]
}

fn test_new_digest_rejects_out_of_range_hash_size() {
	if _ := new_digest(0, []u8{}) {
		assert false, 'hash size 0 was accepted'
	} else {
		assert err.msg() == 'Hash size 0 must be between 1 and 32'
	}

	new_digest(33, []u8{}) or {
		assert err.msg() == 'Hash size 33 must be between 1 and 32'
		return
	}
	assert false, 'hash size 33 was accepted'
}

fn test_new_digest_rejects_oversized_key() {
	new_digest(size256, []u8{len: 33}) or {
		assert err.msg() == 'Key size 33 must be between 0 and 32'
		return
	}
	assert false, 'a 33 byte key was accepted'
}

fn test_empty_key_is_the_same_as_no_key() {
	for v in unkeyed_vectors {
		data := decode_hex(v.input)
		want := sum_with_size(data, size256)
		keyed := pmac256(data, empty_bytes)
		assert keyed == want, 'input ${v.input}'

		mut d := new_pmac256(empty_bytes)!
		d.write(data)!
		assert d.checksum() == want, 'input ${v.input}'
	}
}

fn test_streaming_writes_match_one_shot() {
	mut repeated := new256()!
	for _ in 0 .. 3 {
		repeated.write(abc_bytes)!
	}
	joined := 'abcabcabc'
	// The one-shot hash reads the concatenated fixture without modifying it.
	joined_bytes := unsafe { joined.str.vbytes(joined.len) }
	assert repeated.checksum() == sum256(joined_bytes)

	mut byte_at_a_time := new256()!
	for i in 0 .. abc_bytes.len {
		byte_at_a_time.write(abc_bytes[i..i + 1])!
	}
	assert byte_at_a_time.checksum() == sum256(abc_bytes)

	// Across a block boundary, in irregular chunks.
	big := pattern(200)
	mut chunked := new256()!
	for start := 0; start < big.len; start += 37 {
		end := if start + 37 < big.len { start + 37 } else { big.len }
		chunked.write(big[start..end])!
	}
	assert chunked.checksum() == sum256(big)

	// A zero length write is a no-op, not an extra empty block.
	mut nothing := new256()!
	nothing.write(empty_bytes)!
	assert nothing.checksum() == sum256(empty_bytes)
}

fn test_keyed_digest_pads_the_key_to_one_block() {
	mut d := new_pmac256([u8(1), 2, 3])!
	s := d.str()
	// A short key occupies the start of a full 64 byte block, zero padded.
	assert s.contains('input_buffer.len: 64')
	assert s.contains('input_buffer: [1, 2, 3, 0, 0, 0,')
	assert s.contains('hash_size: 32')

	// A full length key still lands in exactly one block.
	mut full := new_pmac256(decode_hex('000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f'))!
	assert full.str().contains('input_buffer.len: 64')
}

fn test_digest_str() {
	fresh := new256()!
	s := fresh.str()
	assert s.starts_with('&blake2s.Digest{')
	assert s.ends_with('}')
	assert s.contains('hash_size: 32')
	assert s.contains('input_buffer: []')
	assert s.contains('input_buffer.len: 0')
	assert s.contains('t: 0')
	// h[0] is IV[0] with the parameter block XORed in: 0x01010000 ^ digest_length.
	assert s.contains('h: [0x000000006b08e647,')

	mut written := new256()!
	written.write('abc'.bytes())!
	w := written.str()
	assert w.contains('input_buffer: [97, 98, 99]')
	assert w.contains('input_buffer.len: 3')
	// t only advances when a block is flushed, so 3 buffered bytes still read 0.
	assert w.contains('t: 0')
}

fn test_truncated_digests_are_not_prefixes() {
	// The digest length is part of the BLAKE2s parameter block, so a shorter
	// digest is a different hash, not a truncation of the longer one.
	abc := 'abc'.bytes()
	full := sum256(abc)
	assert sum224(abc) != full[..size224]
	assert sum160(abc) != full[..size160]
	assert sum128(abc) != full[..size128]
}

fn test_checksum_is_idempotent_and_keeps_streaming() {
	mut d := new256()!
	d.write('abc'.bytes())!
	first := d.checksum()
	assert first == sum256('abc'.bytes())
	assert d.checksum() == first
	d.write('def'.bytes())!
	assert d.checksum() == sum256('abcdef'.bytes())
}

fn test_checksum_is_repeatable_and_allows_more_writes() {
	for size in [0, 1, 63, 64, 65, 128] {
		input := []u8{len: size, init: u8(index)}
		mut digest := new256()!
		digest.write(input)!
		expected := sum256(input)
		assert digest.checksum() == expected
		assert digest.checksum() == expected
		digest.write('extra'.bytes())!
		mut combined := input.clone()
		combined << 'extra'.bytes()
		assert digest.checksum() == sum256(combined)
	}
}

fn test_keyed_checksum_is_repeatable() {
	mut digest := new_pmac256('secret'.bytes())!
	digest.write('message'.bytes())!
	first := digest.checksum()
	assert first.len == 32
	assert digest.checksum() == first
}
