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

// Exercise the 128/160/224-bit constructors and one-shot hashes, every keyed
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

struct TestVector {
	length int // message length in bytes
	keyed  bool
	output string
}

const vectors = [
	TestVector{
		length: 0
		keyed:  false
		output: '69217a3079908094e11121d042354a7c1f55b6482ca1a51e1b250dfd1ed0eef9'
	},
	TestVector{
		length: 1
		keyed:  false
		output: 'e34d74dbaf4ff4c6abd871cc220451d2ea2648846c7757fbaac82fe51ad64bea'
	},
	TestVector{
		length: 2
		keyed:  false
		output: 'ddad9ab15dac4549ba42f49d262496bef6c0bae1dd342a8808f8ea267c6e210c'
	},
	TestVector{
		length: 3
		keyed:  false
		output: 'e8f91c6ef232a041452ab0e149070cdd7dd1769e75b3a5921be37876c45c9900'
	},
	TestVector{
		length: 4
		keyed:  false
		output: '0cc70e00348b86ba2944d0c32038b25c55584f90df2304f55fa332af5fb01e20'
	},
	TestVector{
		length: 5
		keyed:  false
		output: 'ec1964191087a4fe9df1c795342a02ffc191a5b251764856ae5b8b5769f0c6cd'
	},
	TestVector{
		length: 6
		keyed:  false
		output: 'e1fa51618d7df4eb70cf0d5a9e906f806e9d19f7f4f01e3b621288e4120405d6'
	},
	TestVector{
		length: 7
		keyed:  false
		output: '598001fafbe8f94ec66dc827d012cfcbba2228569f448e89ea2208c8bf769293'
	},
	TestVector{
		length: 8
		keyed:  false
		output: 'c7e887b546623635e93e0495598f1726821996c2377705b93a1f636f872bfa2d'
	},
	TestVector{
		length: 9
		keyed:  false
		output: 'c315a437dd28062a770d481967136b1b5eb88b21ee53d0329c5897126e9db02c'
	},
	TestVector{
		length: 10
		keyed:  false
		output: 'bb473deddc055fea6228f207da575347bb00404cd349d38c18026307a224cbff'
	},
	TestVector{
		length: 11
		keyed:  false
		output: '687e1873a8277591bb33d9adf9a13912efefe557cafc39a7952623e47255f16d'
	},
	TestVector{
		length: 12
		keyed:  false
		output: '1ac7ba754d6e2f94e0e86c46bfb262abbb74f450ef456d6b4d97aa80ce6da767'
	},
	TestVector{
		length: 13
		keyed:  false
		output: '012c97809614816b5d9494477d4b687d15b96eb69c0e8074a8516f31224b5c98'
	},
	TestVector{
		length: 14
		keyed:  false
		output: '91ffd26cfa4da5134c7ea262f7889c329f61f6a657225cc212f40056d986b3f4'
	},
	TestVector{
		length: 15
		keyed:  false
		output: 'd97c828d8182a72180a06a78268330673f7c4e0635947c04c02323fd45c0a52d'
	},
	TestVector{
		length: 16
		keyed:  false
		output: 'efc04cdc391c7e9119bd38668a534e65fe31036d6a62112e44ebeb11f9c57080'
	},
	TestVector{
		length: 17
		keyed:  false
		output: '992cf5c053442a5fbc4faf583e04e50bb70d2f39fbb6a503f89e56a63e18578a'
	},
	TestVector{
		length: 18
		keyed:  false
		output: '38640e9f21983e67b539caccae5ecf615ae2764f75a09c9c59b76483c1fbc735'
	},
	TestVector{
		length: 19
		keyed:  false
		output: '213dd34c7efe4fb27a6b35f6b4000d1fe03281af3c723e5c9f94747a5f31cd3b'
	},
	TestVector{
		length: 20
		keyed:  false
		output: 'ec246eeeb9ced3f7ad33ed28660dd9bb0732513db4e2fa278b60cde3682a4ccd'
	},
	TestVector{
		length: 21
		keyed:  false
		output: 'ac9b61d446648c3005d7892bf3a8719f4c8181cfdcbc2b79fef10a279b911095'
	},
	TestVector{
		length: 22
		keyed:  false
		output: '7bf8b22959e34e3a43f7079223e83a9754617d391e213dfd808e41b9bead4ce7'
	},
	TestVector{
		length: 23
		keyed:  false
		output: '68d4b5d4fa0e302b64ccc5af792913ac4c88ec95c07ddf40694256eb88ce9f3d'
	},
	TestVector{
		length: 24
		keyed:  false
		output: 'b2c2420f05f9abe36315919336b37e4e0fa33ff7e76a492767006fdb5d935462'
	},
	TestVector{
		length: 25
		keyed:  false
		output: '134f61bbd0bbb69aed5343904551a3e6c1aa7dcdd77e903e7023eb7c60320aa7'
	},
	TestVector{
		length: 26
		keyed:  false
		output: '4693f9bff7d4f3986a7d176e6e06f72ad1490d805c99e25347b8de77b4db6d9b'
	},
	TestVector{
		length: 27
		keyed:  false
		output: '853e26f741953b0fd5bdb424e8ab9e8b3750eaa8ef61e47902c91e554e9c73b9'
	},
	TestVector{
		length: 28
		keyed:  false
		output: 'f7de536361abaa0e158156cf0ea4f63a99b5e4054f8fa4c9d45f6285cad55694'
	},
	TestVector{
		length: 29
		keyed:  false
		output: '4c230608860a99ae8d7bd5c2cc17fa52096b9a61bedb17cb7617864ad29ca7a6'
	},
	TestVector{
		length: 30
		keyed:  false
		output: 'aeb920ea87952dadb1fb759291e3388139a872865001886ed84752e93c250c2a'
	},
	TestVector{
		length: 31
		keyed:  false
		output: 'aba4ad9b480b9df3d08ca5e87b0c2440d4e4ea21224c2eb42cbae469d089b931'
	},
	TestVector{
		length: 32
		keyed:  false
		output: '05825607d7fdf2d82ef4c3c8c2aea961ad98d60edff7d018983e21204c0d93d1'
	},
	TestVector{
		length: 33
		keyed:  false
		output: 'a742f8b6af82d8a6ca2357c5f1cf91defbd066267d75c048b352366585025962'
	},
	TestVector{
		length: 34
		keyed:  false
		output: '2bcac89599000b42c95ae23835a713704ed79789c84fef149a874ff733f017a2'
	},
	TestVector{
		length: 35
		keyed:  false
		output: 'ac1ed07d048f105a9e5b7ab85b09a492d5baff14b8bfb0e9fd789486eea2b974'
	},
	TestVector{
		length: 36
		keyed:  false
		output: 'e48d0ecfaf497d5b27c25d99e156cb0579d440d6e31fb62473696dbf95e010e4'
	},
	TestVector{
		length: 37
		keyed:  false
		output: '12a91fadf8b21644fd0f934f3c4a8f62ba862ffd20e8e961154c15c13884ed3d'
	},
	TestVector{
		length: 38
		keyed:  false
		output: '7cbee96e139897dc98fbef3be81ad4d964d235cb12141fb66727e6e5df73a878'
	},
	TestVector{
		length: 39
		keyed:  false
		output: 'ebf66abb597ae572a7297cb0871e355accafad8377b8e78bf164ce2a18de4baf'
	},
	TestVector{
		length: 40
		keyed:  false
		output: '71b933b07e4ff7818ce059d008829e453c6ff02ec0a7db393fc2d870f37a7286'
	},
	TestVector{
		length: 41
		keyed:  false
		output: '7cf7c51331220b8d3ebaed9c29398a16d98156e2613cb088f2b0e08a1be4cf4f'
	},
	TestVector{
		length: 42
		keyed:  false
		output: '3e41a108e0f64ad276b979e1ce068279e16f7bc7e4aa1d211e17b81161df1602'
	},
	TestVector{
		length: 43
		keyed:  false
		output: '886502a82ab47ba8d86710aa9de3d46ea65c47af6ee8de450cceb8b11b045f50'
	},
	TestVector{
		length: 44
		keyed:  false
		output: 'c021bc5f0954fee94f46ea09487e10a84840d02f64810bc08d9e551f7d416814'
	},
	TestVector{
		length: 45
		keyed:  false
		output: '2030516e8a5fe19ae79c336fce26382a749d3fd0ec91e537d4bd2358c12dfb22'
	},
	TestVector{
		length: 46
		keyed:  false
		output: '556698dac8317fd36dfbdf25a79cb112d5425860605cbaf507f23bf7e9f42afe'
	},
	TestVector{
		length: 47
		keyed:  false
		output: '2f867ba67773fdc3e92fced99a6409ad39d0b880fde8f109a81730c4451d0178'
	},
	TestVector{
		length: 48
		keyed:  false
		output: '172ec218f119dfae98896dff29dd9876c94af87417f9ae4c7014bb4e4b96afc7'
	},
	TestVector{
		length: 49
		keyed:  false
		output: '3f85814a18195f879aa962f95d26bd82a278f2b82320218f6b3bd6f7f667a6d9'
	},
	TestVector{
		length: 50
		keyed:  false
		output: '1b618fbaa566b3d498c12e982c9ec52e4da85a8c54f38f34c090394f23c184c1'
	},
	TestVector{
		length: 51
		keyed:  false
		output: '0c758fb5692ffd41a3575d0af00cc7fbf2cbe5905a58323a88ae4244f6e4c993'
	},
	TestVector{
		length: 52
		keyed:  false
		output: 'a931360cad628c7f12a6c1c4b753b0f4062aef3ce65a1ae3f19369dadf3ae23d'
	},
	TestVector{
		length: 53
		keyed:  false
		output: 'cbac7d773b1e3b3c6691d7abb7e9df045c8ba19268ded153207f5e804352ec5d'
	},
	TestVector{
		length: 54
		keyed:  false
		output: '23a196d3802ed3c1b384019a82325840d32f71950c4580b03445e0898e14053c'
	},
	TestVector{
		length: 55
		keyed:  false
		output: 'f4495470f226c8c214be08fdfad4bc4a2a9dbea9136a210df0d4b64929e6fc14'
	},
	TestVector{
		length: 56
		keyed:  false
		output: 'e290dd270b467f34ab1c002d340fa016257ff19e5833fdbbf2cb401c3b2817de'
	},
	TestVector{
		length: 57
		keyed:  false
		output: '9fc7b5ded3c15042b2a6582dc39be016d24a682d5e61ad1eff9c63309848f706'
	},
	TestVector{
		length: 58
		keyed:  false
		output: '8cca67a36d17d5e6341cb592fd7bef9926c9e3aa1027ea11a7d8bd260b576e04'
	},
	TestVector{
		length: 59
		keyed:  false
		output: '409392f560f86831da4373ee5e0074260595d7bc24183b60ed700d4583d3f6f0'
	},
	TestVector{
		length: 60
		keyed:  false
		output: '2802165de090915546f3398cd849164a19f92adbc361adc99b0f20c8ea071054'
	},
	TestVector{
		length: 61
		keyed:  false
		output: 'ad839168d9f8a4be95ba9ef9a692f07256ae43fe6f9864e290691b0256ce50a9'
	},
	TestVector{
		length: 62
		keyed:  false
		output: '75fdaa5038c284b86d6e8affe8b2807e467b86600e79af3689fbc06328cbf894'
	},
	TestVector{
		length: 63
		keyed:  false
		output: 'e57cb79487dd57902432b250733813bd96a84efce59f650fac26e6696aefafc3'
	},
	TestVector{
		length: 64
		keyed:  false
		output: '56f34e8b96557e90c1f24b52d0c89d51086acf1b00f634cf1dde9233b8eaaa3e'
	},
	TestVector{
		length: 65
		keyed:  false
		output: '1b53ee94aaf34e4b159d48de352c7f0661d0a40edff95a0b1639b4090e974472'
	},
	TestVector{
		length: 66
		keyed:  false
		output: '05705e2a81757c14bd383ea98dda544eb10e6bc07bae435e2518dbe133525375'
	},
	TestVector{
		length: 67
		keyed:  false
		output: 'd8b2866e8a309db53e529ec32911d82f5ca16cff76216891a9676aa31aaa6c42'
	},
	TestVector{
		length: 68
		keyed:  false
		output: 'f5041c241270eb04c71ec2c95d4c38d803b1237b0f29fd4db3eb397669e88699'
	},
	TestVector{
		length: 69
		keyed:  false
		output: '9a4ce077c349322f595e0ee79ed0da5fab66752cbfef8f87d0e9d0723c7530dd'
	},
	TestVector{
		length: 70
		keyed:  false
		output: '657b09f3d0f52b5b8f2f97163a0edf0c04f075408a07bbeb3a4101a891990d62'
	},
	TestVector{
		length: 71
		keyed:  false
		output: '1e3f7bd5a58fa533344aa8ed3ac122bb9e70d4ef50d004530821948f5fe6315a'
	},
	TestVector{
		length: 72
		keyed:  false
		output: '80dccf3fd83dfd0d35aa28585922ab89d5313997673eaf905cea9c0b225c7b5f'
	},
	TestVector{
		length: 73
		keyed:  false
		output: '8a0d0fbf6377d83bb08b514b4b1c43acc95d751714f8925645cb6bc856ca150a'
	},
	TestVector{
		length: 74
		keyed:  false
		output: '9fa5b487738ad2844cc6348a901918f659a3b89e9c0dfeead30dd94bcf42ef8e'
	},
	TestVector{
		length: 75
		keyed:  false
		output: '80832c4a1677f5ea2560f668e9354dd36997f03728cfa55e1b38337c0c9ef818'
	},
	TestVector{
		length: 76
		keyed:  false
		output: 'ab37ddb683137e74080d026b590b96ae9bb447722f305a5ac570ec1df9b1743c'
	},
	TestVector{
		length: 77
		keyed:  false
		output: '3ee735a694c2559b693aa68629361e15d12265ad6a3dedf488b0b00fac9754ba'
	},
	TestVector{
		length: 78
		keyed:  false
		output: 'd6fcd23219b647e4cbd5eb2d0ad01ec8838a4b2901fc325cc3701981ca6c888b'
	},
	TestVector{
		length: 79
		keyed:  false
		output: '0520ec2f5bf7a755dacb50c6bf233e3515434763db0139ccd9faefbb8207612d'
	},
	TestVector{
		length: 80
		keyed:  false
		output: 'aff3b75f3f581264d7661662b92f5ad37c1d32bd45ff81a4ed8adc9ef30dd989'
	},
	TestVector{
		length: 81
		keyed:  false
		output: 'd0dd650befd3ba63dc25102c627c921b9cbeb0b130686935b5c927cb7ccd5e3b'
	},
	TestVector{
		length: 82
		keyed:  false
		output: 'e1149816b10a8514fb3e2cab2c08bee9f73ce76221701246a589bbb67302d8a9'
	},
	TestVector{
		length: 83
		keyed:  false
		output: '7da3f441de9054317e72b5dbf979da01e6bceebb8478eae6a22849d90292635c'
	},
	TestVector{
		length: 84
		keyed:  false
		output: '1230b1fc8a7d9215edc2d4a2decbdd0a6e216c924278c91fc5d10e7d60192d94'
	},
	TestVector{
		length: 85
		keyed:  false
		output: '5750d716b4808f751febc38806ba170bf6d5199a7816be514e3f932fbe0cb871'
	},
	TestVector{
		length: 86
		keyed:  false
		output: '6fc59b2f10feba954aa6820b3ca987ee81d5cc1da3c63ce827301c569dfb39ce'
	},
	TestVector{
		length: 87
		keyed:  false
		output: 'c7c3fe1eebdc7b5a939326e8ddb83e8bf2b780b65678cb62f208b040abdd35e2'
	},
	TestVector{
		length: 88
		keyed:  false
		output: '0c75c1a15cf34a314ee478f4a5ce0b8a6b36528ef7a820696c3e4246c5a15864'
	},
	TestVector{
		length: 89
		keyed:  false
		output: '216dc12a108569a3c7cdde4aed43a6c330139dda3ccc4a108905db3861899050'
	},
	TestVector{
		length: 90
		keyed:  false
		output: 'a57be6ae6756f28b02f59dadf7e0d7d8807f10fa15ced1ad3585521a1d995a89'
	},
	TestVector{
		length: 91
		keyed:  false
		output: '816aef875953716cd7a581f732f53dd435dab66d09c361d2d6592de17755d8a8'
	},
	TestVector{
		length: 92
		keyed:  false
		output: '9a76893226693b6ea97e6a738f9d10fb3d0b43ae0e8b7d8123ea76ce97989c7e'
	},
	TestVector{
		length: 93
		keyed:  false
		output: '8daedb9a271529dbb7dc3b607fe5eb2d3211770758dd3b0a3593d2d7954e2d5b'
	},
	TestVector{
		length: 94
		keyed:  false
		output: '16dbc0aa5dd2c774f505100f733786d8a175fcbbb59c43e1fbff3e1eaf31cb4a'
	},
	TestVector{
		length: 95
		keyed:  false
		output: '8606cb899c6aeaf51b9db0fe4924a9fd5dabc19f8826f2bc1c1d7da14d2c2c99'
	},
	TestVector{
		length: 96
		keyed:  false
		output: '8479731aeda57bd37eadb51a507e307f3bd95e69dbca94f3bc21726066ad6dfd'
	},
	TestVector{
		length: 97
		keyed:  false
		output: '58473a9ea82efa3f3b3d8fc83ed8863127b33ae8deae6307201edb6dde61de29'
	},
	TestVector{
		length: 98
		keyed:  false
		output: '9a9255d53af116de8ba27ce35b4c7e15640657a0fcb888c70d95431dacd8f830'
	},
	TestVector{
		length: 99
		keyed:  false
		output: '9eb05ffba39fd8596a45493e18d2510bf3ef065c51d6e13abe66aa57e05cfdb7'
	},
	TestVector{
		length: 100
		keyed:  false
		output: '81dcc3a505eace3f879d8f702776770f9df50e521d1428a85daf04f9ad2150e0'
	},
	TestVector{
		length: 101
		keyed:  false
		output: 'e3e3c4aa3acbbc85332af9d564bc24165e1687f6b1adcbfae77a8f03c72ac28c'
	},
	TestVector{
		length: 102
		keyed:  false
		output: '6746c80b4eb56aea45e64e7289bba3edbf45ecf8206481ff6302122984cd526a'
	},
	TestVector{
		length: 103
		keyed:  false
		output: '2b628e52764d7d62c0868b212357cdd12d9149822f4e9845d918a08d1ae990c0'
	},
	TestVector{
		length: 104
		keyed:  false
		output: 'e4bfe80d58c91994613909dc4b1a12496896c004af7b5701483de45d2823d78e'
	},
	TestVector{
		length: 105
		keyed:  false
		output: 'ebb4ba150cef2734345b5d641bbed03a21eafae933c99e009212ef04574a8530'
	},
	TestVector{
		length: 106
		keyed:  false
		output: '3966ec73b154acc697ac5cf5b24b40bdb0db9e398836d76d4b880e3b2af1aa27'
	},
	TestVector{
		length: 107
		keyed:  false
		output: 'ef7e4831b3a84636518d6e4bfce64a43db2a5dda9cca2b44f39033bdc40d6243'
	},
	TestVector{
		length: 108
		keyed:  false
		output: '7abf6acf5c8e549ddbb15ae8d8b388c1c197e698737c9785501ed1f94930b7d9'
	},
	TestVector{
		length: 109
		keyed:  false
		output: '88018ded66813f0ca95def474c630692019967b9e36888dadd94124719b682f6'
	},
	TestVector{
		length: 110
		keyed:  false
		output: '3930876b9fc7529036b008b1b8bb997522a441635a0c25ec02fb6d9026e55a97'
	},
	TestVector{
		length: 111
		keyed:  false
		output: '0a4049d57e833b5695fac93dd1fbef3166b44b12ad11248662383ae051e15827'
	},
	TestVector{
		length: 112
		keyed:  false
		output: '81dcc0678bb6a765e48c3209654fe90089ce44ff5618477e39ab286476df052b'
	},
	TestVector{
		length: 113
		keyed:  false
		output: 'e69b3a36a4461912dc08346b11ddcb9db796f885fd01936e662fe29297b099a4'
	},
	TestVector{
		length: 114
		keyed:  false
		output: '5ac6503b0d8da6917646e6dcc87edc58e94245324cc204f4dd4af01563acd427'
	},
	TestVector{
		length: 115
		keyed:  false
		output: 'df6dda21359a30bc271780971c1abd56a6ef167e480887888e73a86d3bf605e9'
	},
	TestVector{
		length: 116
		keyed:  false
		output: 'e8e6e47071e7b7df2580f225cfbbedf84ce67746626628d33097e4b7dc571107'
	},
	TestVector{
		length: 117
		keyed:  false
		output: '53e40ead62051e19cb9ba8133e3e5c1ce00ddcad8acf342a224360b0acc14777'
	},
	TestVector{
		length: 118
		keyed:  false
		output: '9ccd53fe80be786aa984638462fb28afdf122b34d78f4687ec632bb19de2371a'
	},
	TestVector{
		length: 119
		keyed:  false
		output: 'cbd48052c48d788466a3e8118c56c97fe146e5546faaf93e2bc3c47e45939753'
	},
	TestVector{
		length: 120
		keyed:  false
		output: '256883b14e2af44dadb28e1b34b2ac0f0f4c91c34ec9169e29036158acaa95b9'
	},
	TestVector{
		length: 121
		keyed:  false
		output: '4471b91ab42db7c4dd8490ab95a2ee8d04e3ef5c3d6fc71ac74b2b26914d1641'
	},
	TestVector{
		length: 122
		keyed:  false
		output: 'a5eb08038f8f1155ed86e631906fc13095f6bba41de5d4e795758ec8c8df8af1'
	},
	TestVector{
		length: 123
		keyed:  false
		output: 'dc1db64ed8b48a910e060a6b866374c578784e9ac49ab2774092ac71501934ac'
	},
	TestVector{
		length: 124
		keyed:  false
		output: '285413b2f2ee873d34319ee0bbfbb90f32da434cc87e3db5ed121bb398ed964b'
	},
	TestVector{
		length: 125
		keyed:  false
		output: '0216e0f81f750f26f1998bc3934e3e124c9945e685a60b25e8fbd9625ab6b599'
	},
	TestVector{
		length: 126
		keyed:  false
		output: '38c410f5b9d4072050755b31dca89fd5395c6785eeb3d790f320ff941c5a93bf'
	},
	TestVector{
		length: 127
		keyed:  false
		output: 'f18417b39d617ab1c18fdf91ebd0fc6d5516bb34cf39364037bce81fa04cecb1'
	},
	TestVector{
		length: 128
		keyed:  false
		output: '1fa877de67259d19863a2a34bcc6962a2b25fcbf5cbecd7ede8f1fa36688a796'
	},
	TestVector{
		length: 129
		keyed:  false
		output: '5bd169e67c82c2c2e98ef7008bdf261f2ddf30b1c00f9e7f275bb3e8a28dc9a2'
	},
	TestVector{
		length: 130
		keyed:  false
		output: 'c80abeebb669ad5deeb5f5ec8ea6b7a05ddf7d31ec4c0a2ee20b0b98caec6746'
	},
	TestVector{
		length: 131
		keyed:  false
		output: 'e76d3fbda5ba374e6bf8e50fadc3bbb9ba5c206ebdec89a3a54cf3dd84a07016'
	},
	TestVector{
		length: 132
		keyed:  false
		output: '7bba9dc5b5db2071d17752b1044c1eced96aaf2dd46e9b433750e8ea0dcc1870'
	},
	TestVector{
		length: 133
		keyed:  false
		output: 'f29b1b1ab9bab163018ee3da15232cca78ec52dbc34eda5b822ec1d80fc21bd0'
	},
	TestVector{
		length: 134
		keyed:  false
		output: '9ee3e3e7e900f1e11d308c4b2b3076d272cf70124f9f51e1da60f37846cdd2f4'
	},
	TestVector{
		length: 135
		keyed:  false
		output: '70ea3b0176927d9096a18508cd123a290325920a9d00a89b5de04273fbc76b85'
	},
	TestVector{
		length: 136
		keyed:  false
		output: '67de25c02a4aaba23bdc973c8bb0b5796d47cc0659d43dff1f97de174963b68e'
	},
	TestVector{
		length: 137
		keyed:  false
		output: 'b2168e4e0f18b0e64100b517ed95257d73f0620df885c13d2ecf79367b384cee'
	},
	TestVector{
		length: 138
		keyed:  false
		output: '2e7dec2428853b2c71760745541f7afe9825b5dd77df06511d8441a94bacc927'
	},
	TestVector{
		length: 139
		keyed:  false
		output: 'ca9ffac4c43f0b48461dc5c263bea3f6f00611ceacabf6f895ba2b0101dbb68d'
	},
	TestVector{
		length: 140
		keyed:  false
		output: '7410d42d8fd1d5e9d2f5815cb93417998828ef3c4230bfbd412df0a4a7a2507a'
	},
	TestVector{
		length: 141
		keyed:  false
		output: '5010f684516dccd0b6ee0852c2512b4dc0066cf0d56f35302978db8ae32c6a81'
	},
	TestVector{
		length: 142
		keyed:  false
		output: 'acaab585f7b79b719935ceb89523ddc54827f75c56883856154a56cdcd5ee988'
	},
	TestVector{
		length: 143
		keyed:  false
		output: '666de5d1440fee7331aaf0123a62ef2d8ba57453a0769635ac6cd01e633f7712'
	},
	TestVector{
		length: 144
		keyed:  false
		output: 'a6f98658f6eabaf902d8b3871a4b101d16196e8a4b241e1558fe29966e103e8d'
	},
	TestVector{
		length: 145
		keyed:  false
		output: '891546a8b29f3047ddcfe5b00e45fd55756373105ea8637dfcff547b6ea9535f'
	},
	TestVector{
		length: 146
		keyed:  false
		output: '18dfbc1ac5d25b0761137dbd22c17c829d0f0ef1d82344e9c89c286694da24e8'
	},
	TestVector{
		length: 147
		keyed:  false
		output: 'b54b9b67f8fed54bbf5a2666dbdf4b23cff1d1b6f4afc985b2e6d3305a9ff80f'
	},
	TestVector{
		length: 148
		keyed:  false
		output: '7db442e132ba59bc1289aa98b0d3e806004f8ec12811af1e2e33c69bfde729e1'
	},
	TestVector{
		length: 149
		keyed:  false
		output: '250f37cdc15e817d2f160d9956c71fe3eb5db74556e4adf9a4ffafba74010396'
	},
	TestVector{
		length: 150
		keyed:  false
		output: '4ab8a3dd1ddf8ad43dab13a27f66a6544f290597fa96040e0e1db9263aa479f8'
	},
	TestVector{
		length: 151
		keyed:  false
		output: 'ee61727a0766df939ccdc860334044c79a3c9b156200bc3aa32973483d8341ae'
	},
	TestVector{
		length: 152
		keyed:  false
		output: '3f68c7ec63ac11ebb98f94b339b05c104984fda50103060144e5a2bfccc9da95'
	},
	TestVector{
		length: 153
		keyed:  false
		output: '056f29816b8af8f56682bc4d7cf094111da7733e726cd13d6b3e8ea03e92a0d5'
	},
	TestVector{
		length: 154
		keyed:  false
		output: 'f5ec43a28acbeff1f3318a5bcac7c66ddb5230b79db2d105bcbe15f3c1148d69'
	},
	TestVector{
		length: 155
		keyed:  false
		output: '2a6960ad1d8dd547555cfbd5e4600f1eaa1c8eda34de0374ec4a26eaaaa33b4e'
	},
	TestVector{
		length: 156
		keyed:  false
		output: 'dcc1ea7baab93384f76b796866199754742f7b96d6b4c120165c04a6c4f5ce10'
	},
	TestVector{
		length: 157
		keyed:  false
		output: '13d5df179221379c6a78c07c793ff53487cae6bf9fe882541ab0e735e3eada3b'
	},
	TestVector{
		length: 158
		keyed:  false
		output: '8c59e4407641a01e8ff91f9980dc236f4ecd6fcf52589a099a961633967714e1'
	},
	TestVector{
		length: 159
		keyed:  false
		output: '833b1ac6a251fd08fd6d908fea2a4ee1e040bca93fc1a38ec3820e0c10bd82ea'
	},
	TestVector{
		length: 160
		keyed:  false
		output: 'a244f927f3b40b8f6c391570c765418f2f6e708eac9006c51a7feff4af3b2b9e'
	},
	TestVector{
		length: 161
		keyed:  false
		output: '3d99ed9550cf1196e6c4d20c259620f858c3d703374c128ce7b590310c83046d'
	},
	TestVector{
		length: 162
		keyed:  false
		output: '2b35c47d7b87761f0ae43ac56ac27b9f25830367b595be8c240e94600c6e3312'
	},
	TestVector{
		length: 163
		keyed:  false
		output: '5d11ed37d24dc767305cb7e1467d87c065ac4bc8a426de38991ff59aa8735d02'
	},
	TestVector{
		length: 164
		keyed:  false
		output: 'b836478e1ca0640dce6fd910a5096272c8330990cd97864ac2bf14ef6b23914a'
	},
	TestVector{
		length: 165
		keyed:  false
		output: '9100f946d6ccde3a597f90d39fc1215baddc7413643d85c21c3eee5d2dd32894'
	},
	TestVector{
		length: 166
		keyed:  false
		output: 'da70eedd23e663aa1a74b9766935b479222a72afba5c795158dad41a3bd77e40'
	},
	TestVector{
		length: 167
		keyed:  false
		output: 'f067ed6a0dbd43aa0a9254e69fd66bdd8acb87de936c258cfb02285f2c11fa79'
	},
	TestVector{
		length: 168
		keyed:  false
		output: '715c99c7d57580cf9753b4c1d795e45a83fbb228c0d36fbe20faf39bdd6d4e85'
	},
	TestVector{
		length: 169
		keyed:  false
		output: 'e457d6ad1e67cb9bbd17cbd698fa6d7dae0c9b7ad6cbd6539634e32a719c8492'
	},
	TestVector{
		length: 170
		keyed:  false
		output: 'ece3ea8103e02483c64a70a4bdcee8ceb6278f2533f3f48dbeedfba94531d4ae'
	},
	TestVector{
		length: 171
		keyed:  false
		output: '388aa5d3667a97c68d3d56f8f3ee8d3d36091f17fe5d1b0d5d84c93b2ffe40bd'
	},
	TestVector{
		length: 172
		keyed:  false
		output: '8b6b31b9ad7c3d5cd84bf98947b9cdb59df8a25ff738101013be4fd65e1dd1a3'
	},
	TestVector{
		length: 173
		keyed:  false
		output: '066291f6bbd25f3c853db7d8b95c9a1cfb9bf1c1c99fb95a9b7869d90f1c2903'
	},
	TestVector{
		length: 174
		keyed:  false
		output: 'a707efbccdceed42967a66f5539b93ed7560d467304016c4780d7755a565d4c4'
	},
	TestVector{
		length: 175
		keyed:  false
		output: '38c53dfb70be7e792b07a6a35b8a6a0aba02c5c5f38baf5c823fdfd9e42d657e'
	},
	TestVector{
		length: 176
		keyed:  false
		output: 'f2911386501d9ab9d720cf8ad10503d5634bf4b7d12b56dfb74fecc6e4093f68'
	},
	TestVector{
		length: 177
		keyed:  false
		output: 'c6f2bdd52b81e6e4f6595abd4d7fb31f651169d00ff326926b34947b28a83959'
	},
	TestVector{
		length: 178
		keyed:  false
		output: '293d94b18c98bb3223366b8ce74c28fbdf28e1f84a3350b0eb2d1804a577579b'
	},
	TestVector{
		length: 179
		keyed:  false
		output: '2c2fa5c0b51533165bc375c22e2781768270a383985d13bd6b67b6fd67f889eb'
	},
	TestVector{
		length: 180
		keyed:  false
		output: 'caa09b82b72562e43f4b2275c091918e624d911661cc811bb5faec51f6088ef7'
	},
	TestVector{
		length: 181
		keyed:  false
		output: '24761e45e674395379fb17729c78cb939e6f74c5dffb9c961f495982c3ed1fe3'
	},
	TestVector{
		length: 182
		keyed:  false
		output: '55b70a82131ec94888d7ab54a7c515255c3938bb10bc784dc9b67f076e341a73'
	},
	TestVector{
		length: 183
		keyed:  false
		output: '6ab9057b977ebc3ca4d4ce74506c25cccdc566497c450b5415a39486f8657a03'
	},
	TestVector{
		length: 184
		keyed:  false
		output: '24066deee0ecee15a45f0a326d0f8dbc79761ebb93cf8c0377af440978fcf994'
	},
	TestVector{
		length: 185
		keyed:  false
		output: '20000d3f66ba76860d5a950688b9aa0d76cfea59b005d859914b1a46653a939b'
	},
	TestVector{
		length: 186
		keyed:  false
		output: 'b92daa79603e3bdbc3bfe0f419e409b2ea10dc435beefe2959da16895d5dca1c'
	},
	TestVector{
		length: 187
		keyed:  false
		output: 'e947948705b206d572b0e8f62f66a6551cbd6bc305d26ce7539a12f9aadf7571'
	},
	TestVector{
		length: 188
		keyed:  false
		output: '3d67c1b3f9b23910e3d35e6b0f2ccf44a0b540a45c18ba3c36264dd48e96af6a'
	},
	TestVector{
		length: 189
		keyed:  false
		output: 'c7558babda04bccb764d0bbf3358425141902d22391d9f8c59159fec9e49b151'
	},
	TestVector{
		length: 190
		keyed:  false
		output: '0b732bb035675a50ff58f2c242e4710aece64670079c13044c79c9b7491f7000'
	},
	TestVector{
		length: 191
		keyed:  false
		output: 'd120b5ef6d57ebf06eaf96bc933c967b16cbe6e2bf00741c30aa1c54ba64801f'
	},
	TestVector{
		length: 192
		keyed:  false
		output: '58d212ad6f58aef0f80116b441e57f6195bfef26b61463edec1183cdb04fe76d'
	},
	TestVector{
		length: 193
		keyed:  false
		output: 'b8836f51d1e29bdfdba325565360268b8fad627473edecef7eaefee837c74003'
	},
	TestVector{
		length: 194
		keyed:  false
		output: 'c547a3c124ae5685ffa7b8edaf96ec86f8b2d0d50cee8be3b1f0c76763069d9c'
	},
	TestVector{
		length: 195
		keyed:  false
		output: '5d168b769a2f67853d6295f7568be40bb7a16b8d65ba87635d1978d2ab11ba2a'
	},
	TestVector{
		length: 196
		keyed:  false
		output: 'a2f675dc7302638cb60201064ca55077714d71fe096a315f2fe7401277caa5af'
	},
	TestVector{
		length: 197
		keyed:  false
		output: 'c8aab5cd0160ae78cd2e8ac5fb0e093cdb5c4b6052a0a97bb04216826fa7a437'
	},
	TestVector{
		length: 198
		keyed:  false
		output: 'ff68ca4035bfeb43fbf145fddd5e43f1cea54f11f7bee13058f027329a4a5fa4'
	},
	TestVector{
		length: 199
		keyed:  false
		output: '1d4e5487ae3c740f2ba6e541ac91bc2bfcd2999c518d807b426748803a350fd4'
	},
	TestVector{
		length: 200
		keyed:  false
		output: '6d244e1a06ce4ef578dd0f63aff0936706735119ca9c8d22d86c801414ab9741'
	},
	TestVector{
		length: 201
		keyed:  false
		output: 'decf7329dbcc827b8fc524c9431e8998029ece12ce93b7b2f3e769a941fb8cea'
	},
	TestVector{
		length: 202
		keyed:  false
		output: '2fafcc0f2e63cbd07755be7b75ecea0adff9aa5ede2a52fdab4dfd0374cd483f'
	},
	TestVector{
		length: 203
		keyed:  false
		output: 'aa85010dd46a546b535ef4cf5f07d65161e89828f3a77db7b9b56f0df59aae45'
	},
	TestVector{
		length: 204
		keyed:  false
		output: '07e8e1ee732cb0d356c9c0d1069c89d17adf6a9a334f745ec7867332548ca8e9'
	},
	TestVector{
		length: 205
		keyed:  false
		output: '0e01e81cada8162bfd5f8a8c818a6c69fedf02ceb5208523cbe5313b89ca1053'
	},
	TestVector{
		length: 206
		keyed:  false
		output: '6bb6c6472655084399852e00249f8cb247896d392b02d73b7f0dd818e1e29b07'
	},
	TestVector{
		length: 207
		keyed:  false
		output: '42d4636e2060f08f41c882e76b396b112ef627cc24c43dd5f83a1d1a7ead711a'
	},
	TestVector{
		length: 208
		keyed:  false
		output: '4858c9a188b0234fb9a8d47d0b4133650a030bd0611b87c3892e94951f8df852'
	},
	TestVector{
		length: 209
		keyed:  false
		output: '3fab3e36988d445a51c8783e531be3a02be40cd04796cfb61d40347442d3f794'
	},
	TestVector{
		length: 210
		keyed:  false
		output: 'ebabc49636bd433d2ec8f0e518732ef8fa21d4d071cc3bc46cd79fa38a28b810'
	},
	TestVector{
		length: 211
		keyed:  false
		output: 'a1d0343523b893fca84f47feb4a64d350a17d8eef5497ece697d02d79178b591'
	},
	TestVector{
		length: 212
		keyed:  false
		output: '262ebfd9130b7d28760d08ef8bfd3b86cdd3b2113d2caef7ea951a303dfa3846'
	},
	TestVector{
		length: 213
		keyed:  false
		output: 'f76158edd50a154fa78203ed2362932fcb8253aae378903eded1e03f7021a257'
	},
	TestVector{
		length: 214
		keyed:  false
		output: '26178e950ac722f67ae56e571b284c0207684a6334a17748a94d260bc5f55274'
	},
	TestVector{
		length: 215
		keyed:  false
		output: 'c378d1e493b40ef11fe6a15d9c2737a37809634c5abad5b33d7e393b4ae05d03'
	},
	TestVector{
		length: 216
		keyed:  false
		output: '984bd8379101be8fd80612d8ea2959a7865ec9718523550107ae3938df32011b'
	},
	TestVector{
		length: 217
		keyed:  false
		output: 'c6f25a812a144858ac5ced37a93a9f4759ba0b1c0fdc431dce35f9ec1f1f4a99'
	},
	TestVector{
		length: 218
		keyed:  false
		output: '924c75c94424ff75e74b8b4e94358958b027b171df5e57899ad0d4dac37353b6'
	},
	TestVector{
		length: 219
		keyed:  false
		output: '0af35892a63f45931f6846ed190361cd073089e077165714b50b81a2e3dd9ba1'
	},
	TestVector{
		length: 220
		keyed:  false
		output: 'cc80cefb26c3b2b0daef233e606d5ffc80fa17427d18e30489673e06ef4b87f7'
	},
	TestVector{
		length: 221
		keyed:  false
		output: 'c2f8c8117447f3978b0818dcf6f70116ac56fd184dd1278494e103fc6d74a887'
	},
	TestVector{
		length: 222
		keyed:  false
		output: 'bdecf6bfc1ba0df6e862c831992207796acc797968358828c06e7a51e090098f'
	},
	TestVector{
		length: 223
		keyed:  false
		output: '24d1a26e3dab02fe4572d2aa7dbd3ec30f0693db26f273d0ab2cb0c13b5e6451'
	},
	TestVector{
		length: 224
		keyed:  false
		output: 'ec56f58b09299a300b140565d7d3e68782b6e2fbeb4b7ea97ac057989061dd3f'
	},
	TestVector{
		length: 225
		keyed:  false
		output: '11a437c1aba3c119ddfab31b3e8c841deeeb913ef57f7e48f2c9cf5a28fa42bc'
	},
	TestVector{
		length: 226
		keyed:  false
		output: '53c7e6114b850a2cb496c9b3c69a623eaea2cb1d33dd817e4765edaa6823c228'
	},
	TestVector{
		length: 227
		keyed:  false
		output: '154c3e96fee5db14f8773e18af14857913509da999b46cdd3d4c169760c83ad2'
	},
	TestVector{
		length: 228
		keyed:  false
		output: '40b9916f093e027a8786641818920620472fbcf68f701d1b680632e6996bded3'
	},
	TestVector{
		length: 229
		keyed:  false
		output: '24c4cbba07119831a726b05305d96da02ff8b148f0da440fe233bcaa32c72f6f'
	},
	TestVector{
		length: 230
		keyed:  false
		output: '5d201510250020b783689688abbf8ecf2594a96a08f2bfec6ce0574465dded71'
	},
	TestVector{
		length: 231
		keyed:  false
		output: '043b97e336ee6fdbbe2b50f22af83275a4084805d2d5645962454b6c9b8053a0'
	},
	TestVector{
		length: 232
		keyed:  false
		output: '564835cbaea774948568be36cf52fcdd83934eb0a27512dbe3e2db47b9e6635a'
	},
	TestVector{
		length: 233
		keyed:  false
		output: 'f21c33f47bde40a2a101c9cde8027aaf61a3137de2422b30035a04c270894183'
	},
	TestVector{
		length: 234
		keyed:  false
		output: '9db0ef74e66cbb842eb0e07343a03c5c567e372b3f23b943c788a4f250f67891'
	},
	TestVector{
		length: 235
		keyed:  false
		output: 'ab8d08655ff1d3fe8758d562235fd23e7cf9dcaad658872a49e5d3183b6ccebd'
	},
	TestVector{
		length: 236
		keyed:  false
		output: '6f27f77e7bcf46a1e963ade0309733543031dccdd47caac174d7d27ce8077e8b'
	},
	TestVector{
		length: 237
		keyed:  false
		output: 'e3cd54da7e444caa6207569525a670ebae1278de4e3fe2684b3e33f5ef90cc1b'
	},
	TestVector{
		length: 238
		keyed:  false
		output: 'b2c3e33a51d22c4c08fc0989c873c9cc4150579b1e6163fa694ad51d53d712dc'
	},
	TestVector{
		length: 239
		keyed:  false
		output: 'be7fda983e13189b4c77e0a80920b6e0e0ea80c3b84dbe7e7117d253f48112f4'
	},
	TestVector{
		length: 240
		keyed:  false
		output: 'b6008c28fae08aa427e5bd3aad36f10021f16c77cfeabed07f97cc7dc1f1284a'
	},
	TestVector{
		length: 241
		keyed:  false
		output: '6e4e6760c538f2e97b3adbfbbcde57f8966b7ea8fcb5bf7efec913fd2a2b0c55'
	},
	TestVector{
		length: 242
		keyed:  false
		output: '4ae51fd1834aa5bd9a6f7ec39fc663338dc5d2e20761566d90cc68b1cb875ed8'
	},
	TestVector{
		length: 243
		keyed:  false
		output: 'b673aad75ab1fdb5401abfa1bf89f3add2ebc468df3624a478f4fe859d8d55e2'
	},
	TestVector{
		length: 244
		keyed:  false
		output: '13c9471a9855913539836660398da0f3f99ada08479c69d1b7fcaa3461dd7e59'
	},
	TestVector{
		length: 245
		keyed:  false
		output: '2c11f4a7f99a1d23a58bb636350fe849f29cbac1b2a1112d9f1ed5bc5b313ccd'
	},
	TestVector{
		length: 246
		keyed:  false
		output: 'c7d3c0706b11ae741c05a1ef150dd65b5494d6d54c9a86e2617854e6aeeebbd9'
	},
	TestVector{
		length: 247
		keyed:  false
		output: '194e10c93893afa064c3ac04c0dd808d791c3d4b7556e89d8d9cb225c4b33339'
	},
	TestVector{
		length: 248
		keyed:  false
		output: '6fc4988b8f78546b1688991845908f134b6a482e6994b3d48317bf08db292185'
	},
	TestVector{
		length: 249
		keyed:  false
		output: '5665beb8b0955525813b5981cd142ed4d03fba38a6f3e5ad268e0cc270d1cd11'
	},
	TestVector{
		length: 250
		keyed:  false
		output: 'b883d68f5fe51936431ba4256738053b1d0426d4cb64b16e83badc5e9fbe3b81'
	},
	TestVector{
		length: 251
		keyed:  false
		output: '53e7b27ea59c2f6dbb50769e43554df35af89f4822d0466b007dd6f6deafff02'
	},
	TestVector{
		length: 252
		keyed:  false
		output: '1f1a0229d4640f01901588d9dec22d13fc3eb34a61b32938efbf5334b2800afa'
	},
	TestVector{
		length: 253
		keyed:  false
		output: 'c2b405afa0fa6668852aee4d88040853fab800e72b57581418e5506f214c7d1f'
	},
	TestVector{
		length: 254
		keyed:  false
		output: 'c08aa1c286d709fdc7473744977188c895ba011014247e4efa8d07e78fec695c'
	},
	TestVector{
		length: 255
		keyed:  false
		output: 'f03f5789d3336b80d002d59fdf918bdb775b00956ed5528e86aa994acb38fe2d'
	},
	TestVector{
		length: 0
		keyed:  true
		output: '48a8997da407876b3d79c0d92325ad3b89cbb754d86ab71aee047ad345fd2c49'
	},
	TestVector{
		length: 1
		keyed:  true
		output: '40d15fee7c328830166ac3f918650f807e7e01e177258cdc0a39b11f598066f1'
	},
	TestVector{
		length: 2
		keyed:  true
		output: '6bb71300644cd3991b26ccd4d274acd1adeab8b1d7914546c1198bbe9fc9d803'
	},
	TestVector{
		length: 3
		keyed:  true
		output: '1d220dbe2ee134661fdf6d9e74b41704710556f2f6e5a091b227697445dbea6b'
	},
	TestVector{
		length: 4
		keyed:  true
		output: 'f6c3fbadb4cc687a0064a5be6e791bec63b868ad62fba61b3757ef9ca52e05b2'
	},
	TestVector{
		length: 5
		keyed:  true
		output: '49c1f21188dfd769aea0e911dd6b41f14dab109d2b85977aa3088b5c707e8598'
	},
	TestVector{
		length: 6
		keyed:  true
		output: 'fdd8993dcd43f696d44f3cea0ff35345234ec8ee083eb3cada017c7f78c17143'
	},
	TestVector{
		length: 7
		keyed:  true
		output: 'e6c8125637438d0905b749f46560ac89fd471cf8692e28fab982f73f019b83a9'
	},
	TestVector{
		length: 8
		keyed:  true
		output: '19fc8ca6979d60e6edd3b4541e2f967ced740df6ec1eaebbfe813832e96b2974'
	},
	TestVector{
		length: 9
		keyed:  true
		output: 'a6ad777ce881b52bb5a4421ab6cdd2dfba13e963652d4d6d122aee46548c14a7'
	},
	TestVector{
		length: 10
		keyed:  true
		output: 'f5c4b2ba1a00781b13aba0425242c69cb1552f3f71a9a3bb22b4a6b4277b46dd'
	},
	TestVector{
		length: 11
		keyed:  true
		output: 'e33c4c9bd0cc7e45c80e65c77fa5997fec7002738541509e68a9423891e822a3'
	},
	TestVector{
		length: 12
		keyed:  true
		output: 'fba16169b2c3ee105be6e1e650e5cbf40746b6753d036ab55179014ad7ef6651'
	},
	TestVector{
		length: 13
		keyed:  true
		output: 'f5c4bec6d62fc608bf41cc115f16d61c7efd3ff6c65692bbe0afffb1fede7475'
	},
	TestVector{
		length: 14
		keyed:  true
		output: 'a4862e76db847f05ba17ede5da4e7f91b5925cf1ad4ba12732c3995742a5cd6e'
	},
	TestVector{
		length: 15
		keyed:  true
		output: '65f4b860cd15b38ef814a1a804314a55be953caa65fd758ad989ff34a41c1eea'
	},
	TestVector{
		length: 16
		keyed:  true
		output: '19ba234f0a4f38637d1839f9d9f76ad91c8522307143c97d5f93f69274cec9a7'
	},
	TestVector{
		length: 17
		keyed:  true
		output: '1a67186ca4a5cb8e65fca0e2ecbc5ddc14ae381bb8bffeb9e0a103449e3ef03c'
	},
	TestVector{
		length: 18
		keyed:  true
		output: 'afbea317b5a2e89c0bd90ccf5d7fd0ed57fe585e4be3271b0a6bf0f5786b0f26'
	},
	TestVector{
		length: 19
		keyed:  true
		output: 'f1b01558ce541262f5ec34299d6fb4090009e3434be2f49105cf46af4d2d4124'
	},
	TestVector{
		length: 20
		keyed:  true
		output: '13a0a0c86335635eaa74ca2d5d488c797bbb4f47dc07105015ed6a1f3309efce'
	},
	TestVector{
		length: 21
		keyed:  true
		output: '1580afeebebb346f94d59fe62da0b79237ead7b1491f5667a90e45edf6ca8b03'
	},
	TestVector{
		length: 22
		keyed:  true
		output: '20be1a875b38c573dd7faaa0de489d655c11efb6a552698e07a2d331b5f655c3'
	},
	TestVector{
		length: 23
		keyed:  true
		output: 'be1fe3c4c04018c54c4a0f6b9a2ed3c53abe3a9f76b4d26de56fc9ae95059a99'
	},
	TestVector{
		length: 24
		keyed:  true
		output: 'e3e3ace537eb3edd8463d9ad3582e13cf86533ffde43d668dd2e93bbdbd7195a'
	},
	TestVector{
		length: 25
		keyed:  true
		output: '110c50c0bf2c6e7aeb7e435d92d132ab6655168e78a2decdec3330777684d9c1'
	},
	TestVector{
		length: 26
		keyed:  true
		output: 'e9ba8f505c9c80c08666a701f3367e6cc665f34b22e73c3c0417eb1c2206082f'
	},
	TestVector{
		length: 27
		keyed:  true
		output: '26cd66fca02379c76df12317052bcafd6cd8c3a7b890d805f36c49989782433a'
	},
	TestVector{
		length: 28
		keyed:  true
		output: '213f3596d6e3a5d0e9932cd2159146015e2abc949f4729ee2632fe1edb78d337'
	},
	TestVector{
		length: 29
		keyed:  true
		output: '1015d70108e03be1c702fe97253607d14aee591f2413ea6787427b6459ff219a'
	},
	TestVector{
		length: 30
		keyed:  true
		output: '3ca989de10cfe609909472c8d35610805b2f977734cf652cc64b3bfc882d5d89'
	},
	TestVector{
		length: 31
		keyed:  true
		output: 'b6156f72d380ee9ea6acd190464f2307a5c179ef01fd71f99f2d0f7a57360aea'
	},
	TestVector{
		length: 32
		keyed:  true
		output: 'c03bc642b20959cbe133a0303e0c1abff3e31ec8e1a328ec8565c36decff5265'
	},
	TestVector{
		length: 33
		keyed:  true
		output: '2c3e08176f760c6264c3a2cd66fec6c3d78de43fc192457b2a4a660a1e0eb22b'
	},
	TestVector{
		length: 34
		keyed:  true
		output: 'f738c02f3c1b190c512b1a32deabf353728e0e9ab034490e3c3409946a97aeec'
	},
	TestVector{
		length: 35
		keyed:  true
		output: '8b1880df301cc963418811088964839287ff7fe31c49ea6ebd9e48bdeee497c5'
	},
	TestVector{
		length: 36
		keyed:  true
		output: '1e75cb21c60989020375f1a7a242839f0b0b68973a4c2a05cf7555ed5aaec4c1'
	},
	TestVector{
		length: 37
		keyed:  true
		output: '62bf8a9c32a5bccf290b6c474d75b2a2a4093f1a9e27139433a8f2b3bce7b8d7'
	},
	TestVector{
		length: 38
		keyed:  true
		output: '166c8350d3173b5e702b783dfd33c66ee0432742e9b92b997fd23c60dc6756ca'
	},
	TestVector{
		length: 39
		keyed:  true
		output: '044a14d822a90cacf2f5a101428adc8f4109386ccb158bf905c8618b8ee24ec3'
	},
	TestVector{
		length: 40
		keyed:  true
		output: '387d397ea43a994be84d2d544afbe481a2000f55252696bba2c50c8ebd101347'
	},
	TestVector{
		length: 41
		keyed:  true
		output: '56f8ccf1f86409b46ce36166ae9165138441577589db08cbc5f66ca29743b9fd'
	},
	TestVector{
		length: 42
		keyed:  true
		output: '9706c092b04d91f53dff91fa37b7493d28b576b5d710469df79401662236fc03'
	},
	TestVector{
		length: 43
		keyed:  true
		output: '877968686c068ce2f7e2adcff68bf8748edf3cf862cfb4d3947a3106958054e3'
	},
	TestVector{
		length: 44
		keyed:  true
		output: '8817e5719879acf7024787eccdb271035566cfa333e049407c0178ccc57a5b9f'
	},
	TestVector{
		length: 45
		keyed:  true
		output: '8938249e4b50cadaccdf5b18621326cbb15253e33a20f5636e995d72478de472'
	},
	TestVector{
		length: 46
		keyed:  true
		output: 'f164abba4963a44d107257e3232d90aca5e66a1408248c51741e991db5227756'
	},
	TestVector{
		length: 47
		keyed:  true
		output: 'd05563e2b1cba0c4a2a1e8bde3a1a0d9f5b40c85a070d6f5fb21066ead5d0601'
	},
	TestVector{
		length: 48
		keyed:  true
		output: '03fbb16384f0a3866f4c3117877666efbf124597564b293d4aab0d269fabddfa'
	},
	TestVector{
		length: 49
		keyed:  true
		output: '5fa8486ac0e52964d1881bbe338eb54be2f719549224892057b4da04ba8b3475'
	},
	TestVector{
		length: 50
		keyed:  true
		output: 'cdfabcee46911111236a31708b2539d71fc211d9b09c0d8530a11e1dbf6eed01'
	},
	TestVector{
		length: 51
		keyed:  true
		output: '4f82de03b9504793b82a07a0bdcdff314d759e7b62d26b784946b0d36f916f52'
	},
	TestVector{
		length: 52
		keyed:  true
		output: '259ec7f173bcc76a0994c967b4f5f024c56057fb79c965c4fae41875f06a0e4c'
	},
	TestVector{
		length: 53
		keyed:  true
		output: '193cc8e7c3e08bb30f5437aa27ade1f142369b246a675b2383e6da9b49a9809e'
	},
	TestVector{
		length: 54
		keyed:  true
		output: '5c10896f0e2856b2a2eee0fe4a2c1633565d18f0e93e1fab26c373e8f829654d'
	},
	TestVector{
		length: 55
		keyed:  true
		output: 'f16012d93f28851a1eb989f5d0b43f3f39ca73c9a62d5181bff237536bd348c3'
	},
	TestVector{
		length: 56
		keyed:  true
		output: '2966b3cfae1e44ea996dc5d686cf25fa053fb6f67201b9e46eade85d0ad6b806'
	},
	TestVector{
		length: 57
		keyed:  true
		output: 'ddb8782485e900bc60bcf4c33a6fd585680cc683d516efa03eb9985fad8715fb'
	},
	TestVector{
		length: 58
		keyed:  true
		output: '4c4d6e71aea05786413148fc7a786b0ecaf582cff1209f5a809fba8504ce662c'
	},
	TestVector{
		length: 59
		keyed:  true
		output: 'fb4c5e86d7b2229b99b8ba6d94c247ef964aa3a2bae8edc77569f28dbbff2d4e'
	},
	TestVector{
		length: 60
		keyed:  true
		output: 'e94f526de9019633ecd54ac6120f23958d7718f1e7717bf329211a4faeed4e6d'
	},
	TestVector{
		length: 61
		keyed:  true
		output: 'cbd6660a10db3f23f7a03d4b9d4044c7932b2801ac89d60bc9eb92d65a46c2a0'
	},
	TestVector{
		length: 62
		keyed:  true
		output: '8818bbd3db4dc123b25cbba5f54c2bc4b3fcf9bf7d7a7709f4ae588b267c4ece'
	},
	TestVector{
		length: 63
		keyed:  true
		output: 'c65382513f07460da39833cb666c5ed82e61b9e998f4b0c4287cee56c3cc9bcd'
	},
	TestVector{
		length: 64
		keyed:  true
		output: '8975b0577fd35566d750b362b0897a26c399136df07bababbde6203ff2954ed4'
	},
	TestVector{
		length: 65
		keyed:  true
		output: '21fe0ceb0052be7fb0f004187cacd7de67fa6eb0938d927677f2398c132317a8'
	},
	TestVector{
		length: 66
		keyed:  true
		output: '2ef73f3c26f12d93889f3c78b6a66c1d52b649dc9e856e2c172ea7c58ac2b5e3'
	},
	TestVector{
		length: 67
		keyed:  true
		output: '388a3cd56d73867abb5f8401492b6e2681eb69851e767fd84210a56076fb3dd3'
	},
	TestVector{
		length: 68
		keyed:  true
		output: 'af533e022fc9439e4e3cb838ecd18692232adf6fe9839526d3c3dd1b71910b1a'
	},
	TestVector{
		length: 69
		keyed:  true
		output: '751c09d41a9343882a81cd13ee40818d12eb44c6c7f40df16e4aea8fab91972a'
	},
	TestVector{
		length: 70
		keyed:  true
		output: '5b73ddb68d9d2b0aa265a07988d6b88ae9aac582af83032f8a9b21a2e1b7bf18'
	},
	TestVector{
		length: 71
		keyed:  true
		output: '3da29126c7c5d7f43e64242a79feaa4ef3459cdeccc898ed59a97f6ec93b9dab'
	},
	TestVector{
		length: 72
		keyed:  true
		output: '566dc920293da5cb4fe0aa8abda8bbf56f552313bff19046641e3615c1e3ed3f'
	},
	TestVector{
		length: 73
		keyed:  true
		output: '4115bea02f73f97f629e5c5590720c01e7e449ae2a6697d4d2783321303692f9'
	},
	TestVector{
		length: 74
		keyed:  true
		output: '4ce08f4762468a7670012164878d68340c52a35e66c1884d5c864889abc96677'
	},
	TestVector{
		length: 75
		keyed:  true
		output: '81ea0b7804124e0c22ea5fc71104a2afcb52a1fa816f3ecb7dcb5d9dea1786d0'
	},
	TestVector{
		length: 76
		keyed:  true
		output: 'fe362733b05f6bedaf9379d7f7936ede209b1f8323c3922549d9e73681b5db7b'
	},
	TestVector{
		length: 77
		keyed:  true
		output: 'eff37d30dfd20359be4e73fdf40d27734b3df90a97a55ed745297294ca85d09f'
	},
	TestVector{
		length: 78
		keyed:  true
		output: '172ffc67153d12e0ca76a8b6cd5d4731885b39ce0cac93a8972a18006c8b8baf'
	},
	TestVector{
		length: 79
		keyed:  true
		output: 'c47957f1cc88e83ef9445839709a480a036bed5f88ac0fcc8e1e703ffaac132c'
	},
	TestVector{
		length: 80
		keyed:  true
		output: '30f3548370cfdceda5c37b569b6175e799eef1a62aaa943245ae7669c227a7b5'
	},
	TestVector{
		length: 81
		keyed:  true
		output: 'c95dcb3cf1f27d0eef2f25d2413870904a877c4a56c2de1e83e2bc2ae2e46821'
	},
	TestVector{
		length: 82
		keyed:  true
		output: 'd5d0b5d705434cd46b185749f66bfb5836dcdf6ee549a2b7a4aee7f58007caaf'
	},
	TestVector{
		length: 83
		keyed:  true
		output: 'bbc124a712f15d07c300e05b668389a439c91777f721f8320c1c9078066d2c7e'
	},
	TestVector{
		length: 84
		keyed:  true
		output: 'a451b48c35a6c7854cfaae60262e76990816382ac0667e5a5c9e1b46c4342ddf'
	},
	TestVector{
		length: 85
		keyed:  true
		output: 'b0d150fb55e778d01147f0b5d89d99ecb20ff07e5e6760d6b645eb5b654c622b'
	},
	TestVector{
		length: 86
		keyed:  true
		output: '34f737c0ab219951eee89a9f8dac299c9d4c38f33fa494c5c6eefc92b6db08bc'
	},
	TestVector{
		length: 87
		keyed:  true
		output: '1a62cc3a00800dcbd99891080c1e098458193a8cc9f970ea99fbeff00318c289'
	},
	TestVector{
		length: 88
		keyed:  true
		output: 'cfce55ebafc840d7ae48281c7fd57ec8b482d4b704437495495ac414cf4a374b'
	},
	TestVector{
		length: 89
		keyed:  true
		output: '6746facf71146d999dabd05d093ae586648d1ee28e72617b99d0f0086e1e45bf'
	},
	TestVector{
		length: 90
		keyed:  true
		output: '571ced283b3f23b4e750bf12a2caf1781847bd890e43603cdc5976102b7bb11b'
	},
	TestVector{
		length: 91
		keyed:  true
		output: 'cfcb765b048e35022c5d089d26e85a36b005a2b80493d03a144e09f409b6afd1'
	},
	TestVector{
		length: 92
		keyed:  true
		output: '4050c7a27705bb27f42089b299f3cbe5054ead68727e8ef9318ce6f25cd6f31d'
	},
	TestVector{
		length: 93
		keyed:  true
		output: '184070bd5d265fbdc142cd1c5cd0d7e414e70369a266d627c8fba84fa5e84c34'
	},
	TestVector{
		length: 94
		keyed:  true
		output: '9edda9a4443902a9588c0d0ccc62b930218479a6841e6fe7d43003f04b1fd643'
	},
	TestVector{
		length: 95
		keyed:  true
		output: 'e412feef7908324a6da1841629f35d3d358642019310ec57c614836b63d30763'
	},
	TestVector{
		length: 96
		keyed:  true
		output: '1a2b8edff3f9acc1554fcbae3cf1d6298c6462e22e5eb0259684f835012bd13f'
	},
	TestVector{
		length: 97
		keyed:  true
		output: '288c4ad9b9409762ea07c24a41f04f69a7d74bee2d95435374bde946d7241c7b'
	},
	TestVector{
		length: 98
		keyed:  true
		output: '805691bb286748cfb591d3aebe7e6f4e4dc6e2808c65143cc004e4eb6fd09d43'
	},
	TestVector{
		length: 99
		keyed:  true
		output: 'd4ac8d3a0afc6cfa7b460ae3001baeb36dadb37da07d2e8ac91822df348aed3d'
	},
	TestVector{
		length: 100
		keyed:  true
		output: 'c376617014d20158bced3d3ba552b6eccf84e62aa3eb650e90029c84d13eea69'
	},
	TestVector{
		length: 101
		keyed:  true
		output: 'c41f09f43cecae7293d6007ca0a357087d5ae59be500c1cd5b289ee810c7b082'
	},
	TestVector{
		length: 102
		keyed:  true
		output: '03d1ced1fba5c39155c44b7765cb760c78708dcfc80b0bd8ade3a56da8830b29'
	},
	TestVector{
		length: 103
		keyed:  true
		output: '09bde6f152218dc92c41d7f45387e63e5869d807ec70b821405dbd884b7fcf4b'
	},
	TestVector{
		length: 104
		keyed:  true
		output: '71c9036e18179b90b37d39e9f05eb89cc5fc341fd7c477d0d7493285faca08a4'
	},
	TestVector{
		length: 105
		keyed:  true
		output: '5916833ebb05cd919ca7fe83b692d3205bef72392b2cf6bb0a6d43f994f95f11'
	},
	TestVector{
		length: 106
		keyed:  true
		output: 'f63aab3ec641b3b024964c2b437c04f6043c4c7e0279239995401958f86bbe54'
	},
	TestVector{
		length: 107
		keyed:  true
		output: 'f172b180bfb09740493120b6326cbdc561e477def9bbcfd28cc8c1c5e3379a31'
	},
	TestVector{
		length: 108
		keyed:  true
		output: 'cb9b89cc18381dd9141ade588654d4e6a231d5bf49d4d59ac27d869cbe100cf3'
	},
	TestVector{
		length: 109
		keyed:  true
		output: '7bd8815046fdd810a923e1984aaebdcdf84d87c8992d68b5eeb460f93eb3c8d7'
	},
	TestVector{
		length: 110
		keyed:  true
		output: '607be66862fd08ee5b19facac09dfdbcd40c312101d66e6ebd2b841f1b9a9325'
	},
	TestVector{
		length: 111
		keyed:  true
		output: '9fe03bbe69ab1834f5219b0da88a08b30a66c5913f0151963c360560db0387b3'
	},
	TestVector{
		length: 112
		keyed:  true
		output: '90a83585717b75f0e9b725e055eeeeb9e7a028ea7e6cbc07b20917ec0363e38c'
	},
	TestVector{
		length: 113
		keyed:  true
		output: '336ea0530f4a7469126e0218587ebbde3358a0b31c29d200f7dc7eb15c6aadd8'
	},
	TestVector{
		length: 114
		keyed:  true
		output: 'a79e76dc0abca4396f0747cd7b748df913007626b1d659da0c1f78b9303d01a3'
	},
	TestVector{
		length: 115
		keyed:  true
		output: '44e78a773756e0951519504d7038d28d0213a37e0ce375371757bc996311e3b8'
	},
	TestVector{
		length: 116
		keyed:  true
		output: '77ac012a3f754dcfeab5eb996be9cd2d1f96111b6e49f3994df181f28569d825'
	},
	TestVector{
		length: 117
		keyed:  true
		output: 'ce5a10db6fccdaf140aaa4ded6250a9c06e9222bc9f9f3658a4aff935f2b9f3a'
	},
	TestVector{
		length: 118
		keyed:  true
		output: 'ecc203a7fe2be4abd55bb53e6e673572e0078da8cd375ef430cc97f9f80083af'
	},
	TestVector{
		length: 119
		keyed:  true
		output: '14a5186de9d7a18b0412b8563e51cc5433840b4a129a8ff963b33a3c4afe8ebb'
	},
	TestVector{
		length: 120
		keyed:  true
		output: '13f8ef95cb86e6a638931c8e107673eb76ba10d7c2cd70b9d9920bbeed929409'
	},
	TestVector{
		length: 121
		keyed:  true
		output: '0b338f4ee12f2dfcb78713377941e0b0632152581d1332516e4a2cab1942cca4'
	},
	TestVector{
		length: 122
		keyed:  true
		output: 'eaab0ec37b3b8ab796e9f57238de14a264a076f3887d86e29bb5906db5a00e02'
	},
	TestVector{
		length: 123
		keyed:  true
		output: '23cb68b8c0e6dc26dc27766ddc0a13a99438fd55617aa4095d8f969720c872df'
	},
	TestVector{
		length: 124
		keyed:  true
		output: '091d8ee30d6f2968d46b687dd65292665742de0bb83dcc0004c72ce10007a549'
	},
	TestVector{
		length: 125
		keyed:  true
		output: '7f507abc6d19ba00c065a876ec5657868882d18a221bc46c7a6912541f5bc7ba'
	},
	TestVector{
		length: 126
		keyed:  true
		output: 'a0607c24e14e8c223db0d70b4d30ee88014d603f437e9e02aa7dafa3cdfbad94'
	},
	TestVector{
		length: 127
		keyed:  true
		output: 'ddbfea75cc467882eb3483ce5e2e756a4f4701b76b445519e89f22d60fa86e06'
	},
	TestVector{
		length: 128
		keyed:  true
		output: '0c311f38c35a4fb90d651c289d486856cd1413df9b0677f53ece2cd9e477c60a'
	},
	TestVector{
		length: 129
		keyed:  true
		output: '46a73a8dd3e70f59d3942c01df599def783c9da82fd83222cd662b53dce7dbdf'
	},
	TestVector{
		length: 130
		keyed:  true
		output: 'ad038ff9b14de84a801e4e621ce5df029dd93520d0c2fa38bff176a8b1d1698c'
	},
	TestVector{
		length: 131
		keyed:  true
		output: 'ab70c5dfbd1ea817fed0cd067293abf319e5d7901c2141d5d99b23f03a38e748'
	},
	TestVector{
		length: 132
		keyed:  true
		output: '1fffda67932b73c8ecaf009a3491a026953babfe1f663b0697c3c4ae8b2e7dcb'
	},
	TestVector{
		length: 133
		keyed:  true
		output: 'b0d2cc19472dd57f2b17efc03c8d58c2283dbb19da572f7755855aa9794317a0'
	},
	TestVector{
		length: 134
		keyed:  true
		output: 'a0d19a6ee33979c325510e276622df41f71583d07501b87071129a0ad94732a5'
	},
	TestVector{
		length: 135
		keyed:  true
		output: '724642a7032d1062b89e52bea34b75df7d8fe772d9fe3c93ddf3c4545ab5a99b'
	},
	TestVector{
		length: 136
		keyed:  true
		output: 'ade5eaa7e61f672d587ea03dae7d7b55229c01d06bc0a5701436cbd18366a626'
	},
	TestVector{
		length: 137
		keyed:  true
		output: '013b31ebd228fcdda51fabb03bb02d60ac20ca215aafa83bdd855e3755a35f0b'
	},
	TestVector{
		length: 138
		keyed:  true
		output: '332ed40bb10dde3c954a75d7b8999d4b26a1c063c1dc6e32c1d91bab7bbb7d16'
	},
	TestVector{
		length: 139
		keyed:  true
		output: 'c7a197b3a05b566bcc9facd20e441d6f6c2860ac9651cd51d6b9d2cdeeea0390'
	},
	TestVector{
		length: 140
		keyed:  true
		output: 'bd9cf64ea8953c037108e6f654914f3958b68e29c16700dc184d94a21708ff60'
	},
	TestVector{
		length: 141
		keyed:  true
		output: '8835b0ac021151df716474ce27ce4d3c15f0b2dab48003cf3f3efd0945106b9a'
	},
	TestVector{
		length: 142
		keyed:  true
		output: '3bfefa3301aa55c080190cffda8eae51d9af488b4c1f24c3d9a75242fd8ea01d'
	},
	TestVector{
		length: 143
		keyed:  true
		output: '08284d14993cd47d53ebaecf0df0478cc182c89c00e1859c84851686ddf2c1b7'
	},
	TestVector{
		length: 144
		keyed:  true
		output: '1ed7ef9f04c2ac8db6a864db131087f27065098e69c3fe78718d9b947f4a39d0'
	},
	TestVector{
		length: 145
		keyed:  true
		output: 'c161f2dcd57e9c1439b31a9dd43d8f3d7dd8f0eb7cfac6fb25a0f28e306f0661'
	},
	TestVector{
		length: 146
		keyed:  true
		output: 'c01969ad34c52caf3dc4d80d19735c29731ac6e7a92085ab9250c48dea48a3fc'
	},
	TestVector{
		length: 147
		keyed:  true
		output: '1720b3655619d2a52b3521ae0e49e345cb3389ebd6208acaf9f13fdacca8be49'
	},
	TestVector{
		length: 148
		keyed:  true
		output: '756288361c83e24c617cf95c905b22d017cdc86f0bf1d658f4756c7379873b7f'
	},
	TestVector{
		length: 149
		keyed:  true
		output: 'e7d0eda3452693b752abcda1b55e276f82698f5f1605403eff830bea0071a394'
	},
	TestVector{
		length: 150
		keyed:  true
		output: '2c82ecaa6b84803e044af63118afe544687cb6e6c7df49ed762dfd7c8693a1bc'
	},
	TestVector{
		length: 151
		keyed:  true
		output: '6136cbf4b441056fa1e2722498125d6ded45e17b52143959c7f4d4e395218ac2'
	},
	TestVector{
		length: 152
		keyed:  true
		output: '721d3245aafef27f6a624f47954b6c255079526ffa25e9ff77e5dcff473b1597'
	},
	TestVector{
		length: 153
		keyed:  true
		output: '9dd2fbd8cef16c353c0ac21191d509eb28dd9e3e0d8cea5d26ca839393851c3a'
	},
	TestVector{
		length: 154
		keyed:  true
		output: 'b2394ceacdebf21bf9df2ced98e58f1c3a4bbbff660dd900f62202d6785cc46e'
	},
	TestVector{
		length: 155
		keyed:  true
		output: '57089f222749ad7871765f062b114f43ba20ec56422a8b1e3f87192c0ea718c6'
	},
	TestVector{
		length: 156
		keyed:  true
		output: 'e49a9459961cd33cdf4aae1b1078a5dea7c040e0fea340c93a724872fc4af806'
	},
	TestVector{
		length: 157
		keyed:  true
		output: 'ede67f720effd2ca9c88994152d0201dee6b0a2d2c077aca6dae29f73f8b6309'
	},
	TestVector{
		length: 158
		keyed:  true
		output: 'e0f434bf22e3088039c21f719ffc67f0f2cb5e98a7a0194c76e96bf4e8e17e61'
	},
	TestVector{
		length: 159
		keyed:  true
		output: '277c04e2853484a4eba910ad336d01b477b67cc200c59f3c8d77eef8494f29cd'
	},
	TestVector{
		length: 160
		keyed:  true
		output: '156d5747d0c99c7f27097d7b7e002b2e185cb72d8dd7eb424a0321528161219f'
	},
	TestVector{
		length: 161
		keyed:  true
		output: '20ddd1ed9b1ca803946d64a83ae4659da67fba7a1a3eddb1e103c0f5e03e3a2c'
	},
	TestVector{
		length: 162
		keyed:  true
		output: 'f0af604d3dabbf9a0f2a7d3dda6bd38bba72c6d09be494fcef713ff10189b6e6'
	},
	TestVector{
		length: 163
		keyed:  true
		output: '9802bb87def4cc10c4a5fd49aa58dfe2f3fddb46b4708814ead81d23ba95139b'
	},
	TestVector{
		length: 164
		keyed:  true
		output: '4f8ce1e51d2fe7f24043a904d898ebfc91975418753413aa099b795ecb35cedb'
	},
	TestVector{
		length: 165
		keyed:  true
		output: 'bddc6514d7ee6ace0a4ac1d0e068112288cbcf560454642705630177cba608bd'
	},
	TestVector{
		length: 166
		keyed:  true
		output: 'd635994f6291517b0281ffdd496afa862712e5b3c4e52e4cd5fdae8c0e72fb08'
	},
	TestVector{
		length: 167
		keyed:  true
		output: '878d9ca600cf87e769cc305c1b35255186615a73a0da613b5f1c98dbf81283ea'
	},
	TestVector{
		length: 168
		keyed:  true
		output: 'a64ebe5dc185de9fdde7607b6998702eb23456184957307d2fa72e87a47702d6'
	},
	TestVector{
		length: 169
		keyed:  true
		output: 'ce50eab7b5eb52bdc9ad8e5a480ab780ca9320e44360b1fe37e03f2f7ad7de01'
	},
	TestVector{
		length: 170
		keyed:  true
		output: 'eeddb7c0db6e30abe66d79e327511e61fcebbc29f159b40a86b046ecf0513823'
	},
	TestVector{
		length: 171
		keyed:  true
		output: '787fc93440c1ec96b5ad01c16cf77916a1405f9426356ec921d8dff3ea63b7e0'
	},
	TestVector{
		length: 172
		keyed:  true
		output: '7f0d5eab47eefda696c0bf0fbf86ab216fce461e9303aba6ac374120e890e8df'
	},
	TestVector{
		length: 173
		keyed:  true
		output: 'b68004b42f14ad029f4c2e03b1d5eb76d57160e26476d21131bef20ada7d27f4'
	},
	TestVector{
		length: 174
		keyed:  true
		output: 'b0c4eb18ae250b51a41382ead92d0dc7455f9379fc9884428e4770608db0faec'
	},
	TestVector{
		length: 175
		keyed:  true
		output: 'f92b7a870c059f4d46464c824ec96355140bdce681322cc3a992ff103e3fea52'
	},
	TestVector{
		length: 176
		keyed:  true
		output: '5364312614813398cc525d4c4e146edeb371265fba19133a2c3d2159298a1742'
	},
	TestVector{
		length: 177
		keyed:  true
		output: 'f6620e68d37fb2af5000fc28e23b832297ecd8bce99e8be4d04e85309e3d3374'
	},
	TestVector{
		length: 178
		keyed:  true
		output: '5316a27969d7fe04ff27b283961bffc3bf5dfb32fb6a89d101c6c3b1937c2871'
	},
	TestVector{
		length: 179
		keyed:  true
		output: '81d1664fdf3cb33c24eebac0bd64244b77c4abea90bbe8b5ee0b2aafcf2d6a53'
	},
	TestVector{
		length: 180
		keyed:  true
		output: '345782f295b0880352e924a0467b5fbc3e8f3bfbc3c7e48b67091fb5e80a9442'
	},
	TestVector{
		length: 181
		keyed:  true
		output: '794111ea6cd65e311f74ee41d476cb632ce1e4b051dc1d9e9d061a19e1d0bb49'
	},
	TestVector{
		length: 182
		keyed:  true
		output: '2a85daf6138816b99bf8d08ba2114b7ab07975a78420c1a3b06a777c22dd8bcb'
	},
	TestVector{
		length: 183
		keyed:  true
		output: '89b0d5f289ec16401a069a960d0b093e625da3cf41ee29b59b930c5820145455'
	},
	TestVector{
		length: 184
		keyed:  true
		output: 'd0fdcb543943fc27d20864f52181471b942cc77ca675bcb30df31d358ef7b1eb'
	},
	TestVector{
		length: 185
		keyed:  true
		output: 'b17ea8d77063c709d4dc6b879413c343e3790e9e62ca85b7900b086f6b75c672'
	},
	TestVector{
		length: 186
		keyed:  true
		output: 'e71a3e2c274db842d92114f217e2c0eac8b45093fdfd9df4ca7162394862d501'
	},
	TestVector{
		length: 187
		keyed:  true
		output: 'c0476759ab7aa333234f6b44f5fd858390ec23694c622cb986e769c78edd733e'
	},
	TestVector{
		length: 188
		keyed:  true
		output: '9ab8eabb1416434d85391341d56993c55458167d4418b19a0f2ad8b79a83a75b'
	},
	TestVector{
		length: 189
		keyed:  true
		output: '7992d0bbb15e23826f443e00505d68d3ed7372995a5c3e498654102fbcd0964e'
	},
	TestVector{
		length: 190
		keyed:  true
		output: 'c021b30085151435df33b007ccecc69df1269f39ba25092bed59d932ac0fdc28'
	},
	TestVector{
		length: 191
		keyed:  true
		output: '91a25ec0ec0d9a567f89c4bfe1a65a0e432d07064b4190e27dfb81901fd3139b'
	},
	TestVector{
		length: 192
		keyed:  true
		output: '5950d39a23e1545f301270aa1a12f2e6c453776e4d6355de425cc153f9818867'
	},
	TestVector{
		length: 193
		keyed:  true
		output: 'd79f14720c610af179a3765d4b7c0968f977962dbf655b521272b6f1e194488e'
	},
	TestVector{
		length: 194
		keyed:  true
		output: 'e9531bfc8b02995aeaa75ba27031fadbcbf4a0dab8961d9296cd7e84d25d6006'
	},
	TestVector{
		length: 195
		keyed:  true
		output: '34e9c26a01d7f16181b454a9d1623c233cb99d31c694656e9413aca3e918692f'
	},
	TestVector{
		length: 196
		keyed:  true
		output: 'd9d7422f437bd439ddd4d883dae2a08350173414be78155133fff1964c3d7972'
	},
	TestVector{
		length: 197
		keyed:  true
		output: '4aee0c7aaf075414ff1793ead7eaca601775c615dbd60b640b0a9f0ce505d435'
	},
	TestVector{
		length: 198
		keyed:  true
		output: '6bfdd15459c83b99f096bfb49ee87b063d69c1974c6928acfcfb4099f8c4ef67'
	},
	TestVector{
		length: 199
		keyed:  true
		output: '9fd1c408fd75c336193a2a14d94f6af5adf050b80387b4b010fb29f4cc72707c'
	},
	TestVector{
		length: 200
		keyed:  true
		output: '13c88480a5d00d6c8c7ad2110d76a82d9b70f4fa6696d4e5dd42a066dcaf9920'
	},
	TestVector{
		length: 201
		keyed:  true
		output: '820e725ee25fe8fd3a8d5abe4c46c3ba889de6fa9191aa22ba67d5705421542b'
	},
	TestVector{
		length: 202
		keyed:  true
		output: '32d93a0eb02f42fbbcaf2bad0085b282e46046a4df7ad10657c9d6476375b93e'
	},
	TestVector{
		length: 203
		keyed:  true
		output: 'adc5187905b1669cd8ec9c721e1953786b9d89a9bae30780f1e1eab24a00523c'
	},
	TestVector{
		length: 204
		keyed:  true
		output: 'e90756ff7f9ad810b239a10ced2cf9b2284354c1f8c7e0accc2461dc796d6e89'
	},
	TestVector{
		length: 205
		keyed:  true
		output: '1251f76e56978481875359801db589a0b22f86d8d634dc04506f322ed78f17e8'
	},
	TestVector{
		length: 206
		keyed:  true
		output: '3afa899fd980e73ecb7f4d8b8f291dc9af796bc65d27f974c6f193c9191a09fd'
	},
	TestVector{
		length: 207
		keyed:  true
		output: 'aa305be26e5deddc3c1010cbc213f95f051c785c5b431e6a7cd048f161787528'
	},
	TestVector{
		length: 208
		keyed:  true
		output: '8ea1884ff32e9d10f039b407d0d44e7e670abd884aeee0fb757ae94eaa97373d'
	},
	TestVector{
		length: 209
		keyed:  true
		output: 'd482b2155d4dec6b4736a1f1617b53aaa37310277d3fef0c37ad41768fc235b4'
	},
	TestVector{
		length: 210
		keyed:  true
		output: '4d413971387e7a8898a8dc2a27500778539ea214a2dfe9b3d7e8ebdce5cf3db3'
	},
	TestVector{
		length: 211
		keyed:  true
		output: '696e5d46e6c57e8796e4735d08916e0b7929b3cf298c296d22e9d3019653371c'
	},
	TestVector{
		length: 212
		keyed:  true
		output: '1f5647c1d3b088228885865c8940908bf40d1a8272821973b160008e7a3ce2eb'
	},
	TestVector{
		length: 213
		keyed:  true
		output: 'b6e76c330f021a5bda65875010b0edf09126c0f510ea849048192003aef4c61c'
	},
	TestVector{
		length: 214
		keyed:  true
		output: '3cd952a0beada41abb424ce47f94b42be64e1ffb0fd0782276807946d0d0bc55'
	},
	TestVector{
		length: 215
		keyed:  true
		output: '98d92677439b41b7bb513312afb92bcc8ee968b2e3b238cecb9b0f34c9bb63d0'
	},
	TestVector{
		length: 216
		keyed:  true
		output: 'ecbca2cf08ae57d517ad16158a32bfa7dc0382eaeda128e91886734c24a0b29d'
	},
	TestVector{
		length: 217
		keyed:  true
		output: '942cc7c0b52e2b16a4b89fa4fc7e0bf609e29a08c1a8543452b77c7bfd11bb28'
	},
	TestVector{
		length: 218
		keyed:  true
		output: '8a065d8b61a0dffb170d5627735a76b0e9506037808cba16c345007c9f79cf8f'
	},
	TestVector{
		length: 219
		keyed:  true
		output: '1b9fa19714659c78ff413871849215361029ac802b1cbcd54e408bd87287f81f'
	},
	TestVector{
		length: 220
		keyed:  true
		output: '8dab071bcd6c7292a9ef727b4ae0d86713301da8618d9a48adce55f303a869a1'
	},
	TestVector{
		length: 221
		keyed:  true
		output: '8253e3e7c7b684b9cb2beb014ce330ff3d99d17abbdbabe4f4d674ded53ffc6b'
	},
	TestVector{
		length: 222
		keyed:  true
		output: 'f195f321e9e3d6bd7d074504dd2ab0e6241f92e784b1aa271ff648b1cab6d7f6'
	},
	TestVector{
		length: 223
		keyed:  true
		output: '27e4cc72090f241266476a7c09495f2db153d5bcbd761903ef79275ec56b2ed8'
	},
	TestVector{
		length: 224
		keyed:  true
		output: '899c2405788e25b99a1846355e646d77cf400083415f7dc5afe69d6e17c00023'
	},
	TestVector{
		length: 225
		keyed:  true
		output: 'a59b78c4905744076bfee894de707d4f120b5c6893ea0400297d0bb834727632'
	},
	TestVector{
		length: 226
		keyed:  true
		output: '59dc78b105649707a2bb4419c48f005400d3973de3736610230435b10424b24f'
	},
	TestVector{
		length: 227
		keyed:  true
		output: 'c0149d1d7e7a6353a6d906efe728f2f329fe14a4149a3ea77609bc42b975ddfa'
	},
	TestVector{
		length: 228
		keyed:  true
		output: 'a32f241474a6c16932e9243be0cf09bcdc7e0ca0e7a6a1b9b1a0f01e41502377'
	},
	TestVector{
		length: 229
		keyed:  true
		output: 'b239b2e4f81841361c1339f68e2c359f929af9ad9f34e01aab4631ad6d5500b0'
	},
	TestVector{
		length: 230
		keyed:  true
		output: '85fb419c7002a3e0b4b6ea093b4c1ac6936645b65dac5ac15a8528b7b94c1754'
	},
	TestVector{
		length: 231
		keyed:  true
		output: '9619720625f190b93a3fad186ab314189633c0d3a01e6f9bc8c4a8f82f383dbf'
	},
	TestVector{
		length: 232
		keyed:  true
		output: '7d620d90fe69fa469a6538388970a1aa09bb48a2d59b347b97e8ce71f48c7f46'
	},
	TestVector{
		length: 233
		keyed:  true
		output: '294383568596fb37c75bbacd979c5ff6f20a556bf8879cc72924855df9b8240e'
	},
	TestVector{
		length: 234
		keyed:  true
		output: '16b18ab314359c2b833c1c6986d48c55a9fc97cde9a3c1f10a3177140f73f738'
	},
	TestVector{
		length: 235
		keyed:  true
		output: '8cbbdd14bc33f04cf45813e4a153a273d36adad5ce71f499eeb87fb8ac63b729'
	},
	TestVector{
		length: 236
		keyed:  true
		output: '69c9a498db174ecaefcc5a3ac9fdedf0f813a5bec727f1e775babdec7718816e'
	},
	TestVector{
		length: 237
		keyed:  true
		output: 'b462c3be40448f1d4f80626254e535b08bc9cdcff599a768578d4b2881a8e3f0'
	},
	TestVector{
		length: 238
		keyed:  true
		output: '553e9d9c5f360ac0b74a7d44e5a391dad4ced03e0c24183b7e8ecabdf1715a64'
	},
	TestVector{
		length: 239
		keyed:  true
		output: '7a7c55a56fa9ae51e655e01975d8a6ff4ae9e4b486fcbe4eac044588f245ebea'
	},
	TestVector{
		length: 240
		keyed:  true
		output: '2afdf3c82abc4867f5de111286c2b3be7d6e48657ba923cfbf101a6dfcf9db9a'
	},
	TestVector{
		length: 241
		keyed:  true
		output: '41037d2edcdce0c49b7fb4a6aa0999ca66976c7483afe631d4eda283144f6dfc'
	},
	TestVector{
		length: 242
		keyed:  true
		output: 'c4466f8497ca2eeb4583a0b08e9d9ac74395709fda109d24f2e4462196779c5d'
	},
	TestVector{
		length: 243
		keyed:  true
		output: '75f609338aa67d969a2ae2a2362b2da9d77c695dfd1df7224a6901db932c3364'
	},
	TestVector{
		length: 244
		keyed:  true
		output: '68606ceb989d5488fc7cf649f3d7c272ef055da1a93faecd55fe06f6967098ca'
	},
	TestVector{
		length: 245
		keyed:  true
		output: '44346bdeb7e052f6255048f0d9b42c425bab9c3dd24168212c3ecf1ebf34e6ae'
	},
	TestVector{
		length: 246
		keyed:  true
		output: '8e9cf6e1f366471f2ac7d2ee9b5e6266fda71f8f2e4109f2237ed5f8813fc718'
	},
	TestVector{
		length: 247
		keyed:  true
		output: '84bbeb8406d250951f8c1b3e86a7c010082921833dfd9555a2f909b1086eb4b8'
	},
	TestVector{
		length: 248
		keyed:  true
		output: 'ee666f3eef0f7e2a9c222958c97eaf35f51ced393d714485ab09a069340fdf88'
	},
	TestVector{
		length: 249
		keyed:  true
		output: 'c153d34a65c47b4a62c5cacf24010975d0356b2f32c8f5da530d338816ad5de6'
	},
	TestVector{
		length: 250
		keyed:  true
		output: '9fc5450109e1b779f6c7ae79d56c27635c8dd426c5a9d54e2578db989b8c3b4e'
	},
	TestVector{
		length: 251
		keyed:  true
		output: 'd12bf3732ef4af5c22fa90356af8fc50fcb40f8f2ea5c8594737a3b3d5abdbd7'
	},
	TestVector{
		length: 252
		keyed:  true
		output: '11030b9289bba5af65260672ab6fee88b87420acef4a1789a2073b7ec2f2a09e'
	},
	TestVector{
		length: 253
		keyed:  true
		output: '69cb192b8444005c8c0ceb12c846860768188cda0aec27a9c8a55cdee2123632'
	},
	TestVector{
		length: 254
		keyed:  true
		output: 'db444c15597b5f1a03d1f9edd16e4a9f43a667cc275175dfa2b704e3bb1a9b83'
	},
	TestVector{
		length: 255
		keyed:  true
		output: '3fb735061abc519dfe979e54c1ee5bfad0a9d858b3315bad34bde999efd724dd'
	},
]

// Compare with the published lowercase hex without allocating a formatted digest.
fn digest_matches_hex(digest []u8, expected string) bool {
	if expected.len != 2 * digest.len {
		return false
	}
	digits := '0123456789abcdef'
	// The digest and expected indices are bounded by their lengths. Both nibbles fit in digits.
	data := unsafe { &u8(digest.data) }
	for i in 0 .. digest.len {
		b := unsafe { data[i] }
		matches := unsafe {
			expected.str[2 * i] == digits.str[b >> 4] && expected.str[2 * i + 1] == digits.str[b & 0x0f]
		}
		if !matches {
			return false
		}
	}
	return true
}

fn test_all_vectors() {
	// The published vectors use prefixes of the same ascending byte sequence.
	sequence := []u8{len: 256, init: u8(index)}
	key_bytes := sequence[..32]
	empty_key := []u8{}
	for v in vectors {
		input := sequence[..v.length]
		key := if v.keyed { key_bytes } else { empty_key }

		mut d := if key.len == 0 {
			new256() or {
				assert false, 'unable to create new 256 bit hash digest: ${err}'
				return
			}
		} else {
			new_pmac256(key) or {
				assert false, 'unable to create new 256 bit pmac digest: ${err}'
				return
			}
		}

		d.write(input) or {
			assert false, 'unable to add input ${input}: ${err}'
			return
		}

		hash := d.checksum()

		assert digest_matches_hex(hash, v.output), 'input: ${input.hex()} key: ${key.hex()} expected: ${v.output} got: ${hash.hex()}'
	}
}
