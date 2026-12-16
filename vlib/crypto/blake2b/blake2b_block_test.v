module blake2b

import encoding.hex

// from RFC-7693 Appendix A
const expected_m_results = [u64(0x0000000000636261), 0x0000000000000000, 0x0000000000000000,
	0x0000000000000000, 0x0000000000000000, 0x0000000000000000, 0x0000000000000000, 0x0000000000000000,
	0x0000000000000000, 0x0000000000000000, 0x0000000000000000, 0x0000000000000000, 0x0000000000000000,
	0x0000000000000000, 0x0000000000000000, 0x0000000000000000]

// from RFC-7693 Appendix A
const expected_v_initial_results = [u64(0x6a09e667f2bdc948), 0xbb67ae8584caa73b, 0x3c6ef372fe94f82b,
	0xa54ff53a5f1d36f1, 0x510e527fade682d1, 0x9b05688c2b3e6c1f, 0x1f83d9abfb41bd6b, 0x5be0cd19137e2179,
	0x6a09e667f3bcc908, 0xbb67ae8584caa73b, 0x3c6ef372fe94f82b, 0xa54ff53a5f1d36f1, 0x510e527fade682d2,
	0x9b05688c2b3e6c1f, 0xe07c265404be4294, 0x5be0cd19137e2179]

// from RFC-7693 Appendix A
const expected_v_results = [
	[u64(0x86b7c1568029bb79), 0xc12cbcc809ff59f3, 0xc6a5214cc0eaca8e, 0x0c87cd524c14cc5d,
		0x44ee6039bd86a9f7, 0xa447c850aa694a7e, 0xde080f1bb1c0f84b, 0x595cb8a9a1aca66c,
		0xbec3ae837eac4887, 0x6267fc79df9d6ad1, 0xfa87b01273fa6dbe, 0x521a715c63e08d8a,
		0xe02d0975b8d37a83, 0x1c7b754f08b7d193, 0x8f885a76b6e578fe, 0x2318a24e2140fc64],
	[u64(0x53281e83806010f2), 0x3594b403f81b4393, 0x8cd63c7462de0dff, 0x85f693f3da53f974,
		0xbaabdbb2f386d9ae, 0xca5425aec65a10a8, 0xc6a22e2ff0f7aa48, 0xc6a56a51cb89c595,
		0x224e6a3369224f96, 0x500e125e58a92923, 0xe9e4ad0d0e1a0d48, 0x85df9dc143c59a74,
		0x92a3aaaa6d952b7f, 0xc5fdf71090fae853, 0x2a8a40f15a462dd0, 0x572d17effdd37358],
	[u64(0x60ed96aa7ad41725), 0xe46a743c71800b9d, 0x1a04b543a01f156b, 0xa2f8716e775c4877,
		0xda0a61bcde4267ea, 0xb1dd230754d7bdee, 0x25a1422779e06d14, 0xe6823ae4c3ff58a5,
		0xa1677e19f37fd5da, 0x22bdce6976b08c51, 0xf1de8696bec11bf1, 0xa0ebd586a4a1d2c8,
		0xc804ebab11c99fa9, 0x8e0cec959c715793, 0x7c45557fae0d4d89, 0x716343f52fdd265e],
	[u64(0xbb2a77d3a8382351), 0x45eb47971f23b103, 0x98be297f6e45c684, 0xa36077dee3370b89,
		0x8a03c4cb7e97590a, 0x24192e49ebf54ea0, 0x4f82c9401cb32d7a, 0x8ccd013726420dc4,
		0xa9c9a8f17b1fc614, 0x55908187977514a0, 0x5b44273e66b19d27, 0xb6d5c9fca2579327,
		0x086092cfb858437e, 0x5c4be2156dbeecf9, 0x2efede99ed4eff16, 0x3e7b5f234cd1f804],
	[u64(0xc79c15b3d423b099), 0x2da2224e8da97556, 0x77d2b26df1c45c55, 0x8934eb09a3456052,
		0x0f6d9eeed157da2a, 0x6fe66467af88c0a9, 0x4eb0b76284c7aafb, 0x299c8e725d954697,
		0xb2240b59e6d567d3, 0x2643c2370e49ebfd, 0x79e02eef20cdb1ae, 0x64b3eed7bb602f39,
		0xb97d2d439e4df63d, 0xc718e755294c9111, 0x1f0893f2772bb373, 0x1205ea4a7859807d],
	[u64(0xe58f97d6385baee4), 0x7640aa9764da137a, 0xdeb4c7c23efe287e, 0x70f6f41c8783c9f6,
		0x7127cd48c76a7708, 0x9e472af0be3db3f6, 0x0f244c62ddf71788, 0x219828aa83880842,
		0x41cca9073c8c4d0d, 0x5c7912bc10df3b4b, 0xa2c3abbd37510ee2, 0xcb5668cc2a9f7859,
		0x8733794f07ac1500, 0xc67a6be42335aa6f, 0xacb22b28681e4c82, 0xdb2161604cbc9828],
	[u64(0x6e2d286eeadedc81), 0xbcf02c0787e86358, 0x57d56a56dd015edf, 0x55d899d40a5d0d0a,
		0x819415b56220c459, 0xb63c479a6a769f02, 0x258e55e0ec1f362a, 0x3a3b4ec60e19dfdc,
		0x04d769b3fcb048db, 0xb78a9a33e9bff4dd, 0x5777272ae1e930c0, 0x5a387849e578dbf6,
		0x92aac307cf2c0afc, 0x30aaccc4f06dafaa, 0x483893cc094f8863, 0xe03c6cc89c26bf92],
	[u64(0xffc83ece76024d01), 0x1be7bffb8c5cc5f9, 0xa35a18cbac4c65b7, 0xb7c2c7e6d88c285f,
		0x81937da314a50838, 0xe1179523a2541963, 0x3a1fad7106232b8f, 0x1c7ede92ab8b9c46,
		0xa3c2d35e4f685c10, 0xa53d3f73aa619624, 0x30bbcc0285a22f65, 0xbcefbb6a81539e5d,
		0x3841def6f4c9848a, 0x98662c85fba726d4, 0x7762439bd5a851bd, 0xb0b9f0d443d1a889],
	[u64(0x753a70a1e8faeadd), 0x6b0d43ca2c25d629, 0xf8343ba8b94f8c0b, 0xbc7d062b0db5cf35,
		0x58540ee1b1aebc47, 0x63c5b9b80d294cb9, 0x490870ecad27debd, 0xb2a90ddf667287fe,
		0x316cc9ebeefad8fc, 0x4a466bcd021526a4, 0x5da7f7638cec5669, 0xd9c8826727d306fc,
		0x88ed6c4f3bd7a537, 0x19ae688ddf67f026, 0x4d8707aab40f7e6d, 0xfd3f572687fea4f1],
	[u64(0xe630c747ccd59c4f), 0xbc713d41127571ca, 0x46db183025025078, 0x6727e81260610140,
		0x2d04185eac2a8cba, 0x5f311b88904056ec, 0x40bd313009201aab, 0x0099d4f82a2a1eab,
		0x6dd4fbc1de60165d, 0xb3b0b51de3c86270, 0x900aee2f233b08e5, 0xa07199d87ad058d8,
		0x2c6b25593d717852, 0x37e8ca471beaa5f8, 0x2cfc1bac10ef4457, 0x01369ec18746e775],
	[u64(0xe801f73b9768c760), 0x35c6d22320be511d, 0x306f27584f65495e, 0xb51776adf569a77b,
		0xf4f1be86690b3c34, 0x3cc88735d1475e4b, 0x5dac67921ff76949, 0x1cdb9d31ad70cc4e,
		0x35ba354a9c7df448, 0x4929cbe45679d73e, 0x733d1a17248f39db, 0x92d57b736f5f170a,
		0x61b5c0a41d491399, 0xb5c333457e12844a, 0xbd696be010d0d889, 0x02231e1a917fe0bd],
	[u64(0x12ef8a641ec4f6d6), 0xbced5de977c9faf5, 0x733ca476c5148639, 0x97df596b0610f6fc,
		0xf42c16519ad5afa7, 0xaa5ac1888e10467e, 0x217d930aa51787f3, 0x906a6ff19e573942,
		0x75ab709bd3dcbf24, 0xee7ce1f345947aa4, 0xf8960d6c2faf5f5e, 0xe332538a36b6d246,
		0x885bef040ef6aa0b, 0xa4939a417bfb78a3, 0x646cbb7af6dce980, 0xe813a23c60af3b82],
]

// from RFC-7693 Appendix A
const expected_h_results = [u64(0x0d4d1c983fa580ba), 0xe9f6129fb697276a, 0xb7c45a68142f214c,
	0xd1a2ffdb6fbb124b, 0x2d79ab2a39c5877d, 0x95cc3345ded552c2, 0x5a92f1dba88ad318, 0x239900d4ed8623b9]

fn test_mixing_function_g() {
	mut d := new512() or {
		assert false, 'unable to create new 512 bit hash digest: ${err}'
		return
	}

	// set up the message blocks with the value 'abc'
	// the firet block will have the 3 bytes of the text to hash
	// and the rest of the first block and the other 15 blocks
	// will be all zeros.  d.m[1..16] should already be zero.
	d.m[0] = 0x0000000000636261

	// indicate that we have 3 bytes in the message block
	d.t = d.t.add_64(3)

	// indicate that the message block contains the end of the
	// text being hashed.
	f := true

	// initialize the working vector from the digest and IV values
	mut v := [16]u64{}
	for i in 0 .. 8 {
		v[i] = d.h[i]
		v[i + 8] = iv[i]
	}

	// fold in the 128-bit message length
	v[12] ^= d.t.lo
	v[13] ^= d.t.hi

	// and flip the bits in v[14] because this is the end of the
	// text being hashed.
	if f {
		v[14] = ~v[14]
	}

	for i in 0 .. 16 {
		assert v[i] == expected_v_initial_results[i], 'expeccted expected_v_initial_results[${i}] ${expected_v_initial_results[i]:016x} actual v[${i}] ${v[i]:016x}'
	}

	for i in 0 .. 16 {
		assert d.m[i] == expected_m_results[i], 'expeccted expected_m_results[${i}] ${expected_m_results[i]:016x} actual d.m[${i}] ${d.m[i]:016x}'
	}

	for r in 0 .. expected_v_results.len {
		d.mixing_round(mut v, sigma[r % 10])

		for i in 0 .. 16 {
			assert v[i] == expected_v_results[r][i], 'expeccted expected_v_results[${r}][${i}] ${expected_v_results[r][i]:016x} actual v[${i}] ${v[i]:016x}'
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
		assert d.h[i] == expected_h_results[i], 'expeccted expected_h_results[${i}] ${expected_h_results[i]:016x} actual d.h[${i}] ${d.h[i]:016x}'
	}
}

// Coverage for the blake2b convenience surface that blake2b_test.v does not
// reach: the 160/256/384-bit constructors and one-shot hashes, every keyed
// variant, new_digest parameter handling, and Digest.str.
//
// The 512-bit unkeyed rows for "abc" and "" are the published BLAKE2b values.
// Every other expectation was measured with this compiler and then confirmed
// against CPython 3.13's hashlib.blake2b, an independent implementation of the
// BLAKE2 specification, so the table is a cross-implementation check rather
// than a recording of this compiler's output.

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

const fox = '54686520717569636b2062726f776e20666f78206a756d7073206f76657220746865206c617a7920646f67'

const key64 = '000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f' +
	'202122232425262728292a2b2c2d2e2f303132333435363738393a3b3c3d3e3f'

const unkeyed_vectors = [
	UnkeyedVector{
		size:   size512
		input:  ''
		output: '786a02f742015903c6c6fd852552d272912f4740e15847618a86e217f71f5419d25e1031afee585313896444934eb04b903a685b1448b755d56f701afe9be2ce'
	},
	UnkeyedVector{
		size:   size512
		input:  '616263'
		output: 'ba80a53f981c4d0d6a2797b69f12f6e94c212f14685ac4b74b12bb6fdbffa2d17d87c5392aab792dc252d5de4533cc9518d38aa8dbf1925ab92386edd4009923'
	},
	UnkeyedVector{
		size:   size384
		input:  '616263'
		output: '6f56a82c8e7ef526dfe182eb5212f7db9df1317e57815dbda46083fc30f54ee6c66ba83be64b302d7cba6ce15bb556f4'
	},
	UnkeyedVector{
		size:   size256
		input:  '616263'
		output: 'bddd813c634239723171ef3fee98579b94964e3bb1cb3e427262c8c068d52319'
	},
	UnkeyedVector{
		size:   size160
		input:  '616263'
		output: '384264f676f39536840523f284921cdc68b6846b'
	},
	UnkeyedVector{
		size:   size512
		input:  '00'
		output: '2fa3f686df876995167e7c2e5d74c4c7b6e48f8068fe0e44208344d480f7904c36963e44115fe3eb2a3ac8694c28bcb4f5a0f3276f2e79487d8219057a506e4b'
	},
	UnkeyedVector{
		size:   size512
		input:  '0001020304050607'
		output: 'e998e0dc03ec30eb99bb6bfaaf6618acc620320d7220b3af2b23d112d8e9cb1262f3c0d60d183b1ee7f096d12dae42c958418600214d04f5ed6f5e718be35566'
	},
	UnkeyedVector{
		size:   size512
		input:  fox
		output: 'a8add4bdddfd93e4877d2746e62817b116364a1fa7bc148d95090bc7333b3673f82401cf7aa2e4cb1ecd90296e3f14cb5413f8ed77be73045b13914cdcd6a918'
	},
	UnkeyedVector{
		size:   size384
		input:  fox
		output: 'b7c81b228b6bd912930e8f0b5387989691c1cee1e65aade4da3b86a3c9f678fc8018f6ed9e2906720c8d2a3aeda9c03d'
	},
	UnkeyedVector{
		size:   size256
		input:  fox
		output: '01718cec35cd3d796dd00020e0bfecb473ad23457d063b75eff29c0ffa2e58a9'
	},
	UnkeyedVector{
		size:   size160
		input:  fox
		output: '3c523ed102ab45a37d54f5610d5a983162fde84f'
	},
]

const keyed_vectors = [
	KeyedVector{
		size:   size512
		input:  '616263'
		key:    '6b'
		output: 'aa65cf292e7df1f7439b350072d55485083ccf55b149a400c8c0548233f46447d9f95242a31bf783081c997a6c26e086bc8c0f363dd0c03e8f8edfae0c4aa5ca'
	},
	KeyedVector{
		size:   size384
		input:  '616263'
		key:    '6b'
		output: '87e3bc09578eec3129bcfe0a49d828f804fc411ccff622fb1c10a3cad995f1687e3a6acdac659d86ba432c5525cd0ab1'
	},
	KeyedVector{
		size:   size256
		input:  '616263'
		key:    '6b'
		output: '12f0b4a482a321476483eac3387d86e810573152916fb35bf7a6b9951f221db3'
	},
	KeyedVector{
		size:   size160
		input:  '616263'
		key:    '6b'
		output: '80c13d2f8ead0851ff032b67bac5384ee17f35c7'
	},
	KeyedVector{
		size:   size512
		input:  '616263'
		key:    key64
		output: '06bbc3dedf13a31139498655251b7588ccd3bb5aaa071b2d44d8e0a04095579ed590fbfdcf941f4370ce5ce623624e7a76d33e7a8109dcda9b57d72f8f8efa51'
	},
	KeyedVector{
		size:   size384
		input:  '616263'
		key:    key64
		output: '93043d2104d6cc8ad34b52d905288a06811559eb8e9f8892d79e2b181f91deb536923f536e6da57296e36d9cdb0aa74d'
	},
	KeyedVector{
		size:   size256
		input:  '616263'
		key:    key64
		output: 'dff38c978666dff5631db35ca15535520d134f5c8060ea569c6a178ad393719f'
	},
	KeyedVector{
		size:   size160
		input:  '616263'
		key:    key64
		output: 'f3464811aec9776024bd78c73dbaad63a62c509b'
	},
	KeyedVector{
		size:   size512
		input:  ''
		key:    '6b'
		output: 'a393a0e4093eea8bfd03ebe262849654a10fbf67afc7f4f533efc0f992b33cbc574f32066446c2447ef23d5e86fabfd213b9eed79173ee8900909f2da52269cc'
	},
	KeyedVector{
		size:   size160
		input:  ''
		key:    key64
		output: '15efac5a414effae1c5bc667974437c08cb07465'
	},
	KeyedVector{
		size:   size512
		input:  fox
		key:    '6b6579'
		output: '66f642208454bf2e066dac9eab68fae0146bb544c1d46e1f427008f068a45d872cd0c1fc23e7ba82a95d084aadf5e4af9edaf761fb6ced9e485a28c59a3f714c'
	},
	KeyedVector{
		size:   size384
		input:  fox
		key:    '6b6579'
		output: '7dd5bc8af8eaf5135df5014bda601faf0c744f9286718cc9edc9f74c20a07c3e8ac1b05ebdb21880ff420320d064b3ba'
	},
	KeyedVector{
		size:   size256
		input:  fox
		key:    '6b6579'
		output: '27fbd5f2cdea2c98fa372a1a3b572a2f51c06bc627e306de84663f48c8b0eb13'
	},
	KeyedVector{
		size:   size160
		input:  fox
		key:    '6b6579'
		output: '6dc7bc109586c90d88d501dc74207680dee0b56f'
	},
]

// block_size is 128, so these lengths straddle every write path boundary.
const boundary_vectors = [
	BoundaryVector{
		len:    1
		output: '2fa3f686df876995167e7c2e5d74c4c7b6e48f8068fe0e44208344d480f7904c36963e44115fe3eb2a3ac8694c28bcb4f5a0f3276f2e79487d8219057a506e4b'
	},
	BoundaryVector{
		len:    63
		output: 'd10bf9a15b1c9fc8d41f89bb140bf0be08d2f3666176d13baac4d381358ad074c9d4748c300520eb026daeaea7c5b158892fde4e8ec17dc998dcd507df26eb63'
	},
	BoundaryVector{
		len:    64
		output: '2fc6e69fa26a89a5ed269092cb9b2a449a4409a7a44011eecad13d7c4b0456602d402fa5844f1a7a758136ce3d5d8d0e8b86921ffff4f692dd95bdc8e5ff0052'
	},
	BoundaryVector{
		len:    65
		output: 'fcbe8be7dcb49a32dbdf239459e26308b84dff1ea480df8d104eeff34b46fae98627b450c2267d48c0946a697c5b59531452ac0484f1c84e3a33d0c339bb2e28'
	},
	BoundaryVector{
		len:    127
		output: 'b6292669ccd38d5f01caae96ba272c76a879a45743afa0725d83b9ebb26665b731f1848c52f11972b6644f554c064fa90780dbbbf3a89d4fc31f67df3e5857ef'
	},
	BoundaryVector{
		len:    128
		output: '2319e3789c47e2daa5fe807f61bec2a1a6537fa03f19ff32e87eecbfd64b7e0e8ccff439ac333b040f19b0c4ddd11a61e24ac1fe0f10a039806c5dcc0da3d115'
	},
	BoundaryVector{
		len:    129
		output: 'f59711d44a031d5f97a9413c065d1e614c417ede998590325f49bad2fd444d3e4418be19aec4e11449ac1a57207898bc57d76a1bcf3566292c20c683a5c4648f'
	},
	BoundaryVector{
		len:    200
		output: 'fb3c1f0f56a56f8e316fdf5d853c8c872c39635d083634c3904fc3ac07d1b578e85ff0e480e92d44ade33b62e893ee32343e79ddf6ef292e89b582d312502314'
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
		size160 { sum160(data) }
		size256 { sum256(data) }
		size384 { sum384(data) }
		size512 { sum512(data) }
		else { panic('unexpected digest size ${size}') }
	}
}

fn pmac_with_size(data []u8, key []u8, size int) []u8 {
	return match size {
		size160 { pmac160(data, key) }
		size256 { pmac256(data, key) }
		size384 { pmac384(data, key) }
		size512 { pmac512(data, key) }
		else { panic('unexpected digest size ${size}') }
	}
}

fn keyed_digest_with_size(key []u8, size int) !&Digest {
	return match size {
		size160 { new_pmac160(key)! }
		size256 { new_pmac256(key)! }
		size384 { new_pmac384(key)! }
		size512 { new_pmac512(key)! }
		else { panic('unexpected digest size ${size}') }
	}
}

fn plain_digest_with_size(size int) !&Digest {
	return match size {
		size160 { new160()! }
		size256 { new256()! }
		size384 { new384()! }
		size512 { new512()! }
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
		got := sum512(input[..v.len])
		assert got.len == size512
		assert got.hex() == v.output, 'length ${v.len}'
	}
}

fn test_multi_block_input() {
	// 100000 bytes exercises the streaming loop well past the last block flush.
	big := []u8{len: 100_000, init: u8(index)}
	got := sum512(big)
	assert got.hex() == '903faa04cbaa8c969a72dee2216e0ab460476493df672f8fb486ddfef43ffe3eafaa6db2be060d10269ecd84f592fe61af485a1bdb46913106f5921244b5d34d'
}

fn test_named_digest_constructors_match_sum() {
	for v in unkeyed_vectors {
		data := decode_hex(v.input)
		mut d := plain_digest_with_size(v.size)!
		d.write(data)!
		assert d.checksum() == sum_with_size(data, v.size), 'input ${v.input} size ${v.size}'
	}
}

fn test_named_keyed_digest_constructors_match_pmac() {
	for v in keyed_vectors {
		data := decode_hex(v.input)
		key := decode_hex(v.key)
		mut d := keyed_digest_with_size(key, v.size)!
		d.write(data)!
		assert d.checksum() == pmac_with_size(data, key, v.size), 'input ${v.input} size ${v.size}'
	}
}

fn test_new_digest_matches_named_constructors() {
	for size in [size160, size256, size384, size512]! {
		mut named := plain_digest_with_size(size)!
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
	key := decode_hex(key64)
	for size in [size160, size256, size384, size512] {
		mut generic := new_digest(u8(size), key)!
		generic.write(abc)!
		assert generic.checksum() == pmac_with_size(abc, key, size), 'digest size ${size}'
	}
}

fn test_new_digest_accepts_every_size_1_to_64() {
	for size in 1 .. size512 + 1 {
		mut d := new_digest(u8(size), empty_bytes)!
		d.write(abc_bytes)!
		assert d.checksum().len == size, 'digest size ${size}'
	}
	mut one := new_digest(1, empty_bytes)!
	one.write(abc_bytes)!
	assert one.checksum() == [u8(0x6b)]

	mut two := new_digest(2, empty_bytes)!
	two.write(abc_bytes)!
	assert two.checksum() == [u8(0xae), 0x1e]
}

fn test_new_digest_rejects_out_of_range_hash_size() {
	if _ := new_digest(0, []u8{}) {
		assert false, 'hash size 0 was accepted'
	} else {
		assert err.msg() == 'Hash size 0 must be between 1 and 64'
	}

	new_digest(65, []u8{}) or {
		assert err.msg() == 'Hash size 65 must be between 1 and 64'
		return
	}
	assert false, 'hash size 65 was accepted'
}

fn test_new_digest_rejects_oversized_key() {
	new_digest(size512, []u8{len: 65}) or {
		assert err.msg() == 'Key size 65 must be between 0 and 64'
		return
	}
	assert false, 'a 65 byte key was accepted'
}

fn test_empty_key_is_the_same_as_no_key() {
	for v in unkeyed_vectors {
		data := decode_hex(v.input)
		want := sum_with_size(data, size512)
		keyed := pmac512(data, empty_bytes)
		assert keyed == want, 'input ${v.input}'

		mut d := new_pmac512(empty_bytes)!
		d.write(data)!
		assert d.checksum() == want, 'input ${v.input}'
	}
}

fn test_streaming_writes_match_one_shot() {
	mut repeated := new512()!
	for _ in 0 .. 3 {
		repeated.write(abc_bytes)!
	}
	joined := 'abcabcabc'
	// The one-shot hash reads the concatenated fixture without modifying it.
	joined_bytes := unsafe { joined.str.vbytes(joined.len) }
	assert repeated.checksum() == sum512(joined_bytes)

	mut byte_at_a_time := new512()!
	for i in 0 .. abc_bytes.len {
		byte_at_a_time.write(abc_bytes[i..i + 1])!
	}
	assert byte_at_a_time.checksum() == sum512(abc_bytes)

	// Across a block boundary, in irregular chunks.
	big := pattern(200)
	mut chunked := new512()!
	for start := 0; start < big.len; start += 37 {
		end := if start + 37 < big.len { start + 37 } else { big.len }
		chunked.write(big[start..end])!
	}
	assert chunked.checksum() == sum512(big)

	// A zero length write is a no-op, not an extra empty block.
	mut nothing := new512()!
	nothing.write(empty_bytes)!
	assert nothing.checksum() == sum512(empty_bytes)
}

fn test_keyed_block_boundary() {
	// A full length key fills one block on its own, so this also covers the
	// path where the input buffer is already full when more data arrives.
	key := decode_hex(key64)
	mut d := new_pmac512(key)!
	d.write(pattern(128))!
	got := d.checksum()
	assert got == decode_hex('72065ee4dd91c2d8509fa1fc28a37c7fc9fa7d5b3f8ad3d0d7a25626b57b1b44788d4caf806290425f9890a3a2a35a905ab4b37acfd0da6e4517b2525c9651e4')
	assert got == pmac512(pattern(128), key)
}

fn test_keyed_digest_pads_the_key_to_one_block() {
	mut d := new_pmac512([u8(1), 2, 3])!
	s := d.str()
	// A short key occupies the start of a full 128 byte block, zero padded.
	assert s.contains('input_buffer.len: 128')
	assert s.contains('input_buffer: [1, 2, 3, 0, 0, 0,')
	assert s.contains('hash_size: 64')

	mut full := new_pmac512(decode_hex(key64))!
	assert full.str().contains('input_buffer.len: 128')
}

fn test_digest_str() {
	fresh := new512()!
	s := fresh.str()
	assert s.starts_with('&blake2b.Digest{')
	assert s.ends_with('}')
	assert s.contains('hash_size: 64')
	assert s.contains('input_buffer: []')
	assert s.contains('input_buffer.len: 0')
	assert s.contains('t: 0')
	// h[0] is IV[0] with the parameter block XORed in: 0x01010000 ^ digest_length.
	assert s.contains('h: [0x6a09e667f2bdc948,')

	mut written := new512()!
	written.write('abc'.bytes())!
	w := written.str()
	assert w.contains('input_buffer: [97, 98, 99]')
	assert w.contains('input_buffer.len: 3')
	// t only advances when a block is flushed, so 3 buffered bytes still read 0.
	assert w.contains('t: 0')
}

fn test_truncated_digests_are_not_prefixes() {
	// The digest length is part of the BLAKE2b parameter block, so a shorter
	// digest is a different hash, not a truncation of the longer one.
	abc := 'abc'.bytes()
	full := sum512(abc)
	assert sum384(abc) != full[..size384]
	assert sum256(abc) != full[..size256]
	assert sum160(abc) != full[..size160]
}

fn test_checksum_is_idempotent_and_keeps_streaming() {
	mut d := new512()!
	d.write('abc'.bytes())!
	first := d.checksum()
	assert first == sum512('abc'.bytes())
	assert d.checksum() == first
	d.write('def'.bytes())!
	assert d.checksum() == sum512('abcdef'.bytes())
}

fn test_checksum_is_repeatable_and_allows_more_writes() {
	for size in [0, 1, 127, 128, 129, 256] {
		input := []u8{len: size, init: u8(index)}
		mut digest := new512()!
		digest.write(input)!
		expected := sum512(input)
		assert digest.checksum() == expected
		assert digest.checksum() == expected
		digest.write('extra'.bytes())!
		mut combined := input.clone()
		combined << 'extra'.bytes()
		assert digest.checksum() == sum512(combined)
	}
}

fn test_keyed_checksum_is_repeatable() {
	mut digest := new_pmac256('secret'.bytes())!
	digest.write('message'.bytes())!
	first := digest.checksum()
	assert first.len == 32
	assert digest.checksum() == first
}
