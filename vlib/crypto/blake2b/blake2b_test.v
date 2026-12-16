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

// Exercise the 160/256/384-bit constructors and one-shot hashes, every keyed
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

struct TestVector {
	length int // message length in bytes
	keyed  bool
	output string
}

const vectors = [
	TestVector{
		length: 0
		keyed:  false
		output: '786a02f742015903c6c6fd852552d272912f4740e15847618a86e217f71f5419d25e1031afee585313896444934eb04b903a685b1448b755d56f701afe9be2ce'
	},
	TestVector{
		length: 1
		keyed:  false
		output: '2fa3f686df876995167e7c2e5d74c4c7b6e48f8068fe0e44208344d480f7904c36963e44115fe3eb2a3ac8694c28bcb4f5a0f3276f2e79487d8219057a506e4b'
	},
	TestVector{
		length: 2
		keyed:  false
		output: '1c08798dc641aba9dee435e22519a4729a09b2bfe0ff00ef2dcd8ed6f8a07d15eaf4aee52bbf18ab5608a6190f70b90486c8a7d4873710b1115d3debbb4327b5'
	},
	TestVector{
		length: 3
		keyed:  false
		output: '40a374727302d9a4769c17b5f409ff32f58aa24ff122d7603e4fda1509e919d4107a52c57570a6d94e50967aea573b11f86f473f537565c66f7039830a85d186'
	},
	TestVector{
		length: 4
		keyed:  false
		output: '77ddf4b14425eb3d053c1e84e3469d92c4cd910ed20f92035e0c99d8a7a86cecaf69f9663c20a7aa230bc82f60d22fb4a00b09d3eb8fc65ef547fe63c8d3ddce'
	},
	TestVector{
		length: 5
		keyed:  false
		output: 'cbaa0ba7d482b1f301109ae41051991a3289bc1198005af226c5e4f103b66579f461361044c8ba3439ff12c515fb29c52161b7eb9c2837b76a5dc33f7cb2e2e8'
	},
	TestVector{
		length: 6
		keyed:  false
		output: 'f95d45cf69af5c2023bdb505821e62e85d7caedf7beda12c0248775b0c88205eeb35af3a90816f6608ce7dd44ec28db1140614e1ddebf3aa9cd1843e0fad2c36'
	},
	TestVector{
		length: 7
		keyed:  false
		output: '8f945ba700f2530e5c2a7df7d5dce0f83f9efc78c073fe71ae1f88204a4fd1cf70a073f5d1f942ed623aa16e90a871246c90c45b621b3401a5ddbd9df6264165'
	},
	TestVector{
		length: 8
		keyed:  false
		output: 'e998e0dc03ec30eb99bb6bfaaf6618acc620320d7220b3af2b23d112d8e9cb1262f3c0d60d183b1ee7f096d12dae42c958418600214d04f5ed6f5e718be35566'
	},
	TestVector{
		length: 9
		keyed:  false
		output: '6a9a090c61b3410aede7ec9138146ceb2c69662f460c3da53c6515c1eb31f41ca3d280e567882f95cf664a94147d78f42cfc714a40d22ef19470e053493508a2'
	},
	TestVector{
		length: 10
		keyed:  false
		output: '29102511d749db3cc9b4e335fa1f5e8faca8421d558f6a3f3321d50d044a248ba595cfc3efd3d2adc97334da732413f5cbf4751c362ba1d53862ac1e8dabeee8'
	},
	TestVector{
		length: 11
		keyed:  false
		output: 'c97a4779d47e6f77729b5917d0138abb35980ab641bd73a8859eb1ac98c05362ed7d608f2e9587d6ba9e271d343125d40d933a8ed04ec1fe75ec407c7a53c34e'
	},
	TestVector{
		length: 12
		keyed:  false
		output: '10f0dc91b9f845fb95fad6860e6ce1adfa002c7fc327116d44d047cd7d5870d772bb12b5fac00e02b08ac2a0174d0446c36ab35f14ca31894cd61c78c849b48a'
	},
	TestVector{
		length: 13
		keyed:  false
		output: 'dea9101cac62b8f6a3c650f90eea5bfae2653a4eafd63a6d1f0f132db9e4f2b1b662432ec85b17bcac41e775637881f6aab38dd66dcbd080f0990a7a6e9854fe'
	},
	TestVector{
		length: 14
		keyed:  false
		output: '441ffaa08cd79dff4afc9b9e5b5620eec086730c25f661b1d6fbfbd1cec3148dd72258c65641f2fca5eb155fadbcabb13c6e21dc11faf72c2a281b7d56145f19'
	},
	TestVector{
		length: 15
		keyed:  false
		output: '444b240fe3ed86d0e2ef4ce7d851edde22155582aa0914797b726cd058b6f45932e0e129516876527b1dd88fc66d7119f4ab3bed93a61a0e2d2d2aeac336d958'
	},
	TestVector{
		length: 16
		keyed:  false
		output: 'bfbabbef45554ccfa0dc83752a19cc35d5920956b301d558d772282bc867009168e9e98606bb5ba73a385de5749228c925a85019b71f72fe29b3cd37ca52efe6'
	},
	TestVector{
		length: 17
		keyed:  false
		output: '9c4d0c3e1cdbbf485bec86f41cec7c98373f0e09f392849aaa229ebfbf397b22085529cb7ef39f9c7c2222a514182b1effaa178cc3687b1b2b6cbcb6fdeb96f8'
	},
	TestVector{
		length: 18
		keyed:  false
		output: '477176b3bfcbadd7657c23c24625e4d0d674d1868f006006398af97aa41877c8e70d3d14c3bbc9bbcdcea801bd0e1599af1f3eec67405170f4e26c964a57a8b7'
	},
	TestVector{
		length: 19
		keyed:  false
		output: 'a78c490eda3173bb3f10dee52f110fb1c08e0302230b85ddd7c11257d92de148785ef00c039c0bb8eb9808a35b2d8c080f572859714c9d4069c5bcaf090e898e'
	},
	TestVector{
		length: 20
		keyed:  false
		output: '58d023397beb5b4145cb2255b07d74290b36d9fd1e594afbd8eea47c205b2efbfe6f46190faf95af504ab072e36f6c85d767a321bfd7f22687a4abbf494a689c'
	},
	TestVector{
		length: 21
		keyed:  false
		output: '4001ec74d5a46fd29c2c3cdbe5d1b9f20e51a941be98d2a4e1e2fbf866a672121db6f81a514cfd10e7358d571bdba48e4ce708b9d124894bc0b5ed554935f73a'
	},
	TestVector{
		length: 22
		keyed:  false
		output: 'ccd1b22dab6511225d2401ea2d8625d206a12473cc732b615e5640cefff0a4adf971b0e827a619e0a80f5db9ccd0962329010d07e34a2064e731c520817b2183'
	},
	TestVector{
		length: 23
		keyed:  false
		output: 'b4a0a9e3574edb9e1e72aa31e39cc5f30dbf943f8cabc408449654a39131e66d718a18819143e3ea96b4a1895988a1c0056cf2b6e04f9ac19d657383c2910c44'
	},
	TestVector{
		length: 24
		keyed:  false
		output: '447becab16630608d39f4f058b16f7af95b85a76aa0fa7cea2b80755fb76e9c804f2ca78f02643c915fbf2fce5e19de86000de03b18861815a83126071f8a37b'
	},
	TestVector{
		length: 25
		keyed:  false
		output: '54e6dab9977380a5665822db93374eda528d9beb626f9b94027071cb26675e112b4a7fec941ee60a81e4d2ea3ff7bc52cfc45dfbfe735a1c646b2cf6d6a49b62'
	},
	TestVector{
		length: 26
		keyed:  false
		output: '3ea62625949e3646704d7e3c906f82f6c028f540f5f72a794b0c57bf97b7649bfeb90b01d3ca3e829de21b3826e6f87014d3c77350cb5a15ff5d468a81bec160'
	},
	TestVector{
		length: 27
		keyed:  false
		output: '213cfe145c54a33691569980e5938c8883a46d84d149c8ff1a67cd287b4d49c6da69d3a035443db085983d0efe63706bd5b6f15a7da459e8d50a19093db55e80'
	},
	TestVector{
		length: 28
		keyed:  false
		output: '5716c4a38f38db104e494a0a27cbe89a26a6bb6f499ec01c8c01aa7cb88497e75148cd6eee12a7168b6f78ab74e4be749251a1a74c38c86d6129177e2889e0b6'
	},
	TestVector{
		length: 29
		keyed:  false
		output: '030460a98bdf9ff17cd96404f28fc304f2b7c04eaade53677fd28f788ca22186b8bc80dd21d17f8549c711aff0e514e19d4e15f5990252a03e082f28dc2052f6'
	},
	TestVector{
		length: 30
		keyed:  false
		output: '19e7f1ccee88a10672333e390cf22013a8c734c6cb9eab41f17c3c8032a2e4aca0569ea36f0860c7a1af28fa476840d66011168859334a9e4ef9cc2e61a0e29e'
	},
	TestVector{
		length: 31
		keyed:  false
		output: '29f8b8c78c80f2fcb4bdf7825ed90a70d625ff785d262677e250c04f3720c888d03f8045e4edf3f5285bd39d928a10a7d0a5df00b8484ac2868142a1e8bea351'
	},
	TestVector{
		length: 32
		keyed:  false
		output: '5c52920a7263e39d57920ca0cb752ac6d79a04fef8a7a216a1ecb7115ce06d89fd7d735bd6f4272555dba22c2d1c96e6352322c62c5630fde0f4777a76c3de2c'
	},
	TestVector{
		length: 33
		keyed:  false
		output: '83b098f262251bf660064a9d3511ce7687a09e6dfbb878299c30e93dfb43a9314db9a600337db26ebeedaf2256a96dabe9b29e7573ad11c3523d874dde5be7ed'
	},
	TestVector{
		length: 34
		keyed:  false
		output: '9447d98aa5c9331352f43d3e56d0a9a9f9581865998e2885cc56dd0a0bd5a7b50595bd10f7529bcd31f37dc16a1465d594079667da2a3fcb70401498837cedeb'
	},
	TestVector{
		length: 35
		keyed:  false
		output: '867732f2feeb23893097561ac710a4bff453be9cfbedba8ba324f9d312a82d732e1b83b829fdcd177b882ca0c1bf544b223be529924a246a63cf059bfdc50a1b'
	},
	TestVector{
		length: 36
		keyed:  false
		output: 'f15ab26d4cdfcf56e196bb6ba170a8fccc414de9285afd98a3d3cf2fb88fcbc0f19832ac433a5b2cc2392a4ce34332987d8d2c2bef6c3466138db0c6e42fa47b'
	},
	TestVector{
		length: 37
		keyed:  false
		output: '2813516d68ed4a08b39d648aa6aacd81e9d655ecd5f0c13556c60fdf0d333ea38464b36c02baccd746e9575e96c63014f074ae34a0a25b320f0fbedd6acf7665'
	},
	TestVector{
		length: 38
		keyed:  false
		output: 'd3259afca8a48962fa892e145acf547f26923ae8d4924c8a531581526b04b44c7af83c643ef5a0bc282d36f3fb04c84e28b351f40c74b69dc7840bc717b6f15f'
	},
	TestVector{
		length: 39
		keyed:  false
		output: 'f14b061ae359fa31b989e30332bfe8de8cc8cdb568e14be214a2223b84caab7419549ecfcc96ce2acec119485d87d157d3a8734fc426597d64f36570ceaf224d'
	},
	TestVector{
		length: 40
		keyed:  false
		output: '55e70b01d1fbf8b23b57fb62e26c2ce54f13f8fa2464e6eb98d16a6117026d8b90819012496d4071ebe2e59557ece3519a7aa45802f9615374877332b73490b3'
	},
	TestVector{
		length: 41
		keyed:  false
		output: '25261eb296971d6e4a71b2928e64839c67d422872bf9f3c31993615222de9f8f0b2c4be8548559b4b354e736416e3218d4e8a1e219a4a6d43e1a9a521d0e75fc'
	},
	TestVector{
		length: 42
		keyed:  false
		output: '08307f347c41294e34bb54cb42b1522d22f824f7b6e5db50fda096798e181a8f026fa27b4ae45d52a62caf9d5198e24a4913c6671775b2d723c1239bfbf016d7'
	},
	TestVector{
		length: 43
		keyed:  false
		output: '1e5c62e7e9bfa1b118747a2de08b3ca10112af96a46e4b22c3fc06f9bfee4eb5c49e057a4a4886234324572576bb9b5ecfde0d99b0de4f98ec16e4d1b85fa947'
	},
	TestVector{
		length: 44
		keyed:  false
		output: 'c74a77395fb8bc126447454838e561e962853dc7eb49a1e3cb67c3d0851f3e39517be8c350ac910903d49cd2bfdf545c99316d0346170b739f0add5d533c2cfc'
	},
	TestVector{
		length: 45
		keyed:  false
		output: '0dd57b423cc01eb2861391eb886a0d17079b933fc76eb3fc08a19f8a74952cb68f6bcdc644f77370966e4d13e80560bcf082ef0479d48fbbab4df03b53a4e178'
	},
	TestVector{
		length: 46
		keyed:  false
		output: '4d8dc3923edccdfce70072398b8a3da5c31fcb3ee3b645c85f717cbaeb4b673a19394425a585bfb464d92f1597d0b754d163f97ced343b25db5a70ef48ebb34f'
	},
	TestVector{
		length: 47
		keyed:  false
		output: 'f0a50553e4dfb0c4e3e3d3ba82034857e3b1e50918f5b8a7d698e10d242b0fb544af6c92d0c3aaf9932220416117b4e78ecb8a8f430e13b82a5915290a5819c5'
	},
	TestVector{
		length: 48
		keyed:  false
		output: 'b15543f3f736086627cc5365e7e8988c2ef155c0fd4f428961b00d1526f04d6d6a658b4b8ed32c5d8621e7f4f8e8a933d9ecc9dd1b8333cbe28cfc37d9719e1c'
	},
	TestVector{
		length: 49
		keyed:  false
		output: '7b4fa158e415fef023247264cbbe15d16d91a44424a8db707eb1e2033c30e9e1e7c8c0864595d2cb8c580eb47e9d16abbd7e44e824f7cedb7def57130e52cfe9'
	},
	TestVector{
		length: 50
		keyed:  false
		output: '60424ff23234c34dc9687ad502869372cc31a59380186bc2361c835d972f49666eb1ac69629de646f03f9b4db9e2ace093fbfdf8f20ab5f98541978be8ef549f'
	},
	TestVector{
		length: 51
		keyed:  false
		output: '7406018ce704d84f5eb9c79fea97da345699468a350ee0b2d0f3a4bf2070304ea862d72a51c57d3064947286f531e0eaf7563702262e6c724abf5ed8c8398d17'
	},
	TestVector{
		length: 52
		keyed:  false
		output: '14ef5c6d647b3bd1e6e32006c231199810de5c4dc88e70240273b0ea18e651a3eb4f5ca3114b8a56716969c7cda27e0c8db832ad5e89a2dc6cb0adbe7d93abd1'
	},
	TestVector{
		length: 53
		keyed:  false
		output: '38cf6c24e3e08bcf1f6cf3d1b1f65b905239a3118033249e448113ec632ea6dc346feeb2571c38bd9a7398b2221280328002b23e1a45adaffe66d93f6564eaa2'
	},
	TestVector{
		length: 54
		keyed:  false
		output: '6cd7208a4bc7e7e56201bbba02a0f489cd384abe40afd4222f158b3d986ee72a54c50fb64fd4ed2530eda2c8af2928a0da6d4f830ae1c9db469dfd970f12a56f'
	},
	TestVector{
		length: 55
		keyed:  false
		output: '659858f0b5c9edab5b94fd732f6e6b17c51cc096104f09beb3afc3aa467c2ecf885c4c6541effa9023d3b5738ae5a14d867e15db06fe1f9d1127b77e1aabb516'
	},
	TestVector{
		length: 56
		keyed:  false
		output: '26cca0126f5d1a813c62e5c71001c046f9c92095704550be5873a495a999ad010a4f79491f24f286500adce1a137bc2084e4949f5b7294cefe51ecaff8e95cba'
	},
	TestVector{
		length: 57
		keyed:  false
		output: '4147c1f55172788c5567c561feef876f621fff1ce87786b8467637e70dfbcd0dbdb6415cb600954ab9c04c0e457e625b407222c0fe1ae21b2143688ada94dc58'
	},
	TestVector{
		length: 58
		keyed:  false
		output: '5b1bf154c62a8af6e93d35f18f7f90abb16a6ef0e8d1aecd118bf70167bab2af08935c6fdc0663ce74482d17a8e54b546d1c296631c65f3b522a515839d43d71'
	},
	TestVector{
		length: 59
		keyed:  false
		output: '9f600419a4e8f4fb834c24b0f7fc13bf4e279d98e8a3c765ee934917403e3a66097182ea21453cb63ebbe8b73a9c2167596446438c57627f330badd4f569f7d6'
	},
	TestVector{
		length: 60
		keyed:  false
		output: '457ef6466a8924fd8011a34471a5a1ac8ccd9bd0d07a97414ac943021ce4b9e4b9c8db0a28f016ed43b1542481990022147b313e194671131e708dd43a3ed7dc'
	},
	TestVector{
		length: 61
		keyed:  false
		output: '9997b2194d9af6dfcb9143f41c0ed83d3a3f4388361103d38c2a49b280a581212715fd908d41c651f5c715ca38c0ce2830a37e00e508ced1bcdc320e5e4d1e2e'
	},
	TestVector{
		length: 62
		keyed:  false
		output: '5c6bbf16baa180f986bd40a1287ed4c549770e7284858fc47bc21ab95ebbf3374b4ee3fd9f2af60f3395221b2acc76f2d34c132954049f8a3a996f1e32ec84e5'
	},
	TestVector{
		length: 63
		keyed:  false
		output: 'd10bf9a15b1c9fc8d41f89bb140bf0be08d2f3666176d13baac4d381358ad074c9d4748c300520eb026daeaea7c5b158892fde4e8ec17dc998dcd507df26eb63'
	},
	TestVector{
		length: 64
		keyed:  false
		output: '2fc6e69fa26a89a5ed269092cb9b2a449a4409a7a44011eecad13d7c4b0456602d402fa5844f1a7a758136ce3d5d8d0e8b86921ffff4f692dd95bdc8e5ff0052'
	},
	TestVector{
		length: 65
		keyed:  false
		output: 'fcbe8be7dcb49a32dbdf239459e26308b84dff1ea480df8d104eeff34b46fae98627b450c2267d48c0946a697c5b59531452ac0484f1c84e3a33d0c339bb2e28'
	},
	TestVector{
		length: 66
		keyed:  false
		output: 'a19093a6e3bcf5952f850f2030f69b9606f147f90b8baee3362da71d9f35b44ef9d8f0a7712ba1877fddcd2d8ea8f1e5a773d0b745d4725605983a2de901f803'
	},
	TestVector{
		length: 67
		keyed:  false
		output: '3c2006423f73e268fa59d2920377eb29a4f9a8b462be15983ee3b85ae8a78e992633581a9099893b63db30241c34f643027dc878279af5850d7e2d4a2653073a'
	},
	TestVector{
		length: 68
		keyed:  false
		output: 'd0f2f2e3787653f77cce2fa24835785bbd0c433fc779465a115149905a9dd1cb827a628506d457fcf124a0c2aef9ce2d2a0a0f63545570d8667ff9e2eba07334'
	},
	TestVector{
		length: 69
		keyed:  false
		output: '78a9fc048e25c6dcb5de45667de8ffdd3a93711141d594e9fa62a959475da6075ea8f0916e84e45ad911b75467077ee52d2c9aebf4d58f20ce4a3a00458b05d4'
	},
	TestVector{
		length: 70
		keyed:  false
		output: '45813f441769ab6ed37d349ff6e72267d76ae6bb3e3c612ec05c6e02a12af5a37c918b52bf74267c3f6a3f183a8064ff84c07b193d08066789a01accdb6f9340'
	},
	TestVector{
		length: 71
		keyed:  false
		output: '956da1c68d83a7b881e01b9a966c3c0bf27f68606a8b71d457bd016d4c41dd8a380c709a296cb4c6544792920fd788835771a07d4a16fb52ed48050331dc4c8b'
	},
	TestVector{
		length: 72
		keyed:  false
		output: 'df186c2dc09caa48e14e942f75de5ac1b7a21e4f9f072a5b371e09e07345b0740c76177b01278808fec025eded9822c122afd1c63e6f0ce2e32631041063145c'
	},
	TestVector{
		length: 73
		keyed:  false
		output: '87475640966a9fdcd6d3a3b5a2cca5c08f0d882b10243c0ec1bf3c6b1c37f2cd3212f19a057864477d5eaf8faed73f2937c768a0af415e84bbce6bd7de23b660'
	},
	TestVector{
		length: 74
		keyed:  false
		output: 'c3b573bbe10949a0fbd4ff884c446f2229b76902f9dfdbb8a0353da5c83ca14e8151bbaac82fd1576a009adc6f1935cf26edd4f1fb8da483e6c5cd9d8923adc3'
	},
	TestVector{
		length: 75
		keyed:  false
		output: 'b09d8d0bba8a7286e43568f7907550e42036d674e3c8fc34d8ca46f771d6466b70fb605875f6a863c877d12f07063fdc2e90ccd459b1910dcd52d8f10b2b0a15'
	},
	TestVector{
		length: 76
		keyed:  false
		output: 'af3a22bf75b21abfb0acd54422ba1b7300a952eff02ebeb65b5c234471a98df32f4f9643ce1904108a168767924280bd76c83f8c82d9a79d9259b195362a2a04'
	},
	TestVector{
		length: 77
		keyed:  false
		output: 'bf4ff2221b7e6957a724cd964aa3d5d0d9941f540413752f4699d8101b3e537508bf09f8508b317736ffd265f2847aa7d84bd2d97569c49d632aed9945e5fa5e'
	},
	TestVector{
		length: 78
		keyed:  false
		output: '9c6b6b78199b1bdacb4300e31479fa622a6b5bc80d4678a6078f88a8268cd7206a2799e8d4621a464ef6b43dd8adffe97caf221b22b6b8778b149a822aefbb09'
	},
	TestVector{
		length: 79
		keyed:  false
		output: '890656f09c99d280b5ecb381f56427b813751bc652c7828078b23a4af83b4e3a61fdbac61f89bee84ea6bee760c047f25c6b0a201c69a38fd6fd971af18588bb'
	},
	TestVector{
		length: 80
		keyed:  false
		output: '31a046f7882ffe6f83ce472e9a0701832ec7b3f76fbcfd1df60fe3ea48fde1651254247c3fd95e100f9172731e17fd5297c11f4bb328363ca361624a81af797c'
	},
	TestVector{
		length: 81
		keyed:  false
		output: '27a60b2d00e7a671d47d0aec2a686a0ac04b52f40ab6629028eb7d13f4baa99ac0fe46ee6c814944f2f4b4d20e9378e4847ea44c13178091e277b87ea7a55711'
	},
	TestVector{
		length: 82
		keyed:  false
		output: '8b5ccef194162c1f19d68f91e0b0928f289ec5283720840c2f73d253111238dcfe94af2b59c2c1ca2591901a7bc060e7459b6c47df0f71701a35cc0aa831b5b6'
	},
	TestVector{
		length: 83
		keyed:  false
		output: '57ab6c4b2229aeb3b70476d803cd63812f107ce6da17fed9b17875e8f86c724f49e024cbf3a1b8b119c50357652b81879d2ade2d588b9e4f7cedba0e4644c9ee'
	},
	TestVector{
		length: 84
		keyed:  false
		output: '0190a8dac320a739f322e15731aa140ddaf5bed294d5c82e54fef29f214e18aafaa84f8be99af62950266b8f901f15dd4c5d35516fc35b4cab2e96e4695bbe1c'
	},
	TestVector{
		length: 85
		keyed:  false
		output: 'd14d7c4c415eeb0e10b159224bea127ebd84f9591c702a330f5bb7bb7aa44ea39de6ed01f18da7adf40cfb97c5d152c27528824b21e239526af8f36b214e0cfb'
	},
	TestVector{
		length: 86
		keyed:  false
		output: 'be28c4be706970488fac7d29c3bd5c4e986085c4c3332f1f3fd30973db614164ba2f31a78875ffdc150325c88327a9443ed04fdfe5be93876d1628560c764a80'
	},
	TestVector{
		length: 87
		keyed:  false
		output: '031da1069e3a2e9c3382e436ffd79df74b1ca6a8adb2deabe676ab45994cbc054f037d2f0eace858d32c14e2d1c8b46077308e3bdc2c1b53172ecf7a8c14e349'
	},
	TestVector{
		length: 88
		keyed:  false
		output: '4665cef8ba4db4d0acb118f2987f0bb09f8f86aa445aa3d5fc9a8b346864787489e8fcecc125d17e9b56e12988eac5ecc7286883db0661b8ff05da2afff30fe4'
	},
	TestVector{
		length: 89
		keyed:  false
		output: '63b7032e5f930cc9939517f9e986816cfbec2be59b9568b13f2ead05bae7777cab620c6659404f7409e4199a3be5f7865aa7cbdf8c4253f7e8219b1bd5f46fea'
	},
	TestVector{
		length: 90
		keyed:  false
		output: '9f09bf093a2b0ff8c2634b49e37f1b2135b447aa9144c9787dbfd92129316c99e88aab8a21fdef2372d1189aec500f95775f1f92bfb45545e4259fb9b7b02d14'
	},
	TestVector{
		length: 91
		keyed:  false
		output: 'f9f8493c68088807df7f6a2693d64ea59f03e9e05a223e68524ca32195a4734b654fcea4d2734c866cf95c889fb10c49159be2f5043dc98bb55e02ef7bdcb082'
	},
	TestVector{
		length: 92
		keyed:  false
		output: '3c9a7359ab4febce07b20ac447b06a240b7fe1dae5439c49b60b5819f7812e4c172406c1aac316713cf0dded1038077258e2eff5b33913d9d95caeb4e6c6b970'
	},
	TestVector{
		length: 93
		keyed:  false
		output: 'ad6aab8084510e822cfce8625d62cf4de655f4763884c71e80bab9ac9d5318dba4a6033ed29084e65216c031606ca17615dcfe3ba11d26851ae0999ca6e232cf'
	},
	TestVector{
		length: 94
		keyed:  false
		output: '156e9e6261374c9dc884f36e70f0fe1ab9297997b836fa7d170a9c9ebf575b881e7bcea44d6c0248d35597907154828955be19135852f9228815eca024a8adfb'
	},
	TestVector{
		length: 95
		keyed:  false
		output: '4215407633f4cca9b6788be93e6aa3d963c7d6ce4b147247099f46a3acb500a30038cb3e788c3d29f132ad844e80e9e99251f6db96acd8a091cfc770af53847b'
	},
	TestVector{
		length: 96
		keyed:  false
		output: '1c077e279de6548523502b6df800ffdab5e2c3e9442eb838f58c295f3b147cef9d701c41c321283f00c71affa0619310399126295b78dd4d1a74572ef9ed5135'
	},
	TestVector{
		length: 97
		keyed:  false
		output: 'f07a555f49fe481cf4cd0a87b71b82e4a95064d06677fdd90a0eb598877ba1c83d4677b393c3a3b6661c421f5b12cb99d20376ba7275c2f3a8f5a9b7821720da'
	},
	TestVector{
		length: 98
		keyed:  false
		output: 'b5911b380d20c7b04323e4026b38e200f534259233b581e02c1e3e2d8438d6c66d5a4eb201d5a8b75072c4ec29106334da70bc79521b0ced2cfd533f5ff84f95'
	},
	TestVector{
		length: 99
		keyed:  false
		output: '01f070a09bae911296361f91aa0e8e0d09a7725478536d9d48c5fe1e5e7c3c5b9b9d6eb07796f6da57ae562a7d70e882e37adfde83f0c433c2cd363536bb22c8'
	},
	TestVector{
		length: 100
		keyed:  false
		output: '6f793eb4374a48b0775acaf9adcf8e45e54270c9475f004ad8d5973e2aca52747ff4ed04ae967275b9f9eb0e1ff75fb4f794fa8be9add7a41304868d103fab10'
	},
	TestVector{
		length: 101
		keyed:  false
		output: '965f20f139765fcc4ce4ba3794675863cac24db472cd2b799d035bce3dbea502da7b524865f6b811d8c5828d3a889646fe64a380da1aa7c7044e9f245dced128'
	},
	TestVector{
		length: 102
		keyed:  false
		output: 'ec295b5783601244c30e4641e3b45be222c4dce77a58700f53bc8ec52a941690b4d0b087fb6fcb3f39832b9de8f75ec20bd43079811749cdc907edb94157d180'
	},
	TestVector{
		length: 103
		keyed:  false
		output: '61c72f8ccc91dbb54ca6750bc489672de09faedb8fdd4f94ff2320909a303f5d5a98481c0bc1a625419fb4debfbf7f8a53bb07ec3d985e8ea11e72d559940780'
	},
	TestVector{
		length: 104
		keyed:  false
		output: 'afd8145b259eefc8d12620c3c5b03e1ed8fd2ccefe0365078c80fd42c1770e28b44948f27e65a1886690110db814397b68e43d80d1ba16dfa358e739c898cfa3'
	},
	TestVector{
		length: 105
		keyed:  false
		output: '552fc7893cf1ce933ada35c0da98844e41545e244c3157a1428d7b4c21f9cd7e4071aed77b7ca9f1c38fba32237412ef21a342742ec8324378f21e507fafdd88'
	},
	TestVector{
		length: 106
		keyed:  false
		output: '467a33fbadf5ebc52596ef86aaaefc6faba8ee651b1ce04de368a03a5a9040ef2835e00adb09abb3fbd2bce818a2413d0b0253b5bda4fc5b2f6f85f3fd5b55f2'
	},
	TestVector{
		length: 107
		keyed:  false
		output: '22eff8e6dd5236f5f57d94ede874d6c9428e8f5d566f17cd6d1848cd752fe13c655cb10fbaaff76872f2bf2da99e15dc624075e1ec2f58a3f64072121838569e'
	},
	TestVector{
		length: 108
		keyed:  false
		output: '9cec6bbf62c4bce4138abae1cbec8dad31950444e90321b1347196834c114b864af3f3cc3508f83751ffb4eda7c84d140734bb4263c3625c00f04f4c8068981b'
	},
	TestVector{
		length: 109
		keyed:  false
		output: 'a8b60fa4fc2442f6f1514ad7402626920cc7c2c9f72124b8cba8ee2cb7c4586f658a4410cffcc0ab88343955e094c6af0d20d0c714fb0a988f543f300f58d389'
	},
	TestVector{
		length: 110
		keyed:  false
		output: '8271cc45dfa5e4170e847e8630b952cf9c2aa777d06f26a7585b8381f188dacc7337391cfcc94b053dc4ec29cc17f077870428f1ac23fddda165ef5a3f155f39'
	},
	TestVector{
		length: 111
		keyed:  false
		output: 'bf23c0c25c8060e4f6995f1623a3bebecaa96e308680000a8aa3cd56bb1a6da099e10d9231b37f4519b2efd2c24de72f31a5f19535241b4a59fa3c03ceb790e7'
	},
	TestVector{
		length: 112
		keyed:  false
		output: '877fd652c05281009c0a5250e7a3a671f8b18c108817fe4a874de22da8e45db11958a600c5f62e67d36cbf84474cf244a9c2b03a9fb9dc711cd1a2cab6f3fae0'
	},
	TestVector{
		length: 113
		keyed:  false
		output: '29df4d87ea444baf5bcdf5f4e41579e28a67de84149f06c03f110ea84f572a9f676addd04c4878f49c5c00accda441b1a387caceb2e993bb7a10cd8c2d6717e1'
	},
	TestVector{
		length: 114
		keyed:  false
		output: '710dacb166844639cd7b637c274209424e2449dc35d790bbfa4f76177054a36b3b76fac0ca6e61df1e687000678ac0746df75d0a3954897681fd393a155a1bb4'
	},
	TestVector{
		length: 115
		keyed:  false
		output: 'c1d5f93b8dea1f2571babccbc01764541a0cda87e444d673c50966ca559c33354b3acb26e5d5781ffb28847a4b4754d77008c62a835835f500dea7c3b58bdae2'
	},
	TestVector{
		length: 116
		keyed:  false
		output: 'a41e41271cdab8af4d72b104bfb2ad041ac4df14677da671d85640c4b187f50c2b66513c4619fbd5d5dc4fe65dd37b9042e9848dda556a504caa2b1c6afe4730'
	},
	TestVector{
		length: 117
		keyed:  false
		output: 'e7bcbacdc379c43d81ebadcb37781552fc1d753e8cf310d968392d06c91f1d64cc9e90ce1d22c32d277fc6cda433a4d442c762e9eacf2c259f32d64cf9da3a22'
	},
	TestVector{
		length: 118
		keyed:  false
		output: '51755b4ac5456b13218a19c5b9242f57c4a981e4d4ecdce09a3193362b808a579345d4881c2607a56534dd7f21956aff72c2f4173a6e7b6cc2212ba0e3daee1f'
	},
	TestVector{
		length: 119
		keyed:  false
		output: 'dcc2c4beb9c1f2607b786c20c631972347034c1cc02fcc7d02ff01099cfe1c6989840ac213923629113aa8bad713ccf0fe4ce13264fb32b8b0fe372da382544a'
	},
	TestVector{
		length: 120
		keyed:  false
		output: '3d55176acea4a7e3a65ffa9fb10a7a1767199cf077cee9f71532d67cd7c73c9f93cfc37ccdcc1fdef50aad46a504a650d298d597a3a9fa95c6c40cb71fa5e725'
	},
	TestVector{
		length: 121
		keyed:  false
		output: 'd07713c005de96dd21d2eb8bbeca66746ea51a31ae922a3e74864889540a48db27d7e4c90311638b224bf0201b501891754848113c266108d0adb13db71909c7'
	},
	TestVector{
		length: 122
		keyed:  false
		output: '58983c21433d950caa23e4bc18543b8e601c204318532152daf5e159a0cd1480183d29285c05f129cb0cc3164687928086ffe380158df1d394c6ac0d4288bca8'
	},
	TestVector{
		length: 123
		keyed:  false
		output: '8100a8dc528d2b682ab4250801ba33f02a3e94c54dac0ae1482aa21f51ef3a82f3807e6facb0aeb05947bf7aa2adcb034356f90fa4560ede02201a37e411ec1a'
	},
	TestVector{
		length: 124
		keyed:  false
		output: '07025f1bb6c784f3fe49de5c14b936a5acacacaab33f6ac4d0e00ab6a12483d6bec00b4fe67c7ca5cc508c2a53efb5bfa5398769d843ff0d9e8b14d36a01a77f'
	},
	TestVector{
		length: 125
		keyed:  false
		output: 'ba6aefd972b6186e027a76273a4a723321a3f580cfa894da5a9ce8e721c828552c64dacee3a7fd2d743b5c35ad0c8efa71f8ce99bf96334710e2c2346e8f3c52'
	},
	TestVector{
		length: 126
		keyed:  false
		output: 'e0721e02517aedfa4e7e9ba503e025fd46e714566dc889a84cbfe56a55dfbe2fc4938ac4120588335deac8ef3fa229adc9647f54ad2e3472234f9b34efc46543'
	},
	TestVector{
		length: 127
		keyed:  false
		output: 'b6292669ccd38d5f01caae96ba272c76a879a45743afa0725d83b9ebb26665b731f1848c52f11972b6644f554c064fa90780dbbbf3a89d4fc31f67df3e5857ef'
	},
	TestVector{
		length: 128
		keyed:  false
		output: '2319e3789c47e2daa5fe807f61bec2a1a6537fa03f19ff32e87eecbfd64b7e0e8ccff439ac333b040f19b0c4ddd11a61e24ac1fe0f10a039806c5dcc0da3d115'
	},
	TestVector{
		length: 129
		keyed:  false
		output: 'f59711d44a031d5f97a9413c065d1e614c417ede998590325f49bad2fd444d3e4418be19aec4e11449ac1a57207898bc57d76a1bcf3566292c20c683a5c4648f'
	},
	TestVector{
		length: 130
		keyed:  false
		output: 'df0a9d0c212843a6a934e3902b2dd30d17fba5f969d2030b12a546d8a6a45e80cf5635f071f0452e9c919275da99bed51eb1173c1af0518726b75b0ec3bae2b5'
	},
	TestVector{
		length: 131
		keyed:  false
		output: 'a3eb6e6c7bf2fb8b28bfe8b15e15bb500f781ecc86f778c3a4e655fc5869bf2846a245d4e33b7b14436a17e63be79b36655c226a50ffbc7124207b0202342db5'
	},
	TestVector{
		length: 132
		keyed:  false
		output: '56d4cbcd070563426a017069425c2cd2ae540668287a5fb9dac432eb8ab1a353a30f2fe1f40d83333afe696a267795408a92fe7da07a0c1814cf77f36e105ee8'
	},
	TestVector{
		length: 133
		keyed:  false
		output: 'e59b9987d428b3eda37d80abdb16cd2b0aef674c2b1dda4432ea91ee6c935c684b48b4428a8cc740e579a30deff35a803013820dd23f14ae1d8413b5c8672aec'
	},
	TestVector{
		length: 134
		keyed:  false
		output: 'cd9fcc99f99d4cc16d031900b2a736e1508db4b586814e6345857f354a70ccecb1df3b50a19adaf43c278efa423ff4bb6c523ec7fd7859b97b168a7ebff8467c'
	},
	TestVector{
		length: 135
		keyed:  false
		output: '0602185d8c3a78738b99164b8bc6ffb21c7debebbf806372e0da44d121545597b9c662a255dc31542cf995ecbe6a50fb5e6e0ee4ef240fe557eded1188087e86'
	},
	TestVector{
		length: 136
		keyed:  false
		output: 'c08afa5b927bf08097afc5fff9ca4e7800125c1f52f2af3553fa2b89e1e3015c4f87d5e0a48956ad31450b083dad147ffb5ec03434a26830cf37d103ab50c5da'
	},
	TestVector{
		length: 137
		keyed:  false
		output: '36f1e1c11d6ef6bc3b536d505d544a871522c5c2a253067ec9933b6ec25464daf985525f5b9560a16d890259ac1bb5cc67c0c469cde133def000ea1d686f4f5d'
	},
	TestVector{
		length: 138
		keyed:  false
		output: 'bf2ab2e2470f5438c3b689e66e7686fffa0cb1e1798ad3a86ff99075bf6138e33d9c0ce59afb24ac67a02af34428191a9a0a6041c07471b7c3b1a752d6fc0b8b'
	},
	TestVector{
		length: 139
		keyed:  false
		output: 'd400601f9728ccc4c92342d9787d8d28ab323af375ca5624b4bb91d17271fbae862e413be73f1f68e615b8c5c391be0dbd9144746eb339ad541547ba9c468a17'
	},
	TestVector{
		length: 140
		keyed:  false
		output: '79fe2fe157eb85a038abb8ebbc647731d2c83f51b0ac6ee14aa284cb6a3549a4dcceb300740a825f52f5fb30b03b8c4d8b0f4aa67a63f4a94e3303c4eda4c02b'
	},
	TestVector{
		length: 141
		keyed:  false
		output: '75351313b52a8529298d8c186b1768666dcca8595317d7a4816eb88c062020c0c8efc554bb341b64688db5ccafc35f3c3cd09d6564b36d7b04a248e146980d4b'
	},
	TestVector{
		length: 142
		keyed:  false
		output: 'e3128b1d311d02179d7f25f97a5a8bee2cc8c86303644fcd664e157d1fef00f23e46f9a5e8e5c890ce565bb6abd4302ce06469d52a5bd53e1c5a54d04649dc03'
	},
	TestVector{
		length: 143
		keyed:  false
		output: 'c2382a72d2d3ace9d5933d00b60827ed380cda08d0ba5f6dd41e29ee6dbe8ecb9235f06be95d83b6816a2fb7a5ad47035e8a4b69a4884b99e4bece58cab25d44'
	},
	TestVector{
		length: 144
		keyed:  false
		output: '6b1c69460bbd50ac2ed6f32e6e887cfed407d47dcf0aaa60387fe320d780bd03eab6d7baeb2a07d10cd552a300341354ea9a5f03183a623f92a2d4d9f00926af'
	},
	TestVector{
		length: 145
		keyed:  false
		output: '6cda206c80cdc9c44ba990e0328c314f819b142d00630404c48c05dc76d1b00ce4d72fc6a48e1469ddef609412c364820854214b4869af090f00d3c1ba443e1b'
	},
	TestVector{
		length: 146
		keyed:  false
		output: '7ffc8c26fbd6a0f7a609e6e1939f6a9edf1b0b066641fb76c4f9602ed748d11602496b35355b1aa255850a509d2f8ee18c8f3e1d7dcbc37a136598f56a59ed17'
	},
	TestVector{
		length: 147
		keyed:  false
		output: '70de1f08dd4e09d5fc151f17fc991a23abfc05104290d50468882efaf582b6ec2f14f577c0d68c3ad06626916e3c86e6daab6c53e5163e82b6bd0ce49fc0d8df'
	},
	TestVector{
		length: 148
		keyed:  false
		output: '4f81935756ed35ee2058ee0c6a6110d6fac5cb6a4f46aa9411603f99965823b6da4838276c5c06bc7880e376d92758369ee7305bcec8d3cfd28ccabb7b4f0579'
	},
	TestVector{
		length: 149
		keyed:  false
		output: 'abcb61cb3683d18f27ad527908ed2d32a0426cb7bb4bf18061903a7dc42e7e76f982382304d18af8c80d91dd58dd47af76f8e2c36e28af2476b4bccf82e89fdf'
	},
	TestVector{
		length: 150
		keyed:  false
		output: '02d261ad56a526331b643dd2186de9a82e72a58223cd1e723686c53d869b83b94632b7b647ab2afc0d522e29da3a5615b741d82852e0df41b66007dbcba90543'
	},
	TestVector{
		length: 151
		keyed:  false
		output: 'c5832741fa30c5436823015383d297ff4c4a5d7276c3f902122066e04be5431b1a85faf73b918434f9300963d1dea9e8ac3924ef490226edeea5f743e410669f'
	},
	TestVector{
		length: 152
		keyed:  false
		output: 'cfaeab268cd075a5a6aed515023a032d54f2f2ff733ce0cbc78db51db4504d675923f82746d6594606ad5d67734b11a67cc6a468c2032e43ca1a94c6273a985e'
	},
	TestVector{
		length: 153
		keyed:  false
		output: '860850f92eb268272b67d133609bd64e34f61bf03f4c1738645c17fec818465d7ecd2be2907641130025fda79470ab731646e7f69440e8367ea76ac4cee8a1df'
	},
	TestVector{
		length: 154
		keyed:  false
		output: '84b154ed29bbedefa648286839046f4b5aa34430e2d67f7496e4c39f2c7ea78995f69e1292200016f16ac3b37700e6c7e7861afc396b64a59a1dbf47a55c4bbc'
	},
	TestVector{
		length: 155
		keyed:  false
		output: 'aeeec260a5d8eff5ccab8b95da435a63ed7a21ea7fc7559413fd617e33609f8c290e64bbacc528f6c080262288b0f0a3219be223c991bee92e72349593e67638'
	},
	TestVector{
		length: 156
		keyed:  false
		output: '8ad78a9f26601d127e8d2f2f976e63d19a054a17dcf59e0f013ab54a6887bbdffde7aaae117e0fbf3271016595b9d9c712c01b2c53e9655a382bc4522e616645'
	},
	TestVector{
		length: 157
		keyed:  false
		output: '8934159dade1ac74147dfa282c75954fcef443ef25f80dfe9fb6ea633b8545111d08b34ef43fff17026c7964f5deac6d2b3c29dacf2747f022df5967dfdc1a0a'
	},
	TestVector{
		length: 158
		keyed:  false
		output: 'cd36dd0b240614cf2fa2b9e959679dcdd72ec0cd58a43da3790a92f6cdeb9e1e795e478a0a47d371100d340c5cedcdbbc9e68b3f460818e5bdff7b4cda4c2744'
	},
	TestVector{
		length: 159
		keyed:  false
		output: '00df4e099b807137a85990f49d3a94315e5a5f7f7a6076b303e96b056fb93800111f479628e2f8db59aeb6ac70c3b61f51f9b46e80ffdeae25ebddb4af6cb4ee'
	},
	TestVector{
		length: 160
		keyed:  false
		output: '2b9c955e6caed4b7c9e246b86f9a1726e810c59d126cee66ed71bf015b83558a4b6d84d18dc3ff4620c2ffb722359fdef85ba0d4e2d22ecbe0ed784f99afe587'
	},
	TestVector{
		length: 161
		keyed:  false
		output: '181df0a261a2f7d29ea5a15772715105d450a4b6c236f699f462d60ca76487feedfc9f5eb92df838e8fb5dc3694e84c5e0f4a10b761f506762be052c745a6ee8'
	},
	TestVector{
		length: 162
		keyed:  false
		output: '21fb203458bf3a7e9a80439f9a902899cd5de0139dfd56f7110c9dec8437b26bda63de2f565926d85edb1d6c6825669743dd9992653d13979544d5dc8228bfaa'
	},
	TestVector{
		length: 163
		keyed:  false
		output: 'ef021f29c5ffb830e64b9aa9058dd660fd2fcb81c497a7e698bcfbf59de5ad4a86ff93c10a4b9d1ae5774725f9072dcde9e1f199bab91f8bff921864aa502eee'
	},
	TestVector{
		length: 164
		keyed:  false
		output: 'b3cfda40526b7f1d37569bdfcdf911e5a6efe6b2ec90a0454c47b2c046bf130fc3b352b34df4813d48d33ab8e269b69b075676cb6d00a8dcf9e1f967ec191b2c'
	},
	TestVector{
		length: 165
		keyed:  false
		output: 'b4c6c3b267071eefb9c8c72e0e2b941293641f8673cb70c1cc26ad1e73cf141755860ad19b34c2f34ed35bb52ec4507cc1fe59047743a5f0c6febde625e26091'
	},
	TestVector{
		length: 166
		keyed:  false
		output: '57a34f2bcca60d4b85103b830c9d7952a416be5263ae429c9e5e53fe8590a8f78ec65a51109ea85dcdf7b6223f9f2b340539fad81923dbf8edabf95129e4dff6'
	},
	TestVector{
		length: 167
		keyed:  false
		output: '9cf46662fcd61a232277b685663b8b5da832dfd9a3b8ccfeec993ec6ac415ad07e048adfe414df272770dba867da5c1224c6fd0aa0c2187d426ac647e9887361'
	},
	TestVector{
		length: 168
		keyed:  false
		output: '5ce1042ab4d542c2f9ee9d17262af8164098935bef173d0e18489b04841746cd2f2df866bd7da6e5ef9024c648023ec723ab9c62fd80285739d84f15d2ab515a'
	},
	TestVector{
		length: 169
		keyed:  false
		output: '8488396bd4a8729b7a473178f232dadf3f0f8e22678ba5a43e041e72da1e2cf82194c307207a54cb8156293339eaec693ff66bfcd5efc65e95e4ecaf54530abd'
	},
	TestVector{
		length: 170
		keyed:  false
		output: 'f598da901c3835bca560779037dfde9f0c51dc61c0b760fc1522d7b470ee63f5bdc6498476e86049ad86e4e21af2854a984cc905427d2f17f66b1f41c3da6f61'
	},
	TestVector{
		length: 171
		keyed:  false
		output: '5f93269798cf02132107337660a8d7a177354c0212eb93e555e7c37a08aef3d8dce01217011cd965c04dd2c105f2e2b6cae5e4e6bcaf09dfbee3e0a6a6357c37'
	},
	TestVector{
		length: 172
		keyed:  false
		output: '0ecf581d47bac9230986faabd70c2f5b80e91066f0ec55a842937882286d2ca007bb4e973b0b091d52167ff7c4009c7ab4ad38fff1dceacdb7be81ef4a452952'
	},
	TestVector{
		length: 173
		keyed:  false
		output: '5aeca8abe1528582b2a307b4009585498a3d467ca6101cb0c5126f9976056e9ffc123cc20c302b2a737f492c75d21f01512c90ca0541dfa56e950a321dcb28d8'
	},
	TestVector{
		length: 174
		keyed:  false
		output: '732fbf8f1cb2b8329263ede27858fe46f8d3354d376bcda0548e7ce1fa9dd11f85eb661fe950b543aa635ca4d3f04ede5b32d6b656e5ce1c44d35c4a6c56cff8'
	},
	TestVector{
		length: 175
		keyed:  false
		output: 'd5e938735d63788c80100aefd18648d18cf272f69f20ff24cfe2895c088ad08b0104da1672a4eb26fc52545cc7d7a01b266cf546c403c45bd129eb41bdd9200b'
	},
	TestVector{
		length: 176
		keyed:  false
		output: '65a245b49352ee297d91af8c8be00528ac6e046dd83ac7bd465a98816dd68f3e00e1ae8f895327a7e9a8c9326598379a29c9fc91ec0c6eef08f3e2b216c11008'
	},
	TestVector{
		length: 177
		keyed:  false
		output: 'c95654b63019130ab45dd0fb4941b98aeb3af2a123913eca2ce99b3e97410a7bf8661cc7fbaa2bc1cf2b13113b1ed40a0118b88e5fffc3542759ea007ed4c58d'
	},
	TestVector{
		length: 178
		keyed:  false
		output: '1eb262f38fa494431f017dad44c0dfb69324ac032f04b657fc91a88647bb74760f24e7c956514f0cf002990b182c1642b9b2426e96a61187e4e012f00e217d84'
	},
	TestVector{
		length: 179
		keyed:  false
		output: '3b955aeebfa5151ac1ab8e3f5cc1e3767084c842a575d36269836e97353d41622b731dddcd5f269550a3a5b87be1e90326340b6e0e62555815d9600597ac6ef9'
	},
	TestVector{
		length: 180
		keyed:  false
		output: '68289f6605473ba0e4f241baf7477a9885426a858f19ef2a18b0d40ef8e41282ed5526b519799e270f13881327918278755711071d8511fe963e3b5606aa3716'
	},
	TestVector{
		length: 181
		keyed:  false
		output: '80a33787542612c38f6bcd7cd86cab460227509b1cbad5ec408a91413d51155a0476dadbf3a2518e4a6e77cc346622e347a469bf8baa5f04eb2d98705355d063'
	},
	TestVector{
		length: 182
		keyed:  false
		output: '34629bc6d831391c4cdf8af1b4b7b6b8e8ee17cf98c70e5dd586cd99f14b11df945166236a9571e6d591bb83ee4d164d46f6b9d8ef86ff865a81bfb91b00424b'
	},
	TestVector{
		length: 183
		keyed:  false
		output: '8b7cc339163863bb4383e542b0ef0e7cf36b84ad932cdf5a80419ec9ad692e7a7e784d2c7cb3796a18b8f800035f3aa06c824100611120a7bdeb35618ccb81b7'
	},
	TestVector{
		length: 184
		keyed:  false
		output: '4f084e4939dd5a7f5a658fad58a18a15c25c32ec1c7fd5c5c6c3e892b3971aeaac308304ef17b1c47239ea4bb398b3fd6d4528d8de8e768ae0f1a5a5c6b5c297'
	},
	TestVector{
		length: 185
		keyed:  false
		output: '48f407a1af5b8009b2051742e8cf5cd5656669e7d722ee8e7bd202060849442168d8facc117c012bfb7bf449d99befff6a34aea203f1d8d352722be5014ec818'
	},
	TestVector{
		length: 186
		keyed:  false
		output: 'a6aa82cd1e426f9a73bfa39a29037876114655b8c22d6d3ff8b638ae7dea6b17843e09e52eb66fa1e475e4a8a3de429b7d0f4a776fcb8bdc9b9fede7d52e815f'
	},
	TestVector{
		length: 187
		keyed:  false
		output: '5817027d6bdd00c5dd10ac593cd560372270775a18526d7e6f13872a2e20eab664625be7168ac4bd7c9e0ce7fc4099e0f48442e2c767191c6e1284e9b2ccea8c'
	},
	TestVector{
		length: 188
		keyed:  false
		output: '08e41028340a45c74e4052b3a8d6389e22e043a1adab5e28d97619450d723469b620caa519b81c14523854f619fd3027e3847bd03276e60604a80ddb4de876d6'
	},
	TestVector{
		length: 189
		keyed:  false
		output: '130b8420537eb07d72abda07c85acbd8b9a44f16321dd0422145f809673d30f2b5321326e2bff317ef3fef983c51c4f8ab24a325d298e34afce569a82555774c'
	},
	TestVector{
		length: 190
		keyed:  false
		output: 'ac49b844afaa012e31c474ca263648844fd2f6307992c2f752aca02c3828965175794deee2d2ee95c61cd284f6b5a2d75e2ef2b29ee8149e77fb81447b2fd04b'
	},
	TestVector{
		length: 191
		keyed:  false
		output: 'b9d7ca81cc60bb9578e44024e5a0a0be80f27336a6a9f4e53df3999cb191280b090e2ac2d29c5baad9d71415bdc129e69aa2667af6a7fd5e189fccdcee817340'
	},
	TestVector{
		length: 192
		keyed:  false
		output: 'a755e113386572c75ced61d719706070b9146048e42a9f8cd35667a088b42f08808abdf77e618abd959afc757379ca2c00bcc1a48390fa2bff618b1e0078a613'
	},
	TestVector{
		length: 193
		keyed:  false
		output: 'a73c7debed326f1c0db0795ee7d6e3946894b826b1f8101c56c823ba17168312e7f53fc7dbe52c3e11e69852c40485e2ef182477862ea6a34ec136e2dfeea6f4'
	},
	TestVector{
		length: 194
		keyed:  false
		output: '6cb8f9d52c56d82cac28f39ea1593e8bb2506293ac0d68376a1709b62a46df14a4ae64b2d8fab76733a1ced2d548e3f3c6fcb49d40c3d5808e449cd83d1c2aa2'
	},
	TestVector{
		length: 195
		keyed:  false
		output: '683fa2b2369a10162c1c1c7b24bc970ee67da220564f32203f625696c0352a0b9ad96624362d952d84463c1106a2dba7a092599884b35a0b89c8f1b6a9b5a61e'
	},
	TestVector{
		length: 196
		keyed:  false
		output: 'aad9ad44610118b77d508aeb1bbcd1c1b7d0171397fb510a401bbc0ec34623670d86a2dc3c8f3ab5a2044df730256727545f0860ce21a1eac717dfc48f5d228e'
	},
	TestVector{
		length: 197
		keyed:  false
		output: 'c42578de23b4c987d5e1ac4d689ed5de4b0417f9704bc6bce969fa13471585d62c2cb1212a944f397fc9ca2c3747c3beb694ec4c5be68828dda53ef43faec6c0'
	},
	TestVector{
		length: 198
		keyed:  false
		output: '470f00841ee8244e63ed2c7ea30e2e419897c197462ecccecf713b42a5065fff5914bc9b79affe8f6b657875e789ae213bd914cd35bd174d46e9d18bd843773d'
	},
	TestVector{
		length: 199
		keyed:  false
		output: '34fc4213730f47a5e9a3580f643e12945cfcb31bf206f6ad450ce528da3fa432e005d6b0ecce10dca7c5995f6aacc5150e1b009e19751e8309f8859531844374'
	},
	TestVector{
		length: 200
		keyed:  false
		output: 'fb3c1f0f56a56f8e316fdf5d853c8c872c39635d083634c3904fc3ac07d1b578e85ff0e480e92d44ade33b62e893ee32343e79ddf6ef292e89b582d312502314'
	},
	TestVector{
		length: 201
		keyed:  false
		output: 'c7c97fc65dd2b9e3d3d607d31598d3f84261e9919251e9c8e57bb5f829377d5f73eabbed55c6c381180f29ad02e5be797ffec7e57bdecbc50ad3d062f0993ab0'
	},
	TestVector{
		length: 202
		keyed:  false
		output: 'a57a49cdbe67ae7d9f797bb5cc7efc2df07f4e1b15955f85dae74b76e2ecb85afb6cd9eeed8888d5ca3ec5ab65d27a7b19e578475760a045ac3c92e13a938e77'
	},
	TestVector{
		length: 203
		keyed:  false
		output: 'c7143fce9614a17fd653aeb140726dc9c3dbb1de6cc581b2726897ec24b7a50359ad492243be66d9edd8c933b5b80e0b91bb61ea98056006516976fae8d99a35'
	},
	TestVector{
		length: 204
		keyed:  false
		output: '65bb58d07f937e2d3c7e65385f9c54730b704105ccdb691f6e146d4ee8f6c086f49511035110a9ad6031fdceb943e0f9613bcb276dd40f0624ef0f924f809783'
	},
	TestVector{
		length: 205
		keyed:  false
		output: 'e540277f683b1186dd3b5b3f61433396581a35feb12002be8c6a6231fc40ffa70f08081bc58b2d94f7649543614a435faa2d62110e13dabc7b86629b63af9c24'
	},
	TestVector{
		length: 206
		keyed:  false
		output: '418500878c5fbcb584c432f4285e05e49f2e3e075399a0dbfcf874ebf8c03d02bf16bc6989d161c77ca0786b05053c6c709433712319192128835cf0b660595b'
	},
	TestVector{
		length: 207
		keyed:  false
		output: '889090dbb1944bdc9433ee5ef1010c7a4a24a8e71ecea8e12a31318ce49dcab0aca5c3802334aab2cc84b14c6b9321fe586bf3f876f19cd406eb1127fb944801'
	},
	TestVector{
		length: 208
		keyed:  false
		output: '53b6a28910aa92e27e536fb549cf9b9918791060898e0b9fe183577ff43b5e9c7689c745b32e412269837c31b89e6cc12bf76e13cad366b74ece48bb85fd09e9'
	},
	TestVector{
		length: 209
		keyed:  false
		output: '7c092080c6a80d672409d081d3d177106bcd63567785140719490950ae07ae8fcaabbaaab330cfbcf7374482c220af2eadeeb73dcbb35ed823344e144e7d4899'
	},
	TestVector{
		length: 210
		keyed:  false
		output: '9ccde566d2400509181111f32dde4cd63209fe59a30c114546ad2776d889a41bad8fa1bb468cb2f9d42ca9928a7770fef8e8ba4d0c812d9a1e75c3d8d2ccd75a'
	},
	TestVector{
		length: 211
		keyed:  false
		output: '6e293bf5d03fe43977cfe3f57ccdb3ae282a85455dca33f37f4b74f8398cc612433d755cbec412f8f82a3bd3bc4a278f7ecd0dfa9bbdc40be7a787c8f159b2df'
	},
	TestVector{
		length: 212
		keyed:  false
		output: 'c56546fb2178456f336164c18b90deffc83ae2b5a3aca77b6884d36d2c1db39501b3e65e36c758c66e3188451fdb3515ee162c001f06c3e8cb573adf30f7a101'
	},
	TestVector{
		length: 213
		keyed:  false
		output: '6f82f89f299ebca2fe014b59bffe1aa84e88b1915fe256afb646fd8448af2b8891a7fab37a4ea6f9a50e6c317039d8cf878f4c8e1a0dd464f0b4d6ff1c7ea853'
	},
	TestVector{
		length: 214
		keyed:  false
		output: '2b8599ff9c3d6198637ad51e57d1998b0d75313fe2dd61a533c964a6dd9607c6f723e9452ce46e014b1c1d6de77ba5b88c914d1c597bf1eae13474b4290e89b2'
	},
	TestVector{
		length: 215
		keyed:  false
		output: '08bf346d38e1df06c8260edb1da75579275948d5c0a0aa9ed2886f8856de5417a156998758f5b17e52f101ca957a71137473dfd18d7d209c4c10d9233c93691d'
	},
	TestVector{
		length: 216
		keyed:  false
		output: '6df2156d773114d310b63db9ee5350d77e6bcf25b05fcd910f9b31bc42bb13fe8225ebcb2a23a62280777b6bf74e2cd0917c7640b43defe468cd1e18c943c66a'
	},
	TestVector{
		length: 217
		keyed:  false
		output: '7c7038bc13a91151828a5ba82b4a96040f258a4dfb1b1373f0d359168afb0517a20b28a12d3644046be66b8d08d8ae7f6a923ea1c00187c6d11dc502bac71305'
	},
	TestVector{
		length: 218
		keyed:  false
		output: 'bcd1b30d808fb739b987cbf154bea00da9d40380b861d4c1d6377122dadd61c0e59018b71941cfb62e00dcd70aeb9abf0473e80f0a7eca6b6dea246ab229dd2b'
	},
	TestVector{
		length: 219
		keyed:  false
		output: '7ed4468d968530fe7ab2c33540b26d8c3bd3ed44b34fbe8c2a9d7f805b5ada0ea252eeade4fce97f89728ad85bc8bb2430b1bef2cddd32c8446e59b8e8ba3c67'
	},
	TestVector{
		length: 220
		keyed:  false
		output: '6d30b7c6ce8a3236c0ca2f8d728b1088ca06983a8043e621d5dcf0c537d13b08791edeb01a3cf0943ec1c890ab6e29b146a236cd46bcb9d93bf516fb67c63fe5'
	},
	TestVector{
		length: 221
		keyed:  false
		output: '97fe03cef31438508911bded975980a66029305dc5e3fa8ad1b4fb22fcdf5a19a733320327d8f71ccf496cb3a44a77af56e3dde73d3a5f176896cc57c9a5ad99'
	},
	TestVector{
		length: 222
		keyed:  false
		output: '785a9d0fbd21136dbce8fa7eafd63c9dad220052978416b31d9753eaa149097847ed9b30a65c70507eff01879149ed5cf0471d37798edc05abd56ad4a2cccb1d'
	},
	TestVector{
		length: 223
		keyed:  false
		output: 'ad408d2abddfd37b3bf34794c1a3371d928ed7fc8d966225333584c5665817832a37c07f0dc7cb5aa874cd7d20fe8fab8eabcb9b33d2e0841f6e200960899d95'
	},
	TestVector{
		length: 224
		keyed:  false
		output: '97668f745b6032fc815d9579322769dccd9501a5080029b8ae826befb6742331bd9f76efeb3e2b8e81a9786b282f5068a3a2424697a77c41876b7e753f4c7767'
	},
	TestVector{
		length: 225
		keyed:  false
		output: '26bb985f47e7fee0cfd252d4ef96bed42b9c370c1c6a3e8c9eb04ef7f7818b833a0d1f043ebafb911dc779e02740a02a44d3a1ea45ed4ad55e686c927cafe97e'
	},
	TestVector{
		length: 226
		keyed:  false
		output: '5bfe2b1dcf7fe9b95088acedb575c19016c743b2e763bf5851ac407c9eda43715edfa48b4825492c5179593fff21351b76e8b7e034e4c53c79f61f29c479bd08'
	},
	TestVector{
		length: 227
		keyed:  false
		output: 'c76509ef72f4a6f9c9c40618ed52b2084f83502232e0ac8bdaf3264368e4d0180f6854c4abf4f6509c79caafc44cf3194afc57bd077bd7b3c9bda3d4b8775816'
	},
	TestVector{
		length: 228
		keyed:  false
		output: 'd66f2beab990e354ccb910e4e9c7ac618c7b63ef292a96b552341de78dc46d3ec8cfabc699b50af41fda39cf1b0173660923510ad67faedef5207cffe8641d20'
	},
	TestVector{
		length: 229
		keyed:  false
		output: '7d8f0672992b79be3a364d8e5904f4ab713bbc8ab01b4f309ad8ccf223ce1034a860dcb0b00550612cc2fa17f2969e18f22e1427d254b4a82b3a03a3eb394adf'
	},
	TestVector{
		length: 230
		keyed:  false
		output: 'a56d6725bfb3de47c1414adf25fc8f0fc9846f6987722bc06366d5ca4e89722925ebbc881418844075397a0ca89842c7b9e9e07e1d9d183ebeb39e120b483bf7'
	},
	TestVector{
		length: 231
		keyed:  false
		output: 'af5e03d7fe60c67e10313344434e79485a03a758d6dce985574745763c1c5c77d4fb3e6fb12230368370993bf90feed0c5d1607524562d7c09c0c210ed393d7c'
	},
	TestVector{
		length: 232
		keyed:  false
		output: '7a20540cc07bf72b582421fc342e82f52134b69841ec28ed189e2ea6a29dd2f82a640352d222b52f2911dc72a7dab31caadd80c6118f13c56b2a1e4373be0ea3'
	},
	TestVector{
		length: 233
		keyed:  false
		output: '486f02c63e5467ea1fdde7e82bfacc2c1ba5d636d9f3d08b210da3f372f706ec218cc17ff60aef703bbe0c15c38ae55d286a684f864c78211ccab4178c92adba'
	},
	TestVector{
		length: 234
		keyed:  false
		output: '1c7a5c1dedcd04a921788f7eb23361ca1953b04b9c7aec35d65ea3e4996db26f281278ea4ae666ad81027d98af57262cdbfa4c085f4210568c7e15eec7805114'
	},
	TestVector{
		length: 235
		keyed:  false
		output: '9ce3fa9a860bdbd5378fd6d7b8b671c6cb7692910ce8f9b6cb4122cbcbe6ac06ca0422cef1225935053b7d193a81b9e972eb85a1d3074f14cbb5ec9f0573892d'
	},
	TestVector{
		length: 236
		keyed:  false
		output: 'a91187be5c371c4265c174fd4653b8ab708551f83d1fee1cc1479581bc006d6fb78fcc9a5dee1db3666f508f9780a37593ebcccf5fbed39667dc6361e921f779'
	},
	TestVector{
		length: 237
		keyed:  false
		output: '4625767d7b1d3d3ed2fbc674af14e0244152f2a4021fcf3311505d89bd81e2f9f9a500c3b199914db49500b3c98d03ea93286751a686a3b875daab0ccd63b44f'
	},
	TestVector{
		length: 238
		keyed:  false
		output: '43dfdfe1b014fed3a2acabb7f3e9a182f2aa18019d27e3e6cdcf31a15b428e91e7b08cf5e5c376fce2d8a28ff85ab0a0a1656edb4a0a91532620096d9a5a652d'
	},
	TestVector{
		length: 239
		keyed:  false
		output: '279e3202be3989ba3112772585177487e4fe3ee3eab49c2f7fa7fe87cfe7b80d3e0355edff6d031e6c96c795db1c6f041880ec3824defacf9263820a8e7327de'
	},
	TestVector{
		length: 240
		keyed:  false
		output: 'ea2d066ac229d4d4b616a8bedec734325224e4b4e58f1ae6dad7e40c2da29196c3b1ea9571dacc81e87328caa0211e09027b0524aa3f4a849917b3586747ebbb'
	},
	TestVector{
		length: 241
		keyed:  false
		output: '49f014f5c61822c899ab5cae51be4044a4495e777deb7da9b6d8490efbb87530adf293daf079f94c33b7044ef62e2e5bb3eb11e17304f8453ee6ce24f033ddb0'
	},
	TestVector{
		length: 242
		keyed:  false
		output: '9233490344e5b0dc5912671b7ae54cee7730dbe1f4c7d92a4d3e3aab50571708db51dcf9c2944591db651db32d22935b86944969be77d5b5feae6c3840a8db26'
	},
	TestVector{
		length: 243
		keyed:  false
		output: 'b6e75e6f4c7f453b7465d25b5ac8c7196902eaa953875228c8634e16e2ae1f38bc3275304335f5989eccc1e34167d4e68d7719968fba8e2fe67947c35c48e806'
	},
	TestVector{
		length: 244
		keyed:  false
		output: 'cc14ca665af1483efbc3af80080e650d5046a3932f4f51f3fe90a0705ec25104adf07839265dc51d43401411246e474f0d5e5637af94767283d53e0617e981f4'
	},
	TestVector{
		length: 245
		keyed:  false
		output: '230a1c857cb2e7852e41b647e90e4585d2d881e1734dc38955356e8dd7bff39053092c6b38e236e1899525647073dddf6895d64206325e7647f275567b255909'
	},
	TestVector{
		length: 246
		keyed:  false
		output: 'cbb65321ac436e2ffdab2936359ce49023f7dee7614ef28d173c3d27c5d1bffa51553d433f8ee3c9e49c05a2b883cce954c9a8093b80612a0cdd4732e041f995'
	},
	TestVector{
		length: 247
		keyed:  false
		output: '3e7e570074337275efb51315588034c3cf0dddca20b4612e0bd5b881e7e5476d319ce4fe9f19186e4c0826f44f131eb048e65be242b1172c63badb123ab0cbe8'
	},
	TestVector{
		length: 248
		keyed:  false
		output: 'd32e9ec02d38d4e1b8249df8dcb00c5b9c68eb8922672e3505393b6a210ba56f9496e5ee0490ef387c3cdec061f06bc0382d9304cafbb8e0cd33d57029e62df2'
	},
	TestVector{
		length: 249
		keyed:  false
		output: '8c1512466089f05b3775c262b62d22b83854a83218130b4ec91b3ccbd293d2a54302cecaab9b100c68d1e6ddc8f07cddbdfe6fdaaaf099cc09d6b725879c6369'
	},
	TestVector{
		length: 250
		keyed:  false
		output: '91a7f61c97c2911e4c812ef71d780ad8fa788794561d08303fd1c1cb608a46a12563086ec5b39d471aed94fb0f6c678a43b8792932f9028d772a22768ea23a9b'
	},
	TestVector{
		length: 251
		keyed:  false
		output: '4f6bb222a395e8b18f6ba155477aed3f0729ac9e83e16d31a2a8bc655422b837c891c6199e6f0d75799e3b691525c581953517f252c4b9e3a27a28fbaf49644c'
	},
	TestVector{
		length: 252
		keyed:  false
		output: '5d06c07e7a646c413a501c3f4bb2fc38127de7509b7077c4d9b5613201c1aa02fd5f79d2745915dd57fbcb4ce08695f6efc0cb3d2d330e19b4b0e6004ea6471e'
	},
	TestVector{
		length: 253
		keyed:  false
		output: 'b96756e57909968f14b796a5d30f4c9d671472cf82c8cfb2caca7ac7a44ca0a14c9842d00c82e337502c94d5960aca4c492ea7b0df919ddf1aada2a275bb10d4'
	},
	TestVector{
		length: 254
		keyed:  false
		output: 'ff0a015e98db9c99f03977710aac3e658c0d896f6d71d618ba79dc6cf72ac75b7c038eb6862dede4543e145413a6368d69f5722c827ba3ef25b6ae6440d39276'
	},
	TestVector{
		length: 255
		keyed:  false
		output: '5b21c5fd8868367612474fa2e70e9cfa2201ffeee8fafab5797ad58fefa17c9b5b107da4a3db6320baaf2c8617d5a51df914ae88da3867c2d41f0cc14fa67928'
	},
	TestVector{
		length: 0
		keyed:  true
		output: '10ebb67700b1868efb4417987acf4690ae9d972fb7a590c2f02871799aaa4786b5e996e8f0f4eb981fc214b005f42d2ff4233499391653df7aefcbc13fc51568'
	},
	TestVector{
		length: 1
		keyed:  true
		output: '961f6dd1e4dd30f63901690c512e78e4b45e4742ed197c3c5e45c549fd25f2e4187b0bc9fe30492b16b0d0bc4ef9b0f34c7003fac09a5ef1532e69430234cebd'
	},
	TestVector{
		length: 2
		keyed:  true
		output: 'da2cfbe2d8409a0f38026113884f84b50156371ae304c4430173d08a99d9fb1b983164a3770706d537f49e0c916d9f32b95cc37a95b99d857436f0232c88a965'
	},
	TestVector{
		length: 3
		keyed:  true
		output: '33d0825dddf7ada99b0e7e307104ad07ca9cfd9692214f1561356315e784f3e5a17e364ae9dbb14cb2036df932b77f4b292761365fb328de7afdc6d8998f5fc1'
	},
	TestVector{
		length: 4
		keyed:  true
		output: 'beaa5a3d08f3807143cf621d95cd690514d0b49efff9c91d24b59241ec0eefa5f60196d407048bba8d2146828ebcb0488d8842fd56bb4f6df8e19c4b4daab8ac'
	},
	TestVector{
		length: 5
		keyed:  true
		output: '098084b51fd13deae5f4320de94a688ee07baea2800486689a8636117b46c1f4c1f6af7f74ae7c857600456a58a3af251dc4723a64cc7c0a5ab6d9cac91c20bb'
	},
	TestVector{
		length: 6
		keyed:  true
		output: '6044540d560853eb1c57df0077dd381094781cdb9073e5b1b3d3f6c7829e12066bbaca96d989a690de72ca3133a83652ba284a6d62942b271ffa2620c9e75b1f'
	},
	TestVector{
		length: 7
		keyed:  true
		output: '7a8cfe9b90f75f7ecb3acc053aaed6193112b6f6a4aeeb3f65d3de541942deb9e2228152a3c4bbbe72fc3b12629528cfbb09fe630f0474339f54abf453e2ed52'
	},
	TestVector{
		length: 8
		keyed:  true
		output: '380beaf6ea7cc9365e270ef0e6f3a64fb902acae51dd5512f84259ad2c91f4bc4108db73192a5bbfb0cbcf71e46c3e21aee1c5e860dc96e8eb0b7b8426e6abe9'
	},
	TestVector{
		length: 9
		keyed:  true
		output: '60fe3c4535e1b59d9a61ea8500bfac41a69dffb1ceadd9aca323e9a625b64da5763bad7226da02b9c8c4f1a5de140ac5a6c1124e4f718ce0b28ea47393aa6637'
	},
	TestVector{
		length: 10
		keyed:  true
		output: '4fe181f54ad63a2983feaaf77d1e7235c2beb17fa328b6d9505bda327df19fc37f02c4b6f0368ce23147313a8e5738b5fa2a95b29de1c7f8264eb77b69f585cd'
	},
	TestVector{
		length: 11
		keyed:  true
		output: 'f228773ce3f3a42b5f144d63237a72d99693adb8837d0e112a8a0f8ffff2c362857ac49c11ec740d1500749dac9b1f4548108bf3155794dcc9e4082849e2b85b'
	},
	TestVector{
		length: 12
		keyed:  true
		output: '962452a8455cc56c8511317e3b1f3b2c37df75f588e94325fdd77070359cf63a9ae6e930936fdf8e1e08ffca440cfb72c28f06d89a2151d1c46cd5b268ef8563'
	},
	TestVector{
		length: 13
		keyed:  true
		output: '43d44bfa18768c59896bf7ed1765cb2d14af8c260266039099b25a603e4ddc5039d6ef3a91847d1088d401c0c7e847781a8a590d33a3c6cb4df0fab1c2f22355'
	},
	TestVector{
		length: 14
		keyed:  true
		output: 'dcffa9d58c2a4ca2cdbb0c7aa4c4c1d45165190089f4e983bb1c2cab4aaeff1fa2b5ee516fecd780540240bf37e56c8bcca7fab980e1e61c9400d8a9a5b14ac6'
	},
	TestVector{
		length: 15
		keyed:  true
		output: '6fbf31b45ab0c0b8dad1c0f5f4061379912dde5aa922099a030b725c73346c524291adef89d2f6fd8dfcda6d07dad811a9314536c2915ed45da34947e83de34e'
	},
	TestVector{
		length: 16
		keyed:  true
		output: 'a0c65bddde8adef57282b04b11e7bc8aab105b99231b750c021f4a735cb1bcfab87553bba3abb0c3e64a0b6955285185a0bd35fb8cfde557329bebb1f629ee93'
	},
	TestVector{
		length: 17
		keyed:  true
		output: 'f99d815550558e81eca2f96718aed10d86f3f1cfb675cce06b0eff02f617c5a42c5aa760270f2679da2677c5aeb94f1142277f21c7f79f3c4f0cce4ed8ee62b1'
	},
	TestVector{
		length: 18
		keyed:  true
		output: '95391da8fc7b917a2044b3d6f5374e1ca072b41454d572c7356c05fd4bc1e0f40b8bb8b4a9f6bce9be2c4623c399b0dca0dab05cb7281b71a21b0ebcd9e55670'
	},
	TestVector{
		length: 19
		keyed:  true
		output: '04b9cd3d20d221c09ac86913d3dc63041989a9a1e694f1e639a3ba7e451840f750c2fc191d56ad61f2e7936bc0ac8e094b60caeed878c18799045402d61ceaf9'
	},
	TestVector{
		length: 20
		keyed:  true
		output: 'ec0e0ef707e4ed6c0c66f9e089e4954b058030d2dd86398fe84059631f9ee591d9d77375355149178c0cf8f8e7c49ed2a5e4f95488a2247067c208510fadc44c'
	},
	TestVector{
		length: 21
		keyed:  true
		output: '9a37cce273b79c09913677510eaf7688e89b3314d3532fd2764c39de022a2945b5710d13517af8ddc0316624e73bec1ce67df15228302036f330ab0cb4d218dd'
	},
	TestVector{
		length: 22
		keyed:  true
		output: '4cf9bb8fb3d4de8b38b2f262d3c40f46dfe747e8fc0a414c193d9fcf753106ce47a18f172f12e8a2f1c26726545358e5ee28c9e2213a8787aafbc516d2343152'
	},
	TestVector{
		length: 23
		keyed:  true
		output: '64e0c63af9c808fd893137129867fd91939d53f2af04be4fa268006100069b2d69daa5c5d8ed7fddcb2a70eeecdf2b105dd46a1e3b7311728f639ab489326bc9'
	},
	TestVector{
		length: 24
		keyed:  true
		output: '5e9c93158d659b2def06b0c3c7565045542662d6eee8a96a89b78ade09fe8b3dcc096d4fe48815d88d8f82620156602af541955e1f6ca30dce14e254c326b88f'
	},
	TestVector{
		length: 25
		keyed:  true
		output: '7775dff889458dd11aef417276853e21335eb88e4dec9cfb4e9edb49820088551a2ca60339f12066101169f0dfe84b098fddb148d9da6b3d613df263889ad64b'
	},
	TestVector{
		length: 26
		keyed:  true
		output: 'f0d2805afbb91f743951351a6d024f9353a23c7ce1fc2b051b3a8b968c233f46f50f806ecb1568ffaa0b60661e334b21dde04f8fa155ac740eeb42e20b60d764'
	},
	TestVector{
		length: 27
		keyed:  true
		output: '86a2af316e7d7754201b942e275364ac12ea8962ab5bd8d7fb276dc5fbffc8f9a28cae4e4867df6780d9b72524160927c855da5b6078e0b554aa91e31cb9ca1d'
	},
	TestVector{
		length: 28
		keyed:  true
		output: '10bdf0caa0802705e706369baf8a3f79d72c0a03a80675a7bbb00be3a45e516424d1ee88efb56f6d5777545ae6e27765c3a8f5e493fc308915638933a1dfee55'
	},
	TestVector{
		length: 29
		keyed:  true
		output: 'b01781092b1748459e2e4ec178696627bf4ebafebba774ecf018b79a68aeb84917bf0b84bb79d17b743151144cd66b7b33a4b9e52c76c4e112050ff5385b7f0b'
	},
	TestVector{
		length: 30
		keyed:  true
		output: 'c6dbc61dec6eaeac81e3d5f755203c8e220551534a0b2fd105a91889945a638550204f44093dd998c076205dffad703a0e5cd3c7f438a7e634cd59fededb539e'
	},
	TestVector{
		length: 31
		keyed:  true
		output: 'eba51acffb4cea31db4b8d87e9bf7dd48fe97b0253ae67aa580f9ac4a9d941f2bea518ee286818cc9f633f2a3b9fb68e594b48cdd6d515bf1d52ba6c85a203a7'
	},
	TestVector{
		length: 32
		keyed:  true
		output: '86221f3ada52037b72224f105d7999231c5e5534d03da9d9c0a12acb68460cd375daf8e24386286f9668f72326dbf99ba094392437d398e95bb8161d717f8991'
	},
	TestVector{
		length: 33
		keyed:  true
		output: '5595e05c13a7ec4dc8f41fb70cb50a71bce17c024ff6de7af618d0cc4e9c32d9570d6d3ea45b86525491030c0d8f2b1836d5778c1ce735c17707df364d054347'
	},
	TestVector{
		length: 34
		keyed:  true
		output: 'ce0f4f6aca89590a37fe034dd74dd5fa65eb1cbd0a41508aaddc09351a3cea6d18cb2189c54b700c009f4cbf0521c7ea01be61c5ae09cb54f27bc1b44d658c82'
	},
	TestVector{
		length: 35
		keyed:  true
		output: '7ee80b06a215a3bca970c77cda8761822bc103d44fa4b33f4d07dcb997e36d55298bceae12241b3fa07fa63be5576068da387b8d5859aeab701369848b176d42'
	},
	TestVector{
		length: 36
		keyed:  true
		output: '940a84b6a84d109aab208c024c6ce9647676ba0aaa11f86dbb7018f9fd2220a6d901a9027f9abcf935372727cbf09ebd61a2a2eeb87653e8ecad1bab85dc8327'
	},
	TestVector{
		length: 37
		keyed:  true
		output: '2020b78264a82d9f4151141adba8d44bf20c5ec062eee9b595a11f9e84901bf148f298e0c9f8777dcdbc7cc4670aac356cc2ad8ccb1629f16f6a76bcefbee760'
	},
	TestVector{
		length: 38
		keyed:  true
		output: 'd1b897b0e075ba68ab572adf9d9c436663e43eb3d8e62d92fc49c9be214e6f27873fe215a65170e6bea902408a25b49506f47babd07cecf7113ec10c5dd31252'
	},
	TestVector{
		length: 39
		keyed:  true
		output: 'b14d0c62abfa469a357177e594c10c194243ed2025ab8aa5ad2fa41ad318e0ff48cd5e60bec07b13634a711d2326e488a985f31e31153399e73088efc86a5c55'
	},
	TestVector{
		length: 40
		keyed:  true
		output: '4169c5cc808d2697dc2a82430dc23e3cd356dc70a94566810502b8d655b39abf9e7f902fe717e0389219859e1945df1af6ada42e4ccda55a197b7100a30c30a1'
	},
	TestVector{
		length: 41
		keyed:  true
		output: '258a4edb113d66c839c8b1c91f15f35ade609f11cd7f8681a4045b9fef7b0b24c82cda06a5f2067b368825e3914e53d6948ede92efd6e8387fa2e537239b5bee'
	},
	TestVector{
		length: 42
		keyed:  true
		output: '79d2d8696d30f30fb34657761171a11e6c3f1e64cbe7bebee159cb95bfaf812b4f411e2f26d9c421dc2c284a3342d823ec293849e42d1e46b0a4ac1e3c86abaa'
	},
	TestVector{
		length: 43
		keyed:  true
		output: '8b9436010dc5dee992ae38aea97f2cd63b946d94fedd2ec9671dcde3bd4ce9564d555c66c15bb2b900df72edb6b891ebcadfeff63c9ea4036a998be7973981e7'
	},
	TestVector{
		length: 44
		keyed:  true
		output: 'c8f68e696ed28242bf997f5b3b34959508e42d613810f1e2a435c96ed2ff560c7022f361a9234b9837feee90bf47922ee0fd5f8ddf823718d86d1e16c6090071'
	},
	TestVector{
		length: 45
		keyed:  true
		output: 'b02d3eee4860d5868b2c39ce39bfe81011290564dd678c85e8783f29302dfc1399ba95b6b53cd9ebbf400cca1db0ab67e19a325f2d115812d25d00978ad1bca4'
	},
	TestVector{
		length: 46
		keyed:  true
		output: '7693ea73af3ac4dad21ca0d8da85b3118a7d1c6024cfaf557699868217bc0c2f44a199bc6c0edd519798ba05bd5b1b4484346a47c2cadf6bf30b785cc88b2baf'
	},
	TestVector{
		length: 47
		keyed:  true
		output: 'a0e5c1c0031c02e48b7f09a5e896ee9aef2f17fc9e18e997d7f6cac7ae316422c2b1e77984e5f3a73cb45deed5d3f84600105e6ee38f2d090c7d0442ea34c46d'
	},
	TestVector{
		length: 48
		keyed:  true
		output: '41daa6adcfdb69f1440c37b596440165c15ada596813e2e22f060fcd551f24dee8e04ba6890387886ceec4a7a0d7fc6b44506392ec3822c0d8c1acfc7d5aebe8'
	},
	TestVector{
		length: 49
		keyed:  true
		output: '14d4d40d5984d84c5cf7523b7798b254e275a3a8cc0a1bd06ebc0bee726856acc3cbf516ff667cda2058ad5c3412254460a82c92187041363cc77a4dc215e487'
	},
	TestVector{
		length: 50
		keyed:  true
		output: 'd0e7a1e2b9a447fee83e2277e9ff8010c2f375ae12fa7aaa8ca5a6317868a26a367a0b69fbc1cf32a55d34eb370663016f3d2110230eba754028a56f54acf57c'
	},
	TestVector{
		length: 51
		keyed:  true
		output: 'e771aa8db5a3e043e8178f39a0857ba04a3f18e4aa05743cf8d222b0b095825350ba422f63382a23d92e4149074e816a36c1cd28284d146267940b31f8818ea2'
	},
	TestVector{
		length: 52
		keyed:  true
		output: 'feb4fd6f9e87a56bef398b3284d2bda5b5b0e166583a66b61e538457ff0584872c21a32962b9928ffab58de4af2edd4e15d8b35570523207ff4e2a5aa7754caa'
	},
	TestVector{
		length: 53
		keyed:  true
		output: '462f17bf005fb1c1b9e671779f665209ec2873e3e411f98dabf240a1d5ec3f95ce6796b6fc23fe171903b502023467dec7273ff74879b92967a2a43a5a183d33'
	},
	TestVector{
		length: 54
		keyed:  true
		output: 'd3338193b64553dbd38d144bea71c5915bb110e2d88180dbc5db364fd6171df317fc7268831b5aef75e4342b2fad8797ba39eddcef80e6ec08159350b1ad696d'
	},
	TestVector{
		length: 55
		keyed:  true
		output: 'e1590d585a3d39f7cb599abd479070966409a6846d4377acf4471d065d5db94129cc9be92573b05ed226be1e9b7cb0cabe87918589f80dadd4ef5ef25a93d28e'
	},
	TestVector{
		length: 56
		keyed:  true
		output: 'f8f3726ac5a26cc80132493a6fedcb0e60760c09cfc84cad178175986819665e76842d7b9fedf76dddebf5d3f56faaad4477587af21606d396ae570d8e719af2'
	},
	TestVector{
		length: 57
		keyed:  true
		output: '30186055c07949948183c850e9a756cc09937e247d9d928e869e20bafc3cd9721719d34e04a0899b92c736084550186886efba2e790d8be6ebf040b209c439a4'
	},
	TestVector{
		length: 58
		keyed:  true
		output: 'f3c4276cb863637712c241c444c5cc1e3554e0fddb174d035819dd83eb700b4ce88df3ab3841ba02085e1a99b4e17310c5341075c0458ba376c95a6818fbb3e2'
	},
	TestVector{
		length: 59
		keyed:  true
		output: '0aa007c4dd9d5832393040a1583c930bca7dc5e77ea53add7e2b3f7c8e231368043520d4a3ef53c969b6bbfd025946f632bd7f765d53c21003b8f983f75e2a6a'
	},
	TestVector{
		length: 60
		keyed:  true
		output: '08e9464720533b23a04ec24f7ae8c103145f765387d738777d3d343477fd1c58db052142cab754ea674378e18766c53542f71970171cc4f81694246b717d7564'
	},
	TestVector{
		length: 61
		keyed:  true
		output: 'd37ff7ad297993e7ec21e0f1b4b5ae719cdc83c5db687527f27516cbffa822888a6810ee5c1ca7bfe3321119be1ab7bfa0a502671c8329494df7ad6f522d440f'
	},
	TestVector{
		length: 62
		keyed:  true
		output: 'dd9042f6e464dcf86b1262f6accfafbd8cfd902ed3ed89abf78ffa482dbdeeb6969842394c9a1168ae3d481a017842f660002d42447c6b22f7b72f21aae021c9'
	},
	TestVector{
		length: 63
		keyed:  true
		output: 'bd965bf31e87d70327536f2a341cebc4768eca275fa05ef98f7f1b71a0351298de006fba73fe6733ed01d75801b4a928e54231b38e38c562b2e33ea1284992fa'
	},
	TestVector{
		length: 64
		keyed:  true
		output: '65676d800617972fbd87e4b9514e1c67402b7a331096d3bfac22f1abb95374abc942f16e9ab0ead33b87c91968a6e509e119ff07787b3ef483e1dcdccf6e3022'
	},
	TestVector{
		length: 65
		keyed:  true
		output: '939fa189699c5d2c81ddd1ffc1fa207c970b6a3685bb29ce1d3e99d42f2f7442da53e95a72907314f4588399a3ff5b0a92beb3f6be2694f9f86ecf2952d5b41c'
	},
	TestVector{
		length: 66
		keyed:  true
		output: 'c516541701863f91005f314108ceece3c643e04fc8c42fd2ff556220e616aaa6a48aeb97a84bad74782e8dff96a1a2fa949339d722edcaa32b57067041df88cc'
	},
	TestVector{
		length: 67
		keyed:  true
		output: '987fd6e0d6857c553eaebb3d34970a2c2f6e89a3548f492521722b80a1c21a153892346d2cba6444212d56da9a26e324dccbc0dcde85d4d2ee4399eec5a64e8f'
	},
	TestVector{
		length: 68
		keyed:  true
		output: 'ae56deb1c2328d9c4017706bce6e99d41349053ba9d336d677c4c27d9fd50ae6aee17e853154e1f4fe7672346da2eaa31eea53fcf24a22804f11d03da6abfc2b'
	},
	TestVector{
		length: 69
		keyed:  true
		output: '49d6a608c9bde4491870498572ac31aac3fa40938b38a7818f72383eb040ad39532bc06571e13d767e6945ab77c0bdc3b0284253343f9f6c1244ebf2ff0df866'
	},
	TestVector{
		length: 70
		keyed:  true
		output: 'da582ad8c5370b4469af862aa6467a2293b2b28bd80ae0e91f425ad3d47249fdf98825cc86f14028c3308c9804c78bfeeeee461444ce243687e1a50522456a1d'
	},
	TestVector{
		length: 71
		keyed:  true
		output: 'd5266aa3331194aef852eed86d7b5b2633a0af1c735906f2e13279f14931a9fc3b0eac5ce9245273bd1aa92905abe16278ef7efd47694789a7283b77da3c70f8'
	},
	TestVector{
		length: 72
		keyed:  true
		output: '2962734c28252186a9a1111c732ad4de4506d4b4480916303eb7991d659ccda07a9911914bc75c418ab7a4541757ad054796e26797feaf36e9f6ad43f14b35a4'
	},
	TestVector{
		length: 73
		keyed:  true
		output: 'e8b79ec5d06e111bdfafd71e9f5760f00ac8ac5d8bf768f9ff6f08b8f026096b1cc3a4c973333019f1e3553e77da3f98cb9f542e0a90e5f8a940cc58e59844b3'
	},
	TestVector{
		length: 74
		keyed:  true
		output: 'dfb320c44f9d41d1efdcc015f08dd5539e526e39c87d509ae6812a969e5431bf4fa7d91ffd03b981e0d544cf72d7b1c0374f8801482e6dea2ef903877eba675e'
	},
	TestVector{
		length: 75
		keyed:  true
		output: 'd88675118fdb55a5fb365ac2af1d217bf526ce1ee9c94b2f0090b2c58a06ca58187d7fe57c7bed9d26fca067b4110eefcd9a0a345de872abe20de368001b0745'
	},
	TestVector{
		length: 76
		keyed:  true
		output: 'b893f2fc41f7b0dd6e2f6aa2e0370c0cff7df09e3acfcc0e920b6e6fad0ef747c40668417d342b80d2351e8c175f20897a062e9765e6c67b539b6ba8b9170545'
	},
	TestVector{
		length: 77
		keyed:  true
		output: '6c67ec5697accd235c59b486d7b70baeedcbd4aa64ebd4eef3c7eac189561a726250aec4d48cadcafbbe2ce3c16ce2d691a8cce06e8879556d4483ed7165c063'
	},
	TestVector{
		length: 78
		keyed:  true
		output: 'f1aa2b044f8f0c638a3f362e677b5d891d6fd2ab0765f6ee1e4987de057ead357883d9b405b9d609eea1b869d97fb16d9b51017c553f3b93c0a1e0f1296fedcd'
	},
	TestVector{
		length: 79
		keyed:  true
		output: 'cbaa259572d4aebfc1917acddc582b9f8dfaa928a198ca7acd0f2aa76a134a90252e6298a65b08186a350d5b7626699f8cb721a3ea5921b753ae3a2dce24ba3a'
	},
	TestVector{
		length: 80
		keyed:  true
		output: 'fa1549c9796cd4d303dcf452c1fbd5744fd9b9b47003d920b92de34839d07ef2a29ded68f6fc9e6c45e071a2e48bd50c5084e96b657dd0404045a1ddefe282ed'
	},
	TestVector{
		length: 81
		keyed:  true
		output: '5cf2ac897ab444dcb5c8d87c495dbdb34e1838b6b629427caa51702ad0f9688525f13bec503a3c3a2c80a65e0b5715e8afab00ffa56ec455a49a1ad30aa24fcd'
	},
	TestVector{
		length: 82
		keyed:  true
		output: '9aaf80207bace17bb7ab145757d5696bde32406ef22b44292ef65d4519c3bb2ad41a59b62cc3e94b6fa96d32a7faadae28af7d35097219aa3fd8cda31e40c275'
	},
	TestVector{
		length: 83
		keyed:  true
		output: 'af88b163402c86745cb650c2988fb95211b94b03ef290eed9662034241fd51cf398f8073e369354c43eae1052f9b63b08191caa138aa54fea889cc7024236897'
	},
	TestVector{
		length: 84
		keyed:  true
		output: '48fa7d64e1ceee27b9864db5ada4b53d00c9bc7626555813d3cd6730ab3cc06ff342d727905e33171bde6e8476e77fb1720861e94b73a2c538d254746285f430'
	},
	TestVector{
		length: 85
		keyed:  true
		output: '0e6fd97a85e904f87bfe85bbeb34f69e1f18105cf4ed4f87aec36c6e8b5f68bd2a6f3dc8a9ecb2b61db4eedb6b2ea10bf9cb0251fb0f8b344abf7f366b6de5ab'
	},
	TestVector{
		length: 86
		keyed:  true
		output: '06622da5787176287fdc8fed440bad187d830099c94e6d04c8e9c954cda70c8bb9e1fc4a6d0baa831b9b78ef6648681a4867a11da93ee36e5e6a37d87fc63f6f'
	},
	TestVector{
		length: 87
		keyed:  true
		output: '1da6772b58fabf9c61f68d412c82f182c0236d7d575ef0b58dd22458d643cd1dfc93b03871c316d8430d312995d4197f0874c99172ba004a01ee295abac24e46'
	},
	TestVector{
		length: 88
		keyed:  true
		output: '3cd2d9320b7b1d5fb9aab951a76023fa667be14a9124e394513918a3f44096ae4904ba0ffc150b63bc7ab1eeb9a6e257e5c8f000a70394a5afd842715de15f29'
	},
	TestVector{
		length: 89
		keyed:  true
		output: '04cdc14f7434e0b4be70cb41db4c779a88eaef6accebcb41f2d42fffe7f32a8e281b5c103a27021d0d08362250753cdf70292195a53a48728ceb5844c2d98bab'
	},
	TestVector{
		length: 90
		keyed:  true
		output: '9071b7a8a075d0095b8fb3ae5113785735ab98e2b52faf91d5b89e44aac5b5d4ebbf91223b0ff4c71905da55342e64655d6ef8c89a4768c3f93a6dc0366b5bc8'
	},
	TestVector{
		length: 91
		keyed:  true
		output: 'ebb30240dd96c7bc8d0abe49aa4edcbb4afdc51ff9aaf720d3f9e7fbb0f9c6d6571350501769fc4ebd0b2141247ff400d4fd4be414edf37757bb90a32ac5c65a'
	},
	TestVector{
		length: 92
		keyed:  true
		output: '8532c58bf3c8015d9d1cbe00eef1f5082f8f3632fbe9f1ed4f9dfb1fa79e8283066d77c44c4af943d76b300364aecbd0648c8a8939bd204123f4b56260422dec'
	},
	TestVector{
		length: 93
		keyed:  true
		output: 'fe9846d64f7c7708696f840e2d76cb4408b6595c2f81ec6a28a7f2f20cb88cfe6ac0b9e9b8244f08bd7095c350c1d0842f64fb01bb7f532dfcd47371b0aeeb79'
	},
	TestVector{
		length: 94
		keyed:  true
		output: '28f17ea6fb6c42092dc264257e29746321fb5bdaea9873c2a7fa9d8f53818e899e161bc77dfe8090afd82bf2266c5c1bc930a8d1547624439e662ef695f26f24'
	},
	TestVector{
		length: 95
		keyed:  true
		output: 'ec6b7d7f030d4850acae3cb615c21dd25206d63e84d1db8d957370737ba0e98467ea0ce274c66199901eaec18a08525715f53bfdb0aacb613d342ebdceeddc3b'
	},
	TestVector{
		length: 96
		keyed:  true
		output: 'b403d3691c03b0d3418df327d5860d34bbfcc4519bfbce36bf33b208385fadb9186bc78a76c489d89fd57e7dc75412d23bcd1dae8470ce9274754bb8585b13c5'
	},
	TestVector{
		length: 97
		keyed:  true
		output: '31fc79738b8772b3f55cd8178813b3b52d0db5a419d30ba9495c4b9da0219fac6df8e7c23a811551a62b827f256ecdb8124ac8a6792ccfecc3b3012722e94463'
	},
	TestVector{
		length: 98
		keyed:  true
		output: 'bb2039ec287091bcc9642fc90049e73732e02e577e2862b32216ae9bedcd730c4c284ef3968c368b7d37584f97bd4b4dc6ef6127acfe2e6ae2509124e66c8af4'
	},
	TestVector{
		length: 99
		keyed:  true
		output: 'f53d68d13f45edfcb9bd415e2831e938350d5380d3432278fc1c0c381fcb7c65c82dafe051d8c8b0d44e0974a0e59ec7bf7ed0459f86e96f329fc79752510fd3'
	},
	TestVector{
		length: 100
		keyed:  true
		output: '8d568c7984f0ecdf7640fbc483b5d8c9f86634f6f43291841b309a350ab9c1137d24066b09da9944bac54d5bb6580d836047aac74ab724b887ebf93d4b32eca9'
	},
	TestVector{
		length: 101
		keyed:  true
		output: 'c0b65ce5a96ff774c456cac3b5f2c4cd359b4ff53ef93a3da0778be4900d1e8da1601e769e8f1b02d2a2f8c5b9fa10b44f1c186985468feeb008730283a6657d'
	},
	TestVector{
		length: 102
		keyed:  true
		output: '4900bba6f5fb103ece8ec96ada13a5c3c85488e05551da6b6b33d988e611ec0fe2e3c2aa48ea6ae8986a3a231b223c5d27cec2eadde91ce07981ee652862d1e4'
	},
	TestVector{
		length: 103
		keyed:  true
		output: 'c7f5c37c7285f927f76443414d4357ff789647d7a005a5a787e03c346b57f49f21b64fa9cf4b7e45573e23049017567121a9c3d4b2b73ec5e9413577525db45a'
	},
	TestVector{
		length: 104
		keyed:  true
		output: 'ec7096330736fdb2d64b5653e7475da746c23a4613a82687a28062d3236364284ac01720ffb406cfe265c0df626a188c9e5963ace5d3d5bb363e32c38c2190a6'
	},
	TestVector{
		length: 105
		keyed:  true
		output: '82e744c75f4649ec52b80771a77d475a3bc091989556960e276a5f9ead92a03f718742cdcfeaee5cb85c44af198adc43a4a428f5f0c2ddb0be36059f06d7df73'
	},
	TestVector{
		length: 106
		keyed:  true
		output: '2834b7a7170f1f5b68559ab78c1050ec21c919740b784a9072f6e5d69f828d70c919c5039fb148e39e2c8a52118378b064ca8d5001cd10a5478387b966715ed6'
	},
	TestVector{
		length: 107
		keyed:  true
		output: '16b4ada883f72f853bb7ef253efcab0c3e2161687ad61543a0d2824f91c1f81347d86be709b16996e17f2dd486927b0288ad38d13063c4a9672c39397d3789b6'
	},
	TestVector{
		length: 108
		keyed:  true
		output: '78d048f3a69d8b54ae0ed63a573ae350d89f7c6cf1f3688930de899afa037697629b314e5cd303aa62feea72a25bf42b304b6c6bcb27fae21c16d925e1fbdac3'
	},
	TestVector{
		length: 109
		keyed:  true
		output: '0f746a48749287ada77a82961f05a4da4abdb7d77b1220f836d09ec814359c0ec0239b8c7b9ff9e02f569d1b301ef67c4612d1de4f730f81c12c40cc063c5caa'
	},
	TestVector{
		length: 110
		keyed:  true
		output: 'f0fc859d3bd195fbdc2d591e4cdac15179ec0f1dc821c11df1f0c1d26e6260aaa65b79fafacafd7d3ad61e600f250905f5878c87452897647a35b995bcadc3a3'
	},
	TestVector{
		length: 111
		keyed:  true
		output: '2620f687e8625f6a412460b42e2cef67634208ce10a0cbd4dff7044a41b7880077e9f8dc3b8d1216d3376a21e015b58fb279b521d83f9388c7382c8505590b9b'
	},
	TestVector{
		length: 112
		keyed:  true
		output: '227e3aed8d2cb10b918fcb04f9de3e6d0a57e08476d93759cd7b2ed54a1cbf0239c528fb04bbf288253e601d3bc38b21794afef90b17094a182cac557745e75f'
	},
	TestVector{
		length: 113
		keyed:  true
		output: '1a929901b09c25f27d6b35be7b2f1c4745131fdebca7f3e2451926720434e0db6e74fd693ad29b777dc3355c592a361c4873b01133a57c2e3b7075cbdb86f4fc'
	},
	TestVector{
		length: 114
		keyed:  true
		output: '5fd7968bc2fe34f220b5e3dc5af9571742d73b7d60819f2888b629072b96a9d8ab2d91b82d0a9aaba61bbd39958132fcc4257023d1eca591b3054e2dc81c8200'
	},
	TestVector{
		length: 115
		keyed:  true
		output: 'dfcce8cf32870cc6a503eadafc87fd6f78918b9b4d0737db6810be996b5497e7e5cc80e312f61e71ff3e9624436073156403f735f56b0b01845c18f6caf772e6'
	},
	TestVector{
		length: 116
		keyed:  true
		output: '02f7ef3a9ce0fff960f67032b296efca3061f4934d690749f2d01c35c81c14f39a67fa350bc8a0359bf1724bffc3bca6d7c7bba4791fd522a3ad353c02ec5aa8'
	},
	TestVector{
		length: 117
		keyed:  true
		output: '64be5c6aba65d594844ae78bb022e5bebe127fd6b6ffa5a13703855ab63b624dcd1a363f99203f632ec386f3ea767fc992e8ed9686586aa27555a8599d5b808f'
	},
	TestVector{
		length: 118
		keyed:  true
		output: 'f78585505c4eaa54a8b5be70a61e735e0ff97af944ddb3001e35d86c4e2199d976104b6ae31750a36a726ed285064f5981b503889fef822fcdc2898dddb7889a'
	},
	TestVector{
		length: 119
		keyed:  true
		output: 'e4b5566033869572edfd87479a5bb73c80e8759b91232879d96b1dda36c012076ee5a2ed7ae2de63ef8406a06aea82c188031b560beafb583fb3de9e57952a7e'
	},
	TestVector{
		length: 120
		keyed:  true
		output: 'e1b3e7ed867f6c9484a2a97f7715f25e25294e992e41f6a7c161ffc2adc6daaeb7113102d5e6090287fe6ad94ce5d6b739c6ca240b05c76fb73f25dd024bf935'
	},
	TestVector{
		length: 121
		keyed:  true
		output: '85fd085fdc12a080983df07bd7012b0d402a0f4043fcb2775adf0bad174f9b08d1676e476985785c0a5dcc41dbff6d95ef4d66a3fbdc4a74b82ba52da0512b74'
	},
	TestVector{
		length: 122
		keyed:  true
		output: 'aed8fa764b0fbff821e05233d2f7b0900ec44d826f95e93c343c1bc3ba5a24374b1d616e7e7aba453a0ada5e4fab5382409e0d42ce9c2bc7fb39a99c340c20f0'
	},
	TestVector{
		length: 123
		keyed:  true
		output: '7ba3b2e297233522eeb343bd3ebcfd835a04007735e87f0ca300cbee6d416565162171581e4020ff4cf176450f1291ea2285cb9ebffe4c56660627685145051c'
	},
	TestVector{
		length: 124
		keyed:  true
		output: 'de748bcf89ec88084721e16b85f30adb1a6134d664b5843569babc5bbd1a15ca9b61803c901a4fef32965a1749c9f3a4e243e173939dc5a8dc495c671ab52145'
	},
	TestVector{
		length: 125
		keyed:  true
		output: 'aaf4d2bdf200a919706d9842dce16c98140d34bc433df320aba9bd429e549aa7a3397652a4d768277786cf993cde2338673ed2e6b66c961fefb82cd20c93338f'
	},
	TestVector{
		length: 126
		keyed:  true
		output: 'c408218968b788bf864f0997e6bc4c3dba68b276e2125a4843296052ff93bf5767b8cdce7131f0876430c1165fec6c4f47adaa4fd8bcfacef463b5d3d0fa61a0'
	},
	TestVector{
		length: 127
		keyed:  true
		output: '76d2d819c92bce55fa8e092ab1bf9b9eab237a25267986cacf2b8ee14d214d730dc9a5aa2d7b596e86a1fd8fa0804c77402d2fcd45083688b218b1cdfa0dcbcb'
	},
	TestVector{
		length: 128
		keyed:  true
		output: '72065ee4dd91c2d8509fa1fc28a37c7fc9fa7d5b3f8ad3d0d7a25626b57b1b44788d4caf806290425f9890a3a2a35a905ab4b37acfd0da6e4517b2525c9651e4'
	},
	TestVector{
		length: 129
		keyed:  true
		output: '64475dfe7600d7171bea0b394e27c9b00d8e74dd1e416a79473682ad3dfdbb706631558055cfc8a40e07bd015a4540dcdea15883cbbf31412df1de1cd4152b91'
	},
	TestVector{
		length: 130
		keyed:  true
		output: '12cd1674a4488a5d7c2b3160d2e2c4b58371bedad793418d6f19c6ee385d70b3e06739369d4df910edb0b0a54cbff43d54544cd37ab3a06cfa0a3ddac8b66c89'
	},
	TestVector{
		length: 131
		keyed:  true
		output: '60756966479dedc6dd4bcff8ea7d1d4ce4d4af2e7b097e32e3763518441147cc12b3c0ee6d2ecabf1198cec92e86a3616fba4f4e872f5825330adbb4c1dee444'
	},
	TestVector{
		length: 132
		keyed:  true
		output: 'a7803bcb71bc1d0f4383dde1e0612e04f872b715ad30815c2249cf34abb8b024915cb2fc9f4e7cc4c8cfd45be2d5a91eab0941c7d270e2da4ca4a9f7ac68663a'
	},
	TestVector{
		length: 133
		keyed:  true
		output: 'b84ef6a7229a34a750d9a98ee2529871816b87fbe3bc45b45fa5ae82d5141540211165c3c5d7a7476ba5a4aa06d66476f0d9dc49a3f1ee72c3acabd498967414'
	},
	TestVector{
		length: 134
		keyed:  true
		output: 'fae4b6d8efc3f8c8e64d001dabec3a21f544e82714745251b2b4b393f2f43e0da3d403c64db95a2cb6e23ebb7b9e94cdd5ddac54f07c4a61bd3cb10aa6f93b49'
	},
	TestVector{
		length: 135
		keyed:  true
		output: '34f7286605a122369540141ded79b8957255da2d4155abbf5a8dbb89c8eb7ede8eeef1daa46dc29d751d045dc3b1d658bb64b80ff8589eddb3824b13da235a6b'
	},
	TestVector{
		length: 136
		keyed:  true
		output: '3b3b48434be27b9eababba43bf6b35f14b30f6a88dc2e750c358470d6b3aa3c18e47db4017fa55106d8252f016371a00f5f8b070b74ba5f23cffc5511c9f09f0'
	},
	TestVector{
		length: 137
		keyed:  true
		output: 'ba289ebd6562c48c3e10a8ad6ce02e73433d1e93d7c9279d4d60a7e879ee11f441a000f48ed9f7c4ed87a45136d7dccdca482109c78a51062b3ba4044ada2469'
	},
	TestVector{
		length: 138
		keyed:  true
		output: '022939e2386c5a37049856c850a2bb10a13dfea4212b4c732a8840a9ffa5faf54875c5448816b2785a007da8a8d2bc7d71a54e4e6571f10b600cbdb25d13ede3'
	},
	TestVector{
		length: 139
		keyed:  true
		output: 'e6fec19d89ce8717b1a087024670fe026f6c7cbda11caef959bb2d351bf856f8055d1c0ebdaaa9d1b17886fc2c562b5e99642fc064710c0d3488a02b5ed7f6fd'
	},
	TestVector{
		length: 140
		keyed:  true
		output: '94c96f02a8f576aca32ba61c2b206f907285d9299b83ac175c209a8d43d53bfe683dd1d83e7549cb906c28f59ab7c46f8751366a28c39dd5fe2693c9019666c8'
	},
	TestVector{
		length: 141
		keyed:  true
		output: '31a0cd215ebd2cb61de5b9edc91e6195e31c59a5648d5c9f737e125b2605708f2e325ab3381c8dce1a3e958886f1ecdc60318f882cfe20a24191352e617b0f21'
	},
	TestVector{
		length: 142
		keyed:  true
		output: '91ab504a522dce78779f4c6c6ba2e6b6db5565c76d3e7e7c920caf7f757ef9db7c8fcf10e57f03379ea9bf75eb59895d96e149800b6aae01db778bb90afbc989'
	},
	TestVector{
		length: 143
		keyed:  true
		output: 'd85cabc6bd5b1a01a5afd8c6734740da9fd1c1acc6db29bfc8a2e5b668b028b6b3154bfb8703fa3180251d589ad38040ceb707c4bad1b5343cb426b61eaa49c1'
	},
	TestVector{
		length: 144
		keyed:  true
		output: 'd62efbec2ca9c1f8bd66ce8b3f6a898cb3f7566ba6568c618ad1feb2b65b76c3ce1dd20f7395372faf28427f61c9278049cf0140df434f5633048c86b81e0399'
	},
	TestVector{
		length: 145
		keyed:  true
		output: '7c8fdc6175439e2c3db15bafa7fb06143a6a23bc90f449e79deef73c3d492a671715c193b6fea9f036050b946069856b897e08c00768f5ee5ddcf70b7cd6d0e0'
	},
	TestVector{
		length: 146
		keyed:  true
		output: '58602ee7468e6bc9df21bd51b23c005f72d6cb013f0a1b48cbec5eca299299f97f09f54a9a01483eaeb315a6478bad37ba47ca1347c7c8fc9e6695592c91d723'
	},
	TestVector{
		length: 147
		keyed:  true
		output: '27f5b79ed256b050993d793496edf4807c1d85a7b0a67c9c4fa99860750b0ae66989670a8ffd7856d7ce411599e58c4d77b232a62bef64d15275be46a68235ff'
	},
	TestVector{
		length: 148
		keyed:  true
		output: '3957a976b9f1887bf004a8dca942c92d2b37ea52600f25e0c9bc5707d0279c00c6e85a839b0d2d8eb59c51d94788ebe62474a791cadf52cccf20f5070b6573fc'
	},
	TestVector{
		length: 149
		keyed:  true
		output: 'eaa2376d55380bf772ecca9cb0aa4668c95c707162fa86d518c8ce0ca9bf7362b9f2a0adc3ff59922df921b94567e81e452f6c1a07fc817cebe99604b3505d38'
	},
	TestVector{
		length: 150
		keyed:  true
		output: 'c1e2c78b6b2734e2480ec550434cb5d613111adcc21d475545c3b1b7e6ff12444476e5c055132e2229dc0f807044bb919b1a5662dd38a9ee65e243a3911aed1a'
	},
	TestVector{
		length: 151
		keyed:  true
		output: '8ab48713389dd0fcf9f965d3ce66b1e559a1f8c58741d67683cd971354f452e62d0207a65e436c5d5d8f8ee71c6abfe50e669004c302b31a7ea8311d4a916051'
	},
	TestVector{
		length: 152
		keyed:  true
		output: '24ce0addaa4c65038bd1b1c0f1452a0b128777aabc94a29df2fd6c7e2f85f8ab9ac7eff516b0e0a825c84a24cfe492eaad0a6308e46dd42fe8333ab971bb30ca'
	},
	TestVector{
		length: 153
		keyed:  true
		output: '5154f929ee03045b6b0c0004fa778edee1d139893267cc84825ad7b36c63de32798e4a166d24686561354f63b00709a1364b3c241de3febf0754045897467cd4'
	},
	TestVector{
		length: 154
		keyed:  true
		output: 'e74e907920fd87bd5ad636dd11085e50ee70459c443e1ce5809af2bc2eba39f9e6d7128e0e3712c316da06f4705d78a4838e28121d4344a2c79c5e0db307a677'
	},
	TestVector{
		length: 155
		keyed:  true
		output: 'bf91a22334bac20f3fd80663b3cd06c4e8802f30e6b59f90d3035cc9798a217ed5a31abbda7fa6842827bdf2a7a1c21f6fcfccbb54c6c52926f32da816269be1'
	},
	TestVector{
		length: 156
		keyed:  true
		output: 'd9d5c74be5121b0bd742f26bffb8c89f89171f3f934913492b0903c271bbe2b3395ef259669bef43b57f7fcc3027db01823f6baee66e4f9fead4d6726c741fce'
	},
	TestVector{
		length: 157
		keyed:  true
		output: '50c8b8cf34cd879f80e2faab3230b0c0e1cc3e9dcadeb1b9d97ab923415dd9a1fe38addd5c11756c67990b256e95ad6d8f9fedce10bf1c90679cde0ecf1be347'
	},
	TestVector{
		length: 158
		keyed:  true
		output: '0a386e7cd5dd9b77a035e09fe6fee2c8ce61b5383c87ea43205059c5e4cd4f4408319bb0a82360f6a58e6c9ce3f487c446063bf813bc6ba535e17fc1826cfc91'
	},
	TestVector{
		length: 159
		keyed:  true
		output: '1f1459cb6b61cbac5f0efe8fc487538f42548987fcd56221cfa7beb22504769e792c45adfb1d6b3d60d7b749c8a75b0bdf14e8ea721b95dca538ca6e25711209'
	},
	TestVector{
		length: 160
		keyed:  true
		output: 'e58b3836b7d8fedbb50ca5725c6571e74c0785e97821dab8b6298c10e4c079d4a6cdf22f0fedb55032925c16748115f01a105e77e00cee3d07924dc0d8f90659'
	},
	TestVector{
		length: 161
		keyed:  true
		output: 'b929cc6505f020158672deda56d0db081a2ee34c00c1100029bdf8ea98034fa4bf3e8655ec697fe36f40553c5bb46801644a627d3342f4fc92b61f03290fb381'
	},
	TestVector{
		length: 162
		keyed:  true
		output: '72d353994b49d3e03153929a1e4d4f188ee58ab9e72ee8e512f29bc773913819ce057ddd7002c0433ee0a16114e3d156dd2c4a7e80ee53378b8670f23e33ef56'
	},
	TestVector{
		length: 163
		keyed:  true
		output: 'c70ef9bfd775d408176737a0736d68517ce1aaad7e81a93c8c1ed967ea214f56c8a377b1763e676615b60f3988241eae6eab9685a5124929d28188f29eab06f7'
	},
	TestVector{
		length: 164
		keyed:  true
		output: 'c230f0802679cb33822ef8b3b21bf7a9a28942092901d7dac3760300831026cf354c9232df3e084d9903130c601f63c1f4a4a4b8106e468cd443bbe5a734f45f'
	},
	TestVector{
		length: 165
		keyed:  true
		output: '6f43094cafb5ebf1f7a4937ec50f56a4c9da303cbb55ac1f27f1f1976cd96beda9464f0e7b9c54620b8a9fba983164b8be3578425a024f5fe199c36356b88972'
	},
	TestVector{
		length: 166
		keyed:  true
		output: '3745273f4c38225db2337381871a0c6aafd3af9b018c88aa02025850a5dc3a42a1a3e03e56cbf1b0876d63a441f1d2856a39b8801eb5af325201c415d65e97fe'
	},
	TestVector{
		length: 167
		keyed:  true
		output: 'c50c44cca3ec3edaae779a7e179450ebdda2f97067c690aa6c5a4ac7c30139bb27c0df4db3220e63cb110d64f37ffe078db72653e2daacf93ae3f0a2d1a7eb2e'
	},
	TestVector{
		length: 168
		keyed:  true
		output: '8aef263e385cbc61e19b28914243262af5afe8726af3ce39a79c27028cf3ecd3f8d2dfd9cfc9ad91b58f6f20778fd5f02894a3d91c7d57d1e4b866a7f364b6be'
	},
	TestVector{
		length: 169
		keyed:  true
		output: '28696141de6e2d9bcb3235578a66166c1448d3e905a1b482d423be4bc5369bc8c74dae0acc9cc123e1d8ddce9f97917e8c019c552da32d39d2219b9abf0fa8c8'
	},
	TestVector{
		length: 170
		keyed:  true
		output: '2fb9eb2085830181903a9dafe3db428ee15be7662224efd643371fb25646aee716e531eca69b2bdc8233f1a8081fa43da1500302975a77f42fa592136710e9dc'
	},
	TestVector{
		length: 171
		keyed:  true
		output: '66f9a7143f7a3314a669bf2e24bbb35014261d639f495b6c9c1f104fe8e320aca60d4550d69d52edbd5a3cdeb4014ae65b1d87aa770b69ae5c15f4330b0b0ad8'
	},
	TestVector{
		length: 172
		keyed:  true
		output: 'f4c4dd1d594c3565e3e25ca43dad82f62abea4835ed4cd811bcd975e46279828d44d4c62c3679f1b7f7b9dd4571d7b49557347b8c5460cbdc1bef690fb2a08c0'
	},
	TestVector{
		length: 173
		keyed:  true
		output: '8f1dc9649c3a84551f8f6e91cac68242a43b1f8f328ee92280257387fa7559aa6db12e4aeadc2d26099178749c6864b357f3f83b2fb3efa8d2a8db056bed6bcc'
	},
	TestVector{
		length: 174
		keyed:  true
		output: '3139c1a7f97afd1675d460ebbc07f2728aa150df849624511ee04b743ba0a833092f18c12dc91b4dd243f333402f59fe28abdbbbae301e7b659c7a26d5c0f979'
	},
	TestVector{
		length: 175
		keyed:  true
		output: '06f94a2996158a819fe34c40de3cf0379fd9fb85b3e363ba3926a0e7d960e3f4c2e0c70c7ce0ccb2a64fc29869f6e7ab12bd4d3f14fce943279027e785fb5c29'
	},
	TestVector{
		length: 176
		keyed:  true
		output: 'c29c399ef3eee8961e87565c1ce263925fc3d0ce267d13e48dd9e732ee67b0f69fad56401b0f10fcaac119201046cca28c5b14abdea3212ae65562f7f138db3d'
	},
	TestVector{
		length: 177
		keyed:  true
		output: '4cec4c9df52eef05c3f6faaa9791bc7445937183224ecc37a1e58d0132d35617531d7e795f52af7b1eb9d147de1292d345fe341823f8e6bc1e5badca5c656108'
	},
	TestVector{
		length: 178
		keyed:  true
		output: '898bfbae93b3e18d00697eab7d9704fa36ec339d076131cefdf30edbe8d9cc81c3a80b129659b163a323bab9793d4feed92d54dae966c77529764a09be88db45'
	},
	TestVector{
		length: 179
		keyed:  true
		output: 'ee9bd0469d3aaf4f14035be48a2c3b84d9b4b1fff1d945e1f1c1d38980a951be197b25fe22c731f20aeacc930ba9c4a1f4762227617ad350fdabb4e80273a0f4'
	},
	TestVector{
		length: 180
		keyed:  true
		output: '3d4d3113300581cd96acbf091c3d0f3c310138cd6979e6026cde623e2dd1b24d4a8638bed1073344783ad0649cc6305ccec04beb49f31c633088a99b65130267'
	},
	TestVector{
		length: 181
		keyed:  true
		output: '95c0591ad91f921ac7be6d9ce37e0663ed8011c1cfd6d0162a5572e94368bac02024485e6a39854aa46fe38e97d6c6b1947cd272d86b06bb5b2f78b9b68d559d'
	},
	TestVector{
		length: 182
		keyed:  true
		output: '227b79ded368153bf46c0a3ca978bfdbef31f3024a5665842468490b0ff748ae04e7832ed4c9f49de9b1706709d623e5c8c15e3caecae8d5e433430ff72f20eb'
	},
	TestVector{
		length: 183
		keyed:  true
		output: '5d34f3952f0105eef88ae8b64c6ce95ebfade0e02c69b08762a8712d2e4911ad3f941fc4034dc9b2e479fdbcd279b902faf5d838bb2e0c6495d372b5b7029813'
	},
	TestVector{
		length: 184
		keyed:  true
		output: '7f939bf8353abce49e77f14f3750af20b7b03902e1a1e7fb6aaf76d0259cd401a83190f15640e74f3e6c5a90e839c7821f6474757f75c7bf9002084ddc7a62dc'
	},
	TestVector{
		length: 185
		keyed:  true
		output: '062b61a2f9a33a71d7d0a06119644c70b0716a504de7e5e1be49bd7b86e7ed6817714f9f0fc313d06129597e9a2235ec8521de36f7290a90ccfc1ffa6d0aee29'
	},
	TestVector{
		length: 186
		keyed:  true
		output: 'f29e01eeae64311eb7f1c6422f946bf7bea36379523e7b2bbaba7d1d34a22d5ea5f1c5a09d5ce1fe682cced9a4798d1a05b46cd72dff5c1b355440b2a2d476bc'
	},
	TestVector{
		length: 187
		keyed:  true
		output: 'ec38cd3bbab3ef35d7cb6d5c914298351d8a9dc97fcee051a8a02f58e3ed6184d0b7810a5615411ab1b95209c3c810114fdeb22452084e77f3f847c6dbaafe16'
	},
	TestVector{
		length: 188
		keyed:  true
		output: 'c2aef5e0ca43e82641565b8cb943aa8ba53550caef793b6532fafad94b816082f0113a3ea2f63608ab40437ecc0f0229cb8fa224dcf1c478a67d9b64162b92d1'
	},
	TestVector{
		length: 189
		keyed:  true
		output: '15f534efff7105cd1c254d074e27d5898b89313b7d366dc2d7d87113fa7d53aae13f6dba487ad8103d5e854c91fdb6e1e74b2ef6d1431769c30767dde067a35c'
	},
	TestVector{
		length: 190
		keyed:  true
		output: '89acbca0b169897a0a2714c2df8c95b5b79cb69390142b7d6018bb3e3076b099b79a964152a9d912b1b86412b7e372e9cecad7f25d4cbab8a317be36492a67d7'
	},
	TestVector{
		length: 191
		keyed:  true
		output: 'e3c0739190ed849c9c962fd9dbb55e207e624fcac1eb417691515499eea8d8267b7e8f1287a63633af5011fde8c4ddf55bfdf722edf88831414f2cfaed59cb9a'
	},
	TestVector{
		length: 192
		keyed:  true
		output: '8d6cf87c08380d2d1506eee46fd4222d21d8c04e585fbfd08269c98f702833a156326a0724656400ee09351d57b440175e2a5de93cc5f80db6daf83576cf75fa'
	},
	TestVector{
		length: 193
		keyed:  true
		output: 'da24bede383666d563eeed37f6319baf20d5c75d1635a6ba5ef4cfa1ac95487e96f8c08af600aab87c986ebad49fc70a58b4890b9c876e091016daf49e1d322e'
	},
	TestVector{
		length: 194
		keyed:  true
		output: 'f9d1d1b1e87ea7ae753a029750cc1cf3d0157d41805e245c5617bb934e732f0ae3180b78e05bfe76c7c3051e3e3ac78b9b50c05142657e1e03215d6ec7bfd0fc'
	},
	TestVector{
		length: 195
		keyed:  true
		output: '11b7bc1668032048aa43343de476395e814bbbc223678db951a1b03a021efac948cfbe215f97fe9a72a2f6bc039e3956bfa417c1a9f10d6d7ba5d3d32ff323e5'
	},
	TestVector{
		length: 196
		keyed:  true
		output: 'b8d9000e4fc2b066edb91afee8e7eb0f24e3a201db8b6793c0608581e628ed0bcc4e5aa6787992a4bcc44e288093e63ee83abd0bc3ec6d0934a674a4da13838a'
	},
	TestVector{
		length: 197
		keyed:  true
		output: 'ce325e294f9b6719d6b61278276ae06a2564c03bb0b783fafe785bdf89c7d5acd83e78756d301b445699024eaeb77b54d477336ec2a4f332f2b3f88765ddb0c3'
	},
	TestVector{
		length: 198
		keyed:  true
		output: '29acc30e9603ae2fccf90bf97e6cc463ebe28c1b2f9b4b765e70537c25c702a29dcbfbf14c99c54345ba2b51f17b77b5f15db92bbad8fa95c471f5d070a137cc'
	},
	TestVector{
		length: 199
		keyed:  true
		output: '3379cbaae562a87b4c0425550ffdd6bfe1203f0d666cc7ea095be407a5dfe61ee91441cd5154b3e53b4f5fb31ad4c7a9ad5c7af4ae679aa51a54003a54ca6b2d'
	},
	TestVector{
		length: 200
		keyed:  true
		output: '3095a349d245708c7cf550118703d7302c27b60af5d4e67fc978f8a4e60953c7a04f92fcf41aee64321ccb707a895851552b1e37b00bc5e6b72fa5bcef9e3fff'
	},
	TestVector{
		length: 201
		keyed:  true
		output: '07262d738b09321f4dbccec4bb26f48cb0f0ed246ce0b31b9a6e7bc683049f1f3e5545f28ce932dd985c5ab0f43bd6de0770560af329065ed2e49d34624c2cbb'
	},
	TestVector{
		length: 202
		keyed:  true
		output: 'b6405eca8ee3316c87061cc6ec18dba53e6c250c63ba1f3bae9e55dd3498036af08cd272aa24d713c6020d77ab2f3919af1a32f307420618ab97e73953994fb4'
	},
	TestVector{
		length: 203
		keyed:  true
		output: '7ee682f63148ee45f6e5315da81e5c6e557c2c34641fc509c7a5701088c38a74756168e2cd8d351e88fd1a451f360a01f5b2580f9b5a2e8cfc138f3dd59a3ffc'
	},
	TestVector{
		length: 204
		keyed:  true
		output: '1d263c179d6b268f6fa016f3a4f29e943891125ed8593c81256059f5a7b44af2dcb2030d175c00e62ecaf7ee96682aa07ab20a611024a28532b1c25b86657902'
	},
	TestVector{
		length: 205
		keyed:  true
		output: '106d132cbdb4cd2597812846e2bc1bf732fec5f0a5f65dbb39ec4e6dc64ab2ce6d24630d0f15a805c3540025d84afa98e36703c3dbee713e72dde8465bc1be7e'
	},
	TestVector{
		length: 206
		keyed:  true
		output: '0e79968226650667a8d862ea8da4891af56a4e3a8b6d1750e394f0dea76d640d85077bcec2cc86886e506751b4f6a5838f7f0b5fef765d9dc90dcdcbaf079f08'
	},
	TestVector{
		length: 207
		keyed:  true
		output: '521156a82ab0c4e566e5844d5e31ad9aaf144bbd5a464fdca34dbd5717e8ff711d3ffebbfa085d67fe996a34f6d3e4e60b1396bf4b1610c263bdbb834d560816'
	},
	TestVector{
		length: 208
		keyed:  true
		output: '1aba88befc55bc25efbce02db8b9933e46f57661baeabeb21cc2574d2a518a3cba5dc5a38e49713440b25f9c744e75f6b85c9d8f4681f676160f6105357b8406'
	},
	TestVector{
		length: 209
		keyed:  true
		output: '5a9949fcb2c473cda968ac1b5d08566dc2d816d960f57e63b898fa701cf8ebd3f59b124d95bfbbedc5f1cf0e17d5eaed0c02c50b69d8a402cabcca4433b51fd4'
	},
	TestVector{
		length: 210
		keyed:  true
		output: 'b0cead09807c672af2eb2b0f06dde46cf5370e15a4096b1a7d7cbb36ec31c205fbefca00b7a4162fa89fb4fb3eb78d79770c23f44e7206664ce3cd931c291e5d'
	},
	TestVector{
		length: 211
		keyed:  true
		output: 'bb6664931ec97044e45b2ae420ae1c551a8874bc937d08e969399c3964ebdba8346cdd5d09caafe4c28ba7ec788191ceca65ddd6f95f18583e040d0f30d0364d'
	},
	TestVector{
		length: 212
		keyed:  true
		output: '65bc770a5faa3792369803683e844b0be7ee96f29f6d6a35568006bd5590f9a4ef639b7a8061c7b0424b66b60ac34af3119905f33a9d8c3ae18382ca9b689900'
	},
	TestVector{
		length: 213
		keyed:  true
		output: 'ea9b4dca333336aaf839a45c6eaa48b8cb4c7ddabffea4f643d6357ea6628a480a5b45f2b052c1b07d1fedca918b6f1139d80f74c24510dcbaa4be70eacc1b06'
	},
	TestVector{
		length: 214
		keyed:  true
		output: 'e6342fb4a780ad975d0e24bce149989b91d360557e87994f6b457b895575cc02d0c15bad3ce7577f4c63927ff13f3e381ff7e72bdbe745324844a9d27e3f1c01'
	},
	TestVector{
		length: 215
		keyed:  true
		output: '3e209c9b33e8e461178ab46b1c64b49a07fb745f1c8bc95fbfb94c6b87c69516651b264ef980937fad41238b91ddc011a5dd777c7efd4494b4b6ecd3a9c22ac0'
	},
	TestVector{
		length: 216
		keyed:  true
		output: 'fd6a3d5b1875d80486d6e69694a56dbb04a99a4d051f15db2689776ba1c4882e6d462a603b7015dc9f4b7450f05394303b8652cfb404a266962c41bae6e18a94'
	},
	TestVector{
		length: 217
		keyed:  true
		output: '951e27517e6bad9e4195fc8671dee3e7e9be69cee1422cb9fecfce0dba875f7b310b93ee3a3d558f941f635f668ff832d2c1d033c5e2f0997e4c66f147344e02'
	},
	TestVector{
		length: 218
		keyed:  true
		output: '8eba2f874f1ae84041903c7c4253c82292530fc8509550bfdc34c95c7e2889d5650b0ad8cb988e5c4894cb87fbfbb19612ea93ccc4c5cad17158b9763464b492'
	},
	TestVector{
		length: 219
		keyed:  true
		output: '16f712eaa1b7c6354719a8e7dbdfaf55e4063a4d277d947550019b38dfb564830911057d50506136e2394c3b28945cc964967d54e3000c2181626cfb9b73efd2'
	},
	TestVector{
		length: 220
		keyed:  true
		output: 'c39639e7d5c7fb8cdd0fd3e6a52096039437122f21c78f1679cea9d78a734c56ecbeb28654b4f18e342c331f6f7229ec4b4bc281b2d80a6eb50043f31796c88c'
	},
	TestVector{
		length: 221
		keyed:  true
		output: '72d081af99f8a173dcc9a0ac4eb3557405639a29084b54a40172912a2f8a395129d5536f0918e902f9e8fa6000995f4168ddc5f893011be6a0dbc9b8a1a3f5bb'
	},
	TestVector{
		length: 222
		keyed:  true
		output: 'c11aa81e5efd24d5fc27ee586cfd8847fbb0e27601ccece5ecca0198e3c7765393bb74457c7e7a27eb9170350e1fb53857177506be3e762cc0f14d8c3afe9077'
	},
	TestVector{
		length: 223
		keyed:  true
		output: 'c28f2150b452e6c0c424bcde6f8d72007f9310fed7f2f87de0dbb64f4479d6c1441ba66f44b2accee61609177ed340128b407ecec7c64bbe50d63d22d8627727'
	},
	TestVector{
		length: 224
		keyed:  true
		output: 'f63d88122877ec30b8c8b00d22e89000a966426112bd44166e2f525b769ccbe9b286d437a0129130dde1a86c43e04bedb594e671d98283afe64ce331de9828fd'
	},
	TestVector{
		length: 225
		keyed:  true
		output: '348b0532880b88a6614a8d7408c3f913357fbb60e995c60205be9139e74998aede7f4581e42f6b52698f7fa1219708c14498067fd1e09502de83a77dd281150c'
	},
	TestVector{
		length: 226
		keyed:  true
		output: '5133dc8bef725359dff59792d85eaf75b7e1dcd1978b01c35b1b85fcebc63388ad99a17b6346a217dc1a9622ebd122ecf6913c4d31a6b52a695b86af00d741a0'
	},
	TestVector{
		length: 227
		keyed:  true
		output: '2753c4c0e98ecad806e88780ec27fccd0f5c1ab547f9e4bf1659d192c23aa2cc971b58b6802580baef8adc3b776ef7086b2545c2987f348ee3719cdef258c403'
	},
	TestVector{
		length: 228
		keyed:  true
		output: 'b1663573ce4b9d8caefc865012f3e39714b9898a5da6ce17c25a6a47931a9ddb9bbe98adaa553beed436e89578455416c2a52a525cf2862b8d1d49a2531b7391'
	},
	TestVector{
		length: 229
		keyed:  true
		output: '64f58bd6bfc856f5e873b2a2956ea0eda0d6db0da39c8c7fc67c9f9feefcff3072cdf9e6ea37f69a44f0c61aa0da3693c2db5b54960c0281a088151db42b11e8'
	},
	TestVector{
		length: 230
		keyed:  true
		output: '0764c7be28125d9065c4b98a69d60aede703547c66a12e17e1c618994132f5ef82482c1e3fe3146cc65376cc109f0138ed9a80e49f1f3c7d610d2f2432f20605'
	},
	TestVector{
		length: 231
		keyed:  true
		output: 'f748784398a2ff03ebeb07e155e66116a839741a336e32da71ec696001f0ad1b25cd48c69cfca7265eca1dd71904a0ce748ac4124f3571076dfa7116a9cf00e9'
	},
	TestVector{
		length: 232
		keyed:  true
		output: '3f0dbc0186bceb6b785ba78d2a2a013c910be157bdaffae81bb6663b1a73722f7f1228795f3ecada87cf6ef0078474af73f31eca0cc200ed975b6893f761cb6d'
	},
	TestVector{
		length: 233
		keyed:  true
		output: 'd4762cd4599876ca75b2b8fe249944dbd27ace741fdab93616cbc6e425460feb51d4e7adcc38180e7fc47c89024a7f56191adb878dfde4ead62223f5a2610efe'
	},
	TestVector{
		length: 234
		keyed:  true
		output: 'cd36b3d5b4c91b90fcbba79513cfee1907d8645a162afd0cd4cf4192d4a5f4c892183a8eacdb2b6b6a9d9aa8c11ac1b261b380dbee24ca468f1bfd043c58eefe'
	},
	TestVector{
		length: 235
		keyed:  true
		output: '98593452281661a53c48a9d8cd790826c1a1ce567738053d0bee4a91a3d5bd92eefdbabebe3204f2031ca5f781bda99ef5d8ae56e5b04a9e1ecd21b0eb05d3e1'
	},
	TestVector{
		length: 236
		keyed:  true
		output: '771f57dd2775ccdab55921d3e8e30ccf484d61fe1c1b9c2ae819d0fb2a12fab9be70c4a7a138da84e8280435daade5bbe66af0836a154f817fb17f3397e725a3'
	},
	TestVector{
		length: 237
		keyed:  true
		output: 'c60897c6f828e21f16fbb5f15b323f87b6c8955eabf1d38061f707f608abdd993fac3070633e286cf8339ce295dd352df4b4b40b2f29da1dd50b3a05d079e6bb'
	},
	TestVector{
		length: 238
		keyed:  true
		output: '8210cd2c2d3b135c2cf07fa0d1433cd771f325d075c6469d9c7f1ba0943cd4ab09808cabf4acb9ce5bb88b498929b4b847f681ad2c490d042db2aec94214b06b'
	},
	TestVector{
		length: 239
		keyed:  true
		output: '1d4edfffd8fd80f7e4107840fa3aa31e32598491e4af7013c197a65b7f36dd3ac4b478456111cd4309d9243510782fa31b7c4c95fa951520d020eb7e5c36e4ef'
	},
	TestVector{
		length: 240
		keyed:  true
		output: 'af8e6e91fab46ce4873e1a50a8ef448cc29121f7f74deef34a71ef89cc00d9274bc6c2454bbb3230d8b2ec94c62b1dec85f3593bfa30ea6f7a44d7c09465a253'
	},
	TestVector{
		length: 241
		keyed:  true
		output: '29fd384ed4906f2d13aa9fe7af905990938bed807f1832454a372ab412eea1f5625a1fcc9ac8343b7c67c5aba6e0b1cc4644654913692c6b39eb9187ceacd3ec'
	},
	TestVector{
		length: 242
		keyed:  true
		output: 'a268c7885d9874a51c44dffed8ea53e94f78456e0b2ed99ff5a3924760813826d960a15edbedbb5de5226ba4b074e71b05c55b9756bb79e55c02754c2c7b6c8a'
	},
	TestVector{
		length: 243
		keyed:  true
		output: '0cf8545488d56a86817cd7ecb10f7116b7ea530a45b6ea497b6c72c997e09e3d0da8698f46bb006fc977c2cd3d1177463ac9057fdd1662c85d0c126443c10473'
	},
	TestVector{
		length: 244
		keyed:  true
		output: 'b39614268fdd8781515e2cfebf89b4d5402bab10c226e6344e6b9ae000fb0d6c79cb2f3ec80e80eaeb1980d2f8698916bd2e9f747236655116649cd3ca23a837'
	},
	TestVector{
		length: 245
		keyed:  true
		output: '74bef092fc6f1e5dba3663a3fb003b2a5ba257496536d99f62b9d73f8f9eb3ce9ff3eec709eb883655ec9eb896b9128f2afc89cf7d1ab58a72f4a3bf034d2b4a'
	},
	TestVector{
		length: 246
		keyed:  true
		output: '3a988d38d75611f3ef38b8774980b33e573b6c57bee0469ba5eed9b44f29945e7347967fba2c162e1c3be7f310f2f75ee2381e7bfd6b3f0baea8d95dfb1dafb1'
	},
	TestVector{
		length: 247
		keyed:  true
		output: '58aedfce6f67ddc85a28c992f1c0bd0969f041e66f1ee88020a125cbfcfebcd61709c9c4eba192c15e69f020d462486019fa8dea0cd7a42921a19d2fe546d43d'
	},
	TestVector{
		length: 248
		keyed:  true
		output: '9347bd291473e6b4e368437b8e561e065f649a6d8ada479ad09b1999a8f26b91cf6120fd3bfe014e83f23acfa4c0ad7b3712b2c3c0733270663112ccd9285cd9'
	},
	TestVector{
		length: 249
		keyed:  true
		output: 'b32163e7c5dbb5f51fdc11d2eac875efbbcb7e7699090a7e7ff8a8d50795af5d74d9ff98543ef8cdf89ac13d0485278756e0ef00c817745661e1d59fe38e7537'
	},
	TestVector{
		length: 250
		keyed:  true
		output: '1085d78307b1c4b008c57a2e7e5b234658a0a82e4ff1e4aaac72b312fda0fe27d233bc5b10e9cc17fdc7697b540c7d95eb215a19a1a0e20e1abfa126efd568c7'
	},
	TestVector{
		length: 251
		keyed:  true
		output: '4e5c734c7dde011d83eac2b7347b373594f92d7091b9ca34cb9c6f39bdf5a8d2f134379e16d822f6522170ccf2ddd55c84b9e6c64fc927ac4cf8dfb2a17701f2'
	},
	TestVector{
		length: 252
		keyed:  true
		output: '695d83bd990a1117b3d0ce06cc888027d12a054c2677fd82f0d4fbfc93575523e7991a5e35a3752e9b70ce62992e268a877744cdd435f5f130869c9a2074b338'
	},
	TestVector{
		length: 253
		keyed:  true
		output: 'a6213743568e3b3158b9184301f3690847554c68457cb40fc9a4b8cfd8d4a118c301a07737aeda0f929c68913c5f51c80394f53bff1c3e83b2e40ca97eba9e15'
	},
	TestVector{
		length: 254
		keyed:  true
		output: 'd444bfa2362a96df213d070e33fa841f51334e4e76866b8139e8af3bb3398be2dfaddcbc56b9146de9f68118dc5829e74b0c28d7711907b121f9161cb92b69a9'
	},
	TestVector{
		length: 255
		keyed:  true
		output: '142709d62e28fcccd0af97fad0f8465b971e82201dc51070faa0372aa43e92484be1c1e73ba10906d5d1853db6a4106e0a7bf9800d373d6dee2d46d62ef2a461'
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
	key_bytes := sequence[..64]
	empty_key := []u8{}
	for v in vectors {
		input := sequence[..v.length]
		key := if v.keyed { key_bytes } else { empty_key }

		mut d := if key.len == 0 {
			new512() or {
				assert false, 'unable to create new 512 bit hash digest: ${err}'
				return
			}
		} else {
			new_pmac512(key) or {
				assert false, 'unable to create new 512 bit pmac digest: ${err}'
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
