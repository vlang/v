// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module sha256

import encoding.binary
import encoding.hex
import hash

// verify sha256.Digest implements hash.Hash
fn test_digest_implements_hash() {
	get_digest := fn () hash.Hash {
		return new()
	}
	mut digest := get_digest()
	assert digest.size() == size
	// This test owns the digest and has finished using it.
	unsafe { digest.free() }
}

fn test_crypto_sha256() {
	assert sum('This is a sha256 checksum.'.bytes()).hex() == 'dc7163299659529eae29683eb1ffec50d6c8fc7275ecb10c145fde0e125b8727'
}

fn test_crypto_sha256_writer() {
	mut digest := new()
	digest.write('This is a'.bytes()) or { assert false }
	digest.write(' sha256 checksum.'.bytes()) or { assert false }
	mut sum := digest.sum([])
	assert sum.hex() == 'dc7163299659529eae29683eb1ffec50d6c8fc7275ecb10c145fde0e125b8727'
	sum = digest.sum([])
	assert sum.hex() == 'dc7163299659529eae29683eb1ffec50d6c8fc7275ecb10c145fde0e125b8727'
}

fn test_crypto_sha256_writer_reset() {
	mut digest := new()
	digest.write('This is a'.bytes()) or { assert false }
	digest.write(' sha256 checksum.'.bytes()) or { assert false }
	_ = digest.sum([])
	digest.reset()
	digest.write('This is a'.bytes()) or { assert false }
	digest.write(' sha256 checksum.'.bytes()) or { assert false }
	sum := digest.sum([])
	assert sum.hex() == 'dc7163299659529eae29683eb1ffec50d6c8fc7275ecb10c145fde0e125b8727'
}

fn test_crypto_sha256_224() {
	data := 'hello world\n'.bytes()
	mut digest := new224()
	expected := '95041dd60ab08c0bf5636d50be85fe9790300f39eb84602858a9b430'

	// with sum224 function
	sum224 := sum224(data)
	assert sum224.hex() == expected

	// with sum
	_ := digest.write(data)!
	sum := digest.sum([])
	assert sum.hex() == expected

	// with checksum
	digest.reset()
	_ := digest.write(data)!
	chksum := digest.sum([])
	assert chksum.hex() == expected
}

fn test_checksum_into_matches_sum() {
	guard := [u8(0xaa), 0xaa, 0xaa]!
	// Each prefix check compares against the same read-only guard bytes.
	guard_bytes := unsafe { (&guard[0]).vbytes(guard.len) }
	input := []u8{len: 199, init: u8(index * 7 + 1)}
	mut d := new()
	mut d224 := new224()
	// A longer buffer keeps its bytes after the checksum.
	mut out := []u8{len: size + 3, init: 0xaa}
	mut out224 := []u8{len: size224}
	defer {
		// These buffers and digest states belong to this test.
		unsafe {
			d.free()
			d224.free()
			input.free()
			out.free()
			out224.free()
		}
	}
	for n in 0 .. input.len + 1 {
		data := input[..n]
		d.reset()
		d.write(data)!
		d.checksum_into(mut out)
		assert out[..size] == sum256(data), 'n=${n}'
		assert out[size..] == guard_bytes

		d224.reset()
		d224.write(data)!
		d224.checksum_into(mut out224)
		assert out224 == sum224(data), 'n=${n}'
	}
}

fn test_copy_from() {
	data := 'The quick brown fox jumps over the lazy dog, again and again and again.'.bytes()
	unrelated := 'unrelated'.bytes()
	for is224 in [false, true] {
		expected := if is224 { sum224(data) } else { sum256(data) }
		for split in [0, 1, 55, 56, 63, 64, 65, data.len] {
			mut src := if is224 { new224() } else { new() }
			src.write(data[..split])!
			// `dst` starts as the other variant, with unrelated data in it
			mut dst := if is224 { new() } else { new224() }
			dst.write(unrelated)!
			dst.copy_from(src)
			dst.write(data[split..])!
			mut out := []u8{len: dst.size()}
			dst.checksum_into(mut out)
			assert out == expected, 'split=${split} is224=${is224}'
			// `src` is not changed by copy_from
			assert src.sum([]) == if is224 {
				sum224(data[..split])
			} else {
				sum256(data[..split])
			}
		}
	}
}

fn test_checksum_into_with_large_cumulative_length() {
	input := []u8{len: chunk, init: u8(index * 7 + 1)}
	mut workspace := []u8{len: 2 * chunk}
	defer {
		// Release the two test-owned message buffers.
		unsafe {
			input.free()
			workspace.free()
		}
	}
	for is224 in [false, true]! {
		mut digest := if is224 { new224() } else { new() }
		mut reference := if is224 { new224() } else { new() }
		digest_len := digest.size()
		mut out := []u8{len: digest_len + 3, init: 0xaa}
		defer {
			// Release the state and destination buffer after these checks.
			unsafe {
				digest.free()
				reference.free()
				out.free()
			}
		}
		for remainder in 0 .. chunk {
			data := input[..remainder]
			// Build the reference message without using the digest's padding code or state.
			padded_len := if remainder + 1 + 8 <= chunk { chunk } else { 2 * chunk }
			// Borrow the workspace for this case and clear its previous padding.
			mut padded := unsafe { workspace[..padded_len] }
			unsafe { padded.reset() }
			copy(mut padded, data)
			padded[remainder] = 0x80

			// Seed the cumulative counter to exercise large streams without hashing gigabytes.
			for base in [(u64(1) << 31) - u64(chunk), u64(1) << 31, u64(1) << 32, u64(1) << 40]! {
				message_len := base + u64(remainder)
				binary.big_endian_put_u64_end(mut padded, message_len << 3)

				digest.reset()
				digest.write(data)!
				digest.len = message_len

				reference.reset()
				reference.write(padded)!

				digest.checksum_into(mut out)
				assert digest.h == reference.h, 'base=${base} remainder=${remainder} is224=${is224}'
				assert digest.nx == 0
				assert out.len == digest_len + 3 && out[digest_len] == 0xaa && out[digest_len + 1] == 0xaa && out[digest_len + 2] == 0xaa
			}
		}
	}
}

// These tests are derived from the Secure Hash Algorithm Validation System
// test vectors contained in:
// https://csrc.nist.gov/CSRC/media/Projects/Cryptographic-Algorithm-Validation-Program/documents/shs/shabytetestvectors.zip
//
// For SHA256, the test vectors come from:
//     SHA256ShortMsg.rsp
//     SHA256LongMsg.rsp
//     SHA256Monte.rsp

// This structure deals with both the short message and long message tests
struct SHA256TestCase {
	name    string
	message string
	digest  string
}

// short message test cases
const short_cases = [
	SHA256TestCase{
		name:    'test case 0'
		message: ''
		digest:  'e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855'
	},
	SHA256TestCase{
		name:    'test case 1'
		message: 'd3'
		digest:  '28969cdfa74a12c82f3bad960b0b000aca2ac329deea5c2328ebc6f2ba9802c1'
	},
	SHA256TestCase{
		name:    'test case 2'
		message: '11af'
		digest:  '5ca7133fa735326081558ac312c620eeca9970d1e70a4b95533d956f072d1f98'
	},
	SHA256TestCase{
		name:    'test case 3'
		message: 'b4190e'
		digest:  'dff2e73091f6c05e528896c4c831b9448653dc2ff043528f6769437bc7b975c2'
	},
	SHA256TestCase{
		name:    'test case 4'
		message: '74ba2521'
		digest:  'b16aa56be3880d18cd41e68384cf1ec8c17680c45a02b1575dc1518923ae8b0e'
	},
	SHA256TestCase{
		name:    'test case 5'
		message: 'c299209682'
		digest:  'f0887fe961c9cd3beab957e8222494abb969b1ce4c6557976df8b0f6d20e9166'
	},
	SHA256TestCase{
		name:    'test case 6'
		message: 'e1dc724d5621'
		digest:  'eca0a060b489636225b4fa64d267dabbe44273067ac679f20820bddc6b6a90ac'
	},
	SHA256TestCase{
		name:    'test case 7'
		message: '06e076f5a442d5'
		digest:  '3fd877e27450e6bbd5d74bb82f9870c64c66e109418baa8e6bbcff355e287926'
	},
	SHA256TestCase{
		name:    'test case 8'
		message: '5738c929c4f4ccb6'
		digest:  '963bb88f27f512777aab6c8b1a02c70ec0ad651d428f870036e1917120fb48bf'
	},
	SHA256TestCase{
		name:    'test case 9'
		message: '3334c58075d3f4139e'
		digest:  '078da3d77ed43bd3037a433fd0341855023793f9afd08b4b08ea1e5597ceef20'
	},
	SHA256TestCase{
		name:    'test case 10'
		message: '74cb9381d89f5aa73368'
		digest:  '73d6fad1caaa75b43b21733561fd3958bdc555194a037c2addec19dc2d7a52bd'
	},
	SHA256TestCase{
		name:    'test case 11'
		message: '76ed24a0f40a41221ebfcf'
		digest:  '044cef802901932e46dc46b2545e6c99c0fc323a0ed99b081bda4216857f38ac'
	},
	SHA256TestCase{
		name:    'test case 12'
		message: '9baf69cba317f422fe26a9a0'
		digest:  'fe56287cd657e4afc50dba7a3a54c2a6324b886becdcd1fae473b769e551a09b'
	},
	SHA256TestCase{
		name:    'test case 13'
		message: '68511cdb2dbbf3530d7fb61cbc'
		digest:  'af53430466715e99a602fc9f5945719b04dd24267e6a98471f7a7869bd3b4313'
	},
	SHA256TestCase{
		name:    'test case 14'
		message: 'af397a8b8dd73ab702ce8e53aa9f'
		digest:  'd189498a3463b18e846b8ab1b41583b0b7efc789dad8a7fb885bbf8fb5b45c5c'
	},
	SHA256TestCase{
		name:    'test case 15'
		message: '294af4802e5e925eb1c6cc9c724f09'
		digest:  'dcbaf335360de853b9cddfdafb90fa75567d0d3d58af8db9d764113aef570125'
	},
	SHA256TestCase{
		name:    'test case 16'
		message: '0a27847cdc98bd6f62220b046edd762b'
		digest:  '80c25ec1600587e7f28b18b1b18e3cdc89928e39cab3bc25e4d4a4c139bcedc4'
	},
	SHA256TestCase{
		name:    'test case 17'
		message: '1b503fb9a73b16ada3fcf1042623ae7610'
		digest:  'd5c30315f72ed05fe519a1bf75ab5fd0ffec5ac1acb0daf66b6b769598594509'
	},
	SHA256TestCase{
		name:    'test case 18'
		message: '59eb45bbbeb054b0b97334d53580ce03f699'
		digest:  '32c38c54189f2357e96bd77eb00c2b9c341ebebacc2945f97804f59a93238288'
	},
	SHA256TestCase{
		name:    'test case 19'
		message: '58e5a3259cb0b6d12c83f723379e35fd298b60'
		digest:  '9b5b37816de8fcdf3ec10b745428708df8f391c550ea6746b2cafe019c2b6ace'
	},
	SHA256TestCase{
		name:    'test case 20'
		message: 'c1ef39cee58e78f6fcdc12e058b7f902acd1a93b'
		digest:  '6dd52b0d8b48cc8146cebd0216fbf5f6ef7eeafc0ff2ff9d1422d6345555a142'
	},
	SHA256TestCase{
		name:    'test case 21'
		message: '9cab7d7dcaec98cb3ac6c64dd5d4470d0b103a810c'
		digest:  '44d34809fc60d1fcafa7f37b794d1d3a765dd0d23194ebbe340f013f0c39b613'
	},
	SHA256TestCase{
		name:    'test case 22'
		message: 'ea157c02ebaf1b22de221b53f2353936d2359d1e1c97'
		digest:  '9df5c16a3f580406f07d96149303d8c408869b32053b726cf3defd241e484957'
	},
	SHA256TestCase{
		name:    'test case 23'
		message: 'da999bc1f9c7acff32828a73e672d0a492f6ee895c6867'
		digest:  '672b54e43f41ee77584bdf8bf854d97b6252c918f7ea2d26bc4097ea53a88f10'
	},
	SHA256TestCase{
		name:    'test case 24'
		message: '47991301156d1d977c0338efbcad41004133aefbca6bcf7e'
		digest:  'feeb4b2b59fec8fdb1e55194a493d8c871757b5723675e93d3ac034b380b7fc9'
	},
	SHA256TestCase{
		name:    'test case 25'
		message: '2e7ea84da4bc4d7cfb463e3f2c8647057afff3fbececa1d200'
		digest:  '76e3acbc718836f2df8ad2d0d2d76f0cfa5fea0986be918f10bcee730df441b9'
	},
	SHA256TestCase{
		name:    'test case 26'
		message: '47c770eb4549b6eff6381d62e9beb464cd98d341cc1c09981a7a'
		digest:  '6733809c73e53666c735b3bd3daf87ebc77c72756150a616a194108d71231272'
	},
	SHA256TestCase{
		name:    'test case 27'
		message: 'ac4c26d8b43b8579d8f61c9807026e83e9b586e1159bd43b851937'
		digest:  '0e6e3c143c3a5f7f38505ed6adc9b48c18edf6dedf11635f6e8f9ac73c39fe9e'
	},
	SHA256TestCase{
		name:    'test case 28'
		message: '0777fc1e1ca47304c2e265692838109e26aab9e5c4ae4e8600df4b1f'
		digest:  'ffb4fc03e054f8ecbc31470fc023bedcd4a406b9dd56c71da1b660dcc4842c65'
	},
	SHA256TestCase{
		name:    'test case 29'
		message: '1a57251c431d4e6c2e06d65246a296915071a531425ecf255989422a66'
		digest:  'c644612cd326b38b1c6813b1daded34448805aef317c35f548dfb4a0d74b8106'
	},
	SHA256TestCase{
		name:    'test case 30'
		message: '9b245fdad9baeb890d9c0d0eff816efb4ca138610bc7d78cb1a801ed3273'
		digest:  'c0e29eeeb0d3a7707947e623cdc7d1899adc70dd7861205ea5e5813954fb7957'
	},
	SHA256TestCase{
		name:    'test case 31'
		message: '95a765809caf30ada90ad6d61c2b4b30250df0a7ce23b7753c9187f4319ce2'
		digest:  'a4139b74b102cf1e2fce229a6cd84c87501f50afa4c80feacf7d8cf5ed94f042'
	},
	SHA256TestCase{
		name:    'test case 32'
		message: '09fc1accc230a205e4a208e64a8f204291f581a12756392da4b8c0cf5ef02b95'
		digest:  '4f44c1c7fbebb6f9601829f3897bfd650c56fa07844be76489076356ac1886a4'
	},
	SHA256TestCase{
		name:    'test case 33'
		message: '0546f7b8682b5b95fd32385faf25854cb3f7b40cc8fa229fbd52b16934aab388a7'
		digest:  'b31ad3cd02b10db282b3576c059b746fb24ca6f09fef69402dc90ece7421cbb7'
	},
	SHA256TestCase{
		name:    'test case 34'
		message: 'b12db4a1025529b3b7b1e45c6dbc7baa8897a0576e66f64bf3f8236113a6276ee77d'
		digest:  '1c38bf6bbfd32292d67d1d651fd9d5b623b6ec1e854406223f51d0df46968712'
	},
	SHA256TestCase{
		name:    'test case 35'
		message: 'e68cb6d8c1866c0a71e7313f83dc11a5809cf5cfbeed1a587ce9c2c92e022abc1644bb'
		digest:  'c2684c0dbb85c232b6da4fb5147dd0624429ec7e657991edd95eda37a587269e'
	},
	SHA256TestCase{
		name:    'test case 36'
		message: '4e3d8ac36d61d9e51480831155b253b37969fe7ef49db3b39926f3a00b69a36774366000'
		digest:  'bf9d5e5b5393053f055b380baed7e792ae85ad37c0ada5fd4519542ccc461cf3'
	},
	SHA256TestCase{
		name:    'test case 37'
		message: '03b264be51e4b941864f9b70b4c958f5355aac294b4b87cb037f11f85f07eb57b3f0b89550'
		digest:  'd1f8bd684001ac5a4b67bbf79f87de524d2da99ac014dec3e4187728f4557471'
	},
	SHA256TestCase{
		name:    'test case 38'
		message: 'd0fefd96787c65ffa7f910d6d0ada63d64d5c4679960e7f06aeb8c70dfef954f8e39efdb629b'
		digest:  '49ba38db85c2796f85ffd57dd5ec337007414528ae33935b102d16a6b91ba6c1'
	},
	SHA256TestCase{
		name:    'test case 39'
		message: 'b7c79d7e5f1eeccdfedf0e7bf43e730d447e607d8d1489823d09e11201a0b1258039e7bd4875b1'
		digest:  '725e6f8d888ebaf908b7692259ab8839c3248edd22ca115bb13e025808654700'
	},
	SHA256TestCase{
		name:    'test case 40'
		message: '64cd363ecce05fdfda2486d011a3db95b5206a19d3054046819dd0d36783955d7e5bf8ba18bf738a'
		digest:  '32caef024f84e97c30b4a7b9d04b678b3d8a6eb2259dff5b7f7c011f090845f8'
	},
	SHA256TestCase{
		name:    'test case 41'
		message: '6ac6c63d618eaf00d91c5e2807e83c093912b8e202f78e139703498a79c6067f54497c6127a23910a6'
		digest:  '4bb33e7c6916e08a9b3ed6bcef790aaaee0dcf2e7a01afb056182dea2dad7d63'
	},
	SHA256TestCase{
		name:    'test case 42'
		message: 'd26826db9baeaa892691b68900b96163208e806a1da077429e454fa011840951a031327e605ab82ecce2'
		digest:  '3ac7ac6bed82fdc8cd15b746f0ee7489158192c238f371c1883c9fe90b3e2831'
	},
	SHA256TestCase{
		name:    'test case 43'
		message: '3f7a059b65d6cb0249204aac10b9f1a4ac9e5868adebbe935a9eb5b9019e1c938bfc4e5c5378997a3947f2'
		digest:  'bfce809534eefe871273964d32f091fe756c71a7f512ef5f2300bcd57f699e74'
	},
	SHA256TestCase{
		name:    'test case 44'
		message: '60ffcb23d6b88e485b920af81d1083f6291d06ac8ca3a965b85914bc2add40544a027fca936bbde8f359051c'
		digest:  '1d26f3e04f89b4eaa9dbed9231bb051eef2e8311ad26fe53d0bf0b821eaf7567'
	},
	SHA256TestCase{
		name:    'test case 45'
		message: '9ecd07b684bb9e0e6692e320cec4510ca79fcdb3a2212c26d90df65db33e692d073cc174840db797504e482eef'
		digest:  '0ffeb644a49e787ccc6970fe29705a4f4c2bfcfe7d19741c158333ff6982cc9c'
	},
	SHA256TestCase{
		name:    'test case 46'
		message: '9d64de7161895884e7fa3d6e9eb996e7ebe511b01fe19cd4a6b3322e80aaf52bf6447ed1854e71001f4d54f8931d'
		digest:  'd048ee1524014adf9a56e60a388277de194c694cc787fc5a1b554ea9f07abfdf'
	},
	SHA256TestCase{
		name:    'test case 47'
		message: 'c4ad3c5e78d917ecb0cbbcd1c481fc2aaf232f7e289779f40e504cc309662ee96fecbd20647ef00e46199fbc482f46'
		digest:  '50dbf40066f8d270484ee2ef6632282dfa300a85a8530eceeb0e04275e1c1efd'
	},
	SHA256TestCase{
		name:    'test case 48'
		message: '4eef5107459bddf8f24fc7656fd4896da8711db50400c0164847f692b886ce8d7f4d67395090b3534efd7b0d298da34b'
		digest:  '7c5d14ed83dab875ac25ce7feed6ef837d58e79dc601fb3c1fca48d4464e8b83'
	},
	SHA256TestCase{
		name:    'test case 49'
		message: '047d2758e7c2c9623f9bdb93b6597c5e84a0cd34e610014bcb25b49ed05c7e356e98c7a672c3dddcaeb84317ef614d342f'
		digest:  '7d53eccd03da37bf58c1962a8f0f708a5c5c447f6a7e9e26137c169d5bdd82e4'
	},
	SHA256TestCase{
		name:    'test case 50'
		message: '3d83df37172c81afd0de115139fbf4390c22e098c5af4c5ab4852406510bc0e6cf741769f44430c5270fdae0cb849d71cbab'
		digest:  '99dc772e91ea02d9e421d552d61901016b9fd4ad2df4a8212c1ec5ba13893ab2'
	},
	SHA256TestCase{
		name:    'test case 51'
		message: '33fd9bc17e2b271fa04c6b93c0bdeae98654a7682d31d9b4dab7e6f32cd58f2f148a68fbe7a88c5ab1d88edccddeb30ab21e5e'
		digest:  'cefdae1a3d75e792e8698d5e71f177cc761314e9ad5df9602c6e60ae65c4c267'
	},
	SHA256TestCase{
		name:    'test case 52'
		message: '77a879cfa11d7fcac7a8282cc38a43dcf37643cc909837213bd6fd95d956b219a1406cbe73c52cd56c600e55b75bc37ea69641bc'
		digest:  'c99d64fa4dadd4bc8a389531c68b4590c6df0b9099c4d583bc00889fb7b98008'
	},
	SHA256TestCase{
		name:    'test case 53'
		message: '45a3e6b86527f20b4537f5af96cfc5ad8777a2dde6cf7511886c5590ece24fc61b226739d207dabfe32ba6efd9ff4cd5db1bd5ead3'
		digest:  '4d12a849047c6acd4b2eee6be35fa9051b02d21d50d419543008c1d82c427072'
	},
	SHA256TestCase{
		name:    'test case 54'
		message: '25362a4b9d74bde6128c4fdc672305900947bc3ada9d9d316ebcf1667ad4363189937251f149c72e064a48608d940b7574b17fefc0df'
		digest:  'f8e4ccab6c979229f6066cc0cb0cfa81bb21447c16c68773be7e558e9f9d798d'
	},
	SHA256TestCase{
		name:    'test case 55'
		message: '3ebfb06db8c38d5ba037f1363e118550aad94606e26835a01af05078533cc25f2f39573c04b632f62f68c294ab31f2a3e2a1a0d8c2be51'
		digest:  '6595a2ef537a69ba8583dfbf7f5bec0ab1f93ce4c8ee1916eff44a93af5749c4'
	},
	SHA256TestCase{
		name:    'test case 56'
		message: '2d52447d1244d2ebc28650e7b05654bad35b3a68eedc7f8515306b496d75f3e73385dd1b002625024b81a02f2fd6dffb6e6d561cb7d0bd7a'
		digest:  'cfb88d6faf2de3a69d36195acec2e255e2af2b7d933997f348e09f6ce5758360'
	},
	SHA256TestCase{
		name:    'test case 57'
		message: '4cace422e4a015a75492b3b3bbfbdf3758eaff4fe504b46a26c90dacc119fa9050f603d2b58b398cad6d6d9fa922a154d9e0bc4389968274b0'
		digest:  '4d54b2d284a6794581224e08f675541c8feab6eefa3ac1cfe5da4e03e62f72e4'
	},
	SHA256TestCase{
		name:    'test case 58'
		message: '8620b86fbcaace4ff3c2921b8466ddd7bacae07eefef693cf17762dcabb89a84010fc9a0fb76ce1c26593ad637a61253f224d1b14a05addccabe'
		digest:  'dba490256c9720c54c612a5bd1ef573cd51dc12b3e7bd8c6db2eabe0aacb846b'
	},
	SHA256TestCase{
		name:    'test case 59'
		message: 'd1be3f13febafefc14414d9fb7f693db16dc1ae270c5b647d80da8583587c1ad8cb8cb01824324411ca5ace3ca22e179a4ff4986f3f21190f3d7f3'
		digest:  '02804978eba6e1de65afdbc6a6091ed6b1ecee51e8bff40646a251de6678b7ef'
	},
	SHA256TestCase{
		name:    'test case 60'
		message: 'f499cc3f6e3cf7c312ffdfba61b1260c37129c1afb391047193367b7b2edeb579253e51d62ba6d911e7b818ccae1553f6146ea780f78e2219f629309'
		digest:  '0b66c8b4fefebc8dc7da0bbedc1114f228aa63c37d5c30e91ab500f3eadfcec5'
	},
	SHA256TestCase{
		name:    'test case 61'
		message: '6dd6efd6f6caa63b729aa8186e308bc1bda06307c05a2c0ae5a3684e6e460811748690dc2b58775967cfcc645fd82064b1279fdca771803db9dca0ff53'
		digest:  'c464a7bf6d180de4f744bb2fe5dc27a3f681334ffd54a9814650e60260a478e3'
	},
	SHA256TestCase{
		name:    'test case 62'
		message: '6511a2242ddb273178e19a82c57c85cb05a6887ff2014cf1a31cb9ba5df1695aadb25c22b3c5ed51c10d047d256b8e3442842ae4e6c525f8d7a5a944af2a'
		digest:  'd6859c0b5a0b66376a24f56b2ab104286ed0078634ba19112ace0d6d60a9c1ae'
	},
	SHA256TestCase{
		name:    'test case 63'
		message: 'e2f76e97606a872e317439f1a03fcd92e632e5bd4e7cbc4e97f1afc19a16fde92d77cbe546416b51640cddb92af996534dfd81edb17c4424cf1ac4d75aceeb'
		digest:  '18041bd4665083001fba8c5411d2d748e8abbfdcdfd9218cb02b68a78e7d4c23'
	},
	SHA256TestCase{
		name:    'test case 64'
		message: '5a86b737eaea8ee976a0a24da63e7ed7eefad18a101c1211e2b3650c5187c2a8a650547208251f6d4237e661c7bf4c77f335390394c37fa1a9f9be836ac28509'
		digest:  '42e61e174fbb3897d6dd6cef3dd2802fe67b331953b06114a65c772859dfc1aa'
	},
]

// long message test cases
const long_cases = [
	SHA256TestCase{
		name:    'test case 163'
		message: '451101250ec6f26652249d59dc974b7361d571a8101cdfd36aba3b5854d3ae086b5fdd4597721b66e3c0dc5d8c606d9657d0e323283a5217d1f53f2f284f57b85c8a61ac8924711f895c5ed90ef17745ed2d728abd22a5f7a13479a462d71b56c19a74a40b655c58edfe0a188ad2cf46cbf30524f65d423c837dd1ff2bf462ac4198007345bb44dbb7b1c861298cdf61982a833afc728fae1eda2f87aa2c9480858bec'
		digest:  '3c593aa539fdcdae516cdf2f15000f6634185c88f505b39775fb9ab137a10aa2'
	},
]

fn test_short_messages() {
	for c in short_cases {
		message := hex.decode(c.message)!

		actual_result := sum(message)

		actual_digest := actual_result.hex()
		assert actual_digest == c.digest, 'failed ${c.name}'
		// These intermediates are owned by this case.
		unsafe {
			actual_digest.free()
			actual_result.free()
			message.free()
		}
	}
}

fn test_long_messages() {
	for c in long_cases {
		message := hex.decode(c.message)!

		actual_result := sum(message)

		actual_digest := actual_result.hex()
		assert actual_digest == c.digest, 'failed ${c.name}'
		// These intermediates are owned by this case.
		unsafe {
			actual_digest.free()
			actual_result.free()
			message.free()
		}
	}
}

const seed = '6d1e72ad03ddeb5de891e572e2396f8da015d899ef0e79503152d6010a3fe691'

struct MonteTestCase {
	name   string
	count  int
	digest string
}

const monte_cases = [
	MonteTestCase{
		name:   'checkpoint 0'
		count:  0
		digest: 'e93c330ae5447738c8aa85d71a6c80f2a58381d05872d26bdd39f1fcd4f2b788'
	},
	MonteTestCase{
		name:   'checkpoint 1'
		count:  1
		digest: '2e78f8c8772ea7c9331d41ed3f9cdf27d8f514a99342ee766ee3b8b0d0b121c0'
	},
	MonteTestCase{
		name:   'checkpoint 2'
		count:  2
		digest: 'd6a23dff1b7f2eddc1a212f8a218397523a799b07386a30692fd6fe9d2bf0944'
	},
	MonteTestCase{
		name:   'checkpoint 3'
		count:  3
		digest: 'fb0099a964fad5a88cf12952f2991ce256a4ac3049f3d389c3b9e6c00e585db4'
	},
	MonteTestCase{
		name:   'checkpoint 4'
		count:  4
		digest: 'f9eba2a4cf6263826beaf6150057849eb975a9513c0b76ecad0f1c19ebbad89b'
	},
	MonteTestCase{
		name:   'checkpoint 5'
		count:  5
		digest: '3ddf05ba8dfec982451a3e9a97695ea9cdb7098c877d0c2cd2c64e58a87754d9'
	},
	MonteTestCase{
		name:   'checkpoint 6'
		count:  6
		digest: '2cc3fe501e3b2e33e60407b0a27025735dd04fd7623bb4fceeebae5cad67ad4b'
	},
	MonteTestCase{
		name:   'checkpoint 7'
		count:  7
		digest: 'c534802a459b40c792e1fa68e54ceab69e333fbeeecad65fb124d2f3cc1f1fc1'
	},
	MonteTestCase{
		name:   'checkpoint 8'
		count:  8
		digest: '8986e95d85e64822287c78cb7a714339431332182107109d57827776c6cc930e'
	},
	MonteTestCase{
		name:   'checkpoint 9'
		count:  9
		digest: '72361401c670d07f1151a95e2ee914665c2bdb1228581833c7dc53b89c01c927'
	},
	MonteTestCase{
		name:   'checkpoint 10'
		count:  10
		digest: '124c443bad9d955e084a3961b079c43c59b5e0d666af38f2f37846e85369a618'
	},
	MonteTestCase{
		name:   'checkpoint 11'
		count:  11
		digest: '81914b78674a2a6204eef78ff51369526bf0c2e121cd364eb40a8435479dda14'
	},
	MonteTestCase{
		name:   'checkpoint 12'
		count:  12
		digest: '8eac9d963b44021b70a527ea07420b03f51a998d0d6cb73ad4cb7fc688b4d174'
	},
	MonteTestCase{
		name:   'checkpoint 13'
		count:  13
		digest: '0427263b4dd3ebfcb7871939dbaca5ca94e794f748c02920c9759dfa554ea534'
	},
	MonteTestCase{
		name:   'checkpoint 14'
		count:  14
		digest: '3e9d754f2ec273b0056c2fcad2e891aaf9616fe74005d36cbf5ccba2e037b5b3'
	},
	MonteTestCase{
		name:   'checkpoint 15'
		count:  15
		digest: '986b6594ed96a819e49edb9f65db2ea52168973d7e18ae9e0b8869a8b5dd29a0'
	},
	MonteTestCase{
		name:   'checkpoint 16'
		count:  16
		digest: '117578126a35176a00f8c0cf999442df0890737be1880f06e6a7270959c114c6'
	},
	MonteTestCase{
		name:   'checkpoint 17'
		count:  17
		digest: 'fd7f5574788d8ef64b83333ffb62e4cd3311e638db0c514071c19b84e9117afe'
	},
	MonteTestCase{
		name:   'checkpoint 18'
		count:  18
		digest: '19db7ba6e3488a9e935af33ffb912d60c9d3b98a0be1d78e0b374dcb5274a7fb'
	},
	MonteTestCase{
		name:   'checkpoint 19'
		count:  19
		digest: '52519e6319505df7a9aa83778618ec10b78c5771bac50e8d3f59bc815dabfb1f'
	},
	MonteTestCase{
		name:   'checkpoint 20'
		count:  20
		digest: '434d7795fc7510af04b613e120f7f48e6d613ec056ae9fbc7c869b87c1dce63e'
	},
	MonteTestCase{
		name:   'checkpoint 21'
		count:  21
		digest: '020324de7f6763be57bc4a6a0960258ea401ffe40d68f854e82ccfa9e0612ff7'
	},
	MonteTestCase{
		name:   'checkpoint 22'
		count:  22
		digest: 'b87c7fd0ec4cd35fab077b64d00917ad06aaccb095bbe4603466644ce6cbce18'
	},
	MonteTestCase{
		name:   'checkpoint 23'
		count:  23
		digest: '01abbd12b2b476b2d540d0c47edcb56263ea658a8080a8f08dbb313942562f00'
	},
	MonteTestCase{
		name:   'checkpoint 24'
		count:  24
		digest: 'ce95bb2bf2d5c91402e13ed5271615607f39e0678aae776d18a78351b90b5838'
	},
	MonteTestCase{
		name:   'checkpoint 25'
		count:  25
		digest: 'b81af264b0bb485f6656be91478f7b96c324fe262fcc366d9ce3edd44ccb85d0'
	},
	MonteTestCase{
		name:   'checkpoint 26'
		count:  26
		digest: '9e2ad901200ca524c91373f7b5eda9cda142353e763862e350314f793a0b700d'
	},
	MonteTestCase{
		name:   'checkpoint 27'
		count:  27
		digest: 'dbfabc7124338d6845f083cb1bbdf7b4060274d8e0e98d08bb7ca3779059b45b'
	},
	MonteTestCase{
		name:   'checkpoint 28'
		count:  28
		digest: 'd93c2cd61f5476ea08d85f741720ab2ce5c4e38cd8254758238155fd68ea7723'
	},
	MonteTestCase{
		name:   'checkpoint 29'
		count:  29
		digest: '232d9c3b583e297439c859150738e1b1d530812d63a9a2c1cb8e40cb50a2f27b'
	},
	MonteTestCase{
		name:   'checkpoint 30'
		count:  30
		digest: '8b9c858bd135138d9023a0b5fcf3f12ebbc3b7f721ee0b44be1871187f21f506'
	},
	MonteTestCase{
		name:   'checkpoint 31'
		count:  31
		digest: '05cedbd568ce9adcf5022999b8f3a28995a910c572375186da5febd775d62b79'
	},
	MonteTestCase{
		name:   'checkpoint 32'
		count:  32
		digest: '24282cba8f5dfce7e423a103488a9a924080d549853c699159d27816dbdbe5d9'
	},
	MonteTestCase{
		name:   'checkpoint 33'
		count:  33
		digest: 'ba6e3c38128f93f288e781af8a13e7ce5120c2a43a6d1c0d4edc831247350079'
	},
	MonteTestCase{
		name:   'checkpoint 34'
		count:  34
		digest: '706fffec5b69f5ef5465b6a8663c302143af743c6b7cd5fec9f3fa9bf9b2e285'
	},
	MonteTestCase{
		name:   'checkpoint 35'
		count:  35
		digest: '6d32c55c005eea65dacdf0e90f436943d0d0acec3c2355c36e2df1a86d1a11a7'
	},
	MonteTestCase{
		name:   'checkpoint 36'
		count:  36
		digest: 'b353f425293db464ad814177ea9689f43054bcdbaf75675e918b78a82ca97a50'
	},
	MonteTestCase{
		name:   'checkpoint 37'
		count:  37
		digest: 'c3fa9993130b3c95d9aed30243ba902035933d18adf5e21d2567674769062e81'
	},
	MonteTestCase{
		name:   'checkpoint 38'
		count:  38
		digest: '1e77e07988ebd618740c2f89a7bcf0ae2542279ea8895b39aa70ba8bc37ee00f'
	},
	MonteTestCase{
		name:   'checkpoint 39'
		count:  39
		digest: '063927892a0b095be7d21987ff8157cd4c674c1cd01ab9f0834824e8efbcf938'
	},
	MonteTestCase{
		name:   'checkpoint 40'
		count:  40
		digest: 'f43054c280f05371cfbac776d43d6001f71350d898677f035aa8f7e5bd7b3fa3'
	},
	MonteTestCase{
		name:   'checkpoint 41'
		count:  41
		digest: '2427934b28c7a9c2b18a5b7e996351aa567523744f60d54dc35bbb61f56f6fd4'
	},
	MonteTestCase{
		name:   'checkpoint 42'
		count:  42
		digest: '3633976d174279161e13b49e5866c144ce8c1d17ec1901ad56a02c900273fe11'
	},
	MonteTestCase{
		name:   'checkpoint 43'
		count:  43
		digest: '5f9788660d82c80155a7fea91896be3be2eb6a7b2ce963f3804cd09da5ac0c8f'
	},
	MonteTestCase{
		name:   'checkpoint 44'
		count:  44
		digest: '097ef57de6df98c29346e67e7f676569ad402f7a1c88d1cf39ce2d44fd706f72'
	},
	MonteTestCase{
		name:   'checkpoint 45'
		count:  45
		digest: 'fedcc810c74706a27fc0b6663ab2f9de0761089682dff1279fcd91312af1b8e3'
	},
	MonteTestCase{
		name:   'checkpoint 46'
		count:  46
		digest: 'bd5d61fea8d23089f3f30266b1daa636a352e49476526e71cc0735cbd17054fe'
	},
	MonteTestCase{
		name:   'checkpoint 47'
		count:  47
		digest: '5ead027c03d7a55c17f0c783b6d77670cdb8942772077d09dff9a46ecd527bec'
	},
	MonteTestCase{
		name:   'checkpoint 48'
		count:  48
		digest: '7a06eeea07ca9eb94a98a5e9f00b7efd8de9843b6aa888822c3dccf803637732'
	},
	MonteTestCase{
		name:   'checkpoint 49'
		count:  49
		digest: '44b6a895058ed3f31a5549407af8f788631f8a6eb8c0a5f2e15facc9190b5672'
	},
	MonteTestCase{
		name:   'checkpoint 50'
		count:  50
		digest: 'f8a58bff4b54aaebe18fc3f0bb1d24974a125530756dd4a0f15628c35c02ea1c'
	},
	MonteTestCase{
		name:   'checkpoint 51'
		count:  51
		digest: '3bf2ae5408399aba59f42e5bed35a00d038fada16013ffa5da9e8b7207f6012c'
	},
	MonteTestCase{
		name:   'checkpoint 52'
		count:  52
		digest: '31d33c0275986b06f6dccf570d1064c7b36e1574cc4371d4bba2e55321d75397'
	},
	MonteTestCase{
		name:   'checkpoint 53'
		count:  53
		digest: 'bda59cbd65e87a57df3f03c89e4d9511de71da05e2eee0560948696b37615f8f'
	},
	MonteTestCase{
		name:   'checkpoint 54'
		count:  54
		digest: 'f431cc1817569e92c8ba11ec4741e6dd2e361156575af7b482587ed78e9fb7fe'
	},
	MonteTestCase{
		name:   'checkpoint 55'
		count:  55
		digest: '1b3b3789a32165f725167da6f5ef89d95de5992783961440fce67b66c3351ea6'
	},
	MonteTestCase{
		name:   'checkpoint 56'
		count:  56
		digest: 'c9873a09c079ca7f477b5601519ce51896c2a35a28fe05fe8b13e990813c6634'
	},
	MonteTestCase{
		name:   'checkpoint 57'
		count:  57
		digest: 'fb16cc865ddcf513be298c7d514033ab3fae7a80b285d2b43e82363342e498f4'
	},
	MonteTestCase{
		name:   'checkpoint 58'
		count:  58
		digest: 'ebaebc261b327f8be24026e32099a6b15927c54dbe390b72756f3f6362ea3b3a'
	},
	MonteTestCase{
		name:   'checkpoint 59'
		count:  59
		digest: 'ae5a4fdc779d808ba898966c8c14a6c9894107ef3e1d680f6ae37e95cb7e1b67'
	},
	MonteTestCase{
		name:   'checkpoint 60'
		count:  60
		digest: '5a4a67451c197b038c540878b6e7bc6fce3eea9c95795d611359703d6cc7ca02'
	},
	MonteTestCase{
		name:   'checkpoint 61'
		count:  61
		digest: 'efb075aa051070a6b2303e026f81a5262a6e64eabb270ec5e13fc6efa3529f6f'
	},
	MonteTestCase{
		name:   'checkpoint 62'
		count:  62
		digest: '8ff3df1a5cd0840bce61520f1e5645ce272a37b884c1750c69a957134c1a20d2'
	},
	MonteTestCase{
		name:   'checkpoint 63'
		count:  63
		digest: '8fbd86567c20dc3ea9948dd5ea6f5204028c4ba258c35052994e7c86de2d7701'
	},
	MonteTestCase{
		name:   'checkpoint 64'
		count:  64
		digest: '670559572a74e9af0513a3f9243bfbfd5805b837705faedc3c480d67a92bc124'
	},
	MonteTestCase{
		name:   'checkpoint 65'
		count:  65
		digest: 'ef2ad8656fac9c593d301fcfac77a7815d50b42526d3a44e1573316a25b05904'
	},
	MonteTestCase{
		name:   'checkpoint 66'
		count:  66
		digest: 'a3484a7a6cb5c941e15346a3ac4e09e99a5189cc96a87104d196af3c43cf995e'
	},
	MonteTestCase{
		name:   'checkpoint 67'
		count:  67
		digest: '966851a0ef41f8d8ff970f4340a8dae8eec4f1999f5fd4f6cbcfa372fbf85495'
	},
	MonteTestCase{
		name:   'checkpoint 68'
		count:  68
		digest: '8e1559cd4431febfa15662a2ccf2cac82f5401b2657551480bb0e3dd2111032c'
	},
	MonteTestCase{
		name:   'checkpoint 69'
		count:  69
		digest: '5f535e2e7351cb8caf0070166218238a843c17472cea2f5911008be5d7fd6ba2'
	},
	MonteTestCase{
		name:   'checkpoint 70'
		count:  70
		digest: '86ac4ea15f10c264b158058f5c13a36a87ac72f840071bbc45399b36823a5709'
	},
	MonteTestCase{
		name:   'checkpoint 71'
		count:  71
		digest: '5c0d3fe289b2aac7d1bbaf57f4154b8d10875cffc9d8bd2402255ed1615f1d5f'
	},
	MonteTestCase{
		name:   'checkpoint 72'
		count:  72
		digest: 'd7d808366d0c8b76ce3e7ab80ea11b4e2f8758f9ff404a3aafbf5b0cc191adcb'
	},
	MonteTestCase{
		name:   'checkpoint 73'
		count:  73
		digest: 'e0768536856d1d7399667d6fd2c32f72416eeea1c40a313ee6edc910a5c3b786'
	},
	MonteTestCase{
		name:   'checkpoint 74'
		count:  74
		digest: 'd670923731b3e598f5c4db4c7e57fe2275cc6c49b4bf67cb91d520846aec256e'
	},
	MonteTestCase{
		name:   'checkpoint 75'
		count:  75
		digest: '2cb0bdcc305ef3b3d6b7265ab62bee555c524102679da122424713a9a01d69f6'
	},
	MonteTestCase{
		name:   'checkpoint 76'
		count:  76
		digest: '5acdc323fe067a4b915ee521ac8eb81bcff4e205d53e4e7f9a69d436035cc5ad'
	},
	MonteTestCase{
		name:   'checkpoint 77'
		count:  77
		digest: 'e634c43558d12c2a8710f2d6f10a86411cfad5a014e6b6cc159733c8ccece283'
	},
	MonteTestCase{
		name:   'checkpoint 78'
		count:  78
		digest: '4a05f4bc3fcaf50e6d0916d7e7024b0ed22e9a3c413ff4bbcc0922d2326dcf6e'
	},
	MonteTestCase{
		name:   'checkpoint 79'
		count:  79
		digest: '17c9d6029e15d3fd84e6809c5ef8a279a040f49ada91601a3ba4572cef7c08bd'
	},
	MonteTestCase{
		name:   'checkpoint 80'
		count:  80
		digest: '1f21e137da2427536758409f3fbf5842589c5f587f0b9d2d10430f840faaaf45'
	},
	MonteTestCase{
		name:   'checkpoint 81'
		count:  81
		digest: 'e3d38cff8a8d7fc00693dca5e37b03e7b10dafe4926023e26d937106ddac6a78'
	},
	MonteTestCase{
		name:   'checkpoint 82'
		count:  82
		digest: 'cd749eb05c67038fe837910310b3b4cdda190f6235fa970602f865bec1b61a1b'
	},
	MonteTestCase{
		name:   'checkpoint 83'
		count:  83
		digest: 'd596ccddea01b4ae29b68b0e8a191007f0c89a1016c380b49786f2d4fac4c43d'
	},
	MonteTestCase{
		name:   'checkpoint 84'
		count:  84
		digest: 'cbccb1ff23e33c59dc4c858093c9e215c3759acfe6bc84ff75940b59b25a4e40'
	},
	MonteTestCase{
		name:   'checkpoint 85'
		count:  85
		digest: '7214c134e9a963d6c43969d3ef44ece825dd9cf35bda5fcce92a6b9d0d3fd1b8'
	},
	MonteTestCase{
		name:   'checkpoint 86'
		count:  86
		digest: 'aceaf5b775779621319f9ab5d4d370a3359cd6553ed2328cdc9dbab5b68840fa'
	},
	MonteTestCase{
		name:   'checkpoint 87'
		count:  87
		digest: 'e8123acb0a2fb62978d3811b31676975542993932108ab14d487ad7875ddef72'
	},
	MonteTestCase{
		name:   'checkpoint 88'
		count:  88
		digest: '660202a436fb05c3d59be699734e77c9750c906c8597ca213d064853ecf8c9f3'
	},
	MonteTestCase{
		name:   'checkpoint 89'
		count:  89
		digest: '4752b0a5ec3f1fb295d5bfa98fa63a0ba38a02a4c1e1f73b0c4d4e88a07e0317'
	},
	MonteTestCase{
		name:   'checkpoint 90'
		count:  90
		digest: '1e24f1467c36b051af3241fcf8c2c868b86dcb8e4669931878018e9914129b42'
	},
	MonteTestCase{
		name:   'checkpoint 91'
		count:  91
		digest: 'd1c3efc99d9487e147282d811ab932d4a24362d09ac909f4854e783887068891'
	},
	MonteTestCase{
		name:   'checkpoint 92'
		count:  92
		digest: '7dc455cf6f8b2042b6f0f368c44f18a080e5d3912ce3cdaf7142bd61ae50d02e'
	},
	MonteTestCase{
		name:   'checkpoint 93'
		count:  93
		digest: '4b991c15789084eb1d6c1d7ce8f0928df4d3931c0c22c571f375849b9a6c2b71'
	},
	MonteTestCase{
		name:   'checkpoint 94'
		count:  94
		digest: '8b78f95a007cfb0bd054a1f5d962cd8d927665f79a5ce9e0fc31105e57b8460b'
	},
	MonteTestCase{
		name:   'checkpoint 95'
		count:  95
		digest: 'bf305423849cf773fc54206d8ae3c000c3e8b359cba8364581d1f91b0a201032'
	},
	MonteTestCase{
		name:   'checkpoint 96'
		count:  96
		digest: '47006af96cff3843d3ed53bdedb167490d7bfefd93ae3e9ef473cb53aa840fc0'
	},
	MonteTestCase{
		name:   'checkpoint 97'
		count:  97
		digest: 'c53cf5026162021fd2345dbad7c53d3a3df47b5bdff8cd34a0ccfee06dbb7328'
	},
	MonteTestCase{
		name:   'checkpoint 98'
		count:  98
		digest: '3326899b575f93cdaff757f8ab7c3996a2fe930450d5002d4575f4e4cc4b4360'
	},
	MonteTestCase{
		name:   'checkpoint 99'
		count:  99
		digest: '6a912ba4188391a78e6f13d88ed2d14e13afce9db6f7dcbf4a48c24f3db02778'
	},
]

fn test_monte_messages() {
	initial_seed := hex.decode(seed)!
	digest_size := initial_seed.len
	last_digest := 2 * digest_size
	mut message := []u8{len: 3 * digest_size}
	// Finalization writes into the last third of the message without resizing it.
	mut latest := unsafe { message[last_digest..] }
	copy(mut latest, initial_seed)
	// The message now owns a copy of the initial seed.
	unsafe { initial_seed.free() }
	mut digest := new()
	defer {
		// The test owns the digest state and message buffer.
		unsafe {
			digest.free()
			message.free()
		}
	}

	for c in monte_cases {
		copy(mut message[..digest_size], latest)
		copy(mut message[digest_size..last_digest], latest)

		for _ in 0 .. 1000 {
			digest.reset()
			digest.write(message)!
			// The digest has consumed the message. Shift its last two digests down,
			// then write the new digest directly into the vacated slot.
			copy(mut message, message[digest_size..])
			digest.checksum_into(mut latest)
		}

		actual := latest.hex()
		assert actual == c.digest, 'failed ${c.name}'
		// Only the formatted checkpoint string belongs to this iteration.
		unsafe { actual.free() }
	}
}

fn test_digest_free_releases_the_state() {
	$if prealloc {
		// `free` does not release memory there.
		return
	}
	mut d := new()
	d.write('abc'.bytes())!
	unsafe { d.free() }
	assert d.x.cap == 0
	assert d.h.cap == 0
}

// Each write starts at a different place in the block, and can span several blocks.
fn test_write_in_parts_gives_the_same_sum() {
	data := []u8{len: 4 * chunk + 3, init: u8(index * 5 + 1)}
	expected := sum256(data)
	sizes := [0, 1, chunk - 1, chunk, chunk + 1, 2 * chunk, 2 * chunk + 1]
	for first in sizes {
		for second in sizes {
			if first + second > data.len {
				continue
			}
			mut d := new()
			assert d.write(data[..first])! == first
			assert d.write(data[first..first + second])! == second
			d.write(data[first + second..])!
			assert d.sum([]) == expected, '${first}, ${second}'
		}
	}
}
