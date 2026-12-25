// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module sha512

import crypto
import encoding.binary
import encoding.hex
import hash

// verify sha512.Digest implements hash.Hash
fn test_digest_implements_hash() {
	get_digest := fn () hash.Hash {
		return new()
	}
	mut digest := get_digest()
	assert digest.size() == size
	// This test owns the digest and has finished using it.
	unsafe { digest.free() }
}

const final_result = '4143e55fcba7e39b20f62a1368e5eb28f64a8859458886117ac66027832e0f9f5263daec688c439d2d0fa07059334668d39e59543039703dbb7e03ec9da7f8d7'

fn test_crypto_sha512() {
	assert sum512('This is a sha512 checksum.'.bytes()).hex() == final_result
}

fn test_crypto_sha512_writer() {
	mut digest := new_digest(.sha512)
	digest.write('This is a'.bytes()) or { assert false }
	digest.write(' sha512 checksum.'.bytes()) or { assert false }
	// mut sum := digest.checksum()
	mut sum := digest.sum([])
	assert sum.hex() == final_result
	sum = digest.sum([])
	assert sum.hex() == final_result
}

fn test_crypto_sha512_writer_reset() {
	mut digest := new_digest(.sha512)
	digest.write('This is a'.bytes()) or { assert false }
	digest.write(' sha512 checksum.'.bytes()) or { assert false }
	_ = digest.sum([])
	digest.reset()
	digest.write('This is a'.bytes()) or { assert false }
	digest.write(' sha512 checksum.'.bytes()) or { assert false }
	sum := digest.sum([])
	assert sum.hex() == final_result
}

fn test_crypto_sha512_384() {
	data := 'example bytes'.bytes()
	sum384 := sum384(data)
	expected := '8004e0038985a2d4dc40802b149f02cdd5868eaa58d87fae02f0cce2a3b566a6af63e34b11d5ba88c6035b96e587a6d6'
	assert sum384.hex() == expected

	mut d := new384()
	d.write(data) or { assert false }
	sum := d.sum([])
	assert sum.hex() == expected

	d.reset()
	d.write(data) or { assert false }
	chksum := d.sum([])
	assert chksum.hex() == expected
}

fn test_crypto_sha512_224() {
	data := 'example bytes'.bytes()
	sum512_224 := sum512_224(data)
	expected := '2bcbe17a1c3cb7b2b8b75c3118ed8525b6a4c505f2e59f3dc5dfe462'
	assert sum512_224.hex() == expected

	mut d := new512_224()
	d.write(data) or { assert false }
	sum := d.sum([])
	assert sum.hex() == expected

	d.reset()
	d.write(data) or { assert false }
	chksum := d.sum([])
	assert chksum.hex() == expected
}

fn test_crypto_sha512_256() {
	data := 'example bytes'.bytes()
	sum512_256 := sum512_256(data)
	expected := '984512a8f874623cf1e2d5bd85c7d1240214163db0ebd0919922768f94879563'
	assert sum512_256.hex() == expected

	mut d := new512_256()
	d.write(data) or { assert false }
	sum := d.sum([])
	assert sum.hex() == expected

	d.reset()
	d.write(data) or { assert false }
	chksum := d.sum([])
	assert chksum.hex() == expected
}

fn new_variant(i int) &Digest {
	return match i {
		0 { new() }
		1 { new384() }
		2 { new512_224() }
		else { new512_256() }
	}
}

fn sum_variant(i int, data []u8) []u8 {
	return match i {
		0 { sum512(data) }
		1 { sum384(data) }
		2 { sum512_224(data) }
		else { sum512_256(data) }
	}
}

fn test_checksum_into_matches_sum() {
	guard := [u8(0xaa), 0xaa, 0xaa]!
	// Each prefix check compares against the same read-only guard bytes.
	guard_bytes := unsafe { (&guard[0]).vbytes(guard.len) }
	input := []u8{len: 299, init: u8(index * 7 + 1)}
	defer {
		// The input buffer belongs to this test.
		unsafe { input.free() }
	}
	for v in 0 .. 4 {
		mut d := new_variant(v)
		digest_len := d.size()
		// A longer buffer keeps its bytes after the checksum.
		mut out := []u8{len: digest_len + 3, init: 0xaa}
		defer {
			// Release the state and buffer after this variant's checks.
			unsafe {
				d.free()
				out.free()
			}
		}
		for n in 0 .. input.len + 1 {
			data := input[..n]
			d.reset()
			d.write(data)!
			d.checksum_into(mut out)
			assert out[..digest_len] == sum_variant(v, data), 'n=${n} variant=${v}'
			assert out[digest_len..] == guard_bytes
		}
	}
}

fn test_copy_from() {
	data := 'The quick brown fox jumps over the lazy dog, again and again and again. '.repeat(3).bytes()
	unrelated := 'unrelated'.bytes()
	for v in 0 .. 4 {
		expected := sum_variant(v, data)
		for split in [0, 1, 111, 112, 127, 128, 129, data.len] {
			mut src := new_variant(v)
			src.write(data[..split])!
			// `dst` starts as another variant, with unrelated data in it
			mut dst := new_variant((v + 1) % 4)
			dst.write(unrelated)!
			dst.copy_from(src)
			dst.write(data[split..])!
			mut out := []u8{len: dst.size()}
			dst.checksum_into(mut out)
			assert out == expected, 'split=${split} variant=${v}'
			// `src` is not changed by copy_from
			assert src.sum([]) == sum_variant(v, data[..split])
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
	for variant in [crypto.Hash.sha512, .sha384, .sha512_224, .sha512_256]! {
		mut digest := new_digest(variant)
		mut reference := new_digest(variant)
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
			padded_len := if remainder + 1 + 16 <= chunk { chunk } else { 2 * chunk }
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
				assert digest.h == reference.h, 'base=${base} remainder=${remainder} variant=${variant}'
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
// For SHA512_256, the test vectors come from:
//     SHA512_256ShortMsg.rsp

// This structure deals with short message tests
struct SHA512_256TestCase {
	name    string
	message string
	digest  string
}

// short message test cases
const sha512_256_short_cases = [
	SHA512_256TestCase{
		name:    'test case 0'
		message: ''
		digest:  'c672b8d1ef56ed28ab87c3622c5114069bdd3ad7b8f9737498d0c01ecef0967a'
	},
	SHA512_256TestCase{
		name:    'test case 1'
		message: 'fa'
		digest:  'c4ef36923c64e51e875720e550298a5ab8a3f2f875b1e1a4c9b95babf7344fef'
	},
	SHA512_256TestCase{
		name:    'test case 2'
		message: '74e4'
		digest:  '0c994228b8d3bd5ea5b5259157a9bba7a193118ad22817e6fbed2df1a32a4148'
	},
	SHA512_256TestCase{
		name:    'test case 3'
		message: '6f63b4'
		digest:  'a9e2427cec314b2814aaba87039485fc8d3ade992fa1d9acbb7f6769460a7317'
	},
	SHA512_256TestCase{
		name:    'test case 4'
		message: '2bf98e7f'
		digest:  '97d455e6881adbb8bf26ddc3ef120df4abb330adf8ed2ac7a4b6cce4a1727068'
	},
	SHA512_256TestCase{
		name:    'test case 5'
		message: '77d2ee3fd1'
		digest:  '329d0ae26df3646fb7db0b322cf1f3488d5381f66eb376fee40f0596d6d9dc4b'
	},
	SHA512_256TestCase{
		name:    'test case 6'
		message: '7dae8fc020d9'
		digest:  '447044f03bc30e2caa245d26ce4c72c1454f708cfcd9a215841a88cf5ecd2095'
	},
	SHA512_256TestCase{
		name:    'test case 7'
		message: '5b48b8b01a59d5'
		digest:  '1a86b4d34cd104c13b5b8d419784ce4c6d35594f2a9300e81468f4dc0634832a'
	},
	SHA512_256TestCase{
		name:    'test case 8'
		message: 'b4e2e8501f54be91'
		digest:  'd25265bf9cbc0dd2f108a2f5e8f69db7d15e5b8fe9100fe887dae20b6e054fe8'
	},
	SHA512_256TestCase{
		name:    'test case 9'
		message: '901db0f70f2d10626a'
		digest:  'f84ce7a760c85e67872ffca1722b1b7741032d9139211077f963a32d9f84771b'
	},
	SHA512_256TestCase{
		name:    'test case 10'
		message: 'f24d98591ee3c732a172'
		digest:  'da234c1d6d18ad8f53070e4e5b9cff75385c13f3e44b014fc45c3509d0d06adb'
	},
	SHA512_256TestCase{
		name:    'test case 11'
		message: 'bfb272537f021ade9bb330'
		digest:  '7c49a59a3c3fd8e24de85854f68a3b7ec60c2031742a9a2dabf49199d88c2db5'
	},
	SHA512_256TestCase{
		name:    'test case 12'
		message: '0a5f7424babb5cb85715fb17'
		digest:  '5cd40c51502600f3a0eec7b3a3addbf6672eeecc50b3de2fd86dd1c0a47e8a3f'
	},
	SHA512_256TestCase{
		name:    'test case 13'
		message: '57a10308aa2060aecad05adb2d'
		digest:  'a5208ece1de1342d02ea9ab7cfe537a2c81fa0eaedb427a7b3cb6c291959a6a8'
	},
	SHA512_256TestCase{
		name:    'test case 14'
		message: '5e4674e97a257c231d8e91391d0a'
		digest:  'a88d7cbb6e31e87a6c99734f599d1588cb9439979b8210800eca0aa2067cd556'
	},
	SHA512_256TestCase{
		name:    'test case 15'
		message: 'ba10b0da70e2a017cdc63f996dbc1b'
		digest:  'f8a5aa22937453719eb40b1dcf68a346e202ba225f4d7acc87e5a736abed3423'
	},
	SHA512_256TestCase{
		name:    'test case 16'
		message: 'a3481996c109c9efb6692b82173921b6'
		digest:  'fba0f0813ca5c513d0b547419a15e27a7097d3eb280a298c1c693b55e03d2d2c'
	},
	SHA512_256TestCase{
		name:    'test case 17'
		message: '0877c20cddcc86b833f7bc2dcf7a709a2e'
		digest:  'f4c3a2604e2725e4d179edd1b445ba489979f4ea5937e0c6b20b422c720d8bfa'
	},
	SHA512_256TestCase{
		name:    'test case 18'
		message: '69445bd12f022f6a669bebe0467729f4dc7c'
		digest:  '26bf709b3474554ab8dd12d9524faca43034118bd955fc52cb1f355c6df22391'
	},
	SHA512_256TestCase{
		name:    'test case 19'
		message: 'f751f428a0af0b90a912a3be78daf12a765b43'
		digest:  '5e0f8a8739f556daba4da4e861f39d1edaaece0204963942a4e66a11ec1fcf13'
	},
	SHA512_256TestCase{
		name:    'test case 20'
		message: '19829a8c723c58ca9580cdf0dad2b6d38cdf60a5'
		digest:  '3aa791b396ab81df9107278b8dd1c46ee57579db4cf5f9b83c54b37b0a601fc9'
	},
	SHA512_256TestCase{
		name:    'test case 21'
		message: 'ae43132ac30de180c24dadb88602caea91366b8e51'
		digest:  'b9f0141ba006a3983972dbaa5e2bfe7152e38110e02475f03d84b0a3c743cda9'
	},
	SHA512_256TestCase{
		name:    'test case 22'
		message: '8d2782a7843aa477b8f3bca9f9f2bafb5813db4c8c43'
		digest:  '5424b31989031809b5fc8969b7c48b5dc0c233fc34ffb5b223cd5f3a9712a8d6'
	},
	SHA512_256TestCase{
		name:    'test case 23'
		message: '72321fffd7918d4f5cea105cb0b884a2356af11ebe1267'
		digest:  '17e3fb33e7f85b1ad5634fbbce9b5f9909f3329f4d74acad3dd0941c1531cf54'
	},
	SHA512_256TestCase{
		name:    'test case 24'
		message: 'a7efce3e31433fe68d75145d84bb02960fb968871a3c2f7f'
		digest:  '8ff0be0601e3ae9290715aed30634b13b8eb6f3c8b3294ee9b1fc342c260313e'
	},
	SHA512_256TestCase{
		name:    'test case 25'
		message: 'd4d022cf90e6437aa0bfdb89284244c16dee0b488bc345ab66'
		digest:  'cb3a62feb0484be0ff9b56ea92414c7083f2b5776e883508b3a61e57305ee83c'
	},
	SHA512_256TestCase{
		name:    'test case 26'
		message: '95de55287ad3cff69efec6e97c812456e47be25e433470c3259b'
		digest:  '41c7027d16e37259645d0173c86141f38d808e9e27dc2dfeeaf335ed7c99490c'
	},
	SHA512_256TestCase{
		name:    'test case 27'
		message: '63d8cfd72768c44920d7b015460489ad578c063be19053889cb809'
		digest:  '876e59c8a64faf9d665f7cde5d42fbb331ba818ddcd284491ac51ed50e1613be'
	},
	SHA512_256TestCase{
		name:    'test case 28'
		message: 'bd2c5a9116bf0d75b3498ce2ee4ba2868e06e0c047ec40b181540896'
		digest:  'eb537df04d512c2fc844020f8ff32e043c04614b88cea0a4e05e0ff32ccffa06'
	},
	SHA512_256TestCase{
		name:    'test case 29'
		message: '37a45643a280a9d1a1c83e094e01173acd8aa16825252dee4eb3a3678c'
		digest:  '80bca5ba3e632e8bad1589cd02d75d7d3e6a1aa9ff64c2b982d572f3d00d947d'
	},
	SHA512_256TestCase{
		name:    'test case 30'
		message: 'a7be84014e8d09d8d51657789c07f29f7da49c5b5c0f836fffc6baf8206d'
		digest:  'c575b2ba075a63c4540084493636deabe9b8df61952f071559394d4dab810e08'
	},
	SHA512_256TestCase{
		name:    'test case 31'
		message: '93c45fb91dcba420820bd3fee334b48fdf7b73d7b431ebdba79b2310a7fe19'
		digest:  '98151839b8f3574e0a0b9f19e84afeb1c620fb2dcef248149c00613233337997'
	},
	SHA512_256TestCase{
		name:    'test case 32'
		message: '1b77c8dcfd2fc4b54617054fa6b14d6e9d09ce9185a34a7fd2b27923998aab99'
		digest:  '683b486861e598dabba740ac919522cf3b609c18205b6beca4ccbe6b0f6dc6db'
	},
	SHA512_256TestCase{
		name:    'test case 33'
		message: '8d5cb933401b35dc34b15de0f5474d3c9b6aeb9057531b7f4b6b32599f0eaef7d1'
		digest:  '16c523d2b8830ea90dd6b6b1ca49e4b51673006ca30ff47a4dcd4e7b35ad4f62'
	},
	SHA512_256TestCase{
		name:    'test case 34'
		message: 'd6a66d66bf546b97ebd033cbed3504931e45296334ae28f4178d3de6f03106aa8221'
		digest:  '3f607a5c7aef13fe98dc9f6b6a4b52979e7c68781ef5e12f69ded20c497eda47'
	},
	SHA512_256TestCase{
		name:    'test case 35'
		message: 'ce885ffb340fd7a43e2150699b3f98ef334270036794ec759aa01d29f087ed6b551549'
		digest:  '1071f8b57328b767209c15a43e1d8452763865ac93d58f93c840876c1a5b21e0'
	},
	SHA512_256TestCase{
		name:    'test case 36'
		message: 'f2c28d685486be99afe87bf90c9f309357b44f60b688446a1918aa321180bf4fe5be1559'
		digest:  '35bd192cc10fa24bd7954e0e0ee20c09440efc6416e94ca25a47e765bf32ef1d'
	},
	SHA512_256TestCase{
		name:    'test case 37'
		message: '96e8e30c75fec82bef4de7ec8e053ea661cb72bc4eb9c1c1aaa638df07a826794dd8d00f0d'
		digest:  'b556798f76ef742cc1eb5d10732a925fd8208b4f079a6c0e1fe0d92fd87564a5'
	},
	SHA512_256TestCase{
		name:    'test case 38'
		message: '2915c9b58835f0ec1e011fe5e6db40ae3ef3d890e268934d1bb024a634394b202e503708b543'
		digest:  '3868885b4e3ae2172305acaad25ffe9094c72348ee9d7b0acc20029e26a7d013'
	},
	SHA512_256TestCase{
		name:    'test case 39'
		message: '673ccce2807cb47622b7e09ee8efd812b44faeef436c301505cc63cd2ca52db003e652c4827ba2'
		digest:  'c7752098c3b5fcea98425a180a5c96146b443aa8d76a0c79fdcf3716bdd2b906'
	},
	SHA512_256TestCase{
		name:    'test case 40'
		message: 'c1a6ac69f48008db50958665df9d911b78dfe519d9f34366f6cd691f90f741d1081e592676d093c4'
		digest:  'bd18af5b2b24d769eade525c8fcd535212abf8e5df180d7f3e3d023033fce192'
	},
	SHA512_256TestCase{
		name:    'test case 41'
		message: '3cd123ae7bfd2b31613ecc5ee8b86e8e59a52ff46aeb2bcfa9f4fbe41eba7b2c2c21d0cab98aaa3f8f'
		digest:  '7ce19714e1d3be680dde0e919d90157aabca76439df8f0979d19b3a686df6b28'
	},
	SHA512_256TestCase{
		name:    'test case 42'
		message: 'a52dde5aea1f04399c5d91fb5c4e62da06b73a5d9bdc5a927fe85298e58e166187f154b69ac1057c01a7'
		digest:  '035d362a4265031434c3aa153ab4aef6b00d5176227197430bb62884a085c5fe'
	},
	SHA512_256TestCase{
		name:    'test case 43'
		message: '381906808394c5f9385a06bc9b6e528095e6f6ac07f0fc755e13594768b7686766e897d662576178c2a17c'
		digest:  '22ea5298af2aa311a5b53f8b2838dfc008ae470bf96d2bb6794735ea72108879'
	},
	SHA512_256TestCase{
		name:    'test case 44'
		message: 'a04a5d5d613d23703ab8dd0093d354829c5449823bcf09eb49124183fdc014b5a83b6b93a3c78c1b86edefb9'
		digest:  '8ae688d5e9d0de9de834befe5c0829644def9c5da71ae0da4f79d1890487e25b'
	},
	SHA512_256TestCase{
		name:    'test case 45'
		message: '175e1059931a94e6e37ea53c87e3c71d46be2f410b2131f8f285f810a3c679f9df6fa9275838eeb8c6cdd45737'
		digest:  '5641036ef6221e08e3c795b2ad566aac9a69f85df1a8d35b3ea2b780ced33421'
	},
	SHA512_256TestCase{
		name:    'test case 46'
		message: '3ce38a2e287fda13384cb306237e8c74357848818d340a9488e64a157ddc2975aba9016f6f82418ebbe878f0c388'
		digest:  'bc2041029b16895afb1f59f7280f8a8f09be5dd241c675343f7ad8d75b834b75'
	},
	SHA512_256TestCase{
		name:    'test case 47'
		message: '9628a195ca6e708cfccf9f434dbe6c5105327f0f28ee1cfd4a069d62a39f203366f67d364fa47b677b20439b7d8514'
		digest:  'df6d891d2c204354b827f530c54652940cb483f58d6b433973752c1fd1d2f84d'
	},
	SHA512_256TestCase{
		name:    'test case 48'
		message: 'd85bdb2df5d72f2190e4b3d4fa5b6d848a088bfcf0af52b8c64c584a689ff3fc06e8f1b7f7f0892350489210b6d5f315'
		digest:  'eb2681edf92a1f5559d10177110ad21ffd3fc1296e3cc83ece32e42f56ef7ded'
	},
	SHA512_256TestCase{
		name:    'test case 49'
		message: 'd078a5dc6ec589117119ba3cfb9b11de57fccb563bade8b34a4fd2c7dd6b3f7c0363586cc7a81babb12efee78f1dd5b474'
		digest:  '0fc7046f02d070642d821c746785f209bb332690bb34335e6c6428051793e1a9'
	},
	SHA512_256TestCase{
		name:    'test case 50'
		message: 'b7ae6037d9b452994fb755aa0cf57fbc687298060a471f9b0c3d8e9d5a9ae0ad5b3b4fa7d4e3628c09d327c0259bbd76db2f'
		digest:  'cd1040a0d94382a6446a691c0a07c4f643edc11e3103e343608603b5bd101be3'
	},
	SHA512_256TestCase{
		name:    'test case 51'
		message: '62f016dfc38a4c70b7f95d669e2d475704909e13c997d3da7e96b6cd11d83aa3adef789ddc49f7bcef042b319f033b15f44208'
		digest:  '8aee50572b6b155cf40d6ed6c738bdbcaff2ade09bd4d8bc9c2f9a673373c44f'
	},
	SHA512_256TestCase{
		name:    'test case 52'
		message: 'be890898b03f7cb52a9d4300ac2e8a80715102b1538fe37ce92c3165f2fc3e07f67870bd2a1144a395c593bd71ef1475d463234b'
		digest:  'ad156f2f416cceeb9a6a2520e79bba5295b584c59606fbdfda6ed13ed9d99af0'
	},
	SHA512_256TestCase{
		name:    'test case 53'
		message: 'c12149eed4113efa31bb3c4b9aa933639a0e1ca716062ebe251e553a2217e07affe779cedb015bddd7d6bf44269c9780644e7f0e29'
		digest:  'b4941556b37c22c9d841bd0b1c4e5d8778b1c598d8b1ec55c4cff11cc7402d05'
	},
	SHA512_256TestCase{
		name:    'test case 54'
		message: 'c579bffa9396172aa1d654b47930e65f95c0c74b6abda382a5ab3bd0b4d20bd588ee2a58992873de2b45e27bd01e40e92f5003d70334'
		digest:  '63f898b4fe7a7d8c7ac776ed7811a922052791406429318fd5386a8f7864cfc6'
	},
	SHA512_256TestCase{
		name:    'test case 55'
		message: '71b58f40e28bd9427f0f7821ece9c6e0f34b7f5cc924222692979a8e28ab1e0018445694ee52bfe0b3485011b3d05e3a84bcbdeb434028'
		digest:  '7614582f42d5a907d4ceba0025798ee61d38072485f54ba3d742f29503f1911f'
	},
	SHA512_256TestCase{
		name:    'test case 56'
		message: '592335639cd4f2f9ae6624e895d6a729b5079ee1f45aba911b7fb98c7f8b2cafe24a7e4c94d63267dd686c25a06fb38138dff541a6cccb28'
		digest:  '68d64cb4331b71e72b42c88b8f6513f4bc17d995254f04dc2b7cac022ad5edfa'
	},
	SHA512_256TestCase{
		name:    'test case 57'
		message: 'e26e1dc893fdced833eae15ac04ed4624a07e3c89dc3d1d8205be44bfd63327782ff1bc2c8f7175c920eb22e7790d40d442b46349cff72f1e1'
		digest:  'e1470b2f44e3955d2b5496292679d9086b7c0aa94f0d516e53a142e486c6ded8'
	},
	SHA512_256TestCase{
		name:    'test case 58'
		message: '7def4d439a9b7a6c5700bb91688b1ca6c4ecdff263c6646446ab4d2ab947df80d5dbaac648ee6cd6593f339426fdc2c7303a36271a9ee9b6ae58'
		digest:  'a59591e28eb92dfbf290a06772bb145655979cd0fa0df15bf82aa27665abac03'
	},
	SHA512_256TestCase{
		name:    'test case 59'
		message: '283998b5e2394fb1ce1cee355b677e79f89a09aa28fa52d5d993c307f27ea7b32b60995321333c52aa492d2a658d36ca960dc53a31b59c81355dc9'
		digest:  '82f27f2abbe5fc2184b428eb92551e898a5177e997e337eebdc49320095c605e'
	},
	SHA512_256TestCase{
		name:    'test case 60'
		message: '09f352d1ae807b258a9d49873a4c4aa4c63bfb52bf9180728ae7981bfb93d1f5262df8e2714cd4e4ee91143be8e785cdbc0888cbea44c4926c7e18cf'
		digest:  'c30efcccacda26ded16e92b0f2f2e667dc98f289a754cac628dfcb421ecc7240'
	},
	SHA512_256TestCase{
		name:    'test case 61'
		message: 'e6c2b24789348d646a263ffcdb6fcd511e1aac527b227a7a907aecf6e9500806d09394a566b3ce6cf3a85db47b3588fb926ea6897078d5524890ef1fd6'
		digest:  'bf9ae2941d2bb948d33ae2a822e8738f744b5a9d692997719bd1a118743a0731'
	},
	SHA512_256TestCase{
		name:    'test case 62'
		message: 'b099e1b52348f93a6c22896c72854ab04f2dd3d1f94c5fad21ddd12e5b35f57c80db097150997c4e5cd3f5ac241897b57cf7849334149f29f77b97017433'
		digest:  '01d582c82ce6e6a8c0cfa81792110bc950fa55e31c101cc6f2df6b2aebc18925'
	},
	SHA512_256TestCase{
		name:    'test case 63'
		message: 'ac4065c8dcd58031b7475c3debe032168fa9f7ae5ad02d48134dfe3b48c58bf243af82383ab5eeb2c65d54ad96e8fb1b657b8bd7297cda318e3f02a6a2e2b7'
		digest:  '9fb9d7e6b81e86e441695ca5c762cf3b7735a75dbc4b2b1e3e5667848f6cdd73'
	},
	SHA512_256TestCase{
		name:    'test case 64'
		message: 'd2bc0ce7217ff2e944e1ae47ad5873bf391f1b0cc07f6151eb4c50bb45b2fb6295326f716ce7e687fa0e3d5d25c5a8a8dd13a541a9292e8386e733f4f2a24728'
		digest:  '9c1fea5786702d027bb5b66b3fa92de34621a8626982ec21c0ecf8daa79dea05'
	},
	SHA512_256TestCase{
		name:    'test case 65'
		message: 'a82aa079ad878cf1d699e9612fd3aef603df30c3e8904358fb18a2976d7b91c33f43c0da4976732581c5e00d7a06d8302be4aab4f2d545dbd94d9cd817324fe2da'
		digest:  '46eb49bfc5b2ee3c97b91102525b6666d56bffaab4baa03059b89f24ec4b5622'
	},
	SHA512_256TestCase{
		name:    'test case 66'
		message: '72fee29494c25b119b6c5a600c468ec22e42af5ba93eb79452864ebe469a86f83632c85201800f3288b553f7bec649ddfe704920a27a8f65d13aa755985a238b3cdc'
		digest:  'f7eeddf08d3c1ab524167c908bcd8613d581cb0d03520d7b6b64d181bf13bf1e'
	},
	SHA512_256TestCase{
		name:    'test case 67'
		message: 'feb7a094dffb5c0cb6f723c1b5e7d764d4ab5f896b13e409005940a45defb3ebe67bd85e2a21d8d1b800de1434ffcbd2aac92aba211666dd742d3a575da66a32d375b1'
		digest:  '40cfd88d613bc7d105e178081d2e3c5a09cd629465821909dbc1e9b8cd04a266'
	},
	SHA512_256TestCase{
		name:    'test case 68'
		message: '8ce31ca2ab2e7cff5ff5bcbcee367463cd5eee65b80bdb010116446729d1c31ead8df2a3226024538425538accc35a0dc0b364a50fbca50d9d01480e1c3ea8e9dc4fc2f5'
		digest:  'd61fcf2c3178cbf34042a0fc02869f4670ea400ea384ccf04d8460806fe11dce'
	},
	SHA512_256TestCase{
		name:    'test case 69'
		message: '4963a36af562e045ec25e39a0d9c2a035d4f6d62044fc975986d1eaa9eabb6344ef0275e97007a1f63aa8cef1c44b5da6f54a8d350909a4a3e09a701c8a3711b50c80a760f'
		digest:  '69df54c0fbb35859b5fb247c92b5665ed27962f042a790519db8ce27343b9590'
	},
	SHA512_256TestCase{
		name:    'test case 70'
		message: '0663ac246f643427d7198feb54919f97f9e036864dc32c02fc87af50cd26dbeed4b48a18e9f96e9059605d9fdb10eb57c5583e1c7f501e6338bd4cb8d9361506378526138d50'
		digest:  'db458a327dd21bb9c073bd5736a745e467538d9476b7647b74dcd17031bad72d'
	},
	SHA512_256TestCase{
		name:    'test case 71'
		message: 'e70df9ce76334cc2096c0e715d8c96652492b5b6637d3e801961c59421b9a66e59ff4a68047aa52d6d58036fcefc05dd6f99e64f120003448fb69b8fbc4ad34d8fe5fd1a872319'
		digest:  '229be9deedbd16e948eebf8aa5838d276e0e6e295570c49eadc9f27c0e2e5798'
	},
	SHA512_256TestCase{
		name:    'test case 72'
		message: 'dddad5815834a99d79abf4ed36af74065b2e70e87cb8483b2ee250d877e8de8b8296a2179768367b4bf0f674f478124360e9e2b0c7eb794ffd4e7c02eca935bf4240e394672b54e8'
		digest:  '13b11a38ef74ab16bd65b84e83d34848bf3c56e6cab5c56cc0541e783df1d4b7'
	},
	SHA512_256TestCase{
		name:    'test case 73'
		message: '84617bcdea87420cb0e93feebfde3aabbf7cc7178065c81c99e333684f381563b82fd76420f7c024ab31bc733c485c2996011d60c153ede0b078ebdb20446fdbc3b64af89ecd4f4eaf'
		digest:  '5bb51bcfeedc618a28ccf3bbd96be08972eeb1bc22d9bb64883dabdc6c3c6b54'
	},
	SHA512_256TestCase{
		name:    'test case 74'
		message: '970f5a9308f929c5de78e8119b96caf0ad9c4a06f182c73e75a9711c82cd694fda3524863e2c118533b57b78067bb0870e0763aa31354fbfa9e91dda08fe88dc7a7fbf474b1a0a50a9d1'
		digest:  '930a9c33e393ae8b1c39e072b08f972ad840db5401a4eded1f1fd14f8a0f68c6'
	},
	SHA512_256TestCase{
		name:    'test case 75'
		message: 'f29ec443a7c4bf4fcbc2cc4e992f3b1e0c70ebf60a2019efdcb676c3e2617cd4853701706c8f0d53f3abe96dd99b78e6385dca60bb49ef7c0bad099f8ab4a5f6448c4cb723c754aa6202fc'
		digest:  '36d1cb5d930d73f01999533b035313a54b1e2cc223f07af829424230b8405177'
	},
	SHA512_256TestCase{
		name:    'test case 76'
		message: '4913709a09e606f0034926f21ce0faeefc0483b5c0ade99fef950fd0b09a6bba3a6415e38b491de85d6d22c3562e20497fbf8af6f71299ede9fce33bbb942f5c88dc8800d1a3900f6fa917ea'
		digest:  '0948d1dc7a0a0172d3dae4ae40d128444f2f6309b443ad6a8ab3849def606a7e'
	},
	SHA512_256TestCase{
		name:    'test case 77'
		message: '3365dc87c7f29b50925f2d50b1e437a49ca995caac35fcb3db29dd19cc2e8c130b2ca1e795bd9f1f9be1d3df83f37f7530db383283868d782193e915774fbbcffce4d340b6cd0fe5008d38718a'
		digest:  '579d6c492dcfb032b9272aa0f54d13ece0fb2276619dd7e75f86aef3f58bfaea'
	},
	SHA512_256TestCase{
		name:    'test case 78'
		message: '45a899ee24ce1eb7ffe13aa5acb08cabe94ff003957153b72019c6664072d045e5fa096470e6e4331fc3cd44cc597452d8d468836226e7eabca7f5501ffeab349d45d2105868b0def2ce22db443c'
		digest:  '5c088cd0c18bf699edf47ddbbd1e11c9caa9161b852a6024492e7ab7dd5745ee'
	},
	SHA512_256TestCase{
		name:    'test case 79'
		message: '389d76c18d8d11eb5b7e6e80d79f93be52c784eb1101b7f35948c752c98f6c34ed05abdb0f964a4250b58700f8590a6e0b45170c1d8d08216656fba219ddc855f2bb36360e676e1a00fcaf92213c44'
		digest:  'b32d1b0acc097eddc13dbba91d2c144774f4bf1ba2275770b52858471de26ca1'
	},
	SHA512_256TestCase{
		name:    'test case 80'
		message: '120b80b44a2435d4783766416ede1784e00d3467c7ed1b6304e75b5846febb812d637fa6b043e693bce4f7ca1df07d75a211519e7cbdd7a2e854cbe30e683ebe285bdbbde6306f0d119ba932705a1ef9'
		digest:  '200818a7fa963423d0a90bd85475d67befdfa43bb49be7c026b9693743404dcd'
	},
	SHA512_256TestCase{
		name:    'test case 81'
		message: '713705674e20066d61bfe9ca763a8705cb6ca1e8cf95c6d729507661fcc687156922c8975645e5f36eba8a3069eccb298e96c498767c7c741259107df0180d15b9461d51ffc8e65035c92fcbfff744eead'
		digest:  '786ea368156477616fd76039f9b1caaa95763adcebc1cfdae8198f82a41182a9'
	},
	SHA512_256TestCase{
		name:    'test case 82'
		message: '123ccaec522c2983b6cc2e06b0900c331db49dc5d5809cdf80cb14aeacbe184b1ddab5de643c2509b4204584f0a54a0408d0af6286d271f9648e7f5021566cf914f568b8fff36ee8e714bf1b23228e01b4ec'
		digest:  '91b3e2463558941d0626936a8d275722fe2e600bb24df78d7c46752675d1c4da'
	},
	SHA512_256TestCase{
		name:    'test case 83'
		message: '75d040ddea0428d8231dce4fbc98cc4a2f578a5f47475379d740aed8ab2ceb59bf6cfcf8af7786936fc438f13ceb5c02d207ab68e05e6637b944a2f94c3ce4f65661edb2d604d7b6c2976193f8c9882577f357'
		digest:  '749bae9322af588495dbc0ce426debd9e9cc4c02f50c52ca246b5582840a86cb'
	},
	SHA512_256TestCase{
		name:    'test case 84'
		message: '7c238aafde6aabab177f718e0cfe1386cb1421b4799b15788b862bf03a8072bb30d02303888032baf5be242341822095fa71487c68024aa0c1df31aaa08e82e4b4508440b549df9c9de26844146c3cb82c060cb0'
		digest:  '36ba7bf53f7d253738f590ee25c6120e0e89b1b89c2a0691db6d38b72c20055b'
	},
	SHA512_256TestCase{
		name:    'test case 85'
		message: '470be1ab595f8bfcbe651aafbe58a90cd4d72dba54f3437a50872c16bdc81593d21c9caeb13091874944f9977bca59e77b3031847afac62e82132450a165643549a72b78f77673bc13a88e9e17dd67e8f4560c07b2'
		digest:  '8ef8d6472e09f566f70e17b454489c193d11fd99855f7e69c0eed389515df577'
	},
	SHA512_256TestCase{
		name:    'test case 86'
		message: '6973b2d5fd42e78a2245c76f25681d704ea194e2b578281e58c6db6f6bbda92fef28bd2c86f4e55186f044824cd147c7d379daad8579dbe950d4ce3ffd06d3a2bd44d69d050606f19cc38880f3fb6c69b47be0759ddd'
		digest:  '226fa54ab31f5a78eab4f92b10972fcfc8ccad25e0ffa49365da83f27220f6cd'
	},
	SHA512_256TestCase{
		name:    'test case 87'
		message: 'c4d0d14c93058865d0fbe2e6e14e99f170cecd75c183f95343ef26bf65925fe9aab464dd005ea3a84eaa63bd4c3c43979711e39f0578e14f355d07986bcdc2819bb7d612c4f05170807abd49d8069a725cb70ccf7429d0'
		digest:  '88e183a794f478a850856966fdedd71b14d8aba72819fb26f14d2315c67f2deb'
	},
	SHA512_256TestCase{
		name:    'test case 88'
		message: '73661799c7d2e24ea484299d8c8c1125739dce5cc307c327a3e5eaa879987757ad74b855b1b840fd3ec444bbe0864521b436ef3770434213a58defaa41d405e65870ccf92443f1f04aede48b5e3e7f4caaf1e8ce2b97b858'
		digest:  'ad1affd1b194bc0afc389a2cb23281244a8d80a524262b2560d58f7f6d226f51'
	},
	SHA512_256TestCase{
		name:    'test case 89'
		message: 'd49063453b779b18933d233369881617c987fef4b18eea6fc600c1a24672d5643e0dbbcbfd345bf0c86743f2cf68413e609c300d5bb3122ee68c5f0561529dd49dec3139489475f8acc50afb9a5b7097a0f6d311829f2861e8'
		digest:  '6768946a3a27f46288ddfd4cb7b5fc9e27cd3ba46ec959e6f3d0cb5bff68e226'
	},
	SHA512_256TestCase{
		name:    'test case 90'
		message: '905888121360fe46f86dddd119076195213443f339907f87e5a05b122864a5b7ef2b3c6badabd2a74251ef5f21d63938b213f4f6f516c5336975bb572ce28fc463002b51dc766afaf2411fd6b14e58493b48e47a6aaf1207b72a'
		digest:  '145ff262e203957a88a875ef986ac484204b20d9c4be7d35ad59612764991d49'
	},
	SHA512_256TestCase{
		name:    'test case 91'
		message: 'b752ac4adc97012119d895a800f318db6ae7e3c70344949d09e0f80550cc2fb48a860a41c570b8343581a261343b937487dd1ccce3d9378daf882af00c1daede13d851be5d7c198bc9026a29798f29f91ea422ab7694a753133c7a'
		digest:  '2f399dc553da607b1c2d490e6461664a5a2c007f1800d76a2aaf7742a86b9617'
	},
	SHA512_256TestCase{
		name:    'test case 92'
		message: '1ef7001c52803938e937d93f5c853f661ce483b4262eac63d81a2389030368f841ec046289c2bfc100e012f512d9dfafc271608f3eec5e89b78ca38d6f55b1671413b4e44c9eb636915d12993f092b37ebb35d49f709348063d5dca3'
		digest:  '77e371349c466f6c331fac0284987537c15d0430e3f0cca8f1fe2aa7c794ef09'
	},
	SHA512_256TestCase{
		name:    'test case 93'
		message: '284bff3b6a683ff220f5cbfd3c2fb8a72bdb8506fcdd5b2dc50794a3422f7b14c084524739229a50c1e38e072078f1b8c1b9091ccb3aec888d1ffa651f31abe046318be2996c8243e28f593bc7bd7a19aadff737cd3bce2dba496c45e2'
		digest:  'bfaa54963521e6e1ac72b55ee4d654c041f62b73ad5a5305c58f47bb25db7cc2'
	},
	SHA512_256TestCase{
		name:    'test case 94'
		message: '081d08397e1353073f8df24675588ad215e4dc3615a59d2ad9b9815aeecb9a69fa37e036f36f115e909dbb02fd8a96cad3be182947e944e3a281c3cdf1ad35d4fd62c9417dcb0b3c8beffe8e558e6bab154b78ef43117c2808af1255f7c5'
		digest:  'ea8fbe273cd2bb3ab9cc7f3640fb4e3153a028d8ba9a880b3b8219006c28281f'
	},
	SHA512_256TestCase{
		name:    'test case 95'
		message: '1ed6244a5996d5a4423c0106a4b8e785d750c7313843f3dfd6ac272c6eaa1dbe9abe5dcd457453e26246a3dfddbdc140d2d9bca0feb35a7f73616a428f1a567b2e9af86b1fc8aec6d597b1b55f2aa2219b3b662fa6bd340796c0ecda6c96ab'
		digest:  '8fc2263517c85d7ab8926595b8047b4b838a075a29b24da712303c3e6e597e49'
	},
	SHA512_256TestCase{
		name:    'test case 96'
		message: '63188781f4e9cbd1e89a54a65da053b93722e1106f00f024ad1582421ab919326f8a6e17536d6596e3cf413a9231141733e37aae540f8711cefafe489a87c4f2e6fd942f6809f3bef3076763487de48c2ee88733c5bc870617a668c6f01471ed'
		digest:  '91a8e285029085e224987078066486b6c605cbac27e49e84f4639710ddd05d33'
	},
	SHA512_256TestCase{
		name:    'test case 97'
		message: '371171b626ccea8b2980dcd33bcbb849fe57d201000bc2443d830a9be6befa2a6117d13f9177252b57c8855159ad5c7c02701876ca3c8cd6b78c931923e3f7f4c1be91e9dbc6b119dd4bc05917ee2387bf9d631f35c58b098bc2d2b5459b7a6a5d'
		digest:  'e68655149dc14bc5759b8cacb7c2d2a850456a64a87af41de84f567ffe9c5e60'
	},
	SHA512_256TestCase{
		name:    'test case 98'
		message: '9bf7c7d99059248589b18a3fd3b03f4a72d21d2aacd635b5cc71b86d2043180d440a6a62a2160f5c3afd93659f8fd5f1420c6857f3953adfa5e1731c7231a07cdf86111d60117fe21febf3c7f906e271c9649d0aea86e94bf728e9dad52b45d7f4d3'
		digest:  '385b95541558ad0a9a20cb91116eda03c5a694ca95eab1caf5c0d1501899d3bd'
	},
	SHA512_256TestCase{
		name:    'test case 99'
		message: '1973263a26d4a418c691dd5f5ccb7dd7241ebcae24ccebbe60174c0f4eee279d89cc1a5bc9deb177136437e02d59cb065556b6e132b4fb340bf1301337548da3d5d44321bd370e25b6770e28e969d34495a0b73c059070bcbfefe5e2ff6141fc635346'
		digest:  '39d8740d56e58f027a6af13cce9b6484b23fa6b3693354175c034ac1778a1a75'
	},
	SHA512_256TestCase{
		name:    'test case 100'
		message: 'ec8ee65cef05452defe832e0a3a3ba6116a8d5d6a8638e2e566f63fd3c0aef8758c6c61a9182a1a2f899bb774d597a79c5b7525f0a40e74c845371a3d78e651dad865219b5bb0833eccb00171be5f898a081defc724eef9a606c20a899dcbd4e713550fe'
		digest:  '3e7a652d89df9ed7cacf53d033997c87528b8cc37d59b8eafbedbe4e8e9c5c3b'
	},
	SHA512_256TestCase{
		name:    'test case 101'
		message: 'df410a8b65f17139fc8eb8495df813b1f6f9f1b7471c7e628cc36d2e9c74f60311741a68a9972ef5ec5697060f22d3b719f8b90c4436016fa6ad066010f7cb68370a3c4e110eb78e826ccb07382840f4d470571d4a75524f8a7937096029d278982ef9a567'
		digest:  '294c8788036098f49c23016534d032939d5e9638e3e4e8474533f52b668f2da1'
	},
	SHA512_256TestCase{
		name:    'test case 102'
		message: '27c2ee5f63c114c1f61530685c19c21a4b7d47b3428e6b8265b87bf0884919628a773361e4a536f981e27e5ed1b312d619128ed20db6605ea09537bc1ba8b94c6cee75b0c1b3182c5612e3538bb95ce03aec44e247cdca1c79dafeab88b788e9772e9a922374'
		digest:  'cf027f6017618d970da83865d8da560f454ce2bd86af59624fb87c8e48beb208'
	},
	SHA512_256TestCase{
		name:    'test case 103'
		message: '2f510b72ad1a26fead669ccafe9ad0fe31ce0a12f3d06bee9a6c2750fdebee6d89daabdb910d71aee6e3b2e2a8cab3f95b063ce43daf9427d7f9ad39d3b99b290d244a87edd97182f322c24e937664c94443a25dd4ebe528fe0cdf5a3e050adfe4b6513f68870c'
		digest:  '8969727f522ab392d11c3cfa7d02fa2f9b457a1de2afd360ac9b2b4fece84e32'
	},
	SHA512_256TestCase{
		name:    'test case 104'
		message: '2a81eb0e6f1d13df6544c69321c561a489ff9d77b9ae11d7a604f8a201fc35c25feb945f965753536a0de1df696ee59c130a82b43e70d951b943d0563091124e4f6158a12a8be60eddcd58556f1a9e34fd354695147ff9065e0e496981feaaed440cbd3df460d5f7'
		digest:  '3818a14b4abd900c823275d45afea6ed1df6cc659eb3ef387445f8ad3903623f'
	},
	SHA512_256TestCase{
		name:    'test case 105'
		message: '9aa1fa540acb4d2a59a6a3aa8c2fdbcd0a4a17b6b55508e65a036cb34b68d4f64a50ab05a9d574e1b03153b03fd0cf6db4aad6de0fcf01c655431a5d320ddcfde18bf91e510862848090c2b72b034bb4aa69b6e216858547acad8cfc76d9afde28f9ed87488c9e7d91'
		digest:  'f9424b3dd79d555e2f5f8a185933f77db95864f4b597ee805d5b62fe0396673e'
	},
	SHA512_256TestCase{
		name:    'test case 106'
		message: 'ccf2cc0cd223b80ebbd49db9ede7a22862812dbc4b1aa6c9fad07f8efe01716b9018084e2ea7616f85b7333d945c0c970f8cdd400130b98db67cda61d87ce55bd8f06e4e8f5abff22655d5d93328aca4249bbd76e10ac4a9adb7c6c04d64539d6d2209f53f6459006557'
		digest:  '06d1cd544f954160ade83a102eb935f7f948009591b3eadaf4765868c63450d8'
	},
	SHA512_256TestCase{
		name:    'test case 107'
		message: '5aa1b85ca84f24f487f69e796268826518154bd6a224583ef6c3f15c2bbb856bdd473599d32697badfefb33e06a55260e18b79a1433930751df0873c9e2bdb739e76562c3c83b5bbc67b4eb3da925111cbde4eb64669f71b36852840e45f24e563d722fd2b8f0860044276'
		digest:  'c760de5612ec9d047848727b261c8876b6c33b2c57ee1ac99da0890c009b9540'
	},
	SHA512_256TestCase{
		name:    'test case 108'
		message: 'b613eebbad7a1860928ae7329a38cfe86f1174a579740ecc5cff1216c2470fe25accd5cc212cdd80e096e5d1f582db05579ffc73d50d3d519ecdeac706768d478729112106c627525860e99d05efbdde4c457d9a6744d5da104dec3a43fb463d4612e9e3e7b2be7e05d13bc1'
		digest:  '012499f4e6e2af3b530d264bce97e344405ffe59c04b31432e7f0446a6ef33ae'
	},
	SHA512_256TestCase{
		name:    'test case 109'
		message: '823ef09a0a657d28ffe8173b6cf04bf4795a96b39b19339608d5323c6ed8cacfe42bf04121fc28d5eb439ce2d3a66bd42099437309c9326827bbb9fc29b02324cacd14bb0078650e76052f9d3d922620bf2f29c9f44317c9d82be3151c23eb6a1b6a858e11a1dbda8774faf512'
		digest:  '08042c79507268fdcebf12719610219d1364117e66916b9e0c1a2aedf5b4a8df'
	},
	SHA512_256TestCase{
		name:    'test case 110'
		message: '9607cca45873add19a93dccf3d0f790e856ff30b84c8211ad69b8e628ffa142972ecac5264138423208c524c2b17e9250b780938b41d7cff43005eefeecfbdb53b4b62bf71eeedfe4cd028eaf5cb95c731dd4927d9cffdb18a1463209df4b68f5aea95f3684a11e9882605b28473'
		digest:  '73b4086d690ace6940c01912acb3a57bfc15c4a16c40a90b4329f1fa9f3085d2'
	},
	SHA512_256TestCase{
		name:    'test case 111'
		message: '5731f467c5b923c43af9c5fa849aad21ab8dd7db1ca1a687065571b705ea3ee4febdcd614ad4d98e16b79a4e09818ebb28367918f757ab06e1b481fbda822ef143adbb5b0e704d5d2222a73c0153ef14a817b5c9b7a2313fd115ccce4698e3f0efa9c73d5ab3089a27e3f3adb23759'
		digest:  'f5253b5c69db9c724aebf762ec51c221f8a4d4e2174a4b7f56e4d69aa44adfa3'
	},
	SHA512_256TestCase{
		name:    'test case 112'
		message: '92b23c0bc4d8d07d22e28812710dff06cb9bbecea2c960ac0200f480164fa2e1ee19926c7f0b095cec51d55c040aec990bf9501abd7d355490c366f93a3ae5127347d14dfc3b8d98e0821feefa1cd671b75230ba1da1fa6d0cfbb910c42f491da8a5c455424ea65886db2e735b2d07b9'
		digest:  '55a0597f11ff71c426201715beb585f254bb31c1dbade533f04e499c3391ff79'
	},
	SHA512_256TestCase{
		name:    'test case 113'
		message: 'bcc51ea0a66564a171dabfa279e384f4d9fdcba38028215788ee7d78c3a2769596e6b2070a6fa2d1200d6ccb65e52900c7015154a70c736a2f562ac4e61f4c2c81116453fd0e63b9ea2c92cc0afecb541a16e90ef0c77d97c630c38cd675d4f027501ccea6c90f1f784118ed8fb5d2b97b'
		digest:  'c16ca79c0ab44f39da1c65e8943ad2e90888c3d80b5e3b3b1bff59408b59d6f3'
	},
	SHA512_256TestCase{
		name:    'test case 114'
		message: '2183bf5465b18359a451cf3030bab07fa761d11926444c7dba88c0a01760a4ec8d32db8837f588da76de234a9d3bcd49ee9fe092c63fcbb0149c1dc10f62df792990276a3edaea82124c12d5fa2fd09cd930347e4ebffb0f2cb6a8972b3bd614dde7cc82e328525960e3c358ae5e6481505e'
		digest:  '7e5b4bd808b900735c0fe665da9437dacaf85249df653c6ee72fb296e8a9b8bb'
	},
	SHA512_256TestCase{
		name:    'test case 115'
		message: '959ba94b728a8adf53513521022558183a632e24ad82a3904b47b966c2372a8741524ffa82fe408507423d7aa4344dd43db52482d15b4a03b7af7a3328994965fe1808b1bb36ea90cd3c6aa61122e7de954991bca26d89effad544265ecc312553559b18261bd0272ea7834a51d56f5fc9893d'
		digest:  '85c2f125e6d11f831807820ccf0a53932713dbcef3e23b0e3c0aad8f89139cc4'
	},
	SHA512_256TestCase{
		name:    'test case 116'
		message: '30d62ff4263a731a205069cf7c0a0db0b50d3db13f08c00fb24586862b7e31c5eff1d51f52b6fc83d851eeae99842f9fea67484b39baca933979917340b1467ced9327840dc60b9cbf02a042d7dbf8d881da445527d2df3b94718ec9591606716fe2ae8c1f12a74d1f8c0af3feb77043c190b836'
		digest:  '4543378ed5a054557889b4634d4aa77bd30726b797235010d6a4920bf9cc3b40'
	},
	SHA512_256TestCase{
		name:    'test case 117'
		message: '3761a4861249c4e0115b997c2c87e85e5ea2bcaf44aea31ae65c1975d5cf45a476a3e3ba9d2e82625d05ef7e1fc2f10df205365222b98e330c9957df30f238b388aa135f19813444c797cf216d2fa9ef2db2150905f72290a3c1130e7b890f59167e1abbadcb444ff61820ae3e5378cbb8b03f1c15'
		digest:  '088167f12e82a45698cad25b405da5e24a0f4515b28b915bfe799d0990723598'
	},
	SHA512_256TestCase{
		name:    'test case 118'
		message: '6e26e2b41b80f26b87cba9bf5e11b734611e89110c9210157634c5667a89eaca14a612190d42e3f3db0f1baec34bd1924091fe49a8f63b910d51cc3461dade3adef70d5da55229bda62f3ad5bffdc1ae282a41520e3cfe847e1e05ae85b76c1b96c1db662bd94c33afd20e1c9c4f10efe1915c16868d'
		digest:  'ad549004c75fa7818dfa6e906062a850589f7a8d17a1c411fc955168215e45cc'
	},
	SHA512_256TestCase{
		name:    'test case 119'
		message: 'fe8b3dca283022daf7022a88dfb8ff61847509c41e9cec4f22e652971fb2ea1ce59cb17ced5070e6f5a185d2ebd5e7ef0c43655d4d212e1dfa9796c69d17177921f196163722e8b0f96d953fcdaedc958d6af794e5aaa09dfc0ad34b560dd662f9b37702ce4e95214b91e1384feae63b4d1247cfade248'
		digest:  '37a89a63b4a30e6a21549a245a2633ee5fdb618e6749f60522f5ad03a34d4465'
	},
	SHA512_256TestCase{
		name:    'test case 120'
		message: '04c48b4c37a0dafe8ab2c517eeb472385661001376296ac5ca2aaf67db5c30dfbe0b59fcdd8b83c3fa271903705afa30bc421f6d3d517eeb38462e721f5bcb3d13c01c0ba749f373e7645578994ddb5dc28558bb6c80bcd0a79d391ace5ca4240bcc1da11d42f2b75950c19deff5dd686f12f3228c1dee1d'
		digest:  '29a6b04353ea82f3f2a28503a125233f8afc5b601921637a0a24b83436abf9b5'
	},
	SHA512_256TestCase{
		name:    'test case 121'
		message: 'bc43ae59c1bed74fd4eb61be97b0276ec5adda96c67c3b4680378e026f3b4baff82c16b4fa3af159a7a2b1729277ae4208a2bf9aa42866411eab47986434df7eec2f727248b745f7fb140e3d8b82a9fdd7340ca5ab997db592de0369ebb41a983f53aadcd2bf3af3784a6165aa5a7e67d96ca9000259ea6a83'
		digest:  '6e1244587179eff28881bb80b02d193908a4c4d014b4da5b7e93c09e2b2964f5'
	},
	SHA512_256TestCase{
		name:    'test case 122'
		message: 'ddad789728581044ff760f79099e01a2cfc94ba27a070e22de714e28b85f54eb34db50e6b355432bca981cfa8efc21920fdd9147224d88d5640622f47ba2e32c9f0f57eb5a3df5d58b19495bb1bf538f66eb2a362ab1e41f626fbab4a0ff68cf2531d3cfa578eeea4ae3dec5fb4f5d41dddc5c981a9decaae294'
		digest:  '6e3ff96f4e4a722c912392b3b5fa20ae762ccef244c011268720962184383a66'
	},
	SHA512_256TestCase{
		name:    'test case 123'
		message: '8c7214e14eb6e0ee14de3ca0edcb510aec5079b3d143ff48e5d3268d261b6c99a4f80f432b18d1d82254f80fb3409a3e2d0017cda65de7ebe41896817e7d0c643e3c12cfca75121083121e81ae5934bad2c1c105600563139978f3edad98c32c20e5246d72f42c00ffbfb6e0243fa9e8a33d7e434965fc25ce9c46'
		digest:  'b4b4e5edda4fb4f7c0e734cbcca3c78dbd6f2c9a997ae85a6394108cbc5c567d'
	},
	SHA512_256TestCase{
		name:    'test case 124'
		message: '3b766fbba3339959b194163c36b4eb6505ac17e7b24e753e9916e3e1225da41b44d0031648213939d0fc91b3173dca587a60bdad3838403e76e449388600573368180d5091622084ecac74331f9382010ff6fde5a6aab57fd46fbbabd323c656b036d590075e16e30e8c07e3d41edb07cb561fb7850b9da6bb9e8162'
		digest:  'b450e083d9f3f58284ef80023e3bacb1826e560a22f6e6625d14ad1348df96b1'
	},
	SHA512_256TestCase{
		name:    'test case 125'
		message: '6ed8a9f9f2baf57e659aed127833edee9025a8481cf61d772556c75826a714f01fbc1953e5e184c4bc1cd21d27b3c272ffee09f1c31e470c2fde3adb109931bb564dc43c6b8ec33ac3cd6c49b5dae15789a8d98cd2519575fe5916622b378d0c3c11137b2cc89a27a334235ec7b132e555da7fe2f094eff9b94fc2b61f'
		digest:  '17312a26ef9b41ffebe31ee7ee51162704a2f05a5905ff8b692fd603942e9668'
	},
	SHA512_256TestCase{
		name:    'test case 126'
		message: 'dcb458193c4ba82a45bfdf028000841e4a8c671f8e2b841dd4dc2a3d7b0f5d86421478f00ed417bee7bf330e43058faf87095332cb13f744dd44633b89d055ee186702ca17f400225a8a63c7409b27d9376ccedc83c5490e3ced1cf896d6be4466943ecee1132cfea60ab754ff2b1344639d1e4540ab4225f8be9d9f2988'
		digest:  '9392ce14d344de05e4f87f634b457079343e270fff5b5c7b731e9fef137115dd'
	},
	SHA512_256TestCase{
		name:    'test case 127'
		message: '3e3a52d3261e1194249786d6c0e18d52d92f1c7639f079c26c51aa72d1032e5df13eea1d1006667002ad39de4099c29c3b4719b1f0904557bd2bb0a47374d869ac6b465b5f00c470b18ecb8c0ea53b5d790c4e832006cff534d587a0f77df95117ca4fd43a94935eda422228538d5e5d3a87a436f1db7e63785619ae86a6f9'
		digest:  'b34e72cefefb63d6e309bcfb4f0b1d350f2c5c582de3b93ad137f921a92a7e79'
	},
	SHA512_256TestCase{
		name:    'test case 128'
		message: 'bc8173c878ca60e9a0f823f9a589d4ff84547b389b117fb6bb1b614e7e75a9b1db0b21d9f73b42a73e94eccab3de5ae2845a54e5e24ba6c20fb4d245b964023b863040d6f080e953530d5fd944e8ffa525bf5364f65c88e06e6e22df4b8cee48e67738880a9f3f3406e9e6f001b0ac8f8e0ade7c814c0c5800d0b9e4ddf55622'
		digest:  'f691d01ee9ab675f3872313b77e6a4543c71e3e89aa94c48f91d6ee7fa1ab4fb'
	},
]

fn test_sha512_256_short_messages() {
	for c in sha512_256_short_cases {
		message := hex.decode(c.message)!

		actual_result := sum512_256(message)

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

// These tests are derived from the Secure Hash Algorithm Validation System
// test vectors contained in:
// https://csrc.nist.gov/CSRC/media/Projects/Cryptographic-Algorithm-Validation-Program/documents/shs/shabytetestvectors.zip
//
// For SHA512, the test vectors come from:
//     SHA512ShortMsg.rsp

// This structure deals with short message tests
struct SHA512TestCase {
	name    string
	message string
	digest  string
}

// short message test cases
const short_cases = [
	SHA512TestCase{
		name:    'test case 0'
		message: ''
		digest:  'cf83e1357eefb8bdf1542850d66d8007d620e4050b5715dc83f4a921d36ce9ce47d0d13c5d85f2b0ff8318d2877eec2f63b931bd47417a81a538327af927da3e'
	},
	SHA512TestCase{
		name:    'test case 1'
		message: '21'
		digest:  '3831a6a6155e509dee59a7f451eb35324d8f8f2df6e3708894740f98fdee23889f4de5adb0c5010dfb555cda77c8ab5dc902094c52de3278f35a75ebc25f093a'
	},
	SHA512TestCase{
		name:    'test case 2'
		message: '9083'
		digest:  '55586ebba48768aeb323655ab6f4298fc9f670964fc2e5f2731e34dfa4b0c09e6e1e12e3d7286b3145c61c2047fb1a2a1297f36da64160b31fa4c8c2cddd2fb4'
	},
	SHA512TestCase{
		name:    'test case 3'
		message: '0a55db'
		digest:  '7952585e5330cb247d72bae696fc8a6b0f7d0804577e347d99bc1b11e52f384985a428449382306a89261ae143c2f3fb613804ab20b42dc097e5bf4a96ef919b'
	},
	SHA512TestCase{
		name:    'test case 4'
		message: '23be86d5'
		digest:  '76d42c8eadea35a69990c63a762f330614a4699977f058adb988f406fb0be8f2ea3dce3a2bbd1d827b70b9b299ae6f9e5058ee97b50bd4922d6d37ddc761f8eb'
	},
	SHA512TestCase{
		name:    'test case 5'
		message: 'eb0ca946c1'
		digest:  'd39ecedfe6e705a821aee4f58bfc489c3d9433eb4ac1b03a97e321a2586b40dd0522f40fa5aef36afff591a78c916bfc6d1ca515c4983dd8695b1ec7951d723e'
	},
	SHA512TestCase{
		name:    'test case 6'
		message: '38667f39277b'
		digest:  '85708b8ff05d974d6af0801c152b95f5fa5c06af9a35230c5bea2752f031f9bd84bd844717b3add308a70dc777f90813c20b47b16385664eefc88449f04f2131'
	},
	SHA512TestCase{
		name:    'test case 7'
		message: 'b39f71aaa8a108'
		digest:  '258b8efa05b4a06b1e63c7a3f925c5ef11fa03e3d47d631bf4d474983783d8c0b09449009e842fc9fa15de586c67cf8955a17d790b20f41dadf67ee8cdcdfce6'
	},
	SHA512TestCase{
		name:    'test case 8'
		message: '6f8d58b7cab1888c'
		digest:  'a3941def2803c8dfc08f20c06ba7e9a332ae0c67e47ae57365c243ef40059b11be22c91da6a80c2cff0742a8f4bcd941bdee0b861ec872b215433ce8dcf3c031'
	},
	SHA512TestCase{
		name:    'test case 9'
		message: '162b0cf9b3750f9438'
		digest:  'ade217305dc34392aa4b8e57f64f5a3afdd27f1fa969a9a2608353f82b95cfb4ae84598d01575a578a1068a59b34b5045ff6d5299c5cb7ee17180701b2d1d695'
	},
	SHA512TestCase{
		name:    'test case 10'
		message: 'bad7c618f45be207975e'
		digest:  '5886828959d1f82254068be0bd14b6a88f59f534061fb20376a0541052dd3635edf3c6f0ca3d08775e13525df9333a2113c0b2af76515887529910b6c793c8a5'
	},
	SHA512TestCase{
		name:    'test case 11'
		message: '6213e10a4420e0d9b77037'
		digest:  '9982dc2a04dff165567f276fd463efef2b369fa2fbca8cee31ce0de8a79a2eb0b53e437f7d9d1f41c71d725cabb949b513075bad1740c9eefbf6a5c6633400c7'
	},
	SHA512TestCase{
		name:    'test case 12'
		message: '6332c3c2a0a625a61df71858'
		digest:  '9d60375d9858d9f2416fb86fa0a2189ee4213e8710314fd1ebed0fd158b043e6e7c9a76d62c6ba1e1d411a730902309ec676dd491433c6ef66c8f116233d6ce7'
	},
	SHA512TestCase{
		name:    'test case 13'
		message: 'f47be3a2b019d1beededf5b80c'
		digest:  'b94292625caa28c7be24a0997eb7328062a76d9b529c0f1d568f850df6d569b5e84df07e9e246be232033ffac3adf2d18f92ab9dacfc0ecf08aff7145f0b833b'
	},
	SHA512TestCase{
		name:    'test case 14'
		message: 'b1715f782ff02c6b88937f054116'
		digest:  'ee1a56ee78182ec41d2c3ab33d4c41871d437c5c1ca060ee9e219cb83689b4e5a4174dfdab5d1d1096a31a7c8d3abda75c1b5e6da97e1814901c505b0bc07f25'
	},
	SHA512TestCase{
		name:    'test case 15'
		message: '9bcd5262868cd9c8a96c9e82987f03'
		digest:  '2e07662a001b9755ae922c8e8a95756db5341dc0f2e62ae1cf827038f33ce055f63ad5c00b65391428434ddc01e5535e7fecbf53db66d93099b8e0b7e44e4b25'
	},
	SHA512TestCase{
		name:    'test case 16'
		message: 'cd67bd4054aaa3baa0db178ce232fd5a'
		digest:  '0d8521f8f2f3900332d1a1a55c60ba81d04d28dfe8c504b6328ae787925fe0188f2ba91c3a9f0c1653c4bf0ada356455ea36fd31f8e73e3951cad4ebba8c6e04'
	},
	SHA512TestCase{
		name:    'test case 17'
		message: '6ba004fd176791efb381b862e298c67b08'
		digest:  '112e19144a9c51a223a002b977459920e38afd4ca610bd1c532349e9fa7c0d503215c01ad70e1b2ac5133cf2d10c9e8c1a4c9405f291da2dc45f706761c5e8fe'
	},
	SHA512TestCase{
		name:    'test case 18'
		message: 'c6a170936568651020edfe15df8012acda8d'
		digest:  'c36c100cdb6c8c45b072f18256d63a66c9843acb4d07de62e0600711d4fbe64c8cf314ec3457c90308147cb7ac7e4d073ba10f0ced78ea724a474b32dae71231'
	},
	SHA512TestCase{
		name:    'test case 19'
		message: '61be0c9f5cf62745c7da47c104597194db245c'
		digest:  'b379249a3ca5f14c29456710114ba6f6136b34c3fc9f6fb91b59d491af782d6b237eb71aaffdd38079461cf690a46d9a4ddd602d19808ab6235d1d8aa01e8200'
	},
	SHA512TestCase{
		name:    'test case 20'
		message: 'e07056d4f7277bc548099577720a581eec94141d'
		digest:  '59f1856303ff165e2ab5683dddeb6e8ad81f15bb578579b999eb5746680f22cfec6dba741e591ca4d9e53904837701b374be74bbc0847a92179ac2b67496d807'
	},
	SHA512TestCase{
		name:    'test case 21'
		message: '67ebda0a3573a9a58751d4169e10c7e8663febb3a8'
		digest:  '13963f81cfabfca71de4739fd24a10ce3897bba1d716907fc0a28490c192a7fc3ccb8db1f91af7a2d250d6617f0dfd1519d221d618a02e3e3fa9041cf35ed1ea'
	},
	SHA512TestCase{
		name:    'test case 22'
		message: '63e09db99eb4cd6238677859a567df313c8520d845b4'
		digest:  '9083e5348b08eb9810b2d15781d8265845410de54fe61750d4b93853690649adc6e72490bc2b7c365e2390573d9414becc0939719e0cb78eca6b2c80c2fda920'
	},
	SHA512TestCase{
		name:    'test case 23'
		message: 'f3e06b4bd79e380a65cb679a98ccd732563cc5ebe892e2'
		digest:  '6b315f106b07c59eedc5ab1df813b3c0b903060e7217cc010e9070278512a885008dac8b2472a521e77835a7f4deadc1d591aa23b624b69948a99bb60121c54e'
	},
	SHA512TestCase{
		name:    'test case 24'
		message: '16b17074d3e3d97557f9ed77d920b4b1bff4e845b345a922'
		digest:  '6884134582a760046433abcbd53db8ff1a89995862f305b887020f6da6c7b903a314721e972bf438483f452a8b09596298a576c903c91df4a414c7bd20fd1d07'
	},
	SHA512TestCase{
		name:    'test case 25'
		message: '3edf93251349d22806bed25345fd5c190aac96d6cdb2d758b8'
		digest:  '299e0daf6605e5b0c30e1ec8bb98e7a3bd7b33b388bdb457452dab509594406c8e7b841e6f4e75c8d6fbd614d5eb9e56c359bfafb4285754787ab72b46dd33f0'
	},
	SHA512TestCase{
		name:    'test case 26'
		message: 'b2d5a14f01e6b778888c562a059ec819ad89992d16a09f7a54b4'
		digest:  'ab2e7d745d8ad393439af2a3fbc9cdc25510d4a04e78b526e12b1c0be3b22966872ebe652e2f46ed5c5acecd2f233a9175dd295ebeb3a0706fc66fa1b137042b'
	},
	SHA512TestCase{
		name:    'test case 27'
		message: '844b66f12ba0c5f9e92731f571539d1eef332e1549a49dbfa4c6de'
		digest:  'c3f9c5781925774783ae9d839772d7513dfcea8c5af8da262c196f9fe80135b2b0c8c6ca0a1604e0a3460247620de20b299f2db7871982d27c2176ae5fa7ad65'
	},
	SHA512TestCase{
		name:    'test case 28'
		message: '6b6cc692d39860b1f30203653e25d09c01e6a8043c1a9cb8b249a41e'
		digest:  '2e5263d9a4f21b210e0e161ed39df44102864325788647261a6e70ea4b1ee0abb57b57499bc82158d82336dd53f1ef4464c6a08126e138b2cc0892f765f6af85'
	},
	SHA512TestCase{
		name:    'test case 29'
		message: 'ab1fc9ee845eeb205ec13725daf1fb1f5d50629b14ea9a2235a9350a88'
		digest:  '72d188a9df5f3b00057bca22c92c0f8228422d974302d22d4b322e7a6c8fc3b2b50ec74c6842781f29f7075c3d4bd065878648846c39bb3e4e2692c0f053f7ed'
	},
	SHA512TestCase{
		name:    'test case 30'
		message: '594ed82acfc03c0e359cc560b8e4b85f6ee77ee59a70023c2b3d5b3285b2'
		digest:  '5ef322cb4014ecbb713a13659612a222225984d31c187debc4459ba7901f03dac775400acfe3510b306b79894fb0e8437b412150c9193ee5a2164306ebb78301'
	},
	SHA512TestCase{
		name:    'test case 31'
		message: 'f2c66efbf2a76c5b041860ea576103cd8c6b25e50eca9ff6a2fa88083fe9ac'
		digest:  '7978f93ef7ed02c4a24abecba124d14dd214e1492ff1e168304c0eab89637da0f7a569c43dc4562bdb9404a018b6314fe0eebaccfb25ba76506aa7e9dcd956a7'
	},
	SHA512TestCase{
		name:    'test case 32'
		message: '8ccb08d2a1a282aa8cc99902ecaf0f67a9f21cffe28005cb27fcf129e963f99d'
		digest:  '4551def2f9127386eea8d4dae1ea8d8e49b2add0509f27ccbce7d9e950ac7db01d5bca579c271b9f2d806730d88f58252fd0c2587851c3ac8a0e72b4e1dc0da6'
	},
	SHA512TestCase{
		name:    'test case 33'
		message: '9f8c49320af9370cd3db20e9b50d3eaa59a6232d7a86fb7d472f124508d7968b05'
		digest:  '81b002f15c4d48be8517f7ed89df302fb1435c9435efefed58f3eb8ea11910623f1eb9028a66e02121a7f08a7c604226f2324f483e91548dbbd2c441ab704ce5'
	},
	SHA512TestCase{
		name:    'test case 34'
		message: '4ab9aa069475e54b25e5688a52dd4acd134169c858105f01a0a1b134c72d4af51f8e'
		digest:  '48ba5a63aba7e7bd8e420475331125a947928c67fdb00f65c4080d9a0b99c0672424e76a1ba6bd76dfe492c730f6f9adccaee7bb11571aadb31f6bb628cfa933'
	},
	SHA512TestCase{
		name:    'test case 35'
		message: 'f0c1d3407de92ef7421e42df5c9ab31d2ec0a750a9522869cbe4cabd66908d5823ec04'
		digest:  '9e75c5bca2c2af1d7739787f46e1d981c4f98e493d0724b5252c2fbae3c526719f1d27e6ccd0d705240281e8fbf3db75b9b3205c1413436d3b5d140004b8cca1'
	},
	SHA512TestCase{
		name:    'test case 36'
		message: 'ae8c9f8fb41b519b6d943833fe1c32d1c4292fb1ddf1dbe2eb227d9e14d31ed74ebaef12'
		digest:  '042f9fd0a4ed3d9fec3655ae11011c6f2bc7e457e8812b6d8be2cd45fc6c432a94558c88f22c01439618865e8e49e509c448b342ca914b120344aaf7bcbdca18'
	},
	SHA512TestCase{
		name:    'test case 37'
		message: 'da39fb86237f00303844e61fc6cfe779e42af53349839590bcd2f0e4cbbc279ec0b7e885d1'
		digest:  'ecb43de8c233a731b38e30c5696f8876761b7ea72efe283fd07bedf20029f47c6d2a4427823e100fb087abaf22d7eff42a951c97c3dd05f48a20163fa4367cba'
	},
	SHA512TestCase{
		name:    'test case 38'
		message: '3e7271d2070ef095394620c4b016576c150f34bea60784613a0f660d7fa5ae56872b88c58398'
		digest:  '8154d0da634ab2266061acc123acb407650ffe9164a22de3fe29bf05393b2aece92cf4db00ea5b4341c31ddb7de151683c8a71b5a44d5c3175790feac67d18ee'
	},
	SHA512TestCase{
		name:    'test case 39'
		message: '311fb67f6a0784bb01a2d5a3f3092c407a9d3322319dff9a79f894291c5fac37319fb408402e18'
		digest:  '1870fe913abb0a4b4f53b6581ae18322cd05328514556607f3f4d7b6a2ac8e9185d94d947d8b9c88e0efa66d89b59f7439c75fdadd1816f7412306ab2b59d664'
	},
	SHA512TestCase{
		name:    'test case 40'
		message: '7651ab491b8fa86f969d42977d09df5f8bee3e5899180b52c968b0db057a6f02a886ad617a84915a'
		digest:  'f35e50e2e02b8781345f8ceb2198f068ba103476f715cfb487a452882c9f0de0c720b2a088a39d06a8a6b64ce4d6470dfeadc4f65ae06672c057e29f14c4daf9'
	},
	SHA512TestCase{
		name:    'test case 41'
		message: 'dbe5db685ed7cb848c094524c1723519d49dc66ef9fe6d57e6862a6435750bfa0a70f104f5d396e61a'
		digest:  '2fa6e5b2c443a68050f093e7fb713bd6b18f6274c061ed61d79bf0688a61dba1940bcc30998276860943ab038902896d0fbf59b88b07c80de927037097150c40'
	},
	SHA512TestCase{
		name:    'test case 42'
		message: '9fa83e96b2a6df23fb372895015678e0b2c9cd18a8542c3eaa2c435a76ae4dc9bd5136d970daff933acf'
		digest:  '3a2c0ec88a3e5347cf0ea9c078838300ef7356f9a6c342063277c106b880a00ed2be205c13064097bd372fde38007bc306561eb4e74bba2bb20bd354aa690ca6'
	},
	SHA512TestCase{
		name:    'test case 43'
		message: '8a5a45e398bac1d9b896b5a2b4e3566b91d80ad20c977ea7450ff2efb521d82f65019ee762e0c85c6cc841'
		digest:  '3c704620f4066d79c1ff67752980f39ef3d9c1023fa5a213a5265376b14a15166ffe069b51df7710d8907fef9406bf375d502ce086ac82aff17229aaa7a5a334'
	},
	SHA512TestCase{
		name:    'test case 44'
		message: '49cfffdaf4d031e33b1d28a447450545f6c4293b38d5afbcb9883976c014f080576ec691ac1bff70b742efab'
		digest:  '8bcc4f1ea2b7862ef1591bfa73916665de8faf65439ddf5cc1be43cebfd5f60f205e835a2b186b675b041258c5cff42669316ce25b46a2f4d4218e102f0f5d6f'
	},
	SHA512TestCase{
		name:    'test case 45'
		message: '2ff845d85efbc4fa5637e9448d950496f19d8d57da99b7bd3df7474822f0a790586736416714e364c6e1fae04e'
		digest:  '236f6f4ed6e858c02d51787e60c578f731f694f8e52b5df4ecd5b04dff14c78e56bad1028d6f626c29d85aeee151a2a2846d3eed5cfafa9854a69fea8af6d04a'
	},
	SHA512TestCase{
		name:    'test case 46'
		message: 'cfca05fd893c0f005f5ff796f4da19ba27a1e729956b8b715e67ce4b2d2a382a72ec7814f2f507b1825209a20fcc'
		digest:  'd80969284a4565add4dad6ab9b3bdf53446142f84aaf92d4b23dd22ee7241e6c81489ac8b246edcb6df9bd7b23d91a0c517f546feba4ed5790a2be6e165c1709'
	},
	SHA512TestCase{
		name:    'test case 47'
		message: 'cfc425759a9c36bb9f4b32eed7767af6566f68ded0adeae25c7a70ca78ec09774d16c8bc357f6d6f7bd441bf62d942'
		digest:  'b587a785cdf455cc9c544e756c1e306300aa3c59f8725012e68ab4d54020b6d227a164d9f83c905e86f8cebeef708a69f976d6e7b18b9bf78e9b98cc4a5cd1b6'
	},
	SHA512TestCase{
		name:    'test case 48'
		message: '097c9db919515242c99d973acb1dc4ed482768f974eb83b465f9f6c82503372006e4490835e2ec8f92301130bfb790b2'
		digest:  'ff5a376f938e73014caef7fe3962944a7230d020b7087869ebe7ec70302721cd06fcdc981c893a425d05e2f99fe198e4db50a088aee2bf1263212110efed422c'
	},
	SHA512TestCase{
		name:    'test case 49'
		message: '77e73d387e7bc80419ebf5482b61d5255caf819fb59251ff6a384e75f601ea026d83ef950ed0b67518fb99dee0d8aaef1f'
		digest:  'c4c89cd882ec945cc888fb9a0127d35e585ecc14a75e4b5b3d8330538d22da28cf6af1ebec96dc247f109cd2aaab9756e6946a3d80db8363a4da3e6ddbb510a1'
	},
	SHA512TestCase{
		name:    'test case 50'
		message: '317e5d9ac73ed0633fa18ebebbca7909ec3a5ef790478f9c38cacec44f196d895835b425774483043341381e7af2d383e51a'
		digest:  'b10bb04491b9c0c334709b407cda1d503efb6b63ee944f2d366b6855e6e63e5b80115be4be7ff63edecdfb5923792e68123976d79212b3884dec2179d1fcf382'
	},
	SHA512TestCase{
		name:    'test case 51'
		message: '209461f20666a346fedf4a530f41a6fa280c43665767be923bc1d80bbcb8c9f8f93ad75782ea2689c8c5d211d2053b993145a0'
		digest:  '67b7a328d9444056a52ca2f695c5d3f3baafb625a14fb32eee8ff26a40ccb296bec1771a826b55f7ddb6170d4caf7795b612448e66a0f19356fe505927149b47'
	},
	SHA512TestCase{
		name:    'test case 52'
		message: '5d61aa45c446f3bf93604b0511313b4e2f306d6b046fbd94797b926746836f2e1dbdc56124060c6ca9c911b1122192d112420827'
		digest:  'd3931bde2bde8271ed18ca0b9148b12f6f16161e637e376fc961f65bc33bcacf2f6addf26a3eaa81b196653cc37e8a739ec5b3df870d8c38c8f28691c22a39bb'
	},
	SHA512TestCase{
		name:    'test case 53'
		message: '9288c795bb0b86c0419d9c5637dcc37b39bfa18d441e3fbfca75bc0306e5432e8e7b3a5627b5bc7fdc424a77520abdff566e7f2bb8'
		digest:  'e363d0e95d8cd18c384016ebeed6d99c4fa2768e2bd58fca019c5108b9cde1cb46f3f884028a55ce282ec310a10037faa1b16b4a6a669957f0b00f350bbd63d0'
	},
	SHA512TestCase{
		name:    'test case 54'
		message: '780427dc164b2f69b8c7d569266f461e2d30c88c4cd6057fb030a6cf636f24e3c0d0db742a7b6193fdaa15eec50dfb4fae6ec7653c91'
		digest:  '2964b009fb1bf996de12e030b9d6e0608ae8b9dbf2acfb9beb76fc5361cc104ee85c2a46fb7b4cee90848312da302de49afe61c546477e2b25d223d5e3d33560'
	},
	SHA512TestCase{
		name:    'test case 55'
		message: 'ec2a92e47f692b53c1355475c71ceff0b0952a8b3541b2938270247d44e7c5cc04e17236b353da028674eab4047d89ec5dad868cfd91ce'
		digest:  'c83aca6147bfcbbc72c377efa8d53654ba0830c5a6a89e1d2a19b713e68fb534640deb833ca512247166dd273b5897e57d526f88eef58f6ff97baee0b4ee5644'
	},
	SHA512TestCase{
		name:    'test case 56'
		message: 'c99e31ad4e23ac68e15e605d0b02437f8147c44f5445a55b68a10905276cce8676481c33e8cd3efe322bb13fe0107bb546ccbec7b8b38d10'
		digest:  '52992d45a88221d972958e9f2854adaa9a21d2bf7051e1f1019ae78004da50c5b55c144a02afffe539d753949a2b056534f5b4c21f248a05baa52a6c38c7f5dd'
	},
	SHA512TestCase{
		name:    'test case 57'
		message: '9aa3e8ad92777dfeb121a646ce2e918d1e12b30754bc09470d6da4af6cc9642b012f041ff046569d4fd8d0dccfe448e59feefc908d9ad5af6f'
		digest:  '994d1cda4de40aff4713237cf9f78f7033af83369ac9c64e504091ea2f1caff6c5152d6a0c5608f82886c0093b3d7fbadd49dfd1f9e0f85accf23bc7dad48904'
	},
	SHA512TestCase{
		name:    'test case 58'
		message: '5842512c37312511a3d8ae41f5801df60cd682d58b4a997342b6e717e94006c214813e6c63e75591f957a7ec301779838bec8ae3ed7febad0805'
		digest:  '9763c43331ad0eb279d704c5f6e97e02da8724115026827f889e9fcda21f60fd230894ab35abb719890f3afa51afd31bc6852183b9c51059910af460abd2474d'
	},
	SHA512TestCase{
		name:    'test case 59'
		message: 'ca14e2ea2f37c78f78ef280f58707ec549a31a94361073e37701bfe503e4c01ee1f2e123e00e81a188f08fa050825709128a9b66bb8ae6ea47e41d'
		digest:  '4600e022a02258739f67fdd367cc1e662631fb087918768352062b9b3c8de8dbca0e9ec751b91f284694fbddb8d325c0637bccb21dd2efa92e48dbab2e5e9c26'
	},
	SHA512TestCase{
		name:    'test case 60'
		message: '647629c779b24c1e76f41744aba17159487532a0156a7d8264db50d645e9595ff81e0c96a850f2aa56c844c613a4b892727a9bfc3d3e20386766f805'
		digest:  '5bc842fc2d3b7eb31d2d3044df3ec32af114feaa7cfc27ebc8630f46ab6f0c543f59b812e776e5303861d17da3f1f16097641f3b808d4d5cb3e483946409746c'
	},
	SHA512TestCase{
		name:    'test case 61'
		message: '1c5dc0d1dd2e4c717635ff3e9b67caf957aec0f8f63c1b1e221e800a4c14848f4ea06e644e5d3e1de592ef5a8007fa3f07171b24bd07578d68963e5cb1'
		digest:  'cbf1ea86fa5b3dbf67be82fac41e84cccd0d296c757169b37837d273ccc015eecd102b9ce1cff68fdc7f05d22f2b774734f62ded54c8ee0bf57a5a82010d74f5'
	},
	SHA512TestCase{
		name:    'test case 62'
		message: '8a555e75477d065b3af7e615475f37c0a667f73a4c7af5e4a69f28a68d9f4434776a8f90eab7f1d137eb4b22643c0a0d6a16fcfaa1bd62f2783546a9695f'
		digest:  'c088e4a3d7da2f6f99a8f3f717361108872b8ffef921b383c24b8061d4e7c27fc56f4f20dc8f952a14043c5650b5a9e777c49c41cfeb3f2de97ee2e16b2c3924'
	},
	SHA512TestCase{
		name:    'test case 63'
		message: 'ebb3e2ad7803508ba46e81e220b1cff33ea8381504110e9f8092ef085afef84db0d436931d085d0e1b06bd218cf571c79338da31a83b4cb1ec6c06d6b98768'
		digest:  'f33428d8fc67aa2cc1adcb2822f37f29cbd72abff68190483e415824f0bcecd447cb4f05a9c47031b9c50e0411c552f31cd04c30cea2bc64bcf825a5f8a66028'
	},
	SHA512TestCase{
		name:    'test case 64'
		message: 'c1ca70ae1279ba0b918157558b4920d6b7fba8a06be515170f202fafd36fb7f79d69fad745dba6150568db1e2b728504113eeac34f527fc82f2200b462ecbf5d'
		digest:  '046e46623912b3932b8d662ab42583423843206301b58bf20ab6d76fd47f1cbbcf421df536ecd7e56db5354e7e0f98822d2129c197f6f0f222b8ec5231f3967d'
	},
	SHA512TestCase{
		name:    'test case 65'
		message: 'd3ddddf805b1678a02e39200f6440047acbb062e4a2f046a3ca7f1dd6eb03a18be00cd1eb158706a64af5834c68cf7f105b415194605222c99a2cbf72c50cb14bf'
		digest:  'bae7c5d590bf25a493d8f48b8b4638ccb10541c67996e47287b984322009d27d1348f3ef2999f5ee0d38e112cd5a807a57830cdc318a1181e6c4653cdb8cf122'
	},
	SHA512TestCase{
		name:    'test case 66'
		message: '8e8ef8aa336b3b98894c3126c71878910618838c00ac8590173c91749972ff3d42a61137029ad74501684f75e1b8d1d74336aa908c44082ae9eb162e901867f54905'
		digest:  '41672931558a93762522b1d55389ecf1b8c0feb8b88f4587fbd417ca809055b0cb630d8bea133ab7f6cf1f21c6b35e2e25c0d19583258808e6c23e1a75336103'
	},
	SHA512TestCase{
		name:    'test case 67'
		message: '52761e1dac0eaea898e0b07cd24f4b2e6bb7bc200ea4b0528842f17b87154559a2ea94459a0e480ae0bdf9f757dd4a335aed0e510138b024a04ed1d591b4323234dbd5'
		digest:  'b826fe80494e19c51b42f2582b2d080ba6b90512f35f2db67dd7fd5ee532eaa16498afba08b4996cbcfdf8d1a2df6b1da939e8265115a48aefa42f38205db436'
	},
	SHA512TestCase{
		name:    'test case 68'
		message: '3804ebc43cbea80c2bd7e4fda5c5515500cd2d2b846a1378dbf218d5c377138606eb3cb8ac88f9076f6ff4436f90717427c9df1ba052acbbe4585e98b6e8e0bf800f1946'
		digest:  '17dd6d87bc6773051e52047fd444996afa8124b0483fe121877f98553448772bd0e7751fc655e9cc2d29830211015d310f191474ca6adc0477a187c03b8fe252'
	},
	SHA512TestCase{
		name:    'test case 69'
		message: '2249d698c4d807a8e7b4de21c485738959a0d67e5d2ca6f77983dfccb5dbf47931261e1f1537f3cbca253afb6bf4fe5e7672e1dcc860b3d6c8d243afe2d9758b375e955692'
		digest:  '6af44563fc468d51182f6c3be58d45932af1d985c6f283976c91a9ff421f383fe21dc7322f397ccead583e26b3e3fda067976a7f34665df25a2ced7b4b09cdec'
	},
	SHA512TestCase{
		name:    'test case 70'
		message: '32a9c17033658c54f22c7135ddfc879de94d79593ef2dc7d3041bfa872738389864eeda27801794ccc4ff1fcb5ef3fc48833801d6fe959e3627f8ea1536ad00fa9c7d7d9f043'
		digest:  '6a47699dd3ada2f11bc4ea42072b06cc20857bf164497df1285400c250f5848b6f71957dbdc845f5daeab913036661f69387893fc2d61c25fa59b9d85b19f401'
	},
	SHA512TestCase{
		name:    'test case 71'
		message: '3d65f69a590a5baaabcd274fe3ef9e88920ffc7adf05c16d7b0f4d18d72bac1e94c3b3d83b8f4c552eb80e9fde3911403f8b000579816f02e1716fd627946031d0af0793e7f3e1'
		digest:  'ffb2d9450943c24b5933c24812459b75d3d9f380344c9bc06fa3e17ee448eca2f98ff79f7e2235ccd9f9a8176f68a2254bbc9b834d6ac8d2bfdbc1597c432c9f'
	},
	SHA512TestCase{
		name:    'test case 72'
		message: '76ff8b20a18cf104f6cdb65e2ba8f66ecf844af7e85e8ef2da19e8848a16052ec405a644dafb5ca08ec48f97327ac52c0e56218402c72a9a6dc1cf344d58a716a78d7d7529680bae'
		digest:  'f8858144c6d709dd0689a526a548a43f17494950ba2ac20544799e8ea27201d78bce5b921e29a7b4029278e68341ef2a0ca4ba3894566b3c8f8950e3e545a689'
	},
	SHA512TestCase{
		name:    'test case 73'
		message: 'ca88dddfc876a12f45f19562bc9ca250f43267ab251a7f345c3c022e20144e135604078762ef5c8a8f038cf1b1d6a91709b59dd068396a9e971ab628f74886e765384a23607c1a1e6e'
		digest:  '4f3d9eeef349ca51a7e419af1686f42795abde58a85335ce68d496e81e4436a80a61dc143a4300008c23a3e71f4ba98743195a3694a8d02fee11bd314569abc0'
	},
	SHA512TestCase{
		name:    'test case 74'
		message: '0a78b16b4026f7ec063db4e7b77c42a298e524e268093c5038853e217dcd65f66428650165fca06a1b4c9cf1537fb5d463630ff3bd71cf32c3538b1fdda3fed5c9f601203319b7e1869a'
		digest:  '6095c3df5b9db7ce524d76123f77421ce888b86a477ae8c6db1d0be8d326d22c852915ab03c0c81a5b7ac71e2c14e74bda17a78d2b10585fa214f6546eb710a0'
	},
	SHA512TestCase{
		name:    'test case 75'
		message: '20f10ef9a0e6128675340171cd248df30b586557620b615ca39a00db534315a9012dbdbfd6a994986eb829dbe6cdaf3a37d4f59ac27298742c8f777b6b12677f21eb289129579868705f27'
		digest:  'b4ead3f860eabbd36c770d66c7356f8107acd1485c7c94178c2eaabd50266d7645d009972586ef83ed43ed92882137df5117b88f35231b894ec1741ae7501145'
	},
	SHA512TestCase{
		name:    'test case 76'
		message: '995c8f747ea418f7d63aba2260b34ac3c7dceebb78438ca4b1f982b7db9798ec1a7f32622264cb024c0d9e60e955a6e1d677c923518851990a459b767d0f13cd803460f61870db3391b44693'
		digest:  'a00a601edeaca83041dc452d438a8de549594e25d843c2cf60a0e009fb92d87abe28a72690ab657c8d35b43cd02d22ec0755de229d1f922fa6ca18a6d6c2aaae'
	},
	SHA512TestCase{
		name:    'test case 77'
		message: '0feb23c7e4a19bcbd70bd300d76ec9045d696f8c9687f49ec4154400e231d2f0862495150cf250b6f12f172a7d130f8fa5d175bf2f25e280172ccdfb327951701165302728a619aa2f242631c9'
		digest:  'eeb6dee30c119fb1e1eb5c15ff2b32d8b9c7464a4e4cc6815cd251a6bae29b49961dd5c2fa9c44a9b142ca062c7072cbf3db04299b767789040196bf0c06aa76'
	},
	SHA512TestCase{
		name:    'test case 78'
		message: 'ac59a110623f1a64666f160ed32926676cb5be25dd9d962f441951b0efcb5d6a67ac1a4eae473e49c6257860728853ff415c5e8ec76a8a462ecfd343eeac22dad820722c597332fbfd94ebbd32c6'
		digest:  'f65ea942ae0a47e73b02b1442e5b26083db79307f64dd34a039c476faf18d5c514bb77a2c412a6074a7afc326ea66c74e5705fe2abbabf274333325a15b61fd9'
	},
	SHA512TestCase{
		name:    'test case 79'
		message: '9e3e1077e1333a1fb1aa633ccf2f746588ad426489ea08dff5511438b5f4c0b110d1a4d47b540a12b21ea2aa070578ccfa5c22fe0b743ec0cc621c6b3a03b75f4d3eea5dce89e03269afcd9603d0db'
		digest:  '4b5c5df80c344c12388c723856cd06965b2190af652480476747dc2195ea3716f87c1762359583a5f31522f83f7833bec30f1f47d14540417dd463f5d258cd4a'
	},
	SHA512TestCase{
		name:    'test case 80'
		message: 'e881e3284c79d8f5237e699e4fbca84090c664bb53229f58cb0842b0436710c9b329d98191b8f030e9c1df89b03858c1569c6ff49a7c07c4a23a8a434b0fde13be4f94cb44ee629d5b44d336090d3de6'
		digest:  '147d8071c7871ef9256cff32aa63ea031404fa5ee4ec09c56afdd5da919b0cc84a9d35d142c417715203316011cc620cd6855bb117063a5e52867facc680d5f4'
	},
	SHA512TestCase{
		name:    'test case 81'
		message: 'e58521098911503de84311387d375c25929e6e55076eb6934fd8f2b1bb7b9667fbd76d5ee204828769a341b1f716da5bdfece6c62a9f4d4f988267fce1f5615540dbe375324eef607c910d976b45a5ea5f'
		digest:  'f97ba056fa41f43b8e1987072a09e828c71c5ff6ad4e37f9ab6b89e2a078933dd23052fa72c6615b613904259e9ff9b55ef7b923b89bc8752f6babddd256e117'
	},
	SHA512TestCase{
		name:    'test case 82'
		message: '3796cf51b8726652a4204733b8fbb047cf00fb91a9837e22ec22b1a268f88e2c9f133e5f8527f1b184830e07c3458c83a8ca9f9d9c6998760e610668ba0f22e22b656a737e978b246a17840b7dc4091da85f'
		digest:  'c8a466199acbcbc93f2ce042968508c046901631e3118a2d0bf39a9b42b4197a379b3a86cdeca9df2de1a3eb71b79ae9bf2d6575eadf1878029c4093133f54d3'
	},
	SHA512TestCase{
		name:    'test case 83'
		message: '9af608d031ccf309d7273c607a8e5e36840d449b55db5b13f03aeb9af49fa7e7cf1383ee2ed9c5a8b7515f16fb1c7c84a681590bf90f56597b844db5ebee223d78109b72350772f7c72ea996603e1e84f2ba5f'
		digest:  'f0ded9495b4f64cac585be8a737cfa14247a4a81cdf7f01ebcb134ace71f5a83df2cd72e7773fea1e82beae17e13857372792c8231e2ab9fbeb633e399d5f0ae'
	},
	SHA512TestCase{
		name:    'test case 84'
		message: 'd0df1bdf1df6203241722fb9c9c1cf7405017497ae154538ccf9224ad752e6ce1d4ae948639aca70cfe86b2b06543cb9914ebd3085aa3e2963f6e9b93d0b03a31ae26fcb9ca974eee016c091a6fcac37b21cc1d7'
		digest:  'c2da3ea3c8a3fd88a5bc5dea2bc076f861abedefae5a5fbd941ddfd1c41cc3312eb2dc826c2c0f65414fe72ebee447d2f9b1a6a56302660d1f86632ee80a175f'
	},
	SHA512TestCase{
		name:    'test case 85'
		message: '8cbc9480553acef7bcdba9716ea8d66b4131780917de2b0b048045fcb32b5cac054808e1fce6e94ad851ecb47fe6cb802225d3551e08ea122093d0078dada564212eacf1d6394e0007cc62a1d595ab14ca08a284bc'
		digest:  '63b39b88ceb848188b37316e04560e75a5340ab8d417932d231c997e892b41daa69d9fe3e9a14dd19ccfbbfa01488c208e7b946cfaf16ca2b1bf7c8d8da4e6b2'
	},
	SHA512TestCase{
		name:    'test case 86'
		message: '38f184448f3cf82a54cafc556aff336f23f9149e612134b3fc00c8a56455653d88640b12f69062b8432c4335ad8f7ab4ff66cb7eb54f332561a36f024d92c3e26276f4fd48619628cff88e4b8e85cf14ca4767ed990d'
		digest:  '9a49265fc641c59f1a91872cdae490d3da73c0c60fd59648e1d17dba1a647a5b95629392bb4ff5163d1a3cb45427c1437a3b2e1d9f030c0a8bcc5ed22da9e2ed'
	},
	SHA512TestCase{
		name:    'test case 87'
		message: '70900618b1e9e9db62296fb6c6590c9f10b0a632765c489c887f1ab7c07791765a62e38465e1be281b1d396c6e080b7ee3e6fa56a30b9799d0e629be153ee76f81bc6a3295aa61489bfa87d53a8ad24248a6ede0dfcfe9'
		digest:  '1c8c3357ff1f8d6ac4defb3af462a73e09159e3a20c6506edd8cd3052df941c81f68c5fbb893912619e28640977fe8eaae8e9d5d4e7d5f132552cefab4540bac'
	},
	SHA512TestCase{
		name:    'test case 88'
		message: '4e6ddae0d805afcd10a055bce584c848d050fb29fe8f1c64b18e1abfe46b65782e6ff536e89d8d40928b41ed7371365c8080a9647f7532ce6c6d4ac21cfb0c8020783851ec9a7dbc3948f8fca7adf8b2a78c04d898d31ff6'
		digest:  '5c2f996c779b91b3c4639311f54fabbdde7e2212b53dbae4828c8399588fc00d3b2ae60918aaaf6bb48bc757e52b2bcea84f5d15bf4ec25d5519fb54f6f26e1b'
	},
	SHA512TestCase{
		name:    'test case 89'
		message: '696825f6d6ea8173ec47d0959a401c4ddf69f8f08ddd678a4d2ff976e3a4372bb39f4159845cb63585e1d4108d32e12fa7c5c9d7ce3508a7f53aca2b4bd951adbcd8984ebb7536563f5884c90bc5023b3316f7e4dc6958f743'
		digest:  '3ce940ca96b00011375daa95c65f66907d69b3eb3b8d779e6fc971afcc05e990bc4c541f434590f6b18b68c080d0f24475a3e764e9cb85343301314ee2fb661e'
	},
	SHA512TestCase{
		name:    'test case 90'
		message: '79ecdfd47a29a74220a52819ce4589747f2b30b364d0852cce52f91e4f0f48e61c72fa76b60d3002cae89dfc5519d3430b95c098fa4678516b5e355109ea9b3745aa41d6f8206ee64ae720f8d44653b001057f2eba7f63cd42f9'
		digest:  'ba3d0fe04470f4cf8f08c46d82ae3afd1caea8c13bebbe026b5c1777aa59860af2e3da7751844e0be24072af48bc8a6fd77678aaee04e08f63395f5c8a465763'
	},
	SHA512TestCase{
		name:    'test case 91'
		message: '9263fe75e8f6c7d5d642e2ca6a6eea4f44e9a0f249513ed79c9409ffca5526ca4491aebb1382057cc7c36722b0b6c3b15123cde312214f25353abfe30bca170568a8e1ba5408917403a01834080ab607c56a10d0265082498fe0b6'
		digest:  '7736d7a7fc1eb05857ce7d88abfffa87f58c670bfdfc0a8031f60f379e4b6ad94ac8f13ffe28c697809b5cfac7f13be01e7496a85237c4025539051fb2e32fb6'
	},
	SHA512TestCase{
		name:    'test case 92'
		message: '78c17bfe0e02eb526d1a44a1ac127be082181452b625394bd6dc093a2cb432e6ee59c2f8b5503aba30dae41e1a1c6702697c99b2c94e94af48b00caf53b2e0e4e1bbee81ee282c7b2b35f58cf421a07e828d57a6622626af25835399'
		digest:  'b56b6e343166328523e0d1693e5174da643ae83cf69c85a7b3c3bee247b77b84702069d9e6b4cab03bf17fe612009bf4239683ca78ca7e876aca7d07603ba714'
	},
	SHA512TestCase{
		name:    'test case 93'
		message: '298bb304a920f960447d8fd38b061bf8fe4ac1f871d8a0feb4549feb72ca694a5a41b6867d94cd5af77d468ad2f315d127b6c41a862800f3985e573e037740298e2c5c6186a9fb83609be2d49f8b4c31f96a2e49b56dbf09571b38587f'
		digest:  '34e3878627904ffbbbd85266cc973c34f931e3cab5d4c31f841c553dd69f84838206067df4f9f3b9102001be19267151e673f5c2d4c2f8438a6999a0a325487d'
	},
	SHA512TestCase{
		name:    'test case 94'
		message: 'a3cf714bf112647e727e8cfd46499acd35a640dd393ddd263cd85cf6225f59890a0686dad1c54eb8d809b81c08a98dba131bbdd6fce8ff59d95db824d8831ea480529da739227a6e0f62b603b38c35cdc2581f614a31879b8be54aeefaa0'
		digest:  '6f230ae4903ddbef0ba384c2e3506eab318bfd1a46ea76099f65a3fd529c91bc2865b9fd943e346de64626b8529f9db1377bf2c5e0129c66b50c6a5cfb364b3a'
	},
	SHA512TestCase{
		name:    'test case 95'
		message: '0a427ae55ef3a7e6044a08cf6128cbaaabfd776c4e9374708f2ece246fd73603d2f54ac3e01d16cfac2bdaf713920d66e8f0a3d54ee68cff64267d5528cdf2f295f474d10f81173e0143488ac53fc503c444ed23dec63a080ce90c2443dba8'
		digest:  'f6bbe5d0cf13ddf41c1436748a5d1ccae2948547b452c2171c7c8e8b66c6ae4de3c0e8b2962bcb60d3de3608479f80e455c9024d9716c38f6f1206861ab1eaac'
	},
	SHA512TestCase{
		name:    'test case 96'
		message: '2cbbb87511f4948efec3a61b511ededb1dda8b6ecfc0210c11e43a77ee32dc2e374afae4268e3d30427804868232a966b56006d3214037076bf6a265b72135af0fb2ef7909fea2dea412f7717446b276ff153753662b4d4148c02347e3259169'
		digest:  '76897b87a8a1cf835c434f6d391c9e5227351af9d3e20a3389c796b98b424281a59068d9c8d567ec2bebc435b0126b059e2d86394a9854d6611e1c922f385496'
	},
	SHA512TestCase{
		name:    'test case 97'
		message: '2b23324c9992f60a7fc010159a03cb9a2b290df4fa6a82359b9af602f0a403a5ef33ed5da5b2caf87b77e6a4b93b650348ce2a7dbc08f8da9203d710b587ba5947c65e899f4a759f8e2b049ae7850a8e3e2962f6ef93ea4c631de5d78e729ec5bc'
		digest:  '3beea0b373ed09cf1c919c51d86d642c9125e0ee81698dc4cbadf02e9e6925efb562fd9b87301a6377ca192be79c4118deabc450b54639000c2e312945451fb5'
	},
	SHA512TestCase{
		name:    'test case 98'
		message: '4022f930c7033b00d986c65ff6bbbdf9ebd0e58c52844ff658df3893c3202dc533f873d4a7f5a5f944419fb5528c9b6788479a1e891306acae7995fc06db70a59baa95bef7da79f5e793f2db7f2a55825e4fdb4a34884af881ded1089fd5334502a2'
		digest:  '0358775bbb733ccc49e78f544aeee512370d480d0e13c7e8d5c444c423e592146b45fdb91a1b694d35e36b60e4bc8397fca8bb9790e619339778b9cd1abe3fe9'
	},
	SHA512TestCase{
		name:    'test case 99'
		message: '1cb77ba43ce77e236b9fc925f589b1c070780a84f99e8f50c1ff846ac92599cfe91612c8178325bee642a34f4dffdba2aa2ebcf7064339829b26f27993e1106c139c70d578cc05f0e1a777cceddb10a2c67fd9675e4a009df8037d6eeb38f5fba233df'
		digest:  '6502f46551a3fab3a96428fb97801d7a4aa2f17fef6603238df84e17c74309ed3d9489c8b16a9384ee634a3f86d0b3ba9a4dbc9c51ec8bd4bf8d61de6d3d87d7'
	},
	SHA512TestCase{
		name:    'test case 100'
		message: '52167de2d6c502d99fa10c27b2ab6203bdebc2cafbbfdef15872a43dd610c2362f796ad9bcb5528d95870058fa454453f1e6065b315d410a3f2650e5d71e69d78d9767dfb4accc057fd2069266b0f180cb319e30ded7535bbe52d24be151de4bb598fc5c'
		digest:  '25cb3ed3983a91b4cf37a65193916c5e3e211b63e943e2f7b50a85d349a463b941aad33eff16561bdfdc92fda06a4e1d94b162de48f06d3c626940b31020925f'
	},
	SHA512TestCase{
		name:    'test case 101'
		message: 'cede6697d422ddaa78e2d55ae080b8b9e9356c69bc558201a2d4b0b3190a812c27b34bbcee3a62b781378b1bf636b372bcbae1fa2f816a046a0a649a5c555c641fea4ccd841cc761f38f777972f8c91b0324e71c333ce787f04741439bf087ef5e895011c0'
		digest:  '0be42a25d77ac6ad995c6be48e783380bad25a61732f87cefb0cce1a769cd69081f494a1a12d657664ef2b4d9c41f2ee83f6e9a84327d8756af9f985595e7d3b'
	},
	SHA512TestCase{
		name:    'test case 102'
		message: '56d18d3e2e496440d0a5c9e1bcb464faf5bc70a8b562124f5fc9e9deb5fee6544b945e833b8b5d131b773ecb2cdd780cd4e1bb9e4f1e3cb0a1d64d19cf4b30e44e6c2d0cbcb4e284ce50db7a8a8062ddb63f981d9026c532bf8eeddf8af5a43848a32262178c'
		digest:  '982dc61c91a93770582eee8025aa55da8e9edb966bf5cf70d4a6534c0d53a2789a8c4fb65b7fed478cda02ed1e0d198d85c5c735b2417c5fab5d34e969fc8e7e'
	},
	SHA512TestCase{
		name:    'test case 103'
		message: '25a7320dfaec5af65da4d0f8688e29e8e95532ecc16679ea8aff0f407d898db6922855b0e8901aa9681aa3dca617cb440764cdc7293fbeaf7f585b593c2b0531738e0ade7c8626b9995f4a84d9fc9b593d6bbee01abc53c5be14bf6956fd2fd81000dafc7c7686'
		digest:  '749c928c3d5510925bfe98659025b0ed7c01acd4d59a9bf1c54863a088091771dc9d407bdbf83b0f44b0902e10349ba79c84d0981d5e8c4f5c733a117fed0790'
	},
	SHA512TestCase{
		name:    'test case 104'
		message: '3d7177b28ffd916e7e0634895833ba0bd9e0653df2cc4202c811536a005aec853a505e75db55d3c7107579041099e382a1feac80dde65d72368e909ab85f56d88e68d7c3c80c38f85bf8c2b36959409cc34ba8e3ad94fe8ee1927612d672d92141a329c4dd8a88a9'
		digest:  '14a331508cd7d94fcce56a66bf65f20870a281c8442f8dbd4c2371454a2b66f8d0994a0b67692e771efc6a5e0b887acae7d6f4ec7338e1aa89f2abc7034c4e4c'
	},
	SHA512TestCase{
		name:    'test case 105'
		message: 'c033e4a512297caecdbead892b11a9f7007af9a74bcab89e0bd4ffdd542ca03ea12e17a06c42bd43fc5f3f757fce4f6f5831997abac3f95676e1ebdb11ca43e11aa31e5ebabe18ce8d1bbfd8b02f482e1ce581b532e307e6960eb97441506c2ed299e1282523f41527'
		digest:  '95ac9b7d22aa458921874c4b4331e7d64761853217c3f83c601abcbccd7e2eaa6ca6ce9a22ebcfe5046d52f8a09097f043ab8bc59243fd770090bb432c3155e9'
	},
	SHA512TestCase{
		name:    'test case 106'
		message: '69fff0f1a3dbfb36e32f025819fa99ea9a0edaef73145bf7fcd05d8bb0a646cb3b5d5256d524856acfd2e44d6b72e4ebf1ff23c0ff6c56f821e782d5a15f7052a1445b06668eeb4af700679ee7ae26496fbd4640c06aa149964dfd6011df835ac13b73c8ff21151e8440'
		digest:  '45d4daa652558d1c12beb0f5662c712f325b4c802fc6eb9ee039c949d002bb786f1a732712be941f9c5c79b3e5c43064d63a38578e5a54ee526acb735b9ad45f'
	},
	SHA512TestCase{
		name:    'test case 107'
		message: 'b2c439c97ab7c63736b3796324d68eeb7a471ed142bd9622684167d61234fff82f93f907537a909bc2e75a4bcbc133cf57197662c1af746ae8b81e5b83de05d9b589851de25d3c99c004c1dfb12d93bf50d450af49c428716f5b90ef088e3b6a6b2c46d3ce67b379599018'
		digest:  'c48ec83be5fa669e6ec8db90aca9676cfe2ec0d5e8e7a2431687bb953c0a300be3db4075cca3bac4dfa4d971baf0fa1aff46639db4b238856ff36d1dfcd520f1'
	},
	SHA512TestCase{
		name:    'test case 108'
		message: 'c016f522f26b7470e922b9a287e6d45f6c28813b68c1457e36d9ba266708272f9cbc5411f8db9d8bd5a9449fb6eb0cde7d4d03e5df019f2814a90ceed377c59d7d92623899bcb0268033073559d4d8de488686cbe3d67796e6df6ad4276d0b52cc62c49ebb58d7c95287aa6c'
		digest:  '7402f1a99b47e102b3b73140c6771b07ee6c33b3715e9c4027c441bee40511b735d95e508baea78da26fded9b7038e9a53defa58448aba40dc1e62d7ec592107'
	},
	SHA512TestCase{
		name:    'test case 109'
		message: 'a766b2a7ef916721f4677b67dbc65ef9b4d1bda1ad4e53fc854b0236440822152a111939e5ab2ba207719472b63fd4f4a54f4bde44a205d334a2d72cfe05abf804f41841b86d36920be6b0b529331ac163a985556c84511ec986439f83e1d7311f57d848cfa02df9ea0cf6b99a'
		digest:  'ddd60f93a3babc78299cf763e7919d45ac6f479700e1adb05ab137acdf89c1521ecb9dfeacd091e58ca57a1db964a9c3cd1fa39192cc1e9f734caa1c5fa62975'
	},
	SHA512TestCase{
		name:    'test case 110'
		message: '10f2be77a4055771a67007cd8630e3230e38288499cb160380290174d66da57455b6baaa9785c84c8a663de41ed3bd544055b9170cec43cb3eb120eceaba1fe36e3eaa3fa4f99b425cd2519f09bc0282bada52d14ce625b1ded3b24d86b1dad342d2b7be322b775b04fc6b86afb4'
		digest:  'a872fa33d463b3343cec57c20c66979c33e1ad067bfc703454696aab5dd0003bc194318f4a8ebbc74503feb7211a472dadee991efe3e38f21a1310f8a76eac80'
	},
	SHA512TestCase{
		name:    'test case 111'
		message: '324533e685f1852e358eea8ea8b81c288b3f3beb1f2bc2b8d3fdbac318382e3d7120de30c9c237aa0a34831deb1e5e060a7969cd3a9742ec1e64b354f7eb290cba1c681c66cc7ea994fdf5614f604d1a2718aab581c1c94931b1387e4b7dc73635bf3a7301174075fa70a9227d85d3'
		digest:  '3b26c5170729d0814153becb95f1b65cd42f9a6d0649d914e4f69d938b5e9dc041cd0f5c8da0b484d7c7bc7b1bdefb08fe8b1bfedc81109345bc9e9a399feedf'
	},
	SHA512TestCase{
		name:    'test case 112'
		message: '518985977ee21d2bf622a20567124fcbf11c72df805365835ab3c041f4a9cd8a0ad63c9dee1018aa21a9fa3720f47dc48006f1aa3dba544950f87e627f369bc2793ede21223274492cceb77be7eea50e5a509059929a16d33a9f54796cde5770c74bd3ecc25318503f1a41976407aff2'
		digest:  'c00926a374cde55b8fbd77f50da1363da19744d3f464e07ce31794c5a61b6f9c85689fa1cfe136553527fd876be91673c2cac2dd157b2defea360851b6d92cf4'
	},
	SHA512TestCase{
		name:    'test case 113'
		message: '9159767275ba6f79cbb3d58c0108339d8c6a41138991ab7aa58b14793b545b04bda61dd255127b12cc501d5aaad476e09fa14aec21626e8d57b7d08c36cdb79eea314bdd77e65779a0b54eab08c48ceb976adf631f4246a33f7ef896887ea8b5dfa2087a225c8c180f8970696101fc283b'
		digest:  '3cd3380a90868de17dee4bd4d7f90d7512696f0a92b2d089240d61a9d20cd3af094c78bf466c2d404dd2f662ec5f4a299be2adeadf627b98e50e1c072b769d62'
	},
	SHA512TestCase{
		name:    'test case 114'
		message: 'fe2d8ae200e6657fdc7494af5a12b2ae940348f1f983f0ba98febbe99c80d115126d57dbf37296765ebb5990256696588b3851d54c8fbe7ade98a6faf7c20b5e4f730f54a7f912ca0ac31bbb53d17949ef69aa0de40c7bab12a871a9b90f68813ca87af4256422a268f4a1d8ec3aa1a947fd'
		digest:  '8025a8608df0f6a01c34cdec012d4cb25852e1b100b68172fc4e86ac8b7126b64859cb9e767a7e59060989cedbd925afc475ca7369bd43f85ae590e224e036dd'
	},
	SHA512TestCase{
		name:    'test case 115'
		message: 'dc28484ebfd293d62ac759d5754bdf502423e4d419fa79020805134b2ce3dff738c7556c91d810adbad8dd210f041296b73c2185d4646c97fc0a5b69ed49ac8c7ced0bd1cfd7e3c3cca47374d189247da6811a40b0ab097067ed4ad40ade2e4791e39204e398b3204971445822a1be0dd93af8'
		digest:  '615115d2e8b62e345adaa4bdb95395a3b4fe27d71c4a111b86c1841463c5f03d6b20d164a39948ab08ae060720d05c10f6022e5c8caf2fa3bca2e04d9c539ded'
	},
	SHA512TestCase{
		name:    'test case 116'
		message: '5af8c0f26db4e99b47ec2e4a01a786e77899e46d464ac337f175027b61aef3149848af849d76ac39b9b0910fe6594817859e55974fa167518ed72d088dae6b414d744d477974fb719c626da792f981233de24b7579d8acca510a266d73c0ee8ee1424343eaf6ffcc59c86c1becce5894072c6c11'
		digest:  '09da284d5b6556508be54c8ab6c97bbd472995c6bbd585917ecdb54ea9167208daaa070a7b2b7d8e93ce1315f0d1ef8d69667429c44dc5ee1499de57b229a398'
	},
	SHA512TestCase{
		name:    'test case 117'
		message: '49cd0ba0df5bb3f43f68464e3e83e9cbd5d5ee077ffa5591e30f939cb30c93f7d454fb3fbf8bb05327a89c08dc4baf1eef50237317a405775357f1e0d1f31d9f0f0d98124019d47bf18363b1ecfbfe155c10cbc83300e01bc9ce0347c596b35f411e6d8229ad2855e42022b0373ade98663c6d6e9c'
		digest:  '30cbf0679a97c871574d2fc05d7aa760c6bc8a864b7d246c39b9e812f9b7ff7b4ef5197dd5b69493306688b8564de1ad47d75505c913ba6a78788f8caf5788bd'
	},
	SHA512TestCase{
		name:    'test case 118'
		message: 'a8a37dfc083ad2f47fff468738bf8b728eb7f1907e427fa15cb4424bc685e55ed7b2825c9c60b839ccc2fe5fb33e36f570cb8661609e630bda05ee641d938428867d90e00744a4aad494c93c5f6d1327878078590cdce1e647c9820818f467641fcd508e2f2ebfd0ff3d4f272393478f3b9e6f806b43'
		digest:  '8e1c91729be8eb40226f6c58a029380ef7edb9dc166a5c3cdbcefe90bd30d85cb7c4b248e66abf0a3a4c842281299bef6db88858d9e5ab5244f70b7969e1c072'
	},
	SHA512TestCase{
		name:    'test case 119'
		message: '36af17595494ef793c42f48410246df07d05936a918afe74cd005e537c586b2843701f5df8952242b74586f83339b48f4ba3a66bdeb457ecdf61784eac6765cd9b8c570dd628dbba6ae5836b9ac3dbcd795f9efdb8742a35bca232abf36eb3b6698b2933965802277ba953a6edcacaf330c1e4e8c7d45f'
		digest:  '158bfc348a30b4fabbe355a7d44bdc2122a4c850444c03f289003ce01bfc1ebf3ecc0febb6a8ff523d25db7681b05bdce048d11943ab476c1967cf6556c4a120'
	},
	SHA512TestCase{
		name:    'test case 120'
		message: '42d66edc5f22e0c13c25504c5101a5d172d2db7209e461efa323c0bfaed27e5f808042ea9c3838ea31f9b76de465225ccfbd0c09ca0d9f07e9a43e3e46c7693e00a7e1d483900ddb0a629d5563456dbbf299ac91f92c3d3c17b05d180e6c87c6c93194c39d90273fcf4a482c56084f95e34c04311fa80438'
		digest:  '061afb119a3c60876e04c10f12ad0f4b977593dc5a2d21096a57e7d3f7d4d44fdef934b2c17d7530674e4f4a1c176dbdcc54811a22e1b8712e4192fc2d4bf8e8'
	},
	SHA512TestCase{
		name:    'test case 121'
		message: 'f91bb2e1a9c4cd96bf250426b3a6afd9b87ac51e93254d2dae3b16ec686ba80fb0bd7a84d218660e9007593075bc4f4c66567f0c7a5fd2010c999a8a0efa81f89ff5bfefe0fb910f0442e6d4a7c55bbb618c69a79a2ddd82a0938927f6fe3a80f04beaeb7c7636e3435d12dcf1c6bb6ed0a4edb69c9657fa93'
		digest:  '6e692c8c694ee0a3565f37a299e0006b85ab4a821b20e76798220229f656efc6a20211a4e7e4ed77facde0d70e4d5d95bc8ed1d7a56d8df1446d562f044b344c'
	},
	SHA512TestCase{
		name:    'test case 122'
		message: 'd1eb961ca6a8f67c49b61e4d3ceaa2a1de6f0ea927b132bf987abdaa725b0e1e274e46830e99a2f75af608964df0dff9a99024fc6839bac5acd10202f921ac71a27fcda681aa3109ebf5f21ee3a849098ea3a551e844fae4b48b5c5bb97ccc802bc5520d68a14cb7e5fc056b67d889d876efb82d0e9a9a2499f1'
		digest:  '39b2c76ec207120de4b320c7fe069e602c9c38f257596da7369395e87eb64b3acff988c1839ac269d5012c093f9edd4b7cabf13bdea7d42e969ab108269c6ab0'
	},
	SHA512TestCase{
		name:    'test case 123'
		message: 'adf2263200f376886ba7b6f5e4411d5f07f7d9d101590c73ace114bafbcb0fdc99269e87cd2cead2a1cfe5744394d333aba408a07e21f30233b65b907472e9e3c7d6e7aa6d2c47a08a1be7bb877913a6b5604c723384478911c339e3b5fe527c7e288705a89c95d970b443347897e79f6c522bafe62b11ef8f3135'
		digest:  '3c23d2d8cf4db6ac6a42e27208180f37668bef5ee0a3f879483c8e604e7f42583f202037b8d242c04a87345b8be6dc8b121d6484b9edad0d73c894c1288f5cae'
	},
	SHA512TestCase{
		name:    'test case 124'
		message: '18e75b47d898ac629c48e80dbfb75dae1e1700b771165eccdb18d628bfc4063dd6c3839a7ec4cd1255c4821b078cd174647b320bb685541d517c579f6b8e3cdd2e109a610c7a921653b204ad018d0340d9938735b60262662016767e1d8824a64954086229c0e3b5bd9ad88c54c1dc5aa4e768ff1a9470ee6f6e998f'
		digest:  '01c756b7c20b5f95fd2b079ab6a50f28b946fb16266b07c6060945dc4fe9e0d279c5b1505b9ec7d8f8f3c9ebf0c5ee9365aec08cf278d65b64daeccc19d3cbf4'
	},
	SHA512TestCase{
		name:    'test case 125'
		message: 'c2963342cfaa88ccd102a258e6d629f6b0d367dd55116502ca4451ea523623bc4175819a0648df3168e8ea8f10ed27354807d76e02ee1fdf1c9c655ee2b9fd08d557058dabdf8dcf964bfcacc996ae173971e26ea038d407c824260d06c2848a04a488c4c456dbcde2939e561ab908c4097b508638d6cda556465c9cc5'
		digest:  'a4d2f59393a5fea612c3c745f4bb9f41aaf3a3ce1679aa8afc1a62baa4ed452819418c8ae1a1e658757976692390fc43d4decf7d855cd8b498b6dc60cae05a90'
	},
	SHA512TestCase{
		name:    'test case 126'
		message: '85360c3d4257d9878e2f5c16d3cd7d0747df3d231e1a8f63fddc69b3b1101af72153de4c8154b090c9815f2466e0e4f02f3af3a89a7fd04e306664f93e5490d4ce7fc169d553c520ae15dd02c7c613c39b4acd00e0c9a3c501566e52cecea11f7303dd1da61abf3f2532fd396047b1887255f4b256c0afcf58f3ae48c947'
		digest:  'e8352ddcac59e377ea0f9c32bbb43dfd1b6c829fad1954240c41b7c45b0b09db11064b64e2442a96f6530aac2c4abf3beb1eae77f2bce4efe88fee1a70cf5423'
	},
	SHA512TestCase{
		name:    'test case 127'
		message: 'c13e6ca3abb893aa5f82c4a8ef754460628af6b75af02168f45b72f8f09e45ed127c203bc7bb80ff0c7bd96f8cc6d8110868eb2cfc01037d8058992a6cf2effcbfe498c842e53a2e68a793867968ba18efc4a78b21cdf6a11e5de821dcabab14921ddb33625d48a13baffad6fe8272dbdf4433bd0f7b813c981269c388f001'
		digest:  '6e56f77f6883d0bd4face8b8d557f144661989f66d51b1fe4b8fc7124d66d9d20218616fea1bcf86c08d63bf8f2f21845a3e519083b937e70aa7c358310b5a7c'
	},
	SHA512TestCase{
		name:    'test case 128'
		message: 'fd2203e467574e834ab07c9097ae164532f24be1eb5d88f1af7748ceff0d2c67a21f4e4097f9d3bb4e9fbf97186e0db6db0100230a52b453d421f8ab9c9a6043aa3295ea20d2f06a2f37470d8a99075f1b8a8336f6228cf08b5942fc1fb4299c7d2480e8e82bce175540bdfad7752bc95b577f229515394f3ae5cec870a4b2f8'
		digest:  'a21b1077d52b27ac545af63b32746c6e3c51cb0cb9f281eb9f3580a6d4996d5c9917d2a6e484627a9d5a06fa1b25327a9d710e027387fc3e07d7c4d14c6086cc'
	},
]

fn test_short_messages() {
	for c in short_cases {
		message := hex.decode(c.message)!

		actual_result := sum512(message)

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

// The 'abc' examples from FIPS 180-4, covering the hex wrappers of all four
// SHA-512 variants.
fn test_hexhash_variants() {
	assert hexhash('abc') == 'ddaf35a193617abacc417349ae20413112e6fa4e89a97ea20a9eeee64b55d39a' +
		'2192992a274fc1a836ba3c23a3feebbd454d4423643ce80e2a9ac94fa54ca49f'
	assert hexhash_384('abc') == 'cb00753f45a35e8bb5a03d699ac65007272c32ab0eded1631a8b605a43ff5bed' +
		'8086072ba1e7cc2358baeca134c825a7'
	assert hexhash_512_224('abc') == '4634270f707b6a54daae7530460842e20e37ed265ceee9a43e8924aa'
	assert hexhash_512_256('abc') == '53048e2681941ef99b2e29b76b4c7dabe4c2d0c634fc6d46e0e2f13107e7af23'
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
	expected := sum512(data)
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
