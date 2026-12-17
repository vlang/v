// Copyright ©2025 blackshirt.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
//
module ascon

import arrays
import encoding.hex
import rand

// This test materials was taken and adapted into v from references implementation of Ascon-aead128
// especially for the known answer test data, but, its not all fully-taken, just randomly choosen item.
// See at https://github.com/ascon/ascon-c/blob/main/crypto_aead/asconaead128/LWC_AEAD_KAT_128_128.txt
struct KatTest {
	cnt   int
	key   string
	nonce string
	pt    string
	ad    string
	ct    string
}

// testing for Ascon-AEAD128 encryption and decryption.
fn test_ascon_aead128_enc_dec() ! {
	for item in aead128_kat_tests_data {
		key := hex.decode(item.key)!
		nonce := hex.decode(item.nonce)!
		pt := hex.decode(item.pt)!
		ad := hex.decode(item.ad)!
		ct := hex.decode(item.ct)!

		out := encrypt(key, nonce, ad, pt)!
		assert out == ct

		msg := decrypt(key, nonce, ad, ct)!
		assert msg == pt

		// Work with object-based Cipher
		mut c := new_aead128(key)!
		// Lets encrypt the message
		exp_ct := c.encrypt(msg, nonce, ad)!
		assert exp_ct == ct
		// Lets decrypt it back
		exp_msg := c.decrypt(exp_ct, nonce, ad)!
		assert exp_msg == msg
	}
}

const aead128_kat_tests_data = [
	KatTest{
		cnt:   1
		key:   '000102030405060708090A0B0C0D0E0F'
		nonce: '101112131415161718191A1B1C1D1E1F'
		pt:    ''
		ad:    ''
		ct:    '4F9C278211BEC9316BF68F46EE8B2EC6'
	},
	KatTest{
		cnt:   2
		key:   '000102030405060708090A0B0C0D0E0F'
		nonce: '101112131415161718191A1B1C1D1E1F'
		pt:    ''
		ad:    '30'
		ct:    'CCCB674FE18A09A285D6AB11B35675C0'
	},
	KatTest{
		cnt:   3
		key:   '000102030405060708090A0B0C0D0E0F'
		nonce: '101112131415161718191A1B1C1D1E1F'
		pt:    ''
		ad:    '3031'
		ct:    'F65B191550C4DF9CFDD4460EBBCCA782'
	},
	KatTest{
		cnt:   4
		key:   '000102030405060708090A0B0C0D0E0F'
		nonce: '101112131415161718191A1B1C1D1E1F'
		pt:    ''
		ad:    '303132'
		ct:    'D127CF7D2CD4DA8930616C70B3619F42'
	},
	KatTest{
		cnt:   5
		key:   '000102030405060708090A0B0C0D0E0F'
		nonce: '101112131415161718191A1B1C1D1E1F'
		pt:    ''
		ad:    '30313233'
		ct:    '000BA92E52B5ED6B97C9D913CC4C82DF'
	},
	KatTest{
		cnt:   6
		key:   '000102030405060708090A0B0C0D0E0F'
		nonce: '101112131415161718191A1B1C1D1E1F'
		pt:    ''
		ad:    '3031323334'
		ct:    'F7CC167F8FED3AEEA99B385B8622157E'
	},
	KatTest{
		cnt:   7
		key:   '000102030405060708090A0B0C0D0E0F'
		nonce: '101112131415161718191A1B1C1D1E1F'
		pt:    ''
		ad:    '303132333435'
		ct:    '51CCBC46D56E93B89B1A3BFDAD0AA4D5'
	},
	KatTest{
		cnt:   8
		key:   '000102030405060708090A0B0C0D0E0F'
		nonce: '101112131415161718191A1B1C1D1E1F'
		pt:    ''
		ad:    '30313233343536'
		ct:    'B38ABBD573E071C6265EEAC4A68F65AB'
	},
	KatTest{
		cnt:   9
		key:   '000102030405060708090A0B0C0D0E0F'
		nonce: '101112131415161718191A1B1C1D1E1F'
		pt:    ''
		ad:    '3031323334353637'
		ct:    '865C594093A9EDEE2C1D6384CCB4939E'
	},
	KatTest{
		cnt:   10
		key:   '000102030405060708090A0B0C0D0E0F'
		nonce: '101112131415161718191A1B1C1D1E1F'
		pt:    ''
		ad:    '303132333435363738'
		ct:    '24F13284A0F90F906B18C7E4061C0896'
	},
	KatTest{
		cnt:   27
		key:   '000102030405060708090A0B0C0D0E0F'
		nonce: '101112131415161718191A1B1C1D1E1F'
		pt:    ''
		ad:    '303132333435363738393A3B3C3D3E3F40414243444546474849'
		ct:    '4ED362C4407B1D3BE17A51465659DECF'
	},
	KatTest{
		cnt:   28
		key:   '000102030405060708090A0B0C0D0E0F'
		nonce: '101112131415161718191A1B1C1D1E1F'
		pt:    ''
		ad:    '303132333435363738393A3B3C3D3E3F404142434445464748494A'
		ct:    'A35C52EC6E7C78C051B23D03F691916F'
	},
	KatTest{
		cnt:   29
		key:   '000102030405060708090A0B0C0D0E0F'
		nonce: '101112131415161718191A1B1C1D1E1F'
		pt:    ''
		ad:    '303132333435363738393A3B3C3D3E3F404142434445464748494A4B'
		ct:    'F1C946363A21CCFFE291A289202FC64C'
	},
	KatTest{
		cnt:   30
		key:   '000102030405060708090A0B0C0D0E0F'
		nonce: '101112131415161718191A1B1C1D1E1F'
		pt:    ''
		ad:    '303132333435363738393A3B3C3D3E3F404142434445464748494A4B4C'
		ct:    'F1D453E933904578EEC3EA8E85550CE5'
	},
	KatTest{
		cnt:   31
		key:   '000102030405060708090A0B0C0D0E0F'
		nonce: '101112131415161718191A1B1C1D1E1F'
		pt:    ''
		ad:    '303132333435363738393A3B3C3D3E3F404142434445464748494A4B4C4D'
		ct:    '82E22C860881C0485EC5F5E8CEA42CEA'
	},
	KatTest{
		cnt:   32
		key:   '000102030405060708090A0B0C0D0E0F'
		nonce: '101112131415161718191A1B1C1D1E1F'
		pt:    ''
		ad:    '303132333435363738393A3B3C3D3E3F404142434445464748494A4B4C4D4E'
		ct:    'C6306F1F154C78833984173360AAE874'
	},
	KatTest{
		cnt:   33
		key:   '000102030405060708090A0B0C0D0E0F'
		nonce: '101112131415161718191A1B1C1D1E1F'
		pt:    ''
		ad:    '303132333435363738393A3B3C3D3E3F404142434445464748494A4B4C4D4E4F'
		ct:    'EFC3E78B02AD9A80A6F0548C5B0BB5BA'
	},
	KatTest{
		cnt:   34
		key:   '000102030405060708090A0B0C0D0E0F'
		nonce: '101112131415161718191A1B1C1D1E1F'
		pt:    '20'
		ad:    ''
		ct:    'E8DD576ABA1CD3E6FC704DE02AEDB79588'
	},
	KatTest{
		cnt:   35
		key:   '000102030405060708090A0B0C0D0E0F'
		nonce: '101112131415161718191A1B1C1D1E1F'
		pt:    '20'
		ad:    '30'
		ct:    '962B8016836C75A7D86866588CA245D886'
	},
	KatTest{
		cnt:   49
		key:   '000102030405060708090A0B0C0D0E0F'
		nonce: '101112131415161718191A1B1C1D1E1F'
		pt:    '20'
		ad:    '303132333435363738393A3B3C3D3E'
		ct:    '2089CB1DE2AE7D3E45BA7E9CC293548546'
	},
	KatTest{
		cnt:   599
		key:   '000102030405060708090a0b0c0d0e0f'
		nonce: '101112131415161718191a1b1c1d1e1f'
		pt:    '202122232425262728292a2b2c2d2e2f3031'
		ad:    '30313233'
		ct:    'cf5337fcb70ec45d179e0c3f51bb25ac967a2e7062ee9bd80da6c72e3a9b43aed9e0'
	},
	KatTest{
		cnt:   600
		key:   '000102030405060708090a0b0c0d0e0f'
		nonce: '101112131415161718191a1b1c1d1e1f'
		pt:    '202122232425262728292a2b2c2d2e2f3031'
		ad:    '3031323334'
		ct:    '3076658cba8bf3bb6dccaa2f1255ee2e7db6f6493c7698f65f6860a7433a0f561e6c'
	},
	KatTest{
		cnt:   601
		key:   '000102030405060708090a0b0c0d0e0f'
		nonce: '101112131415161718191a1b1c1d1e1f'
		pt:    '202122232425262728292a2b2c2d2e2f3031'
		ad:    '303132333435'
		ct:    '9310c6dd8e9cbc3e406c0ebfbea312435f2c6975faf3b6b2b17ef1ea2503c3d31ef5'
	},
	KatTest{
		cnt:   602
		key:   '000102030405060708090a0b0c0d0e0f'
		nonce: '101112131415161718191a1b1c1d1e1f'
		pt:    '202122232425262728292a2b2c2d2e2f3031'
		ad:    '30313233343536'
		ct:    '6e024bd403f386eb9d1c56f459cfdcde1b2fdf8fd8be2faf0576c81e8d21c0dd8f8a'
	},
	KatTest{
		cnt:   603
		key:   '000102030405060708090A0B0C0D0E0F'
		nonce: '101112131415161718191A1B1C1D1E1F'
		pt:    '202122232425262728292A2B2C2D2E2F3031'
		ad:    '3031323334353637'
		ct:    'fabe2cb1e7eba6329a30080f26e7dc72503dfc57f4de06a334b7ebadca03b44b73e9'
	},
]

fn test_ascon_aead128_loop() {
	for n in 0 .. 256 {
		key := []u8{len: 16, init: rand.u8()}
		nonce := []u8{len: 16, init: rand.u8()}
		ad := []u8{len: int(rand.u8()), init: rand.u8()}
		txt := []u8{len: n, init: rand.u8()}
		e := encrypt(key, nonce, ad, txt)!
		d := decrypt(key, nonce, ad, e)!
		assert txt == d
	}
}

// kat_key is the key from the LWC_AEAD_KAT_128_128 vector above,
// reused here so the tamper checks run against a ciphertext that is already
// known to be correct.
fn kat_key() ![]u8 {
	return hex.decode('000102030405060708090a0b0c0d0e0f')!
}

fn kat_nonce() ![]u8 {
	return hex.decode('101112131415161718191a1b1c1d1e1f')!
}

fn test_aead128_nonce_size_and_overhead() {
	key := kat_key()!
	mut c := new_aead128(key)!

	// The accessors have to agree with the constants they are named after,
	// otherwise a caller sizing buffers from them would be wrong.
	assert c.nonce_size() == nonce_size
	assert c.nonce_size() == 16
	assert c.overhead() == tag_size
	assert c.overhead() == 16

	// The accessors do not depend on the key material, only on the scheme.
	mut other := new_aead128(hex.decode('ffffffffffffffffffffffffffffffff')!)!
	assert other.nonce_size() == c.nonce_size()
	assert other.overhead() == c.overhead()
}

fn test_aead128_module_constants_are_128_bit() {
	assert key_size == 16
	assert nonce_size == 16
	assert tag_size == 16
}

fn fixture_bytes(text string) []u8 {
	// The Ascon functions only read these views of string literals.
	return unsafe { text.str.vbytes(text.len) }
}

fn test_aead128_rejects_wrong_key_size() {
	nonce := kat_nonce()!
	msg := fixture_bytes('ascon')
	ad := []u8{}

	for n in [0, 15, 17, 32] {
		encrypt([]u8{len: n}, nonce, ad, msg) or {
			assert err.msg() == 'encrypt: invalid key size', 'key length ${n}'
			continue
		}
		assert false, 'one-shot encrypt accepted a ${n}-byte key'
	}

	new_aead128([]u8{len: 15}) or {
		assert err.msg() == 'invalid cipher key size'
		return
	}
	assert false, 'new_aead128 accepted a 15-byte key'
}

fn test_aead128_rejects_wrong_nonce_size() {
	key := kat_key()!
	msg := fixture_bytes('ascon')
	ad := []u8{}

	for n in [0, 15, 17] {
		encrypt(key, []u8{len: n}, ad, msg) or {
			assert err.msg() == 'encrypt: invalid nonce size', 'nonce length ${n}'
			continue
		}
		assert false, 'one-shot encrypt accepted a ${n}-byte nonce'
	}

	mut c := new_aead128(key) or { panic(err) }
	c.encrypt(msg, []u8{len: 15}, ad) or {
		assert err.msg() == 'encrypt: invalid nonce size'
		return
	}
	assert false, 'Aead128.encrypt accepted a 15-byte nonce'
}

fn test_aead128_ciphertext_length_is_message_plus_overhead() {
	key := kat_key()!
	nonce := kat_nonce()!
	mut c := new_aead128(key)!

	// Lengths crossing the 16-byte rate boundary and the 8-byte sub-block path,
	// so every branch of the message processing loop is exercised.
	for n in 0 .. 40 {
		msg := []u8{len: n, init: u8(n)}
		ad := []u8{len: n % 5, init: u8(0xa5)}

		oneshot := encrypt(key, nonce, ad, msg)!
		assert oneshot.len == msg.len + c.overhead(), 'message length ${n}'

		streaming := c.encrypt(msg, nonce, ad)!
		assert streaming.len == msg.len + c.overhead(), 'message length ${n}'
		assert streaming == oneshot, 'one-shot and Aead128 disagree at length ${n}'
	}
}

fn test_aead128_rejects_ciphertext_shorter_than_tag() {
	key := kat_key()!
	nonce := kat_nonce()!
	msg := fixture_bytes('ascon')
	ct := encrypt(key, nonce, []u8{}, msg)!

	for n in 0 .. ct.len - tag_size {
		short := ct[..n]
		decrypt(key, nonce, []u8{}, short) or {
			assert err.msg() == 'decrypt: invalid ciphertext size', 'ciphertext length ${n}'
			continue
		}
		assert false, 'one-shot decrypt accepted a ${n}-byte ciphertext'
	}

	mut c := new_aead128(key) or { panic(err) }
	for n in 0 .. ct.len - tag_size {
		c.decrypt(ct[..n], nonce, []) or {
			assert err.msg() == 'bad ciphertext size', 'ciphertext length ${n}'
			continue
		}
		assert false, 'Aead128.decrypt accepted a ${n}-byte ciphertext'
	}
}

fn test_aead128_every_ciphertext_byte_is_authenticated() {
	key := kat_key()!
	nonce := kat_nonce()!
	msg := fixture_bytes('the quick brown fox')
	ad := fixture_bytes('associated data')
	ct := encrypt(key, nonce, ad, msg)!

	// A single flipped bit anywhere must fail the tag check, in the ciphertext
	// body as well as in the appended tag itself.
	for i in 0 .. ct.len {
		mut bad := ct.clone()
		bad[i] ^= u8(0x01)

		decrypt(key, nonce, ad, bad) or {
			assert err.msg() == 'decrypt: unmatching tag', 'byte ${i}'
			continue
		}
		assert false, 'one-shot decrypt accepted a flip at byte ${i}'
	}
}

fn test_aead128_object_rejects_every_ciphertext_byte() {
	key := kat_key()!
	nonce := kat_nonce()!
	msg := fixture_bytes('the quick brown fox')
	ad := fixture_bytes('associated data')
	ct := encrypt(key, nonce, ad, msg)!
	mut c := new_aead128(key) or { panic(err) }

	for i in 0 .. ct.len {
		mut bad := ct.clone()
		bad[i] ^= u8(0x80)

		c.decrypt(bad, nonce, ad) or {
			assert err.msg() == 'Aead128.decrypt: unmatching tag', 'byte ${i}'
			continue
		}
		assert false, 'Aead128.decrypt accepted a flip at byte ${i}'
	}
}

fn test_aead128_rejects_wrong_associated_data() {
	key := kat_key()!
	nonce := kat_nonce()!
	msg := fixture_bytes('ascon associated data')
	ct := encrypt(key, nonce, fixture_bytes('original ad'), msg)!

	// Associated data is covered by the tag, so a mismatch has to fail.
	for other in ['original ae', 'original AD', '', 'original ad plus more'] {
		decrypt(key, nonce, other.bytes(), ct) or {
			assert err.msg() == 'decrypt: unmatching tag', 'ad "${other}"'
			continue
		}
		assert false, 'one-shot decrypt accepted ad "${other}"'
	}

	mut c := new_aead128(key) or { panic(err) }
	c.decrypt(ct, nonce, fixture_bytes('wrong ad')) or {
		assert err.msg() == 'Aead128.decrypt: unmatching tag'
		return
	}
	assert false, 'Aead128.decrypt accepted wrong associated data'
}

fn test_aead128_rejects_wrong_key() {
	key := kat_key()!
	nonce := kat_nonce()!
	msg := fixture_bytes('ascon key check')
	ct := encrypt(key, nonce, []u8{}, msg)!

	wrong := hex.decode('0f0e0d0c0b0a09080706050403020100')!
	decrypt(wrong, nonce, []u8{}, ct) or {
		assert err.msg() == 'decrypt: unmatching tag'
		return
	}
	assert false, 'one-shot decrypt accepted a different key'
}

fn test_aead128_instance_is_reusable() {
	key := kat_key()!
	nonce := kat_nonce()!
	msg := fixture_bytes('reuse me')
	ad := fixture_bytes('ad')

	mut c := new_aead128(key) or { panic(err) }
	first := c.encrypt(msg, nonce, ad)!
	for _ in 0 .. 4 {
		again := c.encrypt(msg, nonce, ad)!
		assert again == first
		assert c.decrypt(again, nonce, ad)! == msg
	}
	assert first == encrypt(key, nonce, ad, msg)!
}

// Covers the accessors of the Ascon digest types that ascon_test.v, hash_test.v,
// xof_test.v and cxof_test.v do not reach: Hash256.size, Hash256.block_size,
// Xof128.size, Xof128.block_size, CXof128.size, CXof128.block_size, and the
// three free methods.
//
// Every expectation against the published KAT is a vector; the remaining
// expectations are differential (two entry points into the same primitive) or
// measured with this compiler and recorded here.

// test_digest_size_matches_output_length checks that each digest's size accessor
// agrees with both its one-shot function and its streaming sum.
fn test_digest_size_matches_output_length() {
	// Ascon-Hash256 always produces a 256-bit checksum.
	assert hash256_size == 32

	hash_msg := fixture_bytes('anything at all')
	mut h := new_hash256()
	assert h.size() == 32
	assert h.sum([]u8{}) == sum256([]u8{})
	assert h.sum(hash_msg).len == 32
	assert h.sum(hash_msg) == sum256(hash_msg)

	// Ascon-XOF128 takes the output length at construction time.
	msg := fixture_bytes('message')
	for size in [1, 8, 16, 64, 100, 4096] {
		mut x := new_xof128(size)
		assert x.size() == size, 'xof size ${size}'
		assert x.sum(msg).len == size, 'xof size ${size}'

		oneshot := xof128(msg, size)!
		assert x.sum(msg) == oneshot, 'xof size ${size}'
	}

	// default_xof_size is the 512-bit size both defaults and _64 rely on.
	assert default_xof_size == 64
	mut d := new_xof128(default_xof_size)
	assert d.size() == 64

	cs := fixture_bytes('a customization string')
	for size in [1, 8, 64, 300] {
		mut cx := new_cxof128(size, cs)!
		assert cx.size() == size, 'cxof size ${size}'
		assert cx.sum(msg).len == size, 'cxof size ${size}'
		assert cx.sum(msg) == cxof128(msg, size, cs)!, 'cxof size ${size}'
	}
}

fn test_digest_block_size_is_eight_bytes() {
	// block_size is the rate of all three Ascon sponge variants here.
	assert block_size == 8

	assert new_hash256().block_size() == 8
	assert new_xof128(default_xof_size).block_size() == 8
	assert new_cxof128(default_xof_size, fixture_bytes('cs'))!.block_size() == 8
}

fn test_xof128_rejects_size_above_max_hash_size() {
	// max_hash_size is the documented ceiling, and the one-shot enforces it.
	assert max_hash_size == 4096

	short := []u8{len: max_hash_size + 1}
	if _ := xof128(short, max_hash_size + 1) {
		assert false, 'xof128 accepted a size above max_hash_size'
	} else {
		assert err.msg() == 'xof128: invalid size'
	}

	at_limit := []u8{len: max_hash_size}
	out := xof128(at_limit, max_hash_size)!
	assert out.len == max_hash_size
}

// NOTE: the two XOF constructors disagree about how they reject an
// out-of-range size: new_xof128 panics with 'new_xof128: invalid size' (xof.v:58,
// reached here with sizes 0 and max_hash_size + 1), while new_cxof128 returns an
// error. A panic cannot be asserted, so only new_cxof128's error is checked and
// new_xof128's panic is recorded as the current behaviour rather than pinned.
fn test_xof_constructors_disagree_on_bad_size() {
	assert max_hash_size == 4096

	if _ := new_cxof128(0, fixture_bytes('cs')) {
		assert false, 'new_cxof128 accepted size 0'
	} else {
		assert err.msg() == 'CXof128: invalid size'
	}

	new_cxof128(default_xof_size, []u8{len: max_cxof128_cstring + 1}) or {
		assert err.msg() == 'CXof128: custom string length exceed limit'
		return
	}
	assert false, 'new_cxof128 accepted an oversized customization string'
}

// NOTE: Xof128.read() panics when dst.len exceeds max_hash_size (xof.v:118)
// rather than returning an error, so only the accepted range is asserted.
fn test_xof128_read_matches_read_fraction() {
	msg := fixture_bytes('read fraction')

	// .read() produces exactly the ask-for length, and agrees with a sum of the
	// same length taken from the same message.
	for size in [1, 7, 8, 9, 64, 65] {
		mut x := new_xof128(default_xof_size)
		_ := x.write(msg)!
		mut dst := []u8{len: size}
		n := x.read(mut dst)!
		assert n == size, 'read size ${size}'
		assert dst == xof128(msg, size)!, 'read size ${size}'
	}

	// A zero length read changes nothing, which is what the guard says.
	mut y := new_xof128(default_xof_size)
	_ := y.write(msg)!
	mut empty := []u8{}
	n := y.read(mut empty)!
	assert n == 0
	assert empty.len == 0
}

// NOTE: free() is guarded by `$if prealloc { return }`. A default build is not a
// prealloc build, so the method reaches the free and the flag it sets.
// The observable effect is Digest.done, which also makes write() panic, so the
// flag is asserted rather than the panic exercised.
fn test_digest_free_marks_digest_done() {
	msg := fixture_bytes('message to absorb then free')

	mut h := new_hash256()
	_ := h.write(msg)!

	mut x := new_xof128(default_xof_size)
	_ := x.write(msg)!

	mut c := new_cxof128(default_xof_size, fixture_bytes('cs'))!
	_ := c.write(msg)!

	// free() needs an unsafe block at the call site.
	unsafe {
		h.free()
		x.free()
		c.free()
	}
	assert h.Digest.done
	assert x.Digest.done
	assert c.Digest.done

	// NOTE: free() sets the done flag but does not reset Digest.length, so the
	// count of buffered bytes survives the free. Pinned as the current
	// behaviour: the length is left at the 3 bytes written above.
	assert h.Digest.length == 3
	assert x.Digest.length == 3
	assert c.Digest.length == 3
}

// NOTE: free() sets Digest.done but leaves the accessors working, and the
// struct is not zeroed. That is the current contract, so it is pinned rather
// than corrected: every accessor still answers after a free.
fn test_digest_accessors_survive_free() {
	mut h := new_hash256()
	mut x := new_xof128(32)
	mut c := new_cxof128(32, fixture_bytes('cs'))!
	unsafe {
		h.free()
		x.free()
		c.free()
	}
	assert h.size() == 32
	assert h.block_size() == 8
	assert x.size() == 32
	assert x.block_size() == 8
	assert c.size() == 32
	assert c.block_size() == 8
}

// reset restores the initial state after absorption, so the digest produces the
// checksum of the message it is asked for again rather than accumulating.
fn test_digest_reset_reinitializes_state() {
	msg := fixture_bytes('absorbed')
	mut h := new_hash256()
	_ := h.write(msg)!
	assert h.sum([]u8{}) != sum256([]u8{})

	h.reset()
	assert h.sum([]u8{}) == sum256([]u8{})
	// The buffer was cleared, so a subsequent absorption starts clean.
	_ := h.write(msg)!
	assert h.sum([]u8{}) != sum256([]u8{})
}

fn test_xof_reset_matches_fresh_instance() {
	cs := fixture_bytes('cs for cxof')
	msg := fixture_bytes('absorbed then reset')

	mut x := new_xof128(default_xof_size)
	_ := x.write(msg)!
	used := x.sum([]u8{})
	assert used != xof128([]u8{}, default_xof_size)!

	// sum() works on a clone, so x is still usable and reset returns it to the
	// initial state a fresh instance starts from.
	x.reset()
	mut fresh := new_xof128(default_xof_size)
	assert x.sum([]u8{}) == fresh.sum([]u8{})

	mut c := new_cxof128(default_xof_size, cs)!
	_ := c.write(msg)!
	assert c.sum([]u8{}) != cxof128([]u8{}, default_xof_size, cs)!

	c.reset()
	mut fresh_c := new_cxof128(default_xof_size, cs)!
	assert c.sum([]u8{}) == fresh_c.sum([]u8{})
}

// XOF output of one length is the prefix of the output of a longer length:
// the squeeze phase emits successive rate blocks, so a 32-byte output is the
// first half of a 64-byte output. This holds for both Xof128 and CXof128.
fn test_xof_output_is_prefix_extendable() {
	msg := fixture_bytes('prefix extension')

	mut short := new_xof128(32)
	full := new_xof128(64)
	assert short.sum(msg) == full.sum(msg)[..32]

	cs := fixture_bytes('cs')
	mut cshort := new_cxof128(32, cs)!
	cfull := new_cxof128(64, cs)!
	assert cshort.sum(msg) == cfull.sum(msg)[..32]

	// The 64-byte form is cxof128_64, so this is the same property checked
	// against the module's other public entry point rather than against a
	// published vector for this customization string.
	kat_cs := fixture_bytes('LWC_CXOF128_TEST')
	kat_msg := fixture_bytes('the quick brown fox jumps over the lazy dog')
	mut k32 := new_cxof128(32, kat_cs)!
	assert k32.sum(kat_msg) == cxof128_64(kat_msg, kat_cs)![..32]
}

// CXof128 with an empty customization string is not the same as Xof128: the
// customization string length is absorbed first, so the two initial states
// differ even with nothing to absorb.
fn test_cxof128_empty_customization_is_not_xof128() {
	msg := fixture_bytes('same message')

	x := xof128(msg, default_xof_size)!
	c := cxof128(msg, default_xof_size, []u8{})!
	assert c != x

	// Two customization strings of the same length but different content differ.
	assert cxof128(msg, default_xof_size, fixture_bytes('a'))! != cxof128(msg,
		default_xof_size, fixture_bytes('b'))!
}

fn test_ascon_hash256_streaming_matches_one_shot() {
	empty_sum := sum256([]u8{})
	// 8 bytes is exactly one rate block, so 1, 7, 8 and 9 bytes straddle every
	// buffering path.
	for n in [1, 7, 8, 9, 16, 17, 63, 64, 65] {
		msg := []u8{len: n, init: u8(n)}
		oneshot := sum256(msg)

		mut h := new_hash256()
		for _ in 0 .. 3 {
			_ := h.write(msg)!
		}
		assert h.sum([]u8{}) == sum256(msg.repeat(3)), 'length ${n}'

		h.reset()
		_ := h.write(msg)!
		assert h.sum([]u8{}) == oneshot, 'length ${n}'

		// Byte at a time, to break a write across the block boundary.
		h.reset()
		for i in 0 .. n {
			_ := h.write(msg[i..i + 1])!
		}
		assert h.sum([]u8{}) == oneshot, 'length ${n} bytewise'

		// An empty write is a no-op, not an extra block.
		h.reset()
		_ := h.write([]u8{})!
		assert h.sum([]u8{}) == empty_sum
	}
}

fn test_xof128_streaming_matches_one_shot() {
	cs := fixture_bytes('cs')
	for n in [1, 7, 8, 9, 64, 65] {
		msg := []u8{len: n, init: u8(n)}
		exp := xof128(msg, default_xof_size)!

		mut x := new_xof128(default_xof_size)
		half := n / 2
		_ := x.write(msg[..half])!
		_ := x.write(msg[half..])!
		assert x.sum([]u8{}) == exp, 'length ${n}'

		// sum() does not consume the instance, so a second call gives the same
		// answer and a later write still contributes.
		x.reset()
		_ := x.write(msg)!
		assert x.sum([]u8{}) == exp, 'length ${n}'

		mut cx := new_cxof128(default_xof_size, cs)!
		_ := cx.write(msg[..half])!
		_ := cx.write(msg[half..])!
		assert cx.sum([]u8{}) == cxof128(msg, default_xof_size, cs)!, 'length ${n}'
	}
}

fn test_ascon_hash256_kat_is_reachable_from_hex() {
	// The first two rows of the LWC_HASH_KAT_128_256 vector, which hash_test.v
	// also covers, reached through hex rather than a `.v` const so the decoding
	// path is exercised independently of the shared table.
	empty := hex.decode('')!
	assert hex.encode(sum256(empty)) == '0b3be5850f2f6b98caf29f8fdea89b64a1fa70aa249b8f839bd53baa304d92b2'

	zero := hex.decode('00')!
	assert hex.encode(sum256(zero)) == '0728621035af3ed2bca03bf6fde900f9456f5330e4b5ee23e7f6a1e70291bc80'
}

struct HashTest {
	count int
	msg   string
	md    string
}

// This test material mostly taken and adapted from Known-Answer-Test (KAT) of reference implementation.
// See at https://github.com/ascon/ascon-c/blob/main/crypto_hash/asconhash256/LWC_HASH_KAT_128_256.txt
fn test_hash256_sum_chunked() ! {
	item := HashTest{
		count: 500
		msg:   '000102030405060708090A0B0C0D0E0F101112131415161718191A1B1C1D1E1F202122232425262728292A2B2C2D2E2F303132333435363738393A3B3C3D3E3F404142434445464748494A4B4C4D4E4F505152535455565758595A5B5C5D5E5F606162636465666768696A6B6C6D6E6F707172737475767778797A7B7C7D7E7F808182838485868788898A8B8C8D8E8F909192939495969798999A9B9C9D9E9FA0A1A2A3A4A5A6A7A8A9AAABACADAEAFB0B1B2B3B4B5B6B7B8B9BABBBCBDBEBFC0C1C2C3C4C5C6C7C8C9CACBCCCDCECFD0D1D2D3D4D5D6D7D8D9DADBDCDDDEDFE0E1E2E3E4E5E6E7E8E9EAEBECEDEEEFF0F1F2F3F4F5F6F7F8F9FAFBFCFDFEFF000102030405060708090A0B0C0D0E0F101112131415161718191A1B1C1D1E1F202122232425262728292A2B2C2D2E2F303132333435363738393A3B3C3D3E3F404142434445464748494A4B4C4D4E4F505152535455565758595A5B5C5D5E5F606162636465666768696A6B6C6D6E6F707172737475767778797A7B7C7D7E7F808182838485868788898A8B8C8D8E8F909192939495969798999A9B9C9D9E9FA0A1A2A3A4A5A6A7A8A9AAABACADAEAFB0B1B2B3B4B5B6B7B8B9BABBBCBDBEBFC0C1C2C3C4C5C6C7C8C9CACBCCCDCECFD0D1D2D3D4D5D6D7D8D9DADBDCDDDEDFE0E1E2E3E4E5E6E7E8E9EAEBECEDEEEFF0F1F2'
		md:    '8174F5E8DFC9441DBB7A183D56F431B1AEF9513E747A3878BB806BAE27655E3E'
	}
	msg := hex.decode(item.msg)!
	md := hex.decode(item.md)!
	// One shoot sum256 function
	md0 := sum256(msg)
	assert md0 == md

	// Digest based
	mut h := new_hash256()
	expected_md := h.sum(msg)
	assert expected_md == md

	// with multistep
	h.reset()
	_ := h.Digest.absorb(msg)
	h.Digest.finish()
	mut dst := []u8{len: hash256_size}
	h.Digest.squeeze(mut dst)
	assert dst == md

	// with splitted message
	msg0 := msg[0..200]
	msg1 := msg[200..400]
	msg2 := msg[400..]
	h.reset()
	_ := h.Digest.absorb(msg0)
	_ := h.Digest.absorb(msg1)
	_ := h.Digest.absorb(msg2)
	h.Digest.finish()
	h.Digest.squeeze(mut dst)
	assert dst == md

	// with arrays chunk
	h.reset()
	chunks := arrays.chunk[u8](msg, 200)
	mut n := 0
	for chunk in chunks {
		n += h.Digest.absorb(chunk)
	}
	assert n == msg.len
	h.Digest.finish()
	h.Digest.squeeze(mut dst)
	assert dst == md

	// with sum
	h.reset()
	for chunk in chunks {
		n += h.write(chunk)!
	}
	chunked_md := h.sum([]u8{})
	assert chunked_md == md
}

fn test_hash256_sum_kat() ! {
	for item in ascon_hash256_test_data {
		msg := hex.decode(item.msg)!
		md := hex.decode(item.md)!
		out := sum256(msg)
		assert out == md

		// work with Digest opaque
		mut h := new_hash256()
		exp_md := h.sum(msg)
		assert exp_md == md

		// Lets work in streaming-way
		chunks := arrays.chunk[u8](msg, 7)
		h.reset()
		mut tot := 0
		for chunk in chunks {
			n := h.write(chunk)!
			tot += n
		}
		assert msg.len == tot

		chunked_md := h.sum([]u8{})
		assert chunked_md == md
	}
}

const ascon_hash256_test_data = [
	HashTest{
		count: 1
		msg:   ''
		md:    '0b3be5850f2f6b98caf29f8fdea89b64a1fa70aa249b8f839bd53baa304d92b2'
	},
	HashTest{
		count: 2
		msg:   '00'
		md:    '0728621035af3ed2bca03bf6fde900f9456f5330e4b5ee23e7f6a1e70291bc80'
	},
	HashTest{
		count: 3
		msg:   '0001'
		md:    '6115e7c9c4081c2797fc8fe1bc57a836afa1c5381e556dd583860ca2dfb48dd2'
	},
	HashTest{
		count: 4
		msg:   '000102'
		md:    '265ab89a609f5a05dca57e83fbba700f9a2d2c4211ba4cc9f0a1a369e17b915c'
	},
	HashTest{
		count: 5
		msg:   '00010203'
		md:    'd7e4c7ed9b8a325cd08b9ef259f8877054ecd8304fe1b2d7fd847137df6727ee'
	},
	HashTest{
		count: 6
		msg:   '0001020304'
		md:    'c7b28962d4f5c2211f466f83d3c57ae1504387e2a326949747a8376447a6bb51'
	},
	HashTest{
		count: 7
		msg:   '000102030405'
		md:    'dc0c6748af8ffe63e1084aa3e5786a194685c88c21348b29e184fb50409703bc'
	},
	HashTest{
		count: 8
		msg:   '00010203040506'
		md:    '3e4d273ba69b3b9c53216107e88b75cdbeedbcbf8faf0219c3928ab62b116577'
	},
	HashTest{
		count: 9
		msg:   '0001020304050607'
		md:    'b88e497ae8e6fb641b87ef622eb8f2fca0ed95383f7ffebe167acf1099ba764f'
	},
	HashTest{
		count: 10
		msg:   '000102030405060708'
		md:    '94269C30E0296E1EC86655041841823EFA1927F520FD58C8E9BCE6197878C1A6'
	},
	HashTest{
		count: 500
		msg:   '000102030405060708090A0B0C0D0E0F101112131415161718191A1B1C1D1E1F202122232425262728292A2B2C2D2E2F303132333435363738393A3B3C3D3E3F404142434445464748494A4B4C4D4E4F505152535455565758595A5B5C5D5E5F606162636465666768696A6B6C6D6E6F707172737475767778797A7B7C7D7E7F808182838485868788898A8B8C8D8E8F909192939495969798999A9B9C9D9E9FA0A1A2A3A4A5A6A7A8A9AAABACADAEAFB0B1B2B3B4B5B6B7B8B9BABBBCBDBEBFC0C1C2C3C4C5C6C7C8C9CACBCCCDCECFD0D1D2D3D4D5D6D7D8D9DADBDCDDDEDFE0E1E2E3E4E5E6E7E8E9EAEBECEDEEEFF0F1F2F3F4F5F6F7F8F9FAFBFCFDFEFF000102030405060708090A0B0C0D0E0F101112131415161718191A1B1C1D1E1F202122232425262728292A2B2C2D2E2F303132333435363738393A3B3C3D3E3F404142434445464748494A4B4C4D4E4F505152535455565758595A5B5C5D5E5F606162636465666768696A6B6C6D6E6F707172737475767778797A7B7C7D7E7F808182838485868788898A8B8C8D8E8F909192939495969798999A9B9C9D9E9FA0A1A2A3A4A5A6A7A8A9AAABACADAEAFB0B1B2B3B4B5B6B7B8B9BABBBCBDBEBFC0C1C2C3C4C5C6C7C8C9CACBCCCDCECFD0D1D2D3D4D5D6D7D8D9DADBDCDDDEDFE0E1E2E3E4E5E6E7E8E9EAEBECEDEEEFF0F1F2'
		md:    '8174F5E8DFC9441DBB7A183D56F431B1AEF9513E747A3878BB806BAE27655E3E'
	},
	HashTest{
		count: 501
		msg:   '000102030405060708090A0B0C0D0E0F101112131415161718191A1B1C1D1E1F202122232425262728292A2B2C2D2E2F303132333435363738393A3B3C3D3E3F404142434445464748494A4B4C4D4E4F505152535455565758595A5B5C5D5E5F606162636465666768696A6B6C6D6E6F707172737475767778797A7B7C7D7E7F808182838485868788898A8B8C8D8E8F909192939495969798999A9B9C9D9E9FA0A1A2A3A4A5A6A7A8A9AAABACADAEAFB0B1B2B3B4B5B6B7B8B9BABBBCBDBEBFC0C1C2C3C4C5C6C7C8C9CACBCCCDCECFD0D1D2D3D4D5D6D7D8D9DADBDCDDDEDFE0E1E2E3E4E5E6E7E8E9EAEBECEDEEEFF0F1F2F3F4F5F6F7F8F9FAFBFCFDFEFF000102030405060708090A0B0C0D0E0F101112131415161718191A1B1C1D1E1F202122232425262728292A2B2C2D2E2F303132333435363738393A3B3C3D3E3F404142434445464748494A4B4C4D4E4F505152535455565758595A5B5C5D5E5F606162636465666768696A6B6C6D6E6F707172737475767778797A7B7C7D7E7F808182838485868788898A8B8C8D8E8F909192939495969798999A9B9C9D9E9FA0A1A2A3A4A5A6A7A8A9AAABACADAEAFB0B1B2B3B4B5B6B7B8B9BABBBCBDBEBFC0C1C2C3C4C5C6C7C8C9CACBCCCDCECFD0D1D2D3D4D5D6D7D8D9DADBDCDDDEDFE0E1E2E3E4E5E6E7E8E9EAEBECEDEEEFF0F1F2F3'
		md:    'E73D4DDB9D248BF2C0F8D49892D7455A4C3053153DE7F79BA4487C7D823F605C'
	},
	HashTest{
		count: 502
		msg:   '000102030405060708090A0B0C0D0E0F101112131415161718191A1B1C1D1E1F202122232425262728292A2B2C2D2E2F303132333435363738393A3B3C3D3E3F404142434445464748494A4B4C4D4E4F505152535455565758595A5B5C5D5E5F606162636465666768696A6B6C6D6E6F707172737475767778797A7B7C7D7E7F808182838485868788898A8B8C8D8E8F909192939495969798999A9B9C9D9E9FA0A1A2A3A4A5A6A7A8A9AAABACADAEAFB0B1B2B3B4B5B6B7B8B9BABBBCBDBEBFC0C1C2C3C4C5C6C7C8C9CACBCCCDCECFD0D1D2D3D4D5D6D7D8D9DADBDCDDDEDFE0E1E2E3E4E5E6E7E8E9EAEBECEDEEEFF0F1F2F3F4F5F6F7F8F9FAFBFCFDFEFF000102030405060708090A0B0C0D0E0F101112131415161718191A1B1C1D1E1F202122232425262728292A2B2C2D2E2F303132333435363738393A3B3C3D3E3F404142434445464748494A4B4C4D4E4F505152535455565758595A5B5C5D5E5F606162636465666768696A6B6C6D6E6F707172737475767778797A7B7C7D7E7F808182838485868788898A8B8C8D8E8F909192939495969798999A9B9C9D9E9FA0A1A2A3A4A5A6A7A8A9AAABACADAEAFB0B1B2B3B4B5B6B7B8B9BABBBCBDBEBFC0C1C2C3C4C5C6C7C8C9CACBCCCDCECFD0D1D2D3D4D5D6D7D8D9DADBDCDDDEDFE0E1E2E3E4E5E6E7E8E9EAEBECEDEEEFF0F1F2F3F4'
		md:    'B73FA04079263F6A733B67466552784B436138F41F80B72C4D5D03934B72207D'
	},
]

// This test mostly taken from https://docs.rs/ascon/latest/src/ascon/lib.rs.html
fn test_ascon_round_p6() {
	mut s := State{
		e0: u64(0x0123456789abcdef)
		e1: 0xef0123456789abcd
		e2: 0xcdef0123456789ab
		e3: 0xabcdef0123456789
		e4: 0x89abcdef01234567
	}
	ascon_pnr(mut s, .ascon_prnd_6)
	assert s.e0 == u64(0xc27b505c635eb07f)
	assert s.e1 == u64(0xd388f5d2a72046fa)
	assert s.e2 == u64(0x9e415c204d7b15e7)
	assert s.e3 == u64(0xce0d71450fe44581)
	assert s.e4 == u64(0xdd7c5fef57befe48)
}

fn test_ascon_round_p8() {
	mut s := State{
		e0: u64(0x0123456789abcdef)
		e1: 0xef0123456789abcd
		e2: 0xcdef0123456789ab
		e3: 0xabcdef0123456789
		e4: 0x89abcdef01234567
	}
	ascon_pnr(mut s, .ascon_prnd_8)
	assert s.e0 == u64(0x67ed228272f46eee)
	assert s.e1 == u64(0x80bc0b097aad7944)
	assert s.e2 == u64(0x2fa599382c6db215)
	assert s.e3 == u64(0x368133fae2f7667a)
	assert s.e4 == u64(0x28cefb195a7c651c)
}

fn test_ascon_round_p12() {
	mut s := State{
		e0: u64(0x0123456789abcdef)
		e1: 0xef0123456789abcd
		e2: 0xcdef0123456789ab
		e3: 0xabcdef0123456789
		e4: 0x89abcdef01234567
	}
	ascon_pnr(mut s, .ascon_prnd_12)
	assert s.e0 == u64(0x206416dfc624bb14)
	assert s.e1 == u64(0x1b0c47a601058aab)
	assert s.e2 == u64(0x8934cfc93814cddd)
	assert s.e3 == u64(0xa9738d287a748e4b)
	assert s.e4 == u64(0xddd934f058afc7e1)
}

// This test for Xof128 with 512-bits outputs
struct XofTest {
	count int
	msg   string
	md    string
}

fn test_xof128() ! {
	for item in xof128_test_data {
		msg := hex.decode(item.msg)!
		md := hex.decode(item.md)!
		out := xof128_64(msg)!
		assert out == md

		// With Xof128Digest opaque
		mut x := new_xof128(default_xof_size)
		md0 := x.sum(msg)
		assert md0 == md

		// test .read()
		x.reset()
		mut dst := []u8{len: 64}
		_ := x.write(msg)!
		nr := x.read(mut dst)!
		assert nr == 64
		assert dst == md

		// with chunked messages
		x.reset()
		chunks := arrays.chunk[u8](msg, 20)
		mut tot := 0
		for chunk in chunks {
			n := x.write(chunk)!
			tot += n
		}
		assert msg.len == tot

		chunked_md := x.sum([]u8{})
		assert chunked_md == md
	}
}

const xof128_test_data = [
	XofTest{
		count: 1
		msg:   ''
		md:    '473d5e6164f58b39dfd84aacdb8ae42ec2d91fed33388ee0d960d9b3993295c6ad77855a5d3b13fe6ad9e6098988373af7d0956d05a8f1665d2c67d1a3ad10ff'
	},
	XofTest{
		count: 2
		msg:   '00'
		md:    '51430e0438ecdf642b393630d977625f5f337656ba58ab1e960784ac32a16e0d446405551f5469384f8ea283cf12e64fa72c426bfebaea3aa1529e2c4ab23a2f'
	},
	XofTest{
		count: 3
		msg:   '0001'
		md:    'a05383077af971d3830bd37e7b981497a773d441db077c6494cc73125953846eb6427fba4cd308ff90a11385d51101341bf5379249217bfdace9cca1148cc966'
	},
	XofTest{
		count: 4
		msg:   '000102'
		md:    '9c96f31c3e7bdfdc5ef6ba836f760a0d6548d94dd0a512033022c9242e8ba916c30c3961d37d7dd7282e2191494d60dc5058588b276c60c90be2aaa7e7013d96'
	},
	XofTest{
		count: 5
		msg:   '00010203'
		md:    '21f7fd74588e244af45f9016b8db19b857ec5e6208978cfc1b4611ed91fb38f87e8f82a6409fb2b77acfbba8862aa22a7b0c98c1c01d5a4fdf64827b450fa1eb'
	},
	XofTest{
		count: 6
		msg:   '0001020304'
		md:    'd647cc91aafff06a486f00a33fdfe9222f08b94da3b17804da9aaae167b4285dd6395e2a61fded3cf73c99774aff7066f74f7698f4824ba538602087d7c267fa'
	},
	XofTest{
		count: 7
		msg:   '000102030405'
		md:    '4793fbe6aa7688e52cd3a97a2685c68b218e0ca8754307956509974ab107d8ba19070424d5dfd336c3fc1250a273b9146f9f26d7658b9e213c37aebbe74abc6e'
	},
	XofTest{
		count: 8
		msg:   '00010203040506'
		md:    '7ae562db37212a9acd2673ecfd5b4f1c5cb2e6f64ebf00aa7f6ef8dc82c448d5fe11cd91f4368c37690d79e5de0ca8ad419e1918ce8dab2d42363e9476638a7b'
	},
	XofTest{
		count: 9
		msg:   '0001020304050607'
		md:    '8d1886f5d3ec4af8d15b44bc62b74da6ea91bc28fb82f9c34079b5ed6e38b6c951803d7dfb3c5e512a0ef5e4060062a6fd067f9c73ef9bee527411bda67fc896'
	},
	XofTest{
		count: 10
		msg:   '000102030405060708'
		md:    'db3013bfbbd132dc1d3152fd955ed48f7cbb675e9ad2a2fecf92b74c957592e0c89959e81c16fd07ead9eeb8e40359c497aa20258b43d87ec69ad0bb0993fd38'
	},
	XofTest{
		count: 601
		msg:   '000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f202122232425262728292a2b2c2d2e2f303132333435363738393a3b3c3d3e3f404142434445464748494a4b4c4d4e4f505152535455565758595a5b5c5d5e5f606162636465666768696a6b6c6d6e6f707172737475767778797a7b7c7d7e7f808182838485868788898a8b8c8d8e8f909192939495969798999a9b9c9d9e9fa0a1a2a3a4a5a6a7a8a9aaabacadaeafb0b1b2b3b4b5b6b7b8b9babbbcbdbebfc0c1c2c3c4c5c6c7c8c9cacbcccdcecfd0d1d2d3d4d5d6d7d8d9dadbdcdddedfe0e1e2e3e4e5e6e7e8e9eaebecedeeeff0f1f2f3f4f5f6f7f8f9fafbfcfdfeff000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f202122232425262728292a2b2c2d2e2f303132333435363738393a3b3c3d3e3f404142434445464748494a4b4c4d4e4f505152535455565758595a5b5c5d5e5f606162636465666768696a6b6c6d6e6f707172737475767778797a7b7c7d7e7f808182838485868788898a8b8c8d8e8f909192939495969798999a9b9c9d9e9fa0a1a2a3a4a5a6a7a8a9aaabacadaeafb0b1b2b3b4b5b6b7b8b9babbbcbdbebfc0c1c2c3c4c5c6c7c8c9cacbcccdcecfd0d1d2d3d4d5d6d7d8d9dadbdcdddedfe0e1e2e3e4e5e6e7e8e9eaebecedeeeff0f1f2f3f4f5f6f7f8f9fafbfcfdfeff000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f202122232425262728292a2b2c2d2e2f303132333435363738393a3b3c3d3e3f404142434445464748494a4b4c4d4e4f5051525354555657'
		md:    '8fbbce48a72faf257e06df9408d4b6e11d35a86dfc29c0f106cb86128a2fe94208dcc8df4a439978cdb77f53317cbe5507b7f33da590be10a424d4ef60b37036'
	},
	XofTest{
		count: 602
		msg:   '000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f202122232425262728292a2b2c2d2e2f303132333435363738393a3b3c3d3e3f404142434445464748494a4b4c4d4e4f505152535455565758595a5b5c5d5e5f606162636465666768696a6b6c6d6e6f707172737475767778797a7b7c7d7e7f808182838485868788898a8b8c8d8e8f909192939495969798999a9b9c9d9e9fa0a1a2a3a4a5a6a7a8a9aaabacadaeafb0b1b2b3b4b5b6b7b8b9babbbcbdbebfc0c1c2c3c4c5c6c7c8c9cacbcccdcecfd0d1d2d3d4d5d6d7d8d9dadbdcdddedfe0e1e2e3e4e5e6e7e8e9eaebecedeeeff0f1f2f3f4f5f6f7f8f9fafbfcfdfeff000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f202122232425262728292a2b2c2d2e2f303132333435363738393a3b3c3d3e3f404142434445464748494a4b4c4d4e4f505152535455565758595a5b5c5d5e5f606162636465666768696a6b6c6d6e6f707172737475767778797a7b7c7d7e7f808182838485868788898a8b8c8d8e8f909192939495969798999a9b9c9d9e9fa0a1a2a3a4a5a6a7a8a9aaabacadaeafb0b1b2b3b4b5b6b7b8b9babbbcbdbebfc0c1c2c3c4c5c6c7c8c9cacbcccdcecfd0d1d2d3d4d5d6d7d8d9dadbdcdddedfe0e1e2e3e4e5e6e7e8e9eaebecedeeeff0f1f2f3f4f5f6f7f8f9fafbfcfdfeff000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f202122232425262728292a2b2c2d2e2f303132333435363738393a3b3c3d3e3f404142434445464748494a4b4c4d4e4f505152535455565758'
		md:    'b4ca30047dc94ed770e45f4fa07b25a049d4a149a78227e25625cec2cbee7cfdd7d3cfb2635a38770e04009de348726364f648984ef47e9bc90c2a3c0526b227'
	},
]

fn test_xof128_read_advances() {
	msg := hex.decode('00')!
	md := hex.decode('51430e0438ecdf642b393630d977625f5f337656ba58ab1e960784ac32a16e0d446405551f5469384f8ea283cf12e64fa72c426bfebaea3aa1529e2c4ab23a2f')!
	mut x := new_xof128(64)
	x.write(msg)!
	// two consecutive reads must continue the stream, not restart it
	mut d1 := []u8{len: 32}
	mut d2 := []u8{len: 32}
	x.read(mut d1)!
	x.read(mut d2)!
	assert d1 == md[..32]
	assert d2 == md[32..]
	// reading the same stream in one go must give the same bytes
	mut whole := []u8{len: 64}
	x.reset()
	x.write(msg)!
	x.read(mut whole)!
	assert whole == md
}

fn test_xof128_read_in_eight_byte_blocks() {
	msg := hex.decode('00')!
	md := hex.decode('51430e0438ecdf642b393630d977625f5f337656ba58ab1e960784ac32a16e0d446405551f5469384f8ea283cf12e64fa72c426bfebaea3aa1529e2c4ab23a2f')!
	mut x := new_xof128(64)
	x.write(msg)!
	mut acc := []u8{}
	for _ in 0 .. 8 {
		mut c := []u8{len: 8}
		x.read(mut c)!
		acc << c
	}
	assert acc == md
}

fn test_xof128_read_partial_blocks() ! {
	for item in xof128_test_data {
		msg := hex.decode(item.msg)!
		md := hex.decode(item.md)!
		for size in [1, 3, 7, 8, 9]! {
			mut x := new_xof128(64)
			x.write(msg)!
			mut empty := []u8{}
			assert x.read(mut empty)! == 0
			mut out := []u8{cap: md.len}
			for out.len < md.len {
				n := if md.len - out.len < size { md.len - out.len } else { size }
				mut part := []u8{len: n}
				assert x.read(mut part)! == n
				out << part
				assert x.read(mut empty)! == 0
			}
			assert out == md
			x.reset()
			x.write(msg)!
			mut whole := []u8{len: md.len}
			x.read(mut whole)!
			assert whole == md
		}
	}
}

fn test_xof_clone_preserves_partial_output_position() ! {
	msg := [u8(0)]
	md := xof128(msg, 64)!
	mut parent := new_xof128(64)
	parent.write(msg)!
	mut start := []u8{len: 3}
	parent.read(mut start)!
	mut child := parent.clone()
	mut part := []u8{len: 9}
	child.read(mut part)!
	assert part == md[3..12]
	parent.reset()
	parent.write([u8(0xff)])!
	mut rest := []u8{len: 52}
	child.read(mut rest)!
	assert rest == md[12..]
}

fn test_cxof_clone_preserves_partial_output_position() ! {
	msg := [u8(0)]
	cs := [u8(0x10), 0x11]
	md := cxof128(msg, 64, cs)!
	mut parent := new_cxof128(64, cs)!
	parent.write(msg)!
	mut start := []u8{len: 3}
	parent.read(mut start)!
	mut child := parent.clone()
	mut part := []u8{len: 9}
	child.read(mut part)!
	assert part == md[3..12]
	parent.reset()
	parent.write([u8(0xff)])!
	mut rest := []u8{len: 52}
	child.read(mut rest)!
	assert rest == md[12..]
}

struct CxofTest {
	count int
	msg   string
	z     string
	md    string
}

// Known Answer Tests (KAT) with 512-bits output for Ascon-CXOF128
fn test_cxof128() ! {
	for item in cxof128_test_data {
		msg := hex.decode(item.msg)!
		z := hex.decode(item.z)!
		md := hex.decode(item.md)!

		out := cxof128_64(msg, z)!
		assert md == out

		// With Xof128Digest opaque
		mut cx := new_cxof128(default_xof_size, z)!
		md0 := cx.sum(msg)
		assert md0 == md

		// test .read()
		cx.reset()
		mut dst := []u8{len: 64}
		_ := cx.write(msg)!
		nr := cx.read(mut dst)!
		assert nr == 64
		assert dst == md

		// with chunked messages
		cx.reset()
		chunks := arrays.chunk[u8](msg, 20)
		mut tot := 0
		for chunk in chunks {
			n := cx.write(chunk)!
			tot += n
		}
		assert msg.len == tot

		chunked_md := cx.sum([]u8{})
		assert chunked_md == md
	}
}

const cxof128_test_data = [
	CxofTest{
		count: 1
		msg:   ''
		z:     ''
		md:    '4f50159ef70bb3dad8807e034eaebd44c4fa2cbbc8cf1f05511ab66cdcc529905ca12083fc186ad899b270b1473dc5f7ec88d1052082dcdfe69fb75d269e7b74'
	},
	CxofTest{
		count: 2
		msg:   ''
		z:     '10'
		md:    '0c93a483e7d574d49fe52cce03ee646117977d57a8aa57704ab4daf44b501430ff6ac11a5d1fd6f2154b5c65728268270c8bb578508487b8965718ada6272fd6'
	},
	CxofTest{
		count: 3
		msg:   ''
		z:     '1011'
		md:    'd1106c7622e79fe955bd9d79e03b918e770fe0e0cddde28beb924b02c5fc936b33acca299c89eca5d71886cbbfa4d54a21c55fde2b679f5e2488063a1719dc32'
	},
	CxofTest{
		count: 4
		msg:   ''
		z:     '101112'
		md:    '6a53a6dbf1bec15a79ce1214ff76a4d6bb16f60cfa56bf2c218aec5e160372117d2a2e647b128624e9b1d2259faf083f2bedd0fc751a2e2ff268d0ee026b6449'
	},
	CxofTest{
		count: 5
		msg:   ''
		z:     '10111213'
		md:    'cc333dd5b4ea61abe4376d61058b16df5eda7056299865ed7d25f43ac5b8541574608bd95ab0a3c3b74abd4abf9e50e63be6efe1b836b58595d8c47705c4dffb'
	},
	CxofTest{
		count: 6
		msg:   ''
		z:     '1011121314'
		md:    '8ee69d28b1bf3eafacf1e169fd10b6b7b72a7e2aaf0625e8e7c00153833b7224ed8c8c127b9808352c5647f9e862958d6de9eb93c4a236d59ecd84665e7164d9'
	},
	CxofTest{
		count: 7
		msg:   ''
		z:     '101112131415'
		md:    '3681695c40d83f60b401ecfa14bc03780ad474438f74b823eec9f0d5a375c13488803d3b4b8c8d4acd03186039f905fa15c7860dd0e9d566f31cd9e5822a937c'
	},
	CxofTest{
		count: 8
		msg:   ''
		z:     '10111213141516'
		md:    '717a9ba3b3c00f4078572b2d3fb3f0a86d45f70bc4e1cd89cb7a952bfa64162383735534ecbe0a7e62e7592cf447404db0361d98c2237245688ead15c05ae59b'
	},
	CxofTest{
		count: 9
		msg:   ''
		z:     '1011121314151617'
		md:    '61324766441dd6c11e1736bad1d2185820885ed76fe2ce537775a6e855eeafd2a6651b5e862a44982765f8b4c7cbe9c8b354f569ead6abc62cc9b7cdd72e0cb3'
	},
	CxofTest{
		count: 10
		msg:   ''
		z:     '101112131415161718'
		md:    '32fde6b9d290f56fc74aac9368f32c69973e1bab35d96118db7181aae577687673c01a9e35327aded556987eed3441d4f42ec36b0c198498d9e7f357b948d560'
	},
	CxofTest{
		count: 11
		msg:   ''
		z:     '10111213141516171819'
		md:    '690fc893055910d7d1d38055cf5589bbbe6b82bf175847ab3e0fd9a578b044dcb42be2932067eaa563a09e634581f34c2b4cfb38e1b06841b45b7b34c746d6dd'
	},
	CxofTest{
		count: 12
		msg:   ''
		z:     '101112131415161718191a'
		md:    'ecdab5b15324f99a1709be26fc329d305bd475e5f39bc2b63788792166ad08fe720ccd14e0a4de7d83ede1c7744929dc509c73748d6661a3d3215995357d3f88'
	},
	CxofTest{
		count: 13
		msg:   ''
		z:     '101112131415161718191a1b'
		md:    'ec2ba3309cfa6d6d0b581374e7c020ad17c330ea2b76d48724a415dceca3859c11146c2f64e52e44d27b1c44fd27476990a2e959b9998827a527a7e69089895f'
	},
	CxofTest{
		count: 14
		msg:   ''
		z:     '101112131415161718191a1b1c'
		md:    '659a59bc7fdece2f1bafa9f1bfb4c262043f74da550f85c902c9c4302adfcf898fbcd74c92d67bded153137e0d32ccba88767354be99103dfeb59c686ca98dea'
	},
	CxofTest{
		count: 15
		msg:   ''
		z:     '101112131415161718191a1b1c1d'
		md:    '17756044b742028b508d797c2c75a0722dde763c59d3fe5f70435b82faca5a80fe9c5ec9f3c59072ae48f37a241281c25d2e903c9d9290128265f1fe92b80bed'
	},
]

fn test_cxof128_read_partial_blocks() ! {
	for item in cxof128_test_data {
		msg := hex.decode(item.msg)!
		cs := hex.decode(item.z)!
		md := hex.decode(item.md)!
		for size in [1, 3, 7, 8, 9]! {
			mut x := new_cxof128(64, cs)!
			x.write(msg)!
			mut empty := []u8{}
			assert x.read(mut empty)! == 0
			mut out := []u8{cap: md.len}
			for out.len < md.len {
				n := if md.len - out.len < size { md.len - out.len } else { size }
				mut part := []u8{len: n}
				assert x.read(mut part)! == n
				out << part
				assert x.read(mut empty)! == 0
			}
			assert out == md
			x.reset()
			x.write(msg)!
			mut whole := []u8{len: md.len}
			x.read(mut whole)!
			assert whole == md
		}
	}
}
