// Copyright ©2025 blackshirt.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
//
module ascon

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

fn test_aead128_rejects_wrong_key_size() {
	nonce := kat_nonce()!
	msg := 'ascon'.bytes()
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
	msg := 'ascon'.bytes()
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
	msg := 'ascon'.bytes()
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
	msg := 'the quick brown fox'.bytes()
	ad := 'associated data'.bytes()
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
	msg := 'the quick brown fox'.bytes()
	ad := 'associated data'.bytes()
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
	msg := 'ascon associated data'.bytes()
	ct := encrypt(key, nonce, 'original ad'.bytes(), msg)!

	// Associated data is covered by the tag, so a mismatch has to fail.
	for other in ['original ae', 'original AD', '', 'original ad plus more'] {
		decrypt(key, nonce, other.bytes(), ct) or {
			assert err.msg() == 'decrypt: unmatching tag', 'ad "${other}"'
			continue
		}
		assert false, 'one-shot decrypt accepted ad "${other}"'
	}

	mut c := new_aead128(key) or { panic(err) }
	c.decrypt(ct, nonce, 'wrong ad'.bytes()) or {
		assert err.msg() == 'Aead128.decrypt: unmatching tag'
		return
	}
	assert false, 'Aead128.decrypt accepted wrong associated data'
}

fn test_aead128_rejects_wrong_key() {
	key := kat_key()!
	nonce := kat_nonce()!
	msg := 'ascon key check'.bytes()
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
	msg := 'reuse me'.bytes()
	ad := 'ad'.bytes()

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

	mut h := new_hash256()
	assert h.size() == 32
	assert h.sum([]u8{}) == sum256([]u8{})
	assert h.sum('anything at all'.bytes()).len == 32
	assert h.sum('anything at all'.bytes()) == sum256('anything at all'.bytes())

	// Ascon-XOF128 takes the output length at construction time.
	for size in [1, 8, 16, 64, 100, 4096] {
		mut x := new_xof128(size)
		assert x.size() == size, 'xof size ${size}'
		assert x.sum('message'.bytes()).len == size, 'xof size ${size}'

		oneshot := xof128('message'.bytes(), size)!
		assert x.sum('message'.bytes()) == oneshot, 'xof size ${size}'
	}

	// default_xof_size is the 512-bit size both defaults and _64 rely on.
	assert default_xof_size == 64
	mut d := new_xof128(default_xof_size)
	assert d.size() == 64

	cs := 'a customization string'.bytes()
	for size in [1, 8, 64, 300] {
		mut cx := new_cxof128(size, cs)!
		assert cx.size() == size, 'cxof size ${size}'
		assert cx.sum('message'.bytes()).len == size, 'cxof size ${size}'
		assert cx.sum('message'.bytes()) == cxof128('message'.bytes(), size, cs)!, 'cxof size ${size}'
	}
}

fn test_digest_block_size_is_eight_bytes() {
	// block_size is the rate of all three Ascon sponge variants here.
	assert block_size == 8

	assert new_hash256().block_size() == 8
	assert new_xof128(default_xof_size).block_size() == 8
	assert new_cxof128(default_xof_size, 'cs'.bytes())!.block_size() == 8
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

	if _ := new_cxof128(0, 'cs'.bytes()) {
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
	msg := 'read fraction'.bytes()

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
	msg := 'message to absorb then free'.bytes()

	mut h := new_hash256()
	_ := h.write(msg)!

	mut x := new_xof128(default_xof_size)
	_ := x.write(msg)!

	mut c := new_cxof128(default_xof_size, 'cs'.bytes())!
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
	mut c := new_cxof128(32, 'cs'.bytes())!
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
	mut h := new_hash256()
	_ := h.write('absorbed'.bytes())!
	assert h.sum([]u8{}) != sum256([]u8{})

	h.reset()
	assert h.sum([]u8{}) == sum256([]u8{})
	// The buffer was cleared, so a subsequent absorption starts clean.
	_ := h.write('absorbed'.bytes())!
	assert h.sum([]u8{}) != sum256([]u8{})
}

fn test_xof_reset_matches_fresh_instance() {
	cs := 'cs for cxof'.bytes()
	msg := 'absorbed then reset'.bytes()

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
	msg := 'prefix extension'.bytes()

	mut short := new_xof128(32)
	full := new_xof128(64)
	assert short.sum(msg) == full.sum(msg)[..32]

	cs := 'cs'.bytes()
	mut cshort := new_cxof128(32, cs)!
	cfull := new_cxof128(64, cs)!
	assert cshort.sum(msg) == cfull.sum(msg)[..32]

	// The 64-byte form is cxof128_64, so this is the same property checked
	// against the module's other public entry point rather than against a
	// published vector for this customization string.
	kat_cs := 'LWC_CXOF128_TEST'
	kat_msg := 'the quick brown fox jumps over the lazy dog'.bytes()
	mut k32 := new_cxof128(32, kat_cs.bytes())!
	assert k32.sum(kat_msg) == cxof128_64(kat_msg, kat_cs.bytes())![..32]
}

// CXof128 with an empty customization string is not the same as Xof128: the
// customization string length is absorbed first, so the two initial states
// differ even with nothing to absorb.
fn test_cxof128_empty_customization_is_not_xof128() {
	msg := 'same message'.bytes()

	x := xof128(msg, default_xof_size)!
	c := cxof128(msg, default_xof_size, []u8{})!
	assert c != x

	// Two customization strings of the same length but different content differ.
	assert cxof128(msg, default_xof_size, 'a'.bytes())! != cxof128(msg,
		default_xof_size, 'b'.bytes())!
}

fn test_ascon_hash256_streaming_matches_one_shot() {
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
		assert h.sum([]u8{}) == sum256([]u8{})
	}
}

fn test_xof128_streaming_matches_one_shot() {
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

		mut cx := new_cxof128(default_xof_size, 'cs'.bytes())!
		_ := cx.write(msg[..half])!
		_ := cx.write(msg[half..])!
		assert cx.sum([]u8{}) == cxof128(msg, default_xof_size, 'cs'.bytes())!, 'length ${n}'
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
