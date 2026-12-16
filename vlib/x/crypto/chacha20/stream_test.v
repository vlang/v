module chacha20

import rand
import encoding.hex

// Test for Stream counter handling.
// See the discussion at [here](https://discord.com/channels/592103645835821068/592114487759470596/1417900997090607215)
fn test_stream_counter_handling() ! {
	// creates a original mode of the cipher with 64-bit counter
	mut ctx := new_cipher(rand.bytes(32)!, rand.bytes(8)!)!
	// set the cipher's counter near the maximum of 64-bit counter
	ctr := max_u64 - 2
	ctx.set_counter(ctr)

	// by setting internal counter into near of max 64-bit counter,
	// it need a message with minimum length of  2*block_size bytes to reach the limit.
	// let's build this message with 2 * block_size bytes in size
	msg0 := []u8{len: 2 * block_size}
	mut dst := []u8{len: msg0.len}
	ctx.xor_key_stream(mut dst, msg0)
	// at this step, the counter has reached the maximum_64bit_counter, but still not overflow
	assert ctx.Stream.overflow == false
	assert ctx.Stream.ctr() == max_64bit_counter

	// after above process, the counter should reach the maximum limit
	// we use keystream_full to test this counter handling, because
	// xor_key_stream would panic on counter reset
	msg1 := []u8{len: block_size}
	ctx.Stream.keystream_full(mut dst[..block_size], msg1) or {
		assert ctx.Stream.overflow == true
		assert err == error('chacha20: internal counter overflow')
		return
	}
}

fn test_qround_on_state() {
	mut s := State{}
	s[0] = 0x11111111
	s[1] = 0x01020304
	s[2] = 0x9b8d6f43
	s[3] = 0x01234567

	qround_on_state(mut s, 0, 1, 2, 3)
	assert s[0] == 0xea2a92f4
	assert s[1] == 0xcb1cf8ce
	assert s[2] == 0x4581472e
	assert s[3] == 0x5881c4bb
}

fn test_state_of_chacha20_block_simple() ! {
	key := '000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f'
	key_bytes := hex.decode(key)!

	nonce := '000000090000004a00000000'
	nonce_bytes := hex.decode(nonce)!

	mut stream := new_stream_with_options(key_bytes, nonce_bytes)!

	mut block := []u8{len: block_size}
	stream.set_ctr(1)
	stream.keystream_full(mut block, block)!

	expected_raw_bytes := '10f1e7e4d13b5915500fdd1fa32071c4c7d1f4c733c068030422aa9ac3d46c4ed2826446079faa0914c2d705d98b02a2b5129cd1de164eb9cbd083e8a2503c4e'
	exp_bytes := hex.decode(expected_raw_bytes)!

	assert block == exp_bytes
}

fn test_keystream_encryption() ! {
	for val in stream_block_cases {
		key := hex.decode(val.key)!
		nonce := hex.decode(val.nonce)!

		mut stream := new_stream_with_options(key, nonce)!
		stream.set_ctr(val.counter)

		mut block := []u8{len: block_size}
		stream.keystream_full(mut block, block)!
		exp_bytes := hex.decode(val.output)!

		assert block == exp_bytes
	}
}

struct StreamBlockCase {
	key     string
	nonce   string
	counter u32
	output  string
}

const stream_block_cases = [
	// section 2.3.4 https://datatracker.ietf.org/doc/html/rfc8439#section-2.3.2
	StreamBlockCase{
		key:     '000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f'
		nonce:   '000000090000004a00000000'
		counter: u32(1)
		output:  '10f1e7e4d13b5915500fdd1fa32071c4c7d1f4c733c068030422aa9ac3d46c4ed2826446079faa0914c2d705d98b02a2b5129cd1de164eb9cbd083e8a2503c4e'
	},
	// https://datatracker.ietf.org/doc/html/rfc8439#appendix-A.1.1
	StreamBlockCase{
		key:     '0000000000000000000000000000000000000000000000000000000000000000'
		nonce:   '000000000000000000000000'
		counter: u32(0)
		output:  '76b8e0ada0f13d90405d6ae55386bd28bdd219b8a08ded1aa836efcc8b770dc7da41597c5157488d7724e03fb8d84a376a43b8f41518a11cc387b669b2ee6586'
	},
	// #appendix-A.1.2
	StreamBlockCase{
		key:     '0000000000000000000000000000000000000000000000000000000000000000'
		nonce:   '000000000000000000000000'
		counter: u32(1)
		output:  '9f07e7be5551387a98ba977c732d080dcb0f29a048e3656912c6533e32ee7aed29b721769ce64e43d57133b074d839d531ed1f28510afb45ace10a1f4b794d6f'
	},
]

// Test Cipher.free() and the per-instance allocation it releases.
//
// free() is guarded by `$if prealloc { return }`, so under a prealloc build it is
// a no-op. A default test build is not a prealloc build, which is what lets these
// assertions observe it. The observable effect is that the 64-byte keystream
// block is released, so these tests check that a cipher can be used and freed
// without disturbing either its sibling or the module's own oneshot path.
//
// xor_key_stream is stateful: a second call on the same instance continues the
// keystream rather than restarting it, so every expected value below comes from
// a fresh instance rather than from a repeated call on a used one.

// rfc8439_key is the key from the RFC 8439 section 2.4.2 test vector.
fn rfc8439_key() ![]u8 {
	return hex.decode('000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f')!
}

// rfc8439_nonce is the 96-bit nonce from the same vector.
fn rfc8439_nonce() ![]u8 {
	return hex.decode('000000090000004a00000000')!
}

// rfc8439_msg is that vector's 114-byte plaintext.
fn rfc8439_msg() []u8 {
	return "Ladies and Gentlemen of the class of '99: If I could offer you only one tip for the future, sunscreen would be it."
		.bytes()
}

// x_nonce is a 24-byte nonce, which selects the extended XChaCha20 construct.
// Built as a byte array rather than decoded from hex, because an odd number of
// hex digits makes hex.decode return an error and is easy to miscount.
fn x_nonce() []u8 {
	return []u8{len: 24, init: u8(0x40)}
}

// keystream_xor is the fresh-instance path the tests compare against, since a
// reused instance continues its keystream.
fn keystream_xor(key []u8, nonce []u8, msg []u8, opt Options) ![]u8 {
	mut c := new_cipher(key, nonce, opt)!
	mut dst := []u8{len: msg.len}
	c.xor_key_stream(mut dst, msg)
	unsafe { c.free() }
	return dst
}

fn test_chacha20_cipher_free_does_not_disturb_a_sibling() ! {
	key := rfc8439_key()!
	nonce := rfc8439_nonce()!
	msg := rfc8439_msg()

	for _ in 0 .. 8 {
		mut a := new_cipher(key, nonce)!
		mut b := new_cipher(key, nonce)!

		mut dst_a := []u8{len: msg.len}
		a.xor_key_stream(mut dst_a, msg)
		unsafe { a.free() }

		mut dst_b := []u8{len: msg.len}
		b.xor_key_stream(mut dst_b, msg)
		unsafe { b.free() }

		assert dst_a == dst_b, 'two ciphers from the same material disagree'
		assert dst_a == keystream_xor(key, nonce, msg)!
	}
}

// Freeing an instance and building another from the same material gives the same
// keystream, which is what "the allocation is per instance, and releasing it is
// safe" means in practice.
fn test_chacha20_cipher_free_then_reuse_agrees() ! {
	key := rfc8439_key()!
	nonce := rfc8439_nonce()!
	msg := rfc8439_msg()

	oneshot := encrypt(key, nonce, msg)!

	for i in 0 .. 6 {
		mut c := new_cipher(key, nonce)!
		mut dst := []u8{len: msg.len}
		c.xor_key_stream(mut dst, msg)
		unsafe { c.free() }

		// A fresh instance is unaffected by the freed one, and the oneshot
		// agrees with both, so a free does not perturb any shared state.
		mut again := new_cipher(key, nonce)!
		mut dst2 := []u8{len: msg.len}
		again.xor_key_stream(mut dst2, msg)
		unsafe { again.free() }

		assert dst == dst2, 'iteration ${i}: a fresh cipher disagreed with a freed one'
		assert dst == oneshot, 'iteration ${i}: a fresh cipher disagreed with the oneshot'
	}
}

// The same holds for the extended and 64-bit counter variants, which take the
// same allocation path through Cipher rather than a different one.
fn test_chacha20_cipher_free_all_variants() ! {
	key := rfc8439_key()!
	msg := 'the same message for every variant'.bytes()

	xn := x_nonce()
	standard := keystream_xor(key, rfc8439_nonce()!, msg)!
	extended := keystream_xor(key, xn, msg)!
	wide := keystream_xor(key, xn, msg, use_64bit_counter: true)!

	// The 24-byte nonce selects a different construction, so it has to differ
	// from the 12-byte one; that is the control that the comparison means
	// anything.
	assert extended != standard, 'extended and standard variants agreed'

	for i in 0 .. 6 {
		mut c := new_cipher(key, xn, use_64bit_counter: true)!
		mut dst := []u8{len: msg.len}
		c.xor_key_stream(mut dst, msg)
		unsafe { c.free() }
		assert dst == wide, 'iteration ${i}: 64-bit counter variant drifted'

		mut d := new_cipher(key, xn)!
		mut dst2 := []u8{len: msg.len}
		d.xor_key_stream(mut dst2, msg)
		unsafe { d.free() }
		assert dst2 == extended, 'iteration ${i}: extended variant drifted'
	}
}

// A cipher freed immediately after construction is fine, and so is one that is
// never used at all — both are the minimal allocations free() has to release.
fn test_chacha20_cipher_free_unused() {
	key := rfc8439_key()!

	mut c := new_cipher(key, rfc8439_nonce()!) or { panic(err) }
	unsafe { c.free() }

	mut d := new_cipher(key, x_nonce(), use_64bit_counter: true) or { panic(err) }
	unsafe { d.free() }
}

// NOTE: free() is `@[unsafe]` and needs an unsafe block at the call site, unlike
// the same method in chacha20poly1305.generic_crypt, which calls it from inside
// its own unsafe block. Every free() call above is wrapped in one for that
// reason.
//
// NOTE: free() has no observable state — the struct is not zeroed, nothing is
// marked unusable, and no accessor reports the difference. Under `$if prealloc`
// it returns immediately, and even in a default build the release cannot be
// distinguished from a leak by a caller. So these tests can only assert what
// free() does *not* disturb: a sibling instance, the oneshot path, and a fresh
// instance built afterwards. That is the limit of what this method can be
// tested for from outside, and it is stated rather than papered over.
fn test_chacha20_cipher_free_needs_unsafe() {
	key := rfc8439_key()!
	mut c := new_cipher(key, rfc8439_nonce()!) or { panic(err) }
	unsafe {
		c.free()
	}
}
