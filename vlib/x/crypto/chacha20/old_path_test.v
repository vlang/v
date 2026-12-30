module chacha20

import crypto.chacha20 as current
import os
import time

const test_key = []u8{len: key_size, init: u8(index * 7 + 1)}
const test_msg = []u8{len: 150, init: u8(index)}

fn test_the_old_path_gives_the_output_of_the_new_one() ! {
	for size in [orig_nonce_size, nonce_size, x_nonce_size] {
		nonce := []u8{len: size, init: u8(index + 100)}
		for wide in [false, true] {
			if wide && size == nonce_size {
				// a 12-byte nonce has no room for a 64-bit counter
				continue
			}
			what := 'nonce size ${size}, 64-bit counter ${wide}'
			expected := current.encrypt(test_key, nonce, test_msg, use_64bit_counter: wide)!
			assert encrypt(test_key, nonce, test_msg, use_64bit_counter: wide)! == expected, what
			assert decrypt(test_key, nonce, expected, use_64bit_counter: wide)! == current.decrypt(test_key,
				nonce, expected,
				use_64bit_counter: wide
			)!, what

			mut c := new_cipher(test_key, nonce, use_64bit_counter: wide)!
			mut out := []u8{len: test_msg.len}
			c.xor_key_stream(mut out[..10], test_msg[..10])
			// the copy goes on from the same place, and does not move the original
			mut copied := c.clone()
			mut rest := []u8{len: test_msg.len - 10}
			copied.xor_key_stream(mut rest, test_msg[10..])
			assert rest == expected[10..], what
			c.xor_key_stream(mut out[10..], test_msg[10..])
			assert out == expected, what
		}
	}
}

fn test_the_other_methods_act_like_those_of_the_new_path() ! {
	nonce := []u8{len: nonce_size, init: u8(index + 100)}
	mut old := new_cipher(test_key, nonce)!
	mut new_ := current.new_cipher(test_key, nonce)!
	old.set_counter(7)
	new_.set_counter(7)
	assert old.counter() == 7
	mut a := []u8{len: test_msg.len}
	mut b := []u8{len: test_msg.len}
	old.encrypt(mut a, test_msg)!
	new_.encrypt(mut b, test_msg)!
	assert a == b
	assert old.counter() == new_.counter()
	assert old.counter() > 7

	other_key := test_key.reverse()
	old.rekey(other_key, nonce)!
	old.xor_key_stream(mut a, test_msg)
	assert a == current.encrypt(other_key, nonce, test_msg)!
	if _ := new_cipher(test_key[..31], nonce) {
		assert false, 'accepted a short key'
	}
}

// The 64-bit counter gives other output only past the last 32-bit counter value.
fn test_new_cipher_passes_on_the_64_bit_counter_option() ! {
	nonce := []u8{len: x_nonce_size, init: u8(index + 100)}
	mut old := new_cipher(test_key, nonce, use_64bit_counter: true)!
	mut new_ := current.new_cipher(test_key, nonce, use_64bit_counter: true)!
	old.set_counter(u64(max_u32) + 1)
	new_.set_counter(u64(max_u32) + 1)
	mut a := []u8{len: test_msg.len}
	mut b := []u8{len: test_msg.len}
	old.xor_key_stream(mut a, test_msg)
	new_.xor_key_stream(mut b, test_msg)
	assert a == b
	assert old.counter() > u64(max_u32) + 1
}

fn test_a_wiped_cipher_does_not_encrypt() ! {
	nonce := []u8{len: nonce_size, init: u8(index + 100)}
	for way in ['wipe', 'free', 'a failed rekey'] {
		mut c := new_cipher(test_key, nonce)!
		match way {
			'wipe' { c.wipe() }
			'free' { unsafe { c.free() } }
			else { c.rekey(test_key[..31], nonce) or {} }
		}
		mut out := []u8{len: test_msg.len}
		if _ := c.encrypt(mut out, test_msg) {
			assert false, 'encrypted after ${way}'
		}
	}
}

// Code outside the module uses its types in its own declarations. testdata/old_path_uses.vv has
// the uses that stop working when the types become aliases of those in the new modules.
// `Options` is such an alias, and its type check there passes only because no folder named chacha20
// is beside the file: with one, the compiler does not match an alias of another module's type.
fn test_code_that_uses_the_old_paths() {
	$if autofree {
		// With `-autofree` a type that holds an array, like Poly1305, cannot be embedded by copying it.
		return
	}
	if time.now() >= time.new(year: 2027, month: 12, day: 27) {
		// the compiler refuses the import from that day on
		return
	}
	src := os.join_path(@DIR, 'testdata', 'old_path_uses.vv')
	// Ignore the caller's VFLAGS, which could be for a target that does not run here.
	os.unsetenv('VFLAGS')
	res := os.exec([@VEXE, 'run', src])
	assert res.exit_code == 0, res.output
	for name in ['chacha20', 'poly1305', 'chacha20poly1305.new', 'chacha20poly1305.encrypt',
		'chacha20poly1305.decrypt'] {
		assert res.output.contains('use crypto.${name} instead'), res.output
	}
	assert res.output.contains('all uses work'), res.output
}
