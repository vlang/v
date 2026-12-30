module chacha20poly1305

import crypto.chacha20poly1305 as current
import os

const old_path_key = []u8{len: key_size, init: u8(index * 7 + 1)}
const old_path_msg = []u8{len: 150, init: u8(index)}

// The 64-bit counter changes the output only for messages over 256 GiB, so this test cannot tell
// whether the option is passed on, only that it is accepted.
fn test_the_old_path_gives_the_output_of_the_new_one() ! {
	ad := 'header'.bytes()
	for size in [orig_nonce_size, nonce_size, x_nonce_size] {
		nonce := []u8{len: size, init: u8(index + 100)}
		for wide in [false, true] {
			if wide && size == nonce_size {
				// a 12-byte nonce has no room for a 64-bit counter
				continue
			}
			what := 'nonce size ${size}, 64-bit counter ${wide}'
			expected := current.encrypt(old_path_msg, old_path_key, nonce, ad,
				use_64bit_counter: wide
			)!
			assert encrypt(old_path_msg, old_path_key, nonce, ad, use_64bit_counter: wide)! == expected, what
			assert decrypt(expected, old_path_key, nonce, ad, use_64bit_counter: wide)! == old_path_msg, what

			mut aead := new(old_path_key, size, use_64bit_counter: wide)!
			assert aead.nonce_size() == size
			assert aead.overhead() == tag_size
			assert aead.encrypt(old_path_msg, nonce, ad)! == expected, what
			assert aead.decrypt(expected, nonce, ad)! == old_path_msg, what
			mut forged := expected.clone()
			forged[0] ^= 1
			if _ := aead.decrypt(forged, nonce, ad) {
				assert false, 'accepted a forged message, ${what}'
			}
			if mut aead is Chacha20Poly1305 {
				aead.wipe()
			} else {
				assert false, 'new gave another type'
			}
			if _ := aead.encrypt(old_path_msg, nonce, ad) {
				assert false, 'encrypted after wipe, ${what}'
			}
			if _ := aead.decrypt(expected, nonce, ad) {
				assert false, 'decrypted after wipe, ${what}'
			}
		}
	}
	if _ := new(old_path_key[..31], nonce_size) {
		assert false, 'accepted a short key'
	}
	if _ := new(old_path_key, 13) {
		assert false, 'accepted a wrong nonce size'
	}
}

// Some of the code runs only with `-autofree`, and no other test run uses that flag.
fn test_old_path_key_wipe_test_passes_with_autofree() {
	$if autofree {
		return
	}
	path := os.join_path(@DIR, 'old_path_key_wipe_test.c.v')
	res := os.exec([@VEXE, '-autofree', 'test', path])
	assert res.exit_code == 0, res.output
}
