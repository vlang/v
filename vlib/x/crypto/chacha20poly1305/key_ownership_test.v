import x.crypto.chacha20
import x.crypto.chacha20poly1305

// A caller may wipe or reuse its key as soon as the constructor returns.
fn test_changing_the_callers_key_does_not_change_the_cipher() ! {
	msg := 'a message that takes more than one block of the ChaCha20 key stream, to be sure'.bytes()
	ad := 'header'.bytes()
	for size in [8, 12, 24] {
		for w64 in [false, true] {
			opt := chacha20.Options{
				use_64bit_counter: w64
			}
			original := []u8{len: 32, init: u8(index + 1)}
			nonce := []u8{len: size, init: u8(index + 100)}
			expected := chacha20poly1305.encrypt(msg, original, nonce, ad, opt)!
			mut key := original.clone()
			c := chacha20poly1305.new(key, size, opt)!
			for i in 0 .. key.len {
				key[i] = 0
			}
			assert c.encrypt(msg, nonce, ad)! == expected, 'nonce size ${size}, 64-bit counter ${w64}'
			assert c.decrypt(expected, nonce, ad)! == msg, 'nonce size ${size}, 64-bit counter ${w64}'
		}
	}
}

fn test_changing_the_callers_key_does_not_change_the_psiv_cipher() ! {
	msg := 'message'.bytes()
	ad := 'header'.bytes()
	original := []u8{len: 32, init: u8(index + 1)}
	nonce := []u8{len: 12, init: u8(index + 100)}
	expected := chacha20poly1305.psiv_encrypt(msg, original, nonce, ad)!
	mut key := original.clone()
	c := chacha20poly1305.new_psiv(key)!
	for i in 0 .. key.len {
		key[i] = 0
	}
	assert c.encrypt(msg, nonce, ad)! == expected
	assert c.decrypt(expected, nonce, ad)! == msg
}

fn test_encrypting_leaves_the_callers_key_as_it_was() ! {
	original := []u8{len: 32, init: u8(index + 1)}
	key := original.clone()
	for size in [8, 12, 24] {
		nonce := []u8{len: size}
		ciphertext := chacha20poly1305.encrypt([u8(1), 2, 3], key, nonce, [])!
		assert key == original
		assert chacha20poly1305.decrypt(ciphertext, key, nonce, [])! == [u8(1), 2, 3]
		assert key == original
	}
	ciphertext := chacha20poly1305.psiv_encrypt([u8(1), 2, 3], key, []u8{len: 12}, [])!
	assert key == original
	assert chacha20poly1305.psiv_decrypt(ciphertext, key, []u8{len: 12}, [])! == [
		u8(1),
		2,
		3,
	]
	assert key == original
}
