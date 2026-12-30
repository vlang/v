module chacha20poly1305

fn test_wipe_clears_the_key_and_stops_the_cipher() ! {
	key := []u8{len: key_size, init: u8(index + 1)}
	for size in [orig_nonce_size, nonce_size, x_nonce_size] {
		nonce := []u8{len: size}
		mut c := new(key, size)!
		ciphertext := c.encrypt([u8(1), 2, 3], nonce, [])!
		if mut c is Chacha20Poly1305 {
			c.wipe()
			assert c.key == [key_size]u8{}
			c.wipe()
		}
		if _ := c.encrypt([u8(1), 2, 3], nonce, []) {
			assert false, 'encrypted after wipe'
		} else {
			assert err.msg() == 'chacha20poly1305: the key was wiped'
		}
		if _ := c.decrypt(ciphertext, nonce, []) {
			assert false, 'decrypted after wipe'
		} else {
			assert err.msg() == 'chacha20poly1305: the key was wiped'
		}
	}
}

fn test_wiping_a_copy_leaves_the_original_usable() ! {
	key := []u8{len: key_size, init: u8(index + 1)}
	nonce := []u8{len: nonce_size}
	expected := encrypt([u8(1), 2, 3], key, nonce, [])!
	original := new_concrete(key, nonce_size)!
	mut other := *original
	other.wipe()
	assert original.encrypt([u8(1), 2, 3], nonce, [])! == expected
}

fn test_psiv_free_clears_the_keys_and_stops_the_cipher() ! {
	key := []u8{len: key_size, init: u8(index + 1)}
	nonce := []u8{len: nonce_size}
	mut c := new_psiv(key)!
	ciphertext := c.encrypt([u8(1), 2, 3], nonce, [])!
	unsafe { c.free() }
	assert c.mac_key == [36]u8{}
	assert c.enc_key == [36]u8{}
	assert c.poly1305_key == [32]u8{}
	if _ := c.encrypt([u8(1), 2, 3], nonce, []) {
		assert false, 'encrypted after free'
	} else {
		assert err.msg() == 'Chacha20Poly1305RE.encrypt: instance marked as done, no longer usable'
	}
	if _ := c.decrypt(ciphertext, nonce, []) {
		assert false, 'decrypted after free'
	} else {
		assert err.msg() == 'Chacha20Poly1305RE.decrypt: instance marked as done, no longer usable'
	}
}

fn test_freeing_a_psiv_copy_leaves_the_original_usable() ! {
	$if autofree {
		// the ownership checker refuses a copy of a Chacha20Poly1305RE value
		return
	} $else {
		key := []u8{len: key_size, init: u8(index + 1)}
		nonce := []u8{len: nonce_size}
		mut c := new_psiv(key)!
		ciphertext := c.encrypt([u8(1), 2, 3], nonce, [])!
		mut other := *c
		unsafe { other.free() }
		assert c.decrypt(ciphertext, nonce, [])! == [u8(1), 2, 3]
		unsafe { c.free() }
	}
}

fn test_decrypt_names_a_wrong_nonce_size() ! {
	key := []u8{len: key_size, init: u8(index + 1)}
	c := new(key, nonce_size)!
	ciphertext := c.encrypt([u8(1), 2, 3], []u8{len: nonce_size}, [])!
	for size in [orig_nonce_size, x_nonce_size] {
		if _ := c.decrypt(ciphertext, []u8{len: size}, []) {
			assert false, 'a ${size}-byte nonce was accepted'
		} else {
			assert err.msg() == 'chacha20poly1305: unmatching nonce size'
		}
	}
}

fn test_psiv_refuses_bad_lengths() ! {
	c := new_psiv([]u8{len: key_size, init: u8(index + 1)})!
	ciphertext := c.encrypt([u8(1), 2, 3], []u8{len: nonce_size}, [])!
	for size in [orig_nonce_size, x_nonce_size] {
		if _ := c.encrypt([u8(1), 2, 3], []u8{len: size}, []) {
			assert false, 'encrypted with a ${size}-byte nonce'
		} else {
			assert err.msg() == 'Chacha20Poly1305RE.encrypt: bad nonce length, only support 12-bytes nonce'
		}
		if _ := c.decrypt(ciphertext, []u8{len: size}, []) {
			assert false, 'decrypted with a ${size}-byte nonce'
		} else {
			assert err.msg() == 'Chacha20Poly1305RE.decrypt: invalid nonce length provided'
		}
	}
	if _ := c.decrypt(ciphertext[..tag_size - 1], []u8{len: nonce_size}, []) {
		assert false, 'decrypted less than a tag'
	} else {
		assert err.msg() == 'Chacha20Poly1305RE.decrypt: insufficient ciphertext length'
	}
}
