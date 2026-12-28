module chacha20

fn test_wipe_clears_the_state_and_stops_the_cipher() ! {
	key := []u8{len: key_size, init: u8(index + 1)}
	other_key := []u8{len: key_size, init: u8(index + 50)}
	msg := []u8{len: 100, init: u8(index)}
	for size in [orig_nonce_size, nonce_size, x_nonce_size] {
		for w64 in [false, true] {
			nonce := []u8{len: size, init: u8(index + 100)}
			mut c := new_cipher(key, nonce, use_64bit_counter: w64)!
			mut dst := []u8{len: msg.len}
			c.xor_key_stream(mut dst, msg)
			mode, extended := c.mode, c.extended
			c.wipe()
			assert c.Stream == Stream{
				mode:     mode
				extended: extended
				wiped:    true
			}
			assert c.block == [64]u8{}
			assert c.length == 0
			if _ := c.encrypt(mut dst, msg) {
				assert false, 'encrypted after wipe'
			} else {
				assert err.msg() == 'chacha20: the key was wiped'
			}
			// `rekey` makes it usable again
			c.rekey(other_key, nonce)!
			c.xor_key_stream(mut dst, msg)
			assert dst == encrypt(other_key, nonce, msg, use_64bit_counter: w64)!
			unsafe { c.free() }
		}
	}
}

fn test_a_copy_keeps_its_key_stream_when_the_original_goes_on() ! {
	$if autofree {
		// the ownership checker refuses a copy of a Cipher value
		return
	} $else {
		key := []u8{len: key_size, init: u8(index + 1)}
		nonce := []u8{len: nonce_size, init: u8(index + 100)}
		msg := []u8{len: 200, init: u8(index)}
		expected := encrypt(key, nonce, msg)!
		mut c := new_cipher(key, nonce)!
		mut start := []u8{len: 10}
		c.xor_key_stream(mut start, msg[..10])
		assert start == expected[..10]
		mut other := *c
		mut rest := []u8{len: 190}
		c.xor_key_stream(mut rest, msg[10..])
		assert rest == expected[10..]
		mut other_rest := []u8{len: 190}
		other.xor_key_stream(mut other_rest, msg[10..])
		assert other_rest == expected[10..]
	}
}

fn test_wiping_a_copy_leaves_the_original_working() ! {
	$if autofree {
		// the ownership checker refuses a copy of a Cipher value
		return
	} $else {
		key := []u8{len: key_size, init: u8(index + 1)}
		nonce := []u8{len: nonce_size, init: u8(index + 100)}
		msg := []u8{len: 200, init: u8(index)}
		expected := encrypt(key, nonce, msg)!
		mut c := new_cipher(key, nonce)!
		mut start := []u8{len: 10}
		c.xor_key_stream(mut start, msg[..10])
		mut other := *c
		other.wipe()
		// 54 bytes of the first key stream block are still in the buffer of `c`
		mut rest := []u8{len: 190}
		c.xor_key_stream(mut rest, msg[10..])
		assert rest == expected[10..]
	}
}

fn test_a_failed_rekey_leaves_the_cipher_wiped() ! {
	key := []u8{len: key_size, init: u8(index + 1)}
	nonce := []u8{len: nonce_size, init: u8(index + 100)}
	mut c := new_cipher(key, nonce)!
	if _ := c.rekey(key[1..], nonce) {
		assert false, 'a short key was accepted'
	}
	mut dst := []u8{len: 10}
	if _ := c.encrypt(mut dst, []u8{len: 10}) {
		assert false, 'encrypted with an all-zero key'
	} else {
		assert err.msg() == 'chacha20: the key was wiped'
	}
}

fn test_used_up_key_stream_does_not_stay_in_the_buffer() ! {
	key := []u8{len: key_size, init: u8(index + 1)}
	nonce := []u8{len: nonce_size, init: u8(index + 100)}
	mut c := new_cipher(key, nonce)!
	// each row: the lengths of the calls, which end at a whole block
	for lengths in [[64], [128], [10, 54], [10, 118]] {
		for n in lengths {
			mut dst := []u8{len: n}
			c.xor_key_stream(mut dst, []u8{len: n})
		}
		assert c.length == 0
		assert c.block == [64]u8{}, 'calls of ${lengths} bytes'
	}
}

fn test_free_wipes_the_key() ! {
	key := []u8{len: key_size, init: u8(index + 1)}
	mut c := new_cipher(key, []u8{len: nonce_size})!
	mut dst := []u8{len: 10}
	c.xor_key_stream(mut dst, []u8{len: 10})
	unsafe { c.free() }
	assert c.key == [8]u32{}
	assert c.block == [64]u8{}
}
