module poly1305

import crypto.poly1305 as current

const test_key = []u8{len: key_size, init: u8(index * 7 + 1)}

fn test_the_old_path_gives_the_output_of_the_new_one() ! {
	for size in [0, 1, 15, 16, 17, 150] {
		msg := []u8{len: size, init: u8(index)}
		mut expected := []u8{len: 16}
		current.create_tag(mut expected, msg, test_key)!
		mut tag := []u8{len: 16}
		create_tag(mut tag, msg, test_key)!
		assert tag == expected, 'size ${size}'
		assert verify_tag(expected, msg, test_key)
		mut wrong := expected.clone()
		wrong[0] ^= 1
		assert !verify_tag(wrong, msg, test_key)

		mut po := new(test_key)!
		po.update(msg[..size / 2])
		// the copy goes on from the same place, and does not move the original
		mut copied := po.clone()
		copied.update([]u8{len: 40, init: 9})
		po.update(msg[size / 2..])
		assert po.verify(expected), 'size ${size}'
		assert !po.verify(wrong), 'size ${size}'
		mut out := []u8{len: 16}
		po.finish(mut out)
		assert out == expected, 'size ${size}'

		po.reinit(test_key)
		po.update(msg)
		assert po.verify(expected), 'size ${size}'
		unsafe {
			po.free()
			copied.free()
		}
	}
}

fn test_new_refuses_the_keys_that_the_new_path_refuses() {
	for size in [0, 31, 33] {
		key := []u8{len: size}
		mut expected := ''
		if _ := current.new(key) {
			assert false, 'the new path accepted ${size} bytes'
		} else {
			expected = err.msg()
		}
		if _ := new(key) {
			assert false, 'accepted ${size} bytes'
		} else {
			assert err.msg() == expected
		}
	}
}
