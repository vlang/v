module poly1305

import math.unsigned

fn assert_wiped(po &Poly1305) {
	assert po.r == unsigned.uint128_zero
	assert po.s == unsigned.uint128_zero
	assert po.h == uint192_zero
	assert po.leftover == 0
	assert po.done
}

fn test_finish_wipes_the_key_and_the_buffer() ! {
	key := []u8{len: key_size, init: u8(index + 1)}
	mut po := new(key)!
	po.update([]u8{len: 21, init: u8(index + 1)})
	assert po.r != unsigned.uint128_zero && po.s != unsigned.uint128_zero
	assert po.h != uint192_zero && po.leftover == 5
	mut tag := []u8{len: tag_size}
	po.finish(mut tag)
	assert_wiped(po)
	assert po.buffer == []u8{len: block_size}
	assert verify_tag(tag, []u8{len: 21, init: u8(index + 1)}, key)
}

fn test_free_wipes_the_key() ! {
	mut po := new([]u8{len: key_size, init: u8(index + 1)})!
	po.update([]u8{len: 21, init: u8(index + 1)})
	unsafe { po.free() }
	assert_wiped(po)
}

fn test_reinit_drops_a_message_that_was_not_finished() ! {
	key := []u8{len: key_size, init: u8(index + 1)}
	msg := []u8{len: 21, init: u8(index + 1)}
	mut po := new(key)!
	// one whole block and 5 bytes that wait in the buffer
	po.update(msg)
	po.reinit(key)
	po.update(msg)
	mut tag := []u8{len: tag_size}
	po.finish(mut tag)
	assert verify_tag(tag, msg, key)
}
