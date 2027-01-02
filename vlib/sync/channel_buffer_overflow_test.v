module sync

import os

const channel_overflow_probe_arg = '--vtest-channel-buffer-overflow'
const channel_overflow_noscan_probe_arg = '--vtest-channel-buffer-overflow-noscan'

fn testsuite_begin() {
	if os.args.len != 2 {
		return
	}
	match os.args[1] {
		channel_overflow_probe_arg {
			// 0x80000000 * 2 == 0x100000000, which wraps to 0 in u32. Both
			// buffers used to be allocated as 0 bytes while cap was 2^31.
			new_channel_st(0x80000000, 2)
			exit(0)
		}
		channel_overflow_noscan_probe_arg {
			new_channel_st_noscan(0x80000000, 2)
			exit(0)
		}
		else {}
	}
}

fn test_new_channel_rejects_ring_buffer_u32_wrap() {
	res := os.exec([os.executable(), channel_overflow_probe_arg])
	assert res.exit_code != 0
	assert res.output.contains('sync: channel buffer size overflow'), res.output
}

fn test_new_channel_st_noscan_rejects_ring_buffer_u32_wrap() {
	res := os.exec([os.executable(), channel_overflow_noscan_probe_arg])
	assert res.exit_code != 0
	assert res.output.contains('sync: channel buffer size overflow'), res.output
}

fn test_new_channel_accepts_valid_capacities() {
	c := new_channel_st(4, 8)
	defer {
		unsafe {
			free(c.ringbuf)
			free(c.statusbuf)
		}
	}
	assert c.cap == 4
	assert c.objsize == 8

	unbuffered := new_channel_st(0, 8)
	assert unbuffered.cap == 0
}
