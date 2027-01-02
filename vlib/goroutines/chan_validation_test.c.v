module goroutines

import os

const chan_validation_probe_arg = '--vtest-chan-make-invalid'

fn testsuite_begin() {
	if os.args.len != 2 || os.args[1] != chan_validation_probe_arg {
		return
	}
	chan_make(-1, 1)
	exit(0)
}

fn test_chan_make_rejects_invalid_sizes() {
	res := os.exec([os.executable(), chan_validation_probe_arg])
	assert res.exit_code != 0
	assert res.output.contains('goroutines.chan_make'), res.output
}

fn test_chan_make_large_element_not_truncated() {
	c := chan_make(70000, 1)
	defer { unsafe { free(c.buf) } }
	assert c.elemsize == 70000
	assert c.dataqsiz == 1
}
