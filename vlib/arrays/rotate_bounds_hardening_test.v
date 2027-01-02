module arrays

import os

const probe_rotate_left_negative = '--vtest-probe-rotate-left-negative'
const probe_rotate_left_too_large = '--vtest-probe-rotate-left-too-large'
const probe_rotate_right_negative = '--vtest-probe-rotate-right-negative'
const probe_rotate_right_too_large = '--vtest-probe-rotate-right-too-large'

fn testsuite_begin() {
	if os.args.len != 2 {
		return
	}
	match os.args[1] {
		probe_rotate_left_negative {
			mut x := [1, 2, 3]
			rotate_left(mut x, -1)
		}
		probe_rotate_left_too_large {
			mut x := [1, 2, 3]
			rotate_left(mut x, 4)
		}
		probe_rotate_right_negative {
			mut x := [1, 2, 3]
			rotate_right(mut x, -1)
		}
		probe_rotate_right_too_large {
			mut x := [1, 2, 3]
			rotate_right(mut x, 4)
		}
		else {}
	}
}

fn assert_probe_panics(probe string, expected string) {
	res := os.exec([os.executable(), probe])
	assert res.exit_code != 0, '${probe} unexpectedly succeeded: ${res.output}'
	assert res.output.contains(expected), '${probe}: expected "${expected}" in ${res.output}'
}

fn test_rotate_left_rejects_negative_mid() {
	assert_probe_panics(probe_rotate_left_negative, 'arrays.rotate_left: mid -1 out of range')
}

fn test_rotate_left_rejects_mid_above_len() {
	assert_probe_panics(probe_rotate_left_too_large, 'arrays.rotate_left: mid 4 out of range')
}

fn test_rotate_right_rejects_negative_k() {
	assert_probe_panics(probe_rotate_right_negative, 'arrays.rotate_right: k -1 out of range')
}

fn test_rotate_right_rejects_k_above_len() {
	assert_probe_panics(probe_rotate_right_too_large, 'arrays.rotate_right: k 4 out of range')
}
