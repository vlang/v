import os

const probe_string_repeat = '--vtest-probe-string-repeat'
const probe_replace_char = '--vtest-probe-replace-char'
const probe_array_repeat = '--vtest-probe-array-repeat'
const probe_concat_pair = '--vtest-probe-concat-pair'
const probe_plus_two = '--vtest-probe-plus-two'
const probe_plus_many_general = '--vtest-probe-plus-many-general'
const probe_join = '--vtest-probe-join'

fn testsuite_begin() {
	if os.args.len != 2 {
		return
	}
	match os.args[1] {
		probe_string_repeat {
			_ = 'abcd'.repeat(max_int / 2 + 1)
		}
		probe_replace_char {
			_ = '\t\t\t\t'.replace_char(`\t`, ` `, max_int / 4 + 2)
		}
		probe_array_repeat {
			a := [1, 2, 3, 4]
			_ = a.repeat(max_int / 4 + 1)
		}
		probe_concat_pair {
			big := fake_big_string()
			_ = string_concat_pair(big, big)
		}
		probe_plus_two {
			big := fake_big_string()
			_ = big.plus_two(big, big)
		}
		probe_plus_many_general {
			big := fake_big_string()
			parts := [4]string{init: big}
			_ = string_plus_many_general(4, &parts[0])
		}
		probe_join {
			big := fake_big_string()
			parts := [big, big, big]
			_ = parts.join('ab')
		}
		else {}
	}
}

// fake_big_string builds a string header with a huge length but a small valid
// backing pointer. The concat/join overflow guards must reject it before any
// bytes are read or allocated.
fn fake_big_string() string {
	return string{
		str:    c'xxxx'
		len:    max_int / 2 + 1
		is_lit: 1
	}
}

fn assert_probe_panics(probe string, expected string) {
	res := os.exec([os.executable(), probe])
	assert res.exit_code != 0, '${probe} unexpectedly succeeded: ${res.output}'
	assert res.output.contains(expected), '${probe}: expected "${expected}" in ${res.output}'
}

fn test_string_repeat_overflow_is_rejected() {
	assert_probe_panics(probe_string_repeat, 'string.repeat(): result is too large')
}

fn test_string_replace_char_overflow_is_rejected() {
	assert_probe_panics(probe_replace_char, 'string.replace_char(): result is too large')
}

fn test_array_repeat_overflow_is_rejected() {
	assert_probe_panics(probe_array_repeat, 'array.repeat: result is too large')
}

fn test_string_concat_pair_overflow_is_rejected() {
	assert_probe_panics(probe_concat_pair, 'string concat: result is too large')
}

fn test_string_plus_two_overflow_is_rejected() {
	assert_probe_panics(probe_plus_two, 'string concat: result is too large')
}

fn test_string_plus_many_general_overflow_is_rejected() {
	assert_probe_panics(probe_plus_many_general, 'string concat: result is too large')
}

fn test_string_join_overflow_is_rejected() {
	assert_probe_panics(probe_join, 'string.join(): result is too large')
}
