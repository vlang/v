import os
import strings

const probe_repeat_string = '--vtest-probe-repeat-string'
const probe_write_repeated_rune = '--vtest-probe-write-repeated-rune'
const probe_write_repeated_byte = '--vtest-probe-write-repeated-byte'
const probe_byte_at_negative = '--vtest-probe-byte-at-negative'

fn testsuite_begin() {
	if os.args.len != 2 {
		return
	}
	match os.args[1] {
		probe_repeat_string {
			_ = strings.repeat_string('abcd', max_int / 2 + 1)
		}
		probe_write_repeated_rune {
			mut b := strings.new_builder(0)
			b.write_repeated_rune(rune(233), max_int / 2 + 1)
		}
		probe_write_repeated_byte {
			mut b := strings.new_builder(1)
			b.write_string('x')
			b.write_repeated_rune(`a`, max_int)
		}
		probe_byte_at_negative {
			mut b := strings.new_builder(1)
			b.write_string('abc')
			println(b.byte_at(-1))
		}
		else {}
	}
}

fn assert_probe_panics(probe string, expected string) {
	res := os.exec([os.executable(), probe])
	assert res.exit_code != 0, '${probe} unexpectedly succeeded: ${res.output}'
	assert res.output.contains(expected), '${probe}: expected "${expected}" in ${res.output}'
}

fn test_repeat_string_overflow_is_rejected() {
	assert_probe_panics(probe_repeat_string, 'strings.repeat_string(): result is too large')
}

fn test_write_repeated_rune_overflow_is_rejected() {
	assert_probe_panics(probe_write_repeated_rune,
		'strings.Builder.write_repeated_rune(): result is too large')
}

fn test_write_repeated_rune_single_byte_len_overflow_is_rejected() {
	assert_probe_panics(probe_write_repeated_byte,
		'strings.Builder.write_repeated_rune(): result is too large')
}

fn test_builder_byte_at_rejects_negative_index() {
	assert_probe_panics(probe_byte_at_negative, 'strings.Builder.byte_at')
}
