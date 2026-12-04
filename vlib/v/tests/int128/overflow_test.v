import os

// Wide integer casts must check the value in the literal's own radix.
fn test_overflowing_wide_integer_literals_are_rejected() {
	dir := os.join_path(os.vtmp_dir(), 'v_int128_overflow_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	binary := '0b1' + '0'.repeat(128)
	cases := {
		'0x100000000000000000000000000000000':     'u128'
		// 2^128 - 1 used to be accepted as -1.
		'0xffffffffffffffffffffffffffffffff':      'i128'
		'340282366920938463463374607431768211456': 'u128'
		binary:                                    'u128'
		'0x200000000000000000000000000000000':     'u128'
	}
	mut lines := ['fn main() {']
	for literal, target in cases {
		value := 'value_${lines.len}'
		lines << ['\t${value} := ${target}(${literal})', '\tprintln(${value})']
	}
	lines << '}'

	src := os.join_path(dir, 'overflow.v')
	os.write_file(src, lines.join('\n') + '\n')!
	build := os.exec([@VEXE, '-check', src])
	assert build.exit_code != 0, build.output
	diagnostics := build.output.split_into_lines().filter(it.contains(': error: '))
	for literal, target in cases {
		message := 'value `${literal}` overflows `${target}`'
		assert diagnostics.any(it.contains(message)), build.output
	}
}
