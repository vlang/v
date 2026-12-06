module main

import os

fn test_string_indexes_panic_at_invalid_signed_and_unsigned_positions() {
	root := os.join_path(os.vtmp_dir(), 'string_bounds_runtime_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	binary := os.join_path(root, if os.user_os() == 'windows' { 'main.exe' } else { 'main' })
	os.write_file(source, '
import os

fn main() {
	s := "abc"
	match os.args[1] {
		"past_end" { println(s[int(3)]) }
		"negative" { println(s[int(-1)]) }
		"wide_signed" { println(s[i64(4294967296)]) }
		"wide_unsigned" { println(s[u64(18446744073709551615)]) }
		else { exit(2) }
	}
	println("no panic")
}
')!
	// A Windows `clang` usually targets the MSVC ABI, which V cannot build Windows
	// programs with, so use the MinGW gcc there.
	cc := $if windows { 'gcc' } $else { 'clang' }
	mut compiler := [@VEXE, '-cc', cc, '-gc', 'none', '-no-retry-compilation']
	mut panic_flags := []string{}
	$if linux {
		job := os.getenv('GITHUB_JOB')
		if job in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			// These cases assert the panic message and exit status.
			panic_flags << ['-d', 'no_backtrace']
		}
		$if glibc ? {
			if job == 'sanitize-memory-clang' {
				compiler << '-glibc'
			}
		}
	}
	compiled := os.exec([...compiler, ...panic_flags, '-o', binary, source])
	assert compiled.exit_code == 0, compiled.output
	for case_name in ['past_end', 'negative', 'wide_signed', 'wide_unsigned'] {
		result := os.exec([binary, case_name])
		assert result.exit_code != 0, '${case_name}: ${result.output}'
		assert result.output.contains('string index out of range'), '${case_name}: ${result.output}'
		assert !result.output.contains('no panic'), '${case_name}: ${result.output}'
	}

	os.write_file(source, 'fn main() { s := "abc"; i := 3; assert s[i] == 0 }')!
	result := os.exec([...compiler, '-no-bounds-checking', 'run', source])
	assert result.exit_code == 0, result.output
}
