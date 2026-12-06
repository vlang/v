import os

const int128_panic_program = r'import os

fn main() {
	match os.args[1] {
		"div0" {
			a := u128(10)
			b := u128(0)
			println(a / b)
		}
		"mod0" {
			a := u128(10)
			b := u128(0)
			println(a % b)
		}
		"div0_assign" {
			mut a := u128(10)
			b := u128(0)
			a /= b
			println(a)
		}
		"idiv0" {
			a := i128(-10)
			b := i128(0)
			println(a / b)
		}
		// Array element operations use the same zero-divisor guards as scalar operations.
		"arr_div0" {
			mut a := [u128(10)]
			b := u128(0)
			a[0] /= b
			println(a[0])
		}
		"arr_mod0" {
			mut a := [u128(10)]
			b := u128(0)
			a[0] %= b
			println(a[0])
		}
		else { panic("unknown int128 panic probe") }
	}
}
'

fn test_int128_zero_divisors_panic() ! {
	dir := os.join_path(os.vtmp_dir(), 'v_int128_panic_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	src := os.join_path(dir, 'main.v')
	os.write_file(src, int128_panic_program)!
	exe := os.join_path(dir, 'int128_panic' + $if windows { '.exe' } $else { '' })
	// Keep the child on the same representation as the test.
	mut flags := $if v3_no_native_int128 ? { ['-d', 'v3_no_native_int128'] } $else { []string{} }
	$if linux {
		job := os.getenv('GITHUB_JOB')
		asan_glibc := $if glibc ? { job == 'sanitize-address-clang-without-gc' } $else { false }
		if job == 'sanitize-memory-clang' {
			flags << ['-d', 'glibc']
		} else if asan_glibc {
			// Keep the inferred define order to share the module cache.
			flags << '-glibc'
		}
		if job in ['sanitize-memory-clang', 'sanitize-address-clang-without-gc'] {
			// These cases assert the panic message and exit status.
			flags << ['-d', 'no_backtrace']
		}
	}
	build := os.exec([@VEXE, '-no-retry-compilation', '-gc', 'none', '-cc', @CCOMPILER, ...flags,
		'-o', exe, src])
	assert build.exit_code == 0, 'the probe did not compile: ${build.output}'
	for mode in ['div0', 'mod0', 'div0_assign', 'idiv0', 'arr_div0', 'arr_mod0'] {
		result := os.exec([exe, mode])
		assert result.exit_code != 0, '${mode} unexpectedly succeeded: ${result.output}'
		assert result.output.contains('by zero'), '${mode}: ${result.output}'
	}
}
