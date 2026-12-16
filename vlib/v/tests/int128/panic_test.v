import os

const int128_panic_program = r'fn main() {
	args := arguments()
	$if int128_wide_float_fixture ? {
		if args.len == 1 {
			print_wide_float_constants()
			return
		}
	}
	match args[1] {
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

// Taking the addresses keeps these constants in C storage with static initializers.
const int128_float_constants = 'import math.bits

const a = u128(7) * 0.5
const b = 0.5 * i128(7)
const c = f32(0.5) * ((u128(1) << 100) + u128(7))
const d = f64((u128(1) << 100) + u128(7))
const e = WideRatio((u128(1) << 100) + u128(7))

type WideHalf = f64
type WideRatio = WideHalf

fn bits64(x &f64) u64 {
	return bits.f64_bits(*x)
}

fn bits32(x &f32) u32 {
	return bits.f32_bits(*x)
}

fn print_wide_float_constants() {
	println(bits64(&a))
	println(bits64(&b))
	println(bits32(&c))
	println(bits64(&d))
	println(bits.f64_bits(f64(e)))
}
'

fn test_int128_zero_divisors_and_wide_float_constants() ! {
	dir := os.join_path(os.vtmp_dir(), 'v_int128_panic_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	src := os.join_path(dir, 'main.v')
	os.write_file(src, int128_panic_program)!
	const_src := os.join_path(dir, 'consts.v')
	suffix := $if windows { '.exe' } $else { '' }
	exe := os.join_path(dir, 'int128_panic${suffix}')
	// Keep both probes on the same representation as the test.
	portable := $if v3_no_native_int128 ? { ['-d', 'v3_no_native_int128'] } $else { []string{} }
	compiler := [@VEXE, '-no-retry-compilation', '-cc', @CCOMPILER, ...portable]
	mut flags := ['-gc', 'none']
	share_build := $if linux { os.getenv('GITHUB_JOB') == 'sanitize-memory-clang' } $else { false }
	$if linux {
		job := os.getenv('GITHUB_JOB')
		asan_glibc := $if glibc ? { job == 'sanitize-address-clang-without-gc' } $else { false }
		if job == 'sanitize-memory-clang' || asan_glibc {
			// Keep the inferred define order to share the module cache.
			flags << '-glibc'
		}
		if job in ['sanitize-memory-clang', 'sanitize-address-clang-without-gc'] {
			// These cases assert the panic message and exit status.
			flags << ['-d', 'no_backtrace']
		}
	}
	if share_build {
		os.write_file(const_src, int128_float_constants)!
		flags << ['-d', 'int128_wide_float_fixture']
	}
	input := if share_build { dir } else { src }
	build := os.exec([...compiler, ...flags, '-o', exe, input])
	assert build.exit_code == 0, 'the probe did not compile: ${build.output}'
	for mode in ['div0', 'mod0', 'div0_assign', 'idiv0', 'arr_div0', 'arr_mod0'] {
		result := os.exec([exe, mode])
		assert result.exit_code != 0, '${mode} unexpectedly succeeded: ${result.output}'
		assert result.output.contains('by zero'), '${mode}: ${result.output}'
	}
	const_exe := if share_build {
		exe
	} else {
		os.write_file(const_src, int128_float_constants + '\nfn main() { print_wide_float_constants() }\n')!
		output := os.join_path(dir, 'consts${suffix}')
		const_build := os.exec([...compiler, '-o', output, const_src])
		assert const_build.exit_code == 0, const_build.output
		output
	}
	result := os.exec([const_exe])
	assert result.exit_code == 0, result.output
	assert result.output.split_into_lines() == ['4615063718147915776', '4615063718147915776',
		'1895825408', '5057542381537067008', '5057542381537067008']
}
