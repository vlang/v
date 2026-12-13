module main

import os

fn test_translated_assert_scalar_and_portable_int128_conditions() ! {
	root := os.join_path(os.vtmp_dir(), 'translated_assert_runtime_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	program := os.join_path(root, 'assert_condition' + $if windows { '.exe' } $else { '' })
	os.write_file(source, '@[translated]
module main
type Number = int
type Callback = fn ()
enum Flag { zero one }
fn callback() {}
fn next(mut calls []int) int { calls[0]++; return calls[0] * 256 }
fn check_true_conditions() {
	value := 2
	assert if value >= 1 && value <= 3 { true } else { false }
	assert if value == 0 { 0 } else { 256 }
	assert if value == 0 { 0.0 } else { 0.5 }
	assert Number(-1)
	assert Flag.one
	assert i64(-256)
	assert u64(256)
	assert f64(-0.5)
	assert char(1)
	assert &value
	pointer := unsafe { &int(voidptr(256)) }
	null := unsafe { &int(nil) }
	assert if value { pointer } else { null }
	assert match value { 2 { pointer } else { null } }
	cb := Callback(callback)
	assert cb
	null_callback := unsafe { Callback(nil) }
	assert if value { cb } else { null_callback }
	assert match value { 2 { cb } else { null_callback } }
	mut calls := [0]
	assert next(mut calls)
	assert calls[0] == 1
	assert if value { next(mut calls) } else { 0 }
	assert calls[0] == 2
	assert match value { 2 { next(mut calls) } else { 0 } }
	assert calls[0] == 3
	\$if v3_no_native_int128 ? {
		wide := u128(1) << 64
		assert wide
		assert i128(-1)
		assert if true { wide } else { u128(0) }
		assert match 1 { 1 { wide } else { u128(0) } }
	}
	println("passed")
}
fn main() {
	args := arguments()
	if args.len == 1 {
		check_true_conditions()
		return
	}
	match args[1] {
		"if" { value := 0; assert if value { true } else { false }, "translated condition failed" }
		"integer" { assert 0, "translated condition failed" }
		"float" { assert f64(0), "translated condition failed" }
		"enum" { assert Flag.zero, "translated condition failed" }
		"pointer" { pointer := unsafe { &int(nil) }; assert pointer, "translated condition failed" }
		"callback" { cb := unsafe { Callback(nil) }; assert cb, "translated condition failed" }
		"pointer_if" { pointer := unsafe { &int(nil) }; assert if true { pointer } else { pointer }, "translated condition failed" }
		"callback_if" { cb := unsafe { Callback(nil) }; assert if true { cb } else { cb }, "translated condition failed" }
		"pointer_match" { pointer := unsafe { &int(nil) }; assert match 1 { 1 { pointer } else { pointer } }, "translated condition failed" }
		"callback_match" { cb := unsafe { Callback(nil) }; assert match 1 { 1 { cb } else { cb } }, "translated condition failed" }
		else {
			\$if v3_no_native_int128 ? {
				match args[1] {
					"unsigned_zero" { assert u128(0), "translated wide condition failed" }
					"signed_zero" { assert i128(0), "translated wide condition failed" }
					"if_zero" { assert if true { u128(0) } else { u128(1) }, "translated wide condition failed" }
					else { panic("unknown case") }
				}
			} \$else {
				panic("unknown case")
			}
		}
	}
}
')!
	mut portable_int128 := ['-d', 'v3_no_native_int128']
	mut compiler := [@VEXE]
	$if linux {
		job := os.getenv('GITHUB_JOB')
		asan_glibc := $if glibc ? { job == 'sanitize-address-clang-without-gc' } $else { false }
		if job == 'sanitize-memory-clang' || asan_glibc {
			// Keep the inferred define order to share the module cache.
			compiler << '-glibc'
		}
		if job == 'sanitize-memory-clang' {
			compiler << ['-d', 'no_segfault_handler']
			// The portable probes check exit status and messages, so omit backtrace data
			// from the two executables compared byte for byte below.
			portable_int128 << ['-d', 'no_backtrace']
		}
	}
	mut variations := [portable_int128, [...portable_int128, '-no-parallel']]
	$if !windows {
		// MSVC uses one-byte integer bool storage, without _Bool's conversion.
		variations << ['-cflags', '-D_Bool=char']
	}
	mut checked_portable_program := []u8{}
	for flags in variations {
		built := os.exec([...compiler, '-no-retry-compilation', '-gc', 'none', '-cc', @CCOMPILER,
			...flags, '-o', program, source])
		assert built.exit_code == 0, built.output
		uses_portable_int128 := 'v3_no_native_int128' in flags
		program_bytes := if uses_portable_int128 { os.read_bytes(program)! } else { []u8{} }
		// Exercise both compiler modes and run each distinct portable binary once.
		if uses_portable_int128 && program_bytes == checked_portable_program {
			continue
		}
		passed := os.exec([program])
		assert passed.exit_code == 0, passed.output
		assert passed.output.trim_space() == 'passed', passed.output
		// The _Bool override exercises the successful conditions.
		if !uses_portable_int128 {
			continue
		}
		for condition in ['if', 'integer', 'float', 'enum', 'pointer', 'callback', 'pointer_if',
			'callback_if', 'pointer_match', 'callback_match'] {
			result := os.exec([program, condition])
			assert result.exit_code != 0, '${condition}: ${result.output}'
			assert result.output.contains('translated condition failed'), '${condition}: ${result.output}'
		}
		for condition in ['unsigned_zero', 'signed_zero', 'if_zero'] {
			result := os.exec([program, condition])
			assert result.exit_code != 0, '${condition}: ${result.output}'
			assert result.output.contains('translated wide condition failed'), '${condition}: ${result.output}'
		}
		checked_portable_program = program_bytes.clone()
	}
}
