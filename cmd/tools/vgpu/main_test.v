module main

import os

fn test_batch_file_boundaries() ! {
	dir := os.join_path(os.temp_dir(), 'vgpu_batch_${os.getpid()}')
	os.mkdir(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	os.write_file(os.join_path(dir, 'main.v'), 'module main\nfn main() {}')!
	os.write_file(os.join_path(dir, 'empty.v'), '')!
	os.write_file(os.join_path(dir, 'skip_test.v'), 'ignored')!
	os.write_file(os.join_path(dir, 'skip_windows.c.v'), 'ignored')!
	batch := load_sources(dir)!
	assert batch.paths.len == 2
	assert batch.offsets == [u32(0), 4, 32]
	assert batch.diagnostic(6, 16).msg().ends_with('main.v:2:1: unbalanced braces')
}

fn test_metal_objects_and_executables() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu compile ${os.getpid()}')
		os.mkdir(dir)!
		defer {
			os.rmdir_all(dir) or {}
		}
		obj := os.join_path(dir, 'hello.o')
		hello := os.join_path(@VMODROOT, 'examples', 'hello_world.v')
		build(hello, obj)!
		assert os.read_bytes(obj)![..8] == [u8(0xcf), 0xfa, 0xed, 0xfe, 12, 0, 0, 1]
		program := os.join_path(dir, 'program')
		build(hello, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'Hello, World!'
		os.write_file(os.join_path(dir, 'fib.v'), 'module main
fn fib(n int) int {
	if n < 2 { return n }
	return fib(n - 1) + fib(n - 2)
}
fn show(a int, b int) {
	println(a * 10 + b)
}
')!
		os.write_file(os.join_path(dir, 'main.v'), "module main
fn main() {
	/* skip /* nested */ braces } */
	mut i := 0
	mut sum := 0
	for i < 12 {
		if i % 2 == 0 { sum += fib(i) } else { sum -= 1 }
		i++
	}
	println(sum)
	show(twice(2), fib(3))
	println(-7 / 2)
	println('done')
}
fn twice(n int) int { return if n > 0 { n * 2 } else { 0 } }
")!
		build(dir, program)!
		check := os.exec([program])
		assert check.exit_code == 0, check.output
		assert check.output.trim_space() == '82\n42\n-3\ndone'
	}
}

fn test_metal_grouped_conditions_and_signed_literals() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_expr_${os.getpid()}')
		os.mkdir(dir)!
		defer {
			os.rmdir_all(dir) or {}
		}
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'program')
		os.write_file(input, 'fn main() {
	if (1 < 2) { println(1) }
	mut i := 0
	for ((i + 1) < (2 + 1)) { i++ }
	n := if ((i != 2)) { 0 } else { -2147483648 }
	println(n)
	println(-2147483648)
	println(2147483647)
}')!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '1\n-2147483648\n-2147483648\n2147483647'
	}
}

fn test_metal_rejects_invalid_input_without_replacing_output() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_errors_${os.getpid()}')
		os.mkdir(dir)!
		defer {
			os.rmdir_all(dir) or {}
		}
		input := os.join_path(dir, 'broken.v')
		output := os.join_path(dir, 'old.o')
		os.write_file(output, 'original')!
		for source, expected in {
			'import vgpu_missing_module\nfn main() {}':                    'cannot load imported module'
			'fn main() {':                                                 'unbalanced braces'
			'fn main() { println(missing) }':                              'unknown name'
			'fn main() { a := 1 a++ }':                                    'invalid assignment'
			'fn main() { println(2147483648) }':                           'integer literal out of range'
			'println(-2147483649)':                                        'integer literal out of range'
			'println(1 - 2147483648)':                                     'integer literal out of range'
			'if (1 < 2) + 3 {}':                                           'expected a comparison'
			'if 1 + (2 < 3) {}':                                           'expected a comparison'
			'if (1 < 2) == 1 {}':                                          'expected a comparison'
			'fn f(i int) int { return i } fn main() { if f((1 < 2)) {} }': 'expected a comparison'
			'fn main() {} fn main() {}':                                   'duplicate function'
			'fn main() { println(' + '('.repeat(70) + '0) }':              'capacity exceeded'
		} {
			os.write_file(input, source)!
			build(input, output) or {
				assert err.msg().contains(expected), err.msg()
				assert os.read_file(output)! == 'original'
				continue
			}
			assert false, 'expected failure for ${source}'
		}
	}
}

fn test_metal_c_declarations_and_relocations() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_extern_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		file := os.join_path(dir, 'calls.c.v')
		program := os.join_path(dir, 'calls')
		os.write_file(file, "fn C.abs(n int) int
fn C.atoi(s &char) int
fn C.strcmp(a &char, b &char) int
fn abs(n int) int { return n + 1 }
fn main() {
	println(abs(3))
	println(C.abs(C.atoi(c'-123')))
	println(C.strcmp(c'abc', c'abc'))
}")!
		build(file, program)!
		r := os.exec([program])
		assert r.exit_code == 0, r.output
		assert r.output.trim_space() == '4\n123\n0'
		os.write_file(file, 'fn C.atoi(s &char) int\nfn main() { println(C.atoi(7)) }')!
		build(file, program) or {
			assert err.msg().contains('invalid call arguments')
			return
		}
		assert false, 'an integer cannot supply a C string argument'
	}
}

fn test_metal_self_rebuilds_from_source() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu self ${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		src := os.join_path(dir, 'cmd', 'tools', 'vgpu')
		os.mkdir_all(os.join_path(src, 'standalone', 'diagnostics'))!
		for name in ['bindings.metal', 'frontend.h', 'arm64.h', 'macho.h', 'dispatch.metal',
			'standalone/driver.c.v', 'standalone/diagnostics/diagnostics.c.v'] {
			os.cp(os.join_path(@DIR, name), os.join_path(src, name))!
		}
		first := os.join_path(dir, 'first')
		second := os.join_path(dir, 'second')
		bootstrap(first)!
		original := os.getwd()
		os.chdir(dir)!
		defer { os.chdir(original) or {} }
		// Rebuilding uses the V driver and Metal sources, without a V installation
		// or a copy of the Objective-C runtime source in the build directory.
		r := os.exec(['env', 'VEXE=/nonexistent', 'PATH=/usr/bin:/bin', first, 'self', '-o', second])
		assert r.exit_code == 0, r.output
		driver := os.join_path(src, 'standalone', 'driver.c.v')
		recompiled := os.join_path(dir, 'driver.o')
		emit := os.exec([second, '-o', recompiled, 'self'])
		assert emit.exit_code == 0, emit.output
		mut batch := load_sources(driver)!
		assert os.read_bytes(recompiled)! == compile(mut batch)!
		source := os.read_file(driver)!
		os.write_file(driver, source.replace('usage: v_gpu', 'rebuilt driver: v_gpu'))!
		rebuild := os.exec([second, 'self', '-o', second])
		assert rebuild.exit_code == 0, rebuild.output
		usage := os.exec([second])
		assert usage.exit_code == 2
		assert usage.output.contains('rebuilt driver: v_gpu'), usage.output
		os.write_file('hello.v', "println('compiled by generation three')")!
		hello := os.exec([second, '-o', 'hello', 'hello.v'])
		assert hello.exit_code == 0, hello.output
		assert os.exec(['./hello']).output.trim_space() == 'compiled by generation three'
		os.write_file(driver, source + '\nfn C.missing_vgpu_symbol()\n' +
			'fn unresolved() { C.missing_vgpu_symbol() }')!
		failed_link := os.exec([second, 'self', '-o', second])
		assert failed_link.exit_code != 0
		assert failed_link.output.contains('missing_vgpu_symbol'), failed_link.output
		assert os.exec([second]).output == usage.output
		os.write_file(driver, 'fn main() {')!
		invalid := os.exec([second, 'self', '-o', second])
		assert invalid.exit_code != 0
		assert invalid.output.contains('unbalanced braces'), invalid.output
		os.write_file(driver, source)!
		os.write_file(os.join_path(src, 'dispatch.metal'), '#error invalid_kernel')!
		shader_error := os.exec([second, 'self', '-o', second])
		assert shader_error.exit_code != 0
		assert shader_error.output.contains('invalid_kernel'), shader_error.output
		assert os.exec([second]).output == usage.output
	}
}

fn test_metal_imports_resolve_by_module_and_visibility() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_modules_${os.getpid()}')
		os.mkdir_all(os.join_path(dir, 'lib', 'maths'))!
		defer { os.rmdir_all(dir) or {} }
		os.mkdir(os.join_path(dir, 'common'))!
		os.write_file(os.join_path(dir, 'common', 'numbers.v'), 'module common
pub fn value() int { return 9 }
')!
		os.write_file(os.join_path(dir, 'lib', 'maths', 'calc.v'), 'module maths
import common
fn value() int { return 2 }
pub fn product() int { return common.value() * value() }
')!
		file := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'program')
		os.write_file(file, 'module main
import lib.maths
import common
fn value() int { return 15 }
fn main() { println(maths.product() + value() + common.value()) }
')!
		build(file, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '42'
		for call in ['maths.value()', 'common.value()'] {
			os.write_file(file, 'import lib.maths\nfn main() { println(${call}) }')!
			build(file, program) or {
				assert err.msg().contains('unknown name'), err.msg()
				continue
			}
			assert false, 'private and indirectly imported functions must stay out of scope'
		}
	}
}
