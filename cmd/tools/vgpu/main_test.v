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
			'const a = b + 1 const b = a fn main() {}':                    'cyclic constant initializer'
			'println(i64(9223372036854775808))':                           'integer literal out of range'
			'println(i64(-9223372036854775809))':                          'integer literal out of range'
			'println(u32(4294967296))':                                    'integer literal out of range'
			'println(u64(18446744073709551616))':                          'integer literal out of range'
			'struct S { a int } fn main() { mut s := S{} s.a = 1 }':       'invalid assignment'
			'struct S { mut: a int } fn main() { s := S{} s.a = 1 }':      'invalid assignment'
			'println(0o89)':                                               'integer literal out of range'
			'enum A { a } enum B { a } fn main() { println(A.a == B.a) }': 'type mismatch'
			'enum Kind { file } fn main() { println(Kind.missing) }':      'unknown name'
			"fn main() { m := map[string]string{} m.delete('x') }":        'invalid assignment'
			"fn main() { mut m := map[string]string{} m['x'] = true }":    'type mismatch'
			r'fn main() { $if unknown_target { println(1) } }':            'unknown name'
			r'fn main() { $if macos { missing() } }':                      'unknown name'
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

// Exercise compiler code as checked in, including its original signatures and bodies.
fn launcher_function(file string, name string) !string {
	path := os.join_path(@VMODROOT, 'cmd', 'v', file)
	source := os.read_file(path)!
	start := source.index('fn ${name}(') or { return error('missing ${name} in ${file}') }
	body := source[start..]
	end := body.index('\n}') or { return error('missing end of ${name}') }
	return body[..end + 2] + '\n'
}

fn test_metal_compiles_launcher_functions() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_launcher_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		source := launcher_function('full_compiler.v', 'full_compiler_build_args')! +
			launcher_function('shared_test_compiler.v', 'shared_test_compiler_variant')! +
			launcher_function('v.v', 'is_inline_source_option')! + "
fn show(args []string) {
	plain, ownership := shared_test_compiler_variant(args)
	println(ownership)
	for i, value in plain {
		if i == 0 { continue }
		println(value)
	}
}
fn main() {
	show(full_compiler_build_args(true, true))
	show(['-d', 'ownership'])
	show(['-d', 'ownership', '-d', 'ownership'])
	println(is_inline_source_option('-e=hello'))
	println(is_inline_source_option('-extra'))
}"
		input := os.join_path(dir, 'launcher.v')
		program := os.join_path(dir, 'launcher')
		os.write_file(input, source)!
		build(input, program)!
		result := os.exec([program])
		assert result.exit_code == 0, result.output
		assert result.output.trim_space().split_into_lines() == ['true', '-gc', 'none', '-prealloc',
			'-nocache', '-prod', 'true', 'false', 'ownership', '-d', 'ownership', 'true', 'false']
	}
}

fn test_metal_typed_calls_and_error_paths() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_typed_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'typed')
		os.write_file(input, "const defaults = ['alpha', 'beta']
fn append_arg(tag string, mut args []string) ! {
	if tag == '' { return error('empty') }
	args << tag
}
fn collect(mut args []string) !string {
	append_arg('gamma', mut args)!
	return args[2]
}
fn pick(args []string, index int) ?string {
	if index < 0 || index >= args.len { return none }
	return args[index]
}
fn forward(args []string, index int) ?string {
	return pick(args, index)?
}
fn main() ! {
	mut args := defaults
	println(collect(mut args)!)
	mut runs := [][]string{}
	runs << args
	runs << [args[1..2], ['delta']]
	println(runs[1][0])
	println(runs[2][0].len)
	println(forward(args, 1) or { 'bad' })
	println(forward(args, -1) or { 'missing' })
	println(args[3] or { 'end' })
	println(false && args[3] == 'bad')
	println(true || args[3] == 'bad')
	append_arg('', mut args)!
	println('unreachable')
}")!
		build(input, program)!
		result := os.exec([program])
		assert result.exit_code == 1, result.output
		assert result.output.trim_space() == 'gamma\nbeta\n5\nbeta\nmissing\nend\nfalse\ntrue'
		for source in [
			'fn f(a string) int { return 1 } fn main() { println(f(2)) }',
			"fn f() bool { return 'text' } fn main() {}",
			"fn main() { mut x := 's' x = 1 }",
			"fn main() { a := ['a', true] }",
			"fn main() { a := ['a'] println(a[false]) }",
			"fn f(mut a []string) {} fn main() { a := ['x'] f(mut a) }",
			'fn f() !int { return 3 } fn main() { println(f()) }',
		] {
			os.write_file(input, source)!
			build(input, program) or { continue }
			assert false, 'unexpected success for ${source}'
		}
	}
}

fn test_metal_cross_module_records_and_methods() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_records_${os.getpid()}')
		os.mkdir_all(os.join_path(dir, 'data'))!
		defer { os.rmdir_all(dir) or {} }
		os.write_file(os.join_path(dir, 'data', 'items.v'), 'module data
pub struct Item {
pub:
	label string
	values []string
}
pub fn (item Item) size() int { return item.values.len }
pub fn (item Item) matches(label string) bool { return item.label == label }
')!
		os.write_file(os.join_path(dir, 'main.v'), "module main
import data
fn make(name string) data.Item {
	return data.Item{ label: name, values: ['a', 'b'] }
}
fn show(items []data.Item) {
	for item in items {
		println(item.size())
		println(item.matches('ok'))
	}
}
fn main() {
	show([make('ok'), data.Item{}])
}")!
		program := os.join_path(dir, 'records')
		build(dir, program)!
		result := os.exec([program])
		assert result.exit_code == 0, result.output
		assert result.output.trim_space() == '2\ntrue\n0\nfalse'
	}
}

fn test_metal_tool_cache_arguments() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_cache_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		toolcache := os.read_file(os.join_path(@VMODROOT, 'cmd', 'v', 'toolcache.v'))!
		options := toolcache.split_into_lines().filter(it.starts_with('const tools_independent_of_vmodules = '))
		assert options.len == 1
		source := options[0] + '\n' + launcher_function('toolcache.v', 'tool_build_depends_on_vmodules')! + "
fn mark(name string, mut flags map[string]bool) { flags[name] = true }
fn wide(n i64) i64 { return n * 2 + 1 }
fn main() {
	println(tool_build_depends_on_vmodules('vfmt', ['-prod']))
	println(tool_build_depends_on_vmodules('vfmt', ['-path']))
	println(tool_build_depends_on_vmodules('other', []string{}))
	mut flags := map[string]bool{}
	mark('first', mut flags)
	flags['second'] = false
	println(flags['first'])
	println(flags['second'])
	println('second' in flags)
	flags['first'] = false
	println(flags['first'])
	println(flags.len)
	println(wide(i64(2147483647)))
}"
		input := os.join_path(dir, 'cache.v')
		program := os.join_path(dir, 'cache')
		os.write_file(input, source)!
		build(input, program)!
		result := os.exec([program])
		assert result.exit_code == 0, result.output
		assert result.output.trim_space() == 'false\ntrue\ntrue\ntrue\nfalse\ntrue\nfalse\n2\n4294967295'
	}
}

fn test_metal_tool_cache_duration() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_duration_${os.getpid()}')
		os.mkdir_all(os.join_path(dir, 'time'))!
		defer { os.rmdir_all(dir) or {} }
		durations := os.read_file(os.join_path(@VMODROOT, 'vlib', 'time', 'duration.v'))!
		os.write_file(os.join_path(dir, 'time', 'duration.v'), durations.all_before('pub fn ('))!
		cache := os.read_file(os.join_path(@VMODROOT, 'cmd', 'v', 'toolcache.v'))!
		wait := cache.split_into_lines().filter(it.starts_with('const tool_cache_build_lock_wait = '))
		assert wait.len == 1
		os.write_file(os.join_path(dir, 'main.v'), 'module main
import time
const limit = (tool_cache_build_lock_wait + offset) * 2
const offset = 1 + 2 * 3
${wait[0]}
fn main() {
	println(tool_cache_build_lock_wait)
	println(limit)
	println(time.infinite)
	println(i64(-9223372036854775808))
}')!
		program := os.join_path(dir, 'duration')
		build(dir, program)!
		result := os.exec([program])
		assert result.exit_code == 0, result.output
		assert result.output.trim_space() == '1800000000000\n3600000000014\n9223372036854775807\n-9223372036854775808'
	}
}

fn test_metal_tool_environment() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_environment_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		source := launcher_function('toolcache.v', 'delete_environment_variables')! +
			launcher_function('toolcache.v', 'tool_exe_suffix')! + r"
fn main() {
	mut env := map[string]string{}
	env['A'] = 'one'
	env['VFLAGS'] = '-prod'
	env['B'] = 'three'
	env['A'] = 'changed'
	delete_environment_variables(mut env, ['VFLAGS', 'B', 'B'])
	println(env.len)
	println(env['A'])
	println('VFLAGS' !in env)
	println(env['B'] == '')
	env['B'] = ''
	println('B' in env)
	println(tool_exe_suffix() == '')
	println(2 * $if windows { unavailable() } $else $if macos && !linux { 1 + 2 } $else { 1 })
	$if skip_arm64 ?|| skip_amd64 ? { unavailable() } $else { $if arm64 { println(7) } }
}"
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'environment')
		os.write_file(input, source)!
		build(input, program)!
		result := os.exec([program])
		assert result.exit_code == 0, result.output
		assert result.output.trim_space() == '1\nchanged\ntrue\ntrue\ntrue\ntrue\n6\n7'
	}
}

fn test_metal_tool_cache_permissions() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_permissions_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		cache := os.read_file(os.join_path(@VMODROOT, 'cmd', 'v', 'toolcache.v'))!
		start := cache.index('enum ToolCacheWipeKind {') or { return error('missing wipe kinds') }
		end := cache.index('const tool_cache_lock_ending =') or { return error('missing lock suffix') }
		source := cache[start..end] + launcher_function('toolcache.v', 'tool_cache_wipe_takes')! +
			launcher_function('toolcache.v', 'tool_cache_wipe_takes_posix')! +
			launcher_function('toolcache.v', 'tool_cache_lock_is_repairable')! + "
struct Locks {
	dry bool
mut:
	states map[string]ToolCacheWipeLockState
	first_error string
}
fn mark(mut locks Locks) {
	locks.states['v'] = ToolCacheWipeLockState.held
	locks.first_error = 'busy'
}
fn main() {
	item := ToolCacheWipeItem{kind: .link owner: u32(4294967295) links: u64(18446744073709551615)}
	println(item.kind == .link)
	println(item.kind != ToolCacheWipeKind.file)
	println(item.owner)
	println(item.links)
	println(item.links > 1)
	println(item.owner / 10)
	println(tool_cache_wipe_takes(u32(1), u32(1), u32(0o700), u32(2)))
	println(tool_cache_wipe_takes(u32(1), u32(1), u32(0o722), u32(2)))
	file := ToolCacheWipeItem{kind: .file owner: u32(5) links: u64(1)}
	println(tool_cache_lock_is_repairable(u32(5), u32(5), u32(0o700), file))
	println(tool_cache_lock_is_repairable(u32(5), u32(0), u32(0o1777), file))
	println(tool_cache_lock_is_repairable(u32(5), u32(3), u32(0o700), file))
	println(tool_cache_lock_is_repairable(u32(5), u32(5), u32(0o777), file))
	println(item.kind in [ToolCacheWipeKind.file, .link])
	println(item.links !in [u64(4294967295)])
	mut locks := Locks{dry: true}
	old := locks
	mark(mut locks)
	println(locks.states['v'] == .held)
	println(locks.states['missing'] == .absent)
	println(locks.first_error)
	println(locks.dry && old.first_error == '')
}"
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'permissions')
		os.write_file(input, source)!
		build(input, program)!
		result := os.exec([program])
		assert result.exit_code == 0, result.output
		assert result.output.trim_space().split_into_lines() == [
			'true',
			'true',
			'4294967295',
			'18446744073709551615',
			'true',
			'429496729',
			'true',
			'false',
			'true',
			'true',
			'false',
			'false',
			'true',
			'true',
			'true',
			'true',
			'busy',
			'true',
		]
	}
}

fn test_metal_large_function_index() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_index_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		mut lines := []string{cap: 5001}
		for i in 0 .. 5000 {
			lines << 'fn value_${i}() int { return ${i} }'
		}
		lines << 'fn main() { println(value_4999() + value_1()) }'
		os.write_file(os.join_path(dir, 'main.v'), lines.join('\n'))!
		program := os.join_path(dir, 'large')
		build(dir, program)!
		result := os.exec([program])
		assert result.exit_code == 0, result.output
		assert result.output.trim_space() == '5000'
	}
}
