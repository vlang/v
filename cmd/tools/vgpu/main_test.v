module main

import math
import os
import v.util.version

fn testsuite_begin() {
	$if macos {
		// Metal in a virtual machine has a paravirtual GPU, whose driver cannot compile the kernels.
		if os.exec(['sysctl', '-n', 'kern.hv_vmm_present']).output.trim_space() == '1' {
			eprintln('> skipping: the GPU of a macOS virtual machine cannot run the compiler')
			exit(0)
		}
	}
}

fn test_batch_file_boundaries() ! {
	dir := os.join_path(os.temp_dir(), 'vgpu_batch_${os.getpid()}')
	os.mkdir(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	os.write_file(os.join_path(dir, 'main.v'), 'module main\nfn main() {}')!
	os.write_file(os.join_path(dir, 'empty.v'), '')!
	os.write_file(os.join_path(dir, 'skip_test.v'), 'ignored')!
	for suffix in ['wasm', 'amd64', 'arm64', 'rv64'] {
		os.write_file(os.join_path(dir, 'skip.${suffix}.v'), 'ignored')!
	}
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

fn test_metal_counter_loops() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_counters_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'program')
		os.write_file(input, "fn main() {
	args := ['-d', 'debug', 'foo', 'bar']
	for i := 0; i < args.len; i++ {
		if args[i] == '-d' {
			i++
			continue
		}
		println(args[i])
	}
	for i := args.len - 1; i >= 0; i-- {
		if i == 1 { break }
		println(args[i])
	}
	mut n := 2
	for i := 0; i < n; i++ {
		n--
		for j := 1; j >= 0; j-- {
			println(j)
			if j > 1 { break }
		}
	}
	for i := 0; i < 0; i++ { println('unexpected') }
}")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'foo\nbar\nbar\nfoo\n1\n0'
		for invalid in ['for i := 0; i < 2; j++ {}', 'for i := 0; 1; i++ {}',
			'for i := 0; i < 1; i++ {} println(i)', 'for i := 0; i < 2; i {}'] {
			os.write_file(input, 'fn main() { ${invalid} }')!
			build(input, program + '.o') or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_define_arguments_and_value_branches() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_defines_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'program')
		os.write_file(input, r"module main

fn enabled(args []string, name string) bool {
	for i := 0; i < args.len; i++ {
		arg := args[i]
		define := if arg in ['-d', '-define'] {
			i++
			args[i] or { return false }
		} else if arg == '-skip' {
			if i + 1 < args.len {
				i++
			}
			continue
		} else if arg == '-end' {
			break
		} else if arg.starts_with('-d') {
			arg[2..]
		} else {
			continue
		}
		if define.all_before('=').trim_space() == name
			&& (!define.contains('=') || define.all_after_first('=').len > 0) {
			return true
		}
	}
	return false
}

fn from_end(args []string) bool {
	value := args[1] or { return true }
	return value == 'yes'
}

fn choose(first bool, second bool) int {
	mut amount := if first {
		if second { 2 } else { 3 }
	} else {
		4
	}
	mut result := if amount == 2 {
		amount++
		amount
	} else if amount == 3 {
		return 0
	} else {
		amount
	}
	result++
	return result
}

fn main() {
	println(choose(true, true))
	println(choose(true, false))
	println(choose(false, false))
	println(enabled(['-skip', '-dno', 'skip', '-d', ' x =two=three'], 'x'))
	println(enabled(['-dx='], 'x'))
	println(enabled(['-dx'], 'x'))
	println(enabled(['-d'], 'x'))
	println(enabled(['-end', '-dx'], 'x'))
	println(from_end(['only']))
	println(from_end(['a', 'no']))
	println('  a b\t'.trim_space())
	println('  \n\t'.trim_space().len)
	println('plain'.all_before('='))
	println('plain'.all_after_first('='))
	println('=two=three'.all_after_first('='))
	println('=two'.all_before('=').len)
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '4\n0\n5\ntrue\nfalse\ntrue\nfalse\nfalse\ntrue\nfalse\na b\n0\nplain\nplain\ntwo=three\n0'
		for invalid in [
			"fn main() { x := if true { 1 } else if false { 'bad' } else { 2 } println(x) }",
			'fn main() { x := if true { println(1) } else { 2 } println(x) }',
			'fn main() { x := if true { 1 } println(x) }',
			'fn main() { x := if true { y := 1 y } else { y } println(x) }',
			'fn main() { a := [1] println(a[0] or { return false }) }',
			"fn main() { println('a'.all_before(1)) }",
		] {
			os.write_file(input, invalid)!
			build(input, program + '.o') or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_arm64_integer_widths() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_int_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'program')
		os.write_file(input, "const promoted = int(narrow)
const narrow = i32(-123)
const limit = 4294967296
fn extend(n i32) int { return n }
fn size[T]() int { return sizeof(T) }
fn main() {
	println(size[int]())
	println(size[i32]())
	println(promoted)
	println(9223372036854775807)
	println(-9223372036854775808)
	mut n := limit + 1
	n++
	n += 3
	println(n)
	println(-n / 2)
	println(-n % 2)
	println(1 << 40)
	println(i32(n))
	println(extend(-2147483648))
	a := i32(-2)
	println(a < n)
	println(n - 7 == a)
	println(i64(a))
	println(int(i16(-7)))
	mut small := i32(2147483647)
	small++
	println(int(small))
	println(int(small + n))
	for x in 4294967295 .. 4294967297 {
		println(x)
	}
	vals := [1, n]
	println(limit + 1 in vals)
	println(vals[limit] or { -1 })
	println('x'[limit] or { u8(0) })
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space().split_into_lines() == ['8', '4', '-123', '9223372036854775807',
			'-9223372036854775808', '4294967301', '-2147483650', '-1', '1099511627776', '5',
			'-2147483648', 'true', 'false', '-2', '-7', '-2147483648', '2147483653', '4294967295',
			'4294967296', 'false', '-1', '0']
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
			'import vgpu_missing_module\nfn main() {}':                                   'cannot load imported module'
			'fn main() {':                                                                'unbalanced braces'
			'fn main() { println(missing) }':                                             'unknown name'
			'fn main() { a := 1 a++ }':                                                   'invalid assignment'
			'fn main() { println(9223372036854775808) }':                                 'integer literal out of range'
			'println(-9223372036854775809)':                                              'integer literal out of range'
			'println(1 - 9223372036854775808)':                                           'integer literal out of range'
			'if (1 < 2) + 3 {}':                                                          'expected a comparison'
			'if 1 + (2 < 3) {}':                                                          'expected a comparison'
			'if (1 < 2) == 1 {}':                                                         'expected a comparison'
			'fn f(i int) int { return i } fn main() { if f((1 < 2)) {} }':                'expected a comparison'
			'const a = b + 1 const b = a fn main() {}':                                   'cyclic constant initializer'
			'println(i64(9223372036854775808))':                                          'integer literal out of range'
			'println(i64(-9223372036854775809))':                                         'integer literal out of range'
			'println(1e+)':                                                               'unsupported floating-point literal'
			'println(1.2__3)':                                                            'unsupported floating-point literal'
			'println(1e-37)':                                                             'unsupported floating-point literal'
			'println(18446744073709551616.0)':                                            'unsupported floating-point literal'
			'println(1.5 % 1.0)':                                                         'type mismatch'
			'println(f64(true))':                                                         'type mismatch'
			'type Millis = i64 fn main() { println(Millis(1).missing()) }':               'unknown name'
			'println(i32(2147483648))':                                                   'integer literal out of range'
			'println(i32(-2147483649))':                                                  'integer literal out of range'
			'@[typedef] struct C.host_t { n u64 } fn main() {}':                          'unsupported signature'
			'struct C.task_t {} fn main() {}':                                            'unsupported signature'
			'type C.time_t = u32 fn main() {}':                                           'unsupported signature'
			'fn C.time(&C.time_t) i64 fn main() { C.time(1) }':                           'invalid call arguments'
			'fn C.a(&i32) fn main() { mut a := 0 C.a(&a) }':                              'invalid call arguments'
			'fn f(n &int) { *n = 1 } fn main() {}':                                       'call requires an unsafe block'
			'fn f(p voidptr) &u8 { return &u8(p) } fn main() {}':                         'call requires an unsafe block'
			'fn f(p &u8) &u8 { return p + 1 } fn main() {}':                              'call requires an unsafe block'
			'fn f(n &int) voidptr { return voidptr(n) } fn main() {}':                    'call requires an unsafe block'
			'println(i16(-32769))':                                                       'integer literal out of range'
			'println(i16(32768))':                                                        'integer literal out of range'
			'println(u16(65536))':                                                        'integer literal out of range'
			'fn C.a(&C.Foo) i32 fn C.a(&C.Bar) i32 fn main() {}':                         'duplicate function'
			'fn C.a(&int) int fn C.a(&i32) i32 fn main() {}':                             'duplicate function'
			'fn C.a(int) int fn C.a(u32) i32 fn main() {}':                               'duplicate function'
			'fn C.a(i32) i32 fn C.a(i32) i64 fn main() {}':                               'duplicate function'
			'fn C.a(i32, v ...int) fn C.a(i32, v ...voidptr) fn main() {}':               'duplicate function'
			'fn C.a(voidptr) fn main() { n := 0 C.a(&n) }':                               'invalid call arguments'
			'#include "@DIR/fd_poll.h"\nfn C.v_os_fd_poll_revents(int) i16 fn main() {}': 'unsupported signature'
			'println(u8(256))':                                                           'integer literal out of range'
			'println(u8(-256))':                                                          'integer literal out of range'
			'println(u8(0x100))':                                                         'integer literal out of range'
			"println('abc'[false])":                                                      'type mismatch'
			"println('abc'[2] or { false })":                                             'type mismatch'
			'@[unsafe] fn f() {} fn main() { unsafe { f() } f() }':                       'call requires an unsafe block'
			'@[unsafe] fn f() int {return 1} fn main(){x:=unsafe{f()}+f()}':              'call requires an unsafe block'
			'println(u32(4294967296))':                                                   'integer literal out of range'
			'println(u64(18446744073709551616))':                                         'integer literal out of range'
			'struct S { a int } fn main() { mut s := S{} s.a = 1 }':                      'invalid assignment'
			'struct S { mut: a int } fn main() { s := S{} s.a = 1 }':                     'invalid assignment'
			'println(0o89)':                                                              'integer literal out of range'
			'enum A { a } enum B { a } fn main() { println(A.a == B.a) }':                'type mismatch'
			'enum Kind { file } fn main() { println(Kind.missing) }':                     'unknown name'
			"fn main() { m := map[string]string{} m.delete('x') }":                       'invalid assignment'
			"fn main() { mut m := map[string]string{} m['x'] = true }":                   'type mismatch'
			r'fn main() { $if unknown_target { println(1) } }':                           'unknown name'
			r'fn main() { $if macos { missing() } }':                                     'unknown name'
			'fn main() {} fn main() {}':                                                  'duplicate function'
			'fn main() { println(' + '('.repeat(70) + '0) }':                             'capacity exceeded'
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
	println(C.atoi(c'-123'))
	println(C.abs(C.atoi(c'-123')))
	println(C.strcmp(c'abc', c'abc'))
}")!
		build(file, program)!
		r := os.exec([program])
		assert r.exit_code == 0, r.output
		assert r.output.trim_space() == '4\n-123\n123\n0'
		os.write_file(file, 'fn C.atoi(s &char) int\nfn main() { println(C.atoi(7)) }')!
		build(file, program) or {
			assert err.msg().contains('invalid call arguments')
			return
		}
		assert false, 'an integer cannot supply a C string argument'
	}
}

fn test_metal_compiler_revision() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_revision_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'version.v')
		program := os.join_path(dir, 'version')
		os.write_file(input, r"module main
const v_version = '0.5.3'
const revision = @VCURRENTHASH
fn main() {
	println(@VCURRENTHASH)
	println('V ${v_version} ${@VCURRENTHASH} [${revision}]')
	println(r'${@VCURRENTHASH}')
}
")!
		batch := load_sources(input)!
		assert dispatch(batch)!.state[0] == need_revision
		build(input, program)!
		hash := version.githash(@VMODROOT) or { '' }
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output == '${hash}\nV 0.5.3 ${hash} [${hash}]\n' + r'${@VCURRENTHASH}' + '\n'
		for invalid in [r"println('${@VCURRENTHASHx}')", 'println(@VCURRENTHASHx)'] {
			os.write_file(input, invalid)!
			build(input, program + '.o') or { continue }
			assert false, 'accepted ${invalid}'
		}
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
		// Both generations should carry the same offline library when available.
		if has_metal_compiler() {
			for compiler in [first, second] {
				sections := os.exec(['xcrun', 'otool', '-l', compiler])
				assert sections.exit_code == 0, sections.output
				assert sections.output.contains('sectname __vgpu_library')
			}
		}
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
		// The standalone compiler resolves vlib from its working tree. Exercise
		// raw path bytes and run the result from a different directory.
		root_dir := os.join_path(dir, r'root $tree')
		os.mkdir(root_dir)!
		os.write_file(os.join_path(root_dir, 'path.v'), r"println(@VEXEROOT + '/vlib')
println('[${@VCURRENTHASH}]')")!
		os.chdir(root_dir)!
		path_build := os.exec([second, '-o', 'path_program', 'path.v'])
		os.chdir(dir)!
		assert path_build.exit_code == 0, path_build.output
		path_run := os.exec([os.join_path(root_dir, 'path_program')])
		assert path_run.exit_code == 0, path_run.output
		assert path_run.output.trim_space() == os.join_path(os.real_path(root_dir), 'vlib') + '\n[]'
		os.write_file('payload.txt', r'@VEXEROOT $unused \n')!
		os.write_file(os.join_path(root_dir, 'embed.v'), r"println($embed_file('@VEXEROOT/payload.txt').to_string())")!
		embed := os.exec([second, '-o', 'embedded', os.join_path(root_dir, 'embed.v')])
		assert embed.exit_code == 0, embed.output
		os.rm('payload.txt')!
		assert os.exec(['./embedded']).output.trim_space() == r'@VEXEROOT $unused \n'
		missing_embed := os.exec([second, '-o', 'embedded.o', os.join_path(root_dir, 'embed.v')])
		assert missing_embed.exit_code != 0
		assert missing_embed.output.contains('cannot load embedded file'), missing_embed.output
		// Compare standalone selection against the regular V directory filter.
		os.mkdir('platform')!
		// A small import fits the initial buffers. Cross a page boundary
		// with the next module, then reuse the grown buffers for the leaf.
		os.mkdir('platform/outer')!
		os.mkdir('platform/inner')!
		os.mkdir('platform/leaf')!
		os.write_file('platform/leaf/value.v', 'module leaf\npub fn value() int { return helper() }')!
		os.write_file('platform/leaf/value.c.v', 'module leaf\npub fn value() int { return 99 }\nfn helper() int { return 3 }')!
		os.write_file('platform/inner/value.v', 'module inner\nimport leaf\n//' + 'x'.repeat(16384) +
			'\npub fn value() int { return leaf.value() }')!
		os.write_file('platform/outer/value.v', 'module outer\nimport inner\npub fn value() int { return inner.value() }')!
		os.write_file('platform/main.v', 'module main\nimport outer\nfn main() { println(target() + fallback() + outer.value()) }')!
		os.write_file('platform/target_darwin.c.v', 'module main\nfn target() int { return 1 }')!
		os.write_file('platform/fallback_default.v', 'module main\nfn fallback() int { return 2 }')!
		for file in ['target_default.v', 'target_linux.c.v', 'target_freebsd.v', 'target_amd64.v',
			'optional_d_linux.v', 'fallback_windows.c.v', 'other.wasm.v', 'other.amd64.v',
			'other.arm64.v', 'other.rv64.v'] {
			os.write_file('platform/${file}', 'must be excluded')!
		}
		selected := os.exec([second, '-o', 'platform.o', 'platform'])
		assert selected.exit_code == 0, selected.output
		mut platform := load_sources('platform')!
		assert os.read_bytes('platform.o')! == compile(mut platform)!
		build('platform', './platform_app')!
		platform_run := os.exec(['./platform_app'])
		assert platform_run.exit_code == 0 && platform_run.output.trim_space() == '6', platform_run.output
		for name in ['value.c.v', 'other.c.v'] {
			os.write_file('platform/leaf/${name}', 'module leaf\npub fn value() int { return 7 }\n' +
				if name == 'value.c.v' { 'pub fn value() int { return 8 }' } else { '' })!
			rejected := os.exec([second, '-o', 'bad.o', 'platform'])
			assert rejected.exit_code != 0 && rejected.output.contains('duplicate function'), rejected.output
			os.rm('platform/leaf/${name}')!
		}
		// The raw object must exclude the GPU's link input spans. Only an
		// executable needs the prebuilt dependency, and it is linked once.
		flag_file := os.join_path(@VMODROOT, 'vlib', 'os', 'execute_capture_nix_flag_notd_freestanding.c.v')
		flags := os.read_file(flag_file)!.split_into_lines().filter(it.starts_with('#flag '))
		assert flags.len > 1
		os.write_file('flag.c.v', 'module main\n' + flags.join('\n') + '
#flag windows -lws2_32
#flag macos @VEXEROOT/vlib/os/execute_capture_nix.o
fn C.linked_value() int
fn main() { println(C.linked_value()) }
')!
		mut flagged := load_sources('flag.c.v')!
		obj := compile(mut flagged)!
		assert flagged.objects == [os.join_path(@VMODROOT, 'vlib', 'os', 'execute_capture_nix.o')]
		raw := os.exec([second, '-o', 'flag.o', 'flag.c.v'])
		assert raw.exit_code == 0, raw.output
		assert os.read_bytes('flag.o')! == obj
		missing := os.exec([second, '-o', 'flag', 'flag.c.v'])
		assert missing.exit_code != 0
		assert missing.output.contains('execute_capture_nix.o'), missing.output
		os.mkdir_all('vlib/os')!
		os.write_file('fixture.s', '.text\n.globl _linked_value\n_linked_value:\nmov w0, #123\nret\n')!
		assembled := os.exec(['xcrun', 'clang', '-arch', 'arm64', '-mmacosx-version-min=11.0',
			'-c', 'fixture.s', '-o', 'vlib/os/execute_capture_nix.o'])
		assert assembled.exit_code == 0, assembled.output
		linked := os.exec([second, '-o', 'flag', 'flag.c.v'])
		assert linked.exit_code == 0, linked.output
		assert os.exec(['./flag']).output.trim_space() == '123'
		// Check FastC's actual conditional dependencies without requiring TCC.
		fastc := os.join_path(@VMODROOT, 'vlib', 'v', 'gen', 'fastc')
		darwin := os.read_file(os.join_path(fastc, 'link_darwin.c.v'))!
		preamble := darwin.all_after('import strings').all_before('const fastc_tcc_output_exe')
		os.write_file('fastc.c.v', 'module main\n' + preamble + '\nfn main() {}')!
		mut inputs := load_sources('fastc.c.v')!
		compile(mut inputs)!
		assert inputs.objects == [
			os.join_path(@VMODROOT, 'thirdparty', 'tcc', 'lib', 'libtcc.a'),
			os.join_path(fastc, 'libtcc_system_darwin.o'),
		]
		archived := os.exec(['xcrun', 'ar', 'rcs', 'fixture.a', 'vlib/os/execute_capture_nix.o'])
		assert archived.exit_code == 0, archived.output
		os.write_file('archive.c.v', 'module main
#flag darwin @VEXEROOT/fixture.a
fn C.linked_value() int
fn main() { println(C.linked_value()) }
')!
		archive_link := os.exec([second, '-o', 'archive', 'archive.c.v'])
		assert archive_link.exit_code == 0, archive_link.output
		assert os.exec(['./archive']).output.trim_space() == '123'
		os.write_file('module_flag.c.v', 'module main
#flag @VMODROOT/vlib/os/execute_capture_nix.c
fn C.linked_value() int
fn main() { println(C.linked_value()) }
')!
		mut module_flag := load_sources('module_flag.c.v')!
		compile(mut module_flag)!
		assert module_flag.objects == flagged.objects
		module_link := os.exec([second, '-o', 'module_flag', 'module_flag.c.v'])
		assert module_link.exit_code == 0, module_link.output
		assert os.exec(['./module_flag']).output.trim_space() == '123'
		// The program needs only the prebuilt adapter, with no header in this tree.
		os.mkdir_all('vlib/os/filelock')!
		adapter := os.join_path(@VMODROOT, 'cmd', 'tools', 'vgpu', 'standalone', 'filelock.c')
		cc := os.exec(['xcrun', 'clang', '-arch', 'arm64', '-mmacosx-version-min=11.0', '-I',
			@VMODROOT, '-c', adapter, '-o', 'vlib/os/filelock/filelock_helpers.o'])
		assert cc.exit_code == 0, cc.output
		lock_source := os.read_file(os.join_path(@VMODROOT, 'vlib', 'os', 'filelock', 'lib_nix.c.v'))!
		lock_end := lock_source.index('fn (l &FileLock)') or { return error('missing lock methods') }
		os.write_file('lock.c.v', lock_source[..lock_end].replace_once('module filelock', 'module main') + "
fn main() {
	fd := C.open(c'lockme', C.O_RDWR | C.O_CREAT, 0o600)
	println(fd >= 0)
	println(C.v_filelock_lock(fd, 1, 1, u64(0), u64(8)))
	println(C.v_filelock_unlock(fd, u64(0), u64(8)))
	println(C.flock(fd, C.LOCK_EX | C.LOCK_NB))
	println(C.close(fd))
	println(C.unlink(c'lockme'))
}
")!
		mut lock_batch := load_sources('lock.c.v')!
		compile(mut lock_batch)!
		assert lock_batch.objects == [os.join_path(@VMODROOT, 'vlib', 'os', 'filelock', 'filelock_helpers.o')]
		lock_link := os.exec([second, '-o', 'lock', 'lock.c.v'])
		assert lock_link.exit_code == 0, lock_link.output
		locked := os.exec(['./lock'])
		assert locked.exit_code == 0, locked.output
		assert locked.output.trim_space() == 'true\n0\n0\n0\n0\n0'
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

fn test_metal_import_batches_and_buffer_reuse() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_batches_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		os.write_file(input, 'module main
import left
import right as other
fn main() { println(left.value() + other.value()) }
')!
		os.write_file(os.join_path(dir, 'extra.v'), 'module main
import left as again
fn extra() int { return again.value() }
')!
		for name in ['left', 'right'] {
			os.mkdir(os.join_path(dir, name))!
			os.write_file(os.join_path(dir, name, 'item.v'), 'module ${name}
import sharedlib
pub fn value() int { return sharedlib.number() }
')!
		}
		os.mkdir(os.join_path(dir, 'sharedlib'))!
		os.write_file(os.join_path(dir, 'sharedlib', 'number.v'), 'module sharedlib
pub fn number() int { return 21 }
')!
		mut batch := load_sources(dir)!
		request := dispatch(batch)!
		assert request.state[0] == 16
		assert request.state[7] == 2
		expected := compile(mut batch)!
		assert batch.paths.len == 5
		// Dirty the same buffers with a failing build and a smaller program.
		os.write_file(input, 'fn main() { unknown_name() }')!
		mut bad := load_sources(input)!
		mut rejected := false
		compile(mut bad) or { rejected = true }
		assert rejected
		os.write_file(input, 'fn main() { println(1) }')!
		mut small := load_sources(input)!
		assert compile(mut small)!.len > 0
		assert compile(mut batch)! == expected

		// The 65th import must be requested on a subsequent dispatch.
		mut lines := ['module main']
		for i in 0 .. 65 {
			name := 'unit${i}'
			lines << 'import ${name}'
			os.mkdir(os.join_path(dir, name))!
			os.write_file(os.join_path(dir, name, 'item.v'), 'module ${name}\npub fn value() int { return ${i} }')!
		}
		lines << 'fn main() { println(unit64.value()) }'
		os.write_file(input, lines.join('\n'))!
		mut wide := load_sources(input)!
		first := dispatch(wide)!
		assert first.state[0] == 16
		assert first.state[7] == 64
		assert compile(mut wide)!.len > 0
		assert wide.paths.len == 66
	}
}

fn test_metal_parallel_layout_and_startup_types() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_offsets_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'program')
		mut lines := ['module main']
		for i in 0 .. 70 {
			lines << 'const x_${i} = value_${i}()'
			lines << 'fn value_${i}() int { return ${i} }'
			lines << 'fn show_${i}() { println(x_${i}) }'
		}
		lines << 'fn main() { show_69() show_0() show_32() }'
		os.write_file(input, lines.join('\n'))!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '69\n0\n32'
	}
}

fn test_metal_imports_resolve_by_module_and_visibility() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_modules_${os.getpid()}')
		os.mkdir_all(os.join_path(dir, 'lib', 'maths'))!
		defer { os.rmdir_all(dir) or {} }
		os.mkdir(os.join_path(dir, 'common'))!
		os.write_file(os.join_path(dir, 'common', 'numbers.v'), 'module common
pub struct Entry { pub: value int }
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
		os.write_file(file, 'module main
import lib.maths as numbers
import common as base
struct History { entries []&base.Entry }
fn latest(entries []&base.Entry) int { return entries[0].value }
fn main() {
	mut entries := []&base.Entry{}
	entries << &base.Entry{value: numbers.product()}
	history := History{entries: entries}
	println(latest(history.entries) + base.value())
}
')!
		build(file, program)!
		aliased := os.exec([program])
		assert aliased.exit_code == 0, aliased.output
		assert aliased.output.trim_space() == '27'
		os.write_file(file, 'import lib.maths as numbers\nfn main() { println(maths.product()) }')!
		mut rejected := false
		build(file, program) or {
			assert err.msg().contains('unknown name'), err.msg()
			rejected = true
		}
		assert rejected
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

fn test_metal_struct_arithmetic_methods() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_arithmetic_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'program')
		os.write_file(input, 'module main
struct Scalar { n int }
fn (a Scalar) + (b Scalar) Scalar { return Scalar{n: a.n + b.n} }
fn (a Scalar) - (b Scalar) Scalar { return Scalar{n: a.n - b.n} }
fn (a Scalar) * (b Scalar) Scalar { return Scalar{n: a.n * b.n} }
fn (a Scalar) / (b Scalar) Scalar { return Scalar{n: a.n / b.n} }
fn (a Scalar) % (b Scalar) Scalar { return Scalar{n: a.n % b.n} }
fn main() {
	a := Scalar{n: 19}
	b := Scalar{n: 4}
	c := a - b * b + a / b
	d := a % b
	println(c.n)
	println(d.n)
}
')!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '7\n3'
		for decl in ['+ (b Scalar) bool { return false }', '* (b int) Scalar { return a }'] {
			os.write_file(input, 'struct Scalar { n int } fn (a Scalar) ${decl} fn main() {}')!
			build(input, program + '.o') or {
				assert err.msg().contains('unsupported signature'), err.msg()
				continue
			}
			assert false, 'accepted ${decl}'
		}
	}
}

fn test_metal_native_float_arguments() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_native_float_${os.getpid()}')
		os.mkdir_all(os.join_path(dir, 'roots'))!
		defer { os.rmdir_all(dir) or {} }
		sqrt := os.read_file(os.join_path(@VMODROOT, 'vlib', 'math', 'sqrt.c.v'))!
		os.write_file(os.join_path(dir, 'roots', 'sqrt.c.v'), sqrt.replace_once('module math',
			'module roots'))!
		input := os.join_path(dir, 'main.c.v')
		program := os.join_path(dir, 'program')
		os.write_file(input, 'module main
import roots
#flag -lm
@[noalloc; nosuspend]
fn C.ldexp(x f64, exp i32) f64
fn C.fma(f64, f64, f64) f64
fn main() {
	println(roots.sqrt(81.0) == 9.0)
	println(roots.sqrtf(f32(25.0)) == f32(5.0))
	println(C.ldexp(1.5, 3) == 12.0)
	println(C.fma(3.0, 4.0, 2.0) == 14.0)
}')!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'true\ntrue\ntrue\ntrue'
		for params in ['f64, ...int', 'f32, int, int, int, int, int, int, int, int',
			'int, int, int, int, int, int, int, int, f64'] {
			os.write_file(input, 'fn C.bad(${params}) f64 fn main() {}')!
			build(input, program + '.o') or {
				assert err.msg().contains('unsupported signature'), err.msg()
				continue
			}
			assert false, 'accepted ${params}'
		}
	}
}

fn test_metal_compiler_constants() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_compiler_constants_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'constants')
		flat := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'flat', 'flat.v'))!
		start := flat.index('pub const source_value_kinds =') or { return error('missing mask') }
		end := flat.index_after('\n\n', start) or { return error('missing end of mask') }
		os.write_file(input, 'module main\n' + source_block(flat, 'pub enum NodeKind as u8 {')! +
			flat[start..end] + '\nfn main() { println(source_value_kinds) }')!
		build(input, program)!
		mask := os.exec([program])
		assert mask.exit_code == 0, mask.output
		assert mask.output.trim_space() == '232022409216'
		os.mkdir(os.join_path(dir, 'values'))!
		os.write_file(os.join_path(dir, 'values', 'values.v'), 'module values
pub const ieee = 42
pub fn new(n int) int { return n + 1 }
')!
		os.write_file(input, 'module main
import values
struct Item { n int }
const int_size = int(sizeof(int)) * 8
const width = sizeof(u64)
const zero = Item{n: 0}
const alias = zero
const one = item(1)
const from_name = item(limit)
const limit = 7
const table = values.new(values.ieee)
fn item(n int) Item { return Item{n: n} }
fn main() {
	println(int_size)
	println(width)
	println(alias.n)
	println(one.n)
	println(from_name.n)
	println(table)
}
')!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '64\n8\n0\n1\n7\n43'
		for bad in ['u64(1) << u8(Kind.missing)', 'sizeof(Unknown)', 'identity(missing)'] {
			os.write_file(input, 'enum Kind { first }
fn identity(n int) int { return n }
const value = ${bad}
fn main() { println(value) }')!
			build(input, program) or { continue }
			assert false, 'unexpectedly accepted ${bad}'
		}
	}
}

fn test_metal_deflate_tables() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_levels_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'levels')
		src := os.read_file(os.join_path(@VMODROOT, 'vlib', 'compress', 'deflate',
			'deflate_compress.v'))!
		start := src.index('struct LevelConfig {') or { return error('missing LevelConfig') }
		end := src.index_after(']!', start) or { return error('missing level table') }
		os.write_file(input, 'module main\n' + src[start..end + 2] + '
fn main() {
	println(fixed_ll_tree)
	println(fixed_d_tree)
	println(level_configs.len)
	first := level_configs[0]
	last := level_configs[9]
	println(first.lazy)
	println(last.max_chain)
	println(last.lazy)
}
enum CodeSet {
	litlen
	distance
}
const fixed_ll_tree = build_fixed_huff_tree(fixed_litlen_lens, .litlen)
const fixed_d_tree = build_fixed_huff_tree(fixed_litlen_lens, .distance)
const fixed_litlen_lens = fixed_litlen_lengths()
fn fixed_litlen_lengths() []int { return [12, 34] }
fn build_fixed_huff_tree(lengths []int, set CodeSet) int {
	if set == .litlen { return lengths[0] }
	return lengths[1]
}
')!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '12\n34\n10\nfalse\n4096\ntrue'
		for bad in ['Pair{1}', 'Pair{1, true, 2}', 'Pair{1, enabled: true}', 'Pair{true, 1}',
			'Pair{1, true}, Other{1, true}'] {
			os.write_file(input, 'struct Pair { n int enabled bool }
struct Other { n int enabled bool }
const pairs = [${bad}]!
fn main() { println(pairs.len) }')!
			build(input, program) or { continue }
			assert false, 'unexpectedly accepted ${bad}'
		}
	}
}

fn test_metal_darwin_open_flags_and_float_table() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_flags_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.c.v')
		program := os.join_path(dir, 'flags')
		src := os.read_file(os.join_path(@VMODROOT, 'vlib', 'os', 'const_nix.c.v'))!
		flags := src.split_into_lines().filter(it.starts_with('const o_'))
		os.write_file(input, 'module main\n#include <sys/random.h>\n' + flags.join('\n') + '
const pow10tab = [f64(1e+00), 1e+01, 1e+02]
fn main() {
	println(o_wronly)
	println(o_excl)
	println(o_noctty)
	println(o_trunc)
	println(o_append)
	println(o_nonblock)
	println(o_sync)
	println(pow10tab.len)
	println(pow10tab[2] == 100.0)
}
')!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '1\n2048\n131072\n1024\n8\n4\n128\n3\ntrue'
	}
}

fn test_metal_named_integer_tables() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_props_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'props')
		src := os.read_file(os.join_path(@VMODROOT, 'vlib', 'encoding', 'utf8', 'utf8_tables.v'))!
		start := src.index('const p_c =') or { return error('missing property flags') }
		end := src.index_after(']!', start) or { return error('missing property table') }
		os.write_file(input, 'module main\n' + src[start..end + 2] + '
const flags = [later | 1, later]
const later = 4
fn main() {
	println(props.len)
	println(props[0])
	println(props[65])
	println(props[173])
	println(props[255])
	println(flags[0])
}
')!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '256\n1\n160\n0\n192\n5'
		for bad in ['[bit bit]!', '[bit, true]!', '[bit | bus]!', '[bit |\n]!'] {
			os.write_file(input, 'const bit = 1\nconst flags = ${bad}\nfn main() { println(flags[0]) }')!
			build(input, program) or { continue }
			assert false, 'unexpectedly accepted ${bad}'
		}
	}
}

fn test_metal_math_tables_and_generic_operators() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_math_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'program')
		// The portable bit counters read tables with u8 indices and use typed shifts.
		os.write_file(input, "module main
import math.bits
fn main() {
	println(bits.leading_zeros_8(u8(1)))
	println(bits.ones_count_64(u64(7)))
	println(bits.ones_count_64(max_u64))
	mut a := [3, 5, 7]
	a[u8(1)] = 9
	println(a[u16(1)])
	println(a[i8(-1)] or { 12 })
	println(a[max_u64] or { 13 })
	println('abc'[u32(1)..u64(3)])
}")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '7\n3\n64\n9\n12\n13\nbc'
		// A generic record can be used without specializing its operator methods.
		saturating := os.read_file(os.join_path(@VMODROOT, 'vlib', 'math', 'saturating.v'))!
		os.write_file(input, saturating.replace_once('module math', 'module main') +
			'\nfn main() { println(Saturating[int]{value: 42}.value) }')!
		build(input, program)!
		value := os.exec([program])
		assert value.exit_code == 0 && value.output.trim_space() == '42', value.output
	}
}

fn test_metal_imported_callbacks_and_initializers_are_reachable() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_reach_${os.getpid()}')
		os.mkdir_all(os.join_path(dir, 'dep'))!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'program')
		dep := os.join_path(dir, 'dep', 'lib.c.v')
		os.write_file(dep, "module dep
fn init() { println('init') }
fn C.not_in_libsystem() int
fn C.abs(x i32) i32
fn unused() int { return C.not_in_libsystem() }
pub fn answer(n int) int { return int(C.abs(i32(n))) }
pub fn broken(n int) int { return absent(n) }
")!
		source := 'module main
import dep
type Callback = fn (int) int
fn apply(cb Callback) int { return cb(-42) }
fn main() { println(apply(dep.answer)) }
'
		os.write_file(input, source)!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0 && run.output.trim_space() == 'init\n42', run.output
		// The same invalid body must be diagnosed when used, including by address.
		for call in ['apply(dep.broken)', 'dep.broken(1)'] {
			os.write_file(input, source.replace('apply(dep.answer)', call))!
			build(input, program + '.o') or {
				assert err.msg().contains('unknown name'), err.msg()
				continue
			}
			assert false, 'missed error in ${call}'
		}
	}
}

fn test_metal_import_after_16_mib() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_late_import_${os.getpid()}')
		os.mkdir_all(os.join_path(dir, 'items'))!
		defer { os.rmdir_all(dir) or {} }
		// Token indices start at the file's byte offset. Place the importing
		// file past the former method scope boundary, as in cmd/v.
		os.write_file(os.join_path(dir, 'a.v'), 'module main\n//' + ' '.repeat(1 << 24))!
		os.write_file(os.join_path(dir, 'items', 'item.v'), 'module items
pub struct Item { pub: value int }
pub fn (item Item) get() int { return item.value }
pub fn create() Item { return Item{value: 42} }
')!
		os.write_file(os.join_path(dir, 'z.v'), 'module main
import items
struct Box { item items.Item }
fn main() {
	box := Box{item: items.create()}
	println(box.item.get())
}
')!
		program := os.join_path(dir, 'late')
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '42'
	}
}

fn test_metal_selective_imports_are_file_local() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_selective_${os.getpid()}')
		os.mkdir_all(os.join_path(dir, 'lib', 'maths'))!
		defer { os.rmdir_all(dir) or {} }
		os.mkdir(os.join_path(dir, 'after'))!
		os.mkdir(os.join_path(dir, 'wrapper'))!
		os.write_file(os.join_path(dir, 'lib', 'maths', 'calc.v'), 'module maths

pub struct Entry {
pub:
	value int
}

pub enum Kind {
	low
	high
}

pub type Count = i32
pub fn add(x int) int { return x + 3 }
pub fn twice(x int) int { return x * 2 }
pub fn identity[T](x T) T { return x }
pub const base = 5
fn hidden() int { return 0 }
')!
		os.write_file(os.join_path(dir, 'after', 'after.v'), 'module after
fn init() { println(11) }
pub fn result() int { return 4 }
')!
		os.write_file(os.join_path(dir, 'wrapper', 'wrapper.v'), 'module wrapper
import lib.maths { add, twice, Entry, Kind, Count, identity, }
import after
fn init() { println(12) }
fn value(e Entry) int { return e.value }
pub fn total() int {
	item := Entry{value: twice(add(maths.base))}
	println(Kind.high == maths.Kind.high)
	println(identity[int](19))
	println(int(Count(9)))
	return value(item) + after.result()
}
')!
		file := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'program')
		os.write_file(file, 'module main
import wrapper { total }
import lib.maths { add }
fn main() {
	println(total())
	println(maths.twice(add(1)))
}
')!
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '11\n12\ntrue\n19\n9\n20\n8'
		os.write_file(os.join_path(dir, 'other.v'), 'module main\nfn other() int { return add(0) }')!
		mut rejected := false
		build(dir, program + '.o') or {
			assert err.msg().contains('unknown name'), err.msg()
			rejected = true
		}
		assert rejected
		for source, diagnostic in {
			'import lib.maths { hidden }':                                       'unknown name'
			'import lib.maths { missing }':                                      'unknown name'
			'import lib.maths { base }':                                         'unknown name'
			'import lib.maths { add, add }':                                     'duplicate function'
			'import lib.maths { add }\nfn add() {}':                             'duplicate function'
			'import lib.maths { }':                                              'invalid module or function declaration'
			'import lib.maths { add twice }':                                    'invalid module or function declaration'
			'import lib.maths { add':                                            'invalid module or function declaration'
			'import lib.maths { add }\nimport after\nfn bad() { after.add(1) }': 'unknown name'
		} {
			os.write_file(file, 'module main\n${source}\nfn main() {}')!
			build(file, program + '.o') or {
				assert err.msg().contains(diagnostic), '${source} gave ${err}'
				continue
			}
			assert false, 'accepted ${source}'
		}
	}
}

// Exercise compiler code as checked in, including its original signatures and bodies.
fn launcher_function(file string, name string) !string {
	return source_block(os.read_file(os.join_path(@VMODROOT, 'cmd', 'v', file))!, 'fn ${name}(')
}

fn source_block(source string, header string) !string {
	start := source.index(header) or { return error('missing ${header}') }
	body := source[start..]
	end := body.index('\n}') or { return error('missing end of ${header}') }
	return body[..end + 2] + '\n'
}

fn test_metal_conditional_arguments_and_string_match() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_branches_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'branches')
		os.write_file(input, r"module main
fn choose(flag bool, label string, done bool) {
	if flag && done { println(label) }
}
fn mark(n int) int {
	println(n)
	return n
}
fn add(a int, b int, c int) int { return a + b + c }
fn id(text string) string {
	println('subject')
	return text
}
fn classify(text string) int {
	return match id(text) {
		'fastc' { 1 }
		'amd64', 'x64', 'x86_64', 'x86-64' { 2 }
		'' { 3 }
		'v\n' { 4 }
		else { 5 }
	}
}
fn main() {
	primary := 'primary'
	vexe := 'backup'
	choose(true, if primary != '' && primary != vexe { primary } else { vexe }, true)
	choose(true, if primary == '' { primary } else { vexe }, true)
	println(add(10, if true { mark(1) } else { mark(2) }, 100))
	println(add(20, if false { mark(3) } else { if true { mark(4) } else { mark(5) } }, 200))
	for text in ['x64', 'x86-64', '', 'fastc', 'v\n', 'other'] {
		println(classify(text))
	}
	match vexe {
		'backup', 'fallback' { println(42) }
		else { println(0) }
	}
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'primary\nbackup\n1\n111\n4\n224\nsubject\n2\nsubject\n2\nsubject\n3\nsubject\n1\nsubject\n4\nsubject\n5\n42'

		// Exercise the compiler's own grouped backend names and compile-time branches.
		os.write_file(input, launcher_function('full_compiler.v', 'full_compiler_is_required')! + "
fn selected_backend(args []string) string { return args[0] }
fn compiler_option_requested(args []string, name string) bool { return false }
fn compiler_define_is_enabled(args []string, name string) bool { return false }
fn main() { println(full_compiler_is_required(['amd64'])) }
")!
		build(input, program)!
		launcher := os.exec([program])
		assert launcher.exit_code == 0, launcher.output
		assert launcher.output.trim_space() == 'false'

		for invalid in [
			'if 1 { 2 } else { 3 }',
			'if true { 2 } else { false }',
			'if true { 2 }',
			'if true { 2 } else {}',
		] {
			os.write_file(input, 'fn use_arg(n int) {} fn main() { use_arg(${invalid}) }')!
			build(input, program) or { continue }
			assert false, 'accepted ${invalid}'
		}
		for arms in [
			"'a' { 1 }",
			"'a', 'a' { 1 } else { 2 }",
			r"'a' { 1 } '\x61' { 2 } else { 3 }",
			"'a' { 1 } else { true }",
			'1 { 1 } else { 2 }',
		] {
			os.write_file(input, "fn main() { println(match 'a' { ${arms} }) }")!
			build(input, program) or { continue }
			assert false, 'accepted ${arms}'
		}
	}
}

fn test_metal_diagnostics_and_exit() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_diagnostics_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'diagnostics')
		os.write_file(input, "fn choose(code int) int {
	if code == 0 { return 0 }
	eprintln('unknown option: %s %d')
	eprintln(false)
	eprintln(-42)
	eprintln(1.5)
	exit(code)
}
fn main() {
	println('kept')
	println(choose(7))
}
")!
		build(input, program)!
		mut child := os.new_process(program)
		child.set_redirect_stdio()
		child.run()
		child.wait()
		stdout := child.stdout_slurp()
		stderr := child.stderr_slurp()
		child.close()
		assert child.code == 7
		assert stdout == 'kept\n'
		assert stderr == 'unknown option: %s %d\nfalse\n-42\n1.5\n'
		for invalid in ['exit()', 'exit(true)', 'exit(1, 2)', 'eprintln()', 'eprintln(1, 2)'] {
			os.write_file(input, 'fn main() { ${invalid} }')!
			build(input, program) or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_interpolates_struct_fields_and_array_joins() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_interpolation_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'diagnostic')
		source := r"module main

const backends = ['c', 'fastc', 'arm64', 'amd64', 'wasm']

struct Manifest {
	id int
	backend string
	flags []string
}

fn main() {
	path := 'v.mod'
	m := Manifest{17, 'invalid', ['fast', 'safe']}
	println('${path}: unknown backend `${m.backend}`; expected ${backends.join(', ')}')
	println('${m.id}: ${m.flags.join(' + ')}')
	arr := ['a', 'b', 'c']
	println('${arr.join('')}/${arr.join('猫')}')
}
"
		os.write_file(input, source)!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.split_into_lines() == [
			'v.mod: unknown backend `invalid`; expected c, fastc, arm64, amd64, wasm',
			'17: fast + safe',
			'abc/a猫b猫c',
		]
		for invalid in ['m.unknown', "m.id.join('|')", 'backends.join()', 'backends.join(1)',
			"arr.join('a', 'b')", "arr.join('|')extra"] {
			os.write_file(input, source.replace("arr.join('猫')", invalid))!
			build(input, program) or { continue }
			assert false, 'accepted interpolation of ${invalid}'
		}
	}
}

fn test_metal_project_test_groups() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_groups_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'groups')
		source := launcher_function('project_backend.v', 'project_test_runs')! + r"
fn backend_option_given(args []string) bool {
	return '-b' in args
}

fn project_backend(path string) string {
	if path.starts_with('arm/') { return 'arm64' }
	return ''
}

fn main() {
	args := ['-prod', 'test', '-run-only', 'pattern', 'arm/a', 'plain', 'arm/b']
	for run in project_test_runs(args, 1) {
		println(run.join('|'))
	}
	for run in project_test_runs(['test', 'arm/a', 'arm/b'], 0) {
		println(run.join('|'))
	}
	for run in project_test_runs(['-b', 'js', 'test', 'arm/a'], 2) {
		println(run.join('|'))
	}
}
"
		os.write_file(input, source)!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.split_into_lines() == [
			'-b|arm64|-prod|test|-run-only|pattern|arm/a|arm/b',
			'-prod|test|-run-only|pattern|plain',
			'-b|arm64|test|arm/a|arm/b',
			'-b|js|test|arm/a',
		]
		os.write_file(input, r"module main

fn main() {
	names := ['one', 'two', 'one', '']
	println(names.index('on' + 'e'))
	println(names.index(''))
	println(names.index('missing'))
	println([]string{}.index('one'))
	println('two' in names)
	println('missing' !in names)
	mut rows := [][]string{}
	rows << []string{}
	rows << ['base']
	rows[0] << 'hi'
	rows[1] << ['a', 'b']
	rows[1] << rows[0]
	println(rows[0].join('/'))
	println(rows[1].join('/'))
}
")!
		build(input, program)!
		arrays := os.exec([program])
		assert arrays.exit_code == 0, arrays.output
		assert arrays.output == '0\n3\n-1\n-1\ntrue\ntrue\nhi\nbase/a/b/hi\n'
		for invalid in [
			"println(['a'].index(1))",
			"println(['a'].index('a', 'b'))",
			"rows := [['a']] rows[0] << 'b'",
			"mut rows := [['a']] rows[0] << 42",
			"mut names := ['a'] names[0] << 'b'",
		] {
			os.write_file(input, 'fn main() { ${invalid} }')!
			build(input, program) or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_unicode_case_conversion() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_case_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'case')
		obj := os.join_path(dir, 'case.o')
		os.write_file(input, r"module main

fn main() {
	text := 'aZßΔǅẞ猫𐐨🙂'
	println(text.to_upper())
	println(text.to_lower())
	println(text)
	println(' AuF '.trim_space().to_lower() in ['auf', 'aus'])
	println(''.to_upper().len)
	println('İ'.to_lower() + 'ı'.to_upper())
	println(`ǅ`.to_lower())
	println(`ǆ`.to_upper())
	println('Abcd'.to_lower().to_upper())
}
")!
		mut batch := load_sources(input)!
		object := compile(mut batch)!
		assert batch.paths.len == 3
		assert batch.paths[1].ends_with('rune_map.v')
		assert batch.paths[2].ends_with('case.v')
		os.write_file_array(obj, object)!
		link_object(obj, program, [])!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output == 'AZßΔǄẞ猫𐐀🙂\nazßδǆß猫𐐨🙂\naZßΔǅẞ猫𐐨🙂\ntrue\n0\niI\nǆ\nǄ\nABCD\n'
		for invalid in ["'a'.to_lower(1)", "`a`.to_upper('x')", "['a'].to_lower()"] {
			os.write_file(input, 'fn main() { println(${invalid}) }')!
			build(input, program) or { continue }
			assert false, 'accepted ${invalid}'
		}
		os.mkdir(os.join_path(dir, 'os'))!
		os.write_file(os.join_path(dir, 'os', 'os.v'), "module os
pub fn getenv(name string) string {
	if name == 'VTOOLS_NO_CACHE' { return ' YeS ' }
	return 'oFF'
}
")!
		disabled := launcher_function('toolcache.v', 'tool_cache_is_disabled')!
		verbose := launcher_function('toolcache.v', 'tool_cache_is_verbose')!
		os.write_file(input, "module main
import os
const tool_cache_disable_env = 'VTOOLS_NO_CACHE'
const tool_cache_verbose_env = 'VTOOLS_CACHE_VERBOSE'
${disabled}
${verbose}
fn main() {
	println(tool_cache_is_disabled())
	println(tool_cache_is_verbose())
}
")!
		build(input, program)!
		check := os.exec([program])
		assert check.exit_code == 0, check.output
		assert check.output == 'true\nfalse\n'
	}
}

fn test_metal_array_predicates() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_predicates_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'predicates')
		os.write_file(input, r"module main
fn inspect(n int) bool {
	println(n)
	return n == 2
}
fn numbers() []int {
	println('numbers')
	return [1, 2, 3]
}
fn main() {
	missing := []int{}
	println(missing.any(inspect(it)))
	println(missing.all(inspect(it)))
	println(numbers().any(inspect(it)))
	println([2, 1, 3].all(inspect(it)))
	args := ['-o', 'program', '-autofree']
	println(args.any(it in ['-ownership', '--ownership', '-autofree']))
	println(!args.any(it == 'none'))
	println(args.all(it.len > 1 && it != ''))
	println([1, 2].any(it == 2 && [3, 4].all(it > 1) && it == 2))
	println('aZ'.bytes().all(it > 64))
	println([1, 2, 3].any(true))
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output == 'false\ntrue\nnumbers\n1\n2\n3\ntrue\n2\n1\n3\nfalse\ntrue\ntrue\ntrue\ntrue\ntrue\ntrue\n'
		for invalid in ['[1].any()', '[1].all(it)', '[1].any(true, false)',
			'[1].any(it == 1) && it == 1'] {
			os.write_file(input, 'fn main() { println(${invalid}) }')!
			build(input, program) or { continue }
			assert false, 'accepted ${invalid}'
		}
		os.mkdir(os.join_path(dir, 'os'))!
		os.write_file(os.join_path(dir, 'os', 'os.v'), 'module os\npub fn abs_path(path string) string { return path }')!
		check := launcher_function('v.v', 'ownership_bootstrap_can_use_current_compiler')!
		os.write_file(input, "module main
import os
${check}
fn ownership_compiler_bootstrap_input(args []string, root string) bool { return root == '/v' }
fn main() {
	println(ownership_bootstrap_can_use_current_compiler(['-autofree'], '/v'))
	println(ownership_bootstrap_can_use_current_compiler(['-o', 'tool'], '/v'))
	candidates := ['one', 'two']
	defaults := ['two', 'three']
	for candidate in defaults {
		if !candidates.any(os.abs_path(it) == os.abs_path(candidate)) {
			println(candidate)
		}
	}
}
")!
		build(input, program)!
		cache := os.exec([program])
		assert cache.exit_code == 0, cache.output
		assert cache.output == 'false\ntrue\nthree\n'
	}
}

fn test_metal_array_filter() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_filter_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'filter')
		os.write_file(input, r"module main

fn keep(n int) bool {
	println(n)
	return n > 1
}

fn numbers() []int {
	println('numbers')
	return [2, 1, 3, 2]
}

fn main() {
	empty := []int{}
	println(empty.filter(keep(it)).len)
	values := numbers().filter(keep(it))
	println(values.len)
	for n in values {
		println(n)
	}
	println(values.filter(it > 3).len)
	println(values.filter(it == 2).filter(it > 1).len)
	println(values.filter(it > 1 && [1, 2].any(it == 1) && it == 3)[0])
	println(['a', 'b', 'a'].filter(it == 'a').join('|'))
	println('aZ'.bytes().filter(it > 90).hex())
	fixed := [i32(-7), 0, 4]!
	mut picked := fixed.filter(it != 0)
	picked << i32(9)
	println(picked[0])
	println(picked[1])
	println(picked[2])
	source := [10, 20]
	mut copied := source.filter(it > 0)
	copied[0] = 1
	println(source[0])
	println(copied[0])
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output == '0\nnumbers\n2\n1\n3\n2\n3\n2\n3\n2\n0\n2\n3\na|a\n61\n-7\n4\n9\n10\n1\n'
		for invalid in ['[1].filter().len', '[1].filter(it).len', '[1].filter(true, false).len',
			'[1].filter(it == 1).len + it'] {
			os.write_file(input, 'fn main() { println(${invalid}) }')!
			build(input, program) or { continue }
			assert false, 'accepted ${invalid}'
		}

		// Observe the actual stamp inputs before hashing.
		os.mkdir(os.join_path(dir, 'os'))!
		os.mkdir(os.join_path(dir, 'sha256'))!
		os.write_file(os.join_path(dir, 'os', 'os.v'), "module os
pub fn ls(path string) ![]string {
	if path == 'absent' { return error('missing') }
	return ['z.vsh', 'other', 'm.vv', 'a.v', 'dir', 'a.v.tmp']
}
pub fn join_path(a string, b string) string { return a + '/' + b }
pub fn is_dir(path string) bool { return path == 'src/other' || path == 'src/dir' }
")!
		os.write_file(os.join_path(dir, 'sha256', 'sha256.v'), 'module sha256\npub fn hexhash(s string) string { return s }')!
		stamps := launcher_function('toolcache.v', 'dir_stamp')! +
			launcher_function('toolcache.v', 'module_root_stamp')!
		os.write_file(input, "module main
import os
import sha256
${stamps}
fn main() {
	println(dir_stamp('src'))
	println(module_root_stamp('src'))
	println(dir_stamp('absent'))
	println(module_root_stamp('absent'))
}
")!
		build(input, program)!
		cache := os.exec([program])
		assert cache.exit_code == 0, cache.output
		assert cache.output == 'a.v\nm.vv\nz.vsh\ndir\nother\nmissing\nmissing\n'
	}
}

fn test_metal_leading_array_spread() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_array_spread_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'spread')
		os.write_file(input, r"module main

fn args() []string {
	println('args')
	return ['v', 'run']
}

fn flag(s string) string {
	println(s)
	return s
}

fn main() {
	build_args := args()
	cached_args := [...build_args, '-d', 'v_cached_tool']
	println(cached_args.join(' '))
	println(build_args.len)
	mut copied := [...build_args]
	copied[0] = 'other'
	println(build_args[0])
	println(copied[0])
	println([...args(), flag('one'), flag('two')].join(','))
	empty := []string{}
	println([...empty, 'first'].join('!'))
	filtered := [...cached_args.filter(it.len > 1), 'last']
	println(filtered.join('|'))
	numbers := [i32(-1), 2]!
	mut more := [...numbers, i32(3)]
	more << i32(4)
	for n in more {
		println(n)
	}
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output == 'args\nv run -d v_cached_tool\n2\nv\nother\nargs\none\ntwo\n' +
			'v,run,one,two\nfirst\nrun|-d|v_cached_tool|last\n-1\n2\n3\n4\n'
		for invalid in ['[...1]', "[...items, 'wrong']", '[...items, false]'] {
			os.write_file(input, 'fn main() { items := [1, 2] println(${invalid}.len) }')!
			build(input, program) or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_string_ends_with() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_ends_with_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'suffix')
		os.write_file(input, r"module main

fn show(text string, suffix string) {
	println(text.ends_with(suffix))
}

fn main() {
	show('', '')
	show('abc', '')
	show('', 'abc')
	show('ab', 'cab')
	show('ab', 'ab')
	show('a猫', '猫')
	show('file.v.tmp', '.v')
	show('test.v', 'T.v')
	println(('abc' + 'de').ends_with('d' + 'e'))
	println(['a.v', 'b.v'].all(it.ends_with('.v')))
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output == 'true\ntrue\nfalse\nfalse\ntrue\ntrue\nfalse\nfalse\ntrue\ntrue\n'
		for invalid in ["'a'.ends_with()", "'a'.ends_with(2)", "'a'.ends_with('a', 'b')",
			"['a'].ends_with('a')"] {
			os.write_file(input, 'fn main() { println(${invalid}) }')!
			build(input, program) or { continue }
			assert false, 'accepted ${invalid}'
		}
		os.mkdir(os.join_path(dir, 'os'))!
		os.write_file(os.join_path(dir, 'os', 'os.v'), "module os
pub fn ls(path string) ![]string {
	if path == 'src/lib' { return ['item.v', 'item_test.v'] }
	return ['.git', 'lib', 'tests', 'testdata', 'main.v', 'main_test.v', 'a']
}
pub fn is_dir(path string) bool { return path == 'src/lib' }
pub fn join_path(a string, b string) string { return a + '/' + b }
")!
		collect := launcher_function('toolcache.v', 'collect_tool_key_sources')!
		os.write_file(input, "module main
import os
${collect}
fn main() {
	mut files := []string{}
	collect_tool_key_sources('src', mut files)
	println(files.join('|'))
}
")!
		build(input, program)!
		files := os.exec([program])
		assert files.exit_code == 0, files.output
		assert files.output == 'src/lib/item.v|src/main.v|src/a\n'
	}
}

fn test_metal_split_into_lines_and_substrings() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_lines_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'lines')
		os.write_file(input, r"module main

fn show(s string) {
	lines := s.split_into_lines()
	println(lines.len)
	println(lines.join('|'))
}

fn main() {
	show('')
	show('abc')
	show('\r\n')
	show('\n\n')
	show('\r\r\n\n')
	show('abc\nxyz\r\ndef\r')
	show('a\r\nb\r\n\r\nc')
	show('\n猫\r🙂\n\nlast')
	text := 'one\ntwo'
	println((text + '\rthree').split_into_lines()[2])
	println(text.len)
}
")!
		build(input, program)!
		lines := os.exec([program])
		assert lines.exit_code == 0, lines.output
		assert lines.output == '0\n\n1\nabc\n1\n\n2\n|\n3\n||\n3\nabc|xyz|def\n4\na|b||c\n5\n|猫|🙂||last\nthree\n7\n'

		os.write_file(input, r"module main

fn offset(s string) ?int {
	idx := s.index('::')?
	return idx
}

fn find(s string, part string) {
	println(s.contains(part))
	println(s.index(part) or { -1 })
	println(s.all_before(part))
	println(s.all_after_first(part))
	println(s.all_before_last(part))
	println(s.all_after_last(part))
}

fn main() {
	find('ababa', 'aba')
	find('abc', 'abcd')
	find('猫one猫two', '猫')
	find('aaaab', 'aaab')
	find('xyz', '')
	find('', '')
	println('a'.all_before('ab'))
	println('ab::cd::ef'.all_after('::'))
	println(offset('::x') or { -1 })
	println(offset('x') or { -1 })
	maybe := 'abc'.index('a')
	println(maybe or { -1 })
	missing := 'abc'.index('z')
	println(missing or { -1 })
}
")!
		build(input, program)!
		search := os.exec([program])
		assert search.exit_code == 0, search.output
		assert search.output == 'true\n0\n\nba\nab\n\nfalse\n-1\nabc\nabc\nabc\nabc\n' +
			'true\n0\n\none猫two\n猫one\ntwo\ntrue\n1\na\n\na\n\n' +
			'true\n0\nxyz\nxyz\nxyz\nxyz\ntrue\n0\n\n\n\n\n' +
			'a\ncd::ef\n0\n-1\n0\n-1\n'

		for invalid in ["'a'.split_into_lines(1).len", "'a'.contains(1)", "'a'.index(2) or { 0 }",
			"'a'.all_after_last()", "'a'.all_before_last('a', 'b')", "'a'.is_digit()"] {
			os.write_file(input, 'fn main() { println(${invalid}) }')!
			build(input, program) or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_tool_cache_diagnostics() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_diagnostics_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'diagnostics')
		cache := os.read_file(os.join_path(@VMODROOT, 'cmd', 'v', 'toolcache.v'))!
		start := cache.index('const c_stage_failure_markers =') or { return error('missing markers') }
		end := cache.index('// build_failure_is_source_dependent ') or { return error('missing classifier') }
		source := cache[start..end] + source_block(cache, 'fn build_failure_is_source_dependent(')! +
			source_block(cache, 'fn line_is_v_diagnostic(')! + source_block(cache, 'fn is_all_digits(')!
		os.write_file(input, 'module main\n' + source + r"fn main() {
	println(build_failure_is_source_dependent('banner\r\nv.v:10:2: error: oops\n'))
	println(build_failure_is_source_dependent('a.v:5:0: builder error: bad\r'))
	println(build_failure_is_source_dependent('C compilation failed:\nv.v:2:3: error: bad'))
	println(build_failure_is_source_dependent('output\rv.v:42:6: error: bad'))
	println(line_is_v_diagnostic('v.v:1:a: error: bad'))
	println(line_is_v_diagnostic('v.v::2: error: bad'))
	println(line_is_v_diagnostic('v.v:1: error: bad'))
	println(line_is_v_diagnostic(': error: bad'))
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output == 'true\ntrue\nfalse\ntrue\nfalse\nfalse\nfalse\nfalse\n'
	}
}

fn test_metal_string_integer_conversions() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_integers_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'integers')
		os.write_file(input, r"module main

fn show(s string) {
	println(s.i64())
	println(s.u64())
	println(s.i8())
	println(s.u8())
}

fn main() {
	for s in ['', '007', '-42', '+42', '+-5', '12abc', '128', '-129', '9223372036854775808',
		'-9223372036854775809', '18446744073709551616', '1_000', '1__0', '1_', '_1', '0x',
		'0xfF', '-0x80', '0x_1', '0b101', '0o17', '08', '0xg', '1:'] {
		show(s)
	}
	println('-32769'.i16())
	println('65536'.u16())
	println('2147483648'.i32())
	println('4294967296'.u32())
	println('12'.int() * 3 + '-4'.int())
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space().split_into_lines().join(' ') == '0 0 0 0 7 7 7 7 -42 0 -42 0 42 0 42 0 0 0 0 0 12 12 12 12 128 128 127 128 -129 0 ' +
			'-128 0 9223372036854775807 9223372036854775808 127 255 -9223372036854775808 0 ' +
			'-128 0 9223372036854775807 18446744073709551615 127 255 1000 1000 127 255 0 0 0 ' +
			'0 0 0 0 0 0 0 0 0 0 0 0 0 255 255 127 255 -128 0 -128 0 1 1 1 1 5 5 5 5 15 15 15 ' +
			'15 8 8 8 8 0 0 0 0 1 1 1 1 -32768 65535 2147483647 4294967295 32'
		for invalid in ["'1'.i64(2)", "'1'.uint()", "'1'.isize()", '1.i64()'] {
			os.write_file(input, 'fn main() { println(${invalid}) }')!
			build(input, program) or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_multiple_value_lists() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_values_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'values')
		os.write_file(input, r"module main

enum Kind {
	pointer
	option
	variadic
}

struct Item {
	name string
	n    int
}

fn pair(a int) (int, string) {
	return a + 1, 'p${a}'
}

fn try_pair(ok bool) !(int, int) {
	if !ok {
		return error('no pair')
	}
	return 5, 6
}

fn side(mut log []string, s string) string {
	log << s
	return s + '!'
}

fn classify(c u8) int {
	mut n, mut kind := 0, Kind.variadic
	if c == `&` {
		n, kind = 1, .pointer
	} else if c == `?` {
		n, kind = 2, .option
	}
	return match kind {
		.pointer { n * 10 }
		.option { n * 100 }
		.variadic { -1 }
	}
}

fn bound(items []int, v int) int {
	mut lo, mut hi := 0, items.len
	for lo < hi {
		mid := (lo + hi) / 2
		if items[mid] < v {
			lo = mid + 1
		} else {
			hi = mid
		}
	}
	return lo
}

fn early(ok bool) int {
	a, b := 1, try_pair_sum(ok) or { return -7 }
	return a + b
}

fn try_pair_sum(ok bool) !int {
	a, b := try_pair(ok)!
	return a + b
}

fn main() {
	fields := 'f|path/x.v|one|two'.split('|')
	kind, path, recorded := fields[0], fields[1], fields[2..].join('|')
	println(kind)
	println(path)
	println(recorded)
	mut a, mut b, mut c := 1, 2, 3
	a, b, c = c, a, b
	println(a)
	println(b)
	println(c)
	a, b = b, a + b
	println(a)
	println(b)
	mut s, mut t := 'left', 'right'
	s, t = t, s
	println(s + t)
	mut x, mut y := [1, 2], [3]
	x, y = y.clone(), x.clone()
	x[0] = 9
	y << 4
	println(x[0])
	println(x.len)
	println(y.len)
	println(y[0])
	mut log := []string{}
	p, q, r := side(mut log, 'a'), side(mut log, 'b'), side(mut log, 'c')
	println(p + q + r + log.join(''))
	n, label := pair(4)
	println(n)
	println(label)
	mut m, mut text := pair(7)
	m, text = pair(m)
	println(m)
	println(text)
	_, only := pair(1)
	println(only)
	_, last := 1, 'z'
	first, _ := pair(20)
	_, _ := 1, 2
	println(last)
	println(first)
	_, text = pair(30)
	println(text)
	m, _ = pair(40)
	println(m)
	flag, v := if m > 3 { 'big' } else { 'small' }, u8(200)
	println(flag)
	println(v + 100)
	i, item := Item{'it', 3}, 2
	println(i.name)
	println(i.n + item)
	println(classify(`&`))
	println(classify(`?`))
	println(classify(`x`))
	println(bound([1, 3, 5, 7], 5))
	println(bound([1, 3, 5, 7], 8))
	println(early(true))
	println(early(false))
	mut w, mut z := i32(-1), i64(1) << 40
	w, z = i32(7), z + 1
	println(w)
	println(z)
	chosen := if m == 41 {
		lo, hi := 3, 4
		lo * hi
	} else {
		0
	}
	println(chosen)
	has, count := fields.any(it == 'one'), fields.filter(it.len == 3).len
	println(has)
	println(count)
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space().split_into_lines().join(' ') == 'f path/x.v one|two 3 1 2 1 4 rightleft 9 1 3 1 a!b!c!abc 5 p4 9 p8 p1 z 21 p30 ' +
			'41 big 44 it 5 10 200 -1 2 4 12 -7 7 1099511627777 12 true 2'
		for invalid in ['a, b := 1', 'a, b := 1, 2, 3', 'a, b, c := 1, 2', 'a, a := 1, 2',
			'a, b := pair(), 3', 'a, b := 1, none', 'a, b := 1, 2 a, b = b, a',
			'mut a, b := 1, 2 a, b = b, a', "mut a, mut b := 1, 2 a, b = 'x', 1",
			'mut a, mut b := 1, 2 a, a = b, a', 'mut a := 1 a, b = 1, 2', 'a := 1 a, b := 2, 3',
			'mut a, mut b := 1, 2 mut a, b = 3, 4', "mut a, mut b := 1, 'x' a, b = pair()"] {
			os.write_file(input, 'fn pair() (int, int) { return 1, 2 } fn main() { ${invalid} }')!
			build(input, program) or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_loop_exits_in_fallbacks() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_exits_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'exits')
		os.write_file(input, r"module main

struct Item {
	name string
	n    int
}

fn positive(n int) ?int {
	if n <= 0 {
		return none
	}
	return n
}

fn checked(n int) !int {
	if n % 3 == 0 {
		return error('bad ${n}')
	}
	return n
}

fn save(n int) ! {
	if n == 2 {
		return error('full')
	}
}

fn items(n int) ?[]int {
	if n == 2 {
		return none
	}
	return [n, n + 1]
}

fn names(details string) []string {
	marker := 'import @'
	mut found := map[string]bool{}
	mut rest := details
	for {
		index := rest.index(marker) or { break }
		rest = rest[index + marker.len..]
		end := rest.index('@') or { break }
		name := rest[..end].trim_space()
		rest = rest[end + 1..]
		if name.len > 0 {
			found[name] = true
		}
	}
	mut result := found.keys()
	result.sort()
	return result
}

fn add(a int, b int, c int) int {
	return a * 100 + b * 10 + c
}

fn total(values []int) int {
	mut sum := 0
	for v in values {
		sum += positive(v) or { continue }
	}
	return sum
}

fn first_bad(values []int) string {
	mut message := 'none'
	for i, v in values {
		checked(v) or {
			println(err.msg())
			break
		}
		message = 'passed'
		if i > 9 {
			return 'long'
		}
	}
	return message
}

fn nested() int {
	mut count := 0
	for i in 0 .. 5 {
		for j := 0; j < 5; j++ {
			count += add(i, j, checked(i + j) or { continue }) * 2 + add(1, positive(3 - j) or { break },
				2)
		}
		for v in items(i) or { continue } {
			count += v
		}
		count += 1000
	}
	return count
}

fn search(values []int, wanted int) int {
	mut i := 0
	for {
		if values[i] == wanted {
			return i
		}
		i++
	}
}

fn collatz(start int) int {
	mut n, mut steps := start, 0
	for {
		if n == 1 {
			break
		}
		steps++
		if n % 2 == 0 {
			n = n / 2
			continue
		}
		n = 3 * n + 1
	}
	return steps
}

fn choose(kind string) string {
	match kind {
		'loop' {
			for {
				return 'looped'
			}
		}
		else {
			return 'other'
		}
	}
}

fn main() {
	println(search([4, 5, 6], 6))
	println(collatz(27))
	println(choose('loop') + choose('x'))
	mut rounds := 0
	for {
		for {
			rounds++
			if rounds % 4 == 0 {
				break
			}
		}
		positive(12 - rounds) or { break }
	}
	println(rounds)
	println(names('import @b@ x import @a@ import @ @ import @b@ import @c').join(','))
	println(names('nothing').len)
	println(total([1, -2, 3, 0, 5]))
	println(first_bad([1, 2, 3, 4]))
	println(first_bad([1, 2]))
	println(nested())
	mut n := 0
	mut log := []string{}
	for n < 6 {
		n++
		save(n) or { continue }
		log << 'saved'
		label := if n > 4 { 'big' } else { 'small' }
		n += ['x', 'yy', 'zzz'][n] or { break }.len
		log << label
	}
	println(n)
	println(log.join(' '))
	mut lookup := map[string]int{}
	lookup['a'] = 1
	lookup['c'] = 3
	mut sum := 0
	for key in ['a', 'b', 'c', 'd'] {
		sum = sum * 10 + lookup[key] or { continue }
	}
	println(sum)
	mut kept := 0
	for v in [1, 2, 3, 4] {
		a, b := v, checked(v) or { continue }
		if v > 0 {
			kept += positive(b - 1) or {
				println('skip')
				continue
			}
		}
		kept += a
	}
	println(kept)
	for v in 0 .. 4 {
		item := Item{'x${v}', checked(v + 1) or { break }}
		println(item.name)
		kind := if v == 0 { 'zero' } else { 'more' }
		match kind {
			'zero' { println(checked(0) or { continue }) }
			else { println(checked(v) or { break }) }
		}
		println('end')
	}
	for ch in 'a1b' {
		d := positive(int(ch) - 96) or { continue }
		println(d)
	}
	mut depth := 0
	for depth < 200000 {
		depth++
		add(1, 2, positive(0) or { continue })
	}
	println(depth)
}
".replace('@', '"'))!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space().split_into_lines().join('|') == '2|111|loopedother|12|a,b|0|9|bad 3|passed|passed|9500|4|saved small saved|13|ski' +
			'p|10|x0|x1|1|end|1|2|200000'
		for invalid in ['f(1) or { break }', 'f(1) or { continue }', 'for f(1) or { break } > 0 { }',
			'for i := 0; i < f(1) or { break }; i++ { }',
			'for { a := [1].filter(f(it) or { break } > 0) }', 'for { f(1) or { break 2 } }',
			'for v in [f(1) or { break }] { println(v) }'] {
			os.write_file(input, 'fn f(n int) ?int { return n } fn main() { ${invalid} }')!
			build(input, program) or { continue }
			assert false, 'accepted ${invalid}'
		}
		os.write_file(input, 'fn f() int { for { break } } fn main() { println(f()) }')!
		build(input, program) or { return }
		assert false, 'accepted a missing return after break'
	}
}

fn test_metal_string_replace() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_replace_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'replace.v')
		os.write_file(input, "module main
struct Entry { name string }
fn pick(s string) string {
	println(s)
	return s
}
fn main() {
	for s in ['', 'aaaaa', 'xababx', 'é猫é', 'none'] {
		for from in ['', 'a', 'aa', 'ab', '猫', 'longer needle'] {
			for to in ['', 'b', '猫猫'] {
				println(s.replace(from, to))
			}
		}
	}
	e := Entry{ name: 'one.two' }
	println(e.name.replace('.', '::').replace('two', e.name) + '!')
	println(pick('a-b').replace(pick('-'), pick('+')))
	println('a,b'.replace(',', 'x'.replace('x', '<,>')) + e.name)
	mut text := 'x'
	for _ in 0 .. 12 { text = text.replace('x', 'xyx') }
	println(text.len)
}
")!
		program := os.join_path(dir, 'replace')
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		mut expected := []string{}
		for s in ['', 'aaaaa', 'xababx', 'é猫é', 'none'] {
			for from in ['', 'a', 'aa', 'ab', '猫', 'longer needle'] {
				for to in ['', 'b', '猫猫'] {
					expected << s.replace(from, to)
				}
			}
		}
		expected << ['one::one.two!', 'a-b', '-', '+', 'a+b', 'a<,>bone.two', '8191']
		assert run.output == expected.join('\n') + '\n'
	}
}

fn test_metal_string_clone() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_clone_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'clone.v')
		program := os.join_path(dir, 'clone')
		os.write_file(input, "module main
struct Entry {
mut:
	name string
}
fn target(source string) ?string {
	mut end := 1
	for end < source.len && source[end] != source[0] { end++ }
	if end >= source.len { return none }
	value := source[1..end].clone()
	if value == '' { return none }
	return value
}
fn pick(s string) string {
	println(s)
	return s.clone()
}
fn main() {
	for s in ['', 'a', 'é猫', 'sixteen bytes!!!', 'x\\ty'] {
		copied := s.clone()
		println('[' + copied + ']')
		println(copied == s)
		println(copied.len)
	}
	mut e := Entry{ name: 'one'.clone() }
	saved := e.name.clone()
	e.name = e.name + ' two'
	println(saved + '|' + e.name)
	println(pick('once').clone().clone().replace('o', 'O').clone() + '!')
	mut names := []string{}
	for name in ['b', 'a'] { names << name.clone() }
	println(names.join(',').clone())
	println(target('@abc@ rest') or { 'none' })
	println(target('@@') or { 'none' })
	println(target('@open') or { 'none' })
	println(if names.len == 2 { names[0].clone() } else { '' })
}
".replace('@', '"'))!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output == '[]\ntrue\n0\n[a]\ntrue\n1\n[é猫]\ntrue\n5\n[sixteen bytes!!!]\ntrue\n16\n' +
			'[x\ty]\ntrue\n3\none|one two\nonce\nOnce!\nb,a\nabc\nnone\nnone\nb\n'
		for invalid in ["'a'.clone(1)", '5.clone()', "'a'.clone"] {
			os.write_file(input, 'fn main() { a := ${invalid} println(a) }')!
			build(input, program) or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_array_first_last() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_last_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'last.v')
		program := os.join_path(dir, 'last')
		os.write_file(input, "module main

struct Point {
mut:
	x    int
	name string
}

enum Color {
	red
	green
}

struct Path {
	parts []string
	point Point
}

fn make(n int) []int {
	println('make')
	mut a := []int{}
	for i in 0 .. n {
		a << i * 10
	}
	return a
}

fn ends(words []string) string {
	return words.first() + '..' + words.last()
}

fn main() {
	println(make(1).last())
	println(make(5).last())
	println(make(5).first())
	println(make(3).last() + make(4).last() * 2)
	words := 'one,two,three'.split(',')
	println(ends(words))
	println(words.last().len)
	println(words[..2].last().replace('w', 'W') + '!')
	println(words.last() == 'three' && words.first() != 'three')
	fixed := [4, 5, 6]!
	println(fixed.first() + fixed.last())
	narrow := [i32(-7), 8, -9]!
	println(narrow.first())
	println(narrow.last())
	bytes := [u8(1), 255]
	println(bytes.last())
	floats := [1.5, 2.5]
	println(floats.last() > floats.first())
	rows := [[1, 2], [3, 4, 5]]
	println(rows.last().last())
	println(rows.last().len)
	println(rows.first().last())
	colors := [Color.red, .green]
	println(colors.last() == .green)
	mut points := [Point{1, 'a'}, Point{2, 'b'}]
	println(points.last().name)
	println(points.last().x + points.first().x)
	mut copied := points.last()
	copied.x = 50
	copied.name = 'changed'
	println(points.last().x)
	println(points[1].name + copied.name)
	p := Path{
		parts: words
	}
	println(p.parts.last())
	if p.parts.len == 0 || !p.parts.last().starts_with('x') {
		println('guarded')
	}
	mut stack := []int{}
	for i in 0 .. 3 {
		stack << i
		if stack.last() == 1 {
			stack << 100
		}
	}
	println(stack.len)
	println(stack[stack.last()])
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space().split_into_lines().join('|') == 'make|0|make|40|make|0|make|make|80|one..three|5|tWo!|true|10' +
			'|-7|-9|255|true|5|3|2|true|b|3|2|bchanged|three|guarded|4|100'
		for method in ['first', 'last'] {
			os.write_file(input, "fn main() { a := []int{} eprintln('before') println(a.${method}()) }")!
			build(input, program)!
			empty := os.exec([program])
			assert empty.exit_code != 0
			assert empty.output.trim_space() == 'before'
			for invalid in ['[1].${method}(1)', '5.${method}()', "'a'.${method}()", '[1].${method}',
				'&[1].${method}()', 'map[string]int{}.${method}()'] {
				os.write_file(input, 'fn main() { a := ${invalid} println(a) }')!
				build(input, program) or { continue }
				assert false, 'accepted ${invalid}'
			}
		}
	}
}

fn test_metal_empty_array_context() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_empty_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'empty.v')
		program := os.join_path(dir, 'empty')
		os.write_file(input, "module main

struct Point {
	x int
}

struct Manifest {
	name    string
	unknown map[string][]string
	points  []Point
}

fn show(label string, items []string) {
	println(label + ':' + items.join('|'))
}

fn total(items []int, extra []int, scale int) int {
	mut sum := extra.len
	for item in items {
		sum += item * scale
	}
	return sum
}

fn read(ok bool) ![]string {
	if !ok {
		return error('missing')
	}
	return ['x', 'y']
}

fn find(n int) ?[]int {
	if n < 0 {
		return none
	}
	return [n, n + 1]
}

fn pick(flag bool, items []string) []string {
	return if flag { items } else { [] }
}

fn (m Manifest) values(key string, other []string) int {
	values := m.unknown[key] or { [] }
	return values.len + other.len
}

fn main() {
	mut unknown := map[string][]string{}
	unknown['subdirs'] = ['a', 'b']
	unknown['none'] = []string{}
	m := Manifest{
		name:    'pkg'
		unknown: unknown
		points:  []
	}
	println(m.points.len)
	for key in ['subdirs', 'none', 'absent'] {
		for dir in m.unknown[key] or { [] } {
			println(key + '/' + dir)
		}
		println(m.values(key, []))
	}
	for ok in [true, false] {
		show('read', read(ok) or { [] })
	}
	for ok in [true, false] {
		mut names := read(ok) or {
			println(err.msg())
			[]
		}
		names << 'end'
		show('names', names)
	}
	a := find(-1) or { [] }
	b := find(4) or { [] }
	println(a.len)
	println(b.len)
	println(total([], [], 1))
	println(total([1, 2], [], 3))
	println(total([], [7, 8, 9], 3))
	show('arg', [])
	show('pick', pick(true, ['p']))
	show('pick', pick(false, ['p']))
	n := 2
	show('arm', if n > 1 { [] } else { ['q'] })
	p := Manifest{'q', map[string][]string{}, []}
	println(p.points.len)
	println(p.name)
	mut left := m.unknown['absent'] or { [] }
	mut right := m.unknown['absent'] or { [] }
	left << 'only left'
	println(left.len)
	println(right.len)
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space().split_into_lines().join('~') == '0~subdirs/a~subdirs/b~2~0~0~read:x|y~read:~names:x|y|end~missing~names' +
			':end~0~2~0~9~3~arg:~pick:p~pick:~arm:~0~q~1~0'
		defs := 'struct Box { n int } fn one(n int) {} fn fixed(a [2]int) {} fn many(s ...string) {} fn changed(mut a []int) {} '
		for invalid in ['a := []', 'println([])', 'one([])', 'fixed([])', 'many([])', 'changed([])',
			'a := Box{[]}', 'a := Box{n: []}', "m := map[string]int{} a := m['x'] or { [] }",
			"m := map[string][2]int{} a := m['x'] or { [] }", 'a := if 1 > 0 { [] } else { 2 }'] {
			os.write_file(input, defs + 'fn main() { ${invalid} }')!
			build(input, program) or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_compound_assignment() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_append_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'append.v')
		program := os.join_path(dir, 'append')
		os.write_file(input, "module main

struct Inner {
	n int
}

struct Entry {
mut:
	name  string
	count int
	small u8
	low   i16
	wide  u32
	half  i32
	big   u64
	inner Inner
}

fn (mut e Entry) add(s string, n int) {
	e.name += s
	e.count += n
	e.small++
}

fn extend(start string, times int) string {
	mut text := start
	for _ in 0 .. times {
		text += text
	}
	return text
}

fn part(n int) string {
	println(n)
	return if n % 2 == 0 { '<even>' } else { '<odd>' }
}

fn grow(mut e Entry) {
	e.name += '!'
	e.count--
}

fn main() {
	mut s := ''
	s += ''
	println('[' + s + ']')
	s += 'a'
	s += 'é猫'
	before := s
	s += s
	println(s)
	println(before)
	println(s.len)
	for i in 0 .. 4 {
		s += part(i)
	}
	println(s)
	s += if s.len > 3 { 'long' } else { 'short' }
	s += 'x' + 'y'
	println(s)
	t := extend('ab', 5)
	println(t.len)
	println(t)
	mut e := Entry{
		name:  'one'
		count: 5
	}
	saved := e
	e.name += ' two'
	e.name += e.name
	e.count += 7
	e.count -= 20
	println(e.name)
	println(e.count)
	println(saved.name)
	println(saved.count)
	e.add('/added', 100)
	e.add('/again', -3)
	grow(mut e)
	println(e.name)
	println(e.count)
	println(e.small)
	e.small += 253
	println(e.small)
	e.small += 2
	println(e.small)
	e.small--
	println(e.small)
	e.low -= 32767
	e.low--
	println(e.low)
	e.low--
	println(e.low)
	e.wide--
	println(e.wide)
	e.wide += 2
	println(e.wide)
	e.half -= 2147483647
	println(e.half)
	e.big--
	println(e.big)
	e.big++
	println(e.big)
	mut big := ''
	for i in 0 .. 3000 {
		if i % 3 == 0 {
			big += 'abc'
		} else {
			big += '-'
		}
	}
	println(big.len)
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space().split_into_lines().join('~') == '[]~aé猫aé猫~aé猫~12~0~1~2~3~aé猫aé猫<even><odd><even><odd>~aé猫aé猫<even><odd><even><od' +
			'd>longxy~64~abababababababababababababababababababababababababababababababab~one' +
			' twoone two~-8~one~5~one twoone two/added/again!~88~2~255~1~0~-32768~32767~42949' +
			'67295~1~-2147483647~18446744073709551615~0~5000'
		defs := 'struct Inner { n int } struct E { mut: name string n int inner Inner names []string on bool } '
		for invalid in ["s -= 'x'", 's++', 's += 1', "fixed += 'x'", "n += 'x'", 'e.name += 1',
			"e.name -= 'x'", 'e.name++', "e.n += 'x'", 'e.inner += 1', "e.names += 'x'", 'e.on++',
			"frozen.name += 'x'", 'frozen.n++', 'e.missing += 1'] {
			os.write_file(input, defs + "fn main() { mut s := 'a' fixed := 'b' mut n := 1 mut e := E{} frozen := E{} ${invalid} println(s + fixed + e.name + frozen.name) println(n) }")!
			build(input, program) or { continue }
			assert false, 'accepted ${invalid}'
		}
		os.write_file(input, defs + "fn main() { mut s := 'a' mut e := E{} s += 'b' e.name += s e.n++ println(e.name) println(e.n) }")!
		build(input, program)!
		valid := os.exec([program])
		assert valid.exit_code == 0 && valid.output.trim_space().split_into_lines() == [
			'ab',
			'1',
		], valid.output
	}
}

fn test_metal_byte_tests() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_chars_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'chars.v')
		program := os.join_path(dir, 'chars')
		os.write_file(input, "module main

fn bits(a bool, b bool, c bool, d bool) string {
	mut s := ''
	for v in [a, b, c, d] {
		s += if v { '1' } else { '0' }
	}
	return s
}

fn is_hash(text string) bool {
	if text.len < 8 {
		return false
	}
	for character in text[..8] {
		if !character.is_hex_digit() {
			return false
		}
	}
	return true
}

fn words(text string) int {
	mut count := 0
	mut inside := false
	for i := 0; i < text.len; i++ {
		if text[i].is_space() {
			inside = false
		} else if !inside {
			inside = true
			count++
		}
	}
	return count
}

fn main() {
	for i in 0 .. 256 {
		c := u8(i)
		println(bits(c.is_space(), c.is_digit(), c.is_hex_digit(), c.is_oct_digit()) +
			bits(c.is_bin_digit(), c.is_letter(), c.is_alnum(), c.is_capital()))
	}
	println(is_hash('0123abCD-rest'))
	println(is_hash('0123abCG'))
	println(is_hash('0123'))
	println(words(' one two\\t\\nthree '))
	name := 'x_1'
	println(name[0].is_letter() && (name[1].is_alnum() || name[1] == `_`) && !name[2].is_letter())
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		lines := run.output.trim_space().split_into_lines()
		assert lines.len == 261
		for i in 0 .. 256 {
			c := u8(i)
			tests := [c.is_space(), c.is_digit(), c.is_hex_digit(), c.is_oct_digit(), c.is_bin_digit(),
				c.is_letter(), c.is_alnum(), c.is_capital()]
			assert lines[i] == tests.map(if it { '1' } else { '0' }).join(''), 'byte ${i}'
		}
		assert lines[256..] == ['true', 'false', 'false', '3', 'true']
		for invalid in ["'a'.is_letter()", "'a'[0].is_letter(1)", '5.is_space()', "'a'[0].is_vowel()",
			"'a'[0].is_alnum"] {
			os.write_file(input, 'fn main() { println(${invalid}) }')!
			build(input, program) or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_defer() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_defer_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'defer.v')
		program := os.join_path(dir, 'defer')
		os.write_file(input, r"module main

struct Entry {
mut:
	n    int
	name string
}

fn log(s string) {
	println(s)
}

fn value(s string, n int) int {
	println(s)
	return n
}

fn fail(n int) !int {
	if n > 2 {
		return error('bad')
	}
	return n * 10
}

fn maybe(n int) ?int {
	if n < 0 {
		return none
	}
	return n + 1
}

fn exits(n int) int {
	defer {
		log('first')
	}
	if n == 0 {
		return value('early', 100)
	}
	defer {
		log('second')
	}
	if n == 1 {
		defer {
			log('inner')
		}
		log('body')
		return value('middle', 200)
	}
	log('end')
	return 300
}

fn propagate(n int) !int {
	mut steps := 1
	defer {
		log('cleanup ${steps}')
	}
	a := 5 + fail(n)!
	steps++
	defer {
		log('later')
	}
	b := fail(n + 1)! + a
	steps++
	return b
}

fn optional(n int) ?int {
	defer {
		log('optional')
	}
	v := maybe(n)? + 1
	if v == 3 {
		return none
	}
	return v
}

fn fallback(n int) int {
	defer {
		log('fallback')
	}
	v := 1 + fail(n) or {
		log(err.msg())
		return -1
	}
	return v
}

fn pair(n int) (int, string) {
	defer {
		log('pair')
		x := [1, 2, 3]
		log('len ${x.len}')
	}
	if n == 0 {
		return 7, 'zero'
	}
	return n, 'other'
}

fn nothing(quiet bool) {
	defer {
		log('nothing')
	}
	if quiet {
		return
	}
	log('loud')
}

fn loops() {
	defer {
		log('loops done')
	}
	for i in 0 .. 5 {
		defer {
			log('outer ${i}')
		}
		if i == 1 {
			continue
		}
		for name in ['a', 'b', 'c'] {
			defer {
				log('one ${name}')
			}
			if name == 'b' {
				defer {
					log('two ${name}')
				}
				break
			}
			log('step ${name}')
		}
		v := fail(i) or { break }
		w := maybe(v - 10) or { continue }
		log('w ${w}')
	}
}

fn endless() int {
	mut n := 0
	for {
		defer {
			n++
			log('turn ${n}')
		}
		if n == 2 {
			return n
		}
	}
}

fn scopes(name string) string {
	$if macos {
		defer {
			log('comptime end')
		}
		log('comptime')
	}
	unsafe {
		defer {
			log('unsafe end')
		}
		log('unsafe')
	}
	match name {
		'x' {
			defer {
				log('arm end')
			}
			log('arm')
		}
		'y' {
			defer {
				log('arm return')
			}
			return 'from arm'
		}
		else {
			log('other')
		}
	}
	return 'tail'
}

fn busy(n int) int {
	mut total := 0
	defer {
		mut seen := 0
		for i in 0 .. 10 {
			if i == 7 {
				break
			}
			v := fail(i) or { continue }
			seen += v
		}
		for v in [1, 2] {
			if v == 2 {
				log('seen ${seen}')
			}
		}
		fail(9) or { log('handled') }
		fail(9) or {}
		total += seen
		log('total ${total}')
	}
	total = n
	return total
}

fn (mut e Entry) take() Entry {
	defer {
		e.n = 9
		e.name += '!'
	}
	return e
}

fn recurse(n int) int {
	defer {
		log('depth ${n}')
	}
	if n == 0 {
		return 0
	}
	return recurse(n - 1) + n
}

fn late(limit int) !(int, string) {
	for i in 0 .. 4 {
		for j in 0 .. 2 {
			defer {
				log('late ${i} ${j}')
			}
			if i * 2 + j == limit {
				return i, 'found'
			}
		}
		defer {
			log('row ${i}')
		}
		fail(i)!
	}
	return error('unreachable')
}

fn found(limit int) !string {
	defer {
		log('found')
	}
	n, s := late(limit)!
	return '${n} ${s}'
}

fn offset(text string) ?int {
	if text.len > 0 {
		defer {
			log('offset')
		}
		return text.index(':')? + 10
	}
	defer {
		log('empty')
	}
	return none
}

fn same[T](v T) T {
	defer {
		log('generic')
	}
	return v
}

fn main() {
	defer {
		log('main done')
	}
	for i in 0 .. 3 {
		println(exits(i))
	}
	for i in 1 .. 4 {
		println(propagate(i) or { -5 })
	}
	for i in -1 .. 3 {
		println(optional(i) or { -6 })
	}
	println(fallback(2))
	println(fallback(3))
	for i in 0 .. 2 {
		n, s := pair(i)
		println('${n} ${s}')
	}
	nothing(true)
	nothing(false)
	loops()
	println(endless())
	for name in ['x', 'y', 'z'] {
		println(scopes(name))
	}
	println(busy(4))
	mut e := Entry{3, 'e'}
	old := e.take()
	println(old.n)
	println(old.name)
	println(e.n)
	println(e.name)
	println(recurse(3))
	for limit in [3, 9] {
		println(found(limit) or { err.msg() })
	}
	println(offset('ab:c') or { -1 })
	println(offset('abc') or { -2 })
	println(offset('') or { -3 })
	println(same[int](5) + same[int](6))
	println(same[string]('text'))
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space().split_into_lines().join('~') == 'early~first~100~body~middle~inner~second~first~200~end~second~first~300~later~cl' +
			'eanup 3~35~later~cleanup 2~-5~cleanup 1~-5~optional~-6~optional~2~optional~-6~op' +
			'tional~4~fallback~21~bad~fallback~-1~pair~len 3~7 zero~pair~len 3~1 other~nothin' +
			'g~loud~nothing~step a~one a~two b~one b~outer 0~outer 1~step a~one a~two b~one b' +
			'~w 11~outer 2~step a~one a~two b~one b~outer 3~loops done~turn 1~turn 2~turn 3~2' +
			'~comptime~comptime end~unsafe~unsafe end~arm~arm end~tail~comptime~comptime end~' +
			'unsafe~unsafe end~arm return~from arm~comptime~comptime end~unsafe~unsafe end~ot' +
			'her~tail~seen 30~handled~total 34~4~3~e~9~e!~depth 0~depth 1~depth 2~depth 3~6~l' +
			'ate 0 0~late 0 1~row 0~late 1 0~late 1 1~found~1 found~late 0 0~late 0 1~row 0~l' +
			'ate 1 0~late 1 1~row 1~late 2 0~late 2 1~row 2~late 3 0~late 3 1~row 3~found~bad' +
			'~offset~12~offset~-2~empty~-3~generic~generic~11~generic~text~main done'
		// exit() ends the program without running deferred blocks.
		os.write_file(input, "fn main() { defer { println('deferred') } println('before') exit(3) }")!
		build(input, program)!
		stopped := os.exec([program])
		assert stopped.exit_code == 3 && stopped.output.trim_space() == 'before', stopped.output
		for invalid in ['defer { return }', 'defer { f()! }', 'for { defer { break } }',
			'for i in 0 .. 2 { defer { continue } }', 'for { defer { f() or { break } } break }',
			'defer { defer { println(1) } }', 'defer { f() or { return } }',
			'defer { println(y) } y := 2 println(y)', 'defer { y := 2 } println(y)',
			'defer { println(1)', 'defer(fn) { println(1) }',
			'x := if 1 > 0 { defer { println(1) } 2 } else { 3 } println(x)'] {
			os.write_file(input, "fn f() ! { return error('x') } fn g() ! { ${invalid} } fn main() { g() or {} }")!
			build(input, program) or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_error_text() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_error_text_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'error_text.v')
		program := os.join_path(dir, 'error_text')
		os.write_file(input, "module main

struct Plain {
	Error
}

struct Both {
	Error
	text string
	num  int
}

pub fn (e Both) msg() string {
	println('msg called')
	return 'both ' + e.text
}

pub fn (e Both) code() int {
	println('code called')
	return e.num
}

struct OnlyMsg {
	Error
}

pub fn (e OnlyMsg) msg() string {
	return 'only'
}

struct OnlyCode {
	Error
}

pub fn (e OnlyCode) code() int {
	return 8
}

struct Holder {
	err IError = none
}

fn custom(n int) ! {
	if n == 0 {
		return Plain{}
	}
	if n == 1 {
		return Both{
			text: 't'
			num:  6
		}
	}
	if n == 2 {
		return Both{
			text: 'zero'
		}
	}
	if n == 3 {
		return OnlyMsg{}
	}
	return OnlyCode{}
}

fn plain(s string) ! {
	return error(s)
}

fn coded(s string, n int) !int {
	return error_with_code(s, n)
}

fn wrap(name string) !int {
	return coded('inner', 3) or { return error('cannot record the inputs of `\${name}`: \${err}') }
}

fn guard() {
	if v := coded('guarded', 12) {
		println(v)
	} else {
		println('guard: \${err}, \${err.msg()}, \${err.code()}')
	}
}

fn main() {
	for i in 0 .. 5 {
		custom(i) or {
			println('\${i} [\${err}] [\${err.msg()}]')
			println(err)
		}
	}
	for s in ['plain', '', 'é猫'] {
		plain(s) or { println('[\${err}] \${s} [\${err}]') }
	}
	for n in [-3, 0, 1, 2147483647] {
		coded('with', n) or {
			println('\${err}|\${err.msg()}|\${err.code()}')
			println(err.str() + '!')
			println(err.str().len)
			0
		}
	}
	wrap('tool') or {
		println(err)
		println('outer \${err}')
		0
	}
	guard()
	h := Holder{}
	println('[\${h.err}] [\${h.err.msg()}] \${h.err.code()}')
	println(h.err)
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space().split_into_lines().join('~') == '0 [] []~~code called~msg called~msg called~1 [both t; code: 6] [both t]~code cal' +
			'led~msg called~both t; code: 6~code called~msg called~msg called~2 [both zero] [' +
			'both zero]~code called~msg called~both zero~3 [only] [only]~only~4 [; code: 8] [' +
			']~; code: 8~[plain] plain [plain]~[]  []~[é猫] é猫 [é猫]~with|with|-3~with!~4~with|' +
			'with|0~with!~4~with; code: 1|with|1~with; code: 1!~13~with; code: 2147483647|wit' +
			'h|2147483647~with; code: 2147483647!~22~cannot record the inputs of `tool`: inne' +
			'r; code: 3~outer cannot record the inputs of `tool`: inner; code: 3~guard: guard' +
			'ed; code: 12, guarded, 12~[none] [] 0~none'
		os.write_file(input, "fn f() ! { return error_with_code('bad', 4) } fn main() { f() or { eprintln(err) } }")!
		build(input, program)!
		stderr := os.exec([program])
		assert stderr.exit_code == 0 && stderr.output.trim_space() == 'bad; code: 4', stderr.output
		for invalid in ['println(err.str(1))', 'println(err.text())', "println('\${err.code}')",
			"println('\${err.str}')", 'mut n := 1 n = err println(n)', "println('\${err.missing()}')",
			"s := 'a' + err println(s)"] {
			os.write_file(input, "fn f() ! { return error('x') } fn main() { f() or { ${invalid} } }")!
			build(input, program) or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_ascii_case() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_ascii_case_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'ascii_case.v')
		program := os.join_path(dir, 'ascii_case')
		os.write_file(input, "module main

const title = 'Mixed CONST'

struct Item {
	name string
}

fn label(s string) string {
	return s.to_lower_ascii() + '/' + s.to_upper_ascii()
}

fn base(path string) string {
	return path.all_after_last('/')
}

fn show(s string, item Item) {
	println('.\${s.to_lower_ascii()}. \${s.to_upper_ascii()}!')
	println(item.name.to_upper_ascii())
}

fn main() {
	every := '@AZ[`az{ 09_~\\t'
	println(label(every))
	println(label('abcdefghijklmnopqrstuvwxyz'))
	println(label('ABCDEFGHIJKLMNOPQRSTUVWXYZ'))
	println(label('Ünï ÉCOLE 猫Cat'))
	println(''.to_lower_ascii() + '|' + ''.to_upper_ascii() + '|')
	println(''.to_lower_ascii().len)
	is_updater := base('C:/tools/VUP.exe').to_lower_ascii() == 'vup.exe'
	println(is_updater)
	original := 'Keep Me'
	mut changed := original.to_lower_ascii()
	changed += original
	println(changed + ' ' + original)
	println(title.to_lower_ascii())
	println(title)
	println('Abc'.to_upper_ascii().to_lower_ascii().len)
	println('aXbX'.to_lower_ascii().split('x').len)
	println('A'.to_lower_ascii() in ['a', 'b'])
	names := ['One', 'TWO']
	for name in names {
		println(name.to_lower_ascii())
	}
	println(names[0].to_upper_ascii()[1] == `N`)
	show('Win-32', Item{'field'})
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space().split_into_lines().join('~') == '@az[`az{ 09_~\t/@AZ[`AZ{ 09_~\t~abcdefghijklmnopqrstuvwxyz/ABCDEFGHIJKLMNOPQRSTUVW' +
			'XYZ~abcdefghijklmnopqrstuvwxyz/ABCDEFGHIJKLMNOPQRSTUVWXYZ~Ünï École 猫cat/ÜNï ÉCO' +
			'LE 猫CAT~||~0~true~keep meKeep Me Keep Me~mixed const~Mixed CONST~3~3~true~one~tw' +
			'o~true~.win-32. WIN-32!~FIELD'
		for invalid in ["'a'.to_lower_ascii(1)", '`a`.to_lower_ascii()', "['a'].to_upper_ascii()",
			"'a'.to_lower_ascii", "'a'.to_title_ascii()", "'\${s.to_lower_ascii}'",
			"'\${n.to_lower_ascii()}'"] {
			os.write_file(input, "fn main() { s := 'A' n := 1 println(s) println(n) println(${invalid}) }")!
			build(input, program) or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_or_block_bodies() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_or_statements_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'or_statements.v')
		program := os.join_path(dir, 'or_statements')
		os.write_file(input, "module main

struct Item {
mut:
	n    int
	name string
}

struct Counter {
mut:
	total int
}

fn (mut c Counter) bump(n int) {
	c.total += n
}

fn list(n int) ![]string {
	if n < 3 {
		return error('try \${n}')
	}
	return ['a', 'b']
}

fn num(s string) !int {
	if s == '' {
		return error_with_code('empty', 7)
	}
	return s.len
}

fn maybe(n int) ?string {
	if n > 0 {
		return 'n\${n}'
	}
	return none
}

fn check(n int) ! {
	if n % 2 == 1 {
		return error('odd \${n}')
	}
}

fn wide(n int) !i64 {
	if n == 0 {
		return error('zero')
	}
	return i64(n) * 10000000000
}

fn item(n int) !Item {
	if n < 0 {
		return error('negative')
	}
	return Item{n, 'item'}
}

fn log(s string) {
	println('log \${s}')
}

// The loop in cmd/v that retries a failing call.
fn retry(limit int) int {
	mut lines := []string{}
	mut attempt := 0
	for {
		lines = list(attempt) or {
			attempt++
			if attempt < limit {
				continue
			}
			println('giving up: \${err}')
			return 1
		}
		break
	}
	for line in lines {
		println(line)
	}
	return attempt * 10
}

fn declared(s string) int {
	mut failures := 0
	n := num(s) or {
		failures++
		code := err.code()
		log('failed \${code}')
		code * 2 + failures
	}
	mut m := num(s) or {
		failures += 11
		failures - 13
	}
	m += failures
	return n * 100 + m
}

fn optional(n int) string {
	mut seen := 0
	name := maybe(n) or {
		seen++
		if seen > 5 {
			return 'never'
		}
		'none \${seen}'
	}
	return name + '!'
}

fn leaves(n int) string {
	mut steps := 0
	s := maybe(n) or {
		steps++
		return 'left \${steps}'
	}
	return s
}

fn statement(n int) int {
	mut c := Counter{}
	check(n) or {
		c.bump(5)
		text := err.msg()
		c.total += text.len
		for i in 0 .. 3 {
			if i == 1 {
				continue
			}
			c.bump(i)
		}
	}
	num('') or {
		if n > 2 {
			log('big')
		}
		c.total++
	}
	return c.total
}

fn guarded(n int) !int {
	mut tries := 0
	check(n) or {
		tries++
		if n > 3 {
			return err
		}
		if n == 3 {
			log('three')
		} else {
			log('other')
		}
	}
	return tries
}

fn loops() int {
	mut sum := 0
	mut skipped := 0
	for s in ['a', '', 'bcd', '', 'x'] {
		n := num(s) or {
			skipped++
			if skipped == 2 {
				break
			}
			continue
		}
		sum += n
	}
	return sum * 10 + skipped
}

fn nested(s string) int {
	mut depth := 0
	a := num(s) or {
		depth++
		b := num(s + s) or {
			depth++
			c := num('abc') or {
				depth = 100
				0
			}
			c + depth
		}
		b * 10 + depth
	}
	return a
}

fn n_missing() int {
	return 1
}

fn lookups(key string, i int) string {
	mut m := map[string]int{}
	m['a'] = 1
	m['b'] = 0
	names := ['x', 'y']
	mut missing := ''
	n := m[key] or {
		missing += 'key '
		n_missing() - 2
	}
	name := names[i] or {
		missing += 'index '
		log(missing)
		'?'
	}
	at := 'hello'.index(key) or {
		missing += 'text'
		9
	}
	return '\${n} \${name} \${at} \${missing}'
}

fn scopes(n int) int {
	mut out := 0
	x := num('') or {
		defer_note(n)
		tmp := n * 2
		out = tmp
		tmp + 1
	}
	check(1) or {
		defer {
			out += 1000
		}
		tmp := 'text'
		out += tmp.len
	}
	tmp := out
	return tmp * 10 + x
}

fn defer_note(n int) {
	println('note \${n}')
}

fn records(n int) int {
	mut bad := 0
	mut it := item(n) or {
		bad++
		Item{bad, 'fallback'}
	}
	it.n += 4
	println(it.name)
	it = item(-n) or {
		bad++
		log(err.msg())
		Item{
			n:    bad
			name: 'second'
		}
	}
	println(it.name)
	return it.n + bad
}

fn matched(n int, s string) int {
	match s {
		'x' {
			mut k := 1
			v := num('') or {
				k++
				return k + n
			}
			return v
		}
		else {
			mut big := i64(1)
			big = wide(n) or {
				log('wide')
				big += 2
				5
			}
			println(big)
			return 0
		}
	}
}

fn shifts(n int) int {
	k := if n == 3 {
		log('shift')
		int(n) << 4
	} else {
		n
	}
	mut extra := 0
	m := num('') or {
		extra++
		k * 2 + (int(k) << extra)
	}
	return m
}

fn arms(c bool) int {
	mut hits := 0
	v := if c {
		log('arm')
		hits++
		hits + 5
	} else {
		hits = 40
		hits
	}
	return v
}

fn main() {
	println(retry(2))
	println(retry(9))
	println(declared(''))
	println(declared('abcd'))
	println(optional(0))
	println(optional(4))
	println(leaves(0) + leaves(2))
	for i in 0 .. 5 {
		println(statement(i))
		println(guarded(i) or { -1 })
	}
	println(loops())
	println(nested(''))
	println(nested('ab'))
	println(lookups('a', 1))
	println(lookups('b', 5))
	println(lookups('h', 0))
	println(lookups('q', -1))
	println(scopes(3))
	println(records(1))
	println(records(-1))
	println(matched(3, 'x'))
	println(matched(0, 'y'))
	println(matched(2, 'y'))
	println(arms(true) + arms(false))
	println(shifts(3) + shifts(4))
	mut stop := 0
	num('') or {
		stop++
		println('stop \${stop} \${err}')
		exit(stop + 2)
	}
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 3, run.output
		assert run.output.trim_space().split_into_lines().join('~') == 'giving up: try 1~1~a~b~30~log failed 7~1511~404~none 1!~n4!~left 1n2~1~0~13~log ' +
			'other~1~1~0~log big~13~log three~1~log big~1~0~42~52~2~1 y 9 text~log index ~0 ?' +
			' 9 index text~-1 x 0 key ~log key index ~-1 ? 9 key index text~note 3~10107~item' +
			'~log negative~second~2~fallback~item~2~5~log wide~5~0~20000000000~0~log arm~46~l' +
			'og shift~208~stop 1 empty; code: 7'
		for invalid in ['x := f() or { n++ } n = x', "x := f() or { n++ 'a' } n = x",
			'x := f() or { n++ x } n = x', 'x := f() or { if c { return 1 } } n = x',
			'x := f() or { n++ 3 n++ } n = x', 'v() or { n++ err = 1 }',
			'v() or { q := 1 n += q } n = q', 'v() or { n++ } println(err)', "n = f() or { n++ 'a' }",
			'n = f() or { n++ break }', 'v() or { n++ continue }'] {
			os.write_file(input, "fn f() !int { return error('x') } fn v() ! { return error('x') }
fn g(c bool) int { mut n := 0 ${invalid} return n } fn main() { println(g(true)) }")!
			build(input, program) or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_integer_str() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_integer_str_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'integer_str.v')
		program := os.join_path(dir, 'integer_str')
		os.write_file(input, "module main

struct Item {
	id    int
	total u64
}

enum Color {
	red
	green = 7
}

const limit = 42

fn size(n int) i64 {
	return i64(n) * 10000000000
}

fn user_id(text string) ?u32 {
	value := text.u64()
	if value > 0xffffffff || value.str() != text {
		return none
	}
	return u32(value)
}

fn half(n int) !int {
	if n % 2 == 1 {
		return error('odd ' + n.str())
	}
	return n / 2
}

fn main() {
	a := i8(-128)
	b := i16(-32768)
	c := i32(-2147483647 - 1)
	d := i64(-9223372036854775807 - 1)
	println(a.str() + ' ' + b.str() + ' ' + c.str() + ' ' + d.str())
	e := u8(255)
	f := u16(65535)
	g := u32(4294967295)
	h := u64(18446744073709551615)
	println(e.str() + ' ' + f.str() + ' ' + g.str() + ' ' + h.str())
	n := 0
	println(n.str() + (n - 1).str() + (n + 10).str())
	println(n.str().len)
	println(limit.str())
	println(int(Color.green).str() + u8(65).str())
	item := Item{12, u64(99999999999)}
	println(item.id.str() + '/' + item.total.str())
	println('\${item.id.str()} \${d.str()} \${h.str()}!')
	values := [3, -20, 100]
	println(values[1].str())
	println(size(3).str().len.str())
	println('abc'.len.str() == '3')
	mut out := ''
	for i, v in values {
		out += i.str() + ':' + v.str() + ';'
	}
	println(out)
	println(out.contains(values[2].str()))
	println(user_id('501') or { u32(1) })
	println(user_id('0501') or { u32(2) })
	println(user_id('4294967296') or { u32(3) })
	println(half(7) or {
		println(err)
		-1
	})
	println((half(8) or { 0 }).str() + 'x')
	println(half(10) or { 0 })
	words := [n.str(), e.str(), 'z']
	println(words.len)
	println(words[1])
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space().split_into_lines().join('~') == '-128 -32768 -2147483648 -9223372036854775808~255 65535 4294967295 18446744073709' +
			'551615~0-110~1~42~765~12/99999999999~12 -9223372036854775808 1844674407370955161' +
			'5!~-20~11~true~0:3;1:-20;2:100;~true~501~2~3~odd 7~-1~4x~5~3~255'
		for invalid in ['println(n.str(1))', 'println(n.str)', "println('\${n.str}')",
			"println('\${n.str(2)}')", 'println(n.str() + 1)', 'n = n.str()', 'println(-n.str())'] {
			os.write_file(input, 'fn main() { mut n := 1 n = 2 println(n) ${invalid} }')!
			build(input, program) or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_last_index() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_last_index_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'last_index.v')
		program := os.join_path(dir, 'last_index')
		os.write_file(input, "module main

fn show(s string, part string) {
	if at := s.last_index(part) {
		println('\${s} \${part} \${at}')
	} else {
		println('\${s} \${part} none')
	}
}

fn dir(path string) string {
	at := path.last_index('/') or { return '.' }
	return path[..at]
}

fn lock_owner(name string) ?string {
	ending := '.lock'
	if name.len < ending.len + 4 {
		return none
	}
	middle := name[1..name.len - ending.len]
	at := middle.last_index('.') or { return none }
	if at == 0 {
		return none
	}
	return middle[at + 1..]
}

fn after(s string) ?int {
	return s.last_index(':')? + 100
}

fn main() {
	show('abcabc', 'bc')
	show('abcabc', 'abcabc')
	show('abcabc', 'abcabcd')
	show('abcabc', 'a')
	show('abcabc', 'c')
	show('abcabc', 'd')
	show('aaaa', 'aa')
	show('aabaab', 'aab')
	show('ababa', 'aba')
	show('abc', '')
	show('', '')
	show('', 'a')
	show('x猫y猫z', '猫')
	show('ab', 'bc')
	println(dir('/usr/local/bin'))
	println(dir('/root'))
	println(dir('file'))
	println(lock_owner('.cache.501.lock') or { 'no owner' })
	println(lock_owner('.cache.lock') or { 'no owner' })
	println(lock_owner('..501.lock') or { 'no owner' })
	println(after('a:b:c') or { -1 })
	println(after('abc') or { -2 })
	maybe := 'a.b.c'.last_index('.')
	println(maybe or { 9 })
	missing := 'abc'.last_index('.')
	println(missing == none)
	sep := '--'
	mut count := 0
	mut rest := 'a--b---c'
	for {
		at := rest.last_index(sep) or { break }
		count += at
		rest = rest[..at]
		println(rest)
	}
	println(count)
	println(('a' + 'b.a').last_index('a' + '') or { -5 })
	n := 'q=1&r=2'.last_index('=') or {
		count++
		0
	}
	println(n + count)
	println('abcabc'.index('bc') or { -6 })
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space().split_into_lines().join('~') == 'abcabc bc 4~abcabc abcabc 0~abcabc abcabcd none~abcabc a 3~abcabc c 5~abcabc d n' +
			'one~aaaa aa 2~aabaab aab 3~ababa aba 2~abc  3~  0~ a none~x猫y猫z 猫 5~ab bc none~/' +
			'usr/local~~.~501~no owner~no owner~103~-2~3~true~a--b-~a~6~3~11~1'
		for invalid in ["println('a'.last_index() or { 1 })",
			"println('a'.last_index('a', 'b') or { 1 })", "println('a'.last_index(1) or { 1 })",
			"println('a'.last_index(`a`) or { 1 })", "n = 'a'.last_index('a')",
			"println('a'.last_index('a') + 1)", "println(['a'].last_index('a') or { 1 })"] {
			os.write_file(input, 'fn main() { mut n := 1 n = 2 println(n) ${invalid} }')!
			build(input, program) or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_interpolated_variadic_calls() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_interpolated_variadic_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'calls.v')
		program := os.join_path(dir, 'calls')
		os.write_file(input, "module main

fn join_path(base string, dirs ...string) string {
	mut out := base
	for dir in dirs {
		out += '/' + dir
	}
	return out
}

struct Inner {
	label string
	count int
	small u8
}

struct Lock {
	pad  int
	root string
	sub  Inner
	list []string
}

struct Base {
	sep string
}

fn (b Base) glue(first string, rest ...string) string {
	mut out := first
	for r in rest {
		out += b.sep + r
	}
	return out
}

fn (l Lock) describe(name string) string {
	return '\${join_path(l.root, name)}|\${show(l.sub.label, l.sub.count)}'
}

fn show(s string, n int) string {
	return '\${s}=\${n}'
}

fn tiny(a u8, b int) int {
	return int(a) * 10 + b
}

fn count(parts ...string) int {
	return parts.len
}

fn all(parts ...string) string {
	return parts.join('+')
}

fn sum(scale int, xs ...int) int {
	mut t := 0
	for x in xs {
		t += x * scale
	}
	return t
}

fn fail() !int {
	return error('broken')
}

const tail = 'const'

fn changed(mut l Lock, name string) string {
	return '\${join_path(l.root, name, tail)}'
}

fn main() {
	mut locks := Lock{
		pad:  7
		root: 'top'
		sub:  Inner{
			label: 'in'
			count: -3
			small: 200
		}
		list: ['a', 'b']
	}
	name := 'file'
	dash := Base{
		sep: '-'
	}
	n := 5
	println('path \${join_path(locks.root, name)}: end')
	println('\${join_path(locks.root)}')
	println('\${join_path(locks.root, 'x', name, locks.sub.label, tail)}')
	println('\${join_path('lit', 'q')}/\${join_path(name, 'z')}')
	println('\${count()} \${count(name)} \${count('a', 'b', 'c')}')
	println('[\${all()}] [\${all('one')}] [\${all('one', locks.root, name)}]')
	println('\${sum(n)} \${sum(n, n)} \${sum(locks.pad, n, locks.sub.count, locks.pad)}')
	println('\${dash.glue('a')} \${dash.glue(name, 'b', locks.root)} \${dash.glue(locks.root, name).len}')
	println('\${show(locks.sub.label, locks.sub.count)} \${tiny(locks.sub.small, n)}')
	println(locks.describe('d'))
	println(changed(mut locks, 'm'))
	println('\${all( name , 'sp' )} \${show( locks.root , n )}')
	fail() or { println('cannot repair \${join_path(locks.root, name)}: \${err.msg()}') }
	mut total := 0
	for i in 0 .. 2000 {
		total += '\${i}\${join_path(locks.root, name, 'k')}\${sum(i, i, n)}'.len
	}
	println(total)
}
")!
		build(input, program)!
		result := os.exec([program])
		assert result.exit_code == 0, result.output
		assert result.output.trim_space().split_into_lines().join('~') == 'path top/file: end~top~top/x/file/in/const~lit/q/file/z~0 1 3~[] [one] [one+top+' +
			'file]~0 25 63~a file-b-top 8~in=-3 2005~top/d|in=-3~top/m/const~file+sp top=5~ca' +
			'nnot repair top/file: broken~39440'
		for call in [
			"glue('a', n)",
			"glue('a', 'b', n)",
			"glue('a', l.num)",
			"glue('a', l.missing)",
			"glue('a', l.list)",
			'glue()',
			'glue(l.root.x)',
			'sum(n, l.root)',
		] {
			os.write_file(input, "struct L {
	num int
	root string
	list []string
}
fn glue(a string, rest ...string) string { return a }
fn sum(a int, rest ...int) int { return a }
fn main() {
	n := 1
	l := L{}
	println('\${${call}}')
}
")!
			build(input, program) or { continue }
			assert false, 'accepted ${call}'
		}
	}
}

fn test_metal_appends_to_array_fields() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_field_append_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'append.v')
		program := os.join_path(dir, 'append')
		os.write_file(input, "module main

enum State {
	absent
	held
}

struct Lock {
	name  string
	state State
mut:
	tags []string
}

struct Locks {
	dry bool
mut:
	held   []Lock
	names  []string
	nums   []int
	small  []u8
	states []State
	rows   [][]int
	flags  []bool
	count  int
	wide   []u64
}

fn note(s string) string {
	println('note \${s}')
	return s
}

fn (locks &Locks) attempt(name string) Lock {
	return Lock{
		name:  name
		state: .held
	}
}

fn (mut locks Locks) claim(name string) State {
	mut taken := locks.attempt(name)
	if taken.state == .held {
		if locks.dry {
			taken.tags << 'dry'
		} else {
			taken.tags << note('kept')
			locks.held << taken
			locks.names << name
		}
	}
	taken.tags << 'late'
	return taken.state
}

fn fill(mut locks Locks, n int) {
	for i in 0 .. n {
		locks.nums << i * i
		if i % 2 == 0 {
			locks.flags << i > 3
		}
	}
}

fn pick(mut locks Locks, ok bool) int {
	n := if ok {
		locks.names << 'arm'
		locks.names.len
	} else {
		locks.count << 2
	}
	return n
}

fn parse(s string) !int {
	if s == '' {
		return error('empty')
	}
	return s.int()
}

fn grow(mut locks Locks) string {
	locks.nums << 77
	return 'len \${locks.nums.len}'
}

fn main() {
	mut locks := Locks{
		count: 5
	}
	println(locks.claim('one') == .held)
	println(locks.claim('two') == .held)
	println(locks.held.len)
	println(locks.names.join(','))
	for l in locks.held {
		println('\${l.name} \${l.tags.len} \${l.tags.join('/')}')
	}
	saved := locks
	locks.names << 'three'
	locks.names << ['four', 'five']
	locks.names << locks.names
	locks.names << 'a' + 'b'
	println('\${saved.names.len} \${locks.names.len}')
	println(locks.names.join(','))
	fill(mut locks, 6)
	println(locks.nums.len)
	println(locks.nums[5])
	println(locks.flags.len)
	println(locks.flags[1])
	println(locks.flags[2])
	locks.small << 250
	locks.small << u8(7)
	println(locks.small[0] + locks.small[1])
	locks.states << .held
	locks.states << State.absent
	println(locks.states[0] == .held)
	println(locks.states[1] == .held)
	locks.rows << [1, 2]
	locks.rows << locks.nums
	locks.rows << [[9], [8, 7]]
	println(locks.rows.len)
	println(locks.rows[1].len)
	println(locks.rows[3][1])
	locks.wide << u64(1) << 40
	println(locks.wide[0])
	println(pick(mut locks, true))
	println(pick(mut locks, false))
	n := parse('') or {
		locks.names << err.msg()
		locks.names.len
	}
	println(n)
	println(locks.names.last())
	locks.names << grow(mut locks)
	println(locks.names.last())
	locks.names << if n > 3 { 'big' } else { 'little' }
	println(locks.names.last())
	dry := Locks{
		dry: true
	}
	mut other := dry
	println(other.claim('three') == .held)
	println(other.held.len + dry.held.len)
	for i in 0 .. 1000 {
		other.names << '\${i}'
	}
	println(other.names.len)
	println(other.names[999])
	println(dry.names.len)
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space().split_into_lines().join('~') == 'note kept~true~note kept~true~2~one,two~one 1 kept~two 1 kept~2 11~one,two,three' +
			',four,five,one,two,three,four,five,ab~6~25~3~false~true~1~true~false~4~6~7~10995' +
			'11627776~12~20~13~empty~len 7~big~true~0~1000~999~0'
		for invalid in [
			'l.names << 1',
			"l.frozen << 'a'",
			"q.names << 'a'",
			"k.names << 'a'",
			'l.num << 2',
			"l.text << 'a'",
			'l.fixed << 2',
			"l.missing << 'a'",
			'l.names << l.rows',
			"l.rows << ['a']",
			'l.names << f()',
		] {
			os.write_file(input, "struct R {
	frozen []string
mut:
	names []string
	num int
	text string
	fixed [3]int
	rows [][]int
}
fn f() !string { return 'x' }
fn g(k R) {
	q := R{}
	mut l := R{}
	l.num = q.num
	${invalid}
}
fn main() { g(R{}) }
")!
			build(input, program) or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_mutable_array_loops() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_mutable_loops_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'loops.v')
		program := os.join_path(dir, 'loops')
		os.write_file(input, "module main

struct Lock {
	name string
mut:
	open bool
	n    int
	tags []string
}

struct Inner {
mut:
	rows [][]int
}

struct Locks {
	label string
mut:
	held  []Lock
	names []string
	inner Inner
	count int
}

fn (mut l Lock) release() {
	l.open = false
	l.n += 10
	l.tags << 'released'
}

fn (mut locks Locks) release() int {
	for mut held in locks.held {
		held.release()
		locks.count++
	}
	total := locks.held.len
	locks.held = []
	locks.names = []
	return total
}

fn touch(mut l Lock, by int) {
	l.n += by
}

fn double(mut items []int) {
	for mut item in items {
		item += 2
	}
}

fn show(locks []Lock) {
	for i, l in locks {
		println('\${i} \${l.name} \${l.n} \${l.tags.join('/')}')
		println(l.open)
	}
}

struct Ref {
mut:
	v int
}

fn (mut r Ref) bump() {
	r.v++
}

fn main() {
	mut items := [Lock{
		name: 'a'
		open: true
	}, Lock{
		name: 'b'
		open: true
		n:    1
	}]
	first := items[0]
	for mut item in items {
		item.n += 5
		item.tags << 'x'
		touch(mut item, 2)
	}
	show(items)
	println('\${first.n} \${first.tags.len}')
	mut locks := Locks{
		held:  items.clone()
		names: ['p', 'q']
	}
	for i, mut held in locks.held {
		if i == 0 {
			continue
		}
		held.n = 50 + i
		held = Lock{
			name: 'new'
			n:    held.n
		}
	}
	show(locks.held)
	println(items[1].name)
	for mut name in locks.names {
		name += '!'
		if name == 'p!' {
			name = name + name
		} else {
			break
		}
	}
	println(locks.names.join(','))
	println(locks.release())
	println('\${locks.held.len} \${locks.names.len} \${locks.count}')
	mut nums := [1, 2, 3]
	double(mut nums)
	for mut n in nums {
		n++
	}
	println(nums[0])
	println(nums[1])
	println(nums[2])
	locks.inner = Inner{
		rows: [[1], [2, 3]]
	}
	for mut row in locks.inner.rows {
		for mut cell in row {
			cell += 1
		}
		row << 9
		row[0] = row[0] * 3
	}
	for row in locks.inner.rows {
		println(row.len)
		println(row[0])
		println(row.last())
	}
	mut small := [u8(250), 7]
	for mut b in small {
		b += 10
	}
	println(small[0])
	println(small[1])
	mut flags := [true, false]
	for mut f in flags {
		f = !f
	}
	println(flags[0])
	println(flags[1])
	// The array is read again in every iteration.
	mut q := [1, 2, 3]
	old := q
	for i, mut x in q {
		if i == 0 {
			q = [7, 8]
		}
		x += 10
	}
	println(q.len)
	println(q[0])
	println(q[1])
	println(old[0])
	println(old[1])
	mut empty := []int{}
	for mut x in empty {
		x = 1
	}
	println(empty.len)
	mut grow := [1]
	mut passes := 0
	for mut _ in grow {
		passes++
		if passes < 4 {
			grow << passes
		}
	}
	println('\${passes} \${grow.len}')
	nums = []
	println(nums.len)
	nums << 4
	println(nums[0])
	mut fixed := [3, 4]!
	for mut x in fixed {
		x += 3
	}
	println(fixed[0] + fixed[1])
	mut refs := [&Ref{1}, &Ref{2}]
	for mut r in refs {
		r.bump()
	}
	println(refs[0].v + refs[1].v)
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space().split_into_lines().join('~') == '0 a 7 x~true~1 b 8 x~true~0 0~0 a 7 x~true~1 new 51 ~false~b~p!p!,q!~2~0 0 2~4~5' +
			'~6~2~6~9~3~9~9~4~17~false~true~2~7~18~11~2~0~4 4~0~4~13~5'
		for invalid in [
			"for mut x in q.names { x = 'a' }",
			"for mut x in k.names { x = 'a' }",
			'for mut x in l.num { x = 1 }',
			'for mut x in l.text { x = 1 }',
			'for mut x in 0 .. 3 { x = 1 }',
			'for mut x in l.names { x = 1 }',
			"for mut l in l.names { l = 'a' }",
			'for mut x, y in l.names { println(y) }',
			'for i, mut y in l.names { i = 2 }',
			"for x in l.names { x = 'a' }",
			'l.num = []',
			'l.text = []',
			'q.names = []',
		] {
			os.write_file(input, "struct R {
	frozen []string
mut:
	names []string
	num int
	text string
	fixed [3]int
	rows [][]int
}
fn f() !string { return 'x' }
fn g(k R) {
	q := R{}
	mut l := R{}
	l.num = q.num
	${invalid}
}
fn main() { g(R{}) }
")!
			build(input, program) or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_array_element_mapping() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_array_mapping_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'mapping.v')
		program := os.join_path(dir, 'mapping')
		os.write_file(input, "module main

enum Color {
	red
	green
}

struct Inner {
	id int
}

struct Item {
	name  string
	count int
	color Color
	inner Inner
mut:
	tags []string
}

struct Names {
	prefix string
	items  []Item
}

fn candidates() []string {
	println('candidates')
	return ['b', 'aa', '']
}

fn place(path string) string {
	println('place \${path}')
	return '/' + path
}

fn absolute(path string) string {
	return if path == '' { 'cwd' } else { path }
}

fn make(name string, n int) Item {
	return Item{
		name:  name
		count: n
		color: if n > 1 { .green } else { .red }
		tags:  [name]
	}
}

fn (i Item) text() string {
	return '\${i.name}=\${i.count}'
}

fn (n Names) full(s string) string {
	return n.prefix + s
}

fn (n Names) all() []string {
	return n.items.map(n.full(it.name))
}

fn total(ns []int) int {
	mut sum := 0
	for n in ns {
		sum += n
	}
	return sum
}

fn parse(s string) !int {
	if s == '' {
		return error('empty')
	}
	return s.len * 10
}

fn sizes(names []string) ![]int {
	return names.map(parse(it)!)
}

fn main() {
	places := candidates().map(place(absolute(it)))
	println(places.len)
	println(places.join('|'))
	items := places.map(make(it, it.len))
	for item in items {
		println(item.text())
	}
	names := Names{
		prefix: '#'
		items:  items
	}
	println(names.all().join(','))
	println(items.map(it.name).join(','))
	println(total(items.map(it.count)))
	println(items.map(it.text()).join(' '))
	println(items.map(it.color == .green)[0])
	println(items.map(it.color)[1] == .green)
	println(items.map(it.inner)[0].id)
	empty := []string{}
	println(empty.map(it.len).len)
	nums := [3, 1, 2]
	println(nums.map(it * 2 + 1).map('<\${it}>').join(''))
	println(nums.map(it.str()).join('+'))
	println(nums.filter(it > 1).map(it * it).len)
	println(total(nums.map(if it > 2 { it } else { -it })))
	println(nums.map(it > 1).filter(it).len)
	rows := [[1, 2], [3], []int{}]
	println(rows.map(it.len).map(it.str()).join(','))
	println(rows.map(total(it.map(it + 1))).map(it.str()).join(','))
	println(rows.map(it.map(it * 10)).map(it.len).len)
	println(rows.map(it.map(it * 10))[0][1])
	println(nums.any(nums.map(it + 1).len == it))
	bytes := nums.map(u8(it + 254))
	println(bytes[0])
	println(bytes[1])
	words := [u8(1), 255].map(int(it) + 1)
	println(words[1])
	fixed := [i32(-7), 4]!
	small := fixed.map(it)
	println(small[0])
	println(small[1])
	wide := [u64(1), u64(2)].map(it << 40)
	println(wide[1])
	println([1.5, 2.5].map(it * 2.0)[1])
	println(['a', ''].map(parse(it) or { -1 }).map(it.str()).join(','))
	println(total(sizes(['x', 'yz']) or { [0] }))
	sizes(['x', '']) or { println(err) }
	mut copied := items.map(it).clone()
	copied[0] = make('changed', 9)
	for mut item in copied {
		item.tags << 'more'
	}
	println(items[0].name)
	println(items[1].tags.len)
	println(copied[0].name)
	mut sum := 0
	for n in nums.map(it + sum) {
		sum += n
	}
	println(sum)
	mut many := []int{}
	for i in 0 .. 5000 {
		many << i
	}
	println(total(many.map(it * 2)))
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space().split_into_lines().join('~') == 'candidates~place b~place aa~place cwd~3~/b|/aa|/cwd~/b=2~/aa=3~/cwd=4~#/b,#/aa,#' +
			'/cwd~/b,/aa,/cwd~9~/b=2 /aa=3 /cwd=4~true~true~0~0~<7><3><5>~3+1+2~2~0~2~2,1,0~5' +
			',4,0~3~20~true~1~255~256~-7~4~2199023255552~5.0~10,-1~30~empty~/b~1~changed~6~24' +
			'995000'
		for invalid in [
			'nums.map()',
			'nums.map(v(it))',
			'nums.map(none)',
			'nums.map(two(it))',
			'nums.map(it, 2)',
			"nums.map(it + 'a')",
			'nums.map(it).len + it',
			'nums.map(f())',
			'nums.map(h)',
			'nums.map(n++)',
			'n.map(it)',
			"'a'.map(it)",
			'nums.map(it == 1).filter(it > 1)',
		] {
			os.write_file(input, "fn f() !int { return 1 }
fn v(n int) { println(n) }
fn h(n int) int { return n }
fn two(n int) (int, int) { return n, n }
fn main() {
	nums := [1, 2]
	mut n := h(1)
	n = 2
	x := ${invalid}
}
")!
			build(input, program) or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_string_trimming() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_trim_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'trim.v')
		program := os.join_path(dir, 'trim')
		os.write_file(input, "module main

const separator = '/'

struct Path {
	text string
}

fn show(s string) {
	println('[' + s + '] \${s.len}')
}

fn sides(s string, cutset string) {
	show(s.trim(cutset))
	show(s.trim_left(cutset))
	show(s.trim_right(cutset))
}

fn affixes(s string, part string) {
	show(s.trim_string_left(part))
	show(s.trim_string_right(part))
}

fn (p Path) join(name string) string {
	return p.text.trim_right(separator) + separator + name.trim_left(separator)
}

fn next(s string) string {
	println('next \${s}')
	return s
}

fn main() {
	sides('//a/b//', '/')
	sides('  ffHello V ffff', ' f')
	sides('xyzzy', 'zyx')
	sides('abc', '')
	sides('', 'abc')
	sides('abc', 'q')
	sides('aXa', 'a')
	sides('a', 'a')
	sides('.-.', '.-')
	sides('-.-.keep me.-', '.-')
	sides('ééàbcéa', 'é')
	sides('猫é🙂x🙂猫', '猫🙂')
	sides('éa', 'è')
	sides('©a©', '穩©')
	sides('a猫', 'a')
	affixes('prefix.v.v', '.v')
	affixes('.v.v', '.v')
	affixes('.v', '.v')
	affixes('v', '.v')
	affixes('abc', '')
	affixes('', 'abc')
	affixes('', '')
	affixes('aaa', 'aa')
	affixes('abcab', 'ab')
	affixes('猫a猫', '猫')
	affixes('xabc', 'yabc')
	affixes('abcx', 'abcy')
	p := Path{
		text: '/usr/lib///'
	}
	println(p.join('//bin'))
	println(next('..a..').trim(next('.')))
	source := 'keep  '
	trimmed := source.trim_right(' ')
	show(source)
	show(trimmed + '!')
	println(['-a', '--b', 'c'].map(it.trim_left('-')).join(','))
	mut text := 'a,b,;'
	for text != text.trim_string_right(',') || text.ends_with(';') {
		text = text.trim_right(';').trim_string_right(',')
	}
	show(text)
	show('x'.trim('x').trim('x'))
	if 'name.v'.trim_string_right('.v') == 'name' && 'v0.5'.trim_left('v') == '0.5' {
		println('ok')
	}
	mut long := ''
	for _ in 0 .. 2000 {
		long += '- '
	}
	println((long + 'z' + long).trim(' -'))
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space().split_into_lines().join('~') == '[a/b] 3~[a/b//] 5~[//a/b] 5~[Hello V] 7~[Hello V ffff] 12~[  ffHello V] 11~[] 0~' +
			'[] 0~[] 0~[abc] 3~[abc] 3~[abc] 3~[] 0~[] 0~[] 0~[abc] 3~[abc] 3~[abc] 3~[X] 1~[' +
			'Xa] 2~[aX] 2~[] 0~[] 0~[] 0~[] 0~[] 0~[] 0~[keep me] 7~[keep me.-] 9~[-.-.keep m' +
			'e] 11~[àbcéa] 7~[àbcéa] 7~[ééàbcéa] 11~[é🙂x] 7~[é🙂x🙂猫] 14~[猫é🙂x] 10~[éa] 3~[éa] ' +
			'3~[éa] 3~[a] 1~[a©] 3~[©a] 3~[猫] 3~[猫] 3~[a猫] 4~[prefix.v.v] 10~[prefix.v] 8~[.v' +
			'] 2~[.v] 2~[] 0~[] 0~[v] 1~[v] 1~[abc] 3~[abc] 3~[] 0~[] 0~[] 0~[] 0~[a] 1~[a] 1' +
			'~[cab] 3~[abc] 3~[a猫] 4~[猫a] 4~[xabc] 4~[xabc] 4~[abcx] 4~[abcx] 4~/usr/lib/bin~' +
			'next ..a..~next .~a~[keep  ] 6~[keep!] 5~a,b,c~[a,b] 3~[] 0~ok~z'
		for invalid in [
			's.trim()',
			's.trim(1)',
			's.trim_left(`a`)',
			"s.trim_right('a', 'b')",
			's.trim_string_left()',
			's.trim_string_right(1)',
			"[s].trim('a')",
			"s.len.trim_left('a')",
			"s.trim('a') + 1",
		] {
			os.write_file(input, "fn main() { s := 'a' println(${invalid}) }")!
			build(input, program) or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_array_edits() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_array_edits_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'edits.v')
		program := os.join_path(dir, 'edits')
		os.write_file(input, "struct Item {
	name string
	size int
}

struct Table {
mut:
	names []string
	items []Item
	total int
}

fn (mut t Table) add(name string, size int) {
	t.items.insert(0, Item{name, size})
	t.names.prepend(name)
	t.total += size
}

fn (mut t Table) drop_last() Item {
	item := t.items.pop()
	t.names.delete_last()
	t.total -= item.size
	return item
}

fn show(label string, names []string) {
	println('\${label} \${names.len} ' + names.join('|'))
}

fn numbers(label string, values []int) {
	mut text := label
	for value in values {
		text += ' \${value}'
	}
	println(text)
}

fn shorten(mut names []string) string {
	names.delete(0)
	names.insert(names.len, 'end')
	return names.pop() + names.pop()
}

fn sum(a int, b int) int {
	return a * 100 + b
}

fn take(mut values []int) ?int {
	if values.len == 0 {
		return none
	}
	return values.pop()
}

fn grow(mut rows [][]int) {
	rows.insert(1, [7, 8])
	rows.prepend([9])
}

fn find(path string) string {
	return path + '!'
}

fn main() {
	mut names := ['b', 'c']
	copy := names.clone()
	names.insert(0, 'a')
	names.insert(3, find('d'))
	names.insert(1, 'x' + names[0])
	show('insert', names)
	names.prepend('start')
	names.prepend(['p', 'q'])
	names.insert(2, copy)
	names.insert(1, []string{})
	show('many', names)
	names.delete(0)
	names.delete(names.len - 1)
	names.delete(2)
	show('delete', names)
	names.delete_last()
	last := names.pop()
	println(last)
	show('pop', names)
	show('reverse', names.reverse())
	show('again', names.reverse().reverse())
	show('copy', copy)
	println(shorten(mut names))
	show('param', names)
	names.clear()
	show('clear', names)
	names.insert(0, 'only')
	show('refill', names)
	names.pop()
	show('empty', names.reverse())

	mut values := [1, 2, 3, 4, 5, 6]
	tail := values[3..].clone()
	println(sum(values.pop(), values.pop()))
	values.insert(values.len / 2, -7)
	numbers('values', values)
	numbers('tail', tail)
	for values.len > 2 {
		if values.pop() < 0 {
			break
		}
	}
	numbers('loop', values)
	values << values.pop() + 1
	numbers('append', values)
	for {
		value := take(mut values) or { break }
		println(value)
	}
	mut flags := [true, false]
	flags.insert(1, true)
	println(flags.pop())
	println(flags.pop())
	mut bytes := [u8(1), 2, 255]
	bytes.prepend(7)
	bytes.delete(u8(1))
	bytes.insert(i64(1), 9)
	println(bytes.pop())
	println(bytes[0])
	mut rows := [[1], [2, 3]]
	grow(mut rows)
	for row in rows {
		numbers('row', row)
	}
	numbers('last row', rows.pop().reverse())

	mut table := Table{}
	table.add('one', 1)
	table.add('two', 2)
	table.add('three', 3)
	item := table.drop_last()
	println('\${item.name} \${item.size} \${table.total}')
	show('table', table.names)
	table.names.insert(1, 'mid')
	table.names.delete(0)
	table.items.delete(0)
	println(table.items[0].name + ' ' + table.items.pop().name)
	table.items.clear()
	println(table.items.len)
	show('field', table.names.reverse())
	if table.names.len > 0 && table.names.pop() == 'two' {
		println('two')
	}
	show('left', table.names)
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space().split_into_lines().join('~') == 'insert 5 a|xa|b|c|d!~many 10 p|q|b|c|start|a|xa|b|c|d!~delete 7 q|b|start|a|xa|b' +
			'|c~b~pop 5 q|b|start|a|xa~reverse 5 xa|a|start|b|q~again 5 q|b|start|a|xa~copy 2' +
			' b|c~endxa~param 3 b|start|a~clear 0 ~refill 1 only~empty 0 ~605~values 1 2 -7 3' +
			' 4~tail 4 5 6~loop 1 2~append 1 3~3~1~false~true~255~7~row 9~row 1~row 7 8~row 2' +
			' 3~last row 3 2~one 1 5~table 2 three|two~two two~0~field 2 two|mid~two~left 1 m' +
			'id'
		for invalid in [
			'a.insert(0)',
			'a.insert(0, 1, 2)',
			"a.insert('0', 1)",
			"a.insert(0, 'x')",
			"a.insert(0, ['x'])",
			'a.delete()',
			"a.delete('a')",
			'a.delete(0, 1)',
			"a.prepend('x')",
			'a.pop(1)',
			'a.delete_last(1)',
			'a.clear(1)',
			'f.pop()',
			'f.clear()',
			'f.insert(0, 1)',
			'f.delete(0)',
			'println(f.pop())',
			'println(a.delete(0))',
			'println(f.reverse(1))',
			'a = a.pop()',
		] {
			os.write_file(input, 'fn main() { mut a := [1] f := [1] ${invalid} println(a.len + f.len) }')!
			build(input, program) or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_returned_call_results() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_return_results_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'results.v')
		program := os.join_path(dir, 'results')
		os.write_file(input, "struct Dir {
	name string
}

struct Spot {
	dir Dir
	name string
	inside bool
}

interface Opener {
	child(name string) !Dir
}

enum Mode {
	first
	second
	third
}

fn (d Dir) child(name string) !Dir {
	if name == '' {
		return error('empty name')
	}
	return Dir{d.name + '/' + name}
}

fn (d Dir) check(limit int) ! {
	if d.name.len > limit {
		return error_with_code('too long', limit)
	}
}

fn (d Dir) size() ?int {
	if d.name == '' {
		return none
	}
	return d.name.len
}

fn open_dir(name string) !Dir {
	if name == 'bad' {
		return error('bad dir')
	}
	return Dir{name}
}

fn (s Spot) open() !Dir {
	if s.inside {
		return s.dir.child(s.name)
	}
	return open_dir(s.name)
}

fn (s Spot) check(limit int) ! {
	defer {
		println('checked ' + s.name)
	}
	return s.dir.check(limit)
}

fn (s Spot) size() ?int {
	defer {
		println('sized ' + s.name)
	}
	return s.dir.size()
}

fn visit(n int) ? {
	if n > 2 {
		return none
	}
	println(n)
}

fn visit_next(n int) ? {
	return visit(n + 1)
}

fn position(text string, part string) ?int {
	return text.index(part)
}

fn last_position(text string, part string) ?int {
	if text.len > 3 {
		return text.last_index(part)
	}
	return none
}

fn pair(n int) !(int, string) {
	if n < 0 {
		return error('negative')
	}
	return n * 2, 'n\${n}'
}

fn next_pair(n int) !(int, string) {
	defer {
		println('pair done')
	}
	return pair(n + 1)
}

fn split(text string) (string, int, bool) {
	return text, text.len, text.len > 2
}

fn split_again(text string) (string, int, bool) {
	return split(text + '!')
}

fn split_checked(text string) !(string, int, bool) {
	if text == '' {
		return error('nothing')
	}
	return split(text)
}

fn pick(mode Mode, name string) !Dir {
	return match mode {
		.first { open_dir(name) }
		.second { Dir{'x'}.child(name) }
		.third { Dir{'plain'} }
	}
}

fn choose(inside bool, name string) !Dir {
	return if inside { open_dir(name) } else { Dir{'other'} }
}

fn retry(name string) !Dir {
	return open_dir(name) or { Dir{'retry'}.child('') }
}

fn fallback(name string) !Dir {
	dir := open_dir(name) or { return Dir{'fallback'}.child(name) }
	return dir.child('ok')
}

fn through(opener Opener, name string) !Dir {
	return opener.child(name)
}

fn apply(f fn (string) !Dir, name string) !Dir {
	return f(name)
}

fn quiet(name string) !Dir {
	return unsafe { open_dir(name) }
}

fn show(dir Dir) {
	println(dir.name)
}

fn failed(err IError) Dir {
	return Dir{'error: ' + err.msg()}
}

fn main() {
	root := Dir{'root'}
	show(Spot{root, 'a', true}.open() or { failed(err) })
	show(Spot{root, '', true}.open() or { failed(err) })
	show(Spot{root, 'b', false}.open() or { failed(err) })
	show(Spot{root, 'bad', false}.open() or { failed(err) })
	spot := Spot{root, 'spot', true}
	spot.check(9) or { println(err.msg()) }
	spot.check(2) or { println('\${err.msg()} \${err.code()}') }
	println(spot.size() or { -1 })
	println(Spot{Dir{''}, 'none', true}.size() or { -1 })
	visit_next(0) or { println('no visit') }
	visit_next(2) or { println('no visit') }
	println(position('abcabc', 'b') or { -1 })
	println(position('abcabc', 'a') or { -1 })
	println(position('abcabc', 'x') or { -1 })
	println(last_position('abcabc', 'b') or { -1 })
	println(last_position('abc', 'b') or { -1 })
	for i := -3; i < 2; i++ {
		println(number(i) or { -100 })
	}
	a, b, long := split_again('ab')
	println('\${a} \${b}')
	if long {
		println(a)
	}
	show(pick(.first, 'one') or { failed(err) })
	show(pick(.second, '') or { failed(err) })
	show(pick(.third, '') or { failed(err) })
	show(choose(true, 'bad') or { failed(err) })
	show(choose(false, 'bad') or { failed(err) })
	show(retry('kept') or { failed(err) })
	show(retry('bad') or { failed(err) })
	show(fallback('good') or { failed(err) })
	show(fallback('bad') or { failed(err) })
	show(through(Opener(root), 'via') or { failed(err) })
	show(through(Opener(root), '') or { failed(err) })
	show(apply(open_dir, 'call') or { failed(err) })
	show(apply(open_dir, 'bad') or { failed(err) })
	show(quiet('quiet') or { failed(err) })
	show(quiet('bad') or { failed(err) })
}

fn number(n int) !int {
	value, text := next_pair(n)!
	name, size, long := split_checked(text)!
	println('\${name} \${size}')
	if long {
		println('long')
	}
	return value
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space().split_into_lines().join('~') == 'root/a~error: empty name~b~error: bad dir~checked spot~checked spot~too long 2~s' +
			'ized spot~4~sized none~-1~1~no visit~1~0~-1~4~-1~pair done~-100~pair done~-100~p' +
			'air done~n0 2~0~pair done~n1 2~2~pair done~n2 2~4~ab! 3~ab!~one~error: empty nam' +
			'e~plain~error: bad dir~other~kept~error: empty name~good/ok~fallback/bad~root/vi' +
			'a~error: empty name~call~error: bad dir~quiet~error: bad dir'
		helpers := "fn num(n int) !int { return n } fn opt(n int) ?int { return n } fn check(n int) ! { if n > 1 { return error('e') } } fn plain(n int) int { return n } fn two(n int) !(int, int) { return n, n }"
		// The helpers themselves compile, so each rejection below comes from the body.
		os.write_file(input,
			'${helpers} fn good() !int { return num(1) } fn main() { good() or { return } }')!
		build(input, program)!
		for invalid in [
			'!int { return num(1) + 1 }',
			'!int { return -num(1) }',
			'!int { return plain(num(1)) }',
			'!int { return opt(1) }',
			'?int { return num(1) }',
			'!int { return check(1) }',
			'! { return num(1) }',
			'! { return plain(1) }',
			'! { return check(1) or {} }',
			'!int { return num(1).str() }',
			'![]int { return [num(1)] }',
			'!int { y := num(1) return y }',
			'!int { y := num(1) or { num(2) } return y }',
			'!int { return num(1) or { num(2) } + 1 }',
			'!int { return two(1) }',
			'!(int, int) { return two(1), 1 }',
			'!(int, int) { return num(1), 1 }',
			'!(int, string) { return two(1) }',
			'!string { return num(1) }',
			'int { return num(1) }',
		] {
			os.write_file(input, '${helpers} fn bad() ${invalid} fn main() { bad() or { return } }')!
			build(input, program) or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_else_if_values() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_else_if_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'else_if.v')
		program := os.join_path(dir, 'else_if')
		os.write_file(input, "type Value = int | string

enum Mode {
	low
	mid
	high
}

struct Report {
mut:
	label string
	lines []string
	total int
}

fn load(name string) !string {
	if name == 'missing' {
		return error('no ' + name)
	}
	return '<' + name + '>'
}

fn join(a string, b string) string {
	return a + '/' + b
}

fn size_name(n int) string {
	return if n < 0 { 'negative' } else if n == 0 { 'zero' } else if n < 10 { 'small' } else { 'large' }
}

fn checked(n int) !string {
	return if n < 0 { load('missing') } else if n == 0 { load('zero') } else { 'plain' }
}

fn describe(value Value) string {
	mut lines := []string{}
	lines << if value is string { value } else if value is int { 'int' } else { 'other' }
	return lines[0]
}

fn note(count int) int {
	println('note \${count}')
	return count
}

fn (mut r Report) add(n int, earlier bool, dry bool) {
	r.lines << if earlier {
		if dry {
			'would keep \${n}'
		} else {
			'kept \${n}'
		}
	} else if dry {
		'would wipe \${n}'
	} else {
		'wiped \${n}'
	}
	r.label = if n == 1 { 'one' } else if n == 2 { 'two' } else { r.label + '+' }
	r.total += if earlier { 1 } else if dry { 10 } else { 100 }
}

fn main() {
	for n in [-1, 0, 5, 50] {
		println(size_name(n))
		println(checked(n) or { err.msg() })
		println(if n < 0 { 'a' } else if n == 0 { 'b' } else if n == 5 { 'c' } else { 'd' })
		println(join(if n < 0 { 'x' } else if n < 9 { 'y' } else { 'z' }, if n == 0 { 'p' } else if n == 5 { 'q' } else { 'r' }) + '!')
	}
	mut r := Report{}
	r.add(1, true, true)
	r.add(2, true, false)
	r.add(3, false, true)
	r.add(4, false, false)
	println(r.lines.join(', '))
	println('\${r.label} \${r.total}')
	println(describe(Value('text')) + describe(Value(3)))

	mut names := ['first']
	for mode in [Mode.low, .mid, .high] {
		names << match mode {
			.low { 'low' }
			.mid { 'mid' }
			else { 'other' }
		}
		names.insert(0, if mode == .low { 'L' } else if mode == .mid { 'M' } else { 'H' })
		names << if mode == .low { ['l', 'l'] } else if mode == .mid { ['m'] } else { []string{} }
		r.lines << match mode {
			.low { 'field low' }
			else { 'field other' }
		}
	}
	names.prepend(match names[0] {
		'H' { 'begin' }
		else { 'end' }
	})
	println(names.join(','))
	println(r.lines.len)

	mut values := []Value{}
	for n in 0 .. 3 {
		values << if n == 0 { 7 } else if n == 1 { 'word' } else { 9 }
	}
	for value in values {
		println(describe(value))
	}
	mut total := 1
	for n in 0 .. 4 {
		total += if note(n) == 0 { note(10) } else if n == 1 { note(20) } else if n == 2 { note(30) } else { note(40) }
		total = 1 + if n == 0 { total } else if n == 1 { total * 2 } else { total - 1 }
	}
	println(total)
	items := [if total > 9 { 1 } else if total > 3 { 2 } else { 3 }, 4]
	println(items[0] + items[1])
	name := load('missing') or { if total < 0 { 'neg' } else if total < 1000 { 'mid' } else { 'big' } }
	println(name)
	made := Report{
		label: if total < 0 { 'a' } else if total > 0 { 'b' } else { 'c' }
	}
	println(made.label)
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space().split_into_lines().join('~') == 'negative~no missing~a~x/r!~zero~<zero>~b~y/p!~small~plain~c~y/q!~large~plain~d~z' +
			'/r!~would keep 1, kept 2, would wipe 3, wiped 4~two++ 112~textint~begin,H,M,L,fi' +
			'rst,low,l,l,mid,m,other~7~int~word~int~note 0~note 10~note 1~note 20~note 2~note' +
			' 30~note 3~note 40~135~5~mid~b'
		for invalid in [
			"l << if d { 'a' } else if c { 'b' }",
			"s = if d { 'a' } else if c { 'b' }",
			"println(if d { 'a' } else if c { 'b' })",
			"l << if d { 'a' } else if c { 2 } else { 'c' }",
			"l << if d { 'a' } else if c { 'b' } else { 3 }",
			"s = if d { 'a' } else if c { 2 } else { 'c' }",
			"println(if d { 'a' } else if c { 2 } else { 'c' })",
			"l << if d { 'a' } else if c { ['b'] } else { 'c' }",
			"s = if d { 'a' } else if l.len { 'b' } else { 'c' }",
			"println(if d { 'a' } else if l.len { 'b' } else { 'c' })",
			"println(if d { 'a' } else { 'b' } else { 'c' })",
			"s = if d { 'a' } else { 'b' } else { 'c' }",
			"l << match s { 'q' { 'a' } else { 1 } }",
		] {
			os.write_file(input, "fn main() { c := true d := !c mut s := 'q' mut l := [s] ${invalid} println(s + l[0]) println(c) }")!
			build(input, program) or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_discarded_or_values() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_or_value_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'or_value.v')
		program := os.join_path(dir, 'or_value')
		os.write_file(input, "struct Pair {
	a int
	b string
}

struct Store {
mut:
	tries int
	errors []string
}

fn load(n int) !bool {
	if n > 2 {
		return error('load \${n}')
	}
	return n > 1
}

fn names(n int) ![]string {
	if n > 1 {
		return error('names \${n}')
	}
	return ['ok']
}

fn title(n int) !string {
	if n > 1 {
		return error('title \${n}')
	}
	return 'first'
}

fn pair(n int) !Pair {
	if n > 1 {
		return error('pair \${n}')
	}
	return Pair{n, 'x'}
}

fn size(n int) ?int {
	if n > 1 {
		return none
	}
	return n
}

fn (mut s Store) put(n int) !bool {
	s.tries++
	if n > 2 {
		return error('put \${n}')
	}
	return true
}

fn (mut s Store) fill(limit int) ! {
	mut first := ''
	for n in 0 .. limit {
		if n == 1 {
			continue
		}
		s.put(n) or {
			if first == '' {
				first = err.msg()
			}
			s.errors << err.msg()
			true
		}
	}
	if first != '' {
		return error('first ' + first)
	}
}

fn main() {
	mut store := Store{}
	store.fill(3) or { println(err.msg()) }
	store.fill(6) or { println(err.msg()) }
	println('\${store.tries} ' + store.errors.join(','))

	mut text := 'start'
	mut count := 0
	for n in 1 .. 4 {
		load(n) or {
			text += '!'
			count == 0
		}
		load(n) or {
			count++
			text == 'start' || n > 2
		}
		load(n) or {
			count++
			count <= 3
		}
		title(n) or {
			count++
			text + err.msg()
		}
		title(n) or {
			text += '-'
			'done \${n}'
		}
		names(n) or {
			count++
			[]string{}
		}
		names(n) or {
			text += err.msg()
			[text, 'more']
		}
		pair(n) or {
			count += 10
			Pair{count, text}
		}
		size(n) or {
			count += 100
			count + 1
		}
		load(n) or {
			text += '?'
			load(1) or { false }
		}
		load(n) or {
			count++
			println('last ' + err.msg())
		}
		load(n) or {
			if n == 3 {
				count += 1000
				continue
			}
			false
		}
		println('\${n} \${count} \${text}')
	}
	println('\${count} \${text}')

	list := names(2) or {
		text = err.msg()
		[text, 'second']
	}
	println(list.join(','))
	empty := names(3) or {
		store.errors << err.msg()
		[]string{}
	}
	println('\${empty.len} \${store.errors.len}')
	load(3) or {
		println('bye')
		exit(0)
	}
	println('not reached')
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space().split_into_lines().join('~') == 'first put 3~7 put 3,put 4,put 5~1 0 start~2 112 start-names 2~last load 3~1227 s' +
			'tart-names 2!-names 3?~names 2,second~0 4~bye'
		helpers := "struct Item { n int } fn flag(n int) !bool { if n > 1 { return error('e') } return true } fn list(n int) ![]int { if n > 1 { return error('e') } return [n] } fn check(n int) ! { if n > 1 { return error('e') } }"
		// The helpers and a valid block compile, so each rejection below comes from the statement.
		os.write_file(input,
			'${helpers} fn main() { mut n := 1\nflag(2) or { n++ true }\nlist(2) or { n++ [n] }\ncheck(2) or { n++ }\nprintln(n) }')!
		build(input, program)!
		for invalid in [
			"flag(2) or { n++ 'x' }",
			'flag(2) or { n++ 3 }',
			'flag(2) or { n++ Item{1} }',
			'flag(2) or { n++ true false }',
			"flag(2) or { n++ true println('x') }",
			'flag(2) or { n++ none }',
			"list(2) or { n++ ['x'] }",
			'list(2) or { n++ n }',
			'check(2) or { n++ true }',
			'check(2) or { n++ n }',
			'if n == 1 { true }',
		] {
			os.write_file(input, '${helpers} fn main() { mut n := 1\nflag(1) or {}\nlist(1) or {}\ncheck(1) or {}\n${invalid}\nn++\nprintln(n) }')!
			build(input, program) or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_interpolated_expressions() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_interpolated_expr_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'expressions.v')
		program := os.join_path(dir, 'expressions')
		os.write_file(input, "module main


struct Stamp {
	id   int
	name string
}

struct Item {
mut:
	stamp Stamp
	tags  []string
	hits  int
}

fn (s Stamp) label(prefix string, extra string) string {
	return prefix + s.name + extra
}

fn (i Item) first() Stamp {
	return i.stamp
}

fn (mut i Item) bump() int {
	i.hits++
	return i.hits
}

const limit = 7
const names = ['x', 'y']
const title = 'v\${limit + 1}'
const pair = 'a' + 'b\${join(names, 2)}' + 'c'

struct Defaults {
	text string = 'd\${limit - 2}'
	n    int
}

fn join(parts []string, n int) string {
	return parts.join('+') + n.str()
}

fn except(a []string, b []string, c []string, n int) string {
	if n == 0 {
		return ''
	}
	return ' except \${a.len + b.len + c.len + n} (\${join(b, n - 1)})'
}

fn total(ns ...int) int {
	mut sum := 0
	for n in ns {
		sum += n
	}
	return sum
}

fn wrap(s string) string {
	return '<' + s + '>'
}

fn half(n int) ?int {
	if n % 2 == 1 {
		return none
	}
	return n / 2
}

fn parse(s string) !int {
	if s == '' {
		return error('empty \${wrap(s + '!')}')
	}
	return s.len
}

fn outer(s string) !string {
	return 'parsed \${parse(s)! + 1}'
}

fn describe[T](v T) string {
	return '\${T.name}:\${wrap('\${v}')}'
}

fn main() {
	mut lines := []string{}
	others := ['p', 'q', 'r']
	nums := [4, 5, 6]
	path := '/tmp/a b'
	n := 3
	lines << 'Would wipe \${path} folder \${path}\${except([], [], [], others.len)}.'
	lines << '\${except(['a'], ['b', 'c'], []string{}, n + 1)}|\${except([], [], [], 0)}|'
	lines << '\${n + 1}\${n * 2 - 1} \${-n} \${(n + 1) * 2} \${limit} \${limit + n}'
	lines << '\${others[0]}\${others[n - 1]} \${nums[1]} \${nums[n - 1] + 1} \${others.last()}'
	lines << '\${wrap(wrap('a'))} \${wrap('b' + 'c')} \${wrap('q\${wrap('z\${n}')}')}'
	lines << '\${total()} \${total(1, 2, n)} \${total(...nums)} \${join(names, -1)}'
	lines << '\${if n > 2 { 'big' } else { 'small' }} \${if n > 5 { 1 } else { 2 }}'
	lines << '\${half(n) or { 9 }} \${half(8) or { 9 }} \${parse('') or { 0 - 1 }}'
	lines << '\${path.replace(' ', '_')} \${path.split(' ').len} \${path[1..4]} \${path.to_upper()}'
	lines << '\${others.map(it + '!').join(',')} \${nums.filter(it > 4).len}'
	lines << '\${unsafe { nums[0] }} \${int(u8(7)) + 1} \${u64(1) << 40}'
	lines << '\${title} \${pair} \${Defaults{}.text} \${Defaults{ n: 4 }.n}'
	mut item := Item{
		stamp: Stamp{
			id:   n
			name: 'nm'
		}
		tags:  ['t', 'u']
	}
	lines << '\${item.stamp.label('id=', others[1])} \${item.first().id + 1} \${item.tags[1]}'
	lines << '\${item.bump()} \${item.bump()} \${item.hits} \${item.tags.len}'
	lines << outer('abc') or { 'bad' }
	lines << outer('') or { 'failed: \${err} \${err.msg().len} \${wrap(err.msg())}' }
	lines << describe[int](12) + describe[string]('s')
	lines << '{\${n}} {\${n + 1}} \${n > 2}\${!(n > 2)} \${n in nums} \${'é→'.runes()[1]} \${'}'} \${ n } \${/* note } */ n + 2}'
	for i, line in lines {
		println('\${i + 1}: \${line}')
	}
	mut m := map[string]int{}
	m['k\${n + 1}'] = 5
	println('\${m['k4']} \${m.len} \${'k4' in m && n == 3}'.len.str())
	s := if n > 1 { 'yes \${n + 1}' } else { 'no \${n - 1}' }
	println(s + ' \${s.len}')
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space().split_into_lines() == [
			'1: Would wipe /tmp/a b folder /tmp/a b except 3 (2).',
			'2:  except 7 (b+c3)||',
			'3: 45 -3 8 7 10',
			'4: pr 5 7 r',
			'5: <<a>> <bc> <q<z3>>',
			'6: 0 6 15 x+y-1',
			'7: big 2',
			'8: 9 4 -1',
			'9: /tmp/a_b 2 tmp /TMP/A B',
			'10: p!,q!,r! 2',
			'11: 4 8 1099511627776',
			'12: v8 abx+y2c d5 4',
			'13: id=nmq 4 u',
			'14: 1 2 2 2',
			'15: parsed 4',
			'16: failed: empty <!> 9 <empty <!>>',
			'17: int:<12>string:<s>',
			'18: {3} {4} truefalse false → } 3 5',
			'8',
			'yes 4 5',
		]
		source := r"fn same(n int, s string) string { return s }
fn nothing() {}
fn main() {
	n := 3
	nums := [1, 2]
	println('${n + 1}\'${same(n, 'q${nums[n - 2]}')}\n\\${nums.len * 2} \${n}')
}
"
		os.write_file(input, source)!
		build(input, program)!
		assert os.exec([program]).output == "4'q2\n\\4 \${n}\n"
		for invalid in ['', ' ', 'n +', 'n n', 'n, n', '(n', 'n)', 'n = 4', 'nope', 'nope(1)',
			'n.nope', 'nothing()', "n + 'a'", "nums['a']", 'same(n)', 'same(n, 1)', "same('a', 'b')",
			"same(n, 'a', 'b')", 'return', 'nums'] {
			os.write_file(input, source.replace('n + 1', invalid))!
			build(input, program) or { continue }
			assert false, 'accepted interpolation of ${invalid}'
		}
	}
}

fn test_metal_multiple_result_fallbacks() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_multi_or_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'fallbacks.v')
		program := os.join_path(dir, 'fallbacks')
		os.write_file(input, "module main

struct Names {
mut:
	seen []string
}

fn (mut n Names) split(s string, sep string) !([]string, int) {
	n.seen << s
	parts := s.split(sep)
	if parts.len < 2 {
		return error('no \${sep} in \${s}')
	}
	return parts, parts.len
}

fn pair(n int) ?(int, string) {
	if n > 2 {
		return none
	}
	return n * 2, 'p\${n}'
}

fn three(n int) !(string, u32, bool) {
	if n == 0 {
		return error('zero')
	}
	return 't\${n}', u32(n + 1), n > 1
}

fn wipe(mut n Names, s string, mut lines []string) ! {
	entries, others := n.split(s, '/') or {
		return error('could not list \${s}: \${err}')
	}
	lines << '\${entries.len} \${others} \${entries.join('+')}'
}

fn first(n int) int {
	a, b := pair(n) or { return -1 }
	return a + b.len
}

fn text(n int) string {
	_, s := pair(n) or { return 'none' }
	return s
}

fn maybe(n int) ?string {
	a, _ := pair(n) or { return none }
	return 'm\${a}'
}

fn scan(limit int) []string {
	mut out := []string{}
	for i in 0 .. limit {
		name, size, big := three(i) or {
			out << 'skip \${err.msg()}'
			continue
		}
		a, b := pair(i) or {
			if i == 4 {
				out << 'stop'
				break
			}
			0, name
		}
		out << '\${name}:\${size}:\${big}:\${a}:\${b}'
	}
	return out
}

fn assign(n int) string {
	mut a := 1
	mut b := 'start'
	a, b = pair(n) or { -a, b + '!' }
	a, _ = pair(n + 1) or {
		b += '?'
		if b.len > 7 {
			b += '#'
		}
		a, b
	}
	return '\${a}\${b}'
}

fn nested(n int) int {
	mut a, mut b := pair(n) or {
		x, y := pair(n - 3) or { return 100 }
		x + 1, y + 'n'
	}
	a += b.len
	b += 'z'
	return a * 10 + b.len
}

fn saved(n int, mut log []string) int {
	defer {
		log << 'left \${n}'
	}
	a, b := pair(n) or {
		log << 'failed \${n}'
		return 0
	}
	return a + b.len
}

fn main() {
	mut n := Names{}
	mut lines := []string{}
	wipe(mut n, 'a/b/c', mut lines) or { lines << 'bad' }
	wipe(mut n, 'abc', mut lines) or { lines << err.msg() }
	for s in lines {
		println(s)
	}
	println(n.seen.join(','))
	println('\${first(1)} \${first(3)} \${text(2)} \${text(3)}')
	println('\${maybe(2) or { 'no' }} \${maybe(3) or { 'no' }}')
	println(scan(9).join(' '))
	println('\${assign(1)} \${assign(2)} \${assign(3)}')
	println('\${nested(1)} \${nested(4)} \${nested(9)}')
	mut log := []string{}
	println('\${saved(1, mut log)} \${saved(5, mut log)} \${log.join(';')}')
	n.split('q', ':') or {
		lines << 'z'
		println('\${err} \${lines.len}')
		return
	}
	println('unreachable')
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space().split_into_lines() == [
			'3 3 a+b+c',
			'could not list abc: no / in abc',
			'a/b/c,abc',
			'4 -1 p2 none',
			'm4 no',
			'skip zero t1:2:false:2:p1 t2:3:true:4:p2 t3:4:true:0:t3 stop',
			'4p1 4p2? -1start!?',
			'43 64 100',
			'4 0 left 1;failed 5;left 5',
			'no : in q 3',
		]
		helpers := "fn two(n int) !(int, string) { if n > 1 { return error('e') } return n, 's' } fn one(n int) !int { if n > 1 { return error('e') } return n }"
		// The helpers and a valid block compile, so each rejection below comes from the statement.
		for valid in ["a, b := two(n) or { 5, 'x' }\nprintln(a) println(b)",
			'n, p = two(n) or { return }', 'two(n) or { return }', 'one(n) or { return }'] {
			os.write_file(input, "${helpers} fn main() { mut n := 1 mut p := 'p'\n${valid}\nprintln(n) println(p) }")!
			build(input, program)!
		}
		for invalid in [
			'a, b := two(n) or { 5 }',
			"a, b := two(n) or { 'x', 5 }",
			"a, b := two(n) or { 5, 'x', 6 }",
			'a, b := two(n) or { }',
			'a, b := two(n) or { n++ }',
			"a, b := two(n) or { a, 'x' }",
			'a, b := one(n) or { return }',
			'a, b, c := two(n) or { return }',
			'a := two(n) or { return }',
			'two(n) or { 5 }',
			'p, n = two(n) or { return }',
			"p, n = two(n) or { 'x', 5 }",
		] {
			os.write_file(input, "${helpers} fn main() { mut n := 1 mut p := 'p'\n${invalid}\nprintln(n) println(p) }")!
			build(input, program) or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_array_spread() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_spread_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'spread.v')
		program := os.join_path(dir, 'spread')
		os.write_file(input, "module main

struct Point {
	x int
	y int
}

fn tail(args []string, n int) []string {
	return ['self', ...args[..n]]
}

fn command(exe string, flags []string, mode []string, src string) []string {
	return [exe, '-nocache', ...flags, ...mode, '-o', 'out', src, ...flags.map(it + '!')]
}

fn total(ns ...int) int {
	mut sum := 0
	for n in ns {
		sum = sum * 10 + n
	}
	return sum
}

fn trace(s string, mut log []string) []string {
	log << s
	return [s, s]
}

fn main() {
	args := ['a', 'b', 'c']
	empty := []string{}
	println(tail(args, 2).join(' '))
	println(tail(args, 0).len)
	println(command('v', ['-g', '-w'], empty, 'x.v').join(' '))
	println(command('v', empty, ['-prod'], 'x.v').join(' '))
	nums := [1, 2, 3]
	small := [i32(-4), 5]!
	wide := [i32(7), ...small, 8, ...small]
	println(wide.len)
	for w in wide {
		println(w)
	}
	println([0, ...nums, 9, ...nums].len)
	println(total(...[0, ...nums, 9, ...nums]))
	mut copy := ['z', ...args]
	copy[1] = 'changed'
	copy << 'end'
	println(copy.join(',') + ' ' + args.join(','))
	both := [...args, ...args, 'x', ...empty, ...args]
	println(both.join(''))
	same := [...args, ...empty]
	println(same.join('') + '\${same.len}')
	points := [Point{1, 2}, ...[Point{3, 4}, Point{5, 6}], Point{7, 8}]
	mut area := 0
	for p in points {
		area += p.x * p.y
	}
	println('\${points.len} \${area}')
	nested := [[1], ...[[2, 3], [4]], nums]
	println('\${nested.len} \${nested[1][1]} \${nested[3].len}')
	mut log := []string{}
	order := [trace('p', mut log)[0], ...trace('q', mut log), trace('r', mut log)[1],
		...trace('s', mut log)]
	println(order.join('') + ' ' + log.join(''))
	flag := nums.len > 2
	println([if flag { 'yes' } else { 'no' }, ...if flag { args } else { empty }, 'k\${nums.len}'].join(' '))
	println(['\${['in', ...args].join('/')}', ...'a b'.split(' ')].join('|'))
	many := [
		'one',
		...args,
		// a comment
		'two',
		...args,
	]
	println(many.len)
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space().split_into_lines() == [
			'self a b',
			'1',
			'v -nocache -g -w -o out x.v -g! -w!',
			'v -nocache -prod -o out x.v',
			'6',
			'7',
			'-4',
			'5',
			'8',
			'-4',
			'5',
			'8',
			'1239123',
			'z,changed,b,c,end a,b,c',
			'abcabcxabc',
			'abc3',
			'4 100',
			'4 3 3',
			'pqqrss pqrs',
			'yes a b c k3',
			'in/a/b/c|a|b',
			'8',
		]
		helpers := 'fn none() {} fn sum(ns ...int) int { return ns.len }'
		// The helpers and a valid statement compile, so each rejection below comes from the statement.
		for valid in [
			"println(['y', ...a, 'z', ...a].len)",
			"println([...a, 'z'].len)",
			'println(sum(...[0, ...n]))',
		] {
			os.write_file(input, "${helpers} fn main() { a := ['x'] n := [1] s := 'x'\n${valid} }")!
			build(input, program)!
		}
		for invalid in [
			"println(['y', ...n].len)",
			'println([1, ...a].len)',
			'println([...a, 1].len)',
			'println([...a, ...n].len)',
			"println(['y', ...s].len)",
			'println([1, ...1].len)',
			"println(['y', ...].len)",
			"println(['y', ......a].len)",
			"println(['y', ...none()].len)",
			"println(['y' ...a 'z'].len + )",
			"println(['y', ...a)",
		] {
			os.write_file(input, "${helpers} fn main() { a := ['x'] n := [1] s := 'x'\n${invalid} }")!
			build(input, program) or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_mutable_reference_arguments() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_mutref_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'mutref.v')
		program := os.join_path(dir, 'mutref')
		os.write_file(input, "module main

struct Item {
mut:
	n    int
	tags []string
}

fn (mut i Item) bump() int {
	i.n++
	return i.n
}

fn grow(mut i Item, by int) int {
	i.n += by
	i.tags << 't\${i.n}'
	return i.bump()
}

fn outer(mut i Item) int {
	return grow(mut i, 10) + i.n
}

fn replace(mut i Item) {
	i = Item{
		n: 77
	}
}

fn two(mut a Item, mut b Item) {
	a.n++
	b.n += 2
}

fn through(i &Item) int {
	return i.n
}

fn copied(mut i Item) Item {
	mut c := i
	c.n = 1000
	return c
}

fn make() &Item {
	return &Item{
		n: 1
	}
}

fn main() {
	mut r := make()
	same := r
	mut v := Item{}
	println(grow(mut r, 3))
	println(grow(mut v, 3))
	println(outer(mut r))
	println(grow(mut r, r.bump()))
	two(mut r, mut v)
	println('\${r.n} \${same.n} \${v.n}')
	two(mut r, mut r)
	println(copied(mut r).n)
	println('\${r.n} \${same.n} \${v.n} \${r.tags.join(',')} \${same.tags.len}')
	for _ in 0 .. 3 {
		grow(mut r, 1)
	}
	if r.n > 1 {
		mut q := r
		println(grow(mut q, 4) + outer(mut q))
	}
	println('\${r.n} \${through(same)} \${same.tags.len}')
	replace(mut r)
	println('\${r.n} \${same.n} \${r.tags.len}')
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space().split_into_lines() == [
			'5',
			'4',
			'32',
			'35',
			'36 36 6',
			'1000',
			'39 39 6 t4,t15,t34 3',
			'172',
			'61 61 8',
			'77 77 0',
		]
		helpers := 'struct A { mut: n int } struct B { mut: n int } fn set(mut a A, n int) { a.n = n }'
		// The helpers and a valid statement compile, so each rejection below comes from the statement.
		for valid in [
			'set(mut a, 1)\nprintln(a.n + b.n + v.n + c.n)',
		] {
			os.write_file(input, '${helpers} fn main() { mut a := &A{} mut b := &B{} mut v := B{} c := &A{}\n${valid} }')!
			build(input, program)!
		}
		for invalid in [
			'set(mut b, 1)',
			'set(mut v, 1)',
			'set(mut c, 1)',
			'set(a, 1)',
			'set(mut a)',
			'set(mut a, 1, 2)',
		] {
			os.write_file(input, '${helpers} fn main() { mut a := &A{} mut b := &B{} mut v := B{} c := &A{}\n${invalid} }')!
			build(input, program) or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_string_split_limit() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_split_limit_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'split.v')
		program := os.join_path(dir, 'split')
		os.write_file(input, "module main

fn show(s string, sep string, n int) {
	parts := s.split_nth(sep, n)
	println('\${n} \${parts.len} \${parts.join('/')}')
}

fn limit(mut log []string, n int) int {
	log << 'n\${n}'
	return n
}

fn all(s string, sep string) {
	for n in [-5, 0, 1, 2, 3, 4, 9] {
		show(s, sep, n)
	}
}

fn rows(lines []string) ?int {
	mut total := 0
	for line in lines {
		parts := line.split_nth(' ', 3)
		if parts.len != 3 || parts[2] == '' || '..' in parts[2].split('/') {
			return none
		}
		total += parts[2].len
	}
	return total
}

fn main() {
	all('', '|')
	all('', '')
	all('', 'ab')
	all('a', '|')
	all('|a||b|', '|')
	all('aaaaa', 'aa')
	all('a::b::c::', '::')
	all('::', '::')
	all('Aα猫🙂z', '')
	all('a猫b猫c', '猫')
	line := 'f hash path with spaces'
	println(line.split_nth(' ', 3)[2])
	println(line.split_n(' ', 2).join('|'))
	println(line.split(' ').len)
	key, value := line.split_nth(' ', 2)[0], line.split_nth(' ', 2)[1].split_n(' ', 2)[1]
	println(key + '=' + value)
	mut log := []string{}
	n := 1
	println('a,b,c,d'.split_nth(if n > 0 { ',' } else { ';' }, limit(mut log, n + 1) + n).join(' ') + log[0])
	println(['x=1=2', 'y=3'].map(it.split_nth('=', 2)[1]).join(' '))
	println('\${line.split_nth(' ', 2)[1]}')
	println('a b c'.split_nth(' ', 9223372036854775807).len)
	println('a b c'.split_nth(' ', 2305843009213693953).len)
	println(rows(['f h a/b', 'd h c d']) or { -1 })
	println(rows(['f h a/../b']) or { -1 })
	println(rows(['f h']) or { -1 })
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.split_into_lines() == [
			'-5 1 ',
			'0 1 ',
			'1 1 ',
			'2 1 ',
			'3 1 ',
			'4 1 ',
			'9 1 ',
			'-5 0 ',
			'0 0 ',
			'1 0 ',
			'2 0 ',
			'3 0 ',
			'4 0 ',
			'9 0 ',
			'-5 1 ',
			'0 1 ',
			'1 1 ',
			'2 1 ',
			'3 1 ',
			'4 1 ',
			'9 1 ',
			'-5 1 a',
			'0 1 a',
			'1 1 a',
			'2 1 a',
			'3 1 a',
			'4 1 a',
			'9 1 a',
			'-5 5 /a//b/',
			'0 5 /a//b/',
			'1 1 |a||b|',
			'2 2 /a||b|',
			'3 3 /a/|b|',
			'4 4 /a//b|',
			'9 5 /a//b/',
			'-5 3 //a',
			'0 3 //a',
			'1 1 aaaaa',
			'2 2 /aaa',
			'3 3 //a',
			'4 3 //a',
			'9 3 //a',
			'-5 4 a/b/c/',
			'0 4 a/b/c/',
			'1 1 a::b::c::',
			'2 2 a/b::c::',
			'3 3 a/b/c::',
			'4 4 a/b/c/',
			'9 4 a/b/c/',
			'-5 2 /',
			'0 2 /',
			'1 1 ::',
			'2 2 /',
			'3 2 /',
			'4 2 /',
			'9 2 /',
			'-5 5 A/α/猫/🙂/z',
			'0 5 A/α/猫/🙂/z',
			'1 1 Aα猫🙂z',
			'2 2 A/α猫🙂z',
			'3 3 A/α/猫🙂z',
			'4 4 A/α/猫/🙂z',
			'9 5 A/α/猫/🙂/z',
			'-5 3 a/b/c',
			'0 3 a/b/c',
			'1 1 a猫b猫c',
			'2 2 a/b猫c',
			'3 3 a/b/c',
			'4 3 a/b/c',
			'9 3 a/b/c',
			'path with spaces',
			'f|hash path with spaces',
			'5',
			'f=path with spaces',
			'a b c,dn2',
			'1=2 3',
			'hash path with spaces',
			'3',
			'3',
			'6',
			'-1',
			'-1',
		]
		for valid in [
			"s.split_nth(' ', 2)",
			"s.split_n(' ', 2)",
			"s.replace('a', 'c')",
		] {
			os.write_file(input, "fn main() { s := 'a b' println(${valid}.len) }")!
			build(input, program)!
		}
		for invalid in [
			's.split_nth()',
			"s.split_nth(' ')",
			's.split_nth(2)',
			"s.split_nth(2, ' ')",
			"s.split_nth(' ', ' ')",
			"s.split_nth(' ', 2, 3)",
			"s.split_nth(' ', 2, ' ')",
			"s.split(' ', 2)",
			"s.split_n(' ')",
			"[s].split_nth(' ', 2)",
			"s.replace('a', 2)",
			"s.replace('a')",
		] {
			os.write_file(input, "fn main() { s := 'a b' println(${invalid}.len) }")!
			build(input, program) or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_returned_failure_arms() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_failure_arms_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'nonearm.v')
		program := os.join_path(dir, 'nonearm')
		os.write_file(input, "module main

struct Item {
	n int
}

enum Color {
	red
	green
	blue
}

fn opt(n int) ?int {
	if n > 5 {
		return none
	}
	return n
}

fn res(n int) !int {
	if n > 5 {
		return error('big \${n}')
	}
	return n
}

fn index(args []string) ?int {
	for i, arg in args {
		if arg.starts_with('-') {
			continue
		}
		if arg == 'run' && i + 1 < args.len {
			return if args[i + 1].ends_with('.wasm') { i + 1 } else { none }
		}
		return if arg.ends_with('.wasm') { i } else { none }
	}
	return none
}

fn chain(n int) ?int {
	defer {
		println('left \${n}')
	}
	return if n > 2 { none } else if n == 1 { n * 10 } else { opt(n) }
}

fn never(n int) ?int {
	return if n > 1 { none } else { none }
}

fn color(c Color) ?string {
	return match c {
		.red { 'r' }
		.green { none }
		.blue { 'b' }
	}
}

fn name(s string) !&Item {
	return match s {
		'one' { &Item{1} }
		'two' { error('no \${s}') }
		else { error_with_code('other', 3) }
	}
}

fn list(n int) ?[]string {
	return if n > 1 { ['a', 'b'] } else if n == 1 { [] } else { none }
}

fn both(n int) !int {
	return if n > 1 { res(n) } else if n == 1 { error('one') } else { res(n + 7)! }
}

fn main() {
	println(index(['-g', 'run', 'x.wasm']) or { -1 })
	println(index(['run', 'x.v']) or { -1 })
	println(index(['x.wasm']) or { -1 })
	println(index(['x.v']) or { -1 })
	for n in 0 .. 4 {
		println(chain(n) or { -1 })
		println(never(n) or { -2 })
		if l := list(n) {
			println(l.len)
		} else {
			println('no list')
		}
	}
	for c in [Color.red, .green, .blue] {
		println(color(c) or { 'none' })
	}
	for s in ['one', 'two', 'three'] {
		item := name(s) or {
			println('\${err.msg()} \${err.code()}')
			continue
		}
		println(item.n)
	}
	for n in [0, 1, 2, 9] {
		println(both(n) or {
			println(err.msg())
			-3
		})
	}
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.split_into_lines() == [
			'2',
			'-1',
			'0',
			'-1',
			'left 0',
			'0',
			'-2',
			'no list',
			'left 1',
			'10',
			'-2',
			'0',
			'left 2',
			'2',
			'-2',
			'2',
			'left 3',
			'-1',
			'-2',
			'2',
			'r',
			'none',
			'b',
			'1',
			'no two 0',
			'other 3',
			'big 7',
			'-3',
			'one',
			'-3',
			'2',
			'big 9',
			'-3',
		]
		for valid in [
			'?int { return if n > 1 { n } else { none } }',
			"!int { return if n > 1 { n } else { error('x') } }",
		] {
			os.write_file(input, "fn e(n int) !int { if n > 1 { return error('e') } return n } fn f(n int) ${valid} fn main() { println(1) }")!
			build(input, program)!
		}
		for invalid in [
			"?int { return if n > 1 { 'x' } else { none } }",
			'?int { return if n > 1 { none } }',
			'?int { return if n > 1 { n } else { none } + 1 }',
			'?int { return if n > 1 { n } else { none + 1 } }',
			"?int { return if n > 1 { n } else { error('x') } }",
			'!int { return if n > 1 { n } else { none } }',
			'int { return if n > 1 { n } else { none } }',
			"int { return if n > 1 { n } else { error('x') } }",
			'?int { return e(if n > 1 { n } else { none }) or { 2 } }',
			"?(int, string) { return if n > 1 { n } else { none }, 'x' }",
		] {
			os.write_file(input, "fn e(n int) !int { if n > 1 { return error('e') } return n } fn f(n int) ${invalid} fn main() { println(1) }")!
			build(input, program) or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_borrowed_string_bytes() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_string_bytes_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'bytes.v')
		program := os.join_path(dir, 'bytes')
		os.write_file(input, "module main

fn C.strlen(&char) uint
fn C.open(&char, i32, ...int) i32
fn C.openat(i32, &char, i32, ...int) i32
fn C.close(i32) i32
fn C.write(i32, voidptr, uint) int

struct Dir {
	fd int
}

fn size(p &char) int {
	return int(C.strlen(p))
}

fn open(path string) !Dir {
	fd := C.open(&char(path.str), C.O_RDONLY | C.O_DIRECTORY | C.O_NOFOLLOW, 0)
	if fd < 0 {
		return error('cannot open \${path}')
	}
	return Dir{
		fd: fd
	}
}

fn (d Dir) close() {
	C.close(d.fd)
}

fn main() {
	s := 'hello'
	bytes := s.str
	p := &char(s.str)
	q := voidptr(s.str)
	println(size(p) + size(&char(bytes)) + unsafe { size(&char(q)) + size(&char(&u8(q))) })
	println(size(&char((s + s).str)))
	println(C.write(1, s.str, uint(0)))
	for path in ['/', '/dev/null', '/nope'] {
		if dir := open(path) {
			println('opened \${path}')
			dir.close()
		} else {
			println(err)
		}
	}
	fd := C.openat(C.AT_FDCWD, c'.', C.O_RDONLY | C.O_CLOEXEC)
	println(fd >= 0)
	println(C.close(fd))
	println(int(C.AT_FDCWD))
	println(int(C.O_NOFOLLOW | C.O_DIRECTORY | C.O_CLOEXEC))
	println(int(C.S_IFMT | C.AT_REMOVEDIR))
	println(int(C.S_IFREG + C.S_IFDIR + C.S_IFLNK + C.S_IFIFO))
	println(int(C.S_IRUSR | C.S_IWUSR | C.S_IXUSR))
	println(int(C._SC_PAGESIZE))
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.split_into_lines() == [
			'20',
			'10',
			'0',
			'opened /',
			'cannot open /dev/null',
			'cannot open /nope',
			'true',
			'0',
			'-2',
			'17826048',
			'61568',
			'94208',
			'448',
			'29',
		]
		for valid in ['&char(s.str)', 'unsafe { &char(s.str + 1) }', 'unsafe { &char(q) }'] {
			os.write_file(input, "fn C.strlen(&char) uint fn main() { n := 1 s := 'ab' q := voidptr(s.str) println(C.strlen(${valid})) println(n + s.len) println(isnil(q)) }")!
			build(input, program)!
		}
		for invalid in [
			'&char(n)',
			'&char(1)',
			'&char(s)',
			'&char(q)',
			'&char(s.str + 1)',
			'&char(s.str[0])',
			'&char(&u8(n))',
			'&char(&u8(q))',
		] {
			os.write_file(input, "fn C.strlen(&char) uint fn main() { n := 1 s := 'ab' q := voidptr(s.str) println(C.strlen(${invalid})) println(n + s.len) println(isnil(q)) }")!
			build(input, program) or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_file_status() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_file_status_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'stat.v')
		program := os.join_path(dir, 'stat')
		os.write_file(input, "module main

fn C.open(&char, i32, ...int) i32
fn C.close(i32) i32
fn C.fstat(i32, &C.stat) i32
fn C.lstat(&char, &C.stat) i32
fn C.fchmod(i32, u32) i32
fn C.getuid() u32

pub struct C.stat {
	st_dev           i32
	st_mode          u16
	st_nlink         u16
	st_ino           u64
	st_uid           u32
	st_gid           u32
	st_rdev          i32
	st_atime         i64
	st_atimensec     i64
	st_mtime         i64
	st_mtimensec     i64
	st_ctime         i64
	st_ctimensec     i64
	st_birthtime     i64
	st_birthtimensec i64
	st_size          i64
	st_blocks        i64
	st_blksize       i32
	st_flags         u32
	st_gen           u32
	st_lspare        i32
	st_qspare        [2]i64
}

struct Info {
	folder bool
	mode   u32
	text   string
}

fn info_from(s &C.stat) Info {
	return Info{
		folder: s.st_mode & C.S_IFMT == C.S_IFDIR
		mode:   u32(s.st_mode) & 0o7777
		text:   '\${s.st_dev} \${s.st_ino} \${s.st_nlink} \${s.st_uid} \${s.st_gid} \${s.st_rdev} \${s.st_size}'
	}
}

fn info(path string) !Info {
	mut s := C.stat{}
	if C.lstat(&char(path.str), &s) != 0 {
		return error('nothing at \${path}')
	}
	return info_from(&s)
}

fn uid() int {
	return int(C.getuid())
}

fn add(a u16, b u32) u32 {
	return u32(a) + b
}

fn main() {
	for path in ['/', '/bin/sh', '/dev/null', '/nope'] {
		i := info(path) or {
			println(err)
			continue
		}
		println('\${i.folder} \${i.mode} \${i.text}')
	}
	fd := C.open(c'/bin/sh', C.O_RDONLY, 0)
	mut s := C.stat{}
	println(s.st_mode)
	println(C.fstat(fd, &s))
	before := s
	println('\${s.st_mtime} \${s.st_ctime}')
	println(s.st_birthtime > 0 && s.st_blksize >= 512)
	println(C.lstat(c'/', &s))
	println(s.st_mode & C.S_IFMT != C.S_IFREG && before.st_mode & C.S_IFMT == C.S_IFREG)
	println(u32(s.st_uid) == uid())
	println(C.close(fd))
	println(C.fchmod(-1, 0o700))
	println(C.errno)
	big := u32(0xffffffff)
	minus := -1
	println(big == minus || minus > big)
	println(minus < big && big > uid())
	println(add(65535, 4294901760))
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		mut expected := []string{}
		for path in ['/', '/bin/sh', '/dev/null'] {
			s := os.lstat(path)!
			expected << '${s.mode & 0o170000 == 0o040000} ${s.mode & 0o7777} ${i32(s.dev)} ${s.inode} ${s.nlink} ${s.uid} ${s.gid} ${s.rdev} ${s.size}'
		}
		shell := os.stat('/bin/sh')!
		expected << ['nothing at /nope', '0', '0', '${shell.mtime} ${shell.ctime}', 'true', '0',
			'true', '${os.getuid() == 0}', '0', '-1', '9', 'false', 'true', '4294967295']
		assert run.output.split_into_lines() == expected
		for valid in [
			'u < n',
			'n == u',
			'h & C.S_IFMT',
			'C.fchmod(-1, n)',
			'C.fchmod(-1, 0o600)',
			'set(7)',
			's.st_mode & C.S_IFMT == C.S_IFREG',
		] {
			os.write_file(input, "fn C.fstat(i32, &C.stat) i32 fn C.fchmod(i32, u32) i32 fn set(a u32) u32 { return a }
pub struct C.stat {
	st_dev           i32
	st_mode          u16
	st_nlink         u16
	st_ino           u64
	st_uid           u32
	st_gid           u32
	st_rdev          i32
	st_atime         i64
	st_atimensec     i64
	st_mtime         i64
	st_mtimensec     i64
	st_ctime         i64
	st_ctimensec     i64
	st_birthtime     i64
	st_birthtimensec i64
	st_size          i64
	st_blocks        i64
	st_blksize       i32
	st_flags         u32
	st_gen           u32
	st_lspare        i32
	st_qspare        [2]i64
}
fn main() { mut s := C.stat{} n := 7 u := u32(7) h := u16(7) println(${valid}) println(n + int(u) + int(h) + int(C.fstat(-1, &s))) }")!
			build(input, program)!
		}
		for invalid in [
			's.st_nope',
			'u < -1',
			'-1 < u',
			'h == -1',
			'C.fchmod(-1, -1)',
			"C.fchmod(-1, 'x')",
			'C.fstat(-1, s)',
			'C.fstat(-1, &n)',
			'set(-1)',
			"set('x')",
		] {
			os.write_file(input, "fn C.fstat(i32, &C.stat) i32 fn C.fchmod(i32, u32) i32 fn set(a u32) u32 { return a }
pub struct C.stat {
	st_dev           i32
	st_mode          u16
	st_nlink         u16
	st_ino           u64
	st_uid           u32
	st_gid           u32
	st_rdev          i32
	st_atime         i64
	st_atimensec     i64
	st_mtime         i64
	st_mtimensec     i64
	st_ctime         i64
	st_ctimensec     i64
	st_birthtime     i64
	st_birthtimensec i64
	st_size          i64
	st_blocks        i64
	st_blksize       i32
	st_flags         u32
	st_gen           u32
	st_lspare        i32
	st_qspare        [2]i64
}
fn main() { mut s := C.stat{} n := 7 u := u32(7) h := u16(7) println(${invalid}) println(n + int(u) + int(h) + int(C.fstat(-1, &s))) }")!
			build(input, program) or { continue }
			assert false, 'accepted ${invalid}'
		}
		// The declaration must match the native layout.
		for change in [['st_mode          u16', 'st_mode          u32'], ['st_uid ', 'st_owner '],
			['[2]i64', '[3]i64'], ['st_gen           u32', '']] {
			valid := 'n'
			source := "fn C.fstat(i32, &C.stat) i32 fn C.fchmod(i32, u32) i32 fn set(a u32) u32 { return a }
pub struct C.stat {
	st_dev           i32
	st_mode          u16
	st_nlink         u16
	st_ino           u64
	st_uid           u32
	st_gid           u32
	st_rdev          i32
	st_atime         i64
	st_atimensec     i64
	st_mtime         i64
	st_mtimensec     i64
	st_ctime         i64
	st_ctimensec     i64
	st_birthtime     i64
	st_birthtimensec i64
	st_size          i64
	st_blocks        i64
	st_blksize       i32
	st_flags         u32
	st_gen           u32
	st_lspare        i32
	st_qspare        [2]i64
}
fn main() { mut s := C.stat{} n := 7 u := u32(7) h := u16(7) println(${valid}) println(n + int(u) + int(h) + int(C.fstat(-1, &s))) }"
			os.write_file(input, source.replace_once(change[0], change[1]))!
			build(input, program) or { continue }
			assert false, 'accepted ${change}'
		}
	}
}

fn test_metal_string_split() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_split_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'split')
		os.write_file(input, r"module main

fn show(s string, sep string) {
	parts := s.split(sep)
	println(parts.len)
	println(parts.join('/'))
}

fn main() {
	show('', '|')
	show('a', 'abc')
	show('|a||b|', '|')
	show('aaaaa', 'aa')
	show('a::b:', '::')
	show('a猫b猫', '猫')
	show('', '')
	show('Aα猫🙂', '')
	println('\xff\xc2a\xe0\x80\x80\xf4\x90\x80\x80'.split('').len)
	text := 'a::b,c'
	println(text.split(':' + ':')[1].split(',').join('|'))
	println(text)
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output == '1\n\n1\na\n5\n/a//b/\n3\n//a\n2\na/b:\n3\na/b/\n0\n\n4\nA/α/猫/🙂\n10\nb|c\na::b,c\n'
		for invalid in ["'a'.split()", "'a'.split(2)", "'a'.split('a', 'b')", "['a'].split('|')"] {
			os.write_file(input, 'fn main() { println(${invalid}.len) }')!
			build(input, program) or { continue }
			assert false, 'accepted ${invalid}'
		}
		os.mkdir(os.join_path(dir, 'os'))!
		os.write_file(os.join_path(dir, 'os', 'os.v'), 'module os\npub fn real_path(path string) string { return path }')!
		check := launcher_function('shared_test_compiler.v', 'shared_test_compiler_path_is_vlib')!
		os.write_file(input, "module main
import os
${check}
fn main() {
	println(shared_test_compiler_path_is_vlib('@vlib|@vmodules', '/lib'))
	println(shared_test_compiler_path_is_vlib('/lib', '/lib'))
	println(shared_test_compiler_path_is_vlib('@vmodules|@vlib', '/lib'))
	println(shared_test_compiler_path_is_vlib('@vlib|', '/lib'))
	println(shared_test_compiler_path_is_vlib('', '/lib'))
}
")!
		build(input, program)!
		paths := os.exec([program])
		assert paths.exit_code == 0, paths.output
		assert paths.output == 'true\ntrue\nfalse\nfalse\nfalse\n'
	}
}

fn test_metal_string_array_join_and_sort() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_string_array_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'string_array')
		os.write_file(input, "module main

fn glue(s string) string {
	return s + '|'
}

fn paths(roots []string, sep string) string {
	return '@vlib|' + roots.join(glue(sep))
}

fn order(mut items []string) {
	items.sort()
}

fn main() {
	mut roots := []string{}
	roots.sort()
	println(paths(roots, '-'))
	roots << 'one'
	roots.sort()
	println(paths(roots, '-'))
	roots << ''
	roots << 'two'
	println(paths(roots, '-'))
	println(roots.join(''))
	println(['', '猫', ''].join('é'))
	println(['a', 'b'].join(['', ''].join('::')).len)
	println(roots.len)
	roots.sort()
	println(roots.join('|'))
	mut names := ['zz', 'aa', 'a', 'aa', 'z', '', 'é', '猫', 'aab']
	order(mut names)
	println(names.join(','))
	names.sort()
	println(names.join(','))
}
")!
		build(input, program)!
		result := os.exec([program])
		assert result.exit_code == 0, result.output
		assert result.output.split_into_lines() == ['@vlib|', '@vlib|one', '@vlib|one-|-|two',
			'onetwo', 'é猫é', '4', '3', '|one|two', ',a,aa,aa,aab,z,zz,é,猫',
			',a,aa,aa,aab,z,zz,é,猫']
		for invalid in ["a := ['x'] a.sort()", 'mut a := [1] a.sort()', "println(['a'].join(1))",
			"println([1].join(','))", "println(['a'].join())", "println(['a'].join(',', '.'))"] {
			os.write_file(input, 'fn main() { ${invalid} }')!
			build(input, program) or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_or_block_statements() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_or_block_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'fallback')
		os.write_file(input, r"module main

fn find(ok bool) ?string {
	if ok { return 'found' }
	return none
}

fn read(n int) !int {
	if n < 0 { return error_with_code('missing', 7) }
	return n
}

fn nested(first bool, second bool) string {
	return find(first) or {
		find(second) or {
			eprintln('no source 100%')
			exit(3 + 4)
		}
	}
}

fn recovered(n int) int {
	return 50 + read(n) or {
		eprintln(err.msg())
		return err.code() + 1
	}
}

fn lookup(a []string, i int) string {
	return a[i] or { return 'absent' }
}

fn maybe(n int) ?int {
	return read(n) or { return none }
}

fn check(ok bool) {
	value := find(ok) or { return }
	println(value)
}

fn action(ok bool) ! {
	if !ok { return error('bad') }
}

fn relay(n int) !int {
	x := read(n) or { return err }
	return x
}

fn main() {
	read(-1) or { println(err.code() + 10) }
	action(true) or { exit(99) }
	action(false) or { eprintln('action ${err.msg()}') }
	println(relay(-1) or { err.code() })
	println('x=y=z'.all_after('='))
	println(nested(true, false))
	println(nested(false, true))
	println(recovered(0))
	println(recovered(-1))
	println(lookup(['first'], 1))
	println(lookup(['first'], 0))
	println(maybe(-2) or { 21 })
	println(maybe(0) or { 22 })
	check(false)
	check(true)
	println(nested(false, false))
}
")!
		build(input, program)!
		mut child := os.new_process(program)
		child.set_redirect_stdio()
		child.run()
		child.wait()
		stdout := child.stdout_slurp()
		stderr := child.stderr_slurp()
		child.close()
		assert child.code == 7
		assert stdout == '17\n7\ny=z\nfound\nfound\n50\n8\nabsent\nfirst\n21\n0\nfound\n'
		assert stderr == 'action bad\nmissing\nno source 100%\n'
		for invalid in ['exit(true)', 'return true', 'return', 'eprintln(err.msg())', 'eprintln(1, 2)',
			'exit(7) 42'] {
			os.write_file(input, "fn get() !int { return error('missing') }
fn choose() int { return get() or { ${invalid} } }
fn main() { println(choose()) }")!
			build(input, program) or { continue }
			assert false, 'accepted ${invalid} in an or expression'
		}
	}
}

fn test_metal_guarded_return_in_void_fallback() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_guarded_return_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'guarded')
		os.write_file(input, r"module main

fn action(fail bool) ! {
	if fail { return error('failed') }
}

fn explain(fail bool, report bool) []string {
	action(fail) or {
		if report {
			return [err.msg()]
		}
	}
	return []
}

fn describe(fail bool, quiet bool) string {
	action(fail) or {
		if quiet { return 'quiet' }
		return err.msg()
	}
	return 'ok'
}

fn stop(report bool) {
	action(true) or {
		if report { return }
	}
	println('continue')
}

fn main() {
	println(explain(false, true).len)
	println(explain(true, false).len)
	println(explain(true, true)[0])
	println(describe(false, false))
	println(describe(true, true))
	println(describe(true, false))
	stop(true)
	stop(false)
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output == '0\n0\nfailed\nok\nquiet\nfailed\ncontinue\n'
		for invalid in ['if true { return false }', 'if 1 { return 1 }', 'if true { return [] }'] {
			os.write_file(input, "fn action() ! { return error('failed') }
fn check() int { action() or { ${invalid} } return 0 }
fn main() { println(check()) }")!
			build(input, program) or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_cleanup_calls_in_or_blocks() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_cleanup_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'cleanup')
		os.write_file(input, r"module main

struct Stage {
	path string
}

fn install(ok bool) ! {
	if !ok { return error_with_code('install', 17) }
}

fn remove(path string) ! {
	println(path)
	return error('cleanup')
}

fn (s Stage) close() {
	println(s.path)
}

fn publish(ok bool, path string) ! {
	install(ok) or {
		remove(path) or {}
		return error('failed: ${err.msg()}')
	}
}

fn number() !int {
	return error_with_code('number', 8)
}

fn recover_number() int {
	return 10 + number() or {
		remove('retry') or { println(err.msg()) }
		err.code()
	}
}

fn finish() ! {
	println('done')
}

fn main() {
	publish(true, 'skipped') or { println('unexpected') }
	publish(false, 'staged') or { println(err.msg()) }
	println(recover_number())
	s := Stage{path: 'closed'}
	install(false) or {
		remove('nested') or {
			println(err.msg())
			s.close()
		}
		println(err.code())
		finish() or {}
	}
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output == 'staged\nfailed: install\nretry\ncleanup\n18\nnested\ncleanup\nclosed\n17\ndone\n'
		for invalid in ['cleanup() or {}', 'cleanup()', '1 + cleanup() or {}',
			'println(cleanup() or {})', 'return cleanup() or {}'] {
			os.write_file(input, "fn cleanup() ! {}
fn read() !int { return error('missing') }
fn choose() int { return read() or { ${invalid} } }
fn main() { println(choose()) }")!
			build(input, program) or { continue }
			assert false, 'accepted ${invalid} as an or value'
		}
	}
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
			'fn pair() (int, int) { return 1, 2 } fn main() { a, b, c := pair() }',
			'fn triple() (int, int, int) { return 1, 2, 3 } fn main() { a, b := triple() }',
			'fn pair() !(int, int) { return 1, 2 } fn main() { a, b := pair() }',
			'fn f(x ...int) {} fn main() { f(...[1], 2) }',
			'fn f(x ...int) {} fn main() { f(...1) }',
			'fn f(x ...int) {} fn main() { f(true) }',
			'fn f(x int, y ...int) {} fn main() { f() }',
			'fn f(x ...int, y int) {} fn main() {}',
			'type Bytes = []u8 fn main() { a := Bytes([1, 2]) }',
			'type Bytes = []u8 fn main() { a := Bytes(1) }',
			'fn main() { if a := 1 { println(a) } }',
			'fn main() { e := ?IError(none) println(e.msg()) }',
			'fn main() { e := ?IError(none) if x := e {} println(x.msg()) }',
			'fn main() { mut e := ?IError(none) e = 1 }',
			'fn f() !int { return 1 } fn use(cb fn () int) {} fn main() { use(f) }',
			'fn f() ?int { return 1 } fn use(cb fn () !int) {} fn main() { use(f) }',
			'fn use(cb fn () !int) int { return cb() } fn main() {}',
			'type Handler = fn (string) fn use(f Handler) {} fn cb(n int) {} fn main() { use(cb) }',
			'fn f(a [2]int) {} fn main() { f([1, 2, 3]!) }',
			'fn f(a [2]int) {} fn main() { f([1, 2]) }',
			'fn main() { mut a := [1, 2]! a << 3 }',
			'enum Bad { a = missing } fn main() {}',
			'enum Bad { a = 2147483647 b } fn main() {}',
			'enum Bad { a = 1 a = 2 } fn main() {}',
			"fn C.atoi(&char) int fn main() { println(C.atoi('123')) }",
			r'fn main() { $if (macos && arm64 { println(1) } }',
			'module main\n#flag @VEXEROOT/../bad.o\nfn main() {}',
			'module main\n#flag @VEXEROOT/input.c\nfn main() {}',
			'module main\n#flag @VEXEROOT/input.o -flag\nfn main() {}',
			'fn consume(p &i64) {} fn wrong(p &u64) { consume(p) } fn main() {}',
			'const C.memory_order_relaxed u32 fn main() {}',
			'const C.unknown_memory_order i32 fn main() {}',
			'module main\n#flag darwin @VEXEROOT/../bad.a\nfn main() {}',
			'module main\n#flag darwin @VEXEROOT/input.a -flag\nfn main() {}',
			'module main\n#flag darwin @VEXEROOT/../bad.o\nfn main() {}',
			'module main\n#flag darwin @VEXEROOT/input.c\nfn main() {}',
			'module main\n#flag darwin @VEXEROOT/input.o -flag\nfn main() {}',
			'struct Plain {} fn f() IError { return Plain{} } fn main() {}',
			'struct Bad { Error } pub fn (b Bad) msg() int { return 0 } fn f() ! { return Bad{} } fn main() {}',
			'fn f(n int) int { return n } fn g(cb fn (string) int) {} fn main() { g(f) }',
			'fn f() int { return 1 } fn g(cb fn ()) {} fn main() { g(f) }',
			'fn f() int { return 1 } fn main() { cb := f println(cb(1)) }',
			'struct S {} fn (mut s S) reset() {} fn main() { s := S{} s.reset() }',
			'fn C.first() &C.File fn C.close(fd &C.Dir) int fn main() { C.close(C.first()) }',
			"const flags = {'a': true, 'b': 1} fn main() {}",
			"const items = ['a', 1] fn main() {}",
			"const n = 1 const items = ['a', n] fn main() {}",
			'struct Bad { size int = flag() } fn flag() bool { return true } fn main() {}',
			"fn main() { mut m := map[string]u32{} m['x'] = 'bad' }",
			"fn main() { m := map[string][]int{} println(m['x'] or { 'bad' }) }",
			"fn main() { mut m := map[string][]int{} m['x'] = ['bad'] }",
			'fn bad(' + []string{len: 33, init: 'a${index} int'}.join(',') + ') {} fn main() {}',
			'struct Item {} fn main() { mut items := []&Item{} items << Item{} }',
			"fn main() { mut m := map[int]bool{} m['x'] = true }",
			'fn main() { m := map[string]int{} println(m[2]) }',
			'fn main() { mut m := map[u32]int{} m[4294967296] = 1 }',
			'struct Foo {} struct Bar {} struct State { foo &Foo = &Bar{} } fn main() {}',
			'struct Item {} fn main() { mut x := ?Item(none) x = 1 }',
			'struct Item {} fn main() { x := ?Item(none) y := x or { 1 } }',
			'struct Item {} fn main() { x := ?Item(none) println(x.value) }',
			'fn main() { ch := chan bool{} ch <- 2 }',
			'fn main() { mut m := map[u64]chan bool{} m[u64(9)] = chan int{} }',
			'fn main() { ch := chan int{cap: false} }',
			'fn main() { n := 1 println(<-n) }',
			'fn worker() {} fn main() { job := spawn worker() println(job.wait()) }',
			'fn worker() !int { return 1 } fn main() { job := spawn worker() }',
			'fn worker(mut a []int) {} fn main() { mut a := [1] spawn worker(mut a) }',
			'fn worker(n int) {} fn main() { spawn worker() }',
			'fn main() { spawn unknown() }',
			"fn main() { vals := [2]string{} vals[1] = 'bad' }",
			'fn main() { mut vals := [2]string{} vals[0] = 3 }',
			'fn main() { mut vals := [2]u16{} vals[0] = 65536 }',
			'fn main() { ptrs := [4096]voidptr{} }',
			'type Value = int | int fn main() {}',
			'type Value = int | string fn main() { v := Value(true) }',
			'type Value = int | string fn main() { m := map[int]Value{} v := m[0] }',
			'enum Mode { a b } fn main() { match Mode.a { .a {} } }',
			'enum Mode as u8 { a = -1 } fn main() {}',
			'enum Mode as u8 { a = 255 b } fn main() {}',
			'fn item() int { return 1 } const items = [item(), true] fn main() {}',
			'type Value = int | string fn main() { v := Value(1) println(v is bool) }',
			'type Value = int | string fn main() { v := Value(1) println(v as bool) }',
			'type Value = int | string fn main() { v := Value(1) match v { int {} } }',
			'type Value = int | string fn main() { v := Value(1) match v { int {} int {} else {} } }',
			'type Value = int | string fn main() { v := Value(1) match v { else {} int {} } }',
			'type Value = int | string fn main() { v := Value(1) if v is int {} println(v + 1) }',
			'type Value = int | string fn main() { v := Value(1) if v is int || v > 0 {} }',
			'type Value = int | string fn main() { v := Value(1) x := match v { int { 1 } else { true } } }',
			'interface Task { run() run() } fn main() {}',
			'interface Task { run() } struct Work {} fn main() { x := Task(Work{}) }',
			'interface Task { run() } struct Work {} fn (mut w Work) run() {} fn main() { x := Task(Work{}) }',
			'interface Task { run() int } struct Work {} fn (w Work) run() !int { return 1 } fn main() { x := Task(Work{}) }',
			'interface Task { run() int } struct Work {} fn (w Work) run() bool { return true } fn main() { x := Task(Work{}) }',
			'interface Task { run(n int) } struct Work {} fn (w Work) run(n string) {} fn main() { x := Task(Work{}) }',
			'interface Task { run() } fn f(t Task) { t.missing() } fn main() {}',
			'interface Task { run() } fn main() { x := Task(3) }',
			'interface Task { run() } fn f(t Task) { t.run(1) } fn main() {}',
			'interface Task { mut: run() } fn f(t Task) { t.run() } fn main() {}',
			'interface Task { mut: @[unsafe] run() } fn f(mut t Task) { t.run() } fn main() {}',
			'interface Task { mut: run() } struct Work {} @[unsafe] fn (mut w Work) run() {} fn main() { mut t := Task(Work{}) }',
			'interface Task { mut: run() mut: next() } fn main() {}',
			'interface Task { mut: } fn main() {}',
			'interface Task { @[unsafe] } fn main() {}',
			'interface Task { mut: run(n int) } struct Work {} fn (mut w Work) run(mut n int) {} fn main() { mut t := Task(Work{}) }',
			"const values = {'a': ['x'], 'b': [2]} fn main() {}",
			"const values = {'a': ['x'], 'b': 'x'} fn main() {}",
			'module main\n#flag @VMODROOT/../bad.c\nfn main() {}',
			'module main\n#flag @VMODROOT/input.c -flag\nfn main() {}',
			'module main\n#insert "@VEXEROOT/vlib/v/driver/native_object_cache.h"\nfn C.v_native_object_cache_publish(int) i32 fn main() {}',
			'module main\n#insert "@VEXEROOT/../bad.h"\nfn main() {}',
			'module main\n#insert "@VEXEROOT/bad.h" -flag\nfn main() {}',
			'module main\n#insert "@VEXEROOT/bad.c"\nfn main() {}',
			'struct Pair {} fn (a Pair) == (b Pair) int { return 1 } fn main() {}',
			'struct Pair {} fn (a Pair) == (b int) bool { return true } fn main() {}',
			'fn main() { n := ?int(true) }',
			'fn main() { n := ?string(42) }',
			'fn bad(buffer array) {} fn main() {}',
			'fn main() { println(1__234) }',
			'fn main() { println(123_) }',
			'fn main() { println(u64(0x_1)) }',
			'fn main() { println(u64(0x1__2)) }',
			'fn main() { println(u64(0x1_)) }',
			'fn main() { println(u64(0o_1)) }',
			'fn main() { println(u64(0o7__5)) }',
			'fn main() { println(u64(0o7_)) }',
			'fn main() { println(u64(0o7_8)) }',
			'fn main() { println(u64(0x1_0000_0000_0000_0000)) }',
			'struct C.timespec { tv_sec i32 tv_nsec int } fn main() {}',
			'struct C.tm { tm_sec i32 } fn main() {}',
			'struct C.timeval { tv_sec i64 tv_usec i64 } fn main() {}',
			'struct C.mach_timebase_info_data_t { denom u32 numer u32 } fn main() {}',
			'fn main() { t := C.tm{} println(t.tm_zone) }',
			'fn main() { t := C.tm{tm_mday: true} }',
			'fn main() { mut t := C.timeval{} t.tv_usec = 1 }',
			'fn C.bad(C.tm) fn main() {}',
			'fn C.bad(&C.tm) fn main() { t := C.timeval{} C.bad(&t) }',
			'fn main() { t := C.timespec{0} }',
			'fn main() { t := C.timespec{0, true} }',
			'@[if race ?] fn bad() int { return 1 } fn main() {}',
			'@[if race ? || vrace] fn bad() {} fn main() {}',
			'@[if race ? ||] fn bad() {} fn main() {}',
			'fn C.bad(fd i32, n ...int) fn main() { C.bad(1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17) }',
			'struct C.Bad { a [0]char } fn main() {}',
			'struct C.Bad { a [2]string } fn main() {}',
			'fn C.use(&&char) fn main() { a := []&char{} C.use(a) }',
			'fn C.first() &C.File fn main() { println(C.first().len) }',
			'fn init(n int) {} fn main() {}',
			'struct Box[T] { x T } fn main() { b := Box{ x: 1 } }',
			'struct Box[T] { x T } fn main() { b := Box[int, int]{ x: 1 } }',
			'struct Box[T] { x T } fn main() { b := Box[Missing]{} }',
			'struct Box[T] { x T } fn main() { b := Box[int]{ x: true } }',
			'struct Box[T] { x T } fn f(x Box[int]) {} fn main() { f(Box[bool]{}) }',
			'struct Pair[T, T] {} fn main() {}',
			'struct Box[T] { x T } fn (b Box[T]) get() T { return b.x } fn main() { b := Box[int]{} println(b.get()) }',
			'fn f[K, V]() {} fn main() { f[int, int]() }',
			'struct Box[T] {} fn make_box[T]() Box[T] { return Box[T]{} } fn main() { b := make_box[int]() }',
			'struct Box[T] { x []T ] fn main() {}',
			'const bits = 32 fn main() { println(u32(1) << bits) }',
			'fn main() { bits := true println(1 << bits) }',
			'fn id[T](x T) T { return x } fn main() { println(id[int](true)) }',
			'fn id[T](x T) T { return x } fn main() { println(id(1)) }',
			'fn id[T](x T) T { return x } fn main() { println(id[Missing](1)) }',
			'type Amount = uint | int fn read[T Amount](x T) T { return x } fn main() { println(read[u64](u64(1))) }',
			'type Amount = u64 | int fn read[T Amount](x T) T { return x } fn main() { println(read[uint](uint(1))) }',
			'type Amount = int | i64 fn read[T Amount](x T) T { return x } fn main() { println(read[isize](isize(1))) }',
			'type Amount = f32 | f64 fn read[T Amount](x T) T { return x } fn main() { println(read[int](1)) }',
			"type Amount = int | f32 fn read[T Amount](x T) T { return x } fn call[T](x T) T { return read[T](x) } fn main() { println(call[string]('text')) }",
			'fn unused[T Missing](x T) T { return x } fn main() {}',
			'struct Amount {} fn unused[T Amount](x T) T { return x } fn main() {}',
			'type Amount = isize | isize fn main() {}',
			'type Amount = uint | uint fn main() {}',
			'type Amount = int | i64 fn main() { x := Amount(isize(1)) }',
			'type Amount = int | f64 fn main() { x := Amount(f32(1.0)) }',
			'type Amount = uint | int fn main() { x := Amount(u64(1)) }',
			'fn bad[T](x T) T { return false } fn main() { println(bad[int](1)) }',
			'fn bad[T](x T) T { return missing() } fn main() { println(bad[int](1)) }',
			'enum Bad { x = C.unknown } fn main() {}',
			'struct Loop { Loop } fn main() {}',
			'struct Outer { Inner } struct Inner { Outer } fn main() {}',
			'struct Bad { n int = missing } fn main() {}',
			'fn main() { println(u32(1) << 32) }',
			'fn main() { println(u64(1) << 64) }',
			'fn C.test(&i32) fn main() { mut a := u64(0) C.test(&a) }',
			'fn bad(pt ...voidptr) {} fn main() { bad(...[1, 2]) }',
			"fn bad(pt ...voidptr) {} fn main() { bad('unexpected') }",
			'fn C.test(&i32) fn main() { a := [2]i32{} C.test(&a[0]) }',
			'fn init() {} fn main() { init() }',
			'fn main() { a := [2]u8{} p := unsafe { voidptr(&a[0]) } }',
			'fn main() { a := [2]u64{} p := &a[0] }',
			'fn main() { p := unsafe { voidptr(1) } }',
			'__global a = [2]u64{} fn main() {}',
			'@[has_globals] module main __global a [131073]u8 fn main() {}',
			'@[aligned: 0] struct Bad {} fn main() {}',
			'@[aligned: 12] struct Bad {} fn main() {}',
			'@[aligned: 8192] struct Bad {} fn main() {}',
			'@[aligned: 32] fn main() {}',
			'struct Loop { slots [1]Loop } fn main() {}',
			'union Empty {} fn main() {}',
			'union Bad { text string } fn main() {}',
			'union Bad { x u8 = 1 } fn main() {}',
			'union Bad { x int x u32 } fn main() {}',
			'union Bad { x bool y u64 } fn main() { v := Bad{x: true, y: u64(1)} }',
			'union Bits { x u8 } fn main() { mut b := Bits{} b.x = u8(1) }',
			'union Bits { mut: x u8 } fn main() { b := Bits{} b.x = u8(1) }',
			'union Bits { x u8 } fn main() { b := Bits{x: true} }',
			'union Bits { x u8 } fn main() { b := Bits{} println(b.y) }',
			r'fn bad[T]() { $if T is Unknown { println(1) } } fn main() { bad[int]() }',
			r'fn bad[T]() { $if U is int { println(1) } } fn main() { bad[int]() }',
			'struct Bad { ptr &u32 = nil } fn main() {}',
			'struct Bad { ptr voidptr = nil } fn main() {}',
			'struct Item {} fn main() { a := [4097]Item{} }',
			'struct Item {} struct Other {} fn main() { mut a := [2]Item{} a[1] = Other{} }',
			'struct Item {} fn main() { a := [2]Item{} p := &a[0] }',
			'const bits = 18 const count = 1 << bits fn main() { a := [count]int{} }',
			'const count = 3 << 16 fn main() { a := [count]int{} }',
			'const bits = 33 fn main() { println(u32(1) >> (32 - bits)) }',
			'const bits = 0 fn main() { println(u64(1) >> (64 - bits)) }',
			'struct Item { n int } fn main() { a := [2]Item{} p := unsafe { &a[0].n } }',
			'const n = 0 fn main() { a := [n]int{} }',
			'const n = 131073 fn main() { a := [n]int{} }',
			'fn main() { a := [missing]u8{} }',
			'fn main() { a := i8(-129) }',
			'fn main() { a := i8(128) }',
			'@[has_globals] module main __global a [2]u8 fn main() { a[1] = 256 }',
			'@[has_globals] module main __global a bool fn main() { a = 1 }',
			'@[has_globals] module main __global a int fn main() { a[0] = 1 }',
			'const a = [1, 2] fn main() { a[0] = 1 }',
			"fn C.open(s &char, flags i32, mode ...int) i32 fn main() { C.open(c'.', 0, true) }",
			'fn C.ioctl(fd i32, request u64, args ...voidptr) i32 fn main() { C.ioctl(0, u64(1), 42) }',
			'fn C.atomic_load_ptr(voidptr) int fn main() {}',
			'fn C.atomic_store_ptr(voidptr, int) fn main() {}',
			'@[typedef] struct VRecord {} fn main() {}',
			'struct C.Opaque { x int } fn main() { value := C.Opaque{} }',
			'struct C.Opaque { x int } fn C.first() &C.Opaque fn main() { println(C.first().x) }',
		] {
			os.write_file(input, source)!
			build(input, program) or { continue }
			assert false, 'unexpected success for ${source}'
		}
	}
}

fn test_metal_required_fields_and_c_pointer_defaults() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_required_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		lib := os.join_path(@VMODROOT, 'vlib', 'time')
		src := os.read_file(os.join_path(lib, 'zoneinfo.c.v'))!
		types := os.read_file(os.join_path(lib, 'zoneinfo_types.v'))!
		signature := types.split_into_lines().filter(it.starts_with('pub type ZoneinfoLoaderFn'))
		assert signature.len == 1
		input := os.join_path(dir, 'main.c.v')
		program := os.join_path(dir, 'required')
		channels := os.read_file(os.join_path(@VMODROOT, 'vlib', 'sync', 'channels.c.v'))!
		subscription := source_block(channels, 'struct Subscription')!
		// Exercise required fields on both sides of the 32-field boundary.
		padding := []string{len: 31, init: 'padding${index} int'}.join('\n')
		decl := 'module main\n' + signature[0] + '\n' + source_block(src, 'struct ZoneinfoLoaderNode')! + subscription + '
struct Semaphore {}
struct Pair {
	node ZoneinfoLoaderNode @[required]
	${padding}
	value int @[required]
}
fn load(name string) ![]u8 {
	return [u8(42)]
}
'
		os.write_file(input, decl + '
fn main() {
	pair := Pair{value: 3, node: ZoneinfoLoaderNode{loader: load}}
	println(pair.value)
	println(pair.node.next == unsafe { nil })
	sub := Subscription{}
	println(sub.state == unsafe { nil })
	println(sub.prev == unsafe { nil })
}
')!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '3\ntrue\ntrue\ntrue'
		for expr in ['ZoneinfoLoaderNode{}', 'Pair{value: 3}',
			'Pair{node: ZoneinfoLoaderNode{loader: load}}', 'Pair{value: 3, node: ZoneinfoLoaderNode{}}'] {
			os.write_file(input, decl + 'fn main() { x := ${expr} }')!
			build(input, program) or { continue }
			assert false, 'missing required field in ${expr}'
		}
		plain := os.join_path(dir, 'plain.v')
		os.write_file(plain, 'struct Node { next &Node = nil } fn main() {}')!
		build(plain, program) or { return }
		assert false, 'accepted bare nil outside a .c.v file'
	}
}

fn test_metal_builtin_channel_state() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_chanstate_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'states')
		src := os.read_file(os.join_path(@VMODROOT, 'vlib', 'sync', 'channels.c.v'))!
		mut wrappers := 'module main\n'
		for name in ['try_push', 'try_push_priv', 'pop', 'try_pop', 'try_pop_priv'] {
			wrappers += source_block(src, 'fn (mut ch Channel) ${name}(')!
		}
		// Keep the real wrappers and control the transaction results in the two helpers.
		os.write_file(input, wrappers + '
struct Channel {
mut:
	state ChanState = .not_ready
}

fn (mut ch Channel) try_push_impl(src voidptr, no_block bool) ChanState {
	if no_block { return ch.state }
	return .closed
}
fn (mut ch Channel) try_pop_impl(dest voidptr, no_block bool) ChanState {
	if no_block { return ch.state }
	return .success
}
fn maybe(block bool) ?ChanState {
	if block { return none }
	return ChanState.success
}
fn code(state ChanState) int {
	return match state {
		.success { 10 }
		.not_ready { 20 }
		.closed { 30 }
	}
}
fn main() {
	mut ch := Channel{}
	println(int(ChanState.success))
	println(int(ChanState.not_ready))
	println(int(ChanState.closed))
	println(code(.success))
	println(code(ch.try_push(unsafe { nil })))
	ch.state = .closed
	println(code(ch.try_pop(unsafe { nil })))
	println(ch.pop(unsafe { nil }))
	println(ch.state == ChanState.closed)
	println((maybe(true) or { ChanState.closed }) == .closed)
	queue := chan ChanState{cap: 1}
	queue <- ChanState.not_ready
	result := <-queue
	println(result == .not_ready)
}
')!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		// Use the host V compiler's builtin ordinals as the reference.
		assert run.output.trim_space().split_into_lines() == [
			int(ChanState.success).str(),
			int(ChanState.not_ready).str(),
			int(ChanState.closed).str(),
			'10',
			'20',
			'30',
			'true',
			'true',
			'true',
			'true',
		]
		for source in [
			'fn main() { v := ChanState.missing }',
			'fn f() ChanState { return .missing } fn main() {}',
			'fn f() ChanState { return 0 } fn main() {}',
			'enum Other { closed } fn f() ChanState { return Other.closed } fn main() {}',
			'fn main() { match ChanState.closed { .success {} .closed {} } }',
			'fn main() { match ChanState.closed { .closed {} .closed {} else {} } }',
			'fn main() { s := ChanState.closed s.missing() }',
		] {
			os.write_file(input, source)!
			build(input, program) or { continue }
			assert false, 'unexpectedly accepted ${source}'
		}
	}
}

fn test_metal_rune_field_defaults() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_rune_field_defaults_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'app')
		io_dir := os.join_path(@VMODROOT, 'vlib', 'io')
		src := os.read_file(os.join_path(io_dir, 'buffered_reader.v'))!
		os.write_file(input, 'module main\n@[params]\n' +
			source_block(src, 'pub struct BufferedReadLineConfig {')! + '
struct Limits {
	last u8 = `ÿ`
	code int = `Ā`
}
fn main() {
	cfg := BufferedReadLineConfig{}
	println(cfg.delim)
	println(cfg.max_len)
	limits := Limits{}
	println(limits.last)
	println(limits.code)
}
')!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '10\n0\n255\n256'
		os.write_file(input, 'struct Bad { value u8 = `Ā` } fn main() { println(Bad{}.value) }')!
		build(input, program) or {
			assert err.msg().contains('integer literal out of range'), err.msg()
			return
		}
		assert false, 'unexpectedly truncated a rune default'
	}
}

fn test_metal_integer_constant_field_defaults() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_waiter_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'waiter')
		src := os.read_file(os.join_path(@VMODROOT, 'vlib', 'sync', 'channels.c.v'))!
		scanning := src.split_into_lines().filter(it.starts_with('const select_state_scanning ='))
		assert scanning.len == 1
		os.write_file(input, 'module main\n' + scanning[0] + '\n' +
			source_block(src, 'struct SelectWaiter')! + '
struct Semaphore {}
struct Bounds {
	low i16 = lower
	high u64 = upper
}
const lower = i16(-42)
const upper = u64(4294967297)
fn main() {
	waiter := &SelectWaiter{}
	println(waiter.state)
	println(waiter.state == select_state_scanning)
	bounds := Bounds{}
	println(bounds.low)
	println(bounds.high)
}
')!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '4294967295\ntrue\n-42\n4294967297'
		for decl in ['const x = i32(-1)', 'const x = u64(1)', 'fn x() u32 { return u32(1) }', ''] {
			os.write_file(input, '${decl}\nstruct Bad { value u32 = x } fn main() {}')!
			build(input, program) or { continue }
			assert false, 'unexpectedly accepted ${decl}'
		}
	}
}

fn test_metal_subscription_links() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_links_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.c.v')
		program := os.join_path(dir, 'queue')
		channels := os.read_file(os.join_path(@VMODROOT, 'vlib', 'sync', 'channels.c.v'))!
		decl := 'module main\n' + source_block(channels, 'struct Subscription')! +
			source_block(channels, 'fn append_subscription(')!
		os.write_file(input, decl + '
struct Semaphore {}
struct Queue {
mut:
	head &Subscription = nil
}
fn main() {
	queue := &Queue{}
	first := &Subscription{index: u32(1)}
	second := &Subscription{index: u32(2)}
	third := &Subscription{index: u32(3)}
	unsafe {
		append_subscription(&queue.head, first)
		append_subscription(&queue.head, second)
		append_subscription(&queue.head, third)
		println(queue.head.index)
		println(queue.head.nxt.index)
		println(queue.head.nxt.nxt.index)
		println(third.nxt == nil)
		println(first.prev == voidptr(&queue.head))
		println(second.prev == voidptr(&first.nxt))
		link := &&Subscription(second.prev)
		println((*link).index)
		*link = third
		println(first.nxt.index)
	}
}
')!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '1\n2\n3\ntrue\ntrue\ntrue\n2\n3'
		for body in [
			'p := &node.nxt',
			'unsafe { p := &&Subscription(1) }',
			'unsafe { p := &&Subscription(node) }',
			'unsafe { p := &node.nxt accept_other(p) }',
			'unsafe { x := &Frozen{} p := &x.head }',
			'unsafe { x := &Frozen{} x.head = node }',
			'node.nxt = node',
			'unsafe { p := &node.index }',
			'unsafe { p := &node.prev }',
			'unsafe { p := &node.nxt *p = &Semaphore{} }',
			'unsafe { p := &node.nxt *p = p }',
			'unsafe { value := Subscription{} p := &value.nxt }',
			'unsafe { p := &node.nxt append_subscription(p, &Semaphore{}) }',
			'unsafe { p := &node.nxt println(*p == 1) }',
			'p := unsafe { &node.nxt } *p = node',
			'p := unsafe { &node.nxt } v := *p',
		] {
			os.write_file(input, decl + '
struct Semaphore {}
struct Frozen { head &Subscription = nil }
fn accept_other(p &&Semaphore) {}
fn main() { node := &Subscription{} ${body} }
')!
			build(input, program) or { continue }
			assert false, 'unexpectedly accepted ${body}'
		}
	}
}

fn test_metal_channel_atomic_slots() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_atomic_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.c.v')
		program := os.join_path(dir, 'channel')
		lib := os.join_path(@VMODROOT, 'vlib', 'sync')
		channels := os.read_file(os.join_path(lib, 'channels.c.v'))!
		atomics := os.read_file(os.join_path(lib, 'stdatomic', '1.declarations.c.v'))!
		signatures := atomics.split_into_lines().filter(it.starts_with('fn C.atomic_load_ptr(')
			|| it.starts_with('fn C.atomic_store_ptr('))
		assert signatures.len == 2
		decl := 'module main\n@[noalloc]\n' + signatures.join('\n@[noalloc]\n') + '\n' +
			source_block(channels, 'struct Subscription')! +
			source_block(channels, 'fn append_subscription(')! +
			'@[typedef]\npub struct C.atomic_uintptr_t {}\n' + source_block(channels, 'pub struct Channel {')!
		os.write_file(input, decl + '
struct Semaphore {}
struct SpinLock {}
fn main() {
	ch := &Channel{write_sub_mtx: &SpinLock{}, read_sub_mtx: &SpinLock{}}
	node := &Subscription{index: u32(5)}
	println(ch.close_err is none)
	println(ch.close_err !is none)
	println(ch.close_err.msg().len)
	println(ch.close_err.code())
	unsafe {
		append_subscription(&ch.read_subscriber, node)
		println(ch.read_subscriber.index)
		println(C.atomic_load_ptr(&voidptr(&ch.read_adr)) == nil)
		C.atomic_store_ptr(&voidptr(&ch.read_adr), voidptr(node))
		println(C.atomic_load_ptr(&voidptr(&ch.read_adr)) == voidptr(node))
		println(C.atomic_load_ptr(&voidptr(&ch.write_adr)) == nil)
		C.atomic_store_ptr(&voidptr(&ch.read_adr), nil)
		println(C.atomic_load_ptr(&voidptr(&ch.read_adr)) == nil)
	}
}
')!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'true\nfalse\n0\n0\n5\ntrue\ntrue\ntrue\ntrue'
		for body in [
			'v := ch.read_adr',
			'ch.read_adr = nil',
			'C.atomic_load_ptr(&voidptr(&ch.cap))',
			'C.atomic_store_ptr(&voidptr(&ch.write_adr), 3)',
			'C.atomic_store_ptr(&voidptr(&ch.read_subscriber), nil)',
			'C.atomic_load_ptr(nil)',
			'x := &Frozen{} C.atomic_store_ptr(&voidptr(&x.p), nil)',
		] {
			os.write_file(input, decl + '
struct Semaphore {}
struct SpinLock {}
struct Frozen { p C.atomic_uintptr_t }
fn main() {
	ch := &Channel{write_sub_mtx: &SpinLock{}, read_sub_mtx: &SpinLock{}}
	unsafe { ${body} }
}
')!
			build(input, program) or { continue }
			assert false, 'unexpectedly accepted ${body}'
		}
	}
}

fn test_metal_disabled_channel_hooks() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_hooks_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.c.v')
		program := os.join_path(dir, 'hooks')
		channels := os.read_file(os.join_path(@VMODROOT, 'vlib', 'sync', 'channels.c.v'))!
		mut source := 'module main\n'
		for name in ['sync', 'release', 'acquire'] {
			source += source_block(channels, '@[if race ? || vrace ?]\nfn race_${name}_on(')!
		}
		os.write_file(input, source + '
@[if debug ? && trace ?]
fn log_values(a int, b voidptr) { unavailable() }
fn address() voidptr {
	println(9)
	return unsafe { nil }
}
fn main() {
	race_sync_on(address())
	race_release_on(address())
	race_acquire_on(address())
	log_values(1, address())
	println(42)
}
')!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '42'
		for args in ['1', '', 'unsafe { nil }, 2'] {
			os.write_file(input, source + 'fn main() { race_sync_on(${args}) }')!
			build(input, program) or { continue }
			assert false, 'unexpectedly accepted race_sync_on(${args})'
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

fn test_metal_fallible_callbacks() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_loader_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		zoneinfo := os.read_file(os.join_path(@VMODROOT, 'vlib', 'time', 'zoneinfo_types.v'))!
		loaders := zoneinfo.split_into_lines().filter(it.starts_with('pub type ZoneinfoLoaderFn ='))
		assert loaders.len == 1
		os.write_file(os.join_path(dir, 'main.v'), loaders[0] + "

fn load(name string) ![]u8 {
	if name == '' { return error('missing') }
	return [u8(7), u8(9)]
}
fn forward(loader ZoneinfoLoaderFn, name string) ![]u8 {
	return loader(name)!
}
fn empty() ?int { return none }
fn read(cb fn () ?int) int {
	return cb() or { -1 }
}
fn run_loader(loader ZoneinfoLoaderFn) ! {
	data := forward(loader, 'UTC')!
	println(data[1])
	bad := forward(loader, '') or { [u8(42)] }
	println(bad[0])
	if v := loader('UTC') { println(v.len) }
	println(read(empty))
}
fn main() { run_loader(load) or {} }
")!
		program := os.join_path(dir, 'loader')
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '9\n42\n2\n-1'
	}
}

fn test_metal_tool_cache_callbacks() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_callbacks_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		cache := os.read_file(os.join_path(@VMODROOT, 'cmd', 'v', 'toolcache.v'))!
		nix := os.read_file(os.join_path(@VMODROOT, 'cmd', 'v', 'toolcache_nix.c.v'))!
		source := source_block(cache, 'struct ToolCacheWipeRun {')! +
			source_block(cache, 'struct ToolCacheKnown {')! +
			source_block(cache, 'fn (run ToolCacheWipeRun) acting_on(')! +
			source_block(cache, 'enum ToolCacheWipeLockState {')! +
			source_block(nix, 'struct ToolCacheWipeLock {')! +
			source_block(nix, 'fn (mut held ToolCacheWipeLock) release(')! + "
fn C.close(fd i32) i32
fn log_step(path string, step string) { println(path) println(step) }
fn (mut run ToolCacheWipeRun) install(cb fn (string) int) {
	run.before_acting = log_step
	run.lock_error = cb
}
fn (run &ToolCacheWipeRun) check(path string) int {
	if run.lock_error != unsafe { nil } { return run.lock_error(path) }
	return -1
}
fn install(mut run ToolCacheWipeRun) { run.install(count) }
fn main() {
	mut held := ToolCacheWipeLock{}
	held.release()
	println(held.fd)
	mut run := ToolCacheWipeRun{}
	println(run.user)
	println(run.check('missing'))
	install(mut run)
	run.acting_on('inactive', 'test')
	run.before_acting('cache', 'open')
	println(run.check('abc'))
	cb := run.lock_error
	println(cb('hello'))
	run.lock_error = unsafe { nil }
	println(run.check('reset'))
	println(cb('still set'))
}
fn count(path string) int { return path.len }"
		input := os.join_path(dir, 'main.c.v')
		program := os.join_path(dir, 'callbacks')
		os.write_file(input, source)!
		build(input, program)!
		result := os.exec([program])
		assert result.exit_code == 0, result.output
		assert result.output.trim_space() == '-1\n-1\n-1\ncache\nopen\n3\n5\n-1\n9'
	}
}

fn test_metal_guard_options() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_guard_${os.getpid()}')
		mod_dir := os.join_path(dir, 'v', 'util', 'vprocessguard')
		os.mkdir_all(mod_dir)!
		defer { os.rmdir_all(dir) or {} }
		guard := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'util', 'vprocessguard', 'vprocessguard.v'))!
		flags := guard.split_into_lines().filter(it.starts_with('pub const no_mcp_flag = ')
			|| it.starts_with('pub const kill_mcp_flag = '))
		assert flags.len == 2
		os.write_file(os.join_path(mod_dir, 'options.v'), 'module vprocessguard\n' +
			flags.join('\n') + '\n' + source_block(guard, 'pub struct Options {')! +
			source_block(guard, 'pub struct Parsed {')! + source_block(guard, 'pub fn parse_options(')!)!
		source := 'module main\nimport v.util.vprocessguard\n' +
			launcher_function('toolcache.v', 'split_guard_options')! + r"
fn check(args []string) !bool {
	opts, pre, post := split_guard_options(args, ['--kill-mcp'])!
	return opts.auto_kill
}
fn main() ! {
	guard, pre, post := split_guard_options(['--no-mcp', 'test'], ['--', '--kill-mcp'])!
	println(guard.skip_check)
	println(guard.auto_kill)
	println(pre[0])
	println(post[1])
	println('${vprocessguard.no_mcp_flag} and ${vprocessguard.kill_mcp_flag}')
	println(check(['test'])!)
	println(check(['--no-mcp']) or { false })
	a, b, c := split_guard_options(['--no-mcp', '--kill-mcp'], ['other'])!
	println('unreachable')
}"
		os.write_file(os.join_path(dir, 'main.v'), source)!
		program := os.join_path(dir, 'guard')
		build(dir, program)!
		result := os.exec([program])
		assert result.exit_code == 1, result.output
		assert result.output.trim_space() == 'true\nfalse\ntest\n--kill-mcp\n--no-mcp and --kill-mcp\ntrue\nfalse'
	}
}

fn test_metal_darwin_c_calls() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_darwin_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		nix := os.read_file(os.join_path(@VMODROOT, 'cmd', 'v', 'toolcache_nix.c.v'))!
		start := nix.index('fn C.open(') or { return error('missing open declaration') }
		end := nix.index('struct ToolCacheEntryDir {') or { return error('missing entry dir') }
		output := os.join_path(dir, 'created')
		fd_src := os.read_file(os.join_path(@VMODROOT, 'vlib', 'os', 'fd.c.v'))!
		first := fd_src.index('@[typedef]\npub struct C.fd_set') or { return error('missing fd_set') }
		last := fd_src.index_after(r'$if windows {', first) or { return error('missing ioctl boundary') }
		data := os.join_path(dir, 'data')
		os.write_file(data, 'abc')!
		source := 'module main\n' + nix[start..end] + fd_src[first..last] + "
fn C.abs(i32) i32
fn close_dir(d &C.DIR) int { return C.closedir(d) }
fn main() {
	fd := C.open(c'.', C.abs(0))
	dir := C.fdopendir(fd)
	println(dir != unsafe { nil })
	println(C.readdir(dir) != unsafe { nil })
	println(close_dir(dir))
	file := C.open(c'${output}', 513, 0o600)
	println(file >= 0)
	println(C.close(file))
    input := C.open(c'${data}', 0)
    words := [2]u64{}
    println(C.ioctl(input, u64(C.FIONREAD), unsafe { voidptr(&words[1]) }))
    println(words[0])
    println(words[1])
    println(C.close(input))
}"
		input := os.join_path(dir, 'main.c.v')
		program := os.join_path(dir, 'darwin')
		os.write_file(input, source)!
		build(input, program)!
		result := os.exec([program])
		assert result.exit_code == 0, result.output
		assert result.output.trim_space() == 'true\ntrue\n0\ntrue\n0\n0\n0\n3\n0'
		info := os.stat(output)!
		assert info.mode & 0o777 == 0o600
	}
}

fn test_metal_fastc_struct_aliases() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_record_alias_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		os.mkdir(os.join_path(dir, 'fastc'))!
		os.mkdir(os.join_path(dir, 'machosign'))!
		root := os.join_path(@VMODROOT, 'vlib', 'v')
		wrapper := os.read_file(os.join_path(root, 'gen', 'fastc', 'macho_sign.v'))!
		signer := os.read_file(os.join_path(root, 'util', 'machosign', 'macho_sign.v'))!
		// Exercise the compiler wrappers without invoking the system signer or changing PATH.
		os.write_file(os.join_path(dir, 'fastc', 'macho_sign.v'),
			wrapper.replace('import v.util.machosign', 'import machosign') + "
pub fn (shim FastcCodesignShim) label() string { return 'alias' }
")!
		os.write_file(os.join_path(dir, 'machosign', 'shim.v'), 'module machosign\n' +
			source_block(signer, 'pub struct CodesignShim {')! + "
pub fn codesign_shim_dir() CodesignShim { return CodesignShim{dir: 'temp'} }
pub fn (shim CodesignShim) label() string { return 'base' }
pub fn remove_codesign_shim_dir(shim CodesignShim) {
	println(shim.label())
	println(shim.dir)
}
pub fn sign_adhoc(path string) ! { println(path) }
struct Hidden {}
@[noinit]
pub struct Locked {}
")!
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'alias')
		os.write_file(input, "module main
import fastc

type Counter = Count
struct Count {
mut:
	value int = 7
}
fn main() {
	shim := fastc.fastc_codesign_shim_dir()
	println(shim.label())
	println(shim.dir)
	fastc.fastc_remove_codesign_shim_dir(shim)
	other := fastc.FastcCodesignShim{dir: 'other'}
	fastc.fastc_remove_codesign_shim_dir(other)
	original := Counter{}
	mut changed := Count(original)
	changed.value = 42
	println(original.value)
	println(changed.value)
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'alias\ntemp\nbase\ntemp\nbase\nother\n7\n42'
		for invalid in [
			'type Shim = machosign.Hidden\nfn main() {}',
			'type Shim = machosign.Locked\nfn main() { s := Shim{} }',
			'type Shim = machosign.CodesignShim\nfn main() { s := Shim(1) }',
			'type Shim = machosign.CodesignShim\nstruct Other { dir string }\nfn main() { s := Shim(Other{}) }',
		] {
			os.write_file(input, 'module main\nimport machosign\n' + invalid)!
			build(input, program + '.o') or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_string_alias_sum_variants() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_string_alias_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		src := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'build_constraint', 'ast.v'))!
		header := src.replace('module build_constraint', 'module main')
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'variants')
		os.write_file(input, header + "
fn accept(text string) string { return text }
fn (name BFact) text() string { return accept(name) }
fn (name BDefine) text() string { return string(name) }
fn show(node BUnary) {
	if node is BFact {
		println(node.text())
		println(node.len)
	}
	if node is BDefine {
		println(node.text())
		println(node == 'debug')
	}
}
fn main() {
	fact := BFact('darwin')
	define := BDefine('debug')
	show(BUnary(fact))
	show(BUnary(define))
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space().split_into_lines() == ['darwin', '6', 'debug', 'true']
		for invalid in ["v := BUnary('debug')", 'v := BFact(42)', 'v := BDefine(true)', 'v := string(1)',
			'v := BFact(unsafe { nil })'] {
			os.write_file(input, header + '\nfn main() { ${invalid} }')!
			build(input, program + '.o') or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_darwin_worker_threads() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_workers_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		lib := os.join_path(@VMODROOT, 'vlib', 'v')
		workers := os.read_file(os.join_path(lib, 'workers', 'thread_nix.c.v'))!
		header := '@[has_globals]\n' + workers.replace('module workers', 'module main')
		input := os.join_path(dir, 'main.c.v')
		obj := os.join_path(dir, 'main.o')
		support := os.join_path(dir, 'pthread_helper.o')
		native := os.exec(['xcrun', 'clang', '-arch', 'arm64', '-mmacosx-version-min=11.0', '-c',
			os.join_path(lib, 'pthread_helper.c'), '-o', support])
		assert native.exit_code == 0, native.output
		program := os.join_path(dir, 'worker')
		body := '
__global value int
fn run_worker(arg voidptr) voidptr {
	name_worker_thread()
	items := unsafe { &[]int(arg) }
	value = value + unsafe { items[0] }
	return arg
}
fn main() {
	value = 37
	items := [5]
	ptr := unsafe { voidptr(&items) }
	thread_id, rc := worker_thread_create(uint(4194304), run_worker, ptr)
	println(rc)
	if rc == 0 {
		println(worker_thread_is_current(thread_id))
		println(worker_thread_join(thread_id))
		println(value)
	}
	tiny, failure := worker_thread_create(uint(1), run_worker, ptr)
	println(failure != 0)
	if failure == 0 { worker_thread_join(tiny) }
	missing, invalid := worker_thread_create(uint(4194304), unsafe { nil }, ptr)
	println(invalid != 0)
}
'
		// Exercise both a standalone module and the declarations shared with builtin.
		for declarations in ['', 'fn C.free(voidptr)\nfn C.pthread_join(voidptr, voidptr) i32\n'] {
			os.write_file(input, header + '\n' + declarations + body)!
			data, objects := compile_input(input, obj)!
			assert objects == [os.join_path(lib, 'pthread_helper.o')]
			os.write_file_array(obj, data)!
			link_object(obj, program, [support])!
			run := os.exec([program])
			assert run.exit_code == 0, run.output
			assert run.output.trim_space().split_into_lines() == ['0', 'false', '0', '42', 'true',
				'true']
		}
		for invalid in [
			header.replace('stack_size uint', 'stack_size u32'),
			header.replace('worker &C.pthread_t', 'worker voidptr'),
			header.replace('fn (voidptr) voidptr', 'fn (int) voidptr'),
			header.replace('fn (voidptr) voidptr', 'fn (voidptr) !voidptr'),
			header.replace('struct C.pthread_t {}', 'struct C.pthread_t { n int }'),
			header.replace('mut thread_id :=', 'thread_id :='),
			header.replace('&thread_id, stack_size', 'unsafe { nil }, stack_size'),
			header.replace('stack_size, start_routine, arg', 'stack_size, unsafe { nil }, arg'),
		] {
			os.write_file(input, invalid + body)!
			build(input, obj) or { continue }
			assert false, 'accepted invalid pthread binding or call'
		}
	}
}

fn test_metal_cmdexec_poll_and_wait_bindings() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_cmdexec_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		lib := os.join_path(@VMODROOT, 'vlib', 'v', 'cmdexec')
		src := os.read_file(os.join_path(lib, 'cmdexec_pipe.c.v'))!
		start := src.index('$if windows') or { return error('missing pipe bindings') }
		end := src.index('// leader_has_ended') or { return error('missing pipe helper') }
		input := os.join_path(dir, 'main.c.v')
		header := 'module main\n' + src[start..end]
		os.write_file(input, header + '
#include "@DIR/fd_poll.h"
fn C.v_os_fd_poll_revents(fd i32, events i16) i16
fn C.pipe(&i32) i32
fn C.close(i32) i32
fn C.getpid() i32
fn main() {
	mut fds := [2]i32{}
	println(C.pipe(&fds[0]))
	println(C.v_cmdexec_poll_revents(int(fds[0]), i16(C.POLLIN)))
	C.close(fds[1])
	events := C.v_cmdexec_poll_revents(int(fds[0]), i16(C.POLLIN))
	println((events & i16(C.POLLHUP)) != 0)
	println(events == C.v_os_fd_poll_revents(fds[0], i16(C.POLLIN)))
	C.close(fds[0])
	println(C.v_cmdexec_child_has_exited(C.getpid()))
}
')!
		obj := os.join_path(dir, 'main.o')
		data, objects := compile_input(input, obj)!
		assert objects == [os.join_path(lib, 'cmdexec_wait.o')]
		os.write_file_array(obj, data)!
		support := os.join_path(dir, 'wait.o')
		native := os.exec(['xcrun', 'clang', '-arch', 'arm64', '-mmacosx-version-min=11.0', '-c',
			os.join_path(lib, 'cmdexec_wait.c'), '-o', support])
		assert native.exit_code == 0, native.output
		program := os.join_path(dir, 'program')
		link_object(obj, program, [support])!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '0\n0\ntrue\ntrue\n-1'
		eval_src := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'eval', 'runtime_process.c.v'))!
		eval_start := eval_src.index('$if windows') or { return error('missing evaluator bindings') }
		eval_end := eval_src.index('// These are the same') or { return error('missing evaluator helper') }
		os.write_file(input, 'module main\n' + eval_src[eval_start..eval_end] +
			'\nfn main() { println(C.v_cmdexec_poll_revents(-1, i16(C.POLLIN))) }')!
		eval_data, eval_objects := compile_input(input, obj)!
		assert eval_objects == objects
		os.write_file_array(obj, eval_data)!
		link_object(obj, program, [support])!
		eval_run := os.exec([program])
		assert eval_run.exit_code == 0, eval_run.output
		assert eval_run.output.trim_space() == '0'
		for invalid in [header.replace('fd int', 'fd i32'),
			header.replace('v_cmdexec_poll_revents', 'v_os_fd_poll_revents'),
			header.replace('cmdexec_wait.o', '../cmdexec_wait.o')] {
			os.write_file(input, invalid + '\nfn main() {}')!
			build(input, obj) or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_union_byte_arrays() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_union_bytes_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		src := os.read_file(os.join_path(@VMODROOT, 'vlib', 'encoding', 'binary', 'unions.v'))!
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'bytes')
		os.write_file(input, src.replace_once('module binary', 'module main') + '
union Partial {
mut:
	word u64
	bytes [2]u8
}
fn set_byte(mut u U32, i int, b u8) {
	unsafe { u.b[i] = b }
}
fn main() {
	unsafe {
		mut u := U32{u: u32(0x12345678)}
		saved := u
		set_byte(mut u, 2, u8(255))
		println(u.u == u32(0x12ff5678))
		println(saved.b[2])
		println(u.b[0])
		v := U16{b: [u8(1), 2]!}
		println(v.u)
		mut p := Partial{word: u64(0x1122334455667788)}
		p.bytes = [u8(5), 6]!
		println(p.word == u64(0x1122334455660605))
		w := U64{u: u64(0xaabbccdd11223344)}
		println(w.b[7])
		f := F32{u: f32(1.0)}
		println(f.b[3])
	}
}')!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'true\n52\n120\n513\ntrue\n170\n63'
		for fields in ['b [9]u8', 'b []u8', 'b [2]u16', 'b [4]u8 b int'] {
			os.write_file(input, 'union Bad { ${fields} } fn main() {}')!
			build(input, program + '.o') or { continue }
			assert false, 'accepted ${fields}'
		}
	}
}

fn test_metal_scalar_unions_and_type_predicates() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_unions_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		tls := os.read_file(os.join_path(@VMODROOT, 'vlib', 'sync', 'tls.v'))!
		input := os.join_path(dir, 'main.v')
		os.write_file(input, tls.replace_once('module sync', 'module main') + r"
fn describe[T]() string {
	$if T is uint {
		return 'native ${T.name}'
	} $else $if T is u64 {
		return 'fixed ${T.name}'
	} $else {
		return 'other ${T.name}'
	}
}
fn forward[T]() string {
	return describe[T]()
}
fn exercise() ! {
	unsafe {
		mut f := DataConversion{f_u64: u64(0x1122334455667788)}
		original := f
		f.f_u8 = u8(255)
		println(f.f_i8)
		println(f.f_u16)
		println(f.f_u64 == u64(0x11223344556677ff))
		println(original.f_u64 == u64(0x1122334455667788))
		f.f_i16 = i16(-2)
		println(f.f_i16)
		println(f.f_u32 == u32(0x5566fffe))
		f.f_f32 = f32(1.5)
		println(f.f_u32 == u32(0x3fc00000))
		f.f_f64 = 2.5
		println(f.f_u64 == u64(0x4004000000000000))
	}
	p := convert_t_to_voidptr[i16](i16(-7))!
	println(convert_voidptr_to_t[i16](p)!)
	q := convert_t_to_voidptr[u64](u64(12345678901))!
	println(convert_voidptr_to_t[u64](q)!)
}
fn main() {
	exercise() or {}
	println(forward[uint]())
	println(forward[u64]())
	println(forward[rune]())
}
")!
		program := os.join_path(dir, 'program')
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space().split_into_lines() == ['-1', '30719', 'true', 'true', '-2',
			'true', 'true', 'true', '-7', '12345678901', 'native uint', 'fixed u64', 'other rune']
	}
}

fn test_metal_aligned_record_arrays() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_aligned_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		src := os.read_file(os.join_path(@VMODROOT, 'vlib', 'sync', 'sharded_counter.v'))!
		declarations := src.all_after('import sync.stdatomic').all_before('// add atomically')
		input := os.join_path(dir, 'main.v')
		os.write_file(input, 'module main\n' + declarations + "
fn thread_id() u64 { return u64(1) }
fn address(p &u64) u64 { return unsafe { u64(voidptr(p)) } }
fn main() {
	c := ShardedCounter{}
	println(shard_index())
	ptr := address(&c.shards[shard_index()].value)
	println(ptr & u64(63))
	mut slots := c.shards
	println(slots.len)
	mut previous := u64(0)
	for i in 0 .. slots.len {
		addr := unsafe { u64(voidptr(&slots[i])) }
		if (addr & u64(63)) != 0 || addr == previous { println('bad address') }
		previous = addr
	}
	slots[2] = Shard{value: u64(42)}
	println(slots[2].value)
	println(slots[3].value)
}
")!
		program := os.join_path(dir, 'program')
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '39\n0\n64\n42\n0'
	}
}

fn test_metal_fixed_array_rows_and_bit_masks() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_rows_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'program')
		src := os.read_file(os.join_path(@VMODROOT, 'vlib', 'strings', 'levenshtein_pairs.v'))!
		step := source_block(src, 'fn lev_pair_step(')!
		os.write_file(input, 'module main\n' + step + '
const rows = 16
const lanes = 8
fn set(mut a [rows][lanes]u64, v u64) { a[3][2] = v }
fn get(a [16][8]u64, i int, j int) u64 { return a[i][j] }
fn main() {
	mut pos := [16][8]u64{init: [8]u64{init: ~u64(0)}}
	mut neg := [rows][lanes]u64{}
	p, m, plus, minus := lev_pair_step(pos[3][2], neg[3][2], u64(1), u64(0), u64(0))
	set(mut pos, p)
	neg[3][2] = m
	println(get(pos, 3, 2))
	println(neg[3][2])
	println(plus)
	println(minus)
	println(pos[2][2])
	println(neg[2][2])
	println(i32(-8) >> 1)
	mut a := [32][64]i32{init: [64]i32{init: -1}}
	a[31][63] = 23
	println(a.len)
	println(a[31].len)
	println(a[31][63])
	println(a[31][62])
	println(a[30][63])
	println(~u8(1))
}')!
		build(input, program)!
		result := os.exec([program])
		assert result.exit_code == 0, result.output
		assert result.output.trim_space() == '18446744073709551614\n1\n1\n1\n18446744073709551615\n0\n-4\n32\n64\n23\n-1\n-1\n254'
		for invalid in ['a := [33][1]int{}', 'a := [1][65]int{}', 'a := [1][0]int{}',
			'a := [2][3]int{init: [2]int{}}', 'a := [2][3]int{} a[0][1] = 1',
			'mut a := [2][3]int{} a[0][1] = true', 'a := [2]int{init: true}', 'println(~true)',
			'println(u64(1) >> 64)', 'println(i32(1) >> 32)'] {
			os.write_file(input, 'fn main() { ${invalid} }')!
			build(input, program + '.o') or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_pipe_and_fixed_i32_arrays() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_pipe_${os.getpid()}')
		lib := os.join_path(dir, 'os')
		os.mkdir_all(lib)!
		defer { os.rmdir_all(dir) or {} }
		root := os.join_path(@VMODROOT, 'vlib')
		pipe := os.read_file(os.join_path(root, 'os', 'pipe.c.v'))!
		end := pipe.index('pub fn (p &Pipe) read(') or { return error('missing Pipe.read') }
		fd := os.read_file(os.join_path(root, 'os', 'fd.c.v'))!
		cfns := os.read_file(os.join_path(root, 'builtin', 'cfns.c.v'))!
		decls := cfns.split_into_lines().filter(it.starts_with('fn C.pipe(')
			|| it.starts_with('fn C.dup2(') || it.starts_with('fn C.close('))
		os.write_file(os.join_path(lib, 'pipe.c.v'), pipe[..end] + decls.join('\n') +
			'\n' + source_block(fd, 'pub fn fd_close(')!)!
		os.cp(os.join_path(root, 'os', 'process_freestanding.c.v'),
			os.join_path(lib, 'process_freestanding.c.v'))!
		input := os.join_path(dir, 'main.c.v')
		os.write_file(input, "module main
import os
fn C.write(i32, &char, u64) i64
fn C.read(i32, voidptr, u64) i64
fn main() ! {
	mut p := os.pipe()!
	println(p.read_fd != p.write_fd)
	println(C.write(p.write_fd, c'Z', u64(1)))
	buf := [1]u64{}
	println(C.read(p.read_fd, unsafe { voidptr(&buf[0]) }, u64(1)))
	println(buf[0])
	p.close()
	println(p.read_fd)
	println(p.write_fd)
	a := [i32(12), i32(-3), i32(-2147483648)]!
	println(a[1])
	println(a[0] in a)
	println(i32(5) in a)
	for n in a { println(int(n)) }
	b := a[1..]
	println(int(b[0]))
	println(int(b[1]))
}
")!
		program := os.join_path(dir, 'pipe')
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'true\n1\n1\n90\n-1\n-1\n-3\ntrue\nfalse\n12\n-3\n-2147483648\n-3\n-2147483648'
		os.write_file(input, 'module main\nimport os\nfn main() { p := os.Pipe{} }')!
		build(dir, program) or {
			assert err.msg().contains('type mismatch'), err.msg()
			return
		}
		assert false, 'only os can construct its @[noinit] Pipe'
	}
}

fn test_metal_darwin_pipe_readiness() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_poll_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		src := os.read_file(os.join_path(@VMODROOT, 'vlib', 'os', 'fd.c.v'))!
		first := src.index('@[typedef]\npub struct C.fd_set') or { return error('missing fd_set') }
		pending := source_block(src, 'pub fn fd_is_pending(fd int) bool {')!
		last := src.index(pending.trim_space()) or { return error('missing fd_is_pending') }
		// Use a real pipe to exercise ioctl and poll through the checked-in V functions.
		os.write_file(os.join_path(dir, 'main.c.v'), 'module main\n' + src[first..last] + pending + "
fn C.pipe(&i32) i32
fn C.write(i32, &char, u64) i64
fn C.read(i32, voidptr, u64) i64
fn C.close(i32) i32
fn show(fd int) {
	println(fd_is_pending_poll(fd))
	println(fd_is_pending(fd))
}
fn main() {
	slots := [1]u64{}
	ptr := unsafe { voidptr(&slots[0]) }
	mut fds := [2]i32{}
	println(C.pipe(&fds[0]))
	r := int(fds[0])
	w := int(fds[1])
	show(r)
	C.write(w, c'x', u64(1))
	show(r)
	C.read(r, ptr, u64(1))
	show(r)
	C.close(r)
	show(r)
	C.close(w)
	println(fd_is_pending(-1))
}
")!
		program := os.join_path(dir, 'program')
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '0\nfalse\nfalse\ntrue\ntrue\nfalse\nfalse\nfalse\nfalse\nfalse'
	}
}

fn test_metal_darwin_file_signatures() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_open_${os.getpid()}')
		os.mkdir_all(os.join_path(dir, 'files'))!
		defer { os.rmdir_all(dir) or {} }
		nix := os.read_file(os.join_path(@VMODROOT, 'vlib', 'os', 'fifo_nix.c.v'))!
		opts := os.read_file(os.join_path(@VMODROOT, 'vlib', 'os', 'file.c.v'))!
		buffering := os.read_file(os.join_path(@VMODROOT, 'vlib', 'os', 'file_buffering.c.v'))!
		cache := os.read_file(os.join_path(@VMODROOT, 'cmd', 'v', 'toolcache_nix.c.v'))!
		first := nix.index(r'$if macos || ios {') or { return error('missing mkfifo') }
		last := nix.index('fn fifo_open_nix(') or { return error('missing fifo_open_nix') }
		fstat := cache.split_into_lines().filter(it.starts_with('fn C.fstat('))
		assert fstat.len == 1
		os.write_file(os.join_path(dir, 'files', 'options.c.v'), 'module files\n' + nix[first..last] +
			source_block(opts, 'pub struct OpenOptions {')! + "
pub fn make() int { return C.mkfifo(c'${dir}/fifo', u16(0o600)) }
")!
		os.write_file(os.join_path(dir, 'main.c.v'), 'module main\nimport files\n' + fstat[0] + '\n' + source_block(buffering, 'pub enum FileBufferMode {')! + '
fn C.abs(n i32) i32
fn main() {
	opts := files.OpenOptions{}
	println(opts.mode)
	println(files.make())
	println(C.abs(-42))
	println(i16(-32768))
	println(i16(32767) + i16(1))
	println(u16(65535) + u16(1))
	println(i16(2) | i16(1) & i16(4))
	println(int(FileBufferMode.fully_buffered))
	println(int(FileBufferMode.line_buffered))
	println(int(FileBufferMode.not_buffered))
}
')!
		program := os.join_path(dir, 'program')
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'r\n0\n42\n-32768\n-32768\n0\n2\n0\n1\n2'
	}
}

fn test_metal_darwin_error_constants() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_errno_${os.getpid()}')
		os.mkdir_all(os.join_path(dir, 'os'))!
		defer { os.rmdir_all(dir) or {} }
		os.cp(os.join_path(@VMODROOT, 'vlib', 'os', 'const_error.c.v'),
			os.join_path(dir, 'os', 'const_error.c.v'))!
		os.write_file(os.join_path(dir, 'main.v'), "module main
import os
fn missing() !int { return error_with_code('missing', os.error_code_noent) }
fn forward() !int { return missing()! }
fn main() {
	println(os.error_code_noent)
	println(os.error_code_denied)
	println(os.error_code_perm)
	println(os.error_code_exist)
	println(os.error_code_notdir)
	println(os.is_not_exist(error_with_code('gone', 2)))
	println(os.is_permission_denied(error_with_code('denied', 13)))
	println(os.is_exist(error('other')))
	println(forward() or { err.code() })
	println(error('test').msg())
}")!
		program := os.join_path(dir, 'errno')
		build(dir, program)!
		result := os.exec([program])
		assert result.exit_code == 0, result.output
		expected := [os.error_code_noent, os.error_code_denied, os.error_code_perm,
			os.error_code_exist, os.error_code_notdir]
		lines := result.output.trim_space().split_into_lines()
		assert lines[..5] == expected.map(it.str())
		assert lines[5..] == ['true', 'true', 'false', '2', 'test']
	}
}

fn test_metal_eval_file_constants() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_file_constants_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.c.v')
		program := os.join_path(dir, 'constants')
		os.write_file(input, 'module main
#include <errno.h>
#include <stdio.h>
fn main() {
	println(i64(C.EBADF))
	println(i64(C.EIO))
	println(i64(C.EAGAIN))
	println(i64(C.ENOMEM))
	println(i64(C.SEEK_SET))
	println(i64(C.SEEK_CUR))
	println(i64(C.SEEK_END))
}')!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '9\n5\n35\n12\n0\n1\n2'
	}
}

fn test_metal_conditional_declarations() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_declarations_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'conditional')
		os.write_file(input, r"module main
$if windows { import missing }
$if js || wasm { import missing_backend }
$if !js && !wasm && !optional_build ? {
	$if arm64 {
		struct Node {
			child &Node = unsafe { nil }
			name &u16 = unsafe { nil }
			data voidptr
		}
	}
}
$if macos {
	fn active() bool { return true }
} $else {
	fn active() bool { return false }
}
fn main() {
	n := Node{child: &Node{}}
	println(n.child.child == unsafe { nil })
	println(n.data == unsafe { nil })
	println(n.name == unsafe { nil })
	println(active())
	println(['a', 'b',].len)
}")!
		build(input, program)!
		result := os.exec([program])
		assert result.exit_code == 0, result.output
		assert result.output.trim_space() == 'true\ntrue\ntrue\ntrue\n2'
	}
}

fn test_metal_length_interpolation_and_byte_hex() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_lengths_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'lengths')
		os.write_file(input, r"module main

fn describe(name string, data []u8) string {
	return '${name.len}:${name}:${data.len}:'.bytes().hex()
}

fn main() {
	println(describe('é', []u8{}))
	println(describe('', '123456789012'.bytes()))
	println([u8(0), 15, 16, 175, 255].hex())
	println([]u8{}.hex().len)
	values := [1, 2, 3]
	mut counts := map[string]int{}
	counts['one'] = 1
	println('length=${values.len},keys=${counts.len}')
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output == '323ac3a93a303a\n303a3a31323a\n000f10afff\n0\nlength=3,keys=1\n'
		for invalid in [r"n := 1 println('${n.len}')", r"s := 'a' println('${s.len()}')",
			'println([1].hex())', 'println([u8(1)].hex(1))'] {
			os.write_file(input, 'fn main() { ${invalid} }')!
			build(input, program) or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_interpolate_integers_and_replacements() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_interpolate_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'interpolate')
		os.write_file(input, r"module main

fn format_path(source_dir string, id int) string {
	return 'alias=${source_dir.replace('\\', '/')}\nmodule backend\n${id}'
}

fn main() {
	path := 'A\\B\\é'
	println(format_path(path, -2147483648))
	println(path)
	n := i64(-9223372036854775807) - 1
	m := u64(18446744073709551615)
	b := i8(-128)
	s := u16(65535)
	println('${n}:${m}:${b}:${s}')
	str := 'ababcab'
	println('${str.replace('ab', '-')}:${str.replace(r'ab', '!')}:${str.len}')
	zero := 0
	println('${zero}')
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.split_into_lines() == ['alias=A/B/é', 'module backend', '-2147483648',
			r'A\B\é', '-9223372036854775808:18446744073709551615:-128:65535', '--c-:!!c!:7', '0']
		// Interpolated calls accept the same arguments as any other call.
		os.write_file(input, r"fn main() {
	s := 'abcab'
	println('${s.replace('', 'x')} ${s.replace('abc', 'x')} ${s.replace('a', 'bc')}')
	println('${s.replace(s, 'x')} ${s.replace('ab', 'x').len}')
}
")!
		build(input, program)!
		assert os.exec([program]).output == 'abcab xab bcbcbcb\nx 3\n'
	}
}

fn test_metal_interpolation_preserves_later_declarations() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_nested_quotes_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'forward')
		// The quote in parser.v's trim call used to hide a later type declaration.
		os.write_file(input, 'module main
struct Parser {
	translated_sizeof_shared &TranslatedSizeofShared = unsafe { nil }
}
\$if windows {
	fn description(p string) string {
		return \'string `\${p.trim(\'"\')}`\'
	}
	fn nested(s string) string {
		return \'\${s + \'\${s.trim(r\'}\')}\' /* } /* \' */ */}\'
	}
} \$else {
	struct TranslatedSizeofShared { value int }
}
fn main() {
	p := Parser{translated_sizeof_shared: &TranslatedSizeofShared{value: 42}}
	println(p.translated_sizeof_shared.value)
}
')!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '42'
	}
}

fn test_metal_big_radix_constants() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_radix_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'radix')
		src := os.read_file(os.join_path(@VMODROOT, 'vlib', 'math', 'big', 'integer.v'))!
		constants := source_block(src, 'const digit_array = ')!
		os.write_file(input, 'module main\n' + constants + "
const encoded = 'é'.bytes()
const names = {0: 'zero', 0x10: 'hex'}
fn main() {
	println(digit_array.len)
	println(digit_array[0])
	println(digit_array[35])
	println(radix_options.len)
	println(radix_options[2])
	println(radix_options[36])
	println(radix_options[37] or { -1 })
	println(names[16])
	println(encoded.len)
	println(encoded[0])
	println(encoded[1])
	println(''.bytes().len)
	text := 'ab'
	mut copied := text.bytes()
	copied[0] = u8(99)
	println(copied[0])
	println(text.bytes()[0])
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '36\n48\n122\n35\n59\n11\n-1\nhex\n2\n195\n169\n0\n99\n97'
		for invalid in ["{1: 2, 'a': 3}", "{'a': 1, 2: 3}", '{1: true, 2: 3}', "'x'.bytes(1)"] {
			os.write_file(input, 'const bad = ${invalid}\nfn main() {}')!
			build(input, program + '.o') or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_unicode_runes() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_runes_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		src := os.read_file(os.join_path(@VMODROOT, 'vlib', 'strings', 'strings.v'))!
		builder := os.read_file(os.join_path(@VMODROOT, 'vlib', 'strings', 'builder.c.v'))!
		source := 'module main\n' + source_block(src, 'pub fn find_between_pair_rune(')! +
			source_block(builder, '@[params]\npub struct IndentParam {')! + r"
const star = `🌟`
const letters = [`a`, `é`, `文`, `🙂`]
fn pass(value rune) rune { return value }
fn main() {
	text := 'aé界🌍'
	rs := text.runes()
	println(text.len)
	println(rs.len)
	println(rs[3])
	println(rs[1..3].string())
	println(rs.string())
	println(pass(star).str())
	println(int(`界`))
	println(rune(0x1f680))
	println(letters.string())
	println(''.runes().len)
	println([]rune{}.string().len)
	println(find_between_pair_rune('A「é「中」🌍」B', `「`, `」`))
	println('é'[0..1].runes().string())
	println(rune(0xd800).str())
	println(rune(0x110000).str())
	params := IndentParam{}
	println([params.block_start, params.indent_char, params.block_end].string())
	println(params.indent_count)
	custom := IndentParam{block_start: `界`}
	println(custom.block_start)
	println(rune(0).str())
	println(rs[rune(2)])
}"
		input := os.join_path(dir, 'runes.v')
		program := os.join_path(dir, 'program')
		os.write_file(input, source)!
		build(input, program)!
		result := os.exec([program])
		assert result.exit_code == 0, result.output
		assert result.output.trim_space().split_into_lines() == ['10', '4', '🌍', 'é界',
			'aé界🌍', '🌟', '30028', '🚀', 'aé文🙂', '0', '0', 'é「中」🌍', '�',
			'�', '�', '{ }', '4', '界', '�', '界']
		for invalid in ['`ab`', '`éa`', r'`\q`', '`' + [u8(0xed), 0xa0, 0x80].bytestr() + '`',
			'[1, 2].string()'] {
			os.write_file(input, 'fn main() { println(${invalid}) }')!
			mut rejected := false
			build(input, program + '.o') or { rejected = true }
			assert rejected, invalid
		}
	}
}

fn test_metal_integer_define_defaults_in_expressions() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_defaults_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		src := os.read_lines(os.join_path(@VMODROOT, 'vlib', 'v', 'gen', 'c', 'cleanc.v'))!
		decl := src.filter(it.starts_with('const cgen_chunk_arena_keep_bytes ='))
		assert decl.len == 1
		input := os.join_path(dir, 'main.v')
		os.write_file(input, 'module main\n' + decl[0] + r"
fn main() {
	println(cgen_chunk_arena_keep_bytes)
	println(2 + $d('width', 3) * $d('height', 4))
}
")!
		program := os.join_path(dir, 'defaults')
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '1048576\n14'
	}
}

fn test_metal_embeds_text_relative_to_its_declaring_file() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_embed_${os.getpid()}')
		assets := os.join_path(dir, 'assets')
		os.mkdir_all(assets)!
		defer { os.rmdir_all(dir) or {} }
		gen := os.join_path(@VMODROOT, 'vlib', 'v', 'gen', 'c')
		header := 'manual_stdlib_c_headers.h'
		declaration := os.read_file(os.join_path(gen, 'cleanc.v'))!.split_into_lines()
			.filter(it.starts_with('const manual_c_headers_source ='))
		assert declaration.len == 1
		payload := os.join_path(assets, header)
		os.cp(os.join_path(gen, header), payload)!
		os.write_file(os.join_path(assets, 'assets.v'), 'module assets\n' + declaration[0] +
			'\npub fn data() string { return manual_c_headers_source }')!
		os.write_file(os.join_path(dir, 'empty'), '')!
		input := os.join_path(dir, 'main.v')
		os.write_file(input, r"module main
import assets
const empty = $embed_file('empty').to_string()
fn main() {
	println(empty.len)
	println(assets.data())
	println($embed_file('@VEXEROOT/v.mod').to_string())
}")!
		program := os.join_path(dir, 'program')
		build(input, program)!
		expected := '0\n' + os.read_file(payload)! + '\n' + os.read_file(os.join_path(@VMODROOT, 'v.mod'))! + '\n'
		os.rm(payload)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output == expected
		os.write_file(input, r"println($embed_file('bad.txt').to_string())")!
		bad := os.join_path(dir, 'bad.txt')
		os.write_file(bad, 'a\x00b')!
		mut failed := false
		build(input, program + '.o') or {
			assert err.msg().contains('unsupported string literal'), err.msg()
			failed = true
		}
		assert failed
		os.write_file(bad, 'safe')!
		build(input, bad) or {
			assert err.msg().contains('input and output must be different'), err.msg()
			assert os.read_file(bad)! == 'safe'
			return
		}
		assert false, 'embedded files are compiler inputs'
	}
}

fn test_metal_folds_string_constants_across_literals() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_literals_${os.getpid()}')
		os.mkdir_all(os.join_path(dir, 'parts'))!
		defer { os.rmdir_all(dir) or {} }
		parts := os.join_path(dir, 'parts', 'parts.v')
		os.write_file(parts, r"module parts
pub const tag = 'ab' +
	'' + r'$' + '\t' + 'cd'
")!
		file := os.join_path(dir, 'main.v')
		os.write_file(file, r"module main
import parts
const text = '[${parts.tag}' + '] ${parts.tag}!' + ''
fn main() {
	println(parts.tag)
	println(text)
}
")!
		program := os.join_path(dir, 'program')
		build(file, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'ab\$\tcd\n[ab\$\tcd] ab\$\tcd!'
		// Only a single literal payload should reach the object writer.
		obj := program + '.o'
		build(file, obj)!
		folded := os.read_bytes(obj)!
		os.write_file(parts, r"module parts
pub const tag = 'ab\$\tcd'
")!
		build(file, obj)!
		assert os.read_bytes(obj)! == folded
	}
}

fn test_metal_string_bytes_and_os_helpers() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_bytes_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		env := os.read_file(os.join_path(@VMODROOT, 'vlib', 'os', 'expand_env.v'))!
		paths := os.read_file(os.join_path(@VMODROOT, 'vlib', 'os', 'filepath.v'))!
		constants := paths.split_into_lines().filter(it.starts_with('const ')).join('\n')
		source := 'module main\n' + constants + '\n' +
			source_block(env, 'fn is_expand_env_ident_char(')! +
			source_block(env, 'fn is_expand_env_special(')! +
			source_block(paths, 'pub fn is_abs_path(')! +
			source_block(paths, 'fn is_slash(')! +
			source_block(paths, 'fn starts_w_slash_slash(')! + r"
fn at(s string, i int) u8 { return s[i] or { 255 } }
fn main() {
	s := 'a9_#é'
	mut identifiers := 0
	mut specials := 0
	for i, ch in s {
		if is_expand_env_ident_char(ch) { identifiers++ }
		if is_expand_env_special(s[i]) { specials++ }
	}
	for ch in '' { println(ch) }
	println(identifiers)
	println(specials)
	println(at(s, -1))
	println(at(s, 4))
	println(at(s, 5))
	println(at(s, s.len))
	println(s[..2])
	println(s[1..s.len - 2])
	println(s[4..])
	println(s[3..3].len)
	println(s)
	println(is_abs_path('/bin'))
	println(is_abs_path(''))
	println(starts_w_slash_slash('//host'))
	println(starts_w_slash_slash('/'))
	println('\\'[0] == bslash)
	println('v\n'[1] == `\n`)
}"
		input := os.join_path(dir, 'bytes.v')
		program := os.join_path(dir, 'program')
		os.write_file(input, source)!
		build(input, program)!
		result := os.exec([program])
		assert result.exit_code == 0, result.output
		assert result.output.trim_space() == '3\n2\n255\n195\n169\n255\na9\n9_#\né\n0\na9_#é\ntrue\nfalse\ntrue\nfalse\ntrue\ntrue'
	}
}

fn test_metal_byte_storage_and_unsafe_calls() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_storage_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		mmap := os.read_file(os.join_path(@VMODROOT, 'vlib', 'os', 'mmap.v'))!
		source := 'module main\n' + source_block(mmap, 'pub enum MmapMode {')! +
			source_block(mmap, '@[heap]\npub struct Mmap {')! +
			source_block(mmap, 'pub fn (m &Mmap) len(')! + '
const top = u8(0xFf)
struct ByteBox { mut: value u8 = 255 }
@[unsafe]
fn (m &Mmap) first() u8 { return m.data[0] }
@[unsafe]
fn read(b u8) u8 { return b }
fn main() {
	mut b := top
	b++
	println(b)
	b -= 1
	println(b)
	println(b + 2)
	println(b < 256)
	println(u8(-1))
	n := 300
	println(u8(n))
	mut box := ByteBox{}
	println(box.value)
	box.value = 7
	mut data := [box.value, 2]
	data << 3
	m := Mmap{data: data}
	println(m.len())
	println(unsafe { m.first() })
	unsafe { println(read(0x80)) }
	println(top !in data)
}'
		input := os.join_path(dir, 'storage.v')
		program := os.join_path(dir, 'program')
		os.write_file(input, source)!
		build(input, program)!
		result := os.exec([program])
		assert result.exit_code == 0, result.output
		assert result.output.trim_space() == '0\n255\n1\ntrue\n255\n44\n255\n3\n7\n128\ntrue'
	}
}

fn test_metal_embedded_errors() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_os_error_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		src := os.read_file(os.join_path(@VMODROOT, 'vlib', 'os', 'os.v'))!
		source := 'module main\n' + source_block(src, 'pub struct Eof {')! +
			source_block(src, 'pub struct ExecutableNotFoundError {')! +
			source_block(src, 'pub fn (err ExecutableNotFoundError) msg(')! +
			source_block(src, 'fn error_failed_to_find_executable(')! + "
struct Problem {
	Error
	number int
}
pub fn (p Problem) code() int { return p.number }
pub fn (p Problem) msg() string {
	println('read message')
	return 'problem'
}
fn fail(n int) !string {
	if n == 0 { return Eof{} }
	if n == 1 { return error_failed_to_find_executable() }
	if n == 2 { return Problem{number: 37} }
	return error_with_code('fallback', -7)
}
fn forward(n int) !string { return fail(n)! }
fn as_error() IError { return Problem{number: 45} }
fn main() {
	println(Eof{}.msg().len)
	println(Eof{}.code())
	println(error_failed_to_find_executable().code())
	println(as_error().code())
	for i in 0..4 { println(forward(i) or { err.msg() }) }
}"
		input := os.join_path(dir, 'error.v')
		program := os.join_path(dir, 'program')
		os.write_file(input, source)!
		build(input, program)!
		result := os.exec([program])
		assert result.exit_code == 0, result.output
		assert result.output.trim_space() == '0\n0\n0\n45\n\nos: failed to find executable\nread message\nproblem\nfallback'
	}
}

fn test_metal_source_type_layout_defaults() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_layout_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		src := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'flat', 'source_type_syntax.c.v'))!
		constants := src.split_into_lines().filter(it.starts_with('const source_type_syntax_empty_layout =')
			|| it.starts_with('const source_type_syntax_zero_layout ='))
		assert constants.len == 2
		input := os.join_path(dir, 'main.c.v')
		globals := src.split_into_lines().filter(it.starts_with('__global g_source_type_syntax_empty ')
			|| it.starts_with('__global g_source_type_syntax_entries '))
		assert globals.len == 2
		os.write_file(input, '@[has_globals]\nmodule main\n' + globals.join('\n') + '\n' +
			source_block(src, 'pub struct SourceTypeSyntax {')! +
			source_block(src, 'struct SourceTypeSyntaxLayout {')! + constants.join('\n') + '
fn main() {
	println(g_source_type_syntax_empty == unsafe { nil })
	println(g_source_type_syntax_entries == unsafe { nil })
	first := SourceTypeSyntax{}
	second := SourceTypeSyntax{}
	println(first.layout.scalar_present.len)
	println(first.layout.scalar_count)
	unsafe {
		println(voidptr(first.layout) == voidptr(second.layout))
		println(voidptr(first.layout) == voidptr(source_type_syntax_zero_layout))
	}
}
')!
		program := os.join_path(dir, 'layout')
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'true\ntrue\n2\n0\ntrue\ntrue'
		os.write_file(input, 'module main
@[heap]
struct PkgconfigConditions {
	keys [64]u64
}
const pkgconfig_conditions = &PkgconfigConditions{}
const forward_ref = &default_value
const default_value = PkgconfigConditions{}
struct Holder {
	ptr &PkgconfigConditions = pkgconfig_conditions
}
fn main() {
	a := Holder{}
	b := Holder{}
	println(pkgconfig_conditions.keys.len)
	println(forward_ref.keys.len)
	unsafe {
		println(voidptr(a.ptr) == voidptr(b.ptr))
		println(voidptr(a.ptr) != voidptr(forward_ref))
	}
}
')!
		build(input, program)!
		refs := os.exec([program])
		assert refs.exit_code == 0, refs.output
		assert refs.output.trim_space() == '64\n64\ntrue\ntrue'
		for invalid in [
			'const ptr = &unknown',
			'const ptr = &Item{} const bad = &ptr',
			'const ptr = &Other{} struct Wrong { p &Item = ptr }',
			'const ptr = &Required{} struct Required { id int @[required] }',
			'const n = 5 const ptr = &n',
			'__global item Item const ptr = &item',
			'const ptr = &item const item = Item{} struct Wrong { p &Other = ptr }',
			'const item = Item{} struct Wrong { p &Item = item }',
			'struct Wrong { p &Item = missing }',
		] {
			os.write_file(input, '@[has_globals]\nmodule main\nstruct Item {} struct Other {}\n' +
				invalid + '\nfn main() {}')!
			build(input, program + '.o') or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_forward_array_dimensions() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_dimensions_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		lib := os.join_path(@VMODROOT, 'vlib', 'v', 'flat')
		syntax := os.read_file(os.join_path(lib, 'source_type_syntax.c.v'))!
		types := os.read_file(os.join_path(lib, 'source_types.c.v'))!
		pages := syntax.split_into_lines().filter(it.starts_with('__global g_source_type_syntax_pages '))
		size := types.split_into_lines().filter(it.starts_with('const source_type_chunk_count ='))
		assert pages.len == 1
		assert size.len == 1
		use := '@[has_globals]\nmodule main\n' + pages[0] + '
struct Bucket {
	slots [bucket_size]u8
}
fn main() {
	b := Bucket{}
	println(b.slots.len)
	println(g_source_type_syntax_pages.len)
	println(g_source_type_syntax_pages[16383] == unsafe { nil })
}
'
		defs := 'module main\n' + size[0] + '
const bucket_size = 1 << bits
const bits = 5
'
		first := os.join_path(dir, 'a.c.v')
		second := os.join_path(dir, 'b.c.v')
		program := os.join_path(dir, 'pages')
		for forward in [true, false] {
			os.write_file(first, if forward { use } else { defs })!
			os.write_file(second, if forward { defs } else { use })!
			build(dir, program)!
			run := os.exec([program])
			assert run.exit_code == 0, run.output
			assert run.output.trim_space() == '32\n16384\ntrue'
		}
		os.write_file(first, use)!
		for invalid in [defs + 'const bits = 6', defs.replace('bits = 5', 'bits = 18'),
			defs.replace('bits = 5', 'bits = 5 + 1')] {
			os.write_file(second, invalid)!
			build(dir, program + '.o') or { continue }
			assert false, 'accepted ${invalid}'
		}
		flags := types.split_into_lines().filter(it.starts_with('__global g_source_type_flags '))
		assert flags.len == 1
		os.write_file(first, '@[has_globals]\nmodule main\n' + flags[0] + '
fn main() {
	println(g_source_type_flags == unsafe { nil })
	mut words := [2]u64{}
	unsafe {
		g_source_type_flags = &words[1]
		println(g_source_type_flags == &words[1])
		println(g_source_type_flags != &words[0])
		g_source_type_flags = nil
	}
	println(g_source_type_flags == unsafe { nil })
}
')!
		build(first, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'true\ntrue\ntrue\ntrue'
		os.write_file(first, '@[has_globals]\nmodule main\n' + flags[0] +
			'\nfn wrong(p &u32) { g_source_type_flags = p } fn main() {}')!
		build(first, program + '.o') or { return }
		assert false, 'accepted &u32 for &u64 global'
	}
}

fn test_metal_source_type_composition_slots() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_slots_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		src := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'flat', 'source_type_composition.c.v'))!
		table := src.split_into_lines().filter(it.starts_with('const source_type_composition_slots =')
			|| it.starts_with('__global g_source_type_compositions '))
		assert table.len == 2
		recent := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'flat', 'source_types.c.v'))!
		entries := recent.split_into_lines().filter(it.starts_with('const source_type_recent_slots =')
			|| it.starts_with('__global g_source_type_recent_entries '))
		assert entries.len == 2
		input := os.join_path(dir, 'main.v')
		os.write_file(input, '@[has_globals]\nmodule main\n' + table.join('\n') + '\n' +
			entries.join('\n') + '
const bits = 17
const count = 1 << bits
const middle = 3 << 14
struct Marker { id int }
fn main() {
	println(g_source_type_compositions.len)
	println(g_source_type_compositions[65535] == unsafe { nil })
	marker := &Marker{id: 7}
	ptr := unsafe { voidptr(marker) }
	g_source_type_compositions[65535] = ptr
	println(g_source_type_compositions[65535] == ptr)
	println(g_source_type_compositions[0] == unsafe { nil })
	g_source_type_recent_entries[131071] = ptr
	println(g_source_type_recent_entries[131071] == ptr)
	println(g_source_type_recent_entries[65535] == unsafe { nil })
	mut words := [count]i32{}
	words[131071] = i32(-7)
	println(words[131071])
	println(words[131070])
	mixed := [65537]u16{}
	println(mixed.len)
	values := [middle]int{init: 17}
	println(values[49151])
	mut bytes := [32769]u8{}
	bytes[32768] = 123
	println(bytes[32768])
}
')!
		program := os.join_path(dir, 'slots')
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '65536\ntrue\ntrue\ntrue\ntrue\ntrue\n-7\n0\n65537\n17\n123'
	}
}

fn test_metal_recent_cache_storage() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_recent_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		src := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'util', 'key_recent_cache.v'))!
		end := src.index('// get returns') or { return error('missing cache declaration') }
		os.write_file(os.join_path(dir, 'main.v'), '@[has_globals]\n' +
			src[..end].replace_once('module util', 'module main') + '
__global workspace [4097]u8
fn read_state(cache &KeyRecentCache) i8 {
	return cache.states[key_recent_slots - 1]
}
fn main() {
	cache := KeyRecentCache{}
	println(cache.keys.len)
	println(cache.keys[20479])
	println(cache.values.len)
	println(cache.values[127].len)
	println(int(read_state(&cache)))
	workspace[4096] = 255
	println(workspace[4096])
	mut states := [key_recent_slots]i8{}
	states[127] = -128
	println(int(states[127]))
	mut big := [32768]int{}
	big[32767] = 42
	println(big[32767])
}
')!
		program := os.join_path(dir, 'cache')
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '20480\n0\n128\n0\n0\n255\n-128\n42'
	}
}

fn test_metal_util_constants_and_suggestion_defaults() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_suggest_${os.getpid()}')
		os.mkdir_all(os.join_path(dir, 'pref'))!
		defer { os.rmdir_all(dir) or {} }
		os.mkdir(os.join_path(dir, 'strings'))!
		lib := os.join_path(@VMODROOT, 'vlib', 'v')
		pref := os.read_lines(os.join_path(lib, 'pref', 'pref.v'))!.filter(it.starts_with('pub const module_search_stop_marker = '))
		assert pref.len == 1
		os.write_file(os.join_path(dir, 'pref', 'pref.v'), 'module pref\n' + pref[0])!
		os.write_file(os.join_path(dir, 'strings', 'similarity.v'), 'module strings
pub fn dice_coefficient(a string, b string) f32 {
	if a == b { return f32(1.0) }
	return f32(0.0)
}
')!
		src := os.read_file(os.join_path(lib, 'util', 'util.v'))!
		decls := src.split_into_lines().filter(it.starts_with('pub const project_boundary_markers = ')
			|| it.starts_with('const max_suggestions_limit = ')
			|| it.starts_with('pub type CalculateSuggestionSimilarityFN = '))
		assert decls.len == 3
		input := os.join_path(dir, 'main.v')
		os.write_file(input, 'module main\nimport pref\nimport strings\n' + decls.join('\n') +
			'\n' + source_block(src, 'pub struct SuggestionParams {')! + "
struct Options {
	value f64 = -0.25
}
fn main() {
	println(project_boundary_markers[0])
	println(project_boundary_markers[3])
	println(max_suggestions_limit)
	params := SuggestionParams{}
	println(params.similarity_threshold == 0.5)
	println(params.similarity_fn('a', 'a') > params.similarity_threshold)
	println(params.similarity_fn('a', 'b') < params.similarity_threshold)
	opts := Options{}
	println(opts.value < 0.0)
}
")!
		program := os.join_path(dir, 'suggest')
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '.git\n.v.mod.stop\n200\ntrue\ntrue\ntrue\ntrue'
		for invalid in [
			'type Callback = fn (int) int\nfn wrong(x string) int { return 1 }\nstruct Bad { cb Callback = wrong }',
			'struct Bad { value f32 = true }',
			"const limit = \$d('limit', 1, 2)",
			"import pref\nconst names = ['a', pref.missing]",
		] {
			os.write_file(input, 'module main\n${invalid}\nfn main() {}')!
			build(dir, program + '.o') or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_startup_path_normalization() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_normalize_${os.getpid()}')
		os.mkdir_all(os.join_path(dir, 'os'))!
		defer { os.rmdir_all(dir) or {} }
		lib := os.join_path(@VMODROOT, 'vlib')
		wd := os.read_lines(os.join_path(lib, 'os', 'os.v'))!.filter(it.starts_with('pub const wd_at_startup = '))
		normalized := os.read_lines(os.join_path(lib, 'v', 'util', 'util.v'))!.filter(it.starts_with('const normalized_workdir = '))
		assert wd.len == 1 && normalized.len == 1
		os.write_file(os.join_path(dir, 'os', 'os.v'), "module os
${wd[0]}
fn getwd() string { return r'a\\b\\c' }
")!
		input := os.join_path(dir, 'main.v')
		os.write_file(input, "module main
import os
${normalized[0]}
fn main() {
	println(normalized_workdir)
	println(os.wd_at_startup)
	println('' + ('abc' + '') + '123')
	println(normalized_workdir.replace('/', ':').replace('a', 'A'))
	println(''.replace('a', 'b') + 'ok')
	println('a\\tb'.replace('\\t', '-'))
	println(('hello' + 'world') == 'helloworld')
}
")!
		program := os.join_path(dir, 'normalize')
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'a/b/c/\na\\b\\c\nabc123\nA:b:c:\nok\na-b\ntrue'
		for invalid in ["'s' + 2", "'s'.replace('s')", "'s'.replace('s', 5)", "'s'.replace(5, 's')",
			"'s'.replace('s', 'x', 'y')", "'s'.split('s', 'x')", "5.replace('s', 'x')"] {
			os.write_file(input, 'module main\nfn main() { println(${invalid}) }')!
			build(input, program + '.o') or { continue }
			assert false, 'accepted ${invalid}'
		}
		src := os.read_lines(os.join_path(lib, 'v', 'util', 'testsession', 'testsession.v'))!
		cache := src.filter(it.starts_with('const shared_object_cache = ') || it.starts_with('pub const shared_object_cache_pointer = '))
		assert cache.len == 2
		os.write_file(input, "module main
import os
${cache.join('\n')}
const output = os.wd_at_startup + '/' + 'logs'
fn main() {
	println(shared_object_cache_pointer)
	println(output)
}")!
		build(dir, program)!
		joined := os.exec([program])
		assert joined.exit_code == 0, joined.output
		assert joined.output.trim_space().split_into_lines() == [
			'v3_thirdparty_objs.shared',
			'a\\b\\c/logs',
		]
		for invalid in ["const a = 1 const b = a + 'x'", "const a = b + 'x' const b = a + 'y'",
			"const b = missing + 'x'"] {
			os.write_file(input, 'module main\n${invalid}\nfn main() { println(b) }')!
			build(input, program + '.o') or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_time_zone_path_and_mutex() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_zone_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		lib := os.join_path(@VMODROOT, 'vlib')
		src := os.read_file(os.join_path(lib, 'time', 'zoneinfo_files_nix.c.v'))!
		start := src.index('@[typedef]') or { return error('missing pthread_mutex_t') }
		end := src.index('// zoneinfo_getenv') or { return error('missing zoneinfo_getenv') }
		cfns := os.read_file(os.join_path(lib, 'builtin', 'cfns.c.v'))!
		decls := cfns.split_into_lines().filter(it.starts_with('fn C.pthread_mutex_lock(')
			|| it.starts_with('fn C.pthread_mutex_unlock('))
		assert decls.len == 2
		input := os.join_path(dir, 'zone.c.v')
		program := os.join_path(dir, 'zone')
		header := '@[has_globals]\nmodule main\n' + decls.join('\n') + '\n' + src[start..end]
		os.write_file(input, header + "
fn C.pthread_mutex_trylock(&C.pthread_mutex_t) i32
@[cinit]
__global other C.pthread_mutex_t = C.PTHREAD_MUTEX_INITIALIZER
const root = @VEXEROOT
fn init() {
	zoneinfo_loaders_lock()
	println(C.pthread_mutex_trylock(&zoneinfo_loaders_mutex) != 0)
	println(C.pthread_mutex_trylock(&other))
	C.pthread_mutex_unlock(&other)
	zoneinfo_loaders_unlock()
}
fn main() {
	println(C.pthread_mutex_trylock(&zoneinfo_loaders_mutex))
	zoneinfo_loaders_unlock()
	println(@VEXEROOT)
	println(zoneinfo_vroot_zip)
	println('\${root} => \${zoneinfo_vroot_zip}')
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		path := os.join_path(@VMODROOT, 'vlib', 'time', 'tzdata', 'zoneinfo.zip')
		assert run.output.trim_space() == 'true\n0\n0\n${@VMODROOT}\n${path}\n${@VMODROOT} => ${path}'
		for invalid in ['@[cinit] __global bad int = 0',
			'@[cinit] __global bad C.pthread_mutex_t = C.UNKNOWN',
			'__global bad C.pthread_mutex_t = C.PTHREAD_MUTEX_INITIALIZER',
			'fn copy() { x := zoneinfo_loaders_mutex }',
			'fn C.bad(&C.tm) fn wrong() { C.bad(&zoneinfo_loaders_mutex) }'] {
			os.write_file(input, header + invalid + '\nfn main() {}')!
			build(input, program + '.o') or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_darwin_pthread_fields() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_pthreads_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'locks.c.v')
		program := os.join_path(dir, 'locks')
		src := os.read_file(os.join_path(@VMODROOT, 'vlib', 'sync', 'sync_darwin.c.v'))!
		start := src.index('@[trusted]') or { return error('missing pthread declarations') }
		end := src.index('// new_mutex creates') or { return error('missing new_mutex') }
		header := 'module main\n' + src[start..end]
		os.write_file(input, header + '
fn (mut m Mutex) try_once() bool {
	if C.pthread_mutex_init(&m.mutex, unsafe { nil }) != 0 { return false }
	if C.pthread_mutex_lock(&m.mutex) != 0 { return false }
	busy := C.pthread_mutex_trylock(&m.mutex) != 0
	if C.pthread_mutex_unlock(&m.mutex) != 0 { return false }
	return busy && C.pthread_mutex_destroy(&m.mutex) == 0
}
fn main() {
	mut m := Mutex{}
	println(m.try_once())
	rw := &RwMutex{}
	a := RwMutexAttr{}
	println(C.pthread_rwlockattr_init(&a.attr))
	println(C.pthread_rwlock_init(&rw.mutex, &a.attr))
	println(C.pthread_rwlockattr_destroy(&a.attr))
	println(C.pthread_rwlock_rdlock(&rw.mutex))
	println(C.pthread_rwlock_unlock(&rw.mutex))
	println(C.pthread_rwlock_destroy(&rw.mutex))
	sem := &Semaphore{}
	attr := CondAttr{}
	println(C.pthread_mutex_init(&sem.mtx, unsafe { nil }))
	println(C.pthread_condattr_init(&attr.attr))
	println(C.pthread_cond_init(&sem.cond, &attr.attr))
	println(C.pthread_condattr_destroy(&attr.attr))
	println(C.pthread_cond_signal(&sem.cond))
	println(C.pthread_cond_destroy(&sem.cond))
	println(C.pthread_mutex_destroy(&sem.mtx))
}
')!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'true' + '\n0'.repeat(13)
		typed := '@[noalloc; trusted] fn C.take(&C.pthread_mutex_t)\n'
		os.write_file(input, header + typed + 'fn main() { m := Mutex{} C.take(&m.mutex) }')!
		build(input, program + '.o')!
		for invalid in [
			'fn main() { m := Mutex{} value := m.mutex }',
			'fn main() { m := Mutex{} ptr := &m.mutex }',
			'fn main() { m := RwMutex{} C.take(&m.mutex) }',
			'fn main() { m := Mutex{} C.take(m.mutex) }',
			'struct Bad { lock C.pthread_mutex_t = 0 } fn main() {}',
			'struct Bad { mut: lock C.pthread_cond_t } fn main() { mut b := Bad{} b.lock = 1 }',
			'@[trusted] fn main() {}',
		] {
			os.write_file(input, header + typed + invalid)!
			build(input, program + '.o') or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_sync_link_inputs() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_sync_inputs_${os.getpid()}')
		os.mkdir_all(os.join_path(dir, 'sync', 'stdatomic'))!
		defer { os.rmdir_all(dir) or {} }
		lib := os.join_path(@VMODROOT, 'vlib', 'sync')
		for name in ['tls_notd_ownership.v', 'tls_default.c.v', 'stdatomic/1.declarations.c.v'] {
			os.cp(os.join_path(lib, name), os.join_path(dir, 'sync', name))!
		}
		input := os.join_path(dir, 'main.v')
		os.write_file(input, 'module main
import sync
import sync.stdatomic
fn forward(p &i64) &i64 { return p }
fn main() {}
')!
		mut batch := load_sources(input)!
		compile(mut batch)!
		assert batch.objects == [os.join_path(lib, 'thread_helper.o'),
			os.join_path(@VMODROOT, 'thirdparty', 'stdatomic', 'nix', 'atomic.o')]
		// Exercise the constant values without linking the external atomic helpers.
		os.write_file(input, 'module main
pub const C.memory_order_relaxed i32
pub const C.memory_order_acquire i32
pub const C.memory_order_release i32
fn order(value i32) i32 { return value }
fn main() {
	println(order(C.memory_order_relaxed))
	println(order(C.memory_order_acquire))
	println(order(C.memory_order_release))
}
')!
		program := os.join_path(dir, 'orders')
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '0\n2\n3'
	}
}

fn test_metal_deferred_generic_callback() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_task_group_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'tasks.v')
		output := os.join_path(dir, 'tasks.o')
		src := os.read_file(os.join_path(@VMODROOT, 'vlib', 'sync', 'taskgroup.c.v'))!
		header := 'module main\n' + source_block(src, 'pub struct TaskGroup[T]')! +
			source_block(src, 'pub fn with_task_group[T]')!
		os.write_file(input, header + 'fn main() {}')!
		build(input, output)!
		for invalid in [
			header + 'fn main() { with_task_group[int]() }',
			header.replace('mut TaskGroup[T]', 'mut TaskGroup[T)') + 'fn main() {}',
			header.replace('group.cancel()', 'group.cancel(]') + 'fn main() {}',
		] {
			os.write_file(input, invalid)!
			build(input, output) or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_module_init_and_native_mutex() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_mutex_${os.getpid()}')
		os.mkdir_all(os.join_path(dir, 'os'))!
		defer { os.rmdir_all(dir) or {} }
		os.mkdir(os.join_path(dir, 'bridge'))!
		os.mkdir(os.join_path(dir, 'trace'))!
		os.cp(os.join_path(@VMODROOT, 'vlib', 'os', 'execute_lock_nix.c.v'),
			os.join_path(dir, 'os', 'execute_lock_nix.c.v'))!
		cfns := os.read_file(os.join_path(@VMODROOT, 'vlib', 'builtin', 'cfns.c.v'))!
		decls := cfns.split_into_lines().filter(it.starts_with('fn C.pthread_mutex_init(')
			|| it.starts_with('fn C.pthread_mutex_lock(') || it.starts_with('fn C.pthread_mutex_unlock('))
		assert decls.len == 3
		os.write_file(os.join_path(dir, 'os', 'support.c.v'), 'module os\n' + decls.join('\n') + '
pub fn exercise() {
    v_os_execute_lock()
    println(v_os_execute_mutex_ptr() == v_os_execute_mutex_ptr())
    v_os_execute_unlock()
}
')!
		os.write_file(os.join_path(dir, 'trace', 'trace.v'), "module trace
fn init() { println('trace') }
pub fn ready() bool { return true }
")!
		os.write_file(os.join_path(dir, 'bridge', 'bridge.v'), 'module bridge
import trace
pub fn ready() bool { return trace.ready() }
')!
		os.write_file(os.join_path(dir, 'main.v'), "module main
import os as system
import bridge
fn init() { println('init') }
fn main() {
    if bridge.ready() {
        system.exercise()
        system.exercise()
    }
}
")!
		program := os.join_path(dir, 'program')
		build(dir, program)!
		result := os.exec([program])
		assert result.exit_code == 0, result.output
		assert result.output.trim_space() == 'trace\ninit\ntrue\ntrue'
	}
}

fn test_metal_flat_node_constant() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_flat_node_${os.getpid()}')
		os.mkdir_all(os.join_path(dir, 'token'))!
		defer { os.rmdir_all(dir) or {} }
		lib := os.join_path(@VMODROOT, 'vlib', 'v')
		flat := os.read_file(os.join_path(lib, 'flat', 'flat.v'))!
		token := os.read_file(os.join_path(lib, 'token', 'position.v'))!
		os.write_file(os.join_path(dir, 'token', 'pos.v'), 'module token\n' +
			source_block(token, 'pub struct Pos {')!)!
		decl := flat.split_into_lines().filter(it.starts_with('const empty_node_value ='))
		assert decl.len == 1
		input := os.join_path(dir, 'main.v')
		os.write_file(input, 'module main\nimport token\n' + decl[0] + '\n' +
			source_block(flat, 'pub enum NodeKind as u8 {')! +
			source_block(flat, 'pub enum Op as u8 {')! + source_block(flat, 'pub struct Node {')! + "
fn main() {
	mut n := empty_node_value
	n.value = 'local'
	println(n.value)
	println(empty_node_value.value.len)
	println(empty_node_value.pos.id)
	println(empty_node_value.kind == .empty)
	println(empty_node_value.op == .none)
}
")!
		program := os.join_path(dir, 'node')
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'local\n0\n0\ntrue\ntrue'
		for invalid in [
			'const x = Unknown{}',
			'struct Item { id int @[required] } const x = Item{}',
			'enum Kind { one } const x = Kind{}',
		] {
			os.write_file(input, invalid + '\nfn main() {}')!
			build(input, program + '.o') or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_large_struct_fields() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_large_record_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'large')
		mut fields := ''
		for i in 0 .. 4096 {
			fields += 'field_${i} int' + if i == 63 { ' @[required]\n' } else { '\n' }
		}
		header := 'struct Large {\nmut:\n' + fields + '}\n'
		os.write_file(input, header + '
fn main() {
	mut item := Large{field_63: 63, field_64: 64, field_128: 128, field_254: 254, field_4095: 7}
	original := item
	item.field_254 = 255
	item.field_4095 = 9
	println(item.field_63)
	println(item.field_64)
	println(item.field_128)
	println(original.field_254)
	println(item.field_254)
	println(original.field_4095)
	println(item.field_4095)
}
')!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '63\n64\n128\n254\n255\n7\n9'
		for invalid in [
			header + 'fn main() { item := Large{field_95: 1} }',
			header.replace('field_64 int', 'field_64 int @[required]') + 'fn main() {}',
			header.replace('field_4095 int', 'field_4095 int\nextra int') + 'fn main() {}',
		] {
			os.write_file(input, invalid)!
			build(input, program + '.o') or { continue }
			assert false, 'accepted invalid large struct'
		}
	}
}

fn test_metal_flat_payload_storage() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_flat_payload_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		lib := os.join_path(@VMODROOT, 'vlib', 'v', 'flat')
		flat := os.read_file(os.join_path(lib, 'flat.v'))!
		lists := os.read_file(os.join_path(lib, 'type_text_list.v'))!
		globals := flat.split_into_lines().filter(it.starts_with('__global g_canonical_comptime_payload ')
			|| it.starts_with('__global g_empty_source_type_ids ')
			|| it.starts_with('__global g_empty_payload_texts '))
		assert globals.len == 3
		input := os.join_path(dir, 'main.v')
		header := '@[has_globals]\nmodule main\n'
		os.write_file(input, header + globals.join('\n') + '\n' +
			source_block(flat, 'pub struct NodePayload {')! +
			source_block(flat, 'pub struct LifetimeSyntax {')! +
			source_block(lists, 'pub struct TypeTextList {')! +
			source_block(flat, 'struct WideTextProbe {')! + "
fn main() {
	probe := WideTextProbe{}
	println(probe.ptrs == unsafe { nil })
	println(probe.vals == unsafe { nil })
	println(g_canonical_comptime_payload.generic_constraints.ids.len)
	println(g_empty_source_type_ids.len)
	println(g_empty_payload_texts.len)
	g_canonical_comptime_payload = NodePayload{integer_range: 'updated'}
	println(g_canonical_comptime_payload.integer_range)
	g_empty_source_type_ids = [u32(123)]
	println(g_empty_source_type_ids[0])
}
")!
		program := os.join_path(dir, 'payload')
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'true\ntrue\n0\n0\n0\nupdated\n123'
		os.mkdir(os.join_path(dir, 'lib'))!
		os.write_file(os.join_path(dir, 'lib', 'item.v'), 'module lib\n@[noinit]\npub struct Item {}')!
		for invalid in [
			'import lib\n__global item lib.Item',
			'fn use(p &voidptr) {} fn wrong(p &u64) { use(p) }',
			'fn use(p &string) {} fn wrong(p &voidptr) { use(p) }',
			'__global ids []u32 = []int{}',
			'__global ids []u32 = []u32{len: 2}',
			'struct Item { id int @[required] } __global item Item',
		] {
			os.write_file(input, header + invalid + '\nfn main() {}')!
			build(input, program + '.o') or {
				if invalid.starts_with('import lib') {
					assert err.msg().contains('main.v:4:15:'), err.msg()
				}
				continue
			}
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_builtin_type_constants() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_universe_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'universe')
		types := os.join_path(@VMODROOT, 'vlib', 'v', 'types')
		src := os.read_file(os.join_path(types, 'type.v'))!
		universe := os.read_file(os.join_path(types, 'universe.v'))!
		// Compile the actual platform setters and all builtin constants with just
		// the Type variants they use. Several fields borrow later declarations.
		start := universe.index('__global platform_int_c_type') or { return error('missing platform globals') }
		end := universe.index('// is_builtin_type_name') or { return error('missing end of builtin types') }
		variants := ['Void', 'String', 'Char', 'Rune', 'ISize', 'USize', 'Nil', 'None', 'Primitive',
			'Pointer']
		mut header := '@[has_globals]\nmodule main\n@[flag]\n' + source_block(src, 'pub enum Properties {')!
		for name in variants {
			header += source_block(src, 'pub struct ${name} {')!
		}
		header += 'type Type = ' + variants.join(' | ') + '\n' +
			src.split_into_lines().filter(it.starts_with('pub const empty_type = ')).join('\n') + '\n'
		os.write_file(input, header + universe[start..end] + '
const another = Pointer{base_type: &builtin_u8_type}
__global delta = -5

fn main() {
	println(platform_int_c_spelling())
	println(platform_int_bits())
	set_platform_int_bits(32)
	println(platform_int_c_spelling())
	println(platform_int_bits())
	set_portable_platform_int()
	println(platform_int_c_spelling())
	set_platform_int_bits(64)
	println(platform_int_c_spelling())
	println(platform_int_bits())
	println(delta)
	delta = 3
	println(delta)
	println(int(u128_.size))
	println(int(u8_.props))
	println(u8_.props == (Properties.integer | .unsigned))
	println(int(f32_.size))
	println(voidptr(another.base_type) == voidptr(byteptr_.base_type))
	println(voidptr(voidptr_.base_type) == voidptr(empty_type))
	println(voidptr(voidptr_.base_type) != voidptr(charptr_.base_type))
	value := *byteptr_.base_type
	if value is Primitive {
		println(int(value.size))
	}
}')!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'i64\n64\ni32\n32\n__v_int\ni64\n64\n-5\n3\n128\n12\ntrue\n32\ntrue\ntrue\ntrue\n8'
		for invalid in [
			"__global width = 64 fn main() { width = 'i64' }",
			"__global spelling = 'i64' fn main() { spelling = 32 }",
			"const spelling = 'i64' fn main() { spelling = 'i32' }",
			'__global enabled = false fn main() { enabled = 1 }',
			'__global enabled = read() fn read() bool { return true } fn main() { enabled = false }',
			'__global width = read() fn read() int { return 64 } fn main() { width = 32 }',
			'struct Data { size u16 } const item = Data{size: 65536} fn main() {}',
			'struct Data { size u16 } const item = Data{size: -1} fn main() {}',
			'struct Data { size u16 } const item = Data{other: 1} fn main() {}',
			'struct Data { size u16 @[required] } const item = Data{} fn main() {}',
			'enum Kind { a b } fn main() { x := Kind.a | .b }',
			'@[flag] enum Kind { a b } enum Other { c } fn main() { x := Kind.a | Other.c }',
			'struct Data { ptr &int } const x = 5 const item = Data{ptr: &x} fn main() {}',
		] {
			os.write_file(input, '@[has_globals]\nmodule main\n' + invalid)!
			build(input, program + '.o') or { continue }
			assert false, 'unexpectedly compiled ${invalid}'
		}
	}
}

fn test_metal_type_payload_references() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_payloads_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'payloads')
		types := os.join_path(@VMODROOT, 'vlib', 'v', 'types')
		src := os.read_file(os.join_path(types, 'type.v'))!
		interner := os.read_file(os.join_path(types, 'type_interner.v'))!
		// Keep the forward declarations and both equality methods from the compiler.
		unknown := source_block(src, 'pub struct Unknown {')! +
			source_block(src, 'pub fn (a Unknown) ==')! +
			src.split_into_lines().filter(it.starts_with('const empty_unknown_data = ')
				|| it.starts_with('pub type UnknownDataRef = ')).join('\n') + '\n' +
			source_block(src, 'pub struct UnknownData {')!
		header := 'module main\n' + unknown +
			'fn reason(ref UnknownDataRef) string { return ref.reason }\n@[flag]\n' +
			source_block(src, 'pub enum Properties {')! +
			source_block(src, 'pub struct Primitive {')! +
			source_block(src, 'pub struct Struct {')! +
			source_block(src, 'pub struct Void {')! +
			'type Type = Void | Unknown | Primitive | Struct\n' +
			source_block(src, 'pub fn (a Type) ==')! +
			source_block(interner, 'pub fn semantic_types_equal(')!
		// The reduced nested comparison ignores placeholder to distinguish sum dispatch
		// from the field-by-field comparison used by Unknown.
		os.write_file(input, header + "
fn semantic_types_equal_nested(a &Type, b &Type) bool {
	if a is Unknown {
		if b is Unknown {
			return a.reason == b.reason && a.generic == b.generic
		}
		return false
	}
	return b is Void
}

fn main() {
	a := Unknown{}
	b := Unknown{reason: 'first', placeholder: 7, generic: true}
	c := Unknown{reason: 'second'}
	d := Unknown{}
	p := &UnknownData{reason: 'given'}
	e := Unknown{UnknownDataRef: p}
	println(voidptr(a.UnknownDataRef) == voidptr(d.UnknownDataRef))
	println(voidptr(a.UnknownDataRef) != voidptr(b.UnknownDataRef))
	println(a.reason.len)
	println(b.reason)
	println(b.placeholder == u32(7))
	println(b.generic)
	println(c.reason)
	println(c.generic)
	println(reason(e.UnknownDataRef))
	println(voidptr(p) == voidptr(e.UnknownDataRef))

	prefix := 'fir'
	f := Unknown{reason: prefix + 'st', placeholder: 7, generic: true}
	println(a == d)
	println(b == f)
	println(b != c)
	println(b == Unknown{reason: 'first', placeholder: 7})
	println(b == Unknown{reason: 'first', placeholder: 8, generic: true})
	println(b == Unknown{reason: 'other', placeholder: 7, generic: true})

	left := Type(b)
	right := Type(Unknown{reason: 'first', placeholder: 9, generic: true})
	println(left == right)
	println(left != right)
	println(left != Type(Void{}))
	println(Type(Void{}) == Type(Void{}))
	println(Type(Struct{name_id: 4}) != Type(Struct{name_id: 5}))
}")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'true\ntrue\n0\nfirst\ntrue\ntrue\nsecond\nfalse\ngiven\ntrue\ntrue\ntrue\ntrue\nfalse\nfalse\nfalse\ntrue\nfalse\ntrue\ntrue\ntrue'
		for invalid in [
			'type Bad = &Missing fn main() {}',
			'type Bad = &Other type Other = &Bad fn main() {}',
			'struct Bad { UnknownDataRef = nil } fn main() {}',
			'struct Other {} const wrong = &Other{} struct Bad { UnknownDataRef = wrong } fn main() {}',
			'fn main() { x := Unknown{UnknownDataRef: empty_unknown_data, generic: true} }',
			'fn main() { x := Unknown{generic: true, UnknownDataRef: empty_unknown_data} }',
			'fn main() { x := Unknown{UnknownDataRef: unsafe { nil }} }',
			'struct Other {} type Both = Unknown | Other fn (a Both) == (b Other) bool { return true } fn main() {}',
			'struct Other {} type Both = Unknown | Other fn (a Both) == (b Both) int { return 1 } fn main() {}',
		] {
			os.write_file(input, 'module main\n' + unknown + invalid)!
			build(input, program + '.o') or { continue }
			assert false, 'unexpectedly compiled ${invalid}'
		}
	}
}

fn test_metal_checker_array_references() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_chunks_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		checker := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'types', 'checker_parallel.v'))!
		header := 'module main\n' + source_block(checker, 'struct CheckWorkItem {')!
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'worker')
		// Keep the original address across append, including for an indirect mut parameter.
		os.write_file(input, header + '
fn chunk_cost(chunks &[][]CheckWorkItem, i int) int {
	chunk := unsafe { chunks[i] }
	mut cost := 0
	for item in chunk {
		cost += item.cost + 1
	}
	return cost + chunks.len
}

fn restored(ptr voidptr, index int) int {
	chunks := unsafe { &[][]CheckWorkItem(ptr) }
	return chunk_cost(chunks, index)
}

fn total(items []CheckWorkItem) int {
	mut n := 0
	for item in items { n += item.cost }
	return n
}

fn from_items(ptr voidptr) int {
	items := unsafe { &[]CheckWorkItem(ptr) }
	return total(*items)
}

fn borrow(mut items []CheckWorkItem) int {
	addr := unsafe { voidptr(&items) }
	items << CheckWorkItem{cost: 11}
	return from_items(addr)
}

fn main() {
	mut chunks := [][]CheckWorkItem{}
	chunks << [CheckWorkItem{cost: 7}]
	address := unsafe { voidptr(&chunks) }
	chunks << [CheckWorkItem{cost: 2}, CheckWorkItem{cost: 3}]
	println(restored(address, 1))
	println(chunk_cost(&chunks, 0))
	println(chunk_cost(chunks, 1))
	mut items := [CheckWorkItem{cost: 5}]
	println(borrow(mut items))
	println(items.len)
}')!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '9\n10\n9\n16\n2'
		for invalid in [
			'items := [1] read(&items)',
			'items := [[1]] read(items)',
			'items := []CheckWorkItem{} read(items)',
			'items := [2]int{} read(&items)',
			'ptr := unsafe { nil } read(&[][]CheckWorkItem(ptr))',
			'read(unsafe { &[][]CheckWorkItem(1) })',
			'items := [][]CheckWorkItem{} p := unsafe { &items } println(p[0].len)',
		] {
			os.write_file(input, header + 'fn read(chunks &[][]CheckWorkItem) { println(chunks.len) }\nfn main() { ${invalid} }')!
			build(input, program + '.o') or { continue }
			assert false, 'unexpectedly compiled ${invalid}'
		}
	}
}

fn test_metal_type_parameter_classes() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_classes_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'classes')
		os.write_file(input, "module main

fn classes_for(key u32, options []u32) map[u32][][]u32 {
	mut classes := map[u32][][]u32{}
	classes[key] = [options.clone(), [u32(23)]]
	return classes
}

fn main() {
	key := u32(42)
	classes := classes_for(key, [u32(3), u32(8)])
	println(classes[key].len)
	println(classes[key][0][1] == u32(8))
	println(classes[u32(9)].len)
	for name, groups in classes {
		println(name == key)
		println(groups[1][0] == u32(23))
	}
	mut table := map[string]map[int][][]string{}
	table['a'][1] = [['b']]
	println(table['a'][1][0][0])
}")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '2\ntrue\n0\ntrue\ntrue\nb'
		for invalid in ['[u32(1)]', '[[1]]', '[[[u32(1)]]]'] {
			os.write_file(input, 'fn main() { mut m := map[u32][][]u32{} m[u32(0)] = ${invalid} }')!
			build(input, program + '.o') or { continue }
			assert false, 'unexpectedly compiled ${invalid}'
		}
	}
}

fn test_metal_checker_register_pressure() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_pressure_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		types := os.join_path(@VMODROOT, 'vlib', 'v', 'types')
		pressure := os.read_file(os.join_path(types, 'checker_asm_raw_pressure.v'))!
		clobbers := os.read_file(os.join_path(types, 'checker_asm_raw_clobbers.v'))!
		sets := pressure.find_between('const inline_asm_raw_pressure_sets = [', '\n]')
		gp := clobbers.find_between('const inline_asm_raw_gp_registers = [', ']!')
		assert sets != '' && gp != ''
		header := 'module main\n' + source_block(pressure, 'struct InlineAsmRawRegisterSet {')! +
			source_block(pressure, 'struct InlineAsmRawPressureOperand {')!
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'pressure')
		os.write_file(input, header + "
const inline_asm_raw_pressure_sets = [${sets}
]
const inline_asm_raw_gp_registers = [${gp}]!
fn show(value InlineAsmRawPressureOperand) {
	if value.literal == none { println('absent') }
	if n := value.literal {
		if n == u64(0) { println('zero') }
	}
	number := value.literal or { u64(3) }
	if number == u64(3) { println('fallback') }
	if number == u64(1) << 63 { println('high') }
}
fn main() {
	for item in inline_asm_raw_pressure_sets {
		println(item.registers.len)
	}
	println(inline_asm_raw_pressure_sets[2].registers[14])
	show(InlineAsmRawPressureOperand{})
	show(InlineAsmRawPressureOperand{literal: u64(0)})
	show(InlineAsmRawPressureOperand{literal: u64(1) << 63})
}")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '4\n7\n15\nr15\nabsent\nfallback\nzero\nhigh'
		for invalid in ['[InlineAsmRawRegisterSet{}, InlineAsmRawPressureOperand{}]',
			'[InlineAsmRawPressureOperand{literal: true}]'] {
			os.write_file(input, header + 'const bad = ${invalid}\nfn main() { println(bad.len) }')!
			build(input, program + '.o') or { continue }
			assert false, 'unexpectedly compiled ${invalid}'
		}
	}
}

fn test_metal_fastc_primitive_masks() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_masks_${os.getpid()}')
		os.mkdir_all(os.join_path(dir, 'flat'))!
		defer { os.rmdir_all(dir) or {} }
		root := os.join_path(@VMODROOT, 'vlib', 'v')
		src := os.read_file(os.join_path(root, 'gen', 'fastc', 'primitive_type_masks.v'))!
		// Assign stable IDs in declaration order without bootstrapping the interner.
		lines := os.read_lines(os.join_path(root, 'flat', 'source_types.c.v'))!
		mut ids := ['module flat']
		for line in lines {
			if line.starts_with('pub const source_type_') && line.contains(' = source_type_id(') {
				ids << line.all_before(' = ') + ' = u32(${ids.len})'
			}
		}
		os.write_file(os.join_path(dir, 'flat', 'ids.v'), ids.join('\n'))!
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'masks')
		os.write_file(input, src.replace('module fastc', 'module main').replace('import v.flat',
			'import flat') + '
const fastc_type_unsigned_int = u32(30)
fn main() {
	println(fastc_scalar_type_mask.contains(flat.source_type_bool))
	println(fastc_integer_type_mask.contains(flat.source_type_bool))
	println(fastc_integer_type_mask.contains(fastc_type_unsigned_int))
	println(fastc_plain_arithmetic_value_type(flat.source_type_f64))
	println(fastc_plain_arithmetic_value_type(flat.source_type_string))
	range_mask := fastc_primitive_type_mask([u32(74), u32(11), u32(15)])
	println(range_mask.contains(u32(74)))
	println(range_mask.contains(u32(10)))
	println(range_mask.contains(u32(75)))
}
')!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'true\nfalse\ntrue\ntrue\nfalse\ntrue\nfalse\nfalse'
		for invalid in ["[1, 'wrong']", "['wrong']", '[1, 2)', '[1, 2], [3]'] {
			os.write_file(input, 'const bad = first(${invalid})
fn first(xs []int) int { return xs[0] }
fn main() { println(bad) }')!
			build(input, program + '.o') or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_runtime_shifts() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_shifts_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'shifts')
		os.write_file(input, 'module main
const bits = 1
fn show(n int) {
	println(i64(-16) >> n)
	println(i32(-16) >> n)
	println(u64(1) << n)
	println(u32(1) << n)
}
fn main() {
	bits := 2
	println(1 << bits)
	show(3)
	show(32)
	show(64)
	show(-1)
}
')!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '4\n-2\n-2\n8\n8\n-1\n0\n4294967296\n0\n0\n0\n0\n0\n0\n0\n0\n0'
	}
}

fn test_metal_checker_startup_calls() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_call_cmp_${os.getpid()}')
		os.mkdir_all(os.join_path(dir, 'env'))!
		defer { os.rmdir_all(dir) or {} }
		os.write_file(os.join_path(dir, 'env', 'env.v'), "module env
pub fn getenv(name string) string {
	println(name)
	return ''
}
")!
		checker := os.read_lines(os.join_path(@VMODROOT, 'vlib', 'v', 'types', 'checker.v'))!
		conditions := checker.filter(it.starts_with('const overlay_range_enabled = '))
		assert conditions.len == 1
		os.mkdir_all(os.join_path(dir, 'util'))!
		os.write_file(os.join_path(dir, 'util', 'names.v'), "module util
pub fn x86_asm_register_names() []string { return ['eax', 'ebx'] }")!
		assembly := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'types', 'checker_asm.v'))!
		registers := assembly.split_into_lines().filter(it.starts_with('const inline_asm_x86_registers = '))
		assert registers.len == 1
		name_set := source_block(assembly, 'fn inline_asm_name_set(')!
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'enabled')
		os.write_file(input, 'module main\nimport env as os\nimport util\n' + name_set + registers[0] + '\n' + conditions[0] + "
const changed = local() != 'yes'
fn local() string { return 'yes' }
fn enabled() bool { return overlay_range_enabled }
fn main() {
	println(enabled())
	println(enabled())
	println(changed)
	println(inline_asm_x86_registers['eax'])
	println(inline_asm_x86_registers['missing'])
}")!
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'V3_NO_OVERLAY_RANGE\ntrue\ntrue\nfalse\ntrue\nfalse'
		for invalid in ["number() == ''", "number() != '1'", "missing() == ''", 'number(number())',
			'consume(number())', 'consume(missing())'] {
			os.write_file(input, 'module main\nconst bad = ${invalid}\nfn number() int { return 1 }\nfn consume(text string) string { return text }\nfn main() { println(bad) }')!
			build(input, program + '.o') or { continue }
			assert false, 'unexpectedly compiled ${invalid}'
		}
	}
}

fn test_metal_constant_calls_and_string_interpolation() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_constant_calls_${os.getpid()}')
		os.mkdir_all(os.join_path(dir, 'helper'))!
		defer { os.rmdir_all(dir) or {} }
		gen := os.join_path(@VMODROOT, 'vlib', 'v', 'gen', 'c')
		keys := os.read_lines(os.join_path(gen, 'fn.v'))!.filter(it.starts_with('const builtin_map_set_fn_key = '))
		assert keys.len == 1
		make_key := source_block(os.read_file(os.join_path(gen, 'cleanc.v'))!, 'fn fn_decl_module_key(')!
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'calls')
		os.write_file(os.join_path(dir, 'helper', 'helper.v'), r"module helper
pub fn combine(a string, b string, c string) string {
	println('combine')
	return '${a}${b}::${c}!'
}
pub fn blank() string { return '' }
")!
		os.write_file(input, 'module main\nimport helper\n' + keys[0] + '\n' + make_key + r"
const triple = helper.combine('A', 'B', 'C')
const blank = helper.blank()
const prefix = 'pre' + 'fix'
fn decorate(a string, b string) string {
	t := '${a}${b}'
	return '${prefix} <${t}> ${b}\x2f${a}'
}
fn simple(v string) string { return '${v}' }
fn main() {
	println(builtin_map_set_fn_key.len)
	println(builtin_map_set_fn_key[7])
	println(builtin_map_set_fn_key == 'builtin\x01map.set')
	println(triple)
	println(triple)
	println(blank.len)
	println(decorate('hé', ''))
	println(helper.combine('1', simple('2'), decorate('a', 'b')))
	mut part := 'left'
	println('a${part}b')
	part = 'right'
	println('${part}${part}')
	println(r'\x01')
}")!
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space().split_into_lines() == ['combine', '15', '1', 'true', 'AB::C!',
			'AB::C!', '0', 'prefix <hé> /hé', 'combine', '12::prefix <ab> b/a!', 'aleftb',
			'rightright', r'\x01']
		for invalid in [
			"const key = fn_decl_module_key('a', 'b', 'c')\nfn main() {}",
			"const key = fn_decl_module_key('a',)\nfn main() {}",
			r"fn main() { println('\x00') }",
			r"fn main() { println('\xg1') }",
			r"fn main() { println('\x1') }",
		] {
			os.write_file(input, 'module main\n' + make_key + invalid)!
			build(input, program + '.o') or { continue }
			assert false, 'unexpectedly compiled ${invalid}'
		}
	}
}

fn test_metal_large_startup_frame() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_large_startup_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'program')
		mut lines := ['module main', 'const first = resolve()']
		// Place a forward dependency across the old slot limit. Check both
		// sides of the page boundary and the largest scaled load offset.
		for count in [255, 256, 257, 2048] {
			for i in lines.len - 1 .. count - 1 {
				lines << "const item_${i} = identity('${i}')"
			}
			os.write_file(input, lines.join('\n') + "
const last = finish()
fn resolve() string {
	println('resolve')
	return last
}
fn finish() string {
	println('finish')
	return 'ready'
}
fn identity(value string) string { return value }
fn main() {
	println(first)
	println(item_1)
	println(item_${count-2})
	println(last)
}")!
			build(input, program)!
			run := os.exec([program])
			assert run.exit_code == 0, run.output
			assert run.output.trim_space() == 'finish\nresolve\nready\n1\n${count - 2}\nready'
		}
		for extra, expected in {
			'const last = resolve()':                                  'cyclic constant initializer'
			"const last = identity('ok')\nconst overflow = resolve()": 'compiler capacity exceeded'
		} {
			os.write_file(input, lines.join('\n') + '\n' + extra + '
fn resolve() string { return last }
fn identity(value string) string { return value }
fn main() { println(first) }')!
			build(input, program + '.o') or {
				assert err.msg().contains(expected), err.msg()
				continue
			}
			assert false, 'expected ${expected}'
		}
	}
}

fn test_metal_interpolates_method_chains() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_method_interpolation_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'calls')
		os.write_file(input, r"module main

const sep = '\x1f'

struct Stamp {
	value int
}

struct Item {
	stamp Stamp
}

fn make(n int) Stamp {
	println(n)
	return Stamp{value: n}
}

fn (s Stamp) next() Stamp {
	return Stamp{value: s.value + 1}
}

fn (s Stamp) unix() i64 {
	return i64(s.value)
}

fn (s Stamp) label(prefix string, suffix string) string {
	return '${prefix}${s.value}${suffix}'
}

fn combine(a string, b string, c string) string {
	return a + b + c
}

fn main() {
	n := 17
	i := Item{stamp: Stamp{value: n}}
	end := '!'
	parts := ['a', 'b']
	println('t=${make(n).next().unix()}')
	println('${i.stamp.next().value}:${i.stamp.label('id=', end)}')
	println('${make(n).label('(', ')').len}')
	println('${combine('ab', '\x43', r'd$')}')
	println('${parts.join(sep)}:${parts.join(end)}')
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output == '17\nt=18\n18:id=17!\n17\n4\nabCd\$\na\x1fb:a!b\n'

		os.mkdir(os.join_path(dir, 'os'))!
		os.mkdir(os.join_path(dir, 'time'))!
		os.write_file(os.join_path(dir, 'os', 'os.v'), "module os
@[params]
pub struct MkdirParams {
pub:
	mode u32 = 0o777
}
pub fn dir(path string) string { return 'parent' }
pub fn mkdir_all(path string, opts MkdirParams) ! {}
pub fn cache_dir() string { return '' }
pub fn home_dir() string { return '' }
pub fn join_path(a string, b string) string { return a + '/' + b }
pub fn is_link(path string) bool { return path != 'stale' }
pub fn is_dir(path string) bool { return true }
pub fn getpid() int { return 42 }
pub fn rename(path string, dest string) ! {
	if path != 'cache' { return error('denied') }
	println(dest)
}
")!
		os.write_file(os.join_path(dir, 'time', 'time.v'), 'module time
pub struct Time {
	unix i64
}
pub fn now() Time { return Time{unix: 1234} }
pub fn (t Time) unix() i64 { return t.unix + 1 }
fn (t Time) hidden() int { return 1 }
')!
		check := launcher_function('toolcache.v', 'prepare_default_tool_cache_root')!
		os.write_file(input, "module main
import os
import time
fn tool_cache_root_can_stage(path string) bool { return path != 'stale' }
fn make_tool_cache_root_private(path string) {}
fn tool_cache_parents_are_trusted(path string) bool { return true }
fn tool_cache_parent_problems(path string) []string { return [] }
fn tool_cache_is_verbose() bool { return false }
${check}
fn main() {
	println(prepare_default_tool_cache_root('cache').len)
	println(prepare_default_tool_cache_root('stale').len)
	println(prepare_default_tool_cache_root('link')[0])
}
")!
		build(input, program)!
		cache := os.exec([program])
		assert cache.exit_code == 0, cache.output
		assert cache.output == 'cache.untrusted-1235-42\n0\n0\n' +
			'it is a symbolic link, and it could not be moved aside: denied\n'

		source := r"module main
import time
struct Counter {
mut:
	n int
}
fn (mut c Counter) change() int {
	c.n = c.n + 1
	return c.n
}
fn (c Counter) read() !int { return c.n }
fn (c Counter) add(n int) int { return c.n + n }
fn main() {
	mut a := Counter{}
	fixed := Counter{}
	s := 'x'
	n := 2
	parts := ['one', 'two']
	println('${a.add(n)}')
}
"
		os.write_file(input, source)!
		build(input, program)!
		assert os.exec([program]).output == '2\n'
		for invalid in ['time.now().hidden()', 'time.now().unix', 'time.now().unix(s)',
			'time.now().missing()', 'fixed.change()', 'a.read()', "a.add('wrong')", 'a.add()',
			'a.add(n, n)', 'a.add(n)extra', 'parts.join(n)', r"parts.join('\x00')", r"parts.join('\xzz')"] {
			os.write_file(input, source.replace('a.add(n)', invalid))!
			build(input, program) or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_interpolates_calls_with_local_arguments() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_interpolated_calls_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'calls')
		os.write_file(input, r"module main

fn trace(n int) int {
	println(n)
	return -n
}

fn label(s string, n int) string {
	return '${s}.${n}'
}

fn bytes_of(s string) []u8 {
	return s.bytes()
}

fn main() {
	name := 'é'
	first := 1
	second := 2
	data := [u8(0), 15, 128, 255]
	println('a${trace(first)}b${trace(second)}c')
	println('${label( name, second )}:${label(name,first).len}')
	println('${data.hex()}:${bytes_of(name).hex()}')
	empty := ''
	println('[${bytes_of(empty).hex()}]')
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output == '1\n2\na-1b-2c\né.2:4\n000f80ff:c3a9\n[]\n'
		os.mkdir(os.join_path(dir, 'os'))!
		os.write_file(os.join_path(dir, 'os', 'os.v'), "module os
pub fn dir(path string) string { return path.all_before('/') }
pub fn mkdir_all(path string) ! { return error('denied') }
fn hidden(path string) string { return path }
")!
		os.write_file(input, r"module main
import os

fn problems(candidate string) []string {
	os.mkdir_all(os.dir(candidate)) or {
		return ['cannot create `${os.dir(candidate)}`: ${err.msg()}']
	}
	return []
}

fn main() {
	println(problems('cache/tool')[0])
}
")!
		build(input, program)!
		failure := os.exec([program])
		assert failure.exit_code == 0, failure.output
		assert failure.output == 'cannot create `cache`: denied\n'
		for invalid in ['os.hidden(s)', 'os.mkdir_all(s)', 'os.dir(n)', 'os.dir(missing)',
			'os.dir(s, s)', 'os.dir(s).hex()', 'data.hex(n)', 'change(data)'] {
			os.write_file(input, "module main
import os
fn change(mut x []u8) int { return x.len }
fn main() {
	s := 'path'
	n := 1
	data := s.bytes()
	println('\${${invalid}}')
}
")!
			build(input, program) or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_named_params_arguments() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_named_params_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'named')
		os.write_file(input, r"module main

@[params]
struct Options {
	mode u32 = 0o777
	title string = 'default'
	quiet bool
}

@[params]
struct Required {
	count int @[required]
}

struct Printer {
	id int
}

fn show(prefix string, opts Options) string {
	if opts.quiet { return prefix }
	return '${prefix}:${opts.title}:${opts.mode}'
}

fn (p Printer) add(opts Required) int {
	return p.id + opts.count
}

fn main() {
	p := Printer{id: 2}
	println(show('empty'))
	println(show('cache', mode: 0o700))
	println(show('outer', title: show('inner', quiet: true), mode: 3))
	println(p.add(count: 5))
	println(p.add(count: p.add(count: 6)))
	println(show('explicit', Options{title: 'x'}))
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output == 'empty:default:511\ncache:default:448\nouter:inner:3\n7\n10\nexplicit:x:511\n'

		os.mkdir(os.join_path(dir, 'os'))!
		src := os.read_file(os.join_path(@VMODROOT, 'vlib', 'os', 'os.v'))!
		os.write_file(os.join_path(dir, 'os', 'os.v'), 'module os\n' +
			source_block(src, '@[params]\npub struct MkdirParams {')! + '
pub fn is_dir(path string) bool { return false }
pub fn dir(path string) string { return path }
pub fn mkdir_all(path string, params MkdirParams) ! {}
pub fn mkdir(path string, params MkdirParams) ! { println(params.mode) }
@[params]
pub struct Private {
	hidden int
}
pub fn read(opts Private) int { return opts.hidden }
')!
		check := launcher_function('toolcache.v', 'tool_cache_candidate_problems')!
		os.write_file(input, "module main
import os
fn prepare_default_tool_cache_root(path string) []string { return [] }
fn directory_is_writable(path string) bool { return true }
fn tool_cache_root_problem(path string) string { return '' }
${check}
fn main() {
	println(tool_cache_candidate_problems('cache', false).len)
}
")!
		build(input, program)!
		cache := os.exec([program])
		assert cache.exit_code == 0, cache.output
		assert cache.output == '448\n0\n'

		for invalid in ['os.read(hidden: 1)', 'with_options(a: 1, a: 2)', 'with_options(b: 1)',
			'with_options(a: true)', 'with_options(other: 1)', 'plain(n: 1)', 'with_options(a: 1, 2)'] {
			os.write_file(input, "module main
import os
@[params]
struct Options {
	a int @[required]
	b int
}
fn with_options(o Options) int { return o.a }
fn plain(n int) int { return n }
fn main() { println(${invalid}) }
")!
			build(input, program) or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_default_params_and_interpolated_calls() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_params_${os.getpid()}')
		lib := os.join_path(dir, 'support')
		os.mkdir_all(lib)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'options')
		src := os.read_file(os.join_path(@VMODROOT, 'vlib', 'os', 'os.v'))!
		os.write_file(os.join_path(lib, 'support.v'), 'module support\n' +
			source_block(src, '@[params]\npub struct MkdirParams {')! + "
pub fn mode(path string, cfg MkdirParams) !int {
	if path.len == 0 { return error('empty') }
	return int(cfg.mode)
}
pub fn pid() int { return 72 }
fn hidden() int { return 1 }
")!
		os.write_file(input, r"module main

import support

@[params]
struct Options {
	mode u32 = 0o777
	overwrite bool = true
}

struct Writer {
	n int
}

fn defaults(opts Options) int {
	return int(opts.mode)
}

fn combine(id int, opts Options) int {
	if !opts.overwrite {
		return id
	}
	return id + int(opts.mode)
}

fn (w Writer) mode(opts Options) int {
	return combine(w.n, opts)
}

fn label() string {
	return 'stage'
}

fn token() int {
	println('token')
	return -7
}

fn main() {
	println(support.mode(label()) or { -1 })
	println('tmp.${support.pid()}')
	w := Writer{n: 2}
	println(defaults())
	println(w.mode())
	println(combine(defaults()))
	println(combine(9, Options{overwrite: false}))
	println('${label()}.${token()}.${label()}')
}
")!
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output == '511\ntmp.72\n511\n513\n1022\n9\ntoken\nstage.-7.stage\n'
		for invalid in [
			'struct Opts { n int } fn f(opts Opts) {} fn main() { f() }',
			'@[params] struct Opts { n int @[required] } fn f(opts Opts) {} fn main() { f() }',
			'@[params] struct Opts { n int } fn f(n int, opts Opts) {} fn main() { f() }',
			r"fn f() !int { return 1 } fn main() { println('${f()}') }",
			r"fn f(n int) int { return n } fn main() { println('${f()}') }",
			r"import support
fn main() { println('${support.hidden()}') }",
		] {
			os.write_file(input, 'module main\n' + invalid)!
			build(dir, program) or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_startup_constants() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_startup_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		src := os.read_file(os.join_path(@VMODROOT, 'vlib', 'os', 'os.v'))!
		source := 'module main\n' + source_block(src, '@[params]\npub struct MvParams {')! + "
const start = first()
const later = second()
const label = trace()
const extra = later + 3
fn first() int {
	println('first')
	return helper() + 1
}
fn helper() int { return later }
fn second() int {
	println('second')
	return 42
}
fn trace() string {
	println('trace')
	return 'saved'
}
fn main() {
	println('main')
	println(start)
	println(later)
	println(start)
	println(extra)
	println(label)
	println(MvParams{}.overwrite)
	println(MvParams{overwrite: false}.overwrite)
}"
		input := os.join_path(dir, 'startup.v')
		program := os.join_path(dir, 'program')
		os.write_file(input, source)!
		build(input, program)!
		result := os.exec([program])
		assert result.exit_code == 0, result.output
		assert result.output.trim_space() == 'second\ntrace\nfirst\nmain\n43\n42\n43\n45\nsaved\ntrue\nfalse'
		os.write_file(input, 'const a = read() fn read() int { return a } fn main() {}')!
		build(input, program) or {
			assert err.msg().contains('cyclic constant initializer'), err.msg()
			return
		}
		assert false, 'expected cycle through a function call to fail'
	}
}

fn test_metal_v_variadic_calls() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_variadic_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'variadic.v')
		program := os.join_path(dir, 'program')
		os.write_file(input, "module main
@[direct_array_access; manualfree]
fn show(base string, dirs ...string) {
	println(base)
	for part in dirs { println(part) }
}
fn relay(parts ...string) {
	show('relay', ...parts)
}
fn count(label string, pt ...voidptr) int {
	println(label)
	if pt.len > 0 { println(pt[0] == unsafe { nil }) }
	return pt.len
}
fn pointers(pt ...voidptr) int {
	return count('relay', ...pt)
}
fn sum(numbers ...int) int {
	mut total := 0
	for n in numbers { total += n }
	return total
}
struct Item {}
fn (item Item) size(b ...u8) int {
	return b.len
}
fn main() {
	show('one')
	show('two', 'sub', 'path')
	relay('v', 'src')
	relay()
	println(sum())
	println(sum(1,2,3,4,5,6,7,8,9))
	println(sum(...[10,20]))
	a := Item{}
	println(a.size())
	println(a.size(1,2,3))
	println(pointers())
	p := voidptr(&Item{})
	println(pointers(p, p))
	println(count('direct', unsafe { nil }))
}")!
		build(input, program)!
		result := os.exec([program])
		assert result.exit_code == 0, result.output
		assert result.output.trim_space() == 'one\ntwo\nsub\npath\nrelay\nv\nsrc\nrelay\n0\n45\n30\n0\n3\nrelay\n0\nrelay\nfalse\n2\ndirect\ntrue\n1'
	}
}

fn test_metal_capacity_guard_requires_the_same_dynamic_array() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_capacity_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'program')
		os.write_file(input, 'fn main() {
	mut a := []u8{cap: 12}
	if a.len < a.cap { println(1) }
	a << 42
	if _unlikely_(a.len < a.cap) { println(2) }
	println(a[0])
}')!
		build(input, program)!
		result := os.exec([program])
		assert result.exit_code == 0, result.output
		assert result.output.trim_space() == '42'
		// Do not discard a live branch comparing different arrays.
		os.write_file(input, 'fn main() {
	a := []u8{}
	b := [u8(1)]
	if a.len < b.cap { unknown_name() }
}')!
		mut rejected := false
		build(input, program + '.o') or { rejected = true }
		assert rejected
	}
}

fn test_metal_named_byte_array_methods() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_builder_${os.getpid()}')
		lib := os.join_path(dir, 'strings')
		os.mkdir_all(lib)!
		defer { os.rmdir_all(dir) or {} }
		src := os.read_file(os.join_path(@VMODROOT, 'vlib', 'strings', 'builder.c.v'))!
		decl := src.split_into_lines().filter(it.starts_with('pub type Builder = '))
		assert decl.len == 1
		os.write_file(os.join_path(lib, 'builder.c.v'), 'module strings\n' + decl[0] + '\n' +
			source_block(src, 'pub fn (mut b Builder) write_byte(')! +
			source_block(src, 'pub fn (mut b Builder) write_u8(')!)!
		jsdoc := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'gen', 'js', 'jsdoc.v'))!
		header := 'module main\nimport strings\n' + source_block(jsdoc, 'pub struct JsDoc {')! +
			source_block(jsdoc, 'pub fn new_jsdoc(')!
		input := os.join_path(dir, 'main.v')
		os.write_file(input, header + '
fn length(b &strings.Builder) int { return b.len }
fn append(mut b strings.Builder, chars ...u8) {
	for ch in chars { b.write_byte(ch) }
}
fn main() {
	mut b := strings.Builder([]u8{})
	b.write_u8(65)
	doc := new_jsdoc(&b)
	append(mut b, 0x80, 255)
	println(doc.out.len)
	println(length(b))
	println(length(&b))
	println(b.len)
	println(b[0])
	println(b[1..][1])
	println(u8(128) in b)
	for ch in b { println(ch) }
}')!
		program := os.join_path(dir, 'program')
		build(dir, program)!
		result := os.exec([program])
		assert result.exit_code == 0, result.output
		assert result.output.trim_space() == '3\n3\n3\n3\n65\n255\ntrue\n65\n128\n255'
		for invalid in ['mut data := []u8{} println(length(&data))',
			'mut b := strings.Builder([]u8{}) println(read(&b))'] {
			os.write_file(input, header + '
fn length(b &strings.Builder) int { return b.len }
fn read(data &[]u8) int { return data.len }
fn main() { ${invalid} }')!
			build(input, program + '.o') or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_directory_walk_callbacks_and_guards() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_walk_${os.getpid()}')
		lib := os.join_path(dir, 'os')
		os.mkdir_all(lib)!
		defer { os.rmdir_all(dir) or {} }
		src := os.read_file(os.join_path(@VMODROOT, 'vlib', 'os', 'os.v'))!
		inode := os.read_file(os.join_path(@VMODROOT, 'vlib', 'os', 'inode.c.v'))!
		callbacks := src.split_into_lines().filter(it.starts_with('pub type WalkDirFn = ')
			|| it.starts_with('pub type FnWalkContextCB = '))
		assert callbacks.len == 2
		os.write_file(os.join_path(lib, 'walk.v'), 'module os\n' +
			source_block(inode, 'pub enum FileType {')! +
			source_block(src, 'pub enum WalkDirAction {')! +
			source_block(src, 'pub struct WalkDirEntry {')! +
			source_block(src, '@[params]\npub struct MkdirParams {')! + "
pub fn walk(cb WalkDirFn, e WalkDirEntry) bool {
	return cb('dir', e) == .stop
}
" + callbacks.join('\n'))!
		os.write_file(os.join_path(dir, 'main.v'), "module main
import os
fn visit(path string, e os.WalkDirEntry) os.WalkDirAction {
	println(path)
	if problem := e.err {
		println(problem.msg())
		println(problem.code())
		return .stop
	}
	println(e.name)
	return .proceed
}
fn opt(ok bool) ?int {
	if !ok { return none }
	return 0
}
fn check() !int { return error('guard') }
fn main() {
	mut problem := ?IError(none)
	println(problem == none)
	println(os.walk(visit, os.WalkDirEntry{name: 'f'}))
	problem = error_with_code('missing', 2)
	println(problem != none)
	println(os.walk(visit, os.WalkDirEntry{err: problem}))
	if a := opt(false) { println(a) } else if b := opt(true) { println(b) }
	if ok := check() { println(ok) } else {
		label := 'else'
		println(label)
		println(err.msg())
	}
	println((problem or { error('unused') }).code())
	println(os.MkdirParams{}.mode)
}")!
		program := os.join_path(dir, 'program')
		build(dir, program)!
		result := os.exec([program])
		assert result.exit_code == 0, result.output
		assert result.output.trim_space() == 'true\ndir\nf\nfalse\ntrue\ndir\nmissing\n2\ntrue\n0\nelse\nguard\n2\n511'
	}
}

fn test_metal_process_descriptors_and_signals() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_process_${os.getpid()}')
		lib := os.join_path(dir, 'os')
		os.mkdir_all(lib)!
		defer { os.rmdir_all(dir) or {} }
		osdir := os.join_path(@VMODROOT, 'vlib', 'os')
		src := os.read_file(os.join_path(osdir, 'process.v'))!
		realpath := os.read_file(os.join_path(osdir, 'realpath.v'))!
		os.cp(os.join_path(osdir, 'signal.v'), os.join_path(lib, 'signal.v'))!
		os.write_file(os.join_path(lib, 'process.v'), 'module os\n' +
			source_block(src, 'pub enum ProcessState {')! +
			source_block(src, '@[heap]\npub struct Process {')! +
			source_block(src, 'pub fn new_process(')! +
			source_block(src, 'pub fn (mut p Process) set_args(')! +
			source_block(src, 'pub fn (mut p Process) set_stdin_path(')! +
			source_block(realpath, 'fn fsys_realpath_readlink(')! + "
pub fn readlink_test() int {
	n, code := fsys_realpath_readlink('x', unsafe { nil }, 0)
	return n + code
}")!
		os.write_file(os.join_path(dir, 'main.v'), "module main
import os
fn show(fd [3]int) {
	println(fd.len)
	for i in fd { println(i) }
}
fn main() {
	invoke(handle)
	println(int(os.Signal.stkflt))
	println(int(os.Signal.hup))
	println(int(os.Signal.sys))
	println(os.readlink_test())
	p := os.new_process('v')
	println(p.filename)
	println(p.code)
	println(p.status == .not_started)
	show(p.stdio_fd)
	mut plain := os.Process{}
	plain.set_args(['run'])
	plain.set_stdin_path('input')
	println(plain.args[0])
	println(plain.stdin_path)
	println(plain.stdio_fd[2])
	data := [256]u8{}
	println(data.len)
	println(data[255])
	println(data[253..].len)
}
fn handle(signal os.Signal) { println(int(signal)) }
fn invoke(cb os.SignalHandler) { cb(.usr1) }")!
		program := os.join_path(dir, 'program')
		build(dir, program)!
		result := os.exec([program])
		assert result.exit_code == 0, result.output
		assert result.output.trim_space() == '30\n-1\n1\n12\n0\nv\n-1\ntrue\n3\n-1\n-1\n-1\nrun\ninput\n0\n256\n0\n3'
	}
}

fn test_metal_integer_alias_pointers() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_alias_ptr_${os.getpid()}')
		os.mkdir_all(os.join_path(dir, 'ids'))!
		defer { os.rmdir_all(dir) or {} }
		flat := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'flat', 'flat.v'))!
		decl := flat.split_into_lines().filter(it.starts_with('pub type NodeId ='))
		assert decl.len == 1
		os.write_file(os.join_path(dir, 'ids', 'ids.v'), 'module ids\n' + decl[0] + '

pub fn (id NodeId) value() int {
	return int(id)
}

pub fn copy_parent_page(data voidptr) &NodeId {
	unsafe {
		return &NodeId(data)
	}
}
')!
		input := os.join_path(dir, 'main.c.v')
		os.write_file(input, 'module main
import ids
fn C.calloc(u64, u64) voidptr
fn C.free(voidptr)
type ByteId = i8
type ShortId = u16
type WideId = i64
struct Pages {
	ptr &ids.NodeId = unsafe { nil }
}
fn at(p &ids.NodeId, idx int) ids.NodeId {
	unsafe { return p[idx] }
}
fn index() int { return 1 }
fn write_byte(p &ByteId) {
	unsafe { *p = ByteId(-99) }
}
fn main() {
	mut x := ByteId(1)
	write_byte(&x)
	println(int(x))
	data := C.calloc(u64(2), u64(8))
	p := ids.copy_parent_page(data)
	pages := Pages{ptr: p}
	unsafe {
		p[index()] = ids.NodeId(123)
		*p = ids.NodeId(-123)
		println((*p).value())
		println(at(pages.ptr, 1).value())
		b := &ByteId(data)
		b[1] = ByteId(99)
		*b = ByteId(-1)
		println(int(*b))
		println(int(b[1]))
		s := &ShortId(data)
		s[1] = ShortId(65000)
		*s = ShortId(3)
		println(int(s[1]))
		w := &WideId(data)
		w[1] = WideId(1) << 36
		*w = WideId(-1)
		println(i64(w[1]))
		C.free(data)
	}
	println(int(sizeof(ShortId)))
}
')!
		program := os.join_path(dir, 'alias')
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '-99\n-123\n123\n-1\n99\n65000\n68719476736\n2'
		header := 'module main\nimport ids\ntype OtherId = i32\nfn take(p &ids.NodeId) {}\n'
		for invalid in [
			'fn wrong(p &OtherId) { take(p) }',
			'fn wrong(p &i32) { take(p) }',
			'fn wrong(p &ids.NodeId) { v := *p }',
			'fn wrong(p &ids.NodeId) { v := p[0] }',
			'fn wrong(p &ids.NodeId) { p[0] = ids.NodeId(1) }',
			'fn wrong(p &ids.NodeId) { unsafe { v := p[..1] } }',
			'fn wrong(p &ids.NodeId) { unsafe { p[0] = true } }',
			'fn wrong(p voidptr) { q := &ids.NodeId(p) }',
			'fn wrong(p []&ids.NodeId) {}',
		] {
			os.write_file(input, header + invalid + '\nfn main() {}')!
			build(input, program + '.o') or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_duration_alias_methods() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_duration_${os.getpid()}')
		os.mkdir_all(os.join_path(dir, 'units'))!
		defer { os.rmdir_all(dir) or {} }
		source := os.read_file(os.join_path(@VMODROOT, 'vlib', 'time', 'duration.v'))!
		start := source.index('pub type Duration =') or { return error('missing Duration') }
		end := source.index('fn duration_pad2(') or { return error('missing duration_pad2') }
		os.write_file(os.join_path(dir, 'units', 'units.v'), 'module units\n' + source[start..end] +
			source_block(source, 'pub fn (d Duration) times(')!)!
		os.write_file(os.join_path(dir, 'main.v'), "module main
import units

type Count = i64
fn (n Count) seconds() int { return int(n) + 5 }
fn main() {
	a := units.second.times(-1.25)
	println(a.nanoseconds())
	println(a.microseconds())
	println(a.milliseconds())
	println(a.seconds())
	println(units.hour.times(0.5).minutes())
	println(units.hour.times(3.5).hours())
	println(units.hour.times(36.0).days())
	println(units.infinite.nanoseconds())
	println(Count(7).seconds())
	mut lookup := map[string]units.Duration{}
	lookup['a'] = a
	println(lookup['a'].milliseconds())
	durations := [a, units.hour]
	println(durations[1].seconds())
	println(units.Duration(units.minute * 2).seconds())
}
")!
		program := os.join_path(dir, 'durations')
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space().split_into_lines() == ['-1250000000', '-1250000', '-1250',
			'-1.25', '30.0', '3.5', '1.5', '9223372036854775807', '12', '-1250', '3600.0', '120.0']
	}
}

fn test_metal_decimal_rounding_table() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_rounding_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'rounding')
		src := os.read_file(os.join_path(@VMODROOT, 'vlib', 'strconv', 'format.v'))!
		start := src.index('const dec_round = [') or { return error('missing dec_round') }
		end := src.index_after(']!', start) or { return error('missing end of dec_round') }
		os.write_file(input, 'module main\n' + source_block(src, 'pub enum Align_text {')! +
			source_block(src, 'pub struct BF_param {')! + src[start..end + 2] + '
const halves = [-0.5, 0.5]!
union FloatBits {
	value f64
	bits u64
}
fn repr_bits(x f64) u64 {
	v := FloatBits{value: x}
	return unsafe { v.bits }
}
fn main() {
	println(dec_round.len)
	for i in 0 .. dec_round.len {
		println(repr_bits(dec_round[i]))
	}
	mut table := [2]f64{}
	table[0] = 1e-36
	table[1] = 0.12345678901234567891
	println(repr_bits(table[0]))
	println(repr_bits(table[1]))
	mut pair := [2][2]f64{}
	pair[1][0] = dec_round[19]
	println(repr_bits(pair[1][0]))
	println(halves[0] == -dec_round[0])
	println(int(BF_param{}.pad_ch))
}')!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		// Compare raw bits so formatting cannot hide a one-bit rounding error.
		lines := run.output.trim_space().split_into_lines()
		assert lines.len == 42
		assert lines[0] == '36'
		for i in 1 .. 37 {
			assert lines[i].u64() == math.f64_bits('5e-${i}'.f64())
		}
		assert lines[37].u64() == math.f64_bits(1e-36)
		assert lines[38].u64() == math.f64_bits(0.12345678901234567891)
		assert lines[39].u64() == math.f64_bits(5e-20)
		assert lines[40] == 'true'
		assert lines[41] == '32'
	}
}

fn test_metal_float_arithmetic() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_float_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		os.write_file(os.join_path(dir, 'main.v'), 'module main
const duration_parse_limit = u64(1) << 63
const fraction = 1.25e-2
const approximate = f32(1.1)
fn single(x f32) f32 { return -x * 1.5 }
fn divide(x f64, y f64) f64 { return x / y }
fn main() {
	println(fraction * 80.0)
	println(single(0.25))
	println(approximate > f32(1.0))
	println(0.1 + 0.2 == 0.3)
	println(0.1 + 0.2 == 0.30000000000000004)
	println(i32(-12.99))
	println(u64(9.5))
	println(f64(duration_parse_limit) > 0.0)
	println(f64(i32(-3)) / 2.0)
	println(f64(f32(16777217)) == 16777216.0)
	println(0.25 < 0.5)
	println(1.0 <= 1.0)
	println(2.0 >= 2.5)
	println(1e-19 == 0.0000000000000000001)
	println(1e19 == f64(u64(10000000000000000000)))
	println(-0.0)
	nan_value := divide(0.0, 0.0)
	println(nan_value != nan_value)
	println(nan_value == nan_value)
	println(nan_value < 0.0)
	println(nan_value <= 0.0)
	println(nan_value > 0.0)
	println(nan_value >= 0.0)
}
')!
		program := os.join_path(dir, 'numbers')
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space().split_into_lines() == ['1.0', '-0.375', 'true', 'false',
			'true', '-12', '9', 'true', '-1.5', 'true', 'true', 'true', 'false', 'true', 'true',
			'-0.0', 'true', 'false', 'false', 'false', 'false', 'false']
	}
}

fn test_metal_time_comparison_and_subtraction() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_time_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		time := os.read_file(os.join_path(@VMODROOT, 'vlib', 'time', 'time.v'))!
		operators := os.read_file(os.join_path(@VMODROOT, 'vlib', 'time', 'operator.v'))!
		start := time.index('pub const days_before =') or { return error('missing days_before') }
		end := time.index_after(']!', start) or { return error('missing end of days_before') }
		source := time[start..end + 2] + '\n' + source_block(time, 'pub struct Time {')! +
			source_block(time, 'pub fn Time.new(')! +
			source_block(time, 'pub fn new(t Time)')! +
			source_block(operators, 'pub fn (t1 Time) <')! +
			source_block(operators, 'pub fn (lhs Time) -')!
		os.write_file(os.join_path(dir, 'main.v'), "module main

type Duration = i64
const second = Duration(1000000000)

struct Location {}

fn normalize_new_time(t Time) Time { return t }
fn time_with_unix(t Time) Time { return t }
fn (t Time) unix() i64 { return t.unix }

@[deprecated: 'use unix() instead']
@[deprecated_after: '2026-09-30']
fn (t Time) old_unix() i64 { return t.unix() }

fn (d Duration) nanoseconds() i64 { return i64(d) }
fn main() {
	a := Time.new(Time{unix: 5 nanosecond: 4})
	b := new(Time{unix: 5 nanosecond: 6})
	c := Time{unix: 7 nanosecond: 2}
	println(a < b)
	println(a > b)
	println(b >= a)
	println(c <= b)
	println(c >= c)
	println(a <= a)
	println((c - b).nanoseconds())
	println((a - b).nanoseconds())
	println(days_before[12])
	mut t := Time{}
	t.local_offset_known = true
	t.local_offset_seconds = i32(-3600)
	println(t.local_offset_known)
	println(t.local_offset_seconds)
}
" + source)!
		program := os.join_path(dir, 'clock')
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space().split_into_lines() == ['true', 'false', 'true', 'false',
			'true', 'true', '1999999996', '-2', '365', 'true', '-3600']
	}
}

fn test_metal_calendar_equality_and_optional_fields() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_calendar_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		calendar := os.read_file(os.join_path(@VMODROOT, 'vlib', 'time', 'calendar.v'))!
		chinese := os.read_file(os.join_path(@VMODROOT, 'vlib', 'time', 'calendar_chinese.v'))!
		year_start := chinese.index('const chinese_year_data = [') or { return error('missing year data') }
		year_end := chinese.index('const dangi_year_data = [') or { return error('missing Dangi data') }
		islamic := os.read_file(os.join_path(@VMODROOT, 'vlib', 'time', 'calendar_islamic_data.v'))!
		mask_start := islamic.index('const umalqura_month_masks = [') or { return error('missing masks') }
		table_end := islamic.index('fn umalqura_year_start(') or { return error('missing table end') }
		metadata := os.read_file(os.join_path(@VMODROOT, 'vlib', 'time', 'calendar_metadata.v'))!
		temporal := os.read_file(os.join_path(@VMODROOT, 'vlib', 'time', 'temporal_parse.v'))!
		source := chinese[year_start..year_end] + islamic[mask_start..table_end] +
			source_block(calendar, 'pub enum CalendarKind {')! +
			source_block(temporal, 'struct ParsedAnnotations {')! +
			source_block(temporal, 'fn calendar_or_default(')! +
			source_block(metadata, 'pub struct CalendarEra {')! +
			source_block(calendar, 'pub struct MonthCode {')! +
			source_block(calendar, 'pub fn (a MonthCode) == (b MonthCode) bool {')! +
			source_block(calendar, 'pub struct DateFields {')!
		os.write_file(os.join_path(dir, 'main.v'), source + "
fn year(value ?int) int {
	if n := value { return n }
	return -1
}
fn main() {
	era := CalendarEra{end: i64(4294967296)}
	println(era.end or { i64(0) })
	empty := ?string('')
	if text := empty { println(text.len) }
	println(chinese_year_data.len)
	println(chinese_year_data[202] == 0x003a05ad)
	println(umalqura_month_masks[0])
	println(umalqura_year_starts[0])
	march := MonthCode{number: 3}
	leap := MonthCode{number: 3 leap: true}
	println(march == MonthCode{number: 3})
	println(march != leap)
	d := DateFields{era: 'ce' era_year: 0}
	println(d.era or { 'missing' })
	println(d.era_year or { 99 })
	println(year(d.era_year))
	missing := DateFields{}
	println(missing.era == none)
	println(year(missing.era_year))
	println(missing.era_year or { 99 })
	mut n := ?int(-7)
	println(n or { 99 })
	n = none
	println(n == none)
	n = 0
	println(year(n))
	missing_cal := ParsedAnnotations{}
	println(calendar_or_default(missing_cal.calendar) == .iso8601)
	first := ParsedAnnotations{calendar: .iso8601}
	println(first.calendar != none)
	println((first.calendar or { CalendarKind.julian }) == .iso8601)
	if cal := first.calendar { println(cal == .iso8601) }
	println(calendar_or_default(.julian) == .julian)
}
")!
		program := os.join_path(dir, 'calendar')
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '4294967296\n0\n203\ntrue\n2730\n-31826\ntrue\ntrue\nce\n0\n0\ntrue\n-1\n99\n-7\ntrue\n0\ntrue\ntrue\ntrue\ntrue\ntrue'
	}
}

fn test_metal_cache_publication_preserves_first_writer() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_publish_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		driver := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'driver', 'native_object_cache.c.v'))!
		start := driver.index('#insert ') or { return error('missing cache directive') }
		end := driver.index('// link_native_c_object') or { return error('missing cache wrapper') }
		src := os.join_path(dir, 'source')
		dst := os.join_path(dir, 'destination')
		other := os.join_path(dir, 'other')
		os.write_file(src, 'first')!
		os.write_file(other, 'second')!
		os.write_file(os.join_path(dir, 'main.c.v'), 'module main\n' + driver[start..end] + "
fn main() {
	println(C.v_native_object_cache_publish(c'${src}', c'${dst}'))
	println(C.v_native_object_cache_publish(c'${other}', c'${dst}'))
	println(C.v_native_object_cache_publish(c'${src}.missing', c'${other}.missing'))
}
")!
		program := os.join_path(dir, 'publish')
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '0\n17\n2'
		assert os.read_file(dst)! == 'first'
		assert os.read_file(other)! == 'second'
	}
}

fn test_metal_disabled_cache_debug_method() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_disabled_method_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		vmod := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'vmod', 'vmod.v'))!
		debug := source_block(vmod, '@[if debug_mod_file_cacher ?]')!
		os.write_file(os.join_path(dir, 'main.v'), 'module main\nstruct ModFileCacher {}\n' + debug + '
fn main() {
	cache := ModFileCacher{}
	cache.debug()
	println(42)
}
')!
		program := os.join_path(dir, 'disabled')
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '42'
	}
}

fn test_metal_backend_interface_dispatch() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_dispatch_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		for name in ['backend', 'pref', 'flat'] {
			os.mkdir(os.join_path(dir, name))!
		}
		// Use the real contract and artifact layout with small stand-ins for its dependencies.
		backend := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'backend', 'backend.v'))!
		os.write_file(os.join_path(dir, 'backend', 'backend.v'), backend.replace('import v.', 'import '))!
		os.write_file(os.join_path(dir, 'flat', 'flat.v'), 'module flat\npub struct FlatAst {}\n')!
		os.write_file(os.join_path(dir, 'pref', 'pref.v'), 'module pref
pub struct Target {
pub:
	arm bool
}
pub struct Preferences {}
')!
		os.write_file(os.join_path(dir, 'main.v'), "module main

import backend
import flat
import pref

struct Native { label string }
struct Other {}
struct Plugin { impl backend.Backend }

fn (n &Native) generate(ctx &backend.Context) !backend.Artifact {
	return backend.Artifact{kind: .object path: ctx.output_path}
}
fn (n &Native) supports(target pref.Target) bool { return target.arm }
fn (n &Native) name() string { return n.label }
fn (n &Native) api_version() int { return backend.api_version }

fn (o Other) api_version() int { return 2 }
fn (o Other) name() string { return 'other' }
fn (o Other) supports(target pref.Target) bool { return !target.arm }
fn (o Other) generate(ctx &backend.Context) !backend.Artifact { return error('unsupported') }

fn registered() []backend.Backend {
	mut list := []backend.Backend{}
	list << Native{label: 'metal'}
	list << backend.Backend(Other{})
	return list
}
fn choose() backend.Backend {
	return Native{label: 'picked'}
}
fn generate(b backend.Backend, ctx &backend.Context) !backend.Artifact {
	return b.generate(ctx)!
}
fn main() {
	items := registered()
	target := pref.Target{arm: true}
	ctx := backend.Context{target: target prefs: &pref.Preferences{} ast: &flat.FlatAst{} output_path: 'demo.o'}
	for i, candidate in items {
		println(i)
		println(candidate.name())
		println(candidate.api_version())
		println(candidate.supports(target))
		artifact := generate(candidate, &ctx) or { backend.Artifact{path: err.msg()} }
		println(artifact.path)
	}
	println(items[0].name())
	println(choose().name())
	plugin := Plugin{impl: Other{}}
	println(plugin.impl.name())
	last := generate(Native{label: 'test'}, &ctx) or { backend.Artifact{} }
	println(last.path)
}
")!
		program := os.join_path(dir, 'registry')
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '0\nmetal\n1\ntrue\ndemo.o\n1\nother\n2\nfalse\nunsupported\nmetal\npicked\nother\ndemo.o'
	}
}

fn test_metal_boolean_global_initializers() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_colors_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		src := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'ansi', 'ansi.v'))!
		body := source_block(src, '__global colors_enabled = ')!
		input := os.join_path(dir, 'main.v')
		os.write_file(input, '@[has_globals]\nmodule main\n' + body + '
__global previous = false
fn main() {
	println(previous)
	previous = colors_enabled
	set_colors_enabled(false)
	println(colors_enabled)
	set_colors_enabled(previous)
	println(colors_enabled)
}
')!
		program := os.join_path(dir, 'program')
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'false\nfalse\ntrue'
	}
}

fn test_metal_mutable_reference_receiver() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_ref_receiver_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'receiver')
		os.write_file(input, "module main

struct Counter {
mut:
	n int
	label string
}

fn create() &Counter {
	return &Counter{n: 3, label: 'value'}
}

fn advance(mut item Counter, delta int) {
	item.n = item.n + delta
}

fn (mut c Counter) step(delta int) !int {
	before := c
	advance(mut c, delta)
	if delta < 0 {
		return error('negative')
	}
	return before.n
}

fn (mut c Counter) nested(alias &Counter) int {
	c.label = 'shared'
	c.step(4) or { return -1 }
	return alias.n
}

fn (mut c Counter) reset() {
	c = Counter{n: 10, label: 'reset'}
}

fn main() {
	mut p := create()
	alias := p
	saved := *p
	println(p.nested(alias))
	println(alias.label)
	println(saved.n)
	println(saved.label)
	println(p.step(5) or { -1 })
	println(alias.n)
	println(p.step(-1) or { 0 })
	println(alias.n)
	alias.reset()
	println(p.n)
	println(alias.label)
	mut ordinary := Counter{n: 2}
	old := ordinary
	println(ordinary.step(5) or { -1 })
	println(ordinary.n)
	println(old.n)
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output == '7\nshared\n3\nvalue\n7\n12\n0\n11\n10\nreset\n2\n7\n2\n'
		os.write_file(input, 'struct Counter { mut: n int }
fn (mut c Counter) reset() { c.n = 0 }
fn main() { p := Counter{} p.reset() }')!
		build(input, program) or { return }
		assert false, 'accepted immutable value receiver'
	}
}

fn test_metal_mutable_interface_methods() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_mutable_interface_${os.getpid()}')
		os.mkdir_all(os.join_path(dir, 'hash'))!
		defer { os.rmdir_all(dir) or {} }
		os.cp(os.join_path(@VMODROOT, 'vlib', 'hash', 'hash.v'), os.join_path(dir, 'hash', 'hash.v'))!
		os.write_file(os.join_path(dir, 'main.v'), 'module main
import hash
struct Buffer {
mut:
	n int
}
fn (b &Buffer) sum(bytes []u8) []u8 { return bytes }
fn (b &Buffer) size() int { return b.n }
fn (b &Buffer) block_size() int { return 8 }
@[unsafe]
fn (mut b Buffer) free() { b.n = -1 }
fn (mut b Buffer) reset() { b.n = 0 }
fn (mut b Buffer) write(bytes []u8) !int {
	b.n = b.n + bytes.len
	return b.n
}
fn use(mut h hash.Hash) {
	println(h.write([u8(5), 7]) or { -2 })
	println(h.size())
	h.reset()
}
fn main() {
	mut h := hash.Hash(Buffer{})
	use(mut h)
	println(h.size())
	unsafe { h.free() }
	println(h.size())
}
')!
		program := os.join_path(dir, 'calls')
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '2\n2\n0\n-1'
	}
}

fn test_metal_embedded_interfaces() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_embedded_interfaces_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'app')
		io_dir := os.join_path(@VMODROOT, 'vlib', 'io')
		interfaces := os.read_file(os.join_path(io_dir, 'interfaces.v'))!
		reader := os.read_file(os.join_path(io_dir, 'reader.v'))!
		os.mkdir(os.join_path(dir, 'streams'))!
		os.write_file(os.join_path(dir, 'streams', 'streams.v'), 'module streams\n' +
			source_block(interfaces, 'pub interface ReadCloser {')! +
			source_block(interfaces, 'pub interface Closer {')!.replace_once('pub ', '') +
			source_block(reader, 'pub interface Reader {')!)!
		os.write_file(input, 'module main\nimport streams\ninterface Closer {
mut:
	close()
}
interface Stream {
	streams.ReadCloser
	Closer
	size() int
}
struct File {
mut:
	n int
}
fn (mut f File) read(mut buf []u8) !int {
	buf[0] = u8(f.n)
	return 1
}
fn (mut f File) close() { f.n = 0 }
fn (f File) size() int { return f.n }
fn main() {
	mut stream := Stream(File{n: 42})
	mut buf := [u8(0)]
	count := stream.read(mut buf) or { -1 }
	println(count)
	println(buf[0])
	println(stream.size())
	stream.close()
	println(stream.size())
}
')!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '1\n42\n42\n0'
		for decl in [
			'interface First { Second } interface Second { First }',
			'interface Stream { Missing }',
			'struct Data {} interface Stream { Data }',
			'interface First { get() int } interface Stream { First get() string }',
			'interface First { read(n int) } interface Stream { First read(n string) }',
			'interface First { read(n int) } interface Stream { First read(mut n int) }',
		] {
			os.write_file(input, '${decl} fn main() {}')!
			build(input, program) or { continue }
			assert false, 'unexpectedly accepted ${decl}'
		}
	}
}

fn test_metal_interface_mutable_arguments() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_pass_${os.getpid()}')
		os.mkdir_all(os.join_path(dir, 'ssa'))!
		defer { os.rmdir_all(dir) or {} }
		src := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'ssa', 'optimize', 'pass.v'))!
		os.write_file(os.join_path(dir, 'ssa', 'module.v'), 'module ssa
pub struct Module {
pub mut:
	total int
}
')!
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'pass')
		header := 'module main\nimport ssa\n' + source_block(src, 'pub interface Pass {')!
		os.write_file(input, header + "
struct PassContext {
mut:
	step int
}
struct Add { amount int }
fn (a Add) label() string { return 'add' }
fn (a Add) run(mut m ssa.Module, mut ctx PassContext) {
	m.total = m.total + a.amount
	ctx.step = ctx.step + m.total
}
fn apply(p Pass, mut m ssa.Module, mut ctx PassContext) {
	p.run(mut m, mut ctx)
	println(p.label())
}
interface Adjuster {
mut:
	adjust(by int, mut ctx PassContext) int
}
fn (a Add) adjust(by int, mut ctx PassContext) int {
	ctx.step = ctx.step + a.amount + by
	return ctx.step
}
fn main() {
	mut m := ssa.Module{total: 2}
	mut ctx := PassContext{step: 3}
	apply(Add{amount: 5}, mut m, mut ctx)
	println(m.total)
	println(ctx.step)
	mut a := Adjuster(Add{amount: 7})
	println(a.adjust(4, mut ctx))
	println(ctx.step)
}
")!
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'add\n7\n10\n21\n21'
		for invalid in [
			'fn (w Work) run(x Item) {} fn main() { t := Task(Work{}) }',
			'fn (w Work) run(mut x Work) {} fn main() { t := Task(Work{}) }',
			'fn apply(t Task, mut x Item) { t.run(x) } fn main() {}',
			'fn apply(t Task, x Item) { t.run(mut x) } fn main() {}',
			'fn apply(t Task, mut x Work) { t.run(mut x) } fn main() {}',
		] {
			os.write_file(input, 'interface Task { run(mut x Item) }
struct Item { n int }
struct Work {}
' + invalid)!
			build(input, program + '.o') or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_stacked_interface_receiver() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_dispatch_stack_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		os.write_file(os.join_path(dir, 'main.v'), 'interface Runner {
	run()
	total(a0 int, a1 int, a2 int, a3 int, a4 int, a5 int, a6 int, a7 int, a8 int, a9 int, a10 int, a11 int, a12 int, a13 int, a14 int, a15 int) int
}
struct Demo { n int }
fn (d Demo) run() { println(d.n) }
fn (d Demo) total(a0 int, a1 int, a2 int, a3 int, a4 int, a5 int, a6 int, a7 int, a8 int, a9 int, a10 int, a11 int, a12 int, a13 int, a14 int, a15 int) int {
	return d.n + a0 + a15
}
fn main() {
	items := [Runner(Demo{n: 8})]
	items[0].run()
	println(items[0].total(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16))
}
')!
		program := os.join_path(dir, 'calls')
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '8\n25'
	}
}

fn test_metal_driver_raw_strings_and_target_table() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_raw_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		driver := os.join_path(@VMODROOT, 'vlib', 'v', 'driver')
		packed := os.read_file(os.join_path(driver, 'packed_integer.v'))!
		start := packed.index("const js_packed_runtime = r'") or { return error('missing runtime') }
		end := packed.index('struct JsPackedField') or { return error('missing JsPackedField') }
		runtime := packed[start..end]
		expected := runtime.all_after("= r'").all_before_last("'")
		race := os.read_file(os.join_path(driver, 'race.v'))!
		targets := source_block(race, 'const v_race_supported_targets = {')!
		os.write_file(os.join_path(dir, 'main.v'), runtime + targets + "
const raw_text = r'\\n\$missing\\'
fn main() {
	println(js_packed_runtime)
	println(raw_text)
	println('literal = \${raw_text}')
	archs := v_race_supported_targets['macos'] or { []string{} }
	println(archs[0])
	println(archs[1])
	println(v_race_supported_targets['other'].len)
}
")!
		program := os.join_path(dir, 'tables')
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == (expected + '\n\\n\$missing\\\nliteral = \\n\$missing\\\namd64\narm64\n0').trim_space()
	}
}

fn test_metal_type_variants_and_smart_casts() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_sums_${os.getpid()}')
		os.mkdir_all(os.join_path(dir, 'types'))!
		defer { os.rmdir_all(dir) or {} }
		source := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'types', 'type.v'))!
		start := source.index('pub type Type =') or { return error('missing Type') }
		end := source.index('// Void represents') or { return error('missing Void') }
		header := source[start..end]
		// Keep the compiler's variant order and predicates. Only Pointer needs a payload.
		mut types := 'module types\n' + header
		for variant in header.all_after('=').split('|') {
			name := variant.trim_space()
			fields := if name == 'Pointer' { 'pub:\n base_type &Type' } else { '' }
			types += 'pub struct ${name} { ${fields} }\n'
		}
		types += source_block(source, 'pub fn (t &Type) is_pointer() bool {')!
		types += source_block(source, 'pub fn (t &Type) is_string() bool {')!
		os.write_file(os.join_path(dir, 'types', 'types.v'), types + "
pub const void_ = Void{}
pub const string_ = String{}
pub const empty_type = &builtin_void_type
pub const same_type = &builtin_void_type
const builtin_void_type = Type(void_)
pub struct Context { pub: typ Type = builtin_void_type }

pub fn width(s string) int {
	return s.len
}

pub fn unwrap(t &Type) Type {
	if t is Pointer { return *t.base_type }
	return *t
}

pub fn category(t Type) string {
	return match t {
		Void { 'void' }
		Alias, MultiReturn { 'high' }
		else { 'other' }
	}
}
")!
		gen := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'gen', 'c', 'cleanc.v'))!
		void_decl := gen.split_into_lines().filter(it.starts_with('const cgen_void_type = '))
		assert void_decl.len == 1
		queries := source_block(gen, 'struct BodyFieldTypeQuery {')! +
			source_block(gen, 'struct BodyValueCTypeQuery {')!
		os.write_file(os.join_path(dir, 'main.v'), 'module main\nimport types\n' + queries +
			void_decl[0] + "
struct DefaultText { typ types.Type = text_type }
struct Prep { return_type &types.Type = types.empty_type }
const text_type = types.Type(types.string_)
const names = [types.width('abc'), types.width('x')]

type Item = Leaf | int | string
struct Leaf { value int }
struct Holder { item Item }

fn pick(x Item) int {
	if x is Leaf && x.value > 1 { return x.value }
	if x is int { return x + 1 }
	return 0
}

fn label(x Item) string {
	match x {
		Leaf { return 'leaf' }
		else { return 'other' }
	}
}

fn score(x Item) int {
	return match x {
		Leaf { x.value }
		int { x }
		string { x.len }
	}
}

fn produce() Item {
	println('once')
	return Leaf{value: 7}
}

fn cached(values &map[string]&types.Type, key string) bool {
	if entry := values[key] {
		return entry.is_string()
	}
	return false
}

fn main() {
	println(names[0] + names[1])
	x := Item(Leaf{value: 42})
	println(pick(x))
	println(pick(3))
	println(x !is string)
	println((x as Leaf).value)
	println(score('abc'))
	println(label(2))
	match produce() {
		string, int { println('scalar') }
		Leaf { println('leaf') }
	}
	h := Holder{item: 12}
	println(score(h.item))
	mut items := []Item{}
	items << 'abcde'
	println(score(items[0]))
	mut values := map[int]types.Type{}
	values[2] = types.MultiReturn{}
	println(types.category(values[2] or { types.Type(types.Void{}) }))
	println(types.category(values[1] or { types.Type(types.Void{}) }))
	println(values.len)
	text := types.Type(types.String{})
	ptr := types.Type(types.Pointer{base_type: &text})
	println(ptr.is_pointer())
	println(types.unwrap(&ptr).is_string())
	mut refs := map[string]&types.Type{}
	refs['hit'] = &text
	println(cached(&refs, 'hit'))
	println(cached(&refs, 'miss'))
	mut query := BodyFieldTypeQuery{}
	println(query.canonical == unsafe { nil })
	query.canonical = &text
	println(query.canonical != unsafe { nil })
	query.canonical = unsafe { nil }
	println(query.canonical == unsafe { nil })
	first := BodyValueCTypeQuery{}
	println(first.typ is types.Void)
	other := DefaultText{}
	println(other.typ is types.String)
	a := Prep{}
	b := Prep{}
	println(a.return_type == b.return_type)
	println(a.return_type == types.same_type)
	typ := *a.return_type
	println(typ is types.Void)
	ctx := types.Context{}
	println(ctx.typ is types.Void)
}
")!
		program := os.join_path(dir, 'sums')
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '4\n42\n4\ntrue\n42\n3\nother\nonce\nleaf\n12\n5\nhigh\nvoid\n1\ntrue\ntrue\ntrue\nfalse\ntrue\ntrue\ntrue\ntrue\ntrue\ntrue\ntrue\ntrue\ntrue'
		for invalid in [
			'struct Bad { value &types.Type = nil }',
			'struct Bad { value &types.Type = types.builtin_void_type }',
			'struct Bad { value &types.Type = types.void_ }',
			'struct Bad { value types.Type = wrong }\nconst wrong = 1',
			'struct Bad { value types.Type = wrong }\nconst wrong = types.Type(wrong)',
		] {
			os.write_file(os.join_path(dir, 'main.v'), 'module main\nimport types\n${invalid}\nfn main() {}')!
			build(dir, program + '.o') or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_driver_enum_methods() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_enum_methods_${os.getpid()}')
		os.mkdir_all(os.join_path(dir, 'flat'))!
		defer { os.rmdir_all(dir) or {} }
		driver := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'driver', 'driver.v'))!
		flat := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'flat', 'flat.v'))!
		shapes := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'flat', 'source_types.c.v'))!
		os.write_file(os.join_path(dir, 'flat', 'flat.v'), 'module flat\n' +
			source_block(flat, 'pub enum NodeKind as u8 {')! + '@[flag]\n' +
			source_block(shapes, 'pub enum SourceTypeShape {')! + "
pub const first = size('first')
pub const last = size('last')
pub fn size(label string) int { return label.len }
")!
		source := 'module main\nimport flat\n' +
			source_block(driver, 'fn make_import_scan_delimiters() [256]bool {')! +
			source_block(driver, 'fn is_top_level_declaration_kind(kind flat.NodeKind) bool {')! +
			source_block(driver, 'enum ImplicitIndexOpKind {')! +
			source_block(driver, 'fn (kind ImplicitIndexOpKind) prefix() string {')! +
			source_block(driver, 'fn (kind ImplicitIndexOpKind) is_type_key() bool {')!
		os.write_file(os.join_path(dir, 'main.v'), source + "
const delimiters = make_import_scan_delimiters()
const prefixes = [flat.SourceTypeShape.mutable_type, .shared_type, .pointer, .option_type, .result_type]
const sizes = [flat.first, flat.last]
const width = flat.size('abc')
enum Mode { small = -1 medium = 99 large = 100000 }
fn describe(mode Mode) string {
	return match mode {
		.small, .large { 'edge' }
		else { 'middle' }
	}
}
fn main() {
	println(delimiters[10])
	println(delimiters[96])
	println(delimiters[255])
	println(int(prefixes[0]))
	println(int(prefixes[2]))
	println(sizes[0] + sizes[1] + width)
	println(is_top_level_declaration_kind(.enum_decl))
	println(is_top_level_declaration_kind(.spec_fn_decl))
	last := flat.NodeKind.spec_fn_decl
	println(match last { .spec_fn_decl { 1 } else { 0 } })
	println(ImplicitIndexOpKind.import_alias.prefix())
	println(ImplicitIndexOpKind.global.prefix())
	println(ImplicitIndexOpKind.alias.is_type_key())
	println(ImplicitIndexOpKind.global.is_type_key())
	println(describe(.small))
	println(describe(.medium))
	println(describe(.large))
}
")!
		program := os.join_path(dir, 'methods')
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'true\ntrue\nfalse\n65536\n128\n12\ntrue\nfalse\n1\ni:\ng:\ntrue\nfalse\nedge\nmiddle\nedge'
	}
}

fn test_metal_optional_integer_aliases() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_optional_id_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'ids')
		ssa := os.join_path(@VMODROOT, 'vlib', 'v', 'ssa')
		ids := os.read_lines(os.join_path(ssa, 'ssa.v'))!.filter(it.starts_with('pub type ValueID ='))
		assert ids.len == 1
		bounds := os.read_file(os.join_path(ssa, 'bounds_check.v'))!
		header := source_block(bounds, 'struct IndexHeader {')!
		os.write_file(input, 'module main\n' + ids[0] + '\n' + header + '
fn (v ValueID) number() int { return int(v) }
fn length(id ?ValueID) int {
	if present := id { return present.number() }
	return -1
}
type Label = u32
fn fallback(id ?Label) u32 {
	value := id or { Label(9) }
	return u32(value)
}
fn main() {
	mut h := IndexHeader{}
	println(length(h.length))
	h.length = ValueID(0)
	println(h.length != none)
	println(length(h.length))
	h.length = none
	println(h.length == none)
	println(length(ValueID(-3)))
	println(length(?ValueID(ValueID(7))))
	println(fallback(Label(0)))
	println(fallback(none))
}
')!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '-1\ntrue\n0\ntrue\n-3\n7\n0\n9'
	}
}

fn test_metal_optional_array_parameters_and_fields() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_optional_array_${os.getpid()}')
		os.mkdir_all(os.join_path(dir, 'types'))!
		os.mkdir_all(os.join_path(dir, 'flat'))!
		defer { os.rmdir_all(dir) or {} }
		os.write_file(os.join_path(dir, 'flat', 'flat.v'), 'module flat\npub struct Node {}\n')!
		os.write_file(os.join_path(dir, 'types', 'types.v'), 'module types
pub type Type = int | string
pub struct Field { pub: name string }
')!
		gen := os.read_lines(os.join_path(@VMODROOT, 'vlib', 'v', 'gen', 'c', 'fn.v'))!
		sig := gen.filter(it.starts_with('fn (mut g FlatGen) gen_call_args_for_callee('))
		assert sig.len == 1
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'params')
		os.write_file(input, "module main
import types
import flat
struct FlatGen {
mut:
	count int
	fields ?[]types.Field
}
${sig[0]}
	if args := callee_fn_value_params {
		g.count = args.len
		if args.len > 0 { println(args[0] is string) }
	} else { g.count = -1 }
}
enum Kind { first last }
fn first(items ?[]Kind) bool {
	if values := items { return values[0] == Kind.first }
	return false
}
fn size(items ?[]int) int {
	values := items or { [1,2,3] }
	return values.len
}
fn main() {
	mut g := FlatGen{}
	node := &flat.Node{}
	g.gen_call_args_for_callee('a', node, 0, 'b', none)
	println(g.count)
	mut args := []types.Type{}
	g.gen_call_args_for_callee('a', node, 0, 'b', args)
	println(g.count)
	args << types.Type('value')
	g.gen_call_args_for_callee('a', node, 0, 'b', args)
	println(g.count)
	println(g.fields == none)
	g.fields = [types.Field{name:'field'}]
	if fields := g.fields { println(fields[0].name) }
	g.fields = none
	println(g.fields == none)
	println(size(none))
	println(size([]int{}))
	println(size([2]))
	println(first([Kind.first]))
}")!
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '-1\n0\ntrue\n1\ntrue\nfield\ntrue\n3\n0\n1\ntrue'
		for invalid in ["?[]int(['wrong'])", '?[]int(1)', '?[]int(none).len', '?[]?int([1])'] {
			os.write_file(input, 'fn main() { x := ${invalid} }')!
			build(input, program + '.o') or { continue }
			assert false, 'unexpectedly compiled ${invalid}'
		}
	}
}

fn test_metal_optional_sum_parameters_and_fields() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_optional_sum_${os.getpid()}')
		os.mkdir_all(os.join_path(dir, 'types'))!
		defer { os.rmdir_all(dir) or {} }
		os.write_file(os.join_path(dir, 'types', 'types.v'), 'module types\npub type Type = int | string\n')!
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'optional')
		os.write_file(input, "module main
import types
struct Context {
mut:
	owner ?types.Type
}
fn name_of(owner ?types.Type) string {
	if typ := owner {
		if typ is int { return 'number' }
		return 'text'
	}
	return 'absent'
}
fn unwrap(owner ?types.Type) types.Type {
	return owner or { types.Type('default') }
}
fn main() {
	mut ctx := Context{}
	println(ctx.owner == none)
	println(name_of(ctx.owner))
	zero := types.Type(0)
	ctx.owner = zero
	println(name_of(ctx.owner))
	println(name_of(none))
	println(name_of(types.Type('v')))
	println(name_of(?types.Type(zero)))
	println(unwrap(ctx.owner) is int)
	println(unwrap(none) is string)
	ctx.owner = none
	println(ctx.owner == none)
}")!
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'true\nabsent\nnumber\nabsent\ntext\nnumber\ntrue\ntrue\ntrue'
		os.write_file(input, 'module main\nimport types\nfn main() { x := ?types.Type(true) println(x == none) }')!
		build(dir, program + '.o') or { return }
		assert false, 'accepted an unrelated optional sum payload'
	}
}

fn test_metal_checker_sum_defaults() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_checker_defaults_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		lib := os.join_path(@VMODROOT, 'vlib', 'v', 'types')
		fields := os.read_lines(os.join_path(lib, 'checker.v'))!.filter(it.trim_space().starts_with('sel_decl_memo_type '))
		dsl := os.read_lines(os.join_path(lib, 'checker_generic_constraints.v'))!.filter(it.trim_space().starts_with('dsl_elem ') && it.contains('Type(void_)'))
		assert fields.len == 1
		assert dsl.len == 1
		header := 'module main
struct Void { dummy_ u8 }
struct Number { n int }
type Type = Void | Number
const void_ = Void{}
struct Memo {
' + fields[0] + '\n' + dsl[0] + '
	value Type = Type(Number{n: 42})
	implicit Type = Number{n: 17}
	empty Type = Void{}
	valid bool = true
}
'
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'memo')
		os.write_file(input, header + '
fn main() {
	m := Memo{}
	println(m.sel_decl_memo_type is Void)
	println(m.dsl_elem is Void)
	v := m.value
	if v is Number { println(v.n) }
	item := m.implicit
	if item is Number { println(item.n) }
	println(m.empty is Void)
	println(m.valid)
}')!
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'true\ntrue\n42\n17\ntrue\ntrue'
		for invalid in ['Type(1)', 'Type(Void{}', 'Type(true)', 'Type(Void{}, Void{})', 'Other{}',
			'Void{', 'Number{n: true}'] {
			os.write_file(input, header +
				'struct Other {}\nstruct Bad { value Type = ${invalid} }\nfn main() { b := Bad{} println(b.value is Void) }')!
			build(dir, program + '.o') or { continue }
			assert false, 'unexpectedly compiled ${invalid}'
		}
	}
}

fn test_metal_preflight_map_reset() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_preflight_${os.getpid()}')
		os.mkdir_all(os.join_path(dir, 'flat'))!
		defer { os.rmdir_all(dir) or {} }
		os.write_file(os.join_path(dir, 'flat', 'flat.v'), 'module flat\npub type NodeId = i32\n')!
		checker := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'types', 'checker.v'))!
		header := 'module main\nimport flat\n' +
			source_block(checker, 'struct PreflightOptionLayer {')! + '
struct Context {
mut:
	preflight_option_layers map[flat.NodeId]PreflightOptionLayer
}
fn reset(mut ctx Context) {
	ctx.preflight_option_layers.clear()
}
'
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'reset')
		os.write_file(input, header + "
fn main() {
	mut ctx := Context{}
	id := flat.NodeId(1)
	ctx.preflight_option_layers[id] = PreflightOptionLayer{
		keys: ['value']
		restores_smartcasts: true
	}
	mut saved := ctx.preflight_option_layers.clone()
	reset(mut ctx)
	println(ctx.preflight_option_layers.len)
	println(ctx.preflight_option_layers[id].keys.len)
	println(saved[id].keys[0])
	println(saved[id].restores_smartcasts)
	saved.clear()
	saved.clear()
	println(saved.len)
	saved[id] = PreflightOptionLayer{keys: ['new']}
	println(saved[id].keys[0])
	println(saved.len)
}")!
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '0\n0\nvalue\ntrue\n0\nnew\n1'
		for invalid in [
			'ctx := Context{}\nctx.preflight_option_layers.clear()',
			'mut ctx := Context{}\nctx.preflight_option_layers.clear(1)',
			'm := map[flat.NodeId]PreflightOptionLayer{}\nm.clear()',
			'mut m := map[flat.NodeId]PreflightOptionLayer{}\nm[1] = Context{}',
		] {
			os.write_file(input, header + '\nfn main() {\n${invalid}\n}')!
			build(dir, program + '.o') or { continue }
			assert false, 'unexpectedly compiled ${invalid}'
		}
	}
}

fn test_metal_checker_map_snapshots() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_map_snapshots_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		lib := os.join_path(@VMODROOT, 'vlib', 'v', 'types')
		checker := os.read_file(os.join_path(lib, 'checker.v'))!
		comptime := os.read_file(os.join_path(lib, 'checker_comptime.v'))!
		header := 'module main\n' +
			source_block(comptime, 'fn clone_pointer_binding_value_keys(')! +
			source_block(checker, 'fn clone_pointer_alias_goto_states(')!
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'states')
		os.write_file(input, header + "
fn main() {
	mut state := map[string][]string{}
	println(state.clone().len)
	state['a'] = ['first', 'last']
	state['b'] = ['next']
	mut states := map[string][]map[string][]string{}
	states['jump'] = [state]
	saved := clone_pointer_alias_goto_states(states)
	state['a'] = ['other']
	println(saved['jump'][0]['a'][0])
	println(saved['missing'].len)
	println(saved.len)
	mut nums := map[u32][]map[int]bool{}
	mut flags := map[int]bool{}
	flags[3] = true
	nums[1] = [flags]
	println(nums[1][0][3])
	mut values := map[string]int{}
	values['a'] = 3
	values['b'] = 4
	mut copied := values.clone()
	for k, mut v in copied {
		v += 1
		if k == 'a' { continue }
		v += 10
	}
	copied.delete('a')
	copied['c'] = 7
	println(values['a'])
	println(values['b'])
	for k, v in copied {
		println(k)
		println(v)
	}
}
")!
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '0\nfirst\n0\n1\ntrue\n3\n4\nb\n15\nc\n7'
		for invalid in [
			'm := map[int]int{}\nfor _, mut v in m { v = 1 }',
			'mut m := map[int]int{}\nfor _, v in m { v = 1 }',
			'mut m := map[int]int{}\nfor k, mut v in m { k = 2 }',
			'mut m := map[int]int{}\nfor _, mut v in m { v = false }',
			'mut m := map[int][]map[int]bool{}\nm[1] = [map[int][]bool{}]',
			'mut m := map[int][]map[int]bool{}\nm[1] = [map[string]bool{}]',
			'mut m := map[int][]map[int]bool{}\nm[1] = map[int]bool{}',
		] {
			os.write_file(input, 'fn main() {\n${invalid}\n}')!
			build(dir, program + '.o') or { continue }
			assert false, 'unexpectedly compiled ${invalid}'
		}
	}
}

fn test_metal_checker_reference_arrays() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_cache_refs_${os.getpid()}')
		os.mkdir_all(os.join_path(dir, 'types'))!
		defer { os.rmdir_all(dir) or {} }
		checker := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'types', 'checker.v'))!
		lines := checker.split_into_lines()
		sizes := lines.filter(it.starts_with('const type_cache_recent_slots ='))
		fields := lines.filter(it.trim_space().starts_with('parse_value_recent_values '))
		assert sizes.len == 1
		assert fields.len == 1
		os.write_file(os.join_path(dir, 'types', 'types.v'), 'module types
pub struct Item { pub: n int }
pub type Type = Item | int
pub type Other = Item | string
type Private = Item | bool
')!
		header := 'module main
import types
' + sizes[0] + '
struct Cache {
mut:
' + fields[0].replace('&Type', '&types.Type') + '
	items [2]&types.Item
}
'
		program := os.join_path(dir, 'cache')
		input := os.join_path(dir, 'main.v')
		os.write_file(input, header + '
fn get(values [type_cache_recent_slots]&types.Type, i int) &types.Type {
	return values[i]
}
fn main() {
	mut c := Cache{}
	println(c.parse_value_recent_values.len)
	println(isnil(c.parse_value_recent_values[0]))
	println(isnil(c.items[0]))
	v := types.Type(types.Item{n: 42})
	c.parse_value_recent_values[type_cache_recent_slots - 1] = &v
	entry := get(c.parse_value_recent_values, type_cache_recent_slots - 1)
	if entry is types.Item { println(entry.n) }
	c.items[1] = &types.Item{n: 7}
	println(c.items[1].n)
	local := [2]&types.Type{init: &v}
	println(local[0] is types.Item)
	empty := unsafe { [4096]&types.Type{} }
	println(isnil(empty[4095]))
}')!
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '512\ntrue\ntrue\n42\n7\ntrue\ntrue'
		for invalid in [
			'a := [2]&types.Type{}',
			'a := [2]&types.Item{}',
			'a := unsafe { [4097]&types.Type{} }',
			'a := unsafe { [2]&types.Private{} }',
			'a := unsafe { [2]&int{} }',
			'mut c := Cache{}\nv := types.Other(types.Item{})\nc.parse_value_recent_values[1] = &v',
			'mut c := Cache{}\nc.parse_value_recent_values[0] = 1',
			'c := Cache{}\nc.items[0] = &types.Item{}',
		] {
			os.write_file(input, header + '\nfn main() {\n${invalid}\n}')!
			build(dir, program + '.o') or { continue }
			assert false, 'unexpectedly compiled ${invalid}'
		}
	}
}

fn test_metal_checker_layout_map() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_layout_map_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		lib := os.join_path(@VMODROOT, 'vlib', 'v', 'types')
		layout := os.read_file(os.join_path(lib, 'allocation_layout.v'))!
		ids := os.read_lines(os.join_path(lib, 'type_interner.v'))!.filter(it.starts_with('pub type TypeId ='))
		assert ids.len == 1
		header := 'module main\n' + ids[0] + '\n' +
			source_block(layout, '@[flag]\npub enum AllocationLayout {')! + '
enum Other { aligned }
struct Cache {
mut:
	allocation_layouts map[TypeId]AllocationLayout
}
fn lookup(m &map[TypeId]AllocationLayout, id TypeId) AllocationLayout {
	if cached := m[id] { return cached }
	return .scanned
}
'
		program := os.join_path(dir, 'layout')
		input := os.join_path(dir, 'main.v')
		os.write_file(input, header + '
fn main() {
	mut c := Cache{allocation_layouts: map[TypeId]AllocationLayout{}}
	id := TypeId(7)
	println(lookup(c.allocation_layouts, id) == .scanned)
	c.allocation_layouts[id] = .aligned
	println(lookup(c.allocation_layouts, id) == .aligned)
	for k, value in c.allocation_layouts {
		println(k == id)
		println(value == AllocationLayout.aligned)
	}
}')!
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'true\ntrue\ntrue\ntrue'
		for invalid in [
			'mut c := Cache{}\nc.allocation_layouts[TypeId(1)] = Other.aligned',
			'm := map[TypeId]Other{}\nprintln(lookup(m, TypeId(1)) == .aligned)',
		] {
			os.write_file(input, header + '\nfn main() {\n${invalid}\n}')!
			build(dir, program + '.o') or { continue }
			assert false, 'unexpectedly compiled ${invalid}'
		}
	}
}

fn test_metal_fixed_sum_array_fields() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_fixed_sums_${os.getpid()}')
		os.mkdir_all(os.join_path(dir, 'types'))!
		defer { os.rmdir_all(dir) or {} }
		gen := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'gen', 'c', 'cleanc.v'))!
		cache := source_block(gen, 'struct FixedArrayTypeSeen {')!
		os.write_file(os.join_path(dir, 'types', 'types.v'), 'module types
pub struct Void { dummy_ u8 }
pub struct Value { pub: n int }
pub type Type = Void | Value | int
type Private = Void | Value
')!
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'cache')
		header := 'module main\nimport types\n' + cache
		os.write_file(input, header + "
fn store(typ &types.Type, name string, mut seen FixedArrayTypeSeen) {
	slot := seen.values.len - 1
	seen.values[slot] = *typ
	seen.modules[slot] = name
	seen.seen[slot] = true
}
fn read(typ types.Type) int {
	if typ is types.Value { return typ.n }
	return -1
}
fn main() {
	mut seen := FixedArrayTypeSeen{}
	println(seen.values.len)
	empty := seen.values[0]
	println(empty is types.Void)
	match empty {
		types.Void, types.Value { println('set') }
		else { println('empty') }
	}
	println(read(seen.values[4095]))
	value := types.Type(types.Value{n: 42})
	store(&value, 'v', mut seen)
	println(read(seen.values[4095]))
	println(read(seen.values[0]))
	println(seen.modules[4095])
	println(seen.seen[4095])
	mut local := [2]types.Type{init: types.Type(types.Void{})}
	local[1] = types.Value{n: 7}
	println(read(local[1]))
	println(read(local[0]))
}")!
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '4096\nfalse\nempty\n-1\n42\n-1\nv\ntrue\n7\n-1'
		for invalid in [
			'a := [2]types.Type{}',
			'a := unsafe { [4097]types.Type{} }',
			'a := unsafe { [2]types.Private{} }',
			'mut a := FixedArrayTypeSeen{}\na.values[0] = true',
			'a := FixedArrayTypeSeen{}\na.seen[0] = true',
		] {
			os.write_file(input, header + '\nfn main() {\n${invalid}\n}')!
			build(dir, program + '.o') or { continue }
			assert false, 'unexpectedly compiled ${invalid}'
		}
		transform := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'transform', 'transform.v'))!
		recent := source_block(transform, 'struct CallParamTypesRecentCache {')!
		rows := 'module main\nimport types\n' + recent
		os.write_file(input, rows + '
fn read(typ types.Type) int {
	if typ is types.Value { return typ.n }
	return -1
}
fn main() {
	mut cache := CallParamTypesRecentCache{}
	println(cache.params.len)
	println(cache.params[0].len)
	slot := cache.params.len - 1
	mut params := []types.Type{}
	params << types.Type(types.Value{n: 42})
	cache.params[slot] = params
	println(cache.params[slot].len)
	println(read(cache.params[slot][0]))
	println(cache.params[0].len)
	cache.params[slot] = []types.Type{}
	println(cache.params[slot].len)
	mut rows := [1024][]types.Value{}
	mut values := []types.Value{}
	values << types.Value{n: 9}
	rows[1023] = values
	println(rows[0].len)
	println(rows[1023][0].n)
}
')!
		build(dir, program)!
		check := os.exec([program])
		assert check.exit_code == 0, check.output
		assert check.output.trim_space().split_into_lines() == ['128', '0', '1', '42', '0', '0',
			'0', '9']
		for invalid in [
			'a := [1025][]types.Value{}',
			'a := [2][]types.Private{}',
			'mut c := CallParamTypesRecentCache{} c.params[0] = []types.Value{}',
			'c := CallParamTypesRecentCache{} c.params[0] = []types.Type{}',
		] {
			os.write_file(input, rows + '\nfn main() {\n${invalid}\n}')!
			build(dir, program + '.o') or { continue }
			assert false, 'unexpectedly compiled ${invalid}'
		}
	}
}

fn test_metal_flat_ids_and_probe_storage() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_flat_${os.getpid()}')
		os.mkdir_all(os.join_path(dir, 'flat'))!
		defer { os.rmdir_all(dir) or {} }
		flat := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'flat', 'flat.v'))!
		start := flat.index('pub type NodeId =') or { return error('missing NodeId') }
		end := flat.index('const parent_page_size') or { return error('missing empty_node') }
		os.write_file(os.join_path(dir, 'flat', 'flat.v'), 'module flat\n' + flat[start..end] +
			source_block(flat, 'pub struct TextProbeCache {')! + '\npub const count = 42\nconst hidden = 12\n')!
		os.write_file(os.join_path(dir, 'main.v'), "module main
import flat

struct Context {
	expected_expr_node flat.NodeId = flat.empty_node
	n int = flat.count
}

fn advance(id flat.NodeId) flat.NodeId {
	return flat.NodeId(int(id) + 1)
}

fn main() {
	cache := flat.TextProbeCache{}
	println(cache.values[4095].len)
	check_storage()
	println(int(flat.empty_node))
	ctx := Context{}
	println(int(ctx.expected_expr_node))
	println(ctx.n)
	mut nodes := []flat.NodeId{}
	nodes << advance(flat.empty_node)
	println(int(nodes[0]))
	println(int(nodes[flat.NodeId(0)]))
	mut texts := map[string]flat.TextId{}
	texts['last'] = flat.TextId(4294967295)
	println(u32(texts['last']))
}

struct Marker { index int }

fn store(mut ptrs [4096]voidptr, mut vals [4096]string, mut ids [4096]u16, slot int, ptr voidptr) {
	ptrs[slot] = ptr
	vals[slot] = 'cached'
	ids[slot] = u16(65535)
}
fn check_storage() {
	mut ptrs := unsafe { [4096]voidptr{} }
	mut vals := [4096]string{}
	mut ids := [4096]u16{}
	marker := &Marker{index: 4095}
	ptr := unsafe { voidptr(marker) }
	println(vals[4095].len)
	store(mut ptrs, mut vals, mut ids, marker.index, ptr)
	println(ptrs[4095] == ptr)
	println(vals[4095])
	println(ids[4095])
	println(vals[0].len)
}
")!
		program := os.join_path(dir, 'flat_cache')
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '0\n0\ntrue\ncached\n65535\n0\n-1\n-1\n42\n0\n0\n4294967295'
		for invalid in ['flat.hidden', 'flat.empty_node', 'missing.count'] {
			os.write_file(os.join_path(dir, 'main.v'), 'module main\nimport flat\nstruct Context { n int = ${invalid} }\nfn main() { ctx := Context{} println(ctx.n) }')!
			build(dir, program + '.o') or { continue }
			assert false, 'unexpectedly compiled int default ${invalid}'
		}
	}
}

fn test_metal_worker_channels_and_joins() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_jobs_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		// Bound the child process even if a synchronization regression blocks a worker.
		os.write_file(os.join_path(dir, 'main.c.v'), '@[has_globals]
module main

fn C.alarm(seconds u32) u32

struct Job {
	value int
	done chan int
}

struct Registry {
mut:
	waiters map[u64]chan bool
}

__global tasks [2]thread

fn publish(job Job) {
	job.done <- job.value
}

fn respond(requests chan chan bool) {
	reply := <-requests
	reply <- true
}

fn send_many(out chan Job, done chan int, start int) int {
	for i in 0 .. 100 {
		out <- Job{value: start + i, done: done}
	}
	return start
}

fn main() {
	C.alarm(u32(8))
	done := chan int{}
	tasks[0] = spawn publish(Job{value: 42, done: done})
	println(<-done)
	tasks[0].wait()
	n := 3
	jobs := chan Job{cap: n}
	mut workers := []thread int{cap: 4}
	for i in 0 .. 4 {
		workers << spawn send_many(jobs, done, i * 100)
	}
	mut total := 0
	for _ in 0 .. 400 {
		job := <-jobs
		total += job.value
	}
	println(total)
	for result in workers.wait() { println(result) }
	mut pending := []thread{}
	pending << spawn publish(Job{value: 123, done: done})
	println(<-done)
	pending[0].wait()
	spawn publish(Job{value: 456, done: done})
	println(<-done)
	requests := chan chan bool{}
	reply := chan bool{cap: 1}
	mut registry := Registry{}
	id := u64(9)
	registry.waiters[id] = reply
	stored := registry.waiters[id]
	worker := spawn respond(requests)
	requests <- stored
	println(<-reply)
	worker.wait()
}
')!
		program := os.join_path(dir, 'workers')
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '42\n79800\n0\n100\n200\n300\n123\n456\ntrue'
	}
}

fn test_metal_fastc_worker_map_results() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_worker_maps_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'workers')
		src := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'gen', 'fastc',
			'parallel_notd_v3_no_parallel.v'))!
		os.write_file(input, 'module main\n' + source_block(src, 'struct FastcPendingReferences {')! +
			source_block(src, 'fn fastc_wait_referenced_function_names(')! + "
fn collect(key string) map[string]bool {
	mut hits := map[string]bool{}
	hits[key] = true
	return hits
}
fn names() map[u64]string {
	mut items := map[u64]string{}
	items[u64(4294967296)] = 'worker'
	return items
}
fn main() {
	mut pending := FastcPendingReferences{workers: [spawn collect('used')]}
	found := fastc_wait_referenced_function_names(mut pending)
	println(found['used'])
	println('unused' in found)
	mut workers := []thread map[u64]string{}
	workers << spawn names()
	all := workers.wait()
	println(all[0][u64(4294967296)])
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'true\nfalse\nworker'
		for invalid in ['map[int]bool', 'map[string]int'] {
			os.write_file(input, 'fn collect() map[string]bool { return map[string]bool{} }
fn main() {
	mut workers := []thread ${invalid}{}
	workers << spawn collect()
}')!
			build(input, program + '.o') or { continue }
			assert false, 'accepted mismatched thread result ${invalid}'
		}
	}
}

fn test_metal_worker_pointer_results() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_thread_ptr_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'workers.v')
		program := os.join_path(dir, 'workers')
		os.write_file(input, 'module main

struct Marker { n int }

fn forward(p voidptr) voidptr { return p }
fn empty() voidptr { return unsafe { nil } }
fn announce() voidptr {
	println(42)
	return unsafe { nil }
}

fn join(threads []thread voidptr) {
	_ = threads.wait()
}

fn main() {
	a := &Marker{n: 1}
	p := voidptr(a)
	mut threads := []thread voidptr{cap: 2}
	threads << spawn forward(p)
	threads << spawn empty()
	results := threads.wait()
	println(results.len)
	println(results[0] == p)
	println(isnil(results[1]))
	single := spawn forward(p)
	println(single.wait() == p)
	mut remaining := []thread voidptr{}
	remaining << spawn announce()
	join(remaining)
	println(43)
}
')!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '2\ntrue\ntrue\ntrue\n42\n43'
	}
}

fn test_metal_driver_release_worker() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_release_${os.getpid()}')
		os.mkdir_all(os.join_path(dir, 'flat'))!
		defer { os.rmdir_all(dir) or {} }
		os.mkdir(os.join_path(dir, 'transform'))!
		os.write_file(os.join_path(dir, 'flat', 'tree.v'), 'module flat
pub struct FlatAst { pub: used bool }
')!
		// Isolate the driver worker from the rest of the transform pass.
		os.write_file(os.join_path(dir, 'transform', 'helper.v'), 'module transform
import flat
pub fn nodes_have_text_in_scopes(a &flat.FlatAst, scopes []voidptr) bool {
	return a.used
}
')!
		driver := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'driver', 'driver.v'))!
		os.write_file(os.join_path(dir, 'main.c.v'), 'module main\nimport flat\nimport transform\n' +
			source_block(driver, 'fn release_unreferenced_transform_helper_scopes(')! + "
fn C.alarm(seconds u32) u32
fn free_prealloc_scopes(scopes []voidptr) { println('free') }
fn status() string { return 'joined' }
fn main() {
	C.alarm(u32(8))
	released := chan bool{cap: 1}
	scopes := []voidptr{}
	a := &flat.FlatAst{}
	worker := spawn release_unreferenced_transform_helper_scopes(a, scopes, released)
	worker.wait()
	if <-released { println('released') }
	b := &flat.FlatAst{used: true}
	job := spawn release_unreferenced_transform_helper_scopes(b, scopes, released)
	println(<-released)
	job.wait()
	message := spawn status()
	println(message.wait())
}
")!
		program := os.join_path(dir, 'release')
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'free\nreleased\nfalse\njoined'
	}
}

fn test_metal_driver_scope_pointers() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_scopes_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		driver := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'driver', 'driver.v'))!
		os.write_file(os.join_path(dir, 'main.v'), 'module main\n' +
			source_block(driver, 'fn transform_helper_scopes_fit_retention_budget(')! + '
struct Scope { id int }
fn main() {
	first := &Scope{id: 1}
	second := &Scope{id: 2}
	ptr := unsafe { voidptr(first) }
	mut scopes := []voidptr{}
	scopes << ptr
	scopes << unsafe { voidptr(second) }
	println(transform_helper_scopes_fit_retention_budget(scopes))
	for scope in scopes { println(scope == ptr) }
	items := [ptr, scopes[1]]
	println(items[1] == scopes[1])
}
')!
		program := os.join_path(dir, 'scopes')
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'false\ntrue\nfalse\ntrue'
	}
}

fn test_metal_driver_optional_flags() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_flags_${os.getpid()}')
		os.mkdir_all(os.join_path(dir, 'pref'))!
		defer { os.rmdir_all(dir) or {} }
		lib := os.join_path(@VMODROOT, 'vlib', 'v')
		pref := os.read_file(os.join_path(lib, 'pref', 'pref.v'))!
		os.write_file(os.join_path(dir, 'pref', 'pref.v'), 'module pref\n' +
			source_block(pref, 'pub enum Subsystem {')!)!
		driver := os.read_file(os.join_path(lib, 'driver', 'driver.v'))!
		target := os.read_file(os.join_path(lib, 'driver', 'windows_c_compiler_target.v'))!
		os.write_file(os.join_path(dir, 'main.v'), 'module main\nimport pref\n' +
			source_block(driver, 'struct V3CCompilerFlagOptions {')! +
			source_block(driver, 'struct V3TccResourceFlags {')! +
			source_block(target, 'enum V3LtoLink {')! + "
fn v_tcc_resource_flags(vroot string) V3TccResourceFlags {
	println('fallback')
	return V3TccResourceFlags{include_arg: vroot}
}
fn show(options V3CCompilerFlagOptions) {
	println(options.tcc_resources == none)
	tcc_resources := options.tcc_resources or { v_tcc_resource_flags(options.vroot) }
	println(tcc_resources.include_arg)
	if flags := options.tcc_resources {
		println(flags.library_arg)
	}
}
fn main() {
	show(V3CCompilerFlagOptions{vroot: 'root'})
	flags := V3TccResourceFlags{include_arg: 'include', library_arg: 'lib'}
	show(V3CCompilerFlagOptions{tcc_resources: flags})
	mut saved := ?V3TccResourceFlags(none)
	saved = flags
	if active := saved { println(active.library_arg) }
	saved = none
	println(saved == none)
}
")!
		program := os.join_path(dir, 'options')
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'true\nfallback\nroot\nfalse\ninclude\nlib\nlib\ntrue'
	}
}

fn test_metal_driver_path_storage() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_storage_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		src := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'driver', 'c_debug_dir_exit.v'))!
		start := src.index('const max_c_debug_dir_path =') or { return error('missing path limit') }
		end := src.index('fn v3_keep_c_debug_dir_untouched(') or { return error('missing path storage') }
		os.write_file(os.join_path(dir, 'main.v'), '@[has_globals]\nmodule main\n' + src[start..end] +
			source_block(src, 'fn v3_keep_c_debug_dir_untouched(')! +
			source_block(src, 'fn v3_forget_untouched_c_debug_dir(')! + "
__global fds [2]i32
fn main() {
	println(v3_c_debug_dir_untouched.len)
	println(v3_c_debug_dir_untouched[4095])
	v3_keep_c_debug_dir_untouched('abc')
	println(v3_c_debug_dir_untouched_len)
	println(v3_c_debug_dir_untouched[2])
	v3_forget_untouched_c_debug_dir()
	println(v3_c_debug_dir_untouched_len)
	v3_c_debug_dir_untouched[4095] = 255
	println(v3_c_debug_dir_untouched[4095])
	fds[1] = -17
	println(fds[0])
	println(fds[1])
	v3_c_debug_dir_watched_tid = 4294967297
	println(v3_c_debug_dir_watched_tid)
	v3_c_debug_dir_hook_registered = true
	println(v3_c_debug_dir_hook_registered)
}
")!
		program := os.join_path(dir, 'storage')
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '4096\n0\n3\n99\n0\n255\n0\n-17\n4294967297\ntrue'
	}
}

fn test_metal_driver_directive_order() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_visit_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		src := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'driver', 'arm64_external_link.v'))!
		os.write_file(os.join_path(dir, 'main.v'), 'module main\n' +
			source_block(src, 'struct NativeCDirective {')! +
			source_block(src, 'fn native_c_visit_directive_module(')! + "
fn main() {
	mut by_module := map[string][]NativeCDirective{}
	by_module['app'] = [NativeCDirective{text: 'before', before_import: true}, NativeCDirective{text: 'after'}]
	by_module['dep'] = [NativeCDirective{text: 'dep'}]
	mut imports := map[string][]string{}
	imports['app'] = ['bridge', 'dep']
	imports['bridge'] = ['dep']
	imports['dep'] = ['app']
	mut visiting := map[string]bool{}
	mut visited := map[string]bool{}
	mut lines := []string{}
	native_c_visit_directive_module('app', by_module, imports, mut visiting, mut visited, mut lines)
	for line in lines { println(line) }
	println(visiting.len)
	println(visited.len)
	println(imports['other'].len)
	mut counts := map[string]int{}
	counts['zero'] = 0
	println(counts['zero'] or { 42 })
	println(counts['missing'] or { 42 })
}
")!
		program := os.join_path(dir, 'visit')
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'before\ndep\nafter\n0\n3\n0\n0\n42'
	}
}

fn test_metal_compiler_preferences() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_pref_${os.getpid()}')
		os.mkdir_all(os.join_path(dir, 'sync'))!
		defer { os.rmdir_all(dir) or {} }
		os.mkdir(os.join_path(dir, 'os'))!
		lib := os.join_path(@VMODROOT, 'vlib')
		pref := os.read_file(os.join_path(lib, 'v', 'pref', 'pref.v'))!
		pkg := os.read_file(os.join_path(lib, 'v', 'pref', 'pkgconfig.v'))!
		driver := os.read_file(os.join_path(lib, 'v', 'driver', 'program_link_inputs.v'))!
		os_src := os.read_file(os.join_path(lib, 'os', 'os.v'))!
		os.write_file(os.join_path(dir, 'os', 'os.v'), 'module os\n' +
			source_block(os_src, 'pub struct Result {')!)!
		// Use deterministic factories for the mutex and host-specific paths.
		os.write_file(os.join_path(dir, 'sync', 'factory.v'), 'module sync
pub struct Mutex { pub: id int }
pub fn new_mutex() &Mutex { return &Mutex{id: 91} }
')!
		start := pref.index('const macos_v_caller_vexe_env') or { return error('missing caller environment') }
		end := pref.index('// Subsystem') or { return error('missing subsystem') }
		source := 'module main\nimport sync\nimport os\n' + pref[start..end] +
			source_block(pref, 'pub enum Subsystem {')! + source_block(pref, 'pub struct Preferences {')! +
			source_block(pref, 'pub struct Target {')! + source_block(pkg, '@[heap]\nstruct PkgconfigConditions {')! +
			source_block(pkg, 'const pkgconfig_conditions =')! +
			source_block(pref, 'pub const cross_target_c_macros =')! +
			source_block(driver, 'const v_linker_value_options =')! + "
fn host_target() Target { return Target{arch: 'arm64'} }
fn detect_vexe() string { return 'vgpu' }
fn detect_vroot() string { return '/root' }
fn main() {
	println(cross_target_c_macros['arm64'])
	println(v_linker_value_options['output'])
	mut versions := map[string]os.Result{}
	versions['v'] = os.Result{output: 'test'}
	println(versions['v'].output)
	println(versions['x'].output.len)
	p := Preferences{}
	println(p.target.arch)
	println(p.vexe)
	println(p.vroot)
	println(p.thread_stack_size)
	println(p.meta_limit)
	println(p.backend)
	println(macos_v_private_environment_names[8])
	println(pkgconfig_conditions.mu.id)
	println(pkgconfig_conditions == pkgconfig_conditions)
	println(pkgconfig_condition_key('v'))
}
"
		os.write_file(os.join_path(dir, 'main.v'), source)!
		program := os.join_path(dir, 'preferences')
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '__V_arm64\n1\ntest\n0\narm64\nvgpu\n/root\n8388608\n1000000\nc\nV_MACOS_V3_CALLER_VEXE\n91\ntrue\n4953288700978903374'
	}
}

fn test_metal_static_enum_methods() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_static_enum_${os.getpid()}')
		os.mkdir_all(os.join_path(dir, 'token'))!
		defer { os.rmdir_all(dir) or {} }
		source := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'token', 'token.v'))!
		os.write_file(os.join_path(dir, 'token', 'token.v'), 'module token\n' +
			source_block(source, 'pub enum Token {')! + "
pub fn Token.classify(name string) Token {
	if name == 'fn' { return .key_fn }
	return .name
}
fn Token.hidden() Token { return .amp }
pub fn classify(name string) Token { return Token.classify(name) }
")!
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'tokens')
		header := 'module main\nimport token\nfn main() {\n'
		os.write_file(input, header + "
	println(token.Token.classify('fn') == token.Token.key_fn)
	println(token.classify('ident') == token.Token.name)
}")!
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'true\ntrue'
		for call in ['token.Token.hidden()', 'token.Token.name()', 'token.Token.classify(1)'] {
			os.write_file(input, header + 'println(${call} == token.Token.name)\n}')!
			build(dir, program + '.o') or { continue }
			assert false, 'unexpectedly compiled ${call}'
		}
	}
}

fn test_metal_token_file_array_fields() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_token_file_${os.getpid()}')
		os.mkdir_all(os.join_path(dir, 'layout'))!
		defer { os.rmdir_all(dir) or {} }
		os.write_file(os.join_path(dir, 'layout', 'layout.v'), 'module layout
pub const size = 1 << bits
const bits = 5
const hidden = 4
')!
		position := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'token', 'position.v'))!
		header := 'module main
import layout as sha256
const bits = 2
struct LineDirective {}
'
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'file')
		os.write_file(input, header + source_block(position, 'pub struct File {')! +
			source_block(position, 'pub fn (f &File) line_count() int {')! + '
fn main() {
	a := File{}
	b := File{line_offsets: [i32(0), i32(7)]}
	println(a.line_count())
	println(a.line_offsets[0])
	println(b.line_count())
	println(b.line_offsets[1])
	println(a.source_digest.len)
	digest := [sha256.size]u8{}
	println(digest.len)
	matrix := [bits][sha256.size]int{}
	println(matrix.len)
	println(matrix[0].len)
}
')!
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '1\n0\n2\n7\n32\n32\n2\n32'
		for field in ['[sha256.hidden]u8', '[sha256.unknown]u8', '[unknown.size]u8', '[]i32 = [true]',
			'[]i32 = [i32(0), false]', '[]int = [1, 2'] {
			os.write_file(input, header +
				'struct Bad { data ${field} }\nfn main() { b := Bad{} println(b.data.len) }')!
			build(dir, program + '.o') or { continue }
			assert false, 'unexpectedly compiled ${field}'
		}
	}
}

fn test_metal_file_reference_map_iteration() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_file_refs_${os.getpid()}')
		os.mkdir_all(os.join_path(dir, 'token'))!
		defer { os.rmdir_all(dir) or {} }
		position := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'token', 'position.v'))!
		os.write_file(os.join_path(dir, 'token', 'file.v'), 'module token
pub struct File {
pub:
	name string
	size int
	has_line_index bool
	line_offsets []i32
}
' +
			source_block(position, 'pub fn (f &File) has_source_lines() bool {')! +
			source_block(position, 'pub fn (f &File) line_count() int {')!)!
		os.write_file(os.join_path(dir, 'main.v'), "module main
import token as compiler_token

fn count(files map[int]&compiler_token.File) int {
	mut lines := 0
	for _, file in files {
		if !file.has_source_lines() { continue }
		lines += file.line_count()
	}
	return lines
}

fn main() {
	mut files := map[int]&compiler_token.File{}
	println(count(files))
	files[7] = &compiler_token.File{name: 'first'}
	files[2] = &compiler_token.File{name: 'second'}
	files[7] = &compiler_token.File{name: 'updated' has_line_index: true line_offsets: [i32(0), i32(2)]}
	files[9] = &compiler_token.File{name: 'last' has_line_index: true line_offsets: [i32(0)]}
	println(count(files))
	for key, file in files {
		println(key)
		println(file.name)
	}
	files.delete(2)
	files[2] = &compiler_token.File{name: 'again'}
	for key, file in files {
		println(file.name)
		if key == 9 { break }
	}
	if found := files[2] { println(found.name) }
	if missing := files[0] { println(missing.name) }
	println(files.len)
}
")!
		program := os.join_path(dir, 'maps')
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '0\n3\n7\nupdated\n2\nsecond\n9\nlast\nupdated\nlast\nagain\n3'
	}
}

fn test_metal_fastc_i64_memo_keys() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_fastc_memo_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'memo')
		src := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'gen', 'fastc', 'fastc.v'))!
		header := 'module main\n' + source_block(src, 'struct FastcRenderedExpression {')! +
			source_block(src, 'struct FastcComparisonMemoEntry {')! +
			source_block(src, 'struct FastcTypeMemoEntry {')!
		os.write_file(input, header + "
struct Hits[K, V] {
mut:
	items map[K]V
}
struct Memo {
mut:
	comparison_memo map[i64]FastcComparisonMemoEntry
	type_memo map[i64]FastcTypeMemoEntry
}
fn main() {
	mut m := Memo{}
	low := i64(-1)
	high := i64(4294967295)
	m.type_memo[low] = FastcTypeMemoEntry{typ: 3}
	m.type_memo[high] = FastcTypeMemoEntry{typ: 7}
	for key, entry in m.type_memo {
		println(key)
		println(entry.typ)
	}
	m.comparison_memo[low] = FastcComparisonMemoEntry{
		result: FastcRenderedExpression{source: 'a == b'}
	}
	if entry := m.comparison_memo[low] { println(entry.result.source) }
	println(high in m.comparison_memo)
	mut hits := Hits[i64, int]{items: map[i64]int{}}
	hits.items[low] = 9
	println(hits.items[low])
	println(hits.items[high] or { -2 })
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '-1\n3\n4294967295\n7\na == b\nfalse\n9\n-2'
		for invalid in ['m[u64(1)] = FastcTypeMemoEntry{}', 'm[i64(1)] = FastcComparisonMemoEntry{}'] {
			os.write_file(input, header + '\nfn main() { mut m := map[i64]FastcTypeMemoEntry{}\n${invalid}\n}')!
			build(input, program + '.o') or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_eval_directory_stream_map() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_streams_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'streams')
		src := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'eval', 'runtime_dirs.v'))!
		header := 'module main
struct ReferenceValue {
	address i64
}
' + source_block(src, '@[heap]\nstruct RuntimeDirectoryStream {')!
		// The keys have identical low words. Keep an alias-keyed map in the same program.
		os.write_file(input, header + 'struct Eval {
mut:
	runtime_os_dirs map[i64]&RuntimeDirectoryStream
}
type DirectoryId = i64
fn main() {
	mut e := Eval{}
	low := i64(-1)
	high := i64(4294967295)
	e.runtime_os_dirs[low] = &RuntimeDirectoryStream{handle: ReferenceValue{address: low}}
	e.runtime_os_dirs[high] = &RuntimeDirectoryStream{handle: ReferenceValue{address: high}}
	if stream := e.runtime_os_dirs[low] { println(stream.handle.address) }
	missing := e.runtime_os_dirs[i64(0)] or { &RuntimeDirectoryStream{} }
	println(missing.handle.address)
	for key, stream in e.runtime_os_dirs {
		println(key)
		println(stream.handle.address)
	}
	mut ids := map[DirectoryId]int{}
	ids[DirectoryId(3)] = 42
	println(ids[DirectoryId(3)])
}
')!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '-1\n0\n-1\n-1\n4294967295\n4294967295\n42'
		for invalid in ['m[u64(1)] = &RuntimeDirectoryStream{}', 'm[i64(1)] = &ReferenceValue{}',
			'println(m[i64(1)].handle.address)'] {
			os.write_file(input, header + 'fn main() { mut m := map[i64]&RuntimeDirectoryStream{}\n${invalid}\n}')!
			build(input, program + '.o') or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_eval_memory_pages() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_pages_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'pages')
		src := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'eval', 'native_memory.v'))!
		os.write_file(input, 'module main
const memory_page_size = 4096
struct MemoryObject {
	size i64
}
' + source_block(src, '@[heap]\nstruct MemoryAllocation {')! +
			source_block(src, 'struct MemoryStringView {')! +
			source_block(src, 'fn memory_byte(')! + 'fn main() {
	mut pages := map[i64][]u8{}
	mut objects := map[i64][]i64{}
	high := i64(4294967296)
	pages[i64(0)] = [u8(5), 6]
	pages[high] = [u8(8), 9]
	objects[high] = [i64(-3), high]
	allocation := &MemoryAllocation{pages: pages object_pages: objects}
	println(memory_byte(allocation, i64(0)))
	println(memory_byte(allocation, high * memory_page_size + 1))
	println(memory_byte(allocation, i64(4096)))
	for id, offsets in allocation.object_pages {
		println(id)
		println(offsets[0])
		println(offsets[1])
	}
}
')!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '5\n9\n0\n4294967296\n-3\n4294967296'
		for invalid in ['m[i64(0)] = [i64(1)]', 'm[i64(0)] = u8(1)', 'm[u64(0)] = [u8(1)]'] {
			os.write_file(input, 'fn main() { mut m := map[i64][]u8{}\n${invalid}\n}')!
			build(input, program + '.o') or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_ssa_builder_maps() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_builder_maps_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'maps')
		os.write_file(input, "module main
type TypeID = int
fn (id TypeID) number() int { return int(id) }
struct Builder {
mut:
	const_imports map[i32]map[string]string
	struct_embeds map[TypeID][]int
}
fn main() {
	mut b := Builder{}
	id := i32(-2)
	b.const_imports[id]['alias'] = 'real'
	b.const_imports[id]['name'] = 'value'
	println(b.const_imports[id]['alias'] or { 'missing' })
	println(b.const_imports[id]['unknown'] or { 'missing' })
	println(b.const_imports.len)
	for key, entries in b.const_imports {
		println(key)
		println(entries.len)
	}
	mut ids := map[i32]string{}
	ids[id] = 'first'
	println(ids[id])
	ids.delete(id)
	println(ids.len)
	mut table := map[i32]map[u64]int{}
	table[id][u64(4)] = 5
	println(table[id][u64(4)])
	typ := TypeID(3)
	b.struct_embeds[typ] = [1, 3, 5]
	println(b.struct_embeds[typ][2])
	for key, fields in b.struct_embeds {
		println(key.number())
		println(fields.len)
	}
	println(b.struct_embeds[TypeID(4)].len)
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'real\nmissing\n1\n-2\n2\nfirst\n0\n5\n5\n3\n3\n0'
		for invalid in [
			'mut m := map[i32]int{} m[u32(1)] = 1',
			"mut m := map[i32]map[string]string{} m[i32(1)][3] = 'bad'",
			"mut m := map[TypeID][]int{} m[TypeID(0)] = ['bad']",
		] {
			os.write_file(input, 'type TypeID = int\nfn main() { ${invalid} }')!
			build(input, program + '.o') or { continue }
			assert false, 'unexpectedly compiled ${invalid}'
		}
	}
}

fn test_metal_integer_alias_field_defaults() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_alias_defaults_${os.getpid()}')
		os.mkdir_all(os.join_path(dir, 'flat'))!
		defer { os.rmdir_all(dir) or {} }
		os.write_file(os.join_path(dir, 'flat', 'flat.v'), 'module flat
pub struct Node {}
pub type NodeId = i32
pub fn (id NodeId) number() int { return int(id) }
type Hidden = i32
')!
		channel := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'ssa', 'native_channel.v'))!
		header := 'module main\nimport flat\ntype Index = i32\n' +
			source_block(channel, 'struct NativeSelectCase {')!
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'defaults')
		os.write_file(input, header + '
struct Defaults {
	first Index = Index(-2147483648)
	last Index = Index(7)
}
fn main() {
	branch := NativeSelectCase{body_start: 3}
	println(branch.lhs_id.number())
	println(branch.body_start)
	d := Defaults{}
	println(d.first)
	println(d.last)
}')!
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '-1\n3\n-2147483648\n7'
		for invalid in ['flat.Hidden(1)', 'flat.Unknown(1)', 'Index(1)', 'flat.NodeId(2147483648)',
			'flat.NodeId(-2147483649)', 'flat.NodeId(1, 2)'] {
			os.write_file(input, header +
				'struct Bad { id flat.NodeId = ${invalid} }\nfn main() { b := Bad{} println(b.id) }')!
			build(dir, program + '.o') or { continue }
			assert false, 'unexpectedly compiled ${invalid}'
		}
	}
}

fn test_metal_integer_alias_map_keys() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_alias_keys_${os.getpid()}')
		os.mkdir_all(os.join_path(dir, 'flat'))!
		defer { os.rmdir_all(dir) or {} }
		flat := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'flat', 'flat.v'))!
		start := flat.index('pub type NodeId =') or { return error('missing NodeId') }
		end := flat.index('const parent_page_size') or { return error('missing empty_node') }
		os.write_file(os.join_path(dir, 'flat', 'flat.v'), 'module flat\n' + flat[start..end] +
			'\npub fn (id NodeId) number() int { return int(id) }\npub fn (id TextId) text_number() u32 { return u32(id) }\ntype Hidden = i32\n')!
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'keys')
		header := 'module main
import flat

struct FlatGen {
mut:
	cabi_int_out_args map[flat.NodeId]string
	public_predicates map[flat.NodeId]flat.NodeId
	defer_active_slots map[flat.NodeId]ValueID
}
type ValueID = int
fn (id ValueID) slot() int { return int(id) + 1 }
fn active(slots &map[flat.NodeId]ValueID, id flat.NodeId) ValueID {
	return slots[id]
}
'
		os.write_file(input, header + "
type Tag = u64
fn (tag Tag) number() u64 { return u64(tag) }
fn lookup(args &map[flat.NodeId]string, id flat.NodeId) string {
	if sub := args[id] { return sub }
	return 'missing'
}
fn main() {
	mut g := FlatGen{cabi_int_out_args: map[flat.NodeId]string{}}
	id := flat.empty_node
	g.cabi_int_out_args[id] = 'old'
	g.cabi_int_out_args[-1] = 'new'
	g.cabi_int_out_args[flat.NodeId(7)] = 'seven'
	println(id in g.cabi_int_out_args)
	println(g.cabi_int_out_args[-1])
	println(lookup(g.cabi_int_out_args, id))
	for key, val in g.cabi_int_out_args {
		println(key.number())
		println(val)
	}
	g.cabi_int_out_args.delete(id)
	g.cabi_int_out_args.delete(id)
	println(lookup(g.cabi_int_out_args, id))
	println(g.cabi_int_out_args.len)
	println(id !in g.cabi_int_out_args)
	g.public_predicates[id] = flat.NodeId(7)
	next := g.public_predicates[id]
	println(next.number())
	for key, value in g.public_predicates {
		println(key.number())
		println(value.number())
	}
	g.defer_active_slots = map[flat.NodeId]ValueID{}
	g.defer_active_slots[id] = ValueID(41)
	mut texts := map[flat.NodeId]flat.TextId{}
	texts[id] = flat.TextId(9)
	for key, value in texts {
		println(key.number())
		println(value.text_number())
	}
	slot_id := active(g.defer_active_slots, id)
	println(slot_id.slot())
	for key, slot in g.defer_active_slots {
		println(key.number())
		println(slot.slot())
	}
	mut tags := map[Tag]bool{}
	tags[4294967297] = true
	tags[1] = false
	println(tags[Tag(4294967297)])
	println(tags[Tag(1)])
	tags.delete(Tag(1))
	for k, _ in tags {
		println(k.number())
	}
}")!
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'true\nnew\nnew\n-1\nnew\n7\nseven\nmissing\n1\ntrue\n7\n-1\n7\n-1\n9\n42\n-1\n42\ntrue\nfalse\n4294967297'
		for invalid in [
			"mut g := FlatGen{}\ng.cabi_int_out_args['wrong'] = 'value'",
			"mut g := FlatGen{}\ng.cabi_int_out_args.delete('wrong')",
			'g := FlatGen{}\ng.cabi_int_out_args.delete(flat.empty_node)',
			'm := map[flat.NodeId]flat.TextId{}\nprintln(active(m, flat.empty_node))',
			'm := map[flat.NodeId]flat.Hidden{}\nprintln(m.len)',
			'm := map[flat.NodeId]flat.Missing{}\nprintln(m.len)',
			'm := map[flat.NodeId]FlatGen{}\nprintln(active(m, flat.empty_node))',
			'm := map[flat.Hidden]string{}\nprintln(m.len)',
			'm := map[flat.Missing]string{}\nprintln(m.len)',
			'm := map[FlatGen]string{}\nprintln(m.len)',
			'mut m := map[flat.TextId]bool{}\nm[-1] = true',
		] {
			os.write_file(input, header + '\nfn main() {\n${invalid}\n}')!
			build(dir, program + '.o') or { continue }
			assert false, 'unexpectedly compiled ${invalid}'
		}
	}
}

fn test_metal_stored_map_references() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_map_ref_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		gen := os.join_path(@VMODROOT, 'vlib', 'v', 'gen', 'c')
		fields := os.read_lines(os.join_path(gen, 'cleanc.v'))!.filter(it.trim_space().starts_with('used_fns ') && it.contains('&map[string]bool'))
		assert fields.len == 1
		method := source_block(os.read_file(os.join_path(gen, 'fn.v'))!, 'fn (g &FlatGen) used_fn_contains(name string) bool {')!
		header := 'module main\nstruct FlatGen {\nmut:\n' + fields[0] + '\n}\n' + method
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'lookup')
		os.write_file(input, header + "
fn size(m &map[string]bool) int { return m.len }
fn main() {
	mut g := FlatGen{}
	println(isnil(g.used_fns))
	println(g.used_fn_contains('v'))
	mut names := map[string]bool{}
	names['v'] = true
	g.used_fns = &names
	println(isnil(g.used_fns))
	println(g.used_fn_contains('v'))
	println(g.used_fn_contains('missing'))
	println('v' in g.used_fns)
	println(size(g.used_fns))
	for k, _ in g.used_fns {
		println(k)
	}
	g.used_fns = unsafe { nil }
	println(isnil(g.used_fns))
}")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'true\nfalse\nfalse\ntrue\nfalse\ntrue\n1\nv\ntrue'
		for invalid in ["println(g.used_fns['v'])", 'm := map[int]bool{}\ng.used_fns = &m',
			'println(isnil(42))'] {
			os.write_file(input, header + '\nfn main() { mut g := FlatGen{}\n${invalid}\n}')!
			build(input, program + '.o') or { continue }
			assert false, 'unexpectedly compiled ${invalid}'
		}
		transform := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'transform', 'transform.v'))!
		maps := transform.split_into_lines().filter(it.trim_space().all_before(' ') in [
			'used_fns',
			'used_fns_parent',
			'used_fns_root',
		] && it.contains('map[string]bool'))
		assert maps.len == 3
		lookup := source_block(transform, 'fn (t &Transformer) used_fn_maps()')!
		os.write_file(input, 'module main\nstruct Transformer {\nmut:\n' + maps.join('\n') + '\n}\n' + lookup + "
fn main() {
	mut t := Transformer{}
	t.used_fns['local'] = true
	println(t.used_fn_maps().len)
	mut parent := map[string]bool{}
	parent['parent'] = true
	mut root := map[string]bool{}
	root['root'] = true
	t.used_fns_parent = &parent
	t.used_fns_root = &root
	maps := t.used_fn_maps()
	println(maps.len)
	println('local' in maps[0])
	println('parent' in maps[1])
	println('root' in maps[2])
	parent['next'] = true
	for names in maps {
		println(names.len)
	}
}
")!
		build(input, program)!
		check := os.exec([program])
		assert check.exit_code == 0, check.output
		assert check.output.trim_space().split_into_lines() == ['1', '3', 'true', 'true', 'true',
			'1', '2', '1']
		for invalid in ['maps << &other', 'maps << names', 'maps << &t.used_fns'] {
			os.write_file(input, 'struct TMaps { mut: used_fns map[string]bool }
fn main() {
	mut maps := []&map[string]bool{}
	other := map[int]bool{}
	names := map[string]bool{}
	t := TMaps{}
	${invalid}
}')!
			build(input, program + '.o') or { continue }
			assert false, 'unexpected map reference ${invalid}'
		}
	}
}

fn test_metal_nested_maps_of_struct_references() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_nested_refs_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		src := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'gen', 'fastc', 'decl.v'))!
		header := 'module main\nstruct FastcStructField { name string }\n' +
			source_block(src, 'struct FastcFieldDefaultsResult {')!
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'lookup')
		os.write_file(input, header + "
fn main() {
	mut table := map[string]map[string]&FastcStructField{}
	entry := &FastcStructField{name: 'name'}
	mut items := map[string]&FastcStructField{}
	items['field'] = entry
	table['Type'] = items
	result := FastcFieldDefaultsResult{lookup: table}
	if fields := result.lookup['Type'] {
		if field := fields['field'] { println(field.name) }
	}
	mut ids := map[u64]map[u32]&FastcStructField{}
	mut row := map[u32]&FastcStructField{}
	row[u32(5)] = entry
	ids[u64(4294967297)] = row
	if found := ids[u64(4294967297)] {
		if value := found[u32(5)] { println(value.name) }
	}
	println(u64(1) in ids)
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space().split_into_lines() == ['name', 'name', 'false']
		for invalid in ["row := table['missing']", "table['outer']['inner'] = &FastcStructField{}",
			"table['outer'] = map[string]FastcStructField{}",
			"table['outer'] = map[int]&FastcStructField{}"] {
			os.write_file(input, header + '\nfn main() { mut table := map[string]map[string]&FastcStructField{}\n${invalid}\n}')!
			build(input, program + '.o') or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_nested_map_writes_and_missing_keys() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_nested_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'nested')
		gen := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'gen', 'c', 'cleanc.v'))!
		early := source_block(gen, '@[heap]\nstruct EarlyInterfaceImpls {')!
		padding := []string{len: 64, init: 'pad_${index} int'}.join('\n')
		os.write_file(input, 'module main\n' + early + "
struct Cache {
mut:
	${padding}
	entries map[string]map[u64]string
}
fn lookup(ids map[u32]map[u32]int, outer u32, inner u32) int {
	if row := ids[outer] {
		return row[inner] or { -2 }
	}
	return -1
}
fn trace(label string, count int) int {
	println(label)
	println(count)
	return 1
}
fn main() {
	mut early := EarlyInterfaceImpls{}
	println(early.type_ids[2][9])
	println(early.type_ids.len)
	early.type_ids[2][9] = 0
	early.type_ids[2][10] = 7
	early.type_ids[2][10] = 11
	early.type_ids[3][10] = 13
	println(early.type_ids.len)
	println(early.type_ids[2].len)
	println(lookup(early.type_ids, u32(2), u32(9)))
	println(lookup(early.type_ids, u32(2), u32(10)))
	println(lookup(early.type_ids, u32(3), u32(10)))
	println(lookup(early.type_ids, u32(3), u32(8)))
	println(lookup(early.type_ids, u32(4), u32(10)))
	mut cache := Cache{}
	cache.entries['a'][1] = 'one'
	cache.entries['a'][4294967297] = 'wide'
	println(cache.entries['a'][1])
	println(cache.entries['a'][4294967297])
	mut reverse := map[u64]map[int]int{}
	reverse[4294967297][-1] = 99
	reverse[1][-1] = 42
	println(reverse[4294967297][-1])
	println(reverse[1][-1])
	mut m := map[int]map[int]int{}
	m[trace('outer', m.len)][trace('inner', m.len)] = trace('value', m.len)
	println(m[1][1])
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '0\n0\n2\n2\n0\n11\n13\n-2\n-1\none\nwide\n99\n42\nouter\n0\ninner\n1\nvalue\n1\n1'
		for invalid in [
			"m[1]['wrong'] = 2",
			'm[1][u64(1)] = 2',
			'm[1] = map[string]int{}',
			'm[1][1] = true',
			'm[1][1][1] = 2',
		] {
			os.write_file(input, 'fn main() { mut m := map[int]map[u32]int{}\n${invalid}\n}')!
			build(input, program + '.o') or { continue }
			assert false, 'accepted ${invalid}'
		}
	}
}

fn test_metal_nested_maps_and_integral_keys() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_keys_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		os.write_file(os.join_path(dir, 'main.v'), "module main
struct Memo {
	count int = 5
	enabled bool = true
}
struct State {
	memo &Memo = &Memo{}
mut:
	names map[u32]map[string]bool
}
fn build_objects() map[int]Memo {
	mut objects := map[int]Memo{}
	objects[-1] = Memo{count: 9}
	objects[4294967295] = Memo{count: 11}
	return objects
}
fn main() {
	mut a := State{}
	b := State{}
	println(a.memo.count)
	println(a.memo == b.memo)
	other := &Memo{enabled: false}
	println(a.memo != other)
	println(unsafe { voidptr(a.memo) == voidptr(b.memo) })
	mut names := map[string]bool{}
	names['build'] = true
	a.names[42] = names
	println(a.names[42]['build'])
	println(a.names[13]['build'])
	println(a.names.len)
	println(b.names.len)
	mut cache := build_objects()
	println(cache[-1].count)
	println(cache[4294967295].count)
	cache.delete(-1)
	println(-1 in cache)
	println(cache[-1].count)
	mut by_id := map[u64]string{}
	by_id[1] = 'first'
	by_id[4294967297] = 'second'
	by_id[1] = 'updated'
	println(by_id[1])
	println(by_id[4294967297])
	println(by_id.len)
}
")!
		program := os.join_path(dir, 'keys')
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '5\ntrue\ntrue\nfalse\ntrue\nfalse\n1\n0\n9\n11\nfalse\n5\nupdated\nsecond\n2'
	}
}

fn test_metal_linker_page_range() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_page_range_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.c.v')
		program := os.join_path(dir, 'pages')
		arm64 := os.join_path(@VMODROOT, 'vlib', 'v', 'gen', 'arm64')
		src := os.read_file(os.join_path(arm64, 'linker_darwin.c.v'))!
		bindings := src.split_into_lines().filter(it.starts_with('#include ') || it.starts_with('fn C.CC_SHA256('))
		assert bindings.len == 2
		hash := source_block(src, 'fn sha256_hash_native_range(')!
		// Leave the first digest untouched and hash the final partial page ("abc").
		os.write_file(input, 'module main\n' + bindings.join('\n') + '\n' + hash + "
const cs_page_size_arm64 = 16384
const cs_hash_size = 32
fn main() {
	data := '${'x'.repeat(16384)}abc'
	mut words := [8]u64{}
	unsafe {
		println(sha256_hash_native_range(data.str, voidptr(&words[0]), 1, 2, cs_page_size_arm64 + 3))
	}
	for word in words { println(word) }
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space().split_into_lines() == ['true', '0', '0', '0', '0',
			'16919744041952114874', '2531777658719584577', '11275350552829035440',
			'12471875784098648244']
	}
}

fn test_metal_linker_and_toolcache_c_declarations() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_linker_decls_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.c.v')
		program := os.join_path(dir, 'files')
		cache := os.read_lines(os.join_path(@VMODROOT, 'cmd', 'v', 'toolcache_nix.c.v'))!
		linker := os.read_lines(os.join_path(@VMODROOT, 'vlib', 'v', 'gen', 'arm64', 'linker.v'))!
		modern := cache.filter(it.starts_with('fn C.open(') || it.starts_with('fn C.close('))
		legacy := linker.filter(it.starts_with('fn C.open(') || it.starts_with('fn C.close('))
		assert modern.len == 2 && legacy.len == 2
		for declarations in [modern.join('\n') + '\n' + legacy.join('\n'),
			legacy.join('\n') + '\n' + modern.join('\n')] {
			os.write_file(input, 'module main\n' + declarations + "
fn main() {
	fd := C.open(c'.', i32(0))
	println(fd >= 0)
	println(C.close(fd))
	println(C.close(-1))
}
")!
			build(input, program)!
			run := os.exec([program])
			assert run.exit_code == 0, run.output
			assert run.output.trim_space() == 'true\n0\n-1'
		}
	}
}

fn test_metal_simd_intrinsic_table() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_intrinsics_${os.getpid()}')
		os.mkdir_all(os.join_path(dir, 'ops'))!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'intrinsics')
		gen := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'gen', 'arm64', 'gen.v'))!
		decl := source_block(gen, 'enum SimdIntrinsicOp {')!
		table := source_block(gen, 'const simd_intrinsics = {')!
		lookup := source_block(gen, 'fn simd_intrinsic_op(')!
		os.write_file(input, 'module main\n' + decl + table + lookup + "
fn main() {
	println(simd_intrinsics.len)
	println(simd_intrinsics['simd.add_native'] == .vadd)
	println(simd_intrinsics['simd.F32x4.div'] == .vdiv)
	println(simd_intrinsic_op('simd.sqrt_native') or { SimdIntrinsicOp.vadd } == .vsqrt)
	println(simd_intrinsic_op('simd__F32x4__mul') or { SimdIntrinsicOp.vadd } == .vmul)
	println(simd_intrinsic_op('simd__other') or { SimdIntrinsicOp.vdiv } == .vdiv)
	println('aaaaa'.replace('aa', 'b'))
	println('xabababa'.replace('ab', '-'))
	println(''.replace('ab', 'c').len)
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '14\ntrue\ntrue\ntrue\ntrue\ntrue\nbba\nx---a\n0'

		os.write_file(os.join_path(dir, 'ops', 'ops.v'), 'module ops\npub ' + decl)!
		header := 'module main\nimport ops\n' + decl
		os.write_file(input, header + "const names = {'a': ops.SimdIntrinsicOp.vadd, 'b': ops.SimdIntrinsicOp.vsub}
fn main() { println(names['b'] == ops.SimdIntrinsicOp.vsub) }")!
		build(dir, program)!
		imported := os.exec([program])
		assert imported.exit_code == 0, imported.output
		assert imported.output.trim_space() == 'true'
		for invalid in ['SimdIntrinsicOp.vsub', 'ops.SimdIntrinsicOp.missing', '1'] {
			os.write_file(input, header + "const names = {'a': ops.SimdIntrinsicOp.vadd, 'b': ${invalid}}\nfn main() {}")!
			build(dir, program + '.o') or { continue }
			assert false, 'unexpectedly compiled enum map value ${invalid}'
		}
	}
}

fn test_metal_constant_tables() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_tables_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		parse := os.read_file(os.join_path(@VMODROOT, 'vlib', 'time', 'parse.c.v'))!
		buffers := parse.split_into_lines().filter(it.contains('_format_buffer = ['))
		assert buffers.len == 2
		os.write_file(os.join_path(dir, 'main.v'), buffers.join('\n') + "
const flags = {'a': true, 'b': false}
const offsets = [-7, 0, 0xffffffff,]
struct Item { size int = -2 * 3 }
@[direct_array_access; ignore_overflow]
fn main() {
	println(flags['a'])
	println(flags['b'])
	println(offsets[0])
	println(offsets[2])
	println(date_format_buffer.len)
	println(date_format_buffer[4])
	println(time_format_buffer[2])
	mut items := map[string]Item{}
	println(items['missing'].size)
	println(items.len)
	mut counts := map[string]u32{}
	counts['a'] = 42
	println(counts['a'])
}
")!
		program := os.join_path(dir, 'tables')
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'true\nfalse\n-7\n4294967295\n10\n45\n58\n-6\n0\n42'
	}
}

fn test_metal_darwin_sleep_and_timespec() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_clock_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		src := os.read_file(os.join_path(@VMODROOT, 'vlib', 'os', 'sleeping.c.v'))!
		clock := os.read_file(os.join_path(@VMODROOT, 'vlib', 'time', 'time.c.v'))!
		binding := clock.split_into_lines().filter(it.starts_with('type C.time_t =')
			|| it.starts_with('fn C.time('))
		assert binding.len == 2
		os.write_file(os.join_path(dir, 'main.c.v'), src.replace_once('module os', 'module main') +
			'\n' + binding.join('\n') + '\n' + source_block(clock, 'pub fn unix_now(')! + '
fn main() {
	println(unix_now() > 0)
	sleep_ms(i64(1))
	mut req := C.timespec{}
	rem := C.timespec{4_294_967_298, 123_456}
	req = rem
	println(req.tv_sec)
	println(req.tv_nsec)
	req = C.timespec{req.tv_nsec, req.tv_sec}
	println(req.tv_nsec)
	println(rem.tv_sec)
	invalid := C.timespec{0, 1_000_000_000}
	println(C.nanosleep(&invalid, &rem))
	println(C.errno == C.EINVAL)
	println(C.EINTR)
}
')!
		program := os.join_path(dir, 'clock')
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'true\n4294967298\n123456\n4294967298\n4294967298\n-1\ntrue\n4'
	}
}

fn test_metal_darwin_calendar_records() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_calendar_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		lib := os.join_path(@VMODROOT, 'vlib', 'time')
		nix := os.read_file(os.join_path(lib, 'time_nix.c.v'))!
		clock := os.read_file(os.join_path(lib, 'time.c.v'))!
		os.write_file(os.join_path(dir, 'main.c.v'), 'module main
#include <time.h>
type C.time_t = i64
fn C.gmtime_r(t &C.time_t, res &C.tm) &C.tm
fn C.timegm(&C.tm) C.time_t
fn C.gettimeofday(tv &C.timeval, tz &C.timezone) i32
' + source_block(nix, 'pub struct C.tm')! +
			source_block(clock.replace('\n\t', '\n'), 'pub struct C.timeval')! +
			source_block(nix, 'fn make_unix_time(')! + source_block(nix, 'fn c_local_epoch_offset(')! + '
fn read_year(t &C.tm) i32 {
	return t.tm_year
}

fn main() {
	sec := i64(0)
	t := C.tm{}
	C.gmtime_r(voidptr(&sec), &t)
	println(read_year(&t))
	mut copied := t
	copied.tm_mday = 32
	// timegm normalizes the private argument to February 1.
	println(make_unix_time(copied))
	println(copied.tm_mday)
	println(t.tm_mday)
	neg := C.tm{tm_sec: -1, tm_min: -2, tm_gmtoff: -4_294_967_297}
	println(neg.tm_sec)
	println(neg.tm_min)
	println(neg.tm_hour)
	println(c_local_epoch_offset(sec, neg))
	ts := C.timeval{tv_sec: 4_294_967_298, tv_usec: -42}
	println(ts.tv_sec)
	println(ts.tv_usec)
	now := C.timeval{}
	C.gettimeofday(&now, 0)
	println(now.tv_sec > 0)
}
')!
		program := os.join_path(dir, 'calendar')
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '70\n2678400\n32\n1\n-1\n-2\n0\n-4294967297\n4294967298\n-42\ntrue'
	}
}

fn test_metal_maps_of_record_reference_arrays() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_map_refs_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'closures')
		root := os.join_path(@VMODROOT, 'vlib', 'v', 'transform')
		mono := os.read_file(os.join_path(root, 'monomorphize.v'))!
		src := os.read_file(os.join_path(root, 'transform.v'))!
		field := src.split_into_lines().filter(it.trim_space().starts_with('specialization_main_type_closures '))
		assert field.len == 1
		os.write_file(input, 'module main\n' + source_block(mono, 'struct SpecializationMainTypeClosure {')! +
			'struct Transformer {\nmut:\n' + field[0] + "
}
fn main() {
	mut t := Transformer{}
	key := u64(4294967297)
	mut entries := t.specialization_main_type_closures[key] or { []&SpecializationMainTypeClosure{} }
	args := [u32(7), u32(11)]
	mut flags := map[u32]bool{}
	flags[u32(11)] = true
	entries << &SpecializationMainTypeClosure{args: args.clone(), types_in_scope: flags.clone()}
	t.specialization_main_type_closures[key] = entries
	cached := t.specialization_main_type_closures[key] or { []&SpecializationMainTypeClosure{} }
	println(cached.len)
	for entry in cached {
		println(entry.args[1])
		println(entry.types_in_scope[u32(11)])
	}
	missing := t.specialization_main_type_closures[u64(1)] or { []&SpecializationMainTypeClosure{} }
	println(missing.len)
	mut by_name := map[string][]&SpecializationMainTypeClosure{}
	by_name['found'] = cached
	if arr := by_name['found'] { println(arr[0].args[0]) }
	mut by_index := map[int][]&SpecializationMainTypeClosure{}
	by_index[3] = cached
	if items := by_index[3] { println(items.len) }
	mut by_id := map[u32][]&SpecializationMainTypeClosure{}
	by_id[u32(4)] = cached
	if list := by_id[u32(4)] { println(list.len) }
}
")!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space().split_into_lines() == ['1', '11', 'true', '0', '7', '1',
			'1']
		for bad in ["a := m['missing']", "m['a'] = []&Other{}", "m['a'] = []Item{}"] {
			os.write_file(input, 'struct Item {} struct Other {} fn main() { mut m := map[string][]&Item{} ' + bad + ' }')!
			build(input, program + '.o') or { continue }
			assert false, 'unexpected map access ${bad}'
		}
	}
}

fn test_metal_optional_u32_parameters() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_optional_u32_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'options')
		// Keep the transformer's real signature and isolate its two optional arguments.
		src := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'transform', 'expr.v'))!
		method := source_block(src, 'fn (mut t Transformer) transform_pointer_value_struct_eq(')!
		os.write_file(input, 'module main
struct Node {}
type NodeId = int
struct Transformer {}
struct Pair {
	left ?u32
	right ?u32
}

' + method.all_before('{') + '{
	if lhs_pointer == none && rhs_pointer == none { return none }
	if lhs_pointer != none { return lhs_id }
	return rhs_id
}

fn read(value ?u32) u32 {
	if n := value { return n }
	return u32(7)
}

fn main() {
	mut t := Transformer{}
	pair := Pair{left: 0, right: u32(4294967295)}
	println(read(pair.left))
	println(read(pair.right))
	println(read(none))
	println(read(0))
	mut x := ?u32(4294967295)
	println(x or { u32(12) })
	println(x != none)
	x = none
	println(x == none)
	println(x or { u32(12) })
	x = u32(0)
	println(read(x))
	left := t.transform_pointer_value_struct_eq(Node{}, NodeId(1), NodeId(2), x, none) or { NodeId(0) }
	println(int(left))
	right := t.transform_pointer_value_struct_eq(Node{}, NodeId(1), NodeId(2), none, pair.right) or { NodeId(0) }
	println(int(right))
}
')!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space().split_into_lines() == ['0', '4294967295', '7', '0', '4294967295',
			'true', 'true', '12', '0', '1', '2']
		for value in ['4294967296', '-1', 'true', 'u64(1)', 'i32(1)'] {
			os.write_file(input, 'fn main() { x := ?u32(${value}) }')!
			build(input, program + '.o') or { continue }
			assert false, 'unexpected ?u32 payload ${value}'
		}
	}
}

fn test_metal_darwin_process_usage() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_rusage_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.c.v')
		program := os.join_path(dir, 'usage')
		bench := os.join_path(@VMODROOT, 'vlib', 'v', 'bench')
		memory := os.read_file(os.join_path(bench, 'limit_memory_darwin.c.v'))!
		count := os.read_file(os.join_path(bench, 'instructions_darwin.c.v'))!
		types := os.read_file(os.join_path(bench, 'bench.v'))!
		// Exercise the real helpers with only getpid and the RSS fallback supplied locally.
		header := 'module main\nfn C.getpid() i32\n' +
			memory.all_after('import os').all_before('fn current_limit_memory')
		source := header + source_block(types, 'struct LimitMemory {')! +
			source_block(memory, 'fn current_limit_memory(')! + count.all_after('import os')
		os.write_file(input, source.replace('os.getpid()', 'int(C.getpid())') + '
fn current_rss_kb() i64 { return i64(0) }
fn main() {
	m := current_limit_memory()
	println(m.metric)
	println(m.kb > 0)
	n := current_instruction_count() or { u64(0) }
	println(n > 0)
	mut usage := V3RusageInfo{}
	old := usage
	println(C.proc_pid_rusage(int(C.getpid()), rusage_info_v4, &usage))
	println(usage.ri_uuid.len)
	println(usage.ri_phys_footprint > 0)
	println(usage.ri_instructions > 0)
	println(usage.ri_cycles > 0)
	println(old.ri_phys_footprint == 0)
	saved := usage
	println(C.proc_pid_rusage(int(C.getpid()), 0, &usage))
	println(usage.ri_uuid[0] == saved.ri_uuid[0])
	println(usage.ri_uuid[15] == saved.ri_uuid[15])
	println(usage.ri_instructions == saved.ri_instructions)
	println(usage.ri_user_time >= saved.ri_user_time)
	prev := usage.ri_phys_footprint
	println(C.proc_pid_rusage(-1, 0, &usage))
	println(usage.ri_phys_footprint == prev)
}
')!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space().split_into_lines() == ['physical footprint', 'true', 'true',
			'0', '16', 'true', 'true', 'true', 'true', '0', 'true', 'true', 'true', 'true', '-1',
			'true']
		for bad in [
			'fn main() { u := V3RusageInfo{} C.proc_pid_rusage(1, 0, &u) }',
			'fn main() { mut u := V3RusageInfo{} C.proc_pid_rusage(1, 5, &u) }',
			'fn main() { mut u := V3RusageInfo{} f := 0 C.proc_pid_rusage(1, f, &u) }',
			'fn main() { mut u := V3RusageInfo{} C.proc_pid_rusage(1, 0 + 4, &u) }',
			'fn main() { mut u := V3RusageInfo{} C.proc_pid_rusage(1, 0, u) }',
			'fn main() { mut u := 0 C.proc_pid_rusage(1, 0, &u) }',
			'fn main() { mut u := V3RusageInfo{} C.proc_pid_rusage(1, 0, &u, 1) }',
			'fn main() { C.proc_pid_rusage(1, 0, unsafe { nil }) }',
			"fn main() { mut u := V3RusageInfo{} C.proc_pid_rusage('pid', 0, &u) }",
			'fn C.other(int, int, &V3RusageInfo) int fn main() {}',
		] {
			os.write_file(input, header + bad)!
			build(input, program + '.o') or { continue }
			assert false, 'unexpected success for ${bad}'
		}
		for from, to in {
			'[16]u8':                    '[15]u8'
			'ri_phys_footprint     u64': 'ri_phys_footprint     u32'
			'pid int':                   'pid u64'
			'flavor int':                'flavor bool'
			'Info) int':                 'Info) u64'
		} {
			assert header.contains(from)
			os.write_file(input, header.replace_once(from, to) + 'fn main() {}')!
			build(input, program + '.o') or { continue }
			assert false, 'accepted incompatible declaration with ${to}'
		}
	}
}

fn test_metal_repeated_noreturn_declarations() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_noreturn_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		input := os.join_path(dir, 'main.c.v')
		program := os.join_path(dir, 'exit')
		diag := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'diagserver', 'diagserver_nix.c.v'))!
		includes := source_block(diag, r'$if !v3_headerless_bootstrap ?')!
		plain := 'fn C._Exit(code int)\n'
		marked := '@[noreturn]\nfn C._Exit(status i32)\n'
		for decl in [plain + marked, marked + plain] {
			os.write_file(input, 'module main\n' + includes + decl + 'fn main() { C._Exit(42) }')!
			build(input, program)!
			run := os.exec([program])
			assert run.exit_code == 42, run.output
		}
		for bad in ['@[noreturn] fn C._Exit(u64)', '@[unsafe] fn C._Exit(int)'] {
			os.write_file(input, plain + bad + '\nfn main() {}')!
			build(input, program + '.o') or { continue }
			assert false, 'unexpected success for ${bad}'
		}
	}
}

fn test_metal_darwin_termios() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_termios_${os.getpid()}')
		os.mkdir_all(os.join_path(dir, 'termios'))!
		defer { os.rmdir_all(dir) or {} }
		name := 'termios_darwin.c.v'
		binding := os.join_path(dir, 'termios', name)
		src := os.read_file(os.join_path(@VMODROOT, 'vlib', 'term', 'termios', name))!
		os.write_file(binding, src)!
		// Use a private pseudo-terminal. Never change the test runner's terminal.
		input := os.join_path(dir, 'main.c.v')
		os.write_file(input, 'module main
import termios

fn C.openpty(master &i32, slave &i32, name voidptr, attr voidptr, size voidptr) i32

fn main() {
	mut master := i32(-1)
	mut slave := i32(-1)
	unsafe {
		if C.openpty(&master, &slave, nil, nil, nil) != 0 { return }
	}
	mut state := termios.Termios{}
	println(termios.tcgetattr(int(slave), mut state))
	old := state
	println(state.c_cc.len)
	println(int(state.c_lflag & termios.flag(8)))
	state.disable_echo()
	println(int(old.c_lflag & termios.flag(8)))
	println(int(state.c_lflag & termios.flag(8)))
	mut chars := [20]u8{}
	chars[0] = u8(7)
	chars[19] = u8(253)
	state.c_cc = chars
	println(termios.set_state(int(slave), state))
	mut readback := termios.Termios{}
	println(termios.tcgetattr(int(slave), mut readback))
	println(readback.c_lflag == state.c_lflag)
	println(readback.c_cc[0])
	println(readback.c_cc[19])
	println(int(readback.c_ispeed) > 0)
	println(readback.c_ispeed == state.c_ispeed)
	println(readback.c_ospeed == state.c_ospeed)
	println(termios.tcgetattr(-1, mut readback))
	println(readback.c_lflag == state.c_lflag)
}')!
		program := os.join_path(dir, 'terminal')
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '0\n20\n8\n8\n0\n0\n0\ntrue\n7\n253\ntrue\ntrue\ntrue\n-1\ntrue'

		// A same-named V record with a different layout cannot be borrowed.
		os.write_file(input, 'module main
import termios
fn main() {
	mut state := termios.Termios{}
	println(termios.tcgetattr(-1, mut state))
}')!
		os.write_file(binding, src.replace_once('const cclen = 20', 'const cclen = 19'))!
		mut rejected := false
		build(dir, program + '.o') or { rejected = true }
		assert rejected
	}
}

fn test_metal_darwin_timebase_and_deadline() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_deadline_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		lib := os.join_path(@VMODROOT, 'vlib', 'time')
		nix := os.read_file(os.join_path(lib, 'time_nix.c.v'))!
		darwin := os.read_file(os.join_path(lib, 'time_darwin.c.v'))!
		start := darwin.index('const start_time') or { return error('missing start_time') }
		end := darwin.index('struct InternalTimeBase') or { return error('missing timebase') }
		os.write_file(os.join_path(dir, 'timerfd.c.v'), os.read_file(os.join_path(lib,
			'timerfd.c.v'))!.replace_once('module time', 'module main'))!
		os.write_file(os.join_path(dir, 'main.c.v'), 'module main
type Duration = i64
const second = Duration(1_000_000_000)
fn C.clock_gettime(i32, &C.timespec) i32
' + darwin[start..end] +
			source_block(darwin.replace('\n\t', '\n'), 'fn init_time_base(')! +
			source_block(darwin, 'fn sys_mono_now_darwin(')! + source_block(nix, 'pub struct C.timespec')! +
			source_block(nix, 'pub fn (d Duration) timespec(')! + '
fn adjust() C.timespec {
	mut ts := C.timespec{7, 500}
	ts.tv_sec += 4
	ts.tv_nsec -= 200
	ts.tv_sec++
	return ts
}

fn main() {
	first := sys_mono_now_darwin()
	println(sys_mono_now_darwin() >= first)
	println(time_base.denom > 0)
	println(time_base.numer > 0)
	mut value := adjust()
	mut saved := C.timespec{}
	saved = value
	value.tv_sec++
	println(value.tv_sec)
	println(saved.tv_sec)
	println(saved.tv_nsec)
	println(Duration(5).timespec().tv_sec > 0)
}
')!
		program := os.join_path(dir, 'deadline')
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'true\ntrue\ntrue\n13\n12\n300\ntrue'
	}
}

fn test_metal_darwin_signal_handlers() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_signal_${os.getpid()}')
		lib := os.join_path(dir, 'os')
		os.mkdir_all(lib)!
		defer { os.rmdir_all(dir) or {} }
		osdir := os.join_path(@VMODROOT, 'vlib', 'os')
		for file in ['signal.v', 'signal.c.v', 'signal_darwin.c.v'] {
			os.cp(os.join_path(osdir, file), os.join_path(lib, file))!
		}
		src := os.read_file(os.join_path(osdir, 'os.c.v'))!
		os.write_file(os.join_path(lib, 'msg.c.v'), 'module os\nfn C.strerror(i32) &char\n' +
			source_block(src, 'pub fn posix_get_error_msg(')! + '
pub fn block() { signal_ignore_internal(.usr1) }
')!
		// Only the generated child changes its signal disposition and mask.
		os.write_file(os.join_path(dir, 'main.c.v'), "module main
import os
fn C.raise(i32) i32
fn C.write(i32, &char, u64) i64
fn report(sig os.Signal) {
	if sig == os.Signal.usr1 { C.write(1, c'handled!', u64(8)) }
}
fn main() ! {
	original := os.signal_opt(.usr1, report)!
	prev := os.signal_opt(.usr1, original)!
	println(prev == report)
	os.signal_opt(.usr1, prev)!
	println(C.raise(int(os.Signal.usr1)))
	os.signal_ignore(.usr1)
	println(C.raise(int(os.Signal.usr1)))
	if h := os.signal_opt(.kill, report) { println('unexpected') } else {
		println(err.code())
		println(err.msg().len > 0)
	}
	println(os.is_main_thread())
	C.errno = 42
	println(C.errno)
	os.block()
	os.signal_opt(.usr1, report)!
	println(C.raise(int(os.Signal.usr1)))
}
")!
		program := os.join_path(dir, 'program')
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'handled!true\n0\n0\n22\ntrue\ntrue\n42\n0'
		// Reject incompatible V callback signatures and altered macro bodies.
		decl := os.read_file(os.join_path(lib, 'signal.v'))!
		os.write_file(os.join_path(lib, 'signal.v'), decl.replace('fn (Signal)', 'fn (string)'))!
		mut bad := load_sources(dir)!
		if _ := compile(mut bad) {
			assert false, 'invalid native callback accepted'
		} else {
			assert err.msg().contains('unsupported signature'), err.msg()
		}
		os.write_file(os.join_path(lib, 'signal.v'), decl)!
		binding := os.join_path(lib, 'signal.c.v')
		os.write_file(binding, os.read_file(binding)!.replace('signal((sig)', 'other((sig)'))!
		mut changed := load_sources(dir)!
		if _ := compile(mut changed) {
			assert false, 'altered signal directive accepted'
		} else {
			assert err.msg().contains('invalid module or function declaration'), err.msg()
		}
	}
}

fn test_metal_hosted_getenv() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_env_${os.getpid()}')
		lib := os.join_path(dir, 'os')
		os.mkdir_all(lib)!
		defer { os.rmdir_all(dir) or {} }
		src := os.read_file(os.join_path(@VMODROOT, 'vlib', 'os', 'environment.c.v'))!
		decl := src.split_into_lines().filter(it.starts_with('fn C.getenv('))
		assert decl.len == 1
		os.write_file(os.join_path(lib, 'environment.c.v'), 'module os\n' + decl[0] + '\n' +
			source_block(src, 'pub fn getenv(')! +
			source_block(src, '@[manualfree]\npub fn getenv_opt(')!)!
		os.write_file(os.join_path(dir, 'main.v'), "module main
import os
fn main() {
	println(os.getenv('VGPU_TEST_NAME'))
	println(os.getenv('VGPU_TEST_MISSING').len)
	println(os.getenv_opt('VGPU_TEST_MISSING') or { 'absent' })
	println(os.getenv_opt('VGPU_TEST_EMPTY') or { 'absent' }.len)
}")!
		program := os.join_path(dir, 'program')
		build(dir, program)!
		result := os.exec(['/usr/bin/env', '-i', 'VGPU_TEST_NAME=v GPU', 'VGPU_TEST_EMPTY=', program])
		assert result.exit_code == 0, result.output
		assert result.output.trim_space() == 'v GPU\n0\nabsent\n0'
	}
}

fn test_metal_embedded_file_permissions() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_inode_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		src := os.read_file(os.join_path(@VMODROOT, 'vlib', 'os', 'inode.c.v'))!
		first := src.index('pub struct FileMode {') or { return error('missing FileMode') }
		last := src.index('pub fn inode(') or { return error('missing inode') }
		os.write_file(os.join_path(dir, 'main.v'), 'module main\n' + src[first..last] + '
fn main() {
	all := FilePermission{read:true,write:true,execute:true}
	info := FileInfo{typ:.regular,owner:all,group:FilePermission{read:true,execute:true},size:u64(23)}
	println(info.owner.bitmask())
	println(info.FileMode.bitmask())
	println(info.typ == FileType.regular)
	println(info.size)
	item := FileInfo{FileMode:info.FileMode}
	println(item.group.bitmask())
	println(u64(1) << 40)
}
')!
		program := os.join_path(dir, 'program')
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '7\n488\ntrue\n23\n5\n1099511627776'
	}
}

fn test_metal_native_array_buffers() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_buffer_${os.getpid()}')
		lib := os.join_path(dir, 'os')
		os.mkdir_all(lib)!
		defer { os.rmdir_all(dir) or {} }
		// The same len * element_size contract is used by os.write_file_array.
		os.write_file(os.join_path(lib, 'send.c.v'), 'module os
fn C.write(i32, voidptr, u64) i64
fn send(fd int, buffer array) i64 {
	unsafe { return C.write(fd, buffer.data, uint(buffer.len * buffer.element_size)) }
}
pub fn relay(buffer array) {
	send(1, buffer)
}
')!
		input := os.join_path(dir, 'main.v')
		os.write_file(input, 'module main
import os
fn main() {
	os.relay([]u8{})
	os.relay([u8(65), 66])
	os.relay([u16(0x4443), u16(0x4645)])
	os.relay([i32(0x4a494847)])
	os.relay([0x5251504f4e4d4c4b])
	os.relay([u64(0x5a59585756555453)])
}
')!
		program := os.join_path(dir, 'buffer')
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output == 'ABCDEFGHIJKLMNOPQRSTUVWXYZ'
		os.write_file(input, "module main\nimport os\nfn main() { os.relay(['bad']) }")!
		build(dir, program) or {
			assert err.msg().contains('invalid call arguments'), err.msg()
			return
		}
		assert false, 'string arrays do not have a packed native layout'
	}
}

fn build_with_os_support(dir string, file string) !string {
	obj := os.join_path(dir, 'main.o')
	build(dir, obj)!
	support := os.join_path(dir, 'support.o')
	native := os.exec(['xcrun', 'clang', '-arch', 'arm64', '-mmacosx-version-min=11.0', '-c',
		os.join_path(@VMODROOT, 'vlib', 'os', file), '-o', support])
	assert native.exit_code == 0, native.output
	program := os.join_path(dir, 'program')
	link_object(obj, program, [support])!
	return program
}

fn test_metal_stacked_v_arguments() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_stack_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		names := []string{len: 32, init: 'n${index + 1} int'}
		args := []string{len: 32, init: (index + 1).str()}
		types := []string{len: 32, init: 'int'}
		os.write_file(os.join_path(dir, 'main.v'), "module main
struct Count { mut: total int }
type Callback = fn (${types.join(', ')}) int
fn combine(${names.join(', ')}) int {
	return n1 * 10000 + n16 * 100 + n32
}
fn invoke(cb Callback) int {
	return 100 + cb(${args.join(', ')})
}
fn update(${names[..19].join(', ')}, mut count Count) !int {
	if count.total != 0 { return error('again') }
	count.total = n1 + n18 + n19
	return count.total
}
fn main() {
	println(invoke(combine))
	mut c := Count{}
	println(4 + (update(${args[..19].join(', ')}, mut c) or { -5 }))
	println(c.total)
	println(4 + (update(${args[..19].join(', ')}, mut c) or { -5 }))
}
")!
		program := os.join_path(dir, 'args')
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '11732\n42\n38\n-1'
	}
}

fn test_metal_sixteen_v_arguments() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_args_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		os.write_file(os.join_path(dir, 'main.v'), "module main
type Sum = fn (int, int, int, int, int, int, int, int, int, int, int, int, int, int, int, int) int
fn sum(a int, b int, c int, d int, e int, f int, g int, h int, i int, j int, k int, l int, m int, n int, o int, p int) int {
	return a+b+c+d+e+f+g+h+i+j+k+l+m+n+o+p
}
fn forward(cb Sum) int {
	return cb(1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16)
}
struct Counter { mut: value int }
fn update(a int, b int, c int, d int, e int, f int, g int, h int, mut i Counter, j int, k int, l int, m int, n int, o int, mut p Counter) !int {
	if a == 0 { return error('zero') }
	i.value = i.value + h
	p.value = p.value + o
	return sum(a,b,c,d,e,f,g,h,i.value,j,k,l,m,n,o,p.value)
}
fn main() {
	println(forward(sum))
	mut x := Counter{value: 9}
	mut y := Counter{value: 16}
	println(update(1,2,3,4,5,6,7,8,mut x,10,11,12,13,14,15,mut y) or { -1 })
	println(x.value)
	println(y.value)
	println(update(0,2,3,4,5,6,7,8,mut x,10,11,12,13,14,15,mut y) or { -1 })
}
")!
		program := os.join_path(dir, 'args')
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '136\n159\n17\n31\n-1'
	}
}

fn test_metal_darwin_stack_arguments() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_spawn_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		lib := os.join_path(@VMODROOT, 'vlib', 'os')
		process := os.read_file(os.join_path(lib, 'process_nix.c.v'))!
		decl := process.split_into_lines().filter(it.starts_with('fn C.v_os_posix_spawn('))
		assert decl.len == 1
		race := os.read_file(os.join_path(lib, 'race.c.v'))!
		os.write_file(os.join_path(dir, 'race.c.v'), race.replace_once('module os', 'module main'))!
		write_bytes := source_block(process, '@[manualfree; no_profile; no_trace]\nfn unix_child_write_bytes(')!
		os.write_file(os.join_path(dir, 'main.c.v'), 'module main\n' + decl[0] + '\n' + write_bytes + "
fn C.write(i32, voidptr, uint) C.ptrdiff_t
fn C.snprintf(voidptr, uint, &char, args ...int) i32
@[if race ?]
fn disabled() { println('disabled') }
fn C.waitpid(i32, &i32, i32) i32
fn C.pipe(&i32) i32
fn C.read(i32, voidptr, u64) i64
fn C.close(i32) i32
fn main() {
	args := ['/usr/bin/printf', 'K']
	mut argv := []&char{}
	for arg in args { argv << unsafe { &char(arg.str) } }
	argv << &char(unsafe { nil })
	mut envp := []&char{}
	envp << &char(unsafe { nil })
	mut fds := [2]i32{}
	println(C.pipe(&fds[0]))
	pid := C.v_os_posix_spawn(c'/usr/bin/printf', argv.data, envp.data, 0, 0, unsafe { nil }, 1, 0, fds[1], 2, &fds[0], 2)
	C.close(fds[1])
	if pid < 0 { println('spawn failed') return }
	words := [1]u64{}
	println(C.read(fds[0], unsafe { voidptr(&words[0]) }, u64(8)))
	println(words[0])
	C.close(fds[0])
	mut status := i32(-1)
	println(C.waitpid(pid, &status, 0) == pid)
	println(status)
	race_file_read()
	race_file_write()
	disabled()
	s := 'unused'
	unsafe { unix_child_write_bytes(s.str, 0) }
	buf := [2]u64{}
	ptr := unsafe { voidptr(&buf[0]) }
	println(C.snprintf(ptr, uint(16), c'%d%d%d%d%d%d%d%d%d%d%d%d%d', 1,2,3,4,5,6,7,8,9,0,1,2,3))
	println(buf[0] == u64(0x3837363534333231))
	println(buf[1] == u64(0x3332313039))
}
")!
		program := build_with_os_support(dir, 'posix_spawn_nix.c')!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '0\n1\n75\ntrue\n0\n13\ntrue\ntrue'
	}
}

fn test_metal_darwin_capture_arguments() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_capture_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		lib := os.join_path(@VMODROOT, 'vlib', 'os')
		for file in ['os_structs_dirent_default.c.v', 'os_structs_stat_darwin.c.v',
			'os_structs_sigaction_default.c.v', 'os_structs_utsname_default.c.v'] {
			src := os.read_file(os.join_path(lib, file))!
			os.write_file(os.join_path(dir, file), src.replace_once('module os', 'module main'))!
		}
		src := os.read_file(os.join_path(lib, 'os_nix.c.v'))!
		decl := src.split_into_lines().filter(it.starts_with('fn C.v_os_exec_capture_start('))
		assert decl.len == 1
		os.write_file(os.join_path(dir, 'main.c.v'), 'module main\n' + decl[0] + "
fn C.read(i32, voidptr, u64) i64
fn C.close(i32) i32
fn C.waitpid(i32, &i32, i32) i32
fn main() {
	args := ['/usr/bin/printf', 'A']
	mut cargs := []&char{}
	for i in 0 .. args.len {
		cargs << unsafe { &char(args[i].str) }
	}
	cargs << &char(unsafe { nil })
	mut pid := i32(0)
	mut read_fd := i32(-1)
	rc := C.v_os_exec_capture_start(cargs.data, &pid, &read_fd)
	println(rc)
	if rc != 0 { return }
	words := [1]u64{}
	println(C.read(read_fd, unsafe { voidptr(&words[0]) }, u64(8)))
	println(words[0])
	C.close(read_fd)
	mut status := i32(-1)
	println(C.waitpid(pid, &status, 0) == pid)
	println(status)
}
")!
		program := build_with_os_support(dir, 'execute_capture_nix.c')!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '0\n1\n65\ntrue\n0'
	}
}

fn test_metal_darwin_mapping_and_system_error() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_map_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		cfns := os.read_file(os.join_path(@VMODROOT, 'vlib', 'builtin', 'cfns.c.v'))!
		map_decls := cfns.split_into_lines().filter(it.starts_with('fn C.mmap(')
			|| it.starts_with('fn C.munmap('))
		assert map_decls.len == 2
		mapping := os.read_file(os.join_path(@VMODROOT, 'vlib', 'os', 'mmap_nix.c.v'))!
		start := mapping.index('#include <sys/mman.h>') or { return error('missing mman') }
		end := mapping.index('fn mmap_map_nix(') or { return error('missing mmap_map_nix') }
		src := os.read_file(os.join_path(@VMODROOT, 'vlib', 'os', 'os.c.v'))!
		first := src.index('fn C.wait4(') or { return error('missing wait4') }
		last := src.index('fn write_file_direct(') or { return error('missing write_file_direct') }
		source := 'module main\n' + src[first..last] + source_block(src, 'pub fn wait4(')! +
			source_block(src, 'pub const error_code_not_set =')! +
			mapping[start..end] + map_decls.join('\n') + '\n' +
			source_block(mapping, 'fn mmap_unmap_nix(')! + source_block(mapping, 'fn mmap_sync_nix(')! + "
fn C.close(i32) i32
fn C.fork() i32
fn C._exit(i32)
fn main() ! {
	println(SystemError{}.code)
	mut status := 4294967297
	println(wait4(2147483647, &status, 1, unsafe { nil }))
	println(status)
	println(wait4(2147483647, unsafe { nil }, 1, unsafe { nil }))
	pid := C.fork()
	if pid == 0 { C._exit(7) }
	println(wait4(pid, &status, 0, unsafe { nil }) == pid)
	println(status)
	fd := C.open(c'.', 0)
	println(C.close(fd))
	println(uint(4294967297))
	addr := C.mmap(unsafe { nil }, uint(16384), C.PROT_READ | C.PROT_WRITE, C.MAP_PRIVATE | C.MAP_ANON, -1, i64(0))
	println(addr != C.MAP_FAILED)
	mmap_sync_nix(addr, u64(16384))!
	mmap_unmap_nix(addr, u64(16384))
	println('unmapped')
}
"
		os.write_file(os.join_path(dir, 'main.c.v'), source)!
		program := os.join_path(dir, 'program')
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '-1\n-1\n4294967297\n-1\ntrue\n1792\n0\n4294967297\ntrue\nunmapped'
	}
}

fn test_metal_darwin_mach_ports() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_ports_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		runtime := os.read_file(os.join_path(@VMODROOT, 'vlib', 'runtime', 'free_memory_impl_darwin.c.v'))!
		start := runtime.index('@[typedef]') or { return error('missing Mach types') }
		end := runtime.index('fn C.v_runtime_free_memory_darwin(') or { return error('missing memory helper') }
		src := 'module main\n' + runtime[start..end] + '
fn main() {
	host := C.mach_host_self()
	task := C.mach_task_self()
	println(host != u32(0))
	println(task != u32(0))
	println(C.mach_port_deallocate(task, host))
}
'
		input := os.join_path(dir, 'main.c.v')
		program := os.join_path(dir, 'ports')
		os.write_file(input, src)!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'true\ntrue\n0'
	}
}

fn test_metal_vectored_output_binding() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_uio_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		output := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'gen', 'c', 'output_nix.c.v'))!
		writev := output.split_into_lines().filter(it.starts_with('fn C.writev('))
		assert writev.len == 1
		// C.iovec stays opaque. Pass the two Darwin slots through a typed pointer.
		src := 'module main
#include <sys/uio.h>
' + source_block(output, 'struct C.iovec {')! + writev[0] + "
struct Span {
	base &char
	len u64
}
fn main() {
	data := 'hello'
	span := &Span{base: unsafe { &char(data.str) }, len: u64(5)}
	ptr := unsafe { &C.iovec(voidptr(span)) }
	println(C.writev(1, ptr, 1))
}
"
		input := os.join_path(dir, 'main.c.v')
		program := os.join_path(dir, 'writev')
		os.write_file(input, src)!
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'hello5'
	}
}

fn test_metal_generic_records() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_records_${os.getpid()}')
		os.mkdir_all(os.join_path(dir, 'sync'))!
		defer { os.rmdir_all(dir) or {} }
		for file in ['concurrent_map.v', 'once_lock.v'] {
			os.cp(os.join_path(@VMODROOT, 'vlib', 'sync', file), os.join_path(dir, 'sync', file))!
		}
		os.write_file(os.join_path(dir, 'sync', 'pairs.v'), 'module sync
pub fn test_count() int { return concurrent_map_shards }
pub struct Pair[K, V] {
pub:
	key K
pub mut:
	value V
}
')!
		os.write_file(os.join_path(dir, 'main.v'), "module main
import sync
struct Box[T] {
	values []T
}
struct Table[K, V] {
mut:
	items map[K]V
}
fn take(p sync.Pair[string, int]) int { return p.value }
fn main() {
	mut a := sync.Pair[string, int]{ key: 'hello', value: 41 }
	b := sync.Pair[int, string]{ key: 5, value: 'ok' }
	a.value = 42
	println(a.key)
	println(take(a))
	println(b.key)
	println(b.value)
	mut t := Table[string, int]{}
	t.items['v'] = 7
	println(t.items['v'])
	box := Box[int]{ values: [3, 5] }
	println(box.values[0])
	println(sync.test_count())
}
")!
		program := os.join_path(dir, 'program')
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'hello\n42\n5\nok\n7\n3\n32'
	}
}

fn test_metal_numeric_sum_constraints() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_numeric_${os.getpid()}')
		os.mkdir_all(os.join_path(dir, 'numbers'))!
		defer { os.rmdir_all(dir) or {} }
		src := os.read_file(os.join_path(@VMODROOT, 'vlib', 'strconv', 'format_thousands.v'))!
		start := src.index(r'$if fastc_backend ?') or { return error('missing Numeric declaration') }
		end := src.index('// is_all_digits') or { return error('missing end of Numeric') }
		os.write_file(os.join_path(dir, 'numbers', 'numbers.v'), 'module numbers\n' +
			src[start..end] + 'pub fn identity[T Numeric](value T) T { return value }\n')!
		os.write_file(os.join_path(dir, 'main.v'), "module main
import numbers

fn forward[T numbers.Numeric](value T) T {
	return numbers.identity[T](value)
}

type Key = int

fn kind(n numbers.Numeric) string {
	return match n {
		isize { 'isize' }
		int { 'int' }
		i8 { 'i8' }
		i16 { 'i16' }
		i32 { 'i32' }
		i64 { 'i64' }
		u8 { 'u8' }
		u16 { 'u16' }
		u32 { 'u32' }
		u64 { 'u64' }
		uint { 'uint' }
		f32 { 'f32' }
		f64 { 'f64' }
	}
}

fn main() {
	a := forward[isize](isize(-4294967297))
	b := forward[uint](uint(4294967297))
	println(a)
	println(b)
	println(kind(a))
	println(kind(int(1)))
	println(kind(i8(1)))
	println(kind(i16(1)))
	println(kind(i32(1)))
	println(kind(i64(1)))
	println(kind(u8(1)))
	println(kind(u16(1)))
	println(kind(u32(1)))
	println(kind(u64(1)))
	println(kind(b))
	println(kind(forward[f32](f32(1.25))))
	println(kind(forward[f64](2.5)))
	println(kind(a + isize(1)))
	println(kind(b + uint(1)))
	x := numbers.Numeric(b)
	y := numbers.Numeric(a)
	println(x is uint)
	println(x is u64)
	println(y is isize)
	println(y is i64)
	println(x as uint)
	println(y as isize)
	a1 := [2]uint{}
	println(kind(a1[0]))
	println(a1.len)
	mut table := map[Key]uint{}
	table[Key(1)] = b
	println(kind(table[Key(1)]))
}
")!
		program := os.join_path(dir, 'program')
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space().split_into_lines() == ['-4294967297', '4294967297', 'isize',
			'int', 'i8', 'i16', 'i32', 'i64', 'u8', 'u16', 'u32', 'u64', 'uint', 'f32', 'f64',
			'isize', 'uint', 'true', 'false', 'true', 'false', '4294967297', '-4294967297', 'uint',
			'2', 'uint']
	}
}

fn test_metal_grouped_integer_constants() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_grouped_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		src := os.read_file(os.join_path(@VMODROOT, 'vlib', 'strconv', 'atof.c.v'))!
		constants := src.split_into_lines().filter(it.starts_with('pub const single_'))
		input := os.join_path(dir, 'main.v')
		os.write_file(input, 'module main\n' + constants.join('\n') + '
fn main() {
	println(single_plus_zero)
	println(single_minus_zero)
	println(single_plus_infinity)
	println(single_minus_infinity)
	println(uint(0xffff_ffff_ffff_ffff))
	println(0o7_55)
}
')!
		program := os.join_path(dir, 'program')
		build(input, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space().split_into_lines() == ['0', '2147483648', '2139095040',
			'4286578688', '18446744073709551615', '493']
	}
}

fn test_metal_explicit_generic_calls() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_generics_${os.getpid()}')
		os.mkdir_all(os.join_path(dir, 'arrays'))!
		defer { os.rmdir_all(dir) or {} }
		os.cp(os.join_path(@VMODROOT, 'vlib', 'arrays', 'bisect.v'),
			os.join_path(dir, 'arrays', 'bisect.v'))!
		files := os.read_file(os.join_path(@VMODROOT, 'vlib', 'os', 'file.c.v'))!
		// File methods only require native I/O helpers when instantiated.
		os.write_file(os.join_path(dir, 'file.v'), 'module main\nstruct File {}\n' +
			source_block(files, 'pub fn (mut f File) read_struct[T](')! +
			source_block(files, 'pub fn (mut f File) read_raw[T](')!)!
		os.write_file(os.join_path(dir, 'main.v'), "module main
import arrays
struct Box {}
struct Other {}
fn (b Box) pick[T](n T) T { return n }
fn (o Other) pick[T](n T) T { return n + n }
fn twice[T](n T) T { return n + n }
fn apply[T](n T) T { return twice[T](n) }
fn width[T]() int { return int(sizeof(T)) }
fn from_int[T](n int) T { return T(n) }
fn new_value[T]() T { return T{} }
fn main() {
	println(arrays.bisect_left[int]([1,3,3,9], 3))
	println(arrays.bisect_right[int]([1,3,3,9], 3))
	println(arrays.bisect_left[string](['a','b','c'], 'b'))
	println(arrays.bisect_left[int]([1,3,3,9], 10))
	b := Box{}
	println(b.pick[string]('ok'))
	println(apply[int](21))
	println(apply[i64](i64(12345678901)))
	println(width[u16]())
	println(width[i64]())
	println(from_int[i16](65535))
	println(new_value[int]())
}
")!
		program := os.join_path(dir, 'program')
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '1\n3\n1\n4\nok\n42\n24691357802\n2\n8\n-1\n0'
	}
}

fn test_metal_generic_map_keys() ! {
	$if macos && arm64 {
		dir := os.join_path(os.temp_dir(), 'vgpu_generic_keys_${os.getpid()}')
		os.mkdir(dir)!
		defer { os.rmdir_all(dir) or {} }
		source := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'ssa', 'ir_text.v'))!
		header := 'module main\n' +
			source_block(source, 'fn sorted_int_keys[T](table map[int]T) []int {')! +
			source_block(source, 'fn str_less(a string, b string) bool {')! +
			source_block(source, 'fn sorted_string_keys[T](table map[string]T) []string {')! + '
fn identity[T](table map[string]T) map[string]T { return table }
'
		input := os.join_path(dir, 'main.v')
		program := os.join_path(dir, 'keys')
		os.write_file(input, header + "
fn main() {
	mut nums := map[int]string{}
	println(sorted_int_keys[string](nums).len)
	nums[8] = 'first'
	nums[2] = 'second'
	nums[8] = 'updated'
	saved := nums.keys()
	sorted := sorted_int_keys[string](nums)
	nums.delete(8)
	println(saved.len)
	println(saved[0])
	println(sorted[0])
	println(sorted[1])
	println(nums.keys()[0])
	mut names := map[string]int{}
	names['foo'] = 42
	names['bar'] = 7
	table := identity[int](names)
	keys := sorted_string_keys[int](table)
	mut copy := keys.clone()
	copy[0] = 'changed'
	println(keys[0])
	println(copy[0])
	println(table[keys[1]])
}
")!
		build(dir, program)!
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '0\n2\n8\n2\n8\n2\nbar\nchanged\n42'
		for invalid in [
			'm := map[int]string{}\nprintln(sorted_int_keys[int](m).len)',
			'm := map[string]int{}\nprintln(sorted_int_keys[int](m).len)',
			'm := map[int]string{}\nprintln(m.keys(1).len)',
			'm := map[int]string{}\nkeys := m.keys()\nkeys[0] = 1',
			"m := map[int]string{}\nmut keys := m.keys()\nkeys[0] = 'wrong'",
		] {
			os.write_file(input, header + '\nfn main() {\n${invalid}\n}')!
			build(dir, program + '.o') or { continue }
			assert false, 'unexpectedly compiled ${invalid}'
		}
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

fn test_vgpu_job_device() {
	$if vgpu_job ? {
		$if macos && arm64 {
			dev := new_vgpu_job_device()!
			info := dev.info()
			assert info.backend == 'metal'
		} $else {
			if _ := new_vgpu_job_device() {
				assert false, 'expected error on non-metal platform'
			} else {
				assert err.msg() == 'vgpu_job requires Metal on arm64 macOS'
			}
		}
	}
}
