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
			'import os\nfn main() {}':                                     'imports are not supported'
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
