module subtle

import os
import time

fn test_constant_time_byte_eq() {
	assert constant_time_byte_eq(0, 0) == 1
	assert constant_time_byte_eq(1, 1) == 1
	assert constant_time_byte_eq(255, 255) == 1
	assert constant_time_byte_eq(255, 1) == 0
	assert constant_time_byte_eq(1, 255) == 0
	assert constant_time_byte_eq(2, 1) == 0
}

fn test_constant_time_eq() {
	assert constant_time_eq(0, 0) == 1
	assert constant_time_eq(255, 255) == 1
	assert constant_time_eq(65536, 65536) == 1
	assert constant_time_eq(-1, -1) == 1
	assert constant_time_eq(-256, -256) == 1
	assert constant_time_eq(0, 1) == 0
	$if x64 || arm64 {
		// Bits above 31 used to be truncated away, so values that differ only
		// there looked equal.
		bit32 := int(1) << 32
		assert constant_time_eq(bit32, 0) == 0
		assert constant_time_eq(bit32, bit32) == 1
	}
}

fn test_constant_time_select() {
	assert constant_time_select(1, 1, 0) == 1
	assert constant_time_select(1, 1, 255) == 1
	assert constant_time_select(1, 1, 255 * 255) == 1
	assert constant_time_select(1, 2, 0) == 2
	assert constant_time_select(1, 2, 255) == 2
	assert constant_time_select(1, 2, 255 * 255) == 2

	assert constant_time_select(0, 1, 0) == 0
	assert constant_time_select(0, 1, 255) == 255
	assert constant_time_select(0, 1, 255 * 255) == 255 * 255
	assert constant_time_select(0, 2, 0) == 0
	assert constant_time_select(0, 2, 255) == 255
	assert constant_time_select(0, 2, 255 * 255) == 255 * 255
}

fn test_constant_time_compare() {
	assert constant_time_compare([u8(1), 2, 3], [u8(1), 2, 3]) == 1
	assert constant_time_compare([u8(1), 2, 3], [u8(1), 2, 9]) == 0
	assert constant_time_compare([u8(1), 2, 3], [u8(1), 2, 3, 4]) == 0
	assert constant_time_compare([u8(1), 2, 3], [u8(1), 2]) == 0
}

fn test_constant_time_copy() {
	y := [u8(3), 4, 5]
	mut x := [u8(0), 0, 0]
	constant_time_copy(0, mut x, y)
	assert x == [u8(0), 0, 0]
	constant_time_copy(1, mut x, y)
	assert x == y
	assert x == [u8(3), 4, 5]
}

fn test_constant_time_less_or_eq() {
	assert constant_time_less_or_eq(1, 1) == 1
	assert constant_time_less_or_eq(1, 2) == 1
	assert constant_time_less_or_eq(1, 3) == 1
	assert constant_time_less_or_eq(255, 255) == 1
	assert constant_time_less_or_eq(255, 256) == 1
	assert constant_time_less_or_eq(255, 257) == 1
	assert constant_time_less_or_eq(1, 0) == 0
	assert constant_time_less_or_eq(2, 1) == 0
	assert constant_time_less_or_eq(3, 2) == 0
	assert constant_time_less_or_eq(255, 3) == 0
	$if x64 || arm64 {
		// In the documented range (0..2^32-1), a difference above 2^31 used to
		// be mistaken for a negative one.
		large := (int(1) << 31) + 2
		assert constant_time_less_or_eq(large, 0) == 0
		assert constant_time_less_or_eq(large, large) == 1
	}
}

fn test_value_barrier_returns_its_argument() {
	for x in [u64(0), 1, 0x80, 0xffff_ffff, 0x0123_4567_89ab_cdef, 0xffff_ffff_ffff_ffff] {
		assert value_barrier(x) == x
	}
}

fn test_constant_time_helpers_with_runtime_values() {
	// n is the number of arguments, read at run time. The selectors 0 and 1 and the contents
	// of x are written here.
	n := os.args.len
	assert constant_time_byte_eq(u8(n), u8(n)) == 1
	assert constant_time_byte_eq(u8(n), u8(n + 1)) == 0
	assert constant_time_eq(n, n) == 1
	assert constant_time_eq(n, -n) == 0
	assert constant_time_select(1, n, -n) == n
	assert constant_time_select(0, n, -n) == -n
	assert constant_time_less_or_eq(n, n + 1) == 1
	assert constant_time_less_or_eq(n + 1, n) == 0
	mut x := []u8{len: 5, init: u8(index)}
	y := []u8{len: 5, init: u8(n + 100)}
	constant_time_copy(0, mut x, y)
	assert x == [u8(0), 1, 2, 3, 4]
	constant_time_copy(1, mut x, y)
	assert x == y
}

fn test_constant_time_copy_refuses_different_lengths() {
	src := os.join_path(@DIR, 'testdata', 'copy_lengths.vv')
	// The program is built in the temporary folder, under a name of this process.
	mut exe := os.join_path(os.vtmp_dir(), 'copy_lengths_${os.getpid()}')
	$if windows {
		exe += '.exe'
	}
	built := run_compiler(['-o', exe, src])
	assert built.exit_code == 0, built.output
	defer {
		if !remove_program(exe) {
			println('left behind: ${exe}')
		}
	}
	same := os.exec([exe, '3', '3'])
	assert same.exit_code == 0, same.output
	assert same.output.contains('copied 3'), same.output
	for lens in [['3', '2'], ['2', '3']] {
		res := os.exec([exe, lens[0], lens[1]])
		assert res.exit_code != 0, '${lens}: ${res.output}'
		assert res.output.contains('subtle: arrays have different lengths'), '${lens}: ${res.output}'
	}
}

// remove_program removes the file `path` and reports whether it is gone. While the removal
// fails and the file is still there, it tries again every 100 ms, 20 times in all.
fn remove_program(path string) bool {
	for _ in 0 .. 20 {
		os.rm(path) or {
			if !os.exists(path) {
				return true
			}
			time.sleep(100 * time.millisecond)
			continue
		}
		return true
	}
	return !os.exists(path)
}

fn test_remove_program() {
	base := os.join_path(os.vtmp_dir(), 'remove_program_${os.getpid()}')
	// A file that is there is removed.
	os.write_file(base, 'x')!
	assert remove_program(base)
	assert !os.exists(base)
	// A file that is not there counts as gone, in under a second.
	mut watch := time.new_stopwatch()
	assert remove_program(base)
	assert watch.elapsed().milliseconds() < 1000
	// A folder that holds a file cannot be removed as a file: the answer is no, after the waits.
	os.mkdir(base)!
	os.write_file(os.join_path(base, 'kept'), 'x')!
	defer {
		os.rmdir_all(base) or {}
	}
	watch = time.new_stopwatch()
	assert !remove_program(base)
	assert watch.elapsed().milliseconds() >= 1500
	assert os.exists(os.join_path(base, 'kept'))
}

// run_compiler starts the compiler under test with `args`, after removing VFLAGS, CFLAGS and
// LDFLAGS from the environment.
fn run_compiler(args []string) os.Result {
	os.unsetenv('VFLAGS')
	os.unsetenv('CFLAGS')
	os.unsetenv('LDFLAGS')
	mut cmd := [@VEXE]
	cmd << args
	return os.exec(cmd)
}

// test_run_compiler_hides_the_callers_flags sets the three variables, runs a program through
// run_compiler, and checks that the program prints all three as empty.
fn test_run_compiler_hides_the_callers_flags() ! {
	src := os.join_path(os.vtmp_dir(), 'run_compiler_flags_${os.getpid()}.v')
	os.write_file(src, "import os\n\nprintln('[' + os.getenv('VFLAGS') + '|' + os.getenv('CFLAGS') + '|' + os.getenv('LDFLAGS') + ']')\n")!
	defer {
		os.rm(src) or {}
	}
	os.setenv('VFLAGS', '-d set_by_the_test', true)
	os.setenv('CFLAGS', '-DSET_BY_THE_TEST', true)
	os.setenv('LDFLAGS', '-L/set_by_the_test', true)
	res := run_compiler(['run', src])
	assert res.exit_code == 0, res.output
	assert res.output.trim_space() == '[||]'
}
