// vtest build: macos && arm64

module arm64

import os
import v.parser
import v.pref
import v.ssa
import v.transform
import v.types
import v.util.vtest.native_fixture

fn run_native_allocation_fixture(name string, source string) {
	path := os.join_path(os.vtmp_dir(), 'arm64_allocation_${name}_${os.getpid()}.v')
	output := path.all_before_last('.')
	defer {
		os.rm(path) or {}
		os.rm(output) or {}
	}
	os.write_file(path, source) or { panic(err) }
	build_native_allocation_fixture(path, output, true)
	result := os.exec([output])
	assert result.exit_code == 0, '${name}: exit ${result.exit_code}: ${result.output}'
	c_output := output + '_c'
	defer { os.rm(c_output) or {} }
	compiled := os.exec([@VEXE, '-b', 'c', '-nocache', '-gc', 'none', '-o', c_output, path])
	assert compiled.exit_code == 0, compiled.output
	c_result := os.exec([c_output])
	assert c_result.exit_code == 0, '${name}: C exit ${c_result.exit_code}: ${c_result.output}'
}

fn test_native_conditional_void_pointer_values_preserve_addresses() {
	$if macos && arm64 {
		run_native_allocation_fixture('conditional_pointers', 'module main
fn C.exit(int)
fn receive(value voidptr) voidptr { return value }
fn choose(flag bool, first voidptr, second voidptr) voidptr {
	value := if flag { first } else { second }
	return receive(value)
}
fn main() {
	mut values := [2]int{}
	values[0] = 7
	values[1] = 11
	// These references borrow the fixed array storage only for this function.
	first := unsafe { voidptr(&values[0]) }
	second := unsafe { voidptr(&values[1]) }
	if choose(true, first, second) != first { C.exit(1) }
	if choose(false, first, second) != second { C.exit(2) }
	if values[0] != 7 || values[1] != 11 { C.exit(3) }
}
')
	}
}

fn test_native_allocation_fixtures() {
	$if macos && arm64 {
		dir := os.join_path(os.vtmp_dir(), 'arm64_allocation_batch_${os.getpid()}')
		os.mkdir_all(dir)!
		defer { os.rmdir_all(dir) or {} }
		path := os.join_path(dir, 'main.v')
		output := os.join_path(dir, 'program')
		os.cp(os.join_path(@VMODROOT, 'vlib', 'v', 'gen', 'testdata', 'native_allocation.vv'), path)!
		build_native_allocation_fixture(path, output, false)
		for name in ['aligned', 'array', 'pointers'] {
			result := os.exec([output, name])
			assert result.exit_code == 0, 'fixture ${name}: ${result.exit_code}: ${result.output}'
		}
	}
}

fn build_native_allocation_fixture(path string, output string, lower bool) {
	mut p := parser.Parser.new(pref.new_preferences())
	mut a := p.parse_file(path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	tc.annotate_types()
	assert tc.errors.len == 0, tc.errors.str()
	if lower {
		transform.transform(mut a, tc)
	}
	m := ssa.build_with_used(a, map[string]bool{}, tc)
	mut g := Gen.new(m)
	g.gen()
	g.write_and_link(output)
}

fn test_native_process_exec_preserves_split_and_quoted_argv() ! {
	$if !macos || !arm64 {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'arm64_process_argv_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	child_source := os.join_path(root, 'child.v')
	child := os.join_path(root, 'child with spaces')
	parent_source := os.join_path(root, 'parent.v')
	parent := os.join_path(root, 'parent')
	test_compiler := os.join_path(root, 'compiler')
	os.write_file(child_source, r'module main
import os
fn main() {
    println(os.args.len)
    for index, argument in os.args {
        println("${index} ${argument.len} ${argument.bytes().hex()}")
    }
    if os.args.len == 2 && os.args[1] == "--exit7" { exit(7) }
}
')!
	os.write_file(parent_source, 'module main\nimport os\nfn main() {\n' +
		'arguments := ["${child}", "", "one", "two words", "back\\\\slash", "double\\\"quote", "single\'quote"]\n' + r'
    mut quoted := []string{cap: arguments.len}
    for argument in arguments { quoted << os.quoted_path(argument) }
    split := os.split_args(quoted.join(" ")) or { panic(err) }
    assert split == arguments
    mut expected := "${arguments.len}\n"
    for index, argument in arguments {
        expected += "${index} ${argument.len} ${argument.bytes().hex()}\n"
    }
    direct := os.exec(arguments)
    assert direct.exit_code == 0, direct.output
    assert direct.output == expected
    roundtrip := os.exec(split)
    assert roundtrip.exit_code == 0, roundtrip.output
    assert roundtrip.output == expected
    unsuccessful := os.exec([arguments[0], "--exit7"])
    assert unsuccessful.exit_code == 7, unsuccessful.output
    assert unsuccessful.output.contains("1 7 2d2d6578697437\n")
}
')!
	compiler := os.getenv_opt('VEXE') or { @VEXE }
	child_build := os.exec([compiler, '-gc', 'none', '-nocache', '-cc', 'clang', '-b', 'c', '-o',
		child, child_source])
	assert child_build.exit_code == 0, child_build.output
	assert os.exists(child), child_build.output
	parent_args := [compiler, '-gc', 'none', '-nocache', '-b', 'arm64', '-o', parent, parent_source]
	parent_build := native_fixture.run('arm64', compiler, test_compiler, parent_args)
	assert parent_build.exit_code == 0, parent_build.output
	assert os.exists(parent), parent_build.output
	result := os.exec([parent])
	assert result.exit_code == 0, result.output
}

fn test_native_process_capture_preserves_output_arguments_exit_status_and_errors() {
	$if macos && arm64 {
		path := os.join_path(os.vtmp_dir(), 'arm64_process_capture_${os.getpid()}.v')
		output := path.all_before_last('.')
		defer {
			os.rm(path) or {}
			os.rm(output) or {}
		}
		os.write_file(path, 'module main
fn C.exit(int)
fn C.alarm(u32) u32
fn C.v_os_execute_capture_start(voidptr, &int, &int) int
fn C.v_os_exec_capture_start(voidptr, &int, &int) int
fn C.read(i32, voidptr, uint) C.ptrdiff_t
fn C.close(i32) i32
fn C.waitpid(i32, &i32, i32) i32
fn C.memcmp(voidptr, voidptr, uint) i32
fn check_capture(pid int, fd int, expected string, code int) {
    mut buffer := [128]u8{}
    mut total := 0
    for {
        n := C.read(i32(fd), &buffer[total], uint(128 - total))
        if n < 0 { C.exit(1) }
        if n == 0 { break }
        total += int(n)
    }
    C.close(i32(fd))
    if total != expected.len || C.memcmp(&buffer[0], expected.str, uint(total)) != 0 {
        C.exit(2)
    }
    mut status := i32(0)
    if C.waitpid(i32(pid), &status, 0) != pid { C.exit(3) }
    if ((status >> 8) & 255) != code { C.exit(4) }
}
fn main() {
    C.alarm(5)
    mut pid := 0
    mut fd := -1
    command := "printf stdout; printf stderr >&2; exit 7"
    if C.v_os_execute_capture_start(command.str, &pid, &fd) != 0 { C.exit(5) }
    check_capture(pid, fd, "stdoutstderr", 7)
    executable := "/usr/bin/printf"
    format := "%s"
    literal := "literal $(echo bad); with spaces"
    argv := [executable.str, format.str, literal.str, &u8(unsafe { nil })]
    if C.v_os_exec_capture_start(&argv[0], &pid, &fd) != 0 { C.exit(6) }
    check_capture(pid, fd, literal, 0)
    missing := "/codex-native-capture-no-such-executable"
    missing_argv := [missing.str, &u8(unsafe { nil })]
    if C.v_os_exec_capture_start(&missing_argv[0], &pid, &fd) != -1 { C.exit(7) }
    null_argv := [&u8(unsafe { nil })]
    if C.v_os_exec_capture_start(&null_argv[0], &pid, &fd) != -1 { C.exit(8) }
    C.alarm(0)
}
')!
		mut p := parser.Parser.new(pref.new_preferences())
		a := p.parse_file(path)
		assert p.diagnostics.len == 0, p.diagnostics.str()
		mut tc := types.TypeChecker.new(a)
		tc.collect(a)
		tc.annotate_types()
		assert tc.errors.len == 0, tc.errors.str()
		m := ssa.build_with_used(a, map[string]bool{}, tc)
		mut g := Gen.new(m)
		g.gen()
		g.write_and_link(output)
		result := os.exec([output])
		assert result.exit_code == 0, result.output
	}
}

fn test_native_int_uses_platform_width() {
	$if macos && arm64 {
		source := 'module main
#include <unistd.h>
#include <stdlib.h>
fn C.exit(int)
fn increment(value int) int { return value + 1 }
fn read_int(value &int) int { return *value }
fn write_int(value &int, n int) { unsafe { *value = n } }
fn C.strcoll(&char, &char) int
fn C.strtoul(&char, &&char, int) uint
__global C.optind int
fn native_compare_strings() int { return C.strcoll(c"a", c"b") }
fn native_text() string { return "abc" }
struct Box { value int }
fn main() {
	if sizeof(int) != 8 || sizeof(i32) != 4 { C.exit(1) }
	mut value := int(2147483647)
	value++
	if value != 2147483648 { C.exit(2) }
	if increment(value) != 2147483649 { C.exit(3) }
	box := Box{value: 4294967296}
	if box.value != 4294967296 || sizeof(Box) != 8 { C.exit(4) }
	mut numbers := [int(4294967296), int(-3), int(2147483648)]
	numbers.sort()
	if numbers[0] != -3 || numbers[1] != 2147483648 || numbers[2] != 4294967296 { C.exit(5) }
	text := native_text()
	if read_int(&text.len) != 3 { C.exit(6) }
	capacity := numbers.cap
	flags := numbers.flags
	write_int(&numbers.len, 4294967296)
	if read_int(&numbers.len) != 4294967296 || numbers.cap != capacity || numbers.flags != flags { C.exit(7) }
	write_int(&numbers.len, 3)
	if numbers[0] != -3 || numbers[2] != 4294967296 { C.exit(8) }
	if native_compare_strings() >= 0 { C.exit(9) }
	compare := C.strcoll
	if compare(c"a", c"b") >= 0 { C.exit(10) }
	original_optind := C.optind
	C.optind = -7
	if C.optind != -7 { C.exit(11) }
	C.optind = original_optind
	if C.strtoul(c"4294967296", unsafe { nil }, 10) != uint(4294967296) { C.exit(12) }
	parse_unsigned := C.strtoul
	if parse_unsigned(c"4294967296", unsafe { nil }, 10) != uint(4294967296) { C.exit(13) }
}
'
		path := os.join_path(os.vtmp_dir(), 'arm64_int_width_${os.getpid()}.v')
		output := path.all_before_last('.')
		defer {
			os.rm(path) or {}
			os.rm(output) or {}
			os.rm(output + '_c') or {}
		}
		os.write_file(path, source) or { panic(err) }
		mut p := parser.Parser.new(pref.new_preferences())
		mut a := p.parse_file(path)
		assert p.diagnostics.len == 0, p.diagnostics.str()
		mut tc := types.TypeChecker.new(a)
		tc.collect(a)
		tc.annotate_types()
		assert tc.errors.len == 0, tc.errors.str()
		transform.transform(mut a, tc)
		m := ssa.build_with_used(a, map[string]bool{}, tc)
		mut g := Gen.new(m)
		g.gen()
		g.write_and_link(output)
		result := os.exec([output])
		assert result.exit_code == 0, result.output
		compiled := os.exec([@VEXE, '-b', 'c', '-enable-globals', '-nocache', '-gc', 'none', '-o',
			output + '_c', path])
		assert compiled.exit_code == 0, compiled.output
		c_result := os.exec([output + '_c'])
		assert c_result.exit_code == 0, c_result.output
	}
}

fn test_native_int_limits_match_the_target_width() {
	$if macos && arm64 {
		path := os.join_path(os.vtmp_dir(), 'arm64_int_limits_${os.getpid()}.v')
		output := path.all_before_last('.')
		defer {
			os.rm(path) or {}
			os.rm(output) or {}
		}
		os.write_file(path, 'fn main() {
	assert min_int == -9223372036854775807 - 1
	assert max_int == 9223372036854775807
	assert min_i32 == -2147483648
	assert max_i32 == 2147483647
}
') or { panic(err) }
		compiled := os.exec([@VEXE, '-b', 'arm64', '-gc', 'none', '-o', output, path])
		assert compiled.exit_code == 0, compiled.output
		result := os.exec([output])
		assert result.exit_code == 0, result.output
	}
}

fn test_native_int_formatting_and_error_codes_keep_the_full_value() {
	$if macos && arm64 {
		path := os.join_path(os.vtmp_dir(), 'arm64_int_helpers_${os.getpid()}.v')
		output := path.all_before_last('.')
		defer {
			os.rm(path) or {}
			os.rm(output) or {}
		}
		os.write_file(path, 'fn identity(n int) int { return n }
fn main() {
	n := identity(4294967296)
	assert "\${n:012d}" == "004294967296"
	assert "\${-n:013d}" == "-004294967296"
	err := error_with_code("wide", n)
	assert err.code() == n
	assert err.msg() == "wide"
	assert error_with_code("temporary", n).code() == n
	negative := error_with_code("negative", -n)
	assert negative.code() == -n
}
') or { panic(err) }
		compiled := os.exec([@VEXE, '-b', 'arm64', '-gc', 'none', '-o', output, path])
		assert compiled.exit_code == 0, compiled.output
		result := os.exec([output])
		assert result.exit_code == 0, result.output
	}
}

fn test_native_shift_counts_are_checked_at_the_operand_width() {
	$if macos && arm64 {
		path := os.join_path(os.vtmp_dir(), 'arm64_shift_counts_${os.getpid()}.v')
		output := path.all_before_last('.')
		defer {
			os.rm(path) or {}
			os.rm(output) or {}
		}
		os.write_file(path, 'fn shift(count i64) {
	a := i8(-8)
	assert a >> count == 0
	assert a >>> count == 0
	assert i16(-8) << count == 0
	assert i64(-8) >> count == 0
}

fn narrow(count i64) i8 {
	return i8(-8) >> count
}

fn main() {
	shift(-1)
	shift(64)
	shift(65)
	assert narrow(7) == -1
	assert narrow(8) == 0
	assert narrow(31) == 0
}
')!
		for production in [false, true] {
			mut args := [@VEXE]
			if production {
				args << '-prod'
			}
			args << ['-b', 'arm64', '-gc', 'none', '-o', output, path]
			compiled := os.exec(args)
			assert compiled.exit_code == 0, compiled.output
			result := os.exec([output])
			assert result.exit_code == 0, result.output
		}
	}
}

fn test_native_string_int_parses_at_the_width_of_int() {
	$if macos && arm64 {
		path := os.join_path(os.vtmp_dir(), 'arm64_string_int_${os.getpid()}.v')
		output := path.all_before_last('.')
		defer {
			os.rm(path) or {}
			os.rm(output) or {}
			os.rm(output + '_c') or {}
		}
		os.write_file(path, 'fn main() {
	inputs := ["0", "7", "-7", "2147483647", "2147483648", "-2147483648", "-2147483649",
		"3000000000", "4294967295", "4294967296", "-4294967296", "9223372036854775807",
		"9223372036854775808", "-9223372036854775808", "-9223372036854775809",
		"18446744073709551615", "18446744073709551616", "-18446744073709551616",
		"99999999999999999999", "0x7fffffffffffffff", "0x8000000000000000", "0xffffffffffffffff",
		"0x10000000000000000", "-0x8000000000000000", "-0x8000000000000001",
		"0o777777777777777777777", "0o1777777777777777777777", "0o2000000000000000000000",
		"0b1111111111111111111111111111111111111111111111111111111111111111",
		"0b10000000000000000000000000000000000000000000000000000000000000000", "4294967296_",
		"18446744073709551616_", "1_000", "_1", "1__0", "1.5", "12 ", "-", "+", "", "x", "0x",
		"+_1", "-_1", "+_1_0", "-_18446744073709551616", "+__1", "-1_", "+0_9", "-0_9",
		"0x_f", "+0x_f", "-0X_F", "+0b_1", "-0O_7", "+0x__f", "-0b1_", "+0b101", "-0O17", "007"]
	assert sizeof(int) == 8
	assert i64("3000000000".int()) == 3000000000
	assert i64("9223372036854775808".int()) == max_i64
	assert i64("-9223372036854775809".int()) == min_i64
	for s in inputs {
		println(s)
		println(s.int())
	}
}
')!
		native := os.exec([@VEXE, '-b', 'arm64', '-gc', 'none', '-o', output, path])
		assert native.exit_code == 0, native.output
		c := os.exec([@VEXE, '-b', 'c', '-nocache', '-gc', 'none', '-o', output + '_c', path])
		assert c.exit_code == 0, c.output
		native_result := os.exec([output])
		c_result := os.exec([output + '_c'])
		assert native_result.exit_code == 0, native_result.output
		assert c_result.exit_code == 0, c_result.output
		assert native_result.output == c_result.output
	}
}

fn test_native_string_int_helper_avoids_user_export_collision() {
	$if macos && arm64 {
		path := os.join_path(os.vtmp_dir(), 'arm64_string_int_export_${os.getpid()}.v')
		output := path.all_before_last('.')
		defer {
			os.rm(path) or {}
			os.rm(output) or {}
			os.rm(output + '_c') or {}
		}
		os.write_file(path, "module main

@[export: '__ssa_parse_string_integer']
fn answer() int {
	return 23
}

@[export: '__ssa_parse_string_integer_']
fn other() int {
	return 29
}

fn main() {
	println(answer())
	println(other())
	println('17'.int())
}
")!
		native := os.exec([@VEXE, '-b', 'arm64', '-gc', 'none', '-o', output, path])
		assert native.exit_code == 0, native.output
		c := os.exec([@VEXE, '-b', 'c', '-nocache', '-gc', 'none', '-o', output + '_c', path])
		assert c.exit_code == 0, c.output
		native_result := os.exec([output])
		c_result := os.exec([output + '_c'])
		assert native_result.exit_code == 0, native_result.output
		assert c_result.exit_code == 0, c_result.output
		assert native_result.output == c_result.output
	}
}
