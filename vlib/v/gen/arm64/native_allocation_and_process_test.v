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
