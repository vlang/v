module amd64

import os
import v.parser
import v.pref
import v.ssa
import v.transform
import v.types
import v.util.vtest.native_fixture

const amd64_test_compiler = os.join_path(os.vtmp_dir(), 'amd64_run_compiler_${os.getpid()}')

// Strip local file symbols from the binaries compared by the alias probes.
const amd64_alias_link_flags = ['-ldflags', '-Wl,--strip-all']

fn testsuite_end() {
	os.rm(amd64_test_compiler) or {}
}

fn exec_native(args []string) os.Result {
	return native_fixture.run('amd64', @VEXE, amd64_test_compiler, args)
}

fn test_amd64_backend_compiles_and_runs_a_program() {
	$if linux && amd64 {
		root := os.join_path(os.vtmp_dir(), 'amd64_native_${os.getpid()}')
		os.mkdir_all(root)!
		source := os.join_path(root, 'main.v')
		output := os.join_path(root, 'main')
		defer {
			os.rmdir_all(root) or {}
		}
		os.write_file(source, "fn main() {\n\tprintln('amd64 backend works')\n}\n")!
		compiled := exec_native([@VEXE, '-no-retry-compilation', '-gc', 'none', '-b', 'amd64',
			'-o', output, source])
		assert compiled.exit_code == 0, compiled.output
		ran := os.exec([output])
		assert ran.exit_code == 0, ran.output
		assert ran.output.trim_space() == 'amd64 backend works', ran.output
	}
}

fn test_amd64_inserted_static_inline_helpers_preserve_local_state() {
	$if linux && amd64 {
		root := os.join_path(os.vtmp_dir(), 'amd64_static_inline_${os.getpid()}')
		os.mkdir_all(root)!
		defer {
			os.rmdir_all(root) or {}
		}
		header := os.join_path(root, 'state.h')
		source := os.join_path(root, 'main.v')
		os.write_file(header, 'static inline int v3_amd64_static_next(void) {
	static int state;
	return ++state;
}
')!
		os.write_file(source, '#insert "@DIR/state.h"

fn C.v3_amd64_static_next() int
fn C.exit(int)

fn main() {
	if C.v3_amd64_static_next() != 1 || C.v3_amd64_static_next() != 2 {
		C.exit(1)
	}
}
')!
		mut compilers := ['']
		if _ := os.find_abs_path_of_executable('clang') {
			compilers << 'clang'
		}
		for compiler in compilers {
			output := os.join_path(root, if compiler == '' { 'main' } else { 'main_${compiler}' })
			mut args := [@VEXE, '-no-retry-compilation', '-gc', 'none', '-prod', '-b', 'amd64',
				'-o', output]
			if compiler != '' {
				args << ['-cc', compiler]
			}
			args << source
			compiled := exec_native(args)
			assert compiled.exit_code == 0, compiled.output
			ran := os.exec([output])
			assert ran.exit_code == 0, ran.output
		}
	}
}

// The AMD64 backend must emit a runnable Linux ELF64 executable, not just
// a relocatable object. The old x64 CLI spelling remains an alias.
fn test_amd64_hello_world_is_linux_elf() {
	$if linux && amd64 {
		root := os.join_path(os.vtmp_dir(), 'amd64_elf_${os.getpid()}')
		os.mkdir_all(root)!
		defer {
			os.rmdir_all(root) or {}
		}
		source := os.join_path(root, 'hello.v')
		executable := os.join_path(root, 'hello')
		object := os.join_path(root, 'hello.o')
		os.write_file(source, "fn main() {\n\tprintln('Hello, world!')\n}\n")!

		built := exec_native([@VEXE, '-no-retry-compilation', '-gc', 'none', '-b', 'amd64',
			...amd64_alias_link_flags, '-o', executable, source])
		assert built.exit_code == 0, built.output
		bytes := os.read_bytes(executable)!
		assert bytes.len >= 64
		assert bytes[..4] == [u8(0x7f), 0x45, 0x4c, 0x46]
		assert bytes[4] == 2 // ELFCLASS64
		assert bytes[5] == 1 // little endian
		assert bytes[16..18] == [u8(2), 0] // ET_EXEC
		assert bytes[18] == 62 // EM_X86_64
		assert bytes[19] == 0
		result := os.exec([executable])
		assert result.exit_code == 0, result.output
		assert result.output == 'Hello, world!\n', result.output

		built_object := exec_native([@VEXE, '-no-retry-compilation', '-gc', 'none', '-b', 'amd64',
			'-o', object, source])
		assert built_object.exit_code == 0, built_object.output
		object_bytes := os.read_bytes(object)!
		assert object_bytes.len >= 64
		assert object_bytes[..4] == [u8(0x7f), 0x45, 0x4c, 0x46]
		assert object_bytes[4] == 2 // ELFCLASS64
		assert object_bytes[5] == 1 // little endian
		assert object_bytes[16..18] == [u8(1), 0] // ET_REL
		assert object_bytes[18..20] == [u8(62), 0] // EM_X86_64

		linked := os.join_path(root, 'linked_object')
		link_result := os.exec(['cc', '-no-pie', object, '-o', linked, '-lm', '-ldl', '-lpthread'])
		assert link_result.exit_code == 0, link_result.output
		object_run := os.exec([linked])
		assert object_run.exit_code == 0, object_run.output
		assert object_run.output == 'Hello, world!\n', object_run.output

		os.rm(executable)!
		compat := exec_native([@VEXE, '-no-retry-compilation', '-gc', 'none', '-b', 'x64',
			...amd64_alias_link_flags, '-o', executable, source])
		assert compat.exit_code == 0, compat.output
		assert os.is_executable(executable)
		if os.read_bytes(executable)! != bytes {
			compat_run := os.exec([executable])
			assert compat_run.exit_code == 0, compat_run.output
			assert compat_run.output == 'Hello, world!\n', compat_run.output
		}
	}
}

fn test_amd64_inline_assembly_accepts_canonical_and_legacy_backend_names() {
	$if linux && amd64 {
		root := os.join_path(os.vtmp_dir(), 'amd64_asm_alias_${os.getpid()}')
		os.mkdir_all(root)!
		defer { os.rmdir_all(root) or {} }
		source := os.join_path(root, 'main.v')
		output := os.join_path(root, 'main')
		os.write_file(source, 'fn main() {
	initial := u64(1)
	mut result := u64(0)
	asm amd64 {
		addq rax, 256
		; =a (result)
		; a (initial)
		; cc
	}
	println(result)
	assert result == 257
}
')!
		mut checked := []u8{}
		for backend in ['amd64', 'x64'] {
			compiled := exec_native([@VEXE, '-no-retry-compilation', '-gc', 'none', '-b', backend,
				...amd64_alias_link_flags, '-o', output, source])
			assert compiled.exit_code == 0, compiled.output
			assert os.is_executable(output)
			bytes := os.read_bytes(output)!
			if bytes != checked {
				result := os.exec([output])
				assert result.exit_code == 0, result.output
				assert result.output == '257\n', result.output
			}
			checked = bytes.clone()
			os.rm(output)!
		}
	}
}

fn test_native_stdlib_core_semantics() {
	$if linux && amd64 {
		path := os.join_path(os.vtmp_dir(), 'amd64_stdlib_semantics_${os.getpid()}.v')
		output := path.all_before_last('.')
		compiler := output + '_compiler'
		defer {
			os.rm(path) or {}
			os.rm(output) or {}
			os.rm(compiler) or {}
		}
		os.write_file(path, r'module main
import strconv
import strings

fn C.exit(int)

struct Box[T] {
    values []T
}

fn make_box[T](values []T) Box[T] {
    return Box[T]{
        values: values
    }
}

fn main() {
    if strconv.atoi("-121")! != -121 { C.exit(1) }
    if strconv.atoi16("-32768")! != -32768 { C.exit(2) }
    if strconv.atoi64("-9223372036854775807")! != -9223372036854775807 { C.exit(3) }
    if strconv.atof_quick("1.5") != 1.5 { C.exit(4) }
    if strconv.atof_quick("42abc") != 42.0 { C.exit(5) }
    mut value := 1.5
    value *= 2.0
    value += 0.25
    if value != 3.25 { C.exit(6) }
    mut error_message_ok := false
    _ := strconv.parse_uint("1_000", 10, 0) or {
        error_message_ok = err.msg().contains("syntax error")
        0
    }
    if !error_message_ok {
        C.exit(8)
    }
    mut builder := strings.new_builder(8)
    builder.write_string("hello")
    if builder.last_n(99) != "" { C.exit(9) }
    if builder.str() != "hello" { C.exit(10) }
    builder.write_string("again")
    if builder.str() != "again" { C.exit(11) }
    box := make_box([1, 2, 3])
    if box.values.len != 3 || box.values[2] != 3 { C.exit(12) }
    mut reversed := [1, 2, 3]
    reversed = reversed.reverse()
    if reversed != [3, 2, 1] { C.exit(13) }
}
')!
		compiled := native_fixture.run('amd64', @VEXE, compiler, [@VEXE, '-nocache', '-b', 'amd64',
			'-o', output, path])
		assert compiled.exit_code == 0, compiled.output
		result := os.exec([output])
		assert result.exit_code == 0, 'exit ${result.exit_code}: ${result.output}'
	}
}

fn test_native_generic_binary_search_tree() {
	$if linux && amd64 {
		output := os.join_path(os.vtmp_dir(), 'amd64_generic_tree_${os.getpid()}')
		defer { os.rm(output) or {} }
		source := os.join_path(@VEXEROOT, 'examples', 'binary_search_tree.v')
		for flags in [[]string{}, ['-prod'], ['-no-parallel']] {
			mut command := [@VEXE, '-b', 'amd64', '-o', output]
			command << flags
			command << source
			compiled := exec_native(command)
			assert compiled.exit_code == 0, compiled.output
			result := os.exec([output])
			assert result.exit_code == 0, result.output
			assert result.output == '[1] after insertion tree size is 11\n' +
				'[2] after deletion tree size is 7, and these elements were deleted: 0.0 0.3 0.6 1.0 \n', result.output
		}
	}
}

fn test_native_generic_sum_returns_an_inline_fixed_array() {
	$if linux && amd64 {
		root := os.join_path(os.vtmp_dir(), 'amd64_sum_array_${os.getpid()}')
		os.mkdir_all(root)!
		defer { os.rmdir_all(root) or {} }
		source := os.join_path(root, 'main.v')
		output := os.join_path(root, 'program')
		os.write_file(source, 'type Value[T] = T | bool

fn wrap(a [3]i64) Value[[3]i64] { return a }

fn main() {
	mut a := [i64(1), 2, 3]!
	v := wrap(a)
	a[0] = 9
	if v is [3]i64 {
		assert v[0] == 1
		assert v[2] == 3
	} else {
		panic("expected fixed array")
	}
}
')!
		for flags in [[]string{}, ['-prod']] {
			built := exec_native([@VEXE, '-b', 'amd64', ...flags, '-o', output, source])
			assert built.exit_code == 0, built.output
			run := os.exec([output])
			assert run.exit_code == 0, run.output
		}
	}
}

fn run_native_allocation_fixture(name string, source string) {
	path := os.join_path(os.vtmp_dir(), 'amd64_allocation_${name}_${os.getpid()}.v')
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
	$if linux && amd64 {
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
	$if linux && amd64 {
		dir := os.join_path(os.vtmp_dir(), 'amd64_allocation_batch_${os.getpid()}')
		os.mkdir_all(dir)!
		defer { os.rmdir_all(dir) or {} }
		path := os.join_path(dir, 'main.v')
		output := os.join_path(dir, 'program')
		os.cp(os.join_path(@VMODROOT, 'vlib', 'v', 'gen', 'testdata', 'native_allocation.vv'), path)!
		build_native_allocation_fixture(path, output, false)
		result := os.exec([output, 'all'])
		assert result.exit_code == 0, result.output
		assert result.output.split_into_lines() == ['aligned', 'array', 'pointers'], result.output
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
	$if !linux || !amd64 {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'amd64_process_argv_${os.getpid()}')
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
	child_build := os.exec([compiler, '-gc', 'none', '-nocache', '-cc', 'cc', '-b', 'c', '-o',
		child, child_source])
	assert child_build.exit_code == 0, child_build.output
	assert os.exists(child), child_build.output
	parent_args := [compiler, '-gc', 'none', '-nocache', '-b', 'amd64', '-o', parent, parent_source]
	parent_build := native_fixture.run('amd64', compiler, test_compiler, parent_args)
	assert parent_build.exit_code == 0, parent_build.output
	assert os.exists(parent), parent_build.output
	result := os.exec([parent])
	assert result.exit_code == 0, result.output
}
