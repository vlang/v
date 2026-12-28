import os
import v.tempname

const linked_prototype_root = os.join_path(os.vtmp_dir(), 'v_linked_extern_prototype_codegen_${tempname.unique_token()}')

fn testsuite_begin() {
	os.mkdir(linked_prototype_root) or { panic(err) }
}

fn testsuite_end() {
	os.rmdir_all(linked_prototype_root) or {}
}

// Both runtime cases link C sources. Compile them on first use.
fn linked_prototype_program() !string {
	dir := linked_prototype_root
	program := os.join_path(dir, 'program' + $if windows { '.exe' } $else { '' })
	if os.is_file(program) {
		return program
	}
	os.mkdir(os.join_path(dir, 'inactive_probe'))!
	os.write_file(os.join_path(dir, 'v.mod'), "Module { name: 'linked_extern_prototype' }\n") or {
		panic(err)
	}

	// Check a plain linked C source and one whose V declaration shares a file with
	// an include for a different target.
	os.write_file(os.join_path(dir, 'helper.c'), 'int helper_fn(int x) {\n\treturn x * 2;\n}\n') or { panic(err) }
	inactive_target := if os.user_os() == 'windows' { 'linux' } else { 'windows' }
	os.write_file(os.join_path(dir, 'inactive_impl.c'), 'int inactive_fn(int x) {\n\treturn x * 2;\n}\n')!
	os.write_file(os.join_path(dir, 'inactive_probe', 'probe.v'), 'module inactive_probe

#flag @VMODROOT/inactive_impl.c
#include ${inactive_target} <inactive_probe.h>

fn C.inactive_fn(x int) int

pub fn double(x int) int {
	return C.inactive_fn(x)
}
')!

	os.mkdir(os.join_path(dir, 'postmod'))!
	os.write_file(os.join_path(dir, 'post_impl.c'), 'int post_fn(int x) {\n\treturn x + 1;\n}\n') or { panic(err) }
	os.write_file(os.join_path(dir, 'postmod', 'post_api.h'), 'int post_fn(int x);\n') or { panic(err) }
	os.write_file(os.join_path(dir, 'postmod', 'postmod.v'), 'module postmod\n\n#postinclude "@VMODROOT/postmod/post_api.h"\n\nfn C.post_fn(x int) int\n\npub fn bump(x int) int {\n\treturn C.post_fn(x)\n}\n') or { panic(err) }

	os.write_file(os.join_path(dir, 'main.v'), 'module main

import inactive_probe
import postmod

#flag @VMODROOT/helper.c
#flag @VMODROOT/post_impl.c

fn C.helper_fn(x int) int

fn check_linked() {
	println(C.helper_fn(21))
	println(inactive_probe.double(13))
}

fn check_postinclude() {
	println(postmod.bump(41))
}

fn main() {
	match arguments()[1] {
		"linked" { check_linked() }
		"postinclude" { check_postinclude() }
		else { panic("unknown prototype case") }
	}
}
')!
	result := os.exec([@VEXE, '-b', 'c', '-o', program, os.join_path(dir, 'main.v')])
	assert result.exit_code == 0, result.output
	return program
}

// A `fn C.` declaration that no header can declare keeps its generated prototype:
// its file links a C source/object directly, or its module links a C library and
// includes nothing. Both are decided inside the disposable worker that renders the
// prototypes in scoped mode, which is what ordinary builds use.
fn test_linked_source_and_library_declarations_keep_their_prototype() {
	dir := linked_prototype_root
	program := linked_prototype_program()!
	source_c := os.read_file(program + '.c')!
	assert source_c.contains('int helper_fn(int x);'), source_c
	assert source_c.contains('int inactive_fn(int x);'), source_c
	run := os.exec([program, 'linked'])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '42\n26', run.output

	// A module that only links a C library. The library itself is not built here, so
	// only the generated C is inspected for the prototype.
	os.mkdir(os.join_path(dir, 'libonly'))!
	os.write_file(os.join_path(dir, 'libonly', 'libonly.v'), 'module libonly\n\n#flag -L@VMODROOT -lmathhelper\n\nfn C.lib_triple(x int) int\n\npub fn triple(x int) int {\n\treturn C.lib_triple(x)\n}\n') or { panic(err) }
	os.write_file(os.join_path(dir, 'lib_main.v'), 'module main\n\nimport libonly\n\nfn main() {\n\tprintln(libonly.triple(14))\n}\n') or { panic(err) }
	c_path := os.join_path(dir, 'lib_main.c')
	lib_result := os.exec([@VEXE, '-b', 'c', '-o', c_path, os.join_path(dir, 'lib_main.v')])
	assert lib_result.exit_code == 0, lib_result.output
	c_code := os.read_file(c_path) or { panic(err) }
	assert c_code.contains('int lib_triple(int x);'), c_code
}

// `#postinclude` is emitted after every declaration and call site, so it can never
// declare anything for them and the prototype has to stay.
fn test_postinclude_keeps_its_prototype() {
	program := linked_prototype_program()!
	source_c := os.read_file(program + '.c')!
	assert source_c.contains('int post_fn(int x);'), source_c
	run := os.exec([program, 'postinclude'])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '42'
}
