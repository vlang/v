import os
import time
import v.cmdexec

const import_os_compiler_env = {
	'VFLAGS':  ''
	'VOSARGS': ''
}

const nil_util_module = $embed_file('testdata/nil_context_util.vv').to_string()

const nil_program_prelude = $embed_file('testdata/nil_context_main.vv').to_string()

fn write_fastc_import_os_project(root string) ! {
	os.mkdir_all(os.join_path(root, 'util'))!
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'fastc_import_os' }")!
	os.write_file(os.join_path(root, 'util', 'util.v'), nil_util_module)!
}

fn build_fastc_import_os_program(root string, program string) os.Result {
	return cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-o', program, root], '',
		import_os_compiler_env)
}

const fastc_import_os_root = os.join_path(os.vtmp_dir(),
	'fastc_import_os_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(fastc_import_os_root) or {}
}

fn fastc_import_os_program() !string {
	root := fastc_import_os_root
	program := os.join_path(root, 'program')
	if os.is_executable(program) {
		return program
	}
	write_fastc_import_os_project(root)!
	os.mkdir_all(os.join_path(root, 'os_probe'))!
	os.write_file(os.join_path(root, 'os_probe', 'probe.v'), fastc_import_os_source)!
	prelude := nil_program_prelude.replace_once('import util', 'import util\nimport os_probe')
	os.write_file(os.join_path(root, 'main.c.v'), prelude + fastc_nil_runtime_source)!
	build := build_fastc_import_os_program(root, program)
	assert build.exit_code == 0, build.output
	return program
}

const fastc_import_os_cases = {
	'import_os': 'true true'
	'voidptr':   'true true true true true false true'
	'callback':  'true'
}

fn check_fastc_import_os_case(name string) ! {
	program := fastc_import_os_program()!
	batch := os.getenv('VTEST_ONLY_FN') == ''
	completion := '${program}.passed'
	if batch && os.is_file(completion) {
		return
	}
	run := cmdexec.run_in_merged_with_env(program, [], '', {
		'FASTC_IMPORT_OS_CASE': if batch { 'all_cases' } else { name }
	})
	assert run.exit_code == 0, run.output
	if batch {
		assert run.output.split_into_lines() == ['import_os', 'voidptr', 'callback'].map(fastc_import_os_cases[it]), run.output
		os.write_file(completion, '')!
	} else {
		assert run.output.trim_space() == fastc_import_os_cases[name], run.output
	}
}

const fastc_import_os_source = 'module os_probe

import os

struct Handle {
mut:
	ptr voidptr
}

pub fn exercise() {
	mut h := Handle{
		ptr: voidptr(&h)
	}
	h.ptr = nil
	println((os.getpid() > 0).str() + " " + isnil(h.ptr).str())
}
'

// A program that imports `os` builds: vlib's os.Mmap.close assigns `nil` to voidptr fields
// outside `unsafe`, which V3's checker accepts.
fn test_fastc_builds_a_program_importing_os() ! {
	$if macos || linux {
		check_fastc_import_os_case('import_os')!
	}
}

// `nil` outside `unsafe` is accepted as the whole value of a field declared `voidptr`, in an
// assignment or a keyed or positional struct literal, and of a `voidptr` argument to a function
// of this module or of an imported one, as V3 accepts it.
fn test_fastc_accepts_nil_for_a_declared_voidptr() {
	$if !macos && !linux {
		return
	}
	check_fastc_import_os_case('voidptr') or { panic(err) }
}

const fastc_nil_runtime_source = '
fn check_voidptr() {
	mut h := Handle{}
	h.ptr = voidptr(&h)
	h.ptr = nil
	k := Handle{
		ptr: nil
	}
	s := Slots{nil, &Node{}, nil}
	println(isnil(h.ptr).str() + " " + isnil(k.ptr).str() + " " + is_null(nil).str() + " " +
		util.is_null(nil).str() + " " + isnil(s.ptr).str() + " " + isnil(s.node).str() + " " +
		isnil(s.next).str())
}

fn accept_callback(callback fn ()) bool { return isnil(callback) }

fn C.getenv(&char) &char

fn main() {
	selected := unsafe { C.getenv(c"FASTC_IMPORT_OS_CASE") }
	if selected == unsafe { nil } { panic("missing FastC import case") }
	match unsafe { cstring_to_vstring(selected) } {
		"import_os" { os_probe.exercise() }
		"voidptr" { check_voidptr() }
		"callback" { println(accept_callback(nil)) }
		"all_cases" {
			os_probe.exercise()
			check_voidptr()
			println(accept_callback(nil))
		}
		else { panic("unknown FastC import case") }
	}
}
'

// `nil` outside `unsafe` stays refused where V3 refuses it: as a non-void reference argument or
// field, and as a fn-typed field. Check an imported call through the CLI.
fn test_fastc_refuses_nil_where_v3_does() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_nil_imported_reference_argument_${os.getpid()}')
	write_fastc_import_os_project(root) or { panic(err) }
	os.write_file(os.join_path(root, 'main.v'), nil_program_prelude + '
fn main() {
	mut h := Handle{}
	println(util.take(nil))
	println(isnil(h.ptr))
}
') or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	build := build_fastc_import_os_program(root, os.join_path(root, 'program'))
	assert build.exit_code != 0, build.output
	assert build.output.contains('`nil` outside an `unsafe` block'), build.output
}

fn test_fastc_callback_nil_arguments_compile_with_default_flags() {
	$if !macos && !linux {
		return
	}
	check_fastc_import_os_case('callback') or { panic(err) }
}
