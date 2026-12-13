module fastc

import os
import v.cmdexec
import v.pref

const c_errno_local_source = r'module main
#include <errno.h>

fn main() {
	C.errno = 23
	mut errno := C.errno
	C.errno = 0
	assert errno == 23
	errno += 1
	assert errno == 24
	C.errno = errno
	assert C.errno == 24
	println(errno)
}
'

fn test_fastc_local_errno_does_not_collide_with_c_library_macro() {
	mut prefs := pref.new_preferences()
	prefs.building_v = true
	c_source := generate(c_errno_local_source, 'errno_local.c.v', prefs) or { panic(err) }
	assert c_source.contains(' __vf_keyword_errno = (errno);'), c_source
	assert c_source.contains('errno=__vf_keyword_errno;'), c_source
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_errno_local_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.c.v'), c_errno_local_source) or { panic(err) }
	program := os.join_path(root, 'program')
	compiled := cmdexec.run(@VEXE, ['-b', 'fastc', '-cc', 'tcc', '-gc', 'none', '-nocache', '-o',
		program, root])
	assert compiled.exit_code == 0, compiled.output
	executed := cmdexec.run(program, [])
	assert executed.exit_code == 0, executed.output
	assert executed.output == '24\n'
}

const pointer_member_param_source = 'module main

struct Foo {
	a int = 7
}

fn show(p &Foo) int {
	return p.a
}

fn main() {
	x := &Foo{}
	println(show(x))
}
'

// run_pointer_member_fastc_program compiles `source` with the fastc backend, runs it,
// and returns its stdout. A clang `.`/`->` mismatch surfaces as a build failure.
fn run_pointer_member_fastc_program(name string, source string) !string {
	root := os.join_path(os.vtmp_dir(), 'fastc_${name}_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'main.v'), source)!
	program := os.join_path(root, 'program')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-nocache', '-gc', 'none', '-o',
		program, root], os.real_path(os.join_path(@DIR, '../../../..')), {
		'VEXE':    @VEXE
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	if build.exit_code != 0 {
		return error('fastc build failed: ${build.output}')
	}
	run := cmdexec.run(program, [])
	if run.exit_code != 0 {
		return error('fastc program failed: ${run.output}')
	}
	return run.output
}

const pointer_member_nested_unsafe_source = 'module main

struct Foo {
	a int = 7
	b int = 3
}

fn main() {
	x := &Foo{}
	y := x
	w := unsafe { unsafe { *y }.b + unsafe { *y }.a }
	u := unsafe { unsafe { *y }.b }
	println(w)
	println(u)
}
'

// The nested `unsafe` form is accepted by fastc only; the native checker rejects it, so this
// fixture is fastc-specific input and must not be copied into a native-backend test.
fn test_fastc_nested_unsafe_deref_member_access_groups_each_block() {
	$if !macos && !linux {
		return
	}
	output := run_pointer_member_fastc_program('nested_unsafe_deref', pointer_member_nested_unsafe_source) or {
		panic(err)
	}
	// Each nested block's dereference is grouped on its own: 3 + 7 and 3.
	assert output.split_into_lines() == ['10', '3']
}

const pointer_index_unsafe_deref_source = 'module main

fn main() {
	arr := [1, 2, 3]
	y := &arr
	v := unsafe { *y }[1]
	w := unsafe { *y }[2] + 10
	println(v)
	println(w)
}
'

fn test_fastc_unsafe_deref_index_access_groups_the_deref() {
	$if !macos && !linux {
		return
	}
	output := run_pointer_member_fastc_program('unsafe_deref_index', pointer_index_unsafe_deref_source) or {
		panic(err)
	}
	assert output.split_into_lines() == ['2', '13']
}

fn test_fastc_pointer_param_member_access_builds_from_a_single_file() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_pointer_param_file_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source_file := os.join_path(root, 'main.v')
	os.write_file(source_file, pointer_member_param_source) or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-nocache', '-gc', 'none', '-o',
		program, source_file], os.real_path(os.join_path(@DIR, '../../../..')), {
		'VEXE':                   @VEXE
		'VFLAGS':                 ''
		'VOSARGS':                ''
		'V_MACOS_V3_NO_FALLBACK': '1'
	})
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '7', run.output
}

const pointer_member_nested_value_source = 'module main

struct Inner {
	a int = 3
}

struct Outer {
	sub Inner
}

fn main() {
	p := &Outer{}
	println(p.sub.a)
}
'

// The receiver `p.sub` is a value struct reached through a pointer local, so the final `.`
// must stay `.`. Typing the receiver from the pointer local alone would emit `->` here.
fn test_fastc_pointer_local_nested_value_member_keeps_dot() {
	$if !macos && !linux {
		return
	}
	// Single-file build: folder-mode builds do not reach this emission path.
	root := os.join_path(os.vtmp_dir(), 'fastc_pointer_nested_value_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source_file := os.join_path(root, 'main.v')
	os.write_file(source_file, pointer_member_nested_value_source) or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-nocache', '-gc', 'none', '-o',
		program, source_file], os.real_path(os.join_path(@DIR, '../../../..')), {
		'VEXE':                   @VEXE
		'VFLAGS':                 ''
		'VOSARGS':                ''
		'V_MACOS_V3_NO_FALLBACK': '1'
	})
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '3', run.output
}

const pointer_member_call_root_source = 'module main

struct Foo {
	a int = 5
}

fn make_foo() &Foo {
	return &Foo{}
}

fn main() {
	p := &Foo{}
	println(make_foo().a)
	println(unsafe { p }.a)
}
'

// The receiver `make_foo()` is a call root that only full receiver inference types as a pointer.
// The `unsafe { p }` receiver is a parenthesized root typed the same way. Both must emit `->`.
// Typing the receiver through the member-access path alone would emit `.` on a pointer.
fn test_fastc_pointer_call_and_unsafe_roots_emit_arrow() {
	$if !macos && !linux {
		return
	}
	// Single-file build: folder-mode builds do not reach this emission path.
	root := os.join_path(os.vtmp_dir(), 'fastc_pointer_call_root_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source_file := os.join_path(root, 'main.v')
	os.write_file(source_file, pointer_member_call_root_source) or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-nocache', '-gc', 'none', '-o',
		program, source_file], os.real_path(os.join_path(@DIR, '../../../..')), {
		'VEXE':                   @VEXE
		'VFLAGS':                 ''
		'VOSARGS':                ''
		'V_MACOS_V3_NO_FALLBACK': '1'
	})
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '5\n5', run.output
}
