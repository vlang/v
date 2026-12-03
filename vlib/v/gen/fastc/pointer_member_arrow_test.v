module fastc

import os
import v.cmdexec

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

const pointer_member_local_source = 'module main

struct Foo {
	a int = 7
}

fn main() {
	x := &Foo{}
	v := x.a
	println(v)
}
'

const pointer_member_value_source = 'module main

struct Foo {
	a int = 7
}

fn main() {
	mut z := Foo{}
	println(z.a)
}
'

const pointer_member_unsafe_deref_source = 'module main

struct Foo {
	a int = 7
}

fn main() {
	x := &Foo{}
	y := x
	v := unsafe { *y }.a
	println(v)
}
'

const pointer_member_receiver_shapes_source = 'module main

struct Foo {
	a int = 7
}

fn make_foo() &Foo {
	return &Foo{}
}

fn read_mut(mut p Foo) int {
	return p.a
}

fn main() {
	x := &Foo{}
	println(unsafe { x }.a)
	println(make_foo().a)
	mut z := Foo{}
	println(read_mut(mut z))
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

fn test_fastc_pointer_param_member_access_emits_arrow() {
	$if !macos && !linux {
		return
	}
	output := run_pointer_member_fastc_program('pointer_param', pointer_member_param_source) or {
		panic(err)
	}
	assert output.trim_space() == '7'
}

fn test_fastc_pointer_local_member_access_emits_arrow() {
	$if !macos && !linux {
		return
	}
	output := run_pointer_member_fastc_program('pointer_local', pointer_member_local_source) or {
		panic(err)
	}
	assert output.trim_space() == '7'
}

fn test_fastc_unsafe_deref_member_access_groups_the_deref() {
	$if !macos && !linux {
		return
	}
	output := run_pointer_member_fastc_program('unsafe_deref', pointer_member_unsafe_deref_source) or {
		panic(err)
	}
	assert output.trim_space() == '7'
}

fn test_fastc_pointer_receiver_shapes_emit_arrow() {
	$if !macos && !linux {
		return
	}
	output := run_pointer_member_fastc_program('receiver_shapes', pointer_member_receiver_shapes_source) or {
		panic(err)
	}
	assert output.split_into_lines() == ['7', '7', '7']
}

fn test_fastc_value_struct_member_access_keeps_dot() {
	$if !macos && !linux {
		return
	}
	output := run_pointer_member_fastc_program('value_local', pointer_member_value_source) or {
		panic(err)
	}
	assert output.trim_space() == '7'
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
