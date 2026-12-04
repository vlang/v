import os
import time
import v.cmdexec

const pointer_member_source = 'module main

struct Foo {
	a int = 7
}

fn show(p &Foo) int {
	return p.a
}

fn check_pointer_param() {
	x := &Foo{}
	println(show(x))
}

fn check_pointer_local() {
	x := &Foo{}
	v := x.a
	println(v)
}

fn check_value_local() {
	mut z := Foo{}
	println(z.a)
}

fn check_unsafe_deref() {
	x := &Foo{}
	y := x
	v := unsafe { *y }.a
	println(v)
}

fn make_foo() &Foo {
	return &Foo{}
}

fn read_mut(mut p Foo) int {
	return p.a
}

fn check_receiver_shapes() {
	x := &Foo{}
	println(unsafe { x }.a)
	println(make_foo().a)
	mut z := Foo{}
	println(read_mut(mut z))
}

fn C.getenv(&char) &char

fn main() {
	selected := unsafe { C.getenv(c"FASTC_POINTER_MEMBER_CASE") }
	if selected == unsafe { nil } { panic("missing test case") }
	match unsafe { cstring_to_vstring(selected) } {
		"pointer_param" { check_pointer_param() }
		"pointer_local" { check_pointer_local() }
		"value_local" { check_value_local() }
		"unsafe_deref" { check_unsafe_deref() }
		"receiver_shapes" { check_receiver_shapes() }
		else { panic("unknown test case") }
	}
}
'

const pointer_member_root = os.join_path(os.vtmp_dir(),
	'fastc_pointer_member_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(pointer_member_root) or {}
}

fn pointer_member_program() !string {
	root := pointer_member_root
	program := os.join_path(root, 'program')
	if os.is_executable(program) {
		return program
	}
	os.mkdir_all(root)!
	os.write_file(os.join_path(root, 'main.v'), pointer_member_source)!
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-nocache', '-gc', 'none', '-o',
		program, root], os.real_path(os.join_path(@DIR, '../../../..')), {
		'VEXE':    @VEXE
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	if build.exit_code != 0 {
		return error('fastc build failed: ${build.output}')
	}
	return program
}

fn run_pointer_member_fastc_program(name string) !string {
	run := cmdexec.run_in_merged_with_env(pointer_member_program()!, [], '', {
		'FASTC_POINTER_MEMBER_CASE': name
	})
	if run.exit_code != 0 {
		return error('fastc program failed: ${run.output}')
	}
	return run.output
}

fn test_fastc_pointer_param_member_access_emits_arrow() {
	$if !macos && !linux {
		return
	}
	output := run_pointer_member_fastc_program('pointer_param') or {
		panic(err)
	}
	assert output.trim_space() == '7'
}

fn test_fastc_pointer_local_member_access_emits_arrow() {
	$if !macos && !linux {
		return
	}
	output := run_pointer_member_fastc_program('pointer_local') or {
		panic(err)
	}
	assert output.trim_space() == '7'
}

fn test_fastc_unsafe_deref_member_access_groups_the_deref() {
	$if !macos && !linux {
		return
	}
	output := run_pointer_member_fastc_program('unsafe_deref') or {
		panic(err)
	}
	assert output.trim_space() == '7'
}

fn test_fastc_pointer_receiver_shapes_emit_arrow() {
	$if !macos && !linux {
		return
	}
	output := run_pointer_member_fastc_program('receiver_shapes') or {
		panic(err)
	}
	assert output.split_into_lines() == ['7', '7', '7']
}

fn test_fastc_value_struct_member_access_keeps_dot() {
	$if !macos && !linux {
		return
	}
	output := run_pointer_member_fastc_program('value_local') or {
		panic(err)
	}
	assert output.trim_space() == '7'
}
