module fastc

import os
import v.cmdexec

fn test_fastc_comptime_new_allocates_a_default_initialised_pointer() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_comptime_new_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.v'), r'module main

struct Foo {
	a int = 7
	b string = "hi"
}

fn mk[T]() &T {
	return $new(T)
}

fn read_a(p &Foo) int {
	value := *p
	return value.a
}

fn main() {
	y := mk[Foo]()
	assert read_a(y) == 7
	z := *y
	assert z.a == 7
	assert z.b == "hi"
	w := mk[Foo]()
	assert w != y
}
') or { panic(err) }
	inline_root := os.join_path(root, 'inline')
	os.mkdir_all(inline_root) or { panic(err) }
	os.write_file(os.join_path(inline_root, 'main.v'), r'module main

struct Foo {
	a int = 7
}

type Alias = Foo

fn main() {
	// `$new` in the middle of an expression goes through the inline reader.
	assert 1 + (*$new(Foo)).a == 8
	assert (*$new(Foo)).a + 1 == 8
	assert int((*$new(Alias)).a) == 7
	// A bound `$new` value keeps its pointer type when it is dereferenced into a printing context.
	q := $new(Foo)
	println((*q).a)
	println((*$new(Alias)).a)
}
') or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run(@VEXE, ['-b', 'fastc', '-nocache', '-o', program, root])
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	inline_program := os.join_path(root, 'inline_program')
	inline_build := cmdexec.run(@VEXE, ['-b', 'fastc', '-nocache', '-o', inline_program, inline_root])
	assert inline_build.exit_code == 0, inline_build.output
	inline_run := cmdexec.run(inline_program, [])
	assert inline_run.exit_code == 0, inline_run.output
}

fn test_fastc_dollar_keyword_must_end_at_an_identifier_boundary() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_comptime_newer_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.v'), r'module main

struct Foo {
	a int = 7
}

fn main() {
	q := $newer(Foo)
	println(q)
}
') or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run(@VEXE, ['-b', 'fastc', '-nocache', '-o', program, root])
	// `$newer` is not `$new`: it must be rejected rather than lowered as an allocation.
	assert build.exit_code != 0, build.output
}

fn test_fastc_comptime_new_member_chain_at_expression_start() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_comptime_new_chain_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.v'), r'module main

struct Foo {
	a int = 7
}

fn main() {
	p := $new(Foo).a
	assert p == 7
}
') or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run(@VEXE, ['-b', 'fastc', '-nocache', '-o', program, root])
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
}

fn test_fastc_comptime_new_rejects_a_primitive_with_a_diagnostic() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_comptime_new_int_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.v'), r'module main

fn main() {
	n := $new(int)
	println(*n)
}
') or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run(@VEXE, ['-b', 'fastc', '-nocache', '-o', program, root])
	// Primitives are not declared structs: the fastc lowering must refuse them with a diagnostic.
	assert build.exit_code != 0, build.output
	assert build.output.contains('`$new` for `int`'), build.output
}

fn test_fastc_comptime_zero_of_a_channel_is_a_null_channel() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_comptime_zero_chan_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.v'), r'module main

fn main() {
	c := $zero(chan int)
	println(c == unsafe { nil })
}
') or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run(@VEXE, ['-b', 'fastc', '-nocache', '-o', program, root])
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'true', run.output
}

fn test_fastc_comptime_zero_rejects_an_undeclared_type_with_a_diagnostic() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_comptime_zero_fn_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.v'), r'module main

fn main() {
	f := $zero(fn ())
	println(f == unsafe { nil })
}
') or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run(@VEXE, ['-b', 'fastc', '-nocache', '-o', program, root])
	// An undeclared key must not read as the struct kind: refuse it with a diagnostic.
	assert build.exit_code != 0, build.output
	assert build.output.contains('`$zero`'), build.output
}

// `$newer` in the middle of an expression must not reach the `$new` reader. Without the
// identifier boundary the inline lowering hands it to the `$new`/`if` parser and reports
// "does not support `if` after `newer`"; with the boundary it is left to the C compiler.
fn test_fastc_dollar_keyword_boundary_holds_mid_expression() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_comptime_newer_mid_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.v'), r'module main

struct Foo {
	a int = 7
}

fn main() {
	n := 1 + $newer(Foo).a
	println(n)
}
') or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run(@VEXE, ['-b', 'fastc', '-nocache', '-o', program, root])
	assert build.exit_code != 0, build.output
	assert !build.output.contains('after `newer`'), build.output
}

fn test_fastc_comptime_zero_of_a_fixed_array_is_its_empty_initializer() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_comptime_zero_fixed_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.v'), r'module main

fn main() {
	x := $zero([3]int)
	println(x[0] + x[1] + x[2])
}
') or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run(@VEXE, ['-b', 'fastc', '-nocache', '-o', program, root])
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '0', run.output
}

fn test_fastc_comptime_zero_of_an_alias_declared_first_keeps_field_defaults() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_comptime_zero_alias_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.v'), r'module main

type Alias = Foo

struct Foo {
	a int = 7
}

fn main() {
	z := $zero(Alias)
	println(z.a)
}
') or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run(@VEXE, ['-b', 'fastc', '-nocache', '-o', program, root])
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '7', run.output
}
