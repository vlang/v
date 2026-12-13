module fastc

import os
import v.cmdexec
import v.pref
import v.scanner
import v.token

// testsuite_begin clears the outer flags: when this file is run directly, a C compiler chosen in
// VFLAGS (`-cc gcc`) reaches the nested FastC builds, and FastC accepts only TinyCC and Clang.
fn testsuite_begin() {
	os.unsetenv('VFLAGS')
	os.unsetenv('VOSARGS')
}

fn fastc_dollar_keyword_parser_at_dollar(source string) Parser {
	prefs := pref.new_preferences()
	mut scan := scanner.new_scanner(prefs, .normal)
	scan.init(token.File.unindexed('dollar_keyword.v', source.len), source)
	first := scan.scan()
	mut g := Parser{
		prefs: prefs
		s:     scan
		tok:   first
		lit:   scan.lit
	}
	for g.tok != .dollar && g.tok != .eof {
		g.next()
	}
	return g
}

// A keyword that ends the source is matched without reading the byte after it, which does not
// exist: `1 + $new` with nothing after `new` must not index past the end of the source.
fn test_fastc_dollar_keyword_at_the_end_of_the_source_is_matched() {
	mut at_end := fastc_dollar_keyword_parser_at_dollar('1 + \$new')
	assert at_end.tok == .dollar
	assert at_end.dollar_keyword_is('new')
	mut followed := fastc_dollar_keyword_parser_at_dollar('1 + \$new(')
	assert followed.dollar_keyword_is('new')
	mut short := fastc_dollar_keyword_parser_at_dollar('1 + \$ne')
	assert !short.dollar_keyword_is('new')
}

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
	assert build.output.contains('does not support `if` after `newer`'), build.output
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

fn test_fastc_comptime_zero_rejects_a_sum_type_with_a_diagnostic() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_comptime_zero_sumtype_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.v'), r'module main

type Val = int | string

fn main() {
	v := $zero(Val)
	println(v is int)
}
') or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run(@VEXE, ['-b', 'fastc', '-nocache', '-o', program, root])
	// A non-struct declared type must not read as the struct kind: refuse it with a diagnostic.
	assert build.exit_code != 0, build.output
	assert build.output.contains('`$zero`'), build.output
}

fn test_fastc_comptime_zero_of_a_function_type_is_a_null_pointer() {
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
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'true', run.output
}

// A named function alias resolves to a layout without the callable name, so `$zero` must
// recognise it through its own name, as the unnamed form is recognised through its layout.
fn test_fastc_comptime_zero_of_a_named_function_alias_is_a_null_pointer() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_comptime_zero_named_fn_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.v'), r'module main

type Cb = fn (int) int

fn main() {
	f := $zero(Cb)
	println(f == unsafe { nil })
}
') or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run(@VEXE, ['-b', 'fastc', '-nocache', '-o', program, root])
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'true', run.output
}

fn test_fastc_comptime_zero_of_an_unnamed_function_type_with_arguments_is_a_null_pointer() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_comptime_zero_unnamed_args_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.v'), r'module main

fn main() {
	f := $zero(fn (int) int)
	println(f == unsafe { nil })
}
') or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run(@VEXE, ['-b', 'fastc', '-nocache', '-o', program, root])
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'true', run.output
}

// An alias of a named function alias is refused: V itself rejects `type Cb2 = Cb`, so `$zero`
// must not accept it by following the chain.
fn test_fastc_comptime_zero_refuses_an_alias_of_a_named_function_alias() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_comptime_zero_alias_chain_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.v'), r'module main

type Cb = fn (int) int
type Cb2 = Cb

fn main() {
	f := $zero(Cb2)
	println(f == unsafe { nil })
}
') or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run(@VEXE, ['-b', 'fastc', '-nocache', '-o', program, root])
	assert build.exit_code != 0, build.output
	assert build.output.contains('`$zero`'), build.output
}

// An interface is declared, but not as a struct, so `$zero` must refuse it rather than read the
// struct kind's enum zero value.
fn test_fastc_comptime_zero_refuses_an_interface() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_comptime_zero_iface_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.v'), r'module main

interface Shape {
	area() int
}

fn main() {
	s := $zero(Shape)
	println(s == unsafe { nil })
}
') or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run(@VEXE, ['-b', 'fastc', '-nocache', '-o', program, root])
	assert build.exit_code != 0, build.output
	assert build.output.contains('`$zero`'), build.output
}

// A result type is not a declared struct either: its key `__v_result` is absent from
// `declared_kinds`, so `$zero` must refuse it rather than read the enum zero value.
fn test_fastc_comptime_zero_refuses_a_result_type() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_comptime_zero_result_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.v'), r'module main

fn main() {
	r := $zero(!int)
	println(r)
}
') or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run(@VEXE, ['-b', 'fastc', '-nocache', '-o', program, root])
	assert build.exit_code != 0, build.output
	assert build.output.contains('`$zero`'), build.output
}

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

fn test_fastc_zero_comparison_in_if_condition_is_a_comptime_operand() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_comptime_zero_condition_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.v'), r'module main

fn main() {
	if $zero(bool) == false {
		println("ok")
	}
}
') or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run(@VEXE, ['-b', 'fastc', '-nocache', '-o', program, root])
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok', run.output
}

// Each identifier character after `$new` ends the keyword, so `$newA`, `$new9` and `$new_` are
// other names and must be refused, not lowered as an allocation.
fn test_fastc_dollar_keyword_boundary_covers_every_identifier_character() {
	$if !macos && !linux {
		return
	}
	for suffix in ['A', '9', '_'] {
		root := os.join_path(os.vtmp_dir(), 'fastc_comptime_boundary_${suffix}_${os.getpid()}')
		os.mkdir_all(root) or { panic(err) }
		defer { os.rmdir_all(root) or {} }
		os.write_file(os.join_path(root, 'main.v'), 'module main

struct Foo {
	a int = 7
}

fn main() {
		n := 1 + \$new${suffix}(Foo).a
		println(n)
}
') or { panic(err) }
		program := os.join_path(root, 'program')
		build := cmdexec.run(@VEXE, ['-b', 'fastc', '-nocache', '-o', program, root])
		assert build.exit_code != 0, 'suffix ${suffix}: ${build.output}'
		assert build.output.contains('\$new${suffix}'), 'suffix ${suffix}: ${build.output}'
	}
}

// A declared enum is not a struct: `$new` of it must be refused with a diagnostic, not lowered
// as an allocation.
fn test_fastc_comptime_new_rejects_an_enum_with_a_diagnostic() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_comptime_new_enum_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.v'), r'module main

enum Color {
	red
}

fn main() {
	n := $new(Color)
	println(n)
}
') or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run(@VEXE, ['-b', 'fastc', '-nocache', '-o', program, root])
	assert build.exit_code != 0, build.output
	assert build.output.contains('`$new` for `Color`'), build.output
}

// A character after `$new` that is above `z`, `Z` or `9` in ASCII still ends the keyword, and a
// keyword cut off at the end of the file is an unresolved name, not an out-of-range read.
fn test_fastc_dollar_keyword_boundary_holds_above_each_class_and_at_end_of_file() {
	$if !macos && !linux {
		return
	}
	for next_char in ['{', '|', '[', ':'] {
		root := os.join_path(os.vtmp_dir(), 'fastc_comptime_boundary_char_${os.getpid()}')
		os.mkdir_all(root) or { panic(err) }
		defer { os.rmdir_all(root) or {} }
		os.write_file(os.join_path(root, 'main.v'), 'fn main() {\n\tn := 1 + \$new${next_char}\n}\n') or {
			panic(err)
		}
		program := os.join_path(root, 'program')
		build := cmdexec.run(@VEXE, ['-b', 'fastc', '-nocache', '-o', program, root])
		assert build.exit_code != 0, 'char ${next_char}: ${build.output}'
		assert build.output.contains('after `${next_char}`'), 'char ${next_char}: ${build.output}'
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_comptime_boundary_eof_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.v'), 'fn main() {\n\tn := 1 + \$ne') or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run(@VEXE, ['-b', 'fastc', '-nocache', '-o', program, root])
	assert build.exit_code != 0, build.output
	assert build.output.contains('unfinished block'), build.output
}

// An inline `$embed_file` is read as a value inside an expression, not as an unknown `$` form.
fn test_fastc_inline_embed_file_is_read_as_a_value() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_comptime_inline_embed_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'data.txt'), 'hello') or { panic(err) }
	os.write_file(os.join_path(root, 'main.v'), "module main

fn main() {
	n := 1 + \$embed_file('data.txt').len
	println(n)
}
") or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run(@VEXE, ['-b', 'fastc', '-nocache', '-gc', 'none', '-o', program, root])
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '6', run.output
}

// A `$if` value whose condition holds needs no `$else`: V accepts `x := $if !windows { 1 }`, and
// the reader must not demand an `$else` after the selected branch.
fn test_fastc_comptime_if_value_without_else_takes_the_selected_branch() {
	for building_v in [false, true] {
		mut prefs := pref.new_preferences()
		prefs.building_v = building_v
		c_source := generate('module main

fn main() {
	x := \$if !windows { 1 }
	println(x)
}
',
			'comptime_if_value_without_else.v', prefs) or { panic('building_v=${building_v}: ${err}') }
		assert c_source.contains(' x = (1);'), c_source
	}
}

// `$zero` of a `@[flag]` enum is the empty set, 0, not its first member (which is 1); a plain enum's
// zero value is its first member.
fn test_fastc_comptime_zero_of_a_flag_enum_is_the_empty_set() {
	for building_v in [false, true] {
		mut prefs := pref.new_preferences()
		prefs.building_v = building_v
		c_source := generate('module main

@[flag]
enum Perm {
	read
	write
}

enum Mode {
	first
	second
}

fn main() {
	z := \$zero(Perm)
	m := \$zero(Mode)
	println(int(z) + int(m))
}
',
			'comptime_zero_flag_enum.v', prefs) or { panic('building_v=${building_v}: ${err}') }
		assert c_source.contains(' z = (((Perm)0));'), c_source
		assert c_source.contains(' m = (Mode__first);'), c_source
	}
}

// A `$new` pointer belongs to the V program, which may free it: it must come from the V-owned heap
// copy, not from the box arena of the full-program runtime (a program built from a directory, or the
// compiler itself), which outside Windows, without a GC and without the target's libc headers hands
// out slots of one shared block; free() on such a slot aborts the program. The allocation fastc emits
// is run inside that runtime, beside an `&Foo{}` literal, which already uses the heap copy.
fn test_fastc_comptime_new_pointer_can_be_freed_in_the_full_program_runtime() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_comptime_new_free_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	for name, allocation in {
		'literal':  '&Foo{}'
		'comptime': '\$new(Foo)'
	} {
		mut prefs := pref.new_preferences()
		prefs.building_v = true
		c_source := generate('module main\n\nfn C.free(p voidptr)\n\nstruct Foo {\n\ta int = 7\n}\n\nfn main() {\n\tp := ${allocation}\n\tunsafe { C.free(p) }\n}\n',
			'comptime_new_free.v', prefs) or { panic('${name}: ${err}') }
		lines := c_source.split_into_lines().filter(it.trim_space().starts_with('p = '))
		assert lines.len == 1, '${name}: ${c_source}'
		source_file := os.join_path(root, '${name}.c')
		program := os.join_path(root, name)
		os.write_file(source_file, c_selfhost_preamble +
			'\ntypedef struct { int a; } Foo;\nint main(void) {\n\tFoo *p;\n${lines[0]}\n\tint value = p->a;\n\tfree(p);\n\treturn value == 7 ? 0 : 3;\n}\n') or {
			panic(err)
		}
		build := cmdexec.run('cc', ['-std=gnu11', '-pthread', '-w', '-o', program, source_file])
		assert build.exit_code == 0, '${name}: ${build.output}'
		run := cmdexec.run(program, [])
		assert run.exit_code == 0, '${name}: ${lines[0]} ${run.output}'
	}
	// The same through the command line: a program built from a directory with the GC off.
	program_root := os.join_path(root, 'program_source')
	os.mkdir_all(program_root) or { panic(err) }
	os.write_file(os.join_path(program_root, 'main.v'), r'module main

struct Foo {
	a int = 7
}

fn main() {
	p := $new(Foo)
	assert p.a == 7
	unsafe { free(p) }
	println("freed")
}
') or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run(@VEXE, ['-b', 'fastc', '-nocache', '-gc', 'none', '-o', program, program_root])
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'freed', run.output
}

// `.shared` after an operator, as an argument, as an assigned value and as a returned value (also
// inside parentheses) is the enum member named `shared`, not a local called `shared`, in user
// programs and in the compiler's own sources (`building_v`).
fn test_fastc_shared_enum_shorthand_names_the_member() {
	for building_v in [false, true] {
		mut prefs := pref.new_preferences()
		prefs.building_v = building_v
		c_source := generate('module main

enum Access {
	none_
	shared
}

fn is_shared(a Access) bool {
	return a == .shared
}

fn give() Access {
	return .shared
}

fn give_paren() Access {
	return (.shared)
}

fn main() {
	a := Access.none_
	println(a == .shared)
	println(is_shared(.shared))
	mut b := Access.none_
	b = .shared
	println(b)
	println(give())
	mut c := Access.none_
	c = ((.shared))
	println(c)
	println(give_paren())
}
',
			'shared_enum_shorthand.v', prefs) or { panic('building_v=${building_v}: ${err}') }
		comparison := if building_v {
			'println(a==Access__shared);'
		} else {
			'(a) == (Access__shared)'
		}
		assert c_source.contains(comparison), c_source
		assert c_source.contains('main__is_shared(Access__shared)'), c_source
		assert c_source.contains('b=Access__shared;'), c_source
		assert c_source.contains('return Access__shared;'), c_source
		assert c_source.contains('c=((Access__shared));'), c_source
		assert c_source.contains('return (Access__shared);'), c_source
		assert !c_source.contains('.shared'), c_source
	}
}

// In a user program an if or match value whose branches are enum shorthands takes its members from
// the assignment target or the return type, never from the enclosing function's return type: in a
// function returning `Mode`, which has members of the same names, `b = if t { .xx } ...` with `b` an
// `Access` names `Access__xx`.
fn test_fastc_enum_shorthand_if_and_match_values() {
	mut prefs := pref.new_preferences()
	prefs.building_v = false
	c_source := generate('module main

enum Access {
	zz
	xx
	yy
}

enum Mode {
	xx
	yy
}

fn conv(m Mode) Access {
	return if m == .yy { Access.yy } else { Access.xx }
}

fn both(a Access, m Mode) Access {
	return a
}

fn f(t bool, n int) Mode {
	mut b := Access.zz
	b = if t { .xx } else { .yy }
	mut d := Access.zz
	d = match n {
		1 { .xx }
		else { .yy }
	}
	c := if t { Access.xx } else { .yy }
	mut e := Access.zz
	e = if t { conv(.yy) } else { .xx }
	e = match n {
		1 { both(.xx, .yy) }
		else { .zz }
	}
	println(b)
	println(c)
	println(d)
	println(e)
	return Mode.xx
}

fn give_if(t bool) Access {
	return if t { .xx } else { .yy }
}

fn give_conv(t bool) Access {
	return if t { conv(.yy) } else { .xx }
}

fn give_match(n int) Access {
	return match n {
		1 { .xx }
		else { .yy }
	}
}

fn main() {
	println(f(true, 1))
	println(give_if(true))
	println(give_match(1))
}
',
		'enum_shorthand_if_match.v', prefs) or { panic(err) }
	lines := c_source.split_into_lines().map(it.trim_space())
	assert 'b=((t) ? (Access__xx) : (Access__yy));' in lines, c_source
	assert lines.any(it.starts_with('d=') && it.contains('(Access__xx) : (Access__yy)')), c_source
	assert 'return ((t) ? (Access__xx) : (Access__yy));' in lines, c_source
	assert lines.any(it.starts_with('return ') && it.contains('(Access__xx) : (Access__yy)')
		&& it.contains('__v0')), c_source
	// A declaration gets no type from the function's return type: its shorthand is not `Mode__yy`.
	declaration := lines.filter(it.contains(' c = '))
	assert declaration.len == 1 && !declaration[0].contains('Mode__'), c_source
	// A call inside a branch passes the parameter's members, not the target's or the return type's.
	assert 'e=((t) ? (main__conv(Mode__yy)) : (Access__xx));' in lines, c_source
	assert lines.any(it.starts_with('e=') && it.contains('main__both(Access__xx,Mode__yy)')), c_source
	assert 'return ((t) ? (main__conv(Mode__yy)) : (Access__xx));' in lines, c_source
	assert !c_source.contains('main__conv(Access__'), c_source
}

// A call whose `(` follows a `)` or a `]` (a parenthesised function, a call's result, an indexed
// function value) is still a call: a shorthand argument inside an if branch never takes the
// members of the type the if value is assigned or returned as. A generic call keeps its parameter's.
fn test_fastc_enum_shorthand_argument_of_call_without_name() {
	for building_v in [false, true] {
		mut prefs := pref.new_preferences()
		prefs.building_v = building_v
		c_source := generate('module main

enum Access {
	zz
	xx
	yy
}

enum Mode {
	xx
	yy
}

fn conv(m Mode) Access {
	return if m == .yy { Access.yy } else { Access.xx }
}

fn mk() fn (Mode) Access {
	return conv
}

fn gconv[T](m Mode, x T) Access {
	return conv(m)
}

fn ret_paren(t bool) Access {
	return if t { (conv)(.yy) } else { .zz }
}

fn ret_index(t bool) Access {
	fs := [conv]
	return if t { fs[0](.yy) } else { .zz }
}

fn main() {
	t := true
	fs := [conv]
	mut b := Access.zz
	b = if t { (conv)(.yy) } else { .xx }
	mut c := Access.zz
	c = if t { mk()(.yy) } else { .xx }
	mut d := Access.zz
	d = if t { fs[0](.yy) } else { .xx }
	mut e := Access.zz
	e = if t { gconv[int](.yy, 1) } else { .xx }
	println(b)
	println(c)
	println(d)
	println(e)
	println(ret_paren(t))
	println(ret_index(t))
}
',
			'enum_shorthand_call_without_name.v', prefs) or { panic(err) }
		lines := c_source.split_into_lines().map(it.trim_space())
		for target in ['b=', 'c=', 'd=', 'return ((t) ?'] {
			values := lines.filter(it.starts_with(target))
			assert values.len > 0, '${target} ${c_source}'
			for value in values {
				assert !value.contains('Access__yy'), '${building_v} ${value}'
			}
		}
		assert lines.any(it.starts_with('e=') && it.contains('main__gconv_mono_int(Mode__yy,1)')), c_source
	}
}

// A shorthand passed where the callee has no parameter for it (a second argument to a variadic
// function, an argument of a C function) gets no parameter type and never the type the if value is
// assigned as; the parser must not index past the callee's parameters.
fn test_fastc_enum_shorthand_argument_past_the_parameters() {
	for building_v in [false, true] {
		mut prefs := pref.new_preferences()
		prefs.building_v = building_v
		c_source := generate('module main

enum Access {
	zz
	xx
	yy
}

enum Mode {
	xx
	yy
}

fn vf(m ...Mode) Access {
	return Access.xx
}

fn C.abs(x int) int

fn main() {
	t := true
	mut b := Access.zz
	b = if t { vf(.xx, .yy) } else { .xx }
	mut c := Access.zz
	c = if t { Access(C.abs(.xx)) } else { .xx }
	println(b)
	println(c)
}
',
			'enum_shorthand_argument_past_parameters.v', prefs) or { panic(err) }
		lines := c_source.split_into_lines().map(it.trim_space())
		assignments := lines.filter(it.starts_with('b=') || it.starts_with('c='))
		assert assignments.len == 2, c_source
		// Only the else branch's `.xx` names a member of Access.
		for value in assignments {
			assert value.count('Access__') == 1, '${building_v} ${value}'
		}
	}
}

// Grouping parentheses around a call argument change nothing: `conv((.yy))` names a member of the
// parameter's enum, as `conv(.yy)` does, never of the type the enclosing value is assigned or
// returned as, and a shorthand in a statement-level call is not left raw.
fn test_fastc_enum_shorthand_argument_in_grouping_parentheses() {
	for building_v in [false, true] {
		mut prefs := pref.new_preferences()
		prefs.building_v = building_v
		c_source := generate('module main

enum Access {
	zz
	xx
	yy
}

enum Mode {
	xx
	yy
}

struct S {}

fn (s S) m(x Mode) Access {
	return Access.xx
}

fn conv(m Mode) Access {
	return if m == .yy { Access.yy } else { Access.xx }
}

fn c2(a Mode, m Mode) Access {
	return conv(m)
}

fn mk() fn (Mode) Access {
	return conv
}

fn ret_group(t bool) Access {
	return if t { conv((.yy)) } else { .zz }
}

fn main() {
	t := true
	s := S{}
	mut b := Access.zz
	b = if t { conv((.yy)) } else { .xx }
	mut c := Access.zz
	c = if t { conv(((.yy))) } else { .xx }
	mut d := Access.zz
	d = if t { c2(.xx, (.yy)) } else { .xx }
	mut e := Access.zz
	e = if t { s.m((.yy)) } else { .xx }
	mut f := Access.zz
	f = if t { (conv)((.yy)) } else { .xx }
	mut g := Access.zz
	g = if t { mk()((.yy)) } else { .xx }
	fs := [conv]
	mut i := Access.zz
	i = if t { fs[0]((.yy)) } else { .xx }
	h := conv((.yy))
	println(b)
	println(c)
	println(d)
	println(e)
	println(f)
	println(g)
	println(h)
	println(i)
	println(ret_group(t))
}
',
			'enum_shorthand_grouping_parentheses.v', prefs) or { panic(err) }
		lines := c_source.split_into_lines().map(it.trim_space())
		for target in ['b=', 'c=', 'd=', 'e=', 'f=', 'g=', 'i=', 'return ((t) ?'] {
			values := lines.filter(it.starts_with(target))
			assert values.len > 0, '${building_v} ${target} ${c_source}'
			for value in values {
				assert !value.contains('Access__yy'), '${building_v} ${value}'
				// A callee written as `(conv)`, `mk()` or `fs[0]` has no parameter type here, as without the
				// grouping parentheses, so the shorthand stays as written.
				if target !in ['f=', 'g=', 'i='] {
					assert value.contains('(Mode__yy)'), '${building_v} ${value}'
				}
			}
		}
		assert lines.any(it.contains(' h = (main__conv((Mode__yy)))')), '${building_v} ${c_source}'
	}
}

// In the compiler's own sources every return and assignment still passes its type on, not only an
// enum shorthand: an empty `{}` returned as a map and an empty `[]` assigned to an array local are
// built as that type, and an if declared in a function that returns an option takes its branches'
// type, not the option.
fn test_fastc_selfhost_return_and_assignment_keep_their_type() {
	mut prefs := pref.new_preferences()
	prefs.building_v = true
	c_source := generate("module main

fn empty() map[string]int {
	return {}
}

enum Kind {
	one
	two
	three
}

fn words(kind Kind) ?int {
	keywords := if kind == .one {
		['a', 'b']
	} else if kind == .two {
		['c']
	} else {
		[]string{}
	}
	for k in keywords {
		println(k)
	}
	return 1
}

fn main() {
	mut a := [1]
	a = []
	println(a)
	println(empty())
	println(words(.one) or { 0 })
}
",
		'selfhost_expected_type.v', prefs) or { panic(err) }
	lines := c_source.split_into_lines().map(it.trim_space())
	assert lines.any(it.starts_with('a=') && it.contains('__new_array')), c_source
	assert !lines.any(it == 'a=[];'), c_source
}

// In the compiler's own sources an enum shorthand assigned to an option local, also inside
// parentheses or as an if or match branch, is the member of the option's value type, wrapped in
// the option; a branch that is already an option or `none` stays as it is.
fn test_fastc_enum_shorthand_assigned_to_option_local() {
	mut prefs := pref.new_preferences()
	prefs.building_v = true
	c_source := generate('module main

enum Access {
	none_
	other
}

fn get() ?Access {
	return Access.none_
}

fn main() {
	t := true
	mut b := get()
	b = .other
	mut c := get()
	c = (.other)
	mut d := get()
	d = if t { .other } else { none }
	mut e := get()
	e = match t {
		true { get() }
		else { .other }
	}
	if v := c {
		println(v)
	}
	if w := b {
		println(w)
	}
	if x := d {
		println(x)
	}
	if y := e {
		println(y)
	}
}
',
		'option_enum_shorthand.v', prefs) or { panic(err) }
	assert !c_source.contains('.other'), c_source
	assert c_source.contains('main__get()) :'), c_source
	assert c_source.contains('(Option){.state=2}'), c_source
	for target in ['b', 'c', 'd', 'e'] {
		line := c_source.split_into_lines().filter(it.trim_space().starts_with('${target}=')).join('\n')
		assert line.contains('(Option){') && line.contains('Access__other'), c_source
	}
}

// A user program built with `-b fastc` that passes, assigns and returns an enum shorthand compiles
// and prints the members it chose.
fn test_fastc_enum_shorthand_argument_assignment_and_return_build() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_enum_shorthand_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	// Built as a single file: that is the build that lowered `.other` raw and failed in the C compiler.
	source_file := os.join_path(root, 'main.v')
	os.write_file(source_file, 'module main

enum Access {
	none_
	other
}

fn is_other(a Access) bool {
	return a == .other
}

fn give() Access {
	return .other
}

fn give_paren() Access {
	return (.other)
}

// Same member names as Access in the other order, so a member taken from Mode prints the other name.
enum Mode {
	other
	none_
}

fn pick(t bool, n int) Mode {
	mut x := Access.none_
	x = if t { .other } else { .none_ }
	println(x)
	x = match n {
		1 { .none_ }
		else { .other }
	}
	println(x)
	return Mode.other
}

fn give_if(t bool) Access {
	return if t { .other } else { .none_ }
}

// Takes Mode: given Access.none_ (0) it would read Mode.other (0) and return Access.other.
fn to_access(m Mode) Access {
	return if m == .none_ { Access.none_ } else { Access.other }
}

fn give_group(t bool) Access {
	return if t { to_access((.none_)) } else { .other }
}

fn main() {
	println(is_other(.other))
	println(is_other(.none_))
	mut b := Access.none_
	b = .other
	println(b)
	println(give())
	mut c := Access.other
	c = (.none_)
	println(c)
	println(give_paren())
	println(pick(true, 2))
	println(give_if(true))
	mut q := Access.other
	q = if b == .other { to_access(.none_) } else { .other }
	println(q)
	mut q2 := Access.other
	q2 = if b == .other { to_access((.none_)) } else { .other }
	println(q2)
	println(give_group(true))
}
') or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run(@VEXE, ['-b', 'fastc', '-nocache', '-o', program, source_file])
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	expected := ['true', 'false', 'other', 'other', 'none_', 'other', 'other', 'other', 'other',
		'other', 'none_', 'none_', 'none_']
	assert run.output.trim_space().split_into_lines() == expected, run.output
}
