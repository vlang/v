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
