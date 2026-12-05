module fastc

import os
import v.cmdexec
import v.pref

// Nested FastC builds select their own C compiler; a GCC choice inherited from the
// outer runner's VFLAGS (sanitizer and musl jobs) is not a FastC compiler.
fn testsuite_begin() {
	os.unsetenv('VFLAGS')
	os.unsetenv('VOSARGS')
}

fn test_fastc_keyword_enum_members_in_positional_struct_literals() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_keyword_enum_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'main.v'), 'module main

enum Kind {
	or
	if
	match
	fn
}

struct Token {
	kind Kind
	value int
}

fn main() {
	mut tokens := []Token{}
	tokens << Token{.or, 10}
	tokens << Token{.if, 20}
	tokens << Token{.match, 30}
	tokens << Token{.fn, 40}
	assert tokens[0].kind == .or
	assert tokens[1].kind == .if
	assert tokens[2].kind == .match
	assert tokens[3].kind == .fn
	println(tokens[0].value + tokens[1].value + tokens[2].value + tokens[3].value)
}
') or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run(@VEXE, ['-b', 'fastc', '-nocache', '-o', program, root])
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '100', run.output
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
