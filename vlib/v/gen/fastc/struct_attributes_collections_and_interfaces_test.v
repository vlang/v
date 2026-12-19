module fastc

import os
import strings
import time
import v.cmdexec
import v.flat
import v.pref
import v.scanner
import v.token

// Attributes written before a field name apply to that field, as trailing ones do.
fn test_fastc_struct_field_leading_attribute_flags_are_recorded() {
	src := 'struct S {\n\t@[skip] a int = 1\n\t@[required] b int\n\tc int\n}\n'
	prefs := pref.new_preferences()
	file := token.File.unindexed('s.v', src.len)
	mut scan := scanner.new_scanner(prefs, .normal)
	scan.init(file, src)
	assert scan.scan() == .key_struct
	source_file := FastcSourceFile{
		path:   's.v'
		source: src
		header: FastcSourceHeader{
			module_name: 'main'
			imports:     map[string]string{}
		}
	}
	mut struct_fields := map[string]flat.TypeTextBindings{}
	mut struct_field_info := map[string][]FastcStructField{}
	mut composite_types := map[string]bool{}
	mut thread_types := map[string]bool{}
	mut heap_structs := map[string]bool{}
	mut out := strings.new_builder(256)
	fastc_emit_struct_declaration(mut scan, false, FastcDeclarationAttribute{ is_enabled: true }, source_file, map[u32]bool{}, false, false, mut struct_fields, mut struct_field_info, mut composite_types, mut thread_types, mut heap_structs, mut out) or {
		panic(err)
	}
	fields := struct_field_info[fastc_c_declared_type_name(fastc_type_key('main', 'S'))] or {
		panic('missing struct S')
	}
	assert fields.len == 3
	assert fields[0].name == 'a'
	assert fields[0].is_skip && !fields[0].is_required
	assert fields[1].name == 'b'
	assert fields[1].is_required && !fields[1].is_skip
	assert fields[2].name == 'c'
	assert !fields[2].is_skip && !fields[2].is_required
}

// A leading attribute applies to every name of a grouped field, may be combined with a
// trailing one on the same field, and may end the struct body without a field after it.
fn test_fastc_struct_field_leading_attribute_edge_cases_are_recorded() {
	src := 'struct S {\n\t@[skip] g, h int\n\t@[skip] a int = 1 @[required]\n\tc int\n\t@[skip]\n}\n'
	prefs := pref.new_preferences()
	file := token.File.unindexed('s.v', src.len)
	mut scan := scanner.new_scanner(prefs, .normal)
	scan.init(file, src)
	assert scan.scan() == .key_struct
	source_file := FastcSourceFile{
		path:   's.v'
		source: src
		header: FastcSourceHeader{
			module_name: 'main'
			imports:     map[string]string{}
		}
	}
	mut struct_fields := map[string]flat.TypeTextBindings{}
	mut struct_field_info := map[string][]FastcStructField{}
	mut composite_types := map[string]bool{}
	mut thread_types := map[string]bool{}
	mut heap_structs := map[string]bool{}
	mut out := strings.new_builder(256)
	fastc_emit_struct_declaration(mut scan, false, FastcDeclarationAttribute{ is_enabled: true }, source_file, map[u32]bool{}, false, false, mut struct_fields, mut struct_field_info, mut composite_types, mut thread_types, mut heap_structs, mut out) or {
		panic(err)
	}
	fields := struct_field_info[fastc_c_declared_type_name(fastc_type_key('main', 'S'))] or {
		panic('missing struct S')
	}
	assert fields.len == 4
	assert fields[0].name == 'g' && fields[0].is_skip && !fields[0].is_required
	assert fields[1].name == 'h' && fields[1].is_skip && !fields[1].is_required
	assert fields[2].name == 'a' && fields[2].is_skip && fields[2].is_required
	assert fields[2].default_source == '1'
	assert fields[3].name == 'c' && !fields[3].is_skip && !fields[3].is_required
}

// A leading attribute before a section keyword skips the next field in V; fastc must agree.
fn test_fastc_struct_leading_attribute_before_section_matches_v() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_leading_attribute_section_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.v'), r'module main

import json2

pub struct S {
pub mut:
	c int
	@[skip]
	pub mut:
	a int = 5
}

fn main() {
	println(json2.encode(S{}))
}
') or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-nocache', '-gc', 'none', '-o',
		program, root], os.real_path(os.join_path(@DIR, '../../../..')), {
		'VEXE':                   @VEXE
		'VFLAGS':                 ''
		'VOSARGS':                ''
		'V_MACOS_V3_NO_FALLBACK': '1'
	})
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '{"c":0}', run.output
}

// Without a default V refuses any attribute before an embedded field, @[skip] and @[required] too.
fn test_fastc_leading_skip_or_required_on_embedded_field_is_refused() {
	for attribute in ['@[skip]', '@[required]'] {
		src := 'struct S {\n\t${attribute} Inner\n\tb int\n}\n'
		prefs := pref.new_preferences()
		file := token.File.unindexed('s.v', src.len)
		mut scan := scanner.new_scanner(prefs, .normal)
		scan.init(file, src)
		assert scan.scan() == .key_struct
		source_file := FastcSourceFile{
			path:   's.v'
			source: src
			header: FastcSourceHeader{
				module_name: 'main'
				imports:     map[string]string{}
			}
		}
		mut struct_fields := map[string]flat.TypeTextBindings{}
		mut struct_field_info := map[string][]FastcStructField{}
		mut composite_types := map[string]bool{}
		mut thread_types := map[string]bool{}
		mut heap_structs := map[string]bool{}
		mut out := strings.new_builder(256)
		mut message := ''
		_ = fastc_emit_struct_declaration(mut scan, false, FastcDeclarationAttribute{ is_enabled: true }, source_file, map[u32]bool{}, false, false, mut struct_fields, mut struct_field_info, mut composite_types, mut thread_types, mut heap_structs, mut out) or {
			message = err.msg()
			token.Token.eof
		}
		assert message.contains('does not support attributes on embedded field `Inner`'), message
	}
}

// An attribute after an embedded type with no default is refused: fastc has no such
// embedded form, and master does not accept it either.
fn test_fastc_embedded_attribute_without_default_is_refused() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_embedded_attribute_refused_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.v'), "module main

struct Inner {
pub mut:
	a int
}

pub struct Outer {
pub mut:
	Inner @[json: '-']
	b     int
}

fn main() {
	o := Outer{}
	println(o.b)
}
") or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-nocache', '-gc', 'none', '-o',
		program, root], os.real_path(os.join_path(@DIR, '../../../..')), {
		'VEXE':                   @VEXE
		'VFLAGS':                 ''
		'VOSARGS':                ''
		'V_MACOS_V3_NO_FALLBACK': '1'
	})
	assert build.exit_code != 0, build.output
	assert build.output.contains('does not support type `@[`'), build.output
}

// fastc_leading_flags_emit emits one struct declaration and returns its field table.
fn fastc_leading_flags_emit(src string) !map[string][]FastcStructField {
	prefs := pref.new_preferences()
	file := token.File.unindexed('s.v', src.len)
	mut scan := scanner.new_scanner(prefs, .normal)
	scan.init(file, src)
	assert scan.scan() == .key_struct
	source_file := FastcSourceFile{
		path:   's.v'
		source: src
		header: FastcSourceHeader{
			module_name: 'main'
			imports:     map[string]string{}
		}
	}
	mut struct_fields := map[string]flat.TypeTextBindings{}
	mut struct_field_info := map[string][]FastcStructField{}
	mut composite_types := map[string]bool{}
	mut thread_types := map[string]bool{}
	mut heap_structs := map[string]bool{}
	mut out := strings.new_builder(256)
	fastc_emit_struct_declaration(mut scan, false, FastcDeclarationAttribute{ is_enabled: true }, source_file, map[u32]bool{}, false, false, mut struct_fields, mut struct_field_info, mut composite_types, mut thread_types, mut heap_structs, mut out)!
	return struct_field_info
}

// Two leading attribute groups before one field both contribute their flags.
fn test_fastc_struct_consecutive_leading_groups_both_apply() {
	info := fastc_leading_flags_emit('struct S {\n\t@[skip]\n\t@[required]\n\ta int = 1\n\tb int\n}\n') or {
		panic(err)
	}
	fields := info[fastc_c_declared_type_name(fastc_type_key('main', 'S'))] or {
		panic('missing struct S')
	}
	assert fields.len == 2
	assert fields[0].name == 'a' && fields[0].is_skip && fields[0].is_required
	assert fields[1].name == 'b' && !fields[1].is_skip && !fields[1].is_required
}

// Every route without a default refuses a leading @[skip] or @[required], as V does.
fn test_fastc_leading_skip_or_required_refused_on_every_embedded_route() {
	sources := [
		'struct S {\n\t@[skip] mod.Inner\n\tb int\n}\n',
		'struct S {\n\t@[skip] Inner;\n\tb int\n}\n',
		'struct S {\n\t@[skip] Inner }\n',
	]
	for src in sources {
		mut message := ''
		fastc_leading_flags_emit(src) or { message = err.msg() }
		assert message.contains('does not support attributes on embedded field'), '${src}: ${message}'
	}
}

// A leading attribute before `mut:` skips the next field, as it does before `pub mut:`.
fn test_fastc_struct_leading_attribute_before_mut_section_applies_to_next_field() {
	info := fastc_leading_flags_emit('struct S {\n\tpub mut:\n\tc int\n\t@[skip]\n\tmut:\n\ta int\n\tb int\n}\n') or {
		panic(err)
	}
	fields := info[fastc_c_declared_type_name(fastc_type_key('main', 'S'))] or {
		panic('missing struct S')
	}
	assert fields.len == 3
	assert fields[0].name == 'c' && !fields[0].is_skip
	assert fields[1].name == 'a' && fields[1].is_skip
	assert fields[2].name == 'b' && !fields[2].is_skip
}

// The default compiler accepts a leading @[skip] on an embedded field with a default and
// ignores the flag; fastc must build it and produce the same JSON.
fn test_fastc_leading_skip_on_embedded_field_with_default_builds_as_v_does() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_leading_skip_embedded_default_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.v'), 'module main

import json2

struct Inner {
pub mut:
	a int = 7
}

pub struct Outer {
pub mut:
	@[skip] Inner = Inner{a: 3}
	b int = 2
}

fn main() {
	println(json2.encode(Outer{}))
}
') or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-nocache', '-gc', 'none', '-o',
		program, root], os.real_path(os.join_path(@DIR, '../../../..')), {
		'VEXE':                   @VEXE
		'VFLAGS':                 ''
		'VOSARGS':                ''
		'V_MACOS_V3_NO_FALLBACK': '1'
	})
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '{"a":3,"b":2}', run.output
}

// An argument named `skip` inside an attribute is not the skip flag, leading or trailing.
fn test_fastc_skip_word_as_attribute_argument_is_not_the_flag() {
	leading := fastc_leading_flags_emit('struct S {\n\t@[foo: skip] a int = 1\n\tb int\n}\n') or {
		panic(err)
	}
	leading_fields := leading[fastc_c_declared_type_name(fastc_type_key('main', 'S'))] or {
		panic('missing struct S')
	}
	assert leading_fields.len == 2
	assert leading_fields[0].name == 'a' && !leading_fields[0].is_skip && !leading_fields[0].is_required
	trailing := fastc_leading_flags_emit('struct S {\n\ta int = 1 @[foo: skip]\n\tb int\n}\n') or {
		panic(err)
	}
	trailing_fields := trailing[fastc_c_declared_type_name(fastc_type_key('main', 'S'))] or {
		panic('missing struct S')
	}
	assert trailing_fields.len == 2
	assert trailing_fields[0].name == 'a' && !trailing_fields[0].is_skip
}

// A `skip` name after a top-level `;` inside one attribute group is still the flag, as V reads it.
fn test_fastc_skip_name_after_semicolon_in_attribute_group_is_the_flag() {
	info := fastc_leading_flags_emit("struct S {\n\t@[json: 'x'; skip] a int = 1\n\tb int\n}\n") or {
		panic(err)
	}
	fields := info[fastc_c_declared_type_name(fastc_type_key('main', 'S'))] or {
		panic('missing struct S')
	}
	assert fields.len == 2
	assert fields[0].name == 'a' && fields[0].is_skip
	assert fields[1].name == 'b' && !fields[1].is_skip
}

// A comma inside a call's parentheses separates arguments, not attribute names, so `skip`
// after it is an argument as in V, leading or trailing.
fn test_fastc_skip_after_comma_inside_call_argument_is_not_the_flag() {
	leading := fastc_leading_flags_emit('struct S {\n\t@[foo(bar, skip)] a int = 1\n\tb int\n}\n') or {
		panic(err)
	}
	leading_fields := leading[fastc_c_declared_type_name(fastc_type_key('main', 'S'))] or {
		panic('missing struct S')
	}
	assert leading_fields.len == 2
	assert leading_fields[0].name == 'a' && !leading_fields[0].is_skip
	trailing := fastc_leading_flags_emit('struct S {\n\ta int = 1 @[foo(bar, skip)]\n\tb int\n}\n') or {
		panic(err)
	}
	trailing_fields := trailing[fastc_c_declared_type_name(fastc_type_key('main', 'S'))] or {
		panic('missing struct S')
	}
	assert trailing_fields.len == 2
	assert trailing_fields[0].name == 'a' && !trailing_fields[0].is_skip
}

// V reads a module-qualified attribute name such as `skip.Foo` as one name, so its first part
// is not the flag, leading or trailing, alone, after a `;`, or with call arguments.
fn test_fastc_qualified_attribute_name_starting_with_a_flag_word_is_not_the_flag() {
	attributes := ['@[skip.Foo]', '@[required.Foo]', '@[skip.pub]', "@[json: 'x'; skip.Foo]",
		'@[skip.Foo(1)]']
	for attribute in attributes {
		for src in ['struct S {\n\t${attribute} a int = 1\n\tb int\n}\n',
			'struct S {\n\ta int = 1 ${attribute}\n\tb int\n}\n'] {
			info := fastc_leading_flags_emit(src) or { panic(err) }
			fields := info[fastc_c_declared_type_name(fastc_type_key('main', 'S'))] or {
				panic('missing struct S')
			}
			assert fields.len == 2, src
			assert fields[0].name == 'a' && !fields[0].is_skip && !fields[0].is_required, src
			assert fields[1].name == 'b' && !fields[1].is_skip && !fields[1].is_required, src
		}
	}
}

// A `skip` name that a `;` ends is the flag, also when a qualified name follows in the group,
// and so is one that a `.` without a name after it follows: V keeps `@[skip.]` as `skip`.
fn test_fastc_skip_name_before_a_qualified_name_is_the_flag() {
	for src in ['struct S {\n\t@[skip; foo.Bar] a int = 1\n\tb int\n}\n',
		'struct S {\n\ta int = 1 @[skip; foo.Bar]\n\tb int\n}\n',
		'struct S {\n\t@[skip.] a int = 1\n\tb int\n}\n', 'struct S {\n\ta int = 1 @[skip.]\n\tb int\n}\n'] {
		info := fastc_leading_flags_emit(src) or { panic(err) }
		fields := info[fastc_c_declared_type_name(fastc_type_key('main', 'S'))] or {
			panic('missing struct S')
		}
		assert fields.len == 2, src
		assert fields[0].name == 'a' && fields[0].is_skip, src
		assert fields[1].name == 'b' && !fields[1].is_skip, src
	}
}

// A `skip` name after a call's closing parenthesis and a top-level `;` is still the flag.
fn test_fastc_skip_name_after_call_and_semicolon_is_the_flag() {
	info := fastc_leading_flags_emit('struct S {\n\t@[foo(bar, skip); skip] a int = 1\n\tb int\n}\n') or {
		panic(err)
	}
	fields := info[fastc_c_declared_type_name(fastc_type_key('main', 'S'))] or {
		panic('missing struct S')
	}
	assert fields.len == 2
	assert fields[0].name == 'a' && fields[0].is_skip
	assert fields[1].name == 'b' && !fields[1].is_skip
}

// FastcAttributeCase is an attribute spelling and what V's own compiler (the C backend) makes of
// it on a struct field, the same before the field and after it: whether `field.attrs.contains('skip')`
// holds, and whether a struct literal that leaves the field out is refused.
struct FastcAttributeCase {
	attribute string
	skip      bool
	required  bool
}

// Measured with the C backend, with a module `skip` declaring the attribute structs `Foo` and
// `Bar { n int }`, and a module `required` declaring `Foo`.
const fastc_attribute_cases = [
	FastcAttributeCase{
		attribute: '@[skip]'
		skip:      true
	},
	FastcAttributeCase{
		attribute: '@[required]'
		required:  true
	},
	FastcAttributeCase{
		attribute: '@[skip.Foo]'
	},
	FastcAttributeCase{
		attribute: '@[required.Foo]'
	},
	FastcAttributeCase{
		attribute: '@[skip.pub]'
	},
	FastcAttributeCase{
		attribute: '@[required.pub]'
	},
	FastcAttributeCase{
		attribute: '@[skip . Foo]'
	},
	FastcAttributeCase{
		attribute: '@[skip.]'
		skip:      true
	},
	FastcAttributeCase{
		attribute: '@[skip.if]'
		skip:      true
	},
	FastcAttributeCase{
		attribute: '@[skip.mut]'
		skip:      true
	},
	FastcAttributeCase{
		attribute: '@[skip.Foo skip]'
		skip:      true
	},
	FastcAttributeCase{
		attribute: '@[skip.Foo.skip]'
		skip:      true
	},
	FastcAttributeCase{
		attribute: '@[skip.Bar(1) skip]'
		skip:      true
	},
	FastcAttributeCase{
		attribute: '@[required.Foo required]'
		required:  true
	},
	FastcAttributeCase{
		attribute: '@[skip.Foo; required]'
		required:  true
	},
	FastcAttributeCase{
		attribute: '@[foo skip]'
		skip:      true
	},
	FastcAttributeCase{
		attribute: "@[json: 'x' skip]"
		skip:      true
	},
	FastcAttributeCase{
		attribute: "@[json: 'x', skip]"
		skip:      true
	},
	FastcAttributeCase{
		attribute: "@[json: 'x'; skip]"
		skip:      true
	},
	FastcAttributeCase{
		attribute: '@[foo(x) skip]'
		skip:      true
	},
	FastcAttributeCase{
		attribute: '@[foo(bar(x), skip)]'
		skip:      true
	},
	FastcAttributeCase{
		attribute: '@[foo(x): skip]'
		skip:      true
	},
	FastcAttributeCase{
		attribute: '@[foo(skip)]'
	},
	FastcAttributeCase{
		attribute: '@[foo: skip]'
	},
	FastcAttributeCase{
		attribute: '@[foo: { skip]'
		skip:      true
	},
	FastcAttributeCase{
		attribute: '@[skip: x]'
	},
	FastcAttributeCase{
		attribute: '@[required: x]'
		required:  true
	},
	FastcAttributeCase{
		attribute: '@[skip(x)]'
	},
	FastcAttributeCase{
		attribute: '@[required(x)]'
		required:  true
	},
	FastcAttributeCase{
		attribute: '@[skip()]'
		skip:      true
	},
	FastcAttributeCase{
		attribute: '@[skip(a: 1)]'
		skip:      true
	},
	FastcAttributeCase{
		attribute: "@['skip']"
		skip:      true
	},
	FastcAttributeCase{
		attribute: "@['required']"
		required:  true
	},
	FastcAttributeCase{
		attribute: '@[a[1], 2]'
	},
	FastcAttributeCase{
		attribute: '@[a[1], [2]]'
	},
	FastcAttributeCase{
		attribute: '@[foo.skip]'
	},
	FastcAttributeCase{
		attribute: '@[pub.skip]'
	},
	FastcAttributeCase{
		attribute: "@[' skip']"
		skip:      true
	},
	FastcAttributeCase{
		attribute: '@[foo(a[1]) skip]'
		skip:      true
	},
	FastcAttributeCase{
		attribute: '@[foo(a[) 1]]'
	},
	FastcAttributeCase{
		attribute: '@[foo @[bar]]'
	},
	FastcAttributeCase{
		attribute: '@[skip @[bar]]'
		skip:      true
	},
	FastcAttributeCase{
		attribute: '@[foo, : skip]'
		skip:      true
	},
	FastcAttributeCase{
		attribute: '@[foo; : skip]'
		skip:      true
	},
	FastcAttributeCase{
		attribute: '@[skip(a: 1, b: 2)]'
		skip:      true
	},
	FastcAttributeCase{
		attribute: '@[skip(a: .x)]'
		skip:      true
	},
	FastcAttributeCase{
		attribute: '@[skip(a: x y)]'
	},
	FastcAttributeCase{
		attribute: '@[skip(a: . 1)]'
	},
	FastcAttributeCase{
		attribute: '@[skip(1: 2)]'
	},
	FastcAttributeCase{
		attribute: '@[foo(@[) 1]]'
	},
	FastcAttributeCase{
		attribute: '@[a[1], @[x]]'
	},
	FastcAttributeCase{
		attribute: "@['a'.skip]"
		skip:      true
	},
	FastcAttributeCase{
		attribute: '@[skip foo(x)]'
		skip:      true
	},
	FastcAttributeCase{
		attribute: '@[required foo(x)]'
		required:  true
	},
	FastcAttributeCase{
		attribute: '@[required foo]'
		required:  true
	},
	FastcAttributeCase{
		attribute: '@[if skip ?]'
	},
	FastcAttributeCase{
		attribute: '@[if !skip ?]'
	},
]

// Every spelling sets the flags V gives it, before the field and after it. V ends an attribute
// where its tokens end, with or without a `;` or `,` after it; reads `a.b` with a name or `pub`
// after the dot as one name; ends a call at its first `)`; reads a quoted attribute as its text;
// and skips a field only for an attribute that is exactly `skip`.
fn test_fastc_struct_field_attribute_flags_match_v() {
	for c in fastc_attribute_cases {
		for src in ['struct S {\n\t${c.attribute} a int = 1\n\tb int\n}\n',
			'struct S {\n\ta int = 1 ${c.attribute}\n\tb int\n}\n'] {
			info := fastc_leading_flags_emit(src) or { panic('${src}: ${err}') }
			fields := info[fastc_c_declared_type_name(fastc_type_key('main', 'S'))] or {
				panic('missing struct S')
			}
			assert fields.len == 2, src
			assert fields[0].name == 'a', src
			assert fields[0].is_skip == c.skip, src
			assert fields[0].is_required == c.required, src
			assert fields[1].name == 'b' && !fields[1].is_skip && !fields[1].is_required, src
		}
	}
}

// V refuses `name:` followed by `]`, `:`, `[` or `}`, and a call that never closes; fastc does too.
fn test_fastc_struct_field_attribute_refusals_match_v() {
	refusals := {
		'@[foo: ]':        'attribute `foo:` without an argument'
		'@[foo: :x]':      'attribute `foo:` without an argument'
		'@[foo: [1]]':     'attribute `foo:` without an argument'
		'@[foo: }]':       'attribute `foo:` without an argument'
		'@[foo(x:) skip]': 'unfinished struct field attribute'
	}
	for attribute, expected in refusals {
		for src in ['struct S {\n\t${attribute} a int = 1\n\tb int\n}\n',
			'struct S {\n\ta int = 1 ${attribute}\n\tb int\n}\n'] {
			mut message := ''
			fastc_leading_flags_emit(src) or { message = err.msg() }
			assert message.contains(expected), '${src}: ${message}'
		}
	}
	// A group that the input ends inside, in each part of it, is refused rather than read on.
	for attribute in ['@[skip', '@[if x', '@[foo:', '@[a[1]'] {
		src := 'struct S {\n\ta int = 1 ${attribute}'
		mut message := ''
		fastc_leading_flags_emit(src) or { message = err.msg() }
		assert message.contains('unfinished struct field attribute'), '${src}: ${message}'
	}
}

// fastc_struct_fields_emit emits one struct declaration in which the type `Inner` is declared, and
// returns its field table.
fn fastc_struct_fields_emit(src string) !map[string][]FastcStructField {
	prefs := pref.new_preferences()
	file := token.File.unindexed('s.v', src.len)
	mut scan := scanner.new_scanner(prefs, .normal)
	scan.init(file, src)
	assert scan.scan() == .key_struct
	source_file := FastcSourceFile{
		path:   's.v'
		source: src
		header: FastcSourceHeader{
			module_name: 'main'
			imports:     map[string]string{}
		}
	}
	mut declared_types := map[u32]bool{}
	declared_types[flat.source_type_id(fastc_type_key('main', 'Inner'))] = true
	mut struct_fields := map[string]flat.TypeTextBindings{}
	mut struct_field_info := map[string][]FastcStructField{}
	mut composite_types := map[string]bool{}
	mut thread_types := map[string]bool{}
	mut heap_structs := map[string]bool{}
	mut out := strings.new_builder(256)
	fastc_emit_struct_declaration(mut scan, false, FastcDeclarationAttribute{ is_enabled: true }, source_file, declared_types, false, false, mut struct_fields, mut struct_field_info, mut composite_types, mut thread_types, mut heap_structs, mut out)!
	return struct_field_info
}

// Without a default V refuses any attribute before an embedded field ("cannot use attributes on
// embedded structs"), so a qualified name or an attribute that sets no flag is refused too. With a
// default V accepts it, and so does fastc, unless it would set a flag fastc cannot record there.
fn test_fastc_attributes_on_embedded_fields_match_v() {
	for attribute in ['@[foo]', '@[skip.Foo]', '@[required.Foo]', "@[json: 'x']"] {
		mut message := ''
		fastc_struct_fields_emit('struct S {\n\t${attribute} Inner\n\tb int\n}\n') or {
			message = err.msg()
		}
		assert message.contains('does not support attributes on embedded field `Inner`'), '${attribute}: ${message}'
	}
	for src in ['struct S {\n\tInner\n\tb int\n}\n', 'struct S {\n\t@[skip.Foo] Inner = Inner{}\n\tb int\n}\n',
		'struct S {\n\tInner = Inner{} @[skip.Foo]\n\tb int\n}\n'] {
		info := fastc_struct_fields_emit(src) or { panic('${src}: ${err}') }
		fields := info[fastc_c_declared_type_name(fastc_type_key('main', 'S'))] or {
			panic('missing struct S')
		}
		assert fields.len == 2, src
		assert fields[1].name == 'b' && !fields[1].is_skip, src
	}
	mut message := ''
	fastc_struct_fields_emit('struct S {\n\tInner = Inner{} @[skip.Foo skip]\n\tb int\n}\n') or {
		message = err.msg()
	}
	assert message.contains('on embedded field `Inner` with a default'), message
}

const ordinary_collections_root = os.join_path(os.vtmp_dir(),
	'fastc_ordinary_collections_${os.getpid()}_${time.now().unix_nano()}')

const ordinary_collection_marker = '__fastc_collection_case__'
const ordinary_collection_successes = ['literals', 'nested_membership', 'float_keys', 'arithmetic',
	'alias_keys']

fn testsuite_end() {
	os.rmdir_all(ordinary_collections_root) or {}
}

fn ordinary_collections_program() string {
	program := os.join_path(ordinary_collections_root, 'program')
	if os.is_executable(program) {
		return program
	}
	cases := {
		'literals':          ordinary_literals_source
		'nested_membership': ordinary_nested_membership_source
		'float_keys':        ordinary_float_keys_source
		'arithmetic':        ordinary_arithmetic_source
		'alias_keys':        ordinary_alias_keys_source
		'negative_index':    'fn main() {\n\tvalues := [1, 2, 3]\n\tprintln(values[-1])\n}\n'
		'past_end_index':    'fn main() {\n\tvalues := [1, 2, 3]\n\tprintln(values[3])\n}\n'
	}
	mut source := 'module main\nfn C.getenv(&char) &char\nfn C.strcmp(&char, &char) i32\nfn C.exit(i32)\n'
	mut dispatch := 'fn main() {\nselected := unsafe { C.getenv("FASTC_COLLECTION_CASE") }\n'
	dispatch += 'if selected == unsafe { nil } { println("missing FastC collection case"); C.exit(2) }\n'
	for name, fixture in cases {
		body := if fixture.starts_with('module main\n') {
			fixture.all_after('module main\n')
		} else {
			fixture
		}
		source += '\n' + body.replace_once('fn main() {', 'fn check_${name}() {')
		dispatch += 'if C.strcmp(selected, "${name}") == 0 { check_${name}(); return }\n'
	}
	// Each successful probe uses its own local collections. Bounds failures exit separately.
	dispatch += 'if C.strcmp(selected, "successes") == 0 {\n'
	for name in ordinary_collection_successes {
		dispatch += 'println("${ordinary_collection_marker}${name}"); check_${name}()\n'
	}
	dispatch += 'println("${ordinary_collection_marker}end"); return\n}\n'
	source += '\n' + dispatch + 'println("unknown FastC collection case"); C.exit(2)\n}\n'
	prefs := pref.new_preferences()
	c_source := generate(source, 'ordinary_collections.v', prefs) or { panic(err) }
	os.mkdir_all(ordinary_collections_root) or { panic(err) }
	c_file := os.join_path(ordinary_collections_root, 'program.c')
	os.write_file(c_file, c_source) or { panic(err) }
	tcc := os.join_path(prefs.vroot, 'thirdparty', 'tcc', 'tcc.exe')
	compiled := cmdexec.run(tcc, ['-std=gnu11', '-o', program, c_file])
	assert compiled.exit_code == 0, compiled.output
	return program
}

fn run_ordinary_collection_case(name string) os.Result {
	return cmdexec.run_in_merged_with_env(ordinary_collections_program(), [], '', {
		'FASTC_COLLECTION_CASE': name
	})
}

fn ordinary_collection_output(name string) !string {
	if os.getenv('VTEST_ONLY_FN') != '' {
		run := run_ordinary_collection_case(name)
		assert run.exit_code == 0, run.output
		return run.output
	}
	output_path := os.join_path(ordinary_collections_root, 'successes.out')
	output := if os.is_file(output_path) {
		os.read_file(output_path)!
	} else {
		run := run_ordinary_collection_case('successes')
		assert run.exit_code == 0, run.output
		assert run.output.starts_with(ordinary_collection_marker), run.output
		assert run.output.ends_with('${ordinary_collection_marker}end\n'), run.output
		os.write_file(output_path, run.output)!
		run.output
	}
	marker := '${ordinary_collection_marker}${name}\n'
	start := (output.index(marker) or { return error('missing collection case ${name}: ${output}') }) + marker.len
	end := output.index_after(ordinary_collection_marker, start) or {
		return error('missing end of collection case ${name}: ${output}')
	}
	return output[start..end]
}

const ordinary_literals_source = "module main

struct Inventory {
	counts map[string]int
}

fn contains(values []int, needle int) bool {
	return needle in values
}

fn has_name(counts map[string]int, name string) bool {
	return name in counts
}

fn make_map() map[string]int {
	return {'x': 1}
}

fn has_inventory(inv Inventory, name string) bool {
	return name in inv.counts
}

fn main() {
	arr := [1, 2, 3]
	println(2 in arr)
	println(4 !in arr)
	println(arr[1])
	println(2 in [1, 2, 3])
	names := ['hello', 'world']
	println('hel' + 'lo' in names)
	println('missing' !in names)
	println('ell' in 'hello')
	m := {'a': 1, 'b': 2, 'a': 3}
	println(m['a'])
	println(m['missing'])
	println('a' in m)
	println('missing' !in m)
	if 'b' in m && 2 in arr {
		println('ok')
	}
	println(('missing' in m) == false)
	mut wide := 2147483647
	wide += 1
	large := [wide]
	println(large[0])
	println(wide in large)
	large_map := {wide: wide}
	println(large_map[wide])
	println(wide in large_map)
	numbers := {1: 'one', 2: 'two'}
	println(numbers[2])
	println(1 in numbers)
	println(3 !in numbers)
	println(contains(arr, 2))
	println(has_name(m, 'a'))
	println(m.len)
	println('x' in make_map())
	println(has_inventory(Inventory{}, 'a'))
	s := 'abc'
	println(s[0])
}
"

fn test_ordinary_collection_literals_and_membership() ! {
	prefs := pref.new_preferences()
	c_source := generate(ordinary_literals_source, 'ordinary_collections.v', prefs) or { panic(err) }
	assert c_source.contains('builtin__new_array_from_c_array(3, 3'), c_source
	assert c_source.contains('builtin__map_set('), c_source
	assert c_source.contains('builtin__array_get(arr'), c_source
	output := ordinary_collection_output('literals')!
	assert output == 'true\ntrue\n2\ntrue\ntrue\ntrue\ntrue\n3\n0\ntrue\ntrue\nok\ntrue\n2147483648\ntrue\n2147483648\ntrue\ntwo\ntrue\ntrue\ntrue\ntrue\n2\ntrue\nfalse\n97\n', output
}

const ordinary_nested_membership_source = 'fn main() {
	needle := [1, 2]
	values := [[1, 3]]
	println(needle in values)
	println(needle !in values)
	println(needle in [[1, 3], [1, 2]])
	println([1] in values)
	mut wide := 2147483647
	wide += 1
	wide_needle := [wide, 2]
	wide_values := [[wide, 3]]
	println(wide_needle in wide_values)
	println(wide_needle in [[wide, 2]])
}
'

fn test_ordinary_nested_array_membership_reads_stored_element_width() ! {
	prefs := pref.new_preferences()
	c_source := generate(ordinary_nested_membership_source, 'ordinary_nested_array_membership.v', prefs) or { panic(err) }
	for side in ['l', 'r'] {
		assert c_source.contains('((${fastc_platform_int_c_type} *)__vf_meq_${side}.data)[__vf_meq_k]'), c_source
	}
	mut selfhost_prefs := pref.new_preferences()
	selfhost_prefs.building_v = true
	selfhost_fixture := 'fn contains_nested(needle []int, values [][]int) bool {
	return needle in values
}

fn main() {
	needle := [1, 2]
	values := [[1, 3]]
	found := contains_nested(needle, values)
}
'
	selfhost_source := generate(selfhost_fixture, 'selfhost_nested_array_membership.v', selfhost_prefs) or { panic(err) }
	for side in ['l', 'r'] {
		assert selfhost_source.contains('((${fastc_output_c_type('int')} *)__vf_meq_${side}.data)[__vf_meq_k]'), selfhost_source
	}
	output := ordinary_collection_output('nested_membership')!
	assert output == 'false\ntrue\ntrue\nfalse\nfalse\ntrue\n', output
}

const ordinary_float_keys_source = 'type Float = f64
type Single = f32

fn main() {
	bare := {1.0: 10, 2.0: 20}
	println(bare.len)
	println(bare[1.0])
	println(bare[2.0])
	println(3.0 in bare)
	doubles := {Float(1.0): 10, Float(2.0): 20}
	println(doubles.len)
	println(doubles[Float(1.0)])
	println(doubles[Float(2.0)])
	println(Float(1.0) in doubles)
	println(Float(3.0) in doubles)
	println(Float(3.0) !in doubles)
	println(doubles[Float(3.0)])
	singles := {Single(1.0): 30, Single(2.0): 40}
	println(singles.len)
	println(singles[Single(1.0)])
	println(singles[Single(2.0)])
	println(Single(3.0) !in singles)
	bare_singles := {f32(1.0): 50, f32(2.0): 60}
	println(bare_singles.len)
	println(bare_singles[f32(1.0)])
	println(bare_singles[f32(2.0)])
	println(f32(3.0) in bare_singles)
}
'

fn test_ordinary_float_map_callbacks_use_full_key_width() ! {
	prefs := pref.new_preferences()
	c_source := generate(ordinary_float_keys_source, 'ordinary_float_map_key_storage.v', prefs) or { panic(err) }
	for key_type in ['f64', 'Float'] {
		assert c_source.contains('builtin__new_map(sizeof(${key_type}), sizeof(${fastc_platform_int_c_type}), &builtin__map_hash_int_8, &builtin__map_eq_int_8, &builtin__map_clone_int_8,'), c_source
	}
	for key_type in ['f32', 'Single'] {
		assert c_source.contains('builtin__new_map(sizeof(${key_type}), sizeof(${fastc_platform_int_c_type}), &builtin__map_hash_int_4, &builtin__map_eq_int_4, &builtin__map_clone_int_4,'), c_source
	}
	output := ordinary_collection_output('float_keys')!
	assert output == '2\n10\n20\nfalse\n2\n10\n20\ntrue\nfalse\ntrue\n0\n2\n30\n40\ntrue\n2\n50\n60\nfalse\n', output
}

fn test_ordinary_array_index_is_bounds_checked() {
	for name in ['negative_index', 'past_end_index'] {
		run := run_ordinary_collection_case(name)
		assert run.exit_code != 0
		assert run.output.contains('array index out of range'), run.output
	}
}

const ordinary_arithmetic_source = "module main

fn next(value int) int {
	return value + 1
}

fn main() {
	values := [1, 2, 3]
	counts := {'a': 4}
	sum := values[0] + values[1]
	incremented := counts['a'] + 1
	println(sum)
	println(incremented)
	println(values[0] + values[1])
	println(counts['a'] + 1)
	println(next(values[0] + counts['a']))
	println(values[counts['a'] - 3] + counts['missing'])
	if values[0] + counts['a'] == 5 && counts['missing'] == 0 {
		println('ok')
	}
}
"

fn test_ordinary_collection_reads_inside_arithmetic_and_calls() ! {
	output := ordinary_collection_output('arithmetic')!
	assert output == '3\n5\n3\n5\n6\n2\nok\n', output
}

const ordinary_alias_keys_source = 'module main

enum Color { red green blue }
type Shade = Color
type Identifier = int
type Counter = Identifier
@[flag]
enum Access { read write }

fn main() {
	colors := {Color.red: 10, Color.blue: 20, Color.red: 30}
	println(Color.red in colors)
	println(colors[Color.red])
	println(colors[Color.blue])
	println(colors[Color.green])
	println(Color.green !in colors)
	println(colors.len)

	shades := {Shade(Color.red): 40, Shade(Color.blue): 50}
	println(shades[Shade(Color.blue)])
	println(Shade(Color.red) in shades)
	println(Shade(Color.green) !in shades)

	ids := {Identifier(1): 60, Identifier(2): 70, Identifier(1): 80}
	println(ids[Identifier(1)])
	println(ids[Identifier(3)])
	println(Identifier(2) in ids)
	println(Identifier(3) !in ids)
	println(ids.len)
	counters := {Counter(1): 90, Counter(2): 100}
	println(counters[Counter(2)])
	println(Counter(1) in counters)
	println(Counter(3) !in counters)

	permissions := {Access.read: 110, Access.write: 120}
	println(permissions[Access.write])
	println(Access.read in permissions)
}
'

fn test_ordinary_map_callbacks_match_enum_and_alias_key_storage() ! {
	prefs := pref.new_preferences()
	c_source := generate(ordinary_alias_keys_source, 'ordinary_map_key_storage.v', prefs) or { panic(err) }
	// Enum keys select the helpers of the enum's storage size; Shade is an alias of Color.
	for key_type, enum_type in {
		'Color':  'Color'
		'Shade':  'Color'
		'Access': 'Access'
	} {
		assert c_source.contains('builtin__new_map(sizeof(${key_type}), sizeof(${fastc_platform_int_c_type}), &${fastc_enum_map_helper('hash', enum_type)}, &${fastc_enum_map_helper('eq', enum_type)}, &${fastc_enum_map_helper('clone', enum_type)},'), c_source
	}
	for key_type in ['Identifier', 'Counter'] {
		assert c_source.contains('builtin__new_map(sizeof(${key_type}), sizeof(${fastc_platform_int_c_type}), &builtin__map_hash_int_4, &builtin__map_eq_int_4, &builtin__map_clone_int_4,'), c_source
	}
	assert c_source.contains('typedef u64 Access;'), c_source
	output := ordinary_collection_output('alias_keys')!
	assert output == 'true\n30\n20\n0\ntrue\n2\n50\ntrue\ntrue\n80\n0\ntrue\ntrue\n2\n100\ntrue\ntrue\n120\ntrue\n', output
}

fn test_fastc_qualified_test_source_identifies_its_entry_module() {
	mut prefs := pref.new_preferences()
	prefs.is_test = true
	prefs.backend = 'fastc'
	sources := [FastcSourceFile{
		path:   '/project/generic_test.c.v'
		header: FastcSourceHeader{
			module_name: 'sample'
		}
	}]
	assert fastc_is_entry_module(sources, 'sample', prefs)
	assert !fastc_is_entry_module(sources, 'different', prefs)
}

fn test_fastc_compound_generic_arguments_do_not_use_the_first_literal_type() {
	source := 'f(1 + 0.5, 2, Box{n: 1}, x)'
	mut prefs := pref.new_preferences()
	mut scan := scanner.new_scanner(prefs, .normal)
	scan.init(token.File.unindexed('arguments.v', source.len), source)
	assert scan.scan() == .name
	assert scan.scan() == .lpar
	assert fastc_call_argument_simple_types(mut scan, {
		'x': flat.source_type_string
	}, map[string]bool{}) == [
		flat.source_type_f64,
		flat.source_type_int,
		flat.source_type_id('Box'),
		flat.source_type_string,
	]
}

fn test_fastc_qualified_test_modules_monomorphize_their_generics() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_qualified_generic_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'generic_test.c.v')
	os.write_file(os.join_path(root, 'sample.v'), r'module sample
struct Holder[T] {
	value T
}
fn echo[T](value T) T {
	return value
}
') or { panic(err) }
	os.write_file(source, r'module sample
fn test_generic() {
	item := Holder[int]{value: 42}
	assert echo(item.value) == 42
	println("qualified generic ran")
}
') or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-gc', 'none', '-nocache', '-o',
		program, source], '', {
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output.contains('qualified generic ran'), run.output
}

fn test_fastc_unknown_compound_generic_argument_requires_explicit_types() {
	$if !macos && !linux {
		return
	}
	source := 'module main
fn first[T, H](value T, hint H) T { return value }
fn number() f64 { return 0.5 }
fn main() { println(first(1 + number(), 2)) }
'
	check_fastc_unknown_generic_arguments(source, true)
}

fn test_fastc_unknown_arguments_outside_generic_declarations_are_rejected() {
	$if !macos && !linux {
		return
	}
	for source in [
		'module main
struct T { value int }
fn unused[T](value T) T { return value }
fn first[A, B](value A, hint B) A { return value }
fn number() f64 { return 0.5 }
fn main() { marker := T{value: 1}; println(marker.value); println(first(1 + number(), 2)) }
',
		'module main
fn first[A, B](value A, hint B) A { return value }
fn number() f64 { return 0.5 }
fn unused[T](value T) T { return value }
const answer = first(1 + number(), 2)
fn main() { println(answer) }
',
	] {
		check_fastc_unknown_generic_arguments(source, false)
	}
}

fn check_fastc_unknown_generic_arguments(source string, requires_explicit bool) {
	mut prefs := pref.new_preferences()
	prefs.backend = 'fastc'
	prefs.building_v = true
	prefs.user_defines = ['gc_none', 'v3_backend']
	if _ := generate(source, 'generic_arguments.v', prefs) {
		assert false, 'FastC accepted a call without inferable type arguments'
	} else {
		assert err.msg().contains('cannot infer generic type arguments for `first`'), err.msg()
		if requires_explicit {
			assert err.msg().contains('use explicit type arguments'), err.msg()
		}
	}
}

fn test_map_argument_inference_keeps_parameter_identity() {
	mut prefs := pref.new_preferences()
	g := Parser{ prefs: prefs, s: scanner.new_scanner(prefs, .normal) }
	source := FastcGenericMethodSource{ type_param: 'K,T', params_source: '(val map[K]T)', type_param_parameter_index: 0 }
	assert g.infer_mono_map_arguments(source, flat.source_type_id('Map_string_int')) == flat.source_type_id('string,int')
}

fn test_json_map_methods_infer_both_type_parameters() ! {
	root := os.join_path(os.vtmp_dir(), 'fastc_json_map_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.v'), r'module main
import x.json2
struct Writer { mut: count int }
fn (mut writer Writer) record[A, B](values map[B]A) { writer.count = values.len }
fn main() {
	assert json2.encode({"answer": 42}) == "{\"answer\":42}"
	assert json2.encode({"nested": {"value": true}}) == "{\"nested\":{\"value\":true}}"
	mut writer := Writer{}
	writer.record({"one": 1, "two": 2})
	assert writer.count == 2
}
')!
	program := os.join_path(root, 'program')
	built := cmdexec.run(@VEXE, ['-b', 'fastc', '-cc', 'tcc', '-no-retry-compilation', '-nocache',
		'-o', program, root])
	assert built.exit_code == 0, built.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
}

const fastc_global_option_interface_source = r'module main
interface Clipboard {
	text() string
}
struct Fake {}
fn (f Fake) text() string {
	return "fake"
}
__global g_override = ?Clipboard(none)
__global g_err = ?IError(none)
fn current() string {
	if override := g_override {
		return override.text()
	}
	return "system"
}
fn current_error() string {
	if e := g_err {
		return e.msg()
	}
	return "no error"
}
fn main() {
	println(current())
	g_override = Fake{}
	println(current())
	println(current_error())
	g_err = error("boom")
	println(current_error())
}
'

fn fastc_global_option_interface_assignment(generated string, name string) string {
	lines := generated.split_into_lines().filter(it.trim_space().starts_with('${name}='))
	assert lines.len == 1, generated
	return lines[0]
}

// A concrete value assigned to a `__global` option of an interface type must be
// wrapped as that interface (object plus type id) before it becomes the option
// payload, the same as for an option local (issue #32169).
fn test_fastc_global_option_interface_assignment_boxes_interface_payload() {
	mut prefs := pref.new_preferences()
	prefs.building_v = true
	prefs.enable_globals = true
	generated := generate(fastc_global_option_interface_source, 'global_option_interface.v',
		prefs) or { panic(err) }
	override := fastc_global_option_interface_assignment(generated, 'g_override')
	assert override.contains('._typ=__v_typeid_Fake'), override
	assert override.contains('sizeof(Clipboard)'), override
}

// The full build also checks that an `IError` assigned to a `?IError` global is its
// payload, not an error state; `generate` alone has no builtin `error()`.
fn test_fastc_global_option_interface_assignment_runs() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_global_option_interface_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'main.v'), fastc_global_option_interface_source) or {
		panic(err)
	}
	program := os.join_path(root, 'program')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-enable-globals', '-gc', 'none',
		'-nocache', '-o', program, root], '', {
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output.split_into_lines() == ['system', 'fake', 'no error', 'boom'], run.output
}

fn test_fastc_interface_dispatch_keeps_invalid_mutability_contracts_rejected() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_interface_invalid_mutability_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	for i, source in [
		r'module first_reader
interface Reader { read() int }
struct Counter { mut: value int }
fn (mut counter Counter) read() int { counter.value++; return counter.value }
pub fn reject() { _ := Reader(Counter{}) }
',
		r'module second_reader
struct Counter { mut: value int }
interface Reader { read(mut total Counter) int }
struct Source {}
fn (source Source) read(total Counter) int { return total.value }
pub fn reject() { _ := Reader(Source{}) }
',
	] {
		name := if i == 0 { 'first_reader' } else { 'second_reader' }
		folder := os.join_path(root, name)
		os.mkdir_all(folder) or { panic(err) }
		os.write_file(os.join_path(folder, 'invalid_${i}.v'), source) or { panic(err) }
	}
	os.write_file(os.join_path(root, 'main.v'), 'module main\nimport first_reader\nimport second_reader\nfn main() { first_reader.reject(); second_reader.reject() }\n') or {
		panic(err)
	}
	ordinary := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'c', '-nocache', '-gc', 'none', '-o',
		os.join_path(root, 'invalid'), root], @VEXEROOT, {
		'VEXE':    @VEXE
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	assert ordinary.exit_code != 0, ordinary.output
	diagnostics := ordinary.output.split_into_lines().filter(it.contains(': error: '))
	for file in ['invalid_0.v', 'invalid_1.v'] {
		assert diagnostics.any(it.contains('${file}:') && it.contains('read')), ordinary.output
	}
	read_only := FastcFunctionSignature{
		parameter_types:      flat.TypeTextList.from_names(['Reader'])
		parameter_mutability: [false]
		return_type:          flat.source_type_id('int')
	}
	mutating := FastcFunctionSignature{
		parameter_types:      flat.TypeTextList.from_names(['Counter*'])
		parameter_mutability: [true]
		return_type:          flat.source_type_id('int')
	}
	assert !fastc_interface_method_signatures_match(read_only, mutating)
	mutable_argument := FastcFunctionSignature{
		parameter_types:      flat.TypeTextList.from_names(['Reader', 'Counter*'])
		parameter_mutability: [true, true]
		return_type:          flat.source_type_id('int')
	}
	read_only_argument := FastcFunctionSignature{
		parameter_types:      flat.TypeTextList.from_names(['Source', 'Counter*'])
		parameter_mutability: [false, false]
		return_type:          flat.source_type_id('int')
	}
	assert !fastc_interface_method_signatures_match(mutable_argument, read_only_argument)
}

fn test_fastc_mutable_interface_accepts_minimal_value_receiver_implementation() {
	mut prefs := pref.new_preferences()
	prefs.building_v = true
	source := generate('module main
interface Worker {
mut:
	work()
}
struct Good {}
fn (good Good) work() {}
fn main() {
	mut worker := Worker(Good{})
	worker.work()
}
', 'mutable_interface_read_only_implementation.v', prefs) or { panic(err) }
	assert source.contains('case __v_typeid_Good: Good_work(*(Good *)value._object); return;'), source
}
