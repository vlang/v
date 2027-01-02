module parser

import v.pref

fn test_formatter_named_struct_fields_span_their_key_tokens() {
	source := 'struct Host { hello int }\nfn main() { h := Host{hello: 42}; _ := Host{...h, hello: 43} }\n'
	for is_fmt in [false, true] {
		mut prefs := pref.new_preferences()
		prefs.is_fmt = is_fmt
		mut p := Parser.new(prefs)
		a := p.parse_text('formatter_struct_field_spans.v', source)
		assert p.diagnostics.len == 0, p.diagnostics.str()
		fields := a.nodes.filter(it.kind == .field_init && it.value == 'hello')
		assert fields.len == 2
		for field in fields {
			assert source[field.pos.offset..field.pos.end] == if is_fmt { 'hello' } else { '}' }
		}
	}
}

struct FormatterSemanticFixture {
	name       string
	source     string
	diagnostic string
}

fn test_formatter_preserves_syntax_without_semantic_diagnostics() {
	expression := '1 + ('.repeat(101) + '1' + ')'.repeat(101)
	cases := [
		FormatterSemanticFixture{
			name:       'formatter_shebang.v'
			source:     'fn main() {}\n#!/usr/bin/env -S v run\n'
			diagnostic: 'a shebang is only valid at the top of the file'
		},
		FormatterSemanticFixture{
			name:       'formatter_embedded_field.v'
			source:     'struct B {}\nstruct A { B; B }\n'
			diagnostic: 'cannot embed `B` more than once'
		},
		FormatterSemanticFixture{
			name:       'formatter_interop.c.v'
			source:     'fn JS.alert()\n'
			diagnostic: 'JS code is not allowed in .c.v files, please move it to a .js.v file'
		},
		FormatterSemanticFixture{
			name:       'formatter_interop.js.v'
			source:     'fn C.alert()\n'
			diagnostic: 'C code is not allowed in .js.v files, please move it to a .c.v file'
		},
		FormatterSemanticFixture{
			name:       'formatter_deep_assignment.v'
			source:     'fn main() { value := ${expression}; _ = value }\n'
			diagnostic: 'expr level > 100'
		},
	]
	mut compiler := Parser.new(pref.new_preferences())
	mut prefs := pref.new_preferences()
	prefs.is_fmt = true
	mut formatter := Parser.new(prefs)
	for fixture in cases {
		start := compiler.diagnostics.len
		compiler.parse_text(fixture.name, fixture.source)
		assert compiler.diagnostics[start..].any(it.message == fixture.diagnostic), '${fixture.name}: ${compiler.diagnostics[start..]}'
		formatter.parse_text(fixture.name, fixture.source)
		assert formatter.diagnostics.len == 0, '${fixture.name}: ${formatter.diagnostics}'
	}
}

fn test_formatter_preserves_declarations_without_semantic_diagnostics() {
	cases := {
		'fn post_declaration() { for i := 0; i < 3; j := 1 { println(j) } }':              'for loop post statement cannot be a variable declaration'
		'fn inclusive_range() { for i in 0 ... 3 { println(i) } }':                        'for loop only supports exclusive (`..`) ranges, not inclusive (`...`)'
		'fn mutable_array_index(values []int) { for mut index, _ in values { index++ } }': 'index of array or key of map cannot be mutated'
		'fn mutable_range_variable() { for mut index in 0 .. 3 { index++ } }':             'variable in range `for` cannot be mut'
		'fn range_index() { for index, value in 0 .. 3 { _ = value } }':                   'cannot declare index variable with range `for`'
		'fn result_array() { values := []!int{}; _ = values }':                            'arrays do not support storing Result values'
		'fn fixed_result_array() { values := [2]!int{}; _ = values }':                     'fixed arrays do not support storing Result values'
		'fn inferred_fixed_result_array() { values := [..]!int[1, 2]; _ = values }':       'fixed arrays do not support storing Result values'
		'fn result_channel() { values := chan !int{}; _ = values }':                       'cannot use chan with Result type'
		'fn fixed_array_length() { values := [2]int{len: 2}; _ = values }':                '`len` and `cap` are invalid attributes for fixed array dimension'
		'fn untyped_channel(ch chan) {}':                                                  '`chan` has no type specified. Use `chan Type` instead of `chan`'
		'fn invalid_generic_return[T](value T) [T] { return value }':                      'invalid generic return, use `T` instead'
		'fn untyped_array(value array) {}':                                                '`array` is an internal type, it cannot be used directly. Use `[]int`, `[]Foo` etc'
		'fn untyped_map(value map) {}':                                                    'cannot use the map type without key and value definition'
		'fn mutable_return() mut int { return 1 }':                                        'cannot use `mut` on fn return type'
		'fn mutable_blank_binding() { mut _ := 1 }':                                       'cannot use `mut` on `_`'
		'fn shared_blank_binding() { shared _ := 1 }':                                     'cannot use `shared` on `_`'
		'fn atomic_blank_binding() { atomic _ := 1 }':                                     'cannot use `atomic` on `_`'
		'fn multiple_assignment_attributes() { mut x := 1; x = 2 @[freed; other] }':       'assignment attributes support at most one argument'
		'fn assignment_attribute_argument() { mut x := 1; x = 2 @[freed: 1] }':            'assignment attribute `freed` does not accept an argument'
		'fn mutable_variadic(mut values ...int) {}':                                       'variadic arguments cannot be `mut`, `shared` or `atomic`'
		'fn shared_variadic(shared values ...int) {}':                                     'variadic arguments cannot be `mut`, `shared` or `atomic`'
		'fn atomic_variadic(atomic values ...int) {}':                                     'variadic arguments cannot be `mut`, `shared` or `atomic`'
		'fn nonfinal_variadic(xs ...int, y int) {}':                                       'cannot use ...(variadic) with non-final parameter xs'
		'type Callback = fn (mut ...int)':                                                 'variadic arguments cannot be `mut`, `shared` or `atomic`'
		'fn runtime_type_check[T]() { if T is int { println(1) } }':                       'use `$if` instead of `if`'
		'interface Reader { read[T](value T) T }':                                         'non-generic interface `Reader` cannot define a generic method'
		'interface RepeatedGenericReader { read[T, T](value T) T }':                       'duplicated generic parameter `T`'
		'fn many[A, B, C, D, E, F, G, H, I, J]() {}':                                      'cannot have more than 9 generic parameters'
		'fn unknown_comptime_kind[T]() { $for field in T.unknown {} }':                    'unknown kind `unknown`, available are: `methods`, `fields`, `values`, `variants`, `attributes` or `params`'
		'fn match_sql_keyword() { match sql { else {} } }':                                'unexpected keyword `sql`, expecting name'
		'fn if_match(value int) { if match value { 0 { true } else { false } } {} }':      'cannot use `match` with `if` statements'
		'fn exclusive_match_range(x int) { match x { 0 .. 3 {} else {} } }':               'match only supports inclusive (`...`) ranges, not exclusive (`..`) '
		'fn nonoptional_if_guard() { if x := 1 { _ = x } }':                               'if guard condition expression is illegal, it should return an Option'
		'fn duplicate_select_else() { select { else {} else {} } }':                       'at most one `else` branch allowed in `select` block'
		'fn intel_on_arm() { asm arm64 intel { nop } }':                                   'the `intel` assembly modifier is only supported for i386 and amd64'
		'fn duplicate_raw() { asm amd64 raw raw { nop } }':                                'duplicate `raw` assembly modifier'
		'fn duplicate_intel() { asm amd64 intel intel { nop } }':                          'duplicate `intel` assembly modifier'
		'fn lock_nop() { asm amd64 { lock nop } }':                                        'The lock prefix cannot be used on this instruction'
		'fn nested_unsafe() { unsafe { unsafe { println(1) } } }':                         'already inside `unsafe` block'
		'fn sql_param(sql int) {}':                                                        'unexpected keyword `sql`, expecting name'
		'fn trailing_sql_param(value, sql int) {}':                                        'unexpected keyword `sql`, expecting name'
		'fn unnamed_param(int) {}':                                                        'functions with type only params can not have bodies'
		'fn missing_capture() { callback := fn [missing] () {}; _ = callback }':           'undefined ident: `missing`'
		'fn conflicting_capture() { x := 1; callback := fn [x] (x int) {} }':              'the parameter name `x` conflicts with the captured value name'
		'@[inline] @[deprecated] fn split_attrs() {}':                                     'multiple attributes should be in the same @[], with ; separators'
		"@[deprecated(msg: 'old', msg: 'new')] fn old() {}":                               'duplicate `msg` argument for `@[deprecated(...)]` attribute'
		"@[export: 'f'] fn f[T](value T) {}":                                              'generic functions cannot be exported'
		"@[export: 'f'] fn C.f()":                                                         'interop function cannot be exported'
		'fn C.foo() {}':                                                                   'interop functions cannot have a body'
		'fn untyped_chan_init() { ch := chan{}; _ = ch }':                                 '`chan` has no type specified. Use `chan Type{}` instead of `chan{}`'
		'fn optional_index(values []?int) ?int { return values[0]? }':                     '`?` for propagating errors from index expressions is no longer supported, use `!` instead of `?`'
		'fn untyped_map_array() { _ := [2]map{} }':                                        'cannot use the map type without key and value definition'
		'fn missing_array_len() { a := []int{init: 1}; _ = a }':                           'cannot use `init` attribute unless `len` attribute is also provided'
		'fn print_void() { println($res()) }':                                             '`println` can not print void expressions'
		"struct AttrHolder { value int @[required] @[json: 'value'] }":                    'multiple attributes should be in the same @[], with ; separators'
		'struct QualifiedFieldHolder { pkg.lower }':                                       'invalid field name'
		'struct MutableFieldHolder { value mut int }':                                     'cannot use `mut` on struct field type'
		'interface Abc { fun(); fun() }':                                                  'duplicate method `fun`'
		'__global int int':                                                                'invalid use of reserved type `int` as a global name'
		'struct Example {}\nfn (value Example) Foo.bar() {}':                              'cannot declare a static function as a receiver method'
		'fn loops(values []int) { val := 1; for val in values { _ = val } }':              'redefinition of value iteration variable `val`, use `for (val in array) {` if you want to check for a condition instead'
		'fn maybe() ?int { return 1 }\nfn main() { x := 1; if x := maybe() { _ = x } }':   'redefinition of `x`'
		'struct Number {}\nfn (n Number) += (other Number) Number { return n }':           'cannot overload `+=`, overload `+` and `+=` will be automatically generated'
		'fn + (a int, b int) int { return a + b }':                                        'cannot use operator overloading with normal functions'
	}
	snippets := cases.keys()
	source := snippets.join('\n') + '\n'
	mut compiler := Parser.new(pref.new_preferences())
	compiler.parse_text('formatter_declarations.v', source)
	mut start_line := 1
	for snippet in snippets {
		expected := cases[snippet]
		end_line := start_line + snippet.count('\n')
		assert compiler.diagnostics.any(it.line >= start_line && it.line <= end_line
			&& it.message == expected), '${snippet}: ${compiler.diagnostics}'
		start_line = end_line + 1
	}

	mut prefs := pref.new_preferences()
	prefs.is_fmt = true
	mut formatter := Parser.new(prefs)
	a := formatter.parse_text('formatter_declarations.v', source)
	assert formatter.diagnostics.len == 0, formatter.diagnostics.str()
	declarations := a.nodes.filter(it.kind in [.fn_decl, .type_decl, .interface_decl, .c_fn_decl,
		.struct_decl, .global_decl])
	// Each fixture line contains one complete declaration.
	lines := source.split_into_lines()
	assert declarations.len == lines.len
	for i, line in lines {
		assert declarations[i].kind == if line.starts_with('type ') {
			.type_decl
		} else if line.starts_with('interface ') {
			.interface_decl
		} else if line.starts_with('struct ') {
			.struct_decl
		} else if line.starts_with('__global ') {
			.global_decl
		} else if line.contains('fn C.') && !line.ends_with('}') {
			.c_fn_decl
		} else {
			.fn_decl
		}, line
	}
}

fn test_sql_blocks_report_the_operators_they_do_not_have() {
	for query, operator in {
		'select from User where !(age == 30)':                  '!'
		'delete from User where paid == !unpaid':               '!'
		'update User set age = ~5 where id == 1':               '~'
		'update User set age = a | b where id == 1':            '|'
		'update User set age = a ^ b where id == 1':            '^'
		'update User set age = a << 1 where id == 1':           '<<'
		'update User set age = a >> 1 where id == 1':           '>>'
		r"select from User where name == 'is ${!unpaid}'":      '!'
		'select from User where name !in names && id !is none': ''
	} {
		mut p := Parser.new(pref.new_preferences())
		p.parse_text('sql_operators.v', 'fn query() { rows := sql db { ${query} }! }')
		if operator == '' {
			assert p.diagnostics.len == 0, '${query}: ${p.diagnostics}'
		} else {
			assert p.diagnostics.any(it.message.starts_with('operator `${operator}` is not supported in SQL expressions')), '${query}: ${p.diagnostics}'
		}
	}
}

fn test_formatter_still_reports_invalid_syntax() {
	mut prefs := pref.new_preferences()
	prefs.is_fmt = true
	mut formatter := Parser.new(prefs)
	formatter.parse_text('formatter_invalid_syntax.v', 'fn main() { value := }\n')
	assert formatter.diagnostics.len > 0
}

fn test_formatter_skips_assembly_backend_compatibility() {
	cases := {
		'asm goto arm64 { nop }':  '`asm goto` is only supported by the C backend'
		'asm amd64 raw { "nop" }': 'the `raw` assembly modifier is only supported by the C backend'
		'asm amd64 intel { nop }': 'the `intel` assembly modifier is only supported by the C backend'
	}
	blocks := cases.keys()
	mut source := ''
	for i, block in blocks {
		source += 'fn check_${i}() { ${block} }\n'
	}
	for backend in ['wasm', 'arm64', 'eval'] {
		mut prefs := pref.new_preferences()
		prefs.backend = backend
		mut compiler := Parser.new(prefs)
		compiler.parse_text('formatter_asm_backend.v', source)
		for i, block in blocks {
			expected := cases[block]
			assert compiler.diagnostics.any(it.line == i + 1 && it.message == expected), '${backend}: ${block}: ${compiler.diagnostics}'
		}

		prefs.is_fmt = true
		mut formatter := Parser.new(prefs)
		formatter.parse_text('formatter_asm_backend.v', source)
		assert formatter.diagnostics.len == 0, '${backend}: ${formatter.diagnostics}'
	}
}

// A range written where a condition is expected reaches C codegen as `while ()`
// unless the parser reports it. Formatting must stay quiet on the same source.
fn test_formatter_preserves_range_condition_semantics() {
	cases := {
		'fn main() { for 0 .. 3 { println(1) } }':                               'range cannot be used as a condition, iterate with `for i in 0 .. 3` instead'
		'fn main() { for (0 .. 3) { println(1) } }':                             'range cannot be used as a condition, iterate with `for i in 0 .. 3` instead'
		'fn main() { if 0 .. 3 { println(1) } }':                                'range cannot be used as a condition, iterate with `for i in 0 .. 3` instead'
		'fn main() { assert 0 .. 3 }':                                           'range cannot be used as a condition, iterate with `for i in 0 .. 3` instead'
		'fn main() { match 0 .. 3 { 1 { println(1) } else { println(2) } } }':   'range cannot be used as a condition, iterate with `for i in 0 .. 3` instead'
		'fn main() { match (0 .. 3) { 1 { println(1) } else { println(2) } } }': 'range cannot be used as a condition, iterate with `for i in 0 .. 3` instead'
	}
	for source, expected in cases {
		mut compiler := Parser.new(pref.new_preferences())
		compiler.parse_text('formatter_range_condition.v', source)
		assert compiler.diagnostics.any(it.message == expected), compiler.diagnostics.str()

		mut prefs := pref.new_preferences()
		prefs.is_fmt = true
		mut formatter := Parser.new(prefs)
		formatter.parse_text('formatter_range_condition.v', source)
		assert formatter.diagnostics.len == 0, formatter.diagnostics.str()
	}
}
