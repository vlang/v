module v

import os
import v.parser
import v.pref
import v.flat

// parse_source parses `src` on its own and returns the flat AST plus the id of
// its trailing `.file` node (the one carrying the top-level declarations).
fn parse_source(name string, src string) (&flat.FlatAst, flat.NodeId) {
	path := os.join_path(os.temp_dir(), 'v_vfmt_${name}_${os.getpid()}.v')
	os.write_file(path, src) or { panic(err) }
	mut prefs := pref.new_preferences()
	prefs.is_fmt = true
	prefs.preserve_comptime_conditionals = true
	prefs.supports_inline_asm = true
	mut p := parser.Parser.new(prefs)
	a := p.parse_file(path)
	os.rm(path) or {}
	mut fid := flat.empty_node
	for id in a.file_node_ids {
		n := a.nodes[id]
		if n.kind == .file && n.children_count > 0 {
			fid = flat.NodeId(id)
		}
	}
	return a, fid
}

// vfmt formats `src` and returns the generated V source.
fn vfmt(name string, src string) string {
	a, fid := parse_source(name, src)
	return format_file(a, fid)
}

fn vfmt_with_options(name string, src string, options FormatOptions) string {
	a, _ := parse_source(name, src)
	return format_with_options(a, options)
}

fn vfmt_file_with_json_migration(path string) string {
	mut prefs := pref.new_preferences()
	prefs.is_fmt = true
	prefs.migrate_json2 = true
	prefs.preserve_comptime_conditionals = true
	prefs.supports_inline_asm = true
	mut p := parser.Parser.new(prefs)
	a := p.parse_file(path)
	return format(a)
}

fn vfmt_with_json_migration(name string, source string) string {
	path := os.join_path(os.temp_dir(), 'v_vfmt_json_${name}_${os.getpid()}.v')
	os.write_file(path, source) or { panic(err) }
	defer {
		os.rm(path) or {}
	}
	return vfmt_file_with_json_migration(path)
}

// reparse_diagnostics reports how many parse diagnostics `src` produces.
fn reparse_diagnostics(name string, src string, user_defines ...string) int {
	path := os.join_path(os.temp_dir(), 'v_vfmt_rp_${name}_${os.getpid()}.v')
	os.write_file(path, src) or { panic(err) }
	mut prefs := pref.new_preferences()
	prefs.user_defines << user_defines
	mut p := parser.Parser.new(prefs)
	p.parse_file(path)
	os.rm(path) or {}
	return p.diagnostics.len
}

fn test_fn_and_method() {
	out := vfmt('method', 'module m\npub fn (mut p Point) inc(dx int) int {\n\tp.n += dx\n\treturn p.n\n}\n')
	assert out == 'module m

pub fn (mut p Point) inc(dx int) int {
	p.n += dx
	return p.n
}
'
}

fn test_formatter_keeps_anon_fn_statements_returning_threads() {
	src := 'fn main() {
	fn () thread (int, int) {
		return spawn pair()
	}().wait()
	fn (x int) thread (int, int) {
		return spawn pair()
	}(1).wait()
}
'
	assert vfmt('anon_fn_thread_return', src) == src
}

fn test_formatter_keeps_the_spacing_of_compile_time_conditions() {
	// `v fmt` wrote `[f32, f64]&& b`, `!( a is f64 )`, `sizeof ( A )` and `[]&& int`.
	source := "module main\n\nfn f[A, B](a A, b B) {\n\t\$if a in [f32, f64] && b !is f32 {\n\t\tprintln(1)\n\t}\n\t\$if !(a is f64) {\n\t\tprintln(2)\n\t}\n\t\$if A is []&&int {\n\t\tprintln(3)\n\t}\n\t\$if A in [f32, f64] || A is int {\n\t\tprintln(4)\n\t}\n\t\$if sizeof(A) == 8 {\n\t\tprintln(5)\n\t}\n\t\$if (a is int) || (a is f64) {\n\t\tprintln(6)\n\t}\n\t\$if A.name == 'f64' {\n\t\tprintln(7)\n\t}\n\t\$if linux && !debug {\n\t\tprintln(8)\n\t}\n\t\$if my_flag ? {\n\t\tprintln(9)\n\t}\n\t\$if a is \$int {\n\t\tprintln(10)\n\t}\n\t\$if A !in [i8, i16] && A is \$int {\n\t\tprintln(11)\n\t}\n\t\$if a is ?int {\n\t\tprintln(12)\n\t}\n\t\$if \$d('mode', 1) == 2 {\n\t\tprintln(13)\n\t}\n\t\$if !(A in [f32, f64]) && (B is int || B is i64) {\n\t\tprintln(14)\n\t}\n\t\$if A is [3]&&int {\n\t\tprintln(15)\n\t}\n}\n\nfn main() {\n\tf(1, 2)\n}\n"
	assert vfmt('comptime_condition_spacing', source) == source
}

fn test_formatter_preserves_comptime_arithmetic_operators() {
	source := "const size = 5\n\nfn main() {\n\t\$if size + 1 == 2 * 3 {\n\t\tprintln('six')\n\t}\n\t\$if size - 1 == 8 / 2 {\n\t\tprintln('four')\n\t}\n\t\$if size == -5 {\n\t\tprintln('negative')\n\t}\n}\n"
	assert vfmt('comptime_arithmetic', source) == source
}

fn test_formatter_preserves_comptime_power_and_nested_signs() {
	source := 'const size = 5\n\nfn main() {\n\t\$if size ** 2 == 25 && size == - -5 {\n\t\tprintln(size)\n\t}\n}\n'
	assert vfmt('comptime_power_signs', source) == source
}

fn test_formatter_keeps_binary_ampersands_after_array_literals() {
	// `v fmt` wrote `assert a == []&&b{} == []`: the `&&` after the `]` was read as the
	// reference prefix of an element type.
	source := 'module main

struct Foo {}

fn takes(value bool) bool {
	return value
}

fn f(a []int, b []int, c bool, n int) bool {
	assert a == [] && b == []
	assert a != [] && b != []
	assert a == [] || b == []
	assert c && a == [] && b == [1]
	if a == [] && c {
		return takes(a == [] && b == [])
	}
	for a == [] && c {
		break
	}
	x := (a == [] && b == [])
	y := [1]! == [n]! && c
	_ = [] & n
	_ = a == [n] & n
	return x && y && a == [] && b == []
}

fn g(n int) {
	_ = []&Foo{}
	_ = []&&Foo{}
	_ = [3]&Foo{}
	_ = [3]&&Foo{}
	_ = [][]&Foo{len: n}
	_ = []&Foo{} == [] && []&&Foo{} == []
}
'
	assert vfmt('array_literal_ampersand', source) == source
	// An operator that is detached on one side only is still an operator for `&&`, and
	// still a reference prefix for `&`.
	out := vfmt('array_literal_ampersand_spacing', 'struct Foo {}\n\nfn f(a []int, c bool) {\n\t_ = a == []&& c\n\t_ = a == [1] &&c\n\t_ = [] &Foo{}\n}\n')
	assert out.contains('\t_ = a == [] && c\n\t_ = a == [1] && c\n\t_ = []&Foo{}\n'), out
}

fn test_formatter_keeps_generic_constraints() {
	// `v fmt` used to delete them: `fn longest[T Named]` became `fn longest[T]`.
	source := 'module m

interface Named {
	name string
}

struct Box[T Named] {
	item T
}

fn longest[T Named](a T, b T) T {
	return a
}

fn (b Box[T]) label() string {
	return b.item.name
}

fn pair[K, V mod.Named](k K, v V) string {
	return v.name
}

struct Host {}

fn (h Host) longest[T Named](a T, b T) T {
	return a
}

fn (b Box[T]) map[U Named](f fn (T) U) U {
	return f(b.item)
}

fn (h &Host) pair[K, V mod.Named](k K, v V) string {
	return v.name
}

pub fn (mut h Host) double[T Number](x T) T {
	return x
}

interface Shelf[T Named] {
	items []T
}

type Picker[T Named] = fn (T) bool

pub type Number = int | i64 | f64

fn double[T Number](x T) T {
	return x
}
'
	assert vfmt('generic_constraints', source) == source
}

fn test_formatter_preserves_contextually_invalid_method_and_range_syntax() {
	for source in [
		'struct Example {}\n\nfn (value Example) Foo.bar() {}\n',
		'struct Example {}\n\nfn (value Example) Foo.@select()\n',
		'fn main() {\n\tfor i in 0 ... 3 { println(i) }\n}\n',
	] {
		formatted := vfmt('contextual_method_range', source)
		assert formatted == source, formatted
		assert vfmt('contextual_method_range_twice', formatted) == formatted
	}
}

fn test_formatter_preserves_interop_receiver_qualifiers() {
	for source in [
		'struct Native {}\n\nfn (value Native) C.foo() {}\n',
		'struct Native {}\n\nfn (value &Native) JS.nested.foo() {}\n',
		'struct C.Native {}\n\nfn (value C.Native) foo() {}\n',
		'struct C.Native {}\n\nfn (value C.Native) C.foo()\n',
	] {
		formatted := vfmt('interop_receiver', source)
		assert formatted == source, formatted
		assert vfmt('interop_receiver_twice', formatted) == formatted
	}
}

fn test_formatter_preserves_operator_method_spacing() {
	source := 'struct Number {\n\tvalue int\n}\n\nfn (a Number) + (b Number) Number {\n\treturn Number{a.value + b.value}\n}\n\nfn (a Number) == (b Number) bool {\n\treturn a.value == b.value\n}\n\nfn (a Number) < (b Number) bool {\n\treturn a.value < b.value\n}\n\nfn (a Number) [] (index int) int {\n\treturn a.value + index\n}\n'
	out := vfmt('operator_method_spacing', source)
	assert out == source, out
	assert reparse_diagnostics('operator_method_spacing_twice', out) == 0
	assert vfmt('operator_method_spacing_twice', out) == out
}

fn test_formatter_preserves_static_associated_function_syntax() {
	source := 'struct Widget {}\n\nfn Widget.make() Widget {\n\treturn Widget{}\n}\n\nstruct Cache__static__State {}\n\nfn Cache__static__State.reset__static__now() {}\n\nfn int.tag() {}\n\nfn int__static__tag__static__3() {}\n'
	out := vfmt('static_associated_function', source)
	assert out == source, out
	assert vfmt('static_associated_function_twice', out) == out
}

fn test_formatter_preserves_static_marker_in_ordinary_function_name() {
	source := 'fn cache__static__reset() {}\n'
	out := vfmt('ordinary_function_with_static_marker', source)
	assert out == source, out
	assert vfmt('ordinary_function_with_static_marker_twice', out) == out
}

fn test_formatter_preserves_blank_lines_between_statements() {
	source := "fn spaced() {\n\tprintln('a')\n\tprintln('b')\n\n\tprintln('c')\n\n\tif true {\n\t\tprintln('d')\n\t}\n\n\tdump('e')\n}\n"
	out := vfmt('statement_blank_lines', source)
	assert out == source, out
	assert vfmt('statement_blank_lines_twice', out) == out
	assert vfmt_with_options('statement_blank_lines_all_files', source, FormatOptions{}) == source
}

fn test_formatter_preserves_top_level_statement_spacing() {
	source := "name := 'Bob'\nage := 20\nif age > 10 {\n\tprintln(name)\n}\n\nprintln(age)\n"
	assert vfmt_with_options('top_level_statement_spacing', source, FormatOptions{}) == source
}

fn test_formatter_groups_consecutive_c_declarations_and_directives() {
	source := 'fn C.first()\nfn C.second()\n\n#flag -lm\n#flag -lpthread\n'
	assert vfmt_with_options('c_declaration_directive_groups', source, FormatOptions{}) == source
}

fn test_formatter_preserves_multiline_empty_structs() {
	source := 'struct Foo {\n}\n\nstruct C.Native {\n}\n'
	assert vfmt_with_options('multiline_empty_structs', source, FormatOptions{}) == source
}

fn test_formatter_preserves_multiline_call_struct_arguments() {
	short_struct := "run(mut app,\n\thost:       '0.0.0.0'\n\tport:       8080\n\tnr_workers: jobs()\n)\n"
	assert vfmt_with_options('multiline_short_struct_call', short_struct,
		FormatOptions{}) == short_struct
	named_argument := "value := encode(Payload{'item'},\n\tescape_unicode: true\n)\n"
	assert vfmt_with_options('multiline_named_argument_call', named_argument,
		FormatOptions{}) == named_argument
	// A line break inside a positional struct literal does not expand the named ones.
	inline_named := "value := encode(Payload{\n\tname: 'item'\n}, escape_unicode: true)\n"
	assert vfmt_with_options('inline_named_after_multiline_struct', inline_named,
		FormatOptions{}) == inline_named
}

fn test_formatter_keeps_named_map_argument_call_inline() {
	// A map literal written as a named argument's value is expanded by the
	// formatter itself, so the first pass must already produce the layout the
	// second pass keeps: the break inside the map must not expand the call.
	source := '@[params]\nstruct Options {\n\theaders bool\n\twidths map[int]int\n}\n\nfn render(n int, opts Options) {}\n\nfn main() {\n\trender(1, headers: false, widths: {0: 1, 1: 2, 2: 2})\n}\n'
	expected := '@[params]\nstruct Options {\n\theaders bool\n\twidths  map[int]int\n}\n\nfn render(n int, opts Options) {}\n\nfn main() {\n\trender(1, headers: false, widths: {\n\t\t0: 1\n\t\t1: 2\n\t\t2: 2\n\t})\n}\n'
	out := vfmt('named_map_argument_call', source)
	assert out == expected, out
	assert vfmt('named_map_argument_call_twice', out) == out
}

fn test_formatter_keeps_generic_anonymous_return_layout() {
	source := 'comptime fn values[T]() type {\n\treturn struct {\n\t\titems []T\n\t}\n}\n'
	out := vfmt('anon_struct_return', source)
	assert out == source, out
}

fn test_formatter_keeps_comptime_fn_syntax() {
	source := 'comptime fn word(bits int) type {\n\treturn u32\n}\n\npub comptime fn twice(x int) int {\n\treturn x * 2\n}\n\n@[inline]\ncomptime fn last[T](a []T) T {\n\treturn a[a.len - 1]\n}\n\ntype Word = \$word(32)\n\nstruct Packet {\n\tdata \$word(64)\n}\n\nconst x = \$twice(3) + \$last[int]([1, 2])\n'
	out := vfmt('comptime_fn_syntax', source)
	assert out == source, out
}

fn test_formatter_rewrites_comptime_attribute_to_keyword() {
	source := '@[comptime]\nfn word() type {\n\treturn u32\n}\n\n@[comptime; inline]\npub fn twice(x int) int {\n\treturn x * 2\n}\n'
	expected := 'comptime fn word() type {\n\treturn u32\n}\n\n@[inline]\npub comptime fn twice(x int) int {\n\treturn x * 2\n}\n'
	out := vfmt('comptime_attribute_to_keyword', source)
	assert out == expected, out
	assert vfmt('comptime_attribute_to_keyword_twice', out) == out
}

fn test_formatter_keeps_anonymous_struct_generic_type_arguments() {
	source := 'fn main() {\n\tb := decode[struct {\n\t\ta string\n\t}](text)!.a\n\t_ = b\n}\n'
	out := vfmt('anon_struct_type_arg', source)
	assert out == source, out
}

fn test_formatter_preserves_gated_slices() {
	source := 'fn slices(body string, items []int, start int, end int) {\n\t_ := body#[start..end]\n\t_ := items#[..end]\n\t_ := items#[start..]\n\t_ := items#[..]\n}\n'
	out := vfmt('gated_slices', source)
	assert out == source, out
	assert vfmt('gated_slices_twice', out) == out
}

fn test_formatter_preserves_mutability_for_each_multi_decl_target() {
	source := 'fn pairs() {\n\tmut first, mut second := 1, 2\n\t_ = first\n\t_ = second\n}\n'
	out := vfmt('multi_decl_mutability', source)
	assert out == source, out
	assert vfmt('multi_decl_mutability_twice', out) == out
}

fn test_formatter_preserves_compact_function_and_expression_bodies() {
	source := 'fn empty() {}\n\nfn comment_only() {\n\t// keep inside\n}\n\nfn compact_expressions() {\n\t_ := if true { 1 } else { 2 }\n\t_ := match 10 {\n\t\t10 { 10 }\n\t\t5 {}\n\t\telse { 2 }\n\t}\n\tmatch 1 {\n\t\telse {\n\t\t\t// keep inside\n\t\t}\n\t}\n}\n'
	out := vfmt('compact_bodies', source)
	assert out == source, out
	assert vfmt('compact_bodies_twice', out) == out
}

fn test_formatter_keeps_line_directives_next_to_the_code_they_locate() {
	source := 'module main

#line 100 "src/app.zbr"
fn helper() int {
	return 5
}

#line 1 \'gen.zbr\' // generated
@[inline]
fn twice(x int) int {
	#line 2
	return x * 2
}

#line 10 "src/app.zbr"

fn main() {
	#line 42 "src/app.zbr"
	x := helper()
	#line 43
	println(twice(x))
}
'
	assert vfmt('line_directive.v', source) == source
	// A directive at the start of a line in a function body is indented like other statements.
	unindented := source.replace('\t#line 42', '#line 42')
	assert vfmt('line_directive.v', unindented) == source
}

fn test_formatter_keeps_single_statement_bodies_written_on_one_line() {
	source := 'struct Point {
	x int
mut:
	y int
}

fn (p &Point) sum() int { return p.x + p.y }

pub fn (mut p Point) set(y int) { p.y = y }

fn first_positive(a []int) int {
	mut total := 0
	for i := 0; i < a.len; i++ { total += a[i] }
	for x in a { if x > 0 { return x } }
	for i, x in a { total += i * x }
	for total > 100 { total /= 2 }
	if total > 10 { return total } else { total = 0 }
	if total < 0 { total = -total }
	cmp := fn (x &int, y &int) int { return *x - *y }
	_ = cmp
	return total
}
'
	out := vfmt('single_statement_bodies', source)
	assert out == source, out
	assert vfmt('single_statement_bodies_twice', out) == out
}

fn test_formatter_expands_single_statement_bodies_that_do_not_fit_one_line() {
	source := "fn expand(a []int, extra_long_argument_name int, another_long_argument_name int) int { return a.len }

fn loops(a []int) {
	for x in a { m := {'k': x} }
	for x in a { if x > 1 { println(x) } else if x > 2 { println(x) } }
	for x in a { // note
		println(x)
	}
	if a.len > 1 { return } else if a.len > 2 { println(a) }
}

fn multi(x int) int {
	return x
}
"
	out := vfmt('expanded_single_statement_bodies', source)
	assert out == "fn expand(a []int, extra_long_argument_name int, another_long_argument_name int) int {
	return a.len
}

fn loops(a []int) {
	for x in a {
		m := {
			'k': x
		}
	}
	for x in a {
		if x > 1 {
			println(x)
		} else if x > 2 {
			println(x)
		}
	}
	for x in a { // note
		println(x)
	}
	if a.len > 1 {
		return
	} else if a.len > 2 {
		println(a)
	}
}

fn multi(x int) int {
	return x
}
", out
	assert vfmt('expanded_single_statement_bodies_twice', out) == out
}

fn test_formatter_measures_formatted_single_statement_bodies_against_the_line_limit() {
	// Every source line is at most 99 columns, but `{return x}` gains two spaces when it is
	// formatted: the bodies that end up over 100 columns are expanded on the first run, not
	// on the second one.
	over, fits := 'o'.repeat(71), 'f'.repeat(70)
	for_in, c_for, lit := 'i'.repeat(66), 'c'.repeat(59), 'l'.repeat(65)
	source := "fn over() string {return '${over}'}

fn fits() string {return '${fits}'}

fn loops() {
	for i in 0 .. 3 {println('${for_in}')}
	for i := 0; i < 3; i++ {println('${c_for}')}
	cb := fn () string {return '${lit}'}
	_ = cb
}
"
	out := vfmt('formatted_single_statement_body_width', source)
	assert out == "fn over() string {
	return '${over}'
}

fn fits() string { return '${fits}' }

fn loops() {
	for i in 0 .. 3 {
		println('${for_in}')
	}
	for i := 0; i < 3; i++ {
		println('${c_for}')
	}
	cb := fn () string {
		return '${lit}'
	}
	_ = cb
}
", out
	assert vfmt('formatted_single_statement_body_width_twice', out) == out
}

fn test_formatter_measures_formatted_compact_if_branches_against_the_line_limit() {
	// As for function and loop bodies, `{return x}` and `{'x'}` gain two spaces each: the
	// branches that end up over 100 columns are expanded on the first run.
	over, fits := 'o'.repeat(79), 'f'.repeat(78)
	expr_over, expr_fits := 'e'.repeat(71), 'v'.repeat(68)
	source := "fn branches(c bool) string {
	if c {return '${over}'}
	if c {return '${fits}'}
	s := if c {'${expr_over}'} else {''}
	t := if c {'${expr_fits}'} else {''}
	return s + t
}
"
	out := vfmt('formatted_compact_if_width', source)
	assert out == "fn branches(c bool) string {
	if c {
		return '${over}'
	}
	if c { return '${fits}' }
	s := if c {
		'${expr_over}'
	} else {
		''
	}
	t := if c { '${expr_fits}' } else { '' }
	return s + t
}
", out
	assert vfmt('formatted_compact_if_width_twice', out) == out
}

fn test_formatter_expands_single_statement_bodies_with_multi_statement_or_blocks() {
	source := "fn h() ?int { return 1 }

fn first() int { return h() or { println('none') 0 } }

fn second() int { return h() or { 0 } }

fn loops(a []int) {
	for x in a { _ = h() or { println(x) continue } }
	if a.len > 0 { _ = h() or { println(a) return } }
	cb := fn () int { return h() or { println('none') 0 } }
	_ = cb
}
"
	out := vfmt('multi_statement_or_block_bodies', source)
	assert out == "fn h() ?int { return 1 }

fn first() int {
	return h() or {
		println('none')
		0
	}
}

fn second() int { return h() or { 0 } }

fn loops(a []int) {
	for x in a {
		_ = h() or {
			println(x)
			continue
		}
	}
	if a.len > 0 {
		_ = h() or {
			println(a)
			return
		}
	}
	cb := fn () int {
		return h() or {
			println('none')
			0
		}
	}
	_ = cb
}
", out
	assert vfmt('multi_statement_or_block_bodies_twice', out) == out
}

fn test_formatter_keeps_trailing_array_comments_inside_literal() {
	source := 'fn array_comments() {\n\t_ := [\n\t\t// before\n\t\t6,\n\t\t// after\n\t]\n\t_ := [\n\t\t7, // inline after\n\t]\n}\n'
	out := vfmt('trailing_array_comments', source)
	assert out == source, out
	assert vfmt('trailing_array_comments_twice', out) == out
}

fn test_formatter_keeps_trailing_block_and_struct_update_comments_inside() {
	source := "struct Item {\n\tvalue int\n}\n\nfn comment_boundaries() {\n\t{\n\t\tprintln('first')\n\t\t// trailing block\n\t}\n\t{\n\t\tprintln('second')\n\n\t\t// trailing after blank\n\t}\n\titem := Item{}\n\t_ := Item{\n\t\t...item // inline spread\n\t\t// trailing spread\n\t}\n\t_ := Item{\n\t\t...item\n\t\tvalue: 1\n\t\t// trailing field\n\t}\n}\n"
	out := vfmt('trailing_block_update_comments', source)
	assert out == source, out
	assert vfmt('trailing_block_update_comments_twice', out) == out
}

fn test_formatter_leaves_no_space_between_an_operator_and_a_comment_line() {
	source := 'fn both(a bool, b bool) bool {\n\treturn a &&\n\t\t// the other one\n\t\tb\n}\n'
	out := vfmt('comment_after_operator', source)
	assert out.contains('&&\n'), out
	assert !out.contains(' \n'), out
	assert vfmt('comment_after_operator_twice', out) == out
}

fn test_formatter_preserves_unsafe_and_defer_source_layout() {
	source := 'fn foo() {}\n\nfn block_layouts() {\n\tunsafe { 6 }\n\tunsafe {}\n\tunsafe {\n\t}\n\tx := unsafe {\n\t\t5\n\t}\n\ty := unsafe { 7 }\n\tdefer {}\n\tdefer { foo() }\n\tdefer {\n\t\tfoo()\n\t}\n\t_ = x\n\t_ = y\n}\n'
	out := vfmt('unsafe_defer_layout', source)
	assert out == source, out
	assert vfmt('unsafe_defer_layout_twice', out) == out
}

fn test_formatter_keeps_anon_fn_body_statements_expanded_inside_init() {
	// Regression: an anonymous fn used as a struct init field value kept the
	// `in_init` flag set while emitting its body, collapsing the body statements
	// (and any nested `or {}` block) onto a single line, e.g.
	// `c := codem := msg_ = c_ = m}`, which broke compilation.
	source := 'struct Events {\n\ton_error fn (code int, msg string)\n\ton_close fn (id int)\n}\n\nstruct Registry {\nmut:\n\tclosed bool\n}\n\nfn (r &Registry) find(id int) ?int {\n\treturn id\n}\n\nfn handlers() {\n\tmut reg := Registry{}\n\te := Events{\n\t\ton_error: fn (code int, msg string) {\n\t\t\tc := code\n\t\t\tm := msg\n\t\t\t_ = c\n\t\t\t_ = m\n\t\t}\n\t\ton_close: fn (id int) {\n\t\t\tn := reg.find(id) or { return }\n\t\t\t_ = n\n\t\t}\n\t}\n\t_ = e\n\t_ = reg\n}\n'
	out := vfmt('anon_fn_body_inside_init', source)
	assert out == source, out
	assert vfmt('anon_fn_body_inside_init_twice', out) == out
}

fn test_formatter_preserves_compact_empty_literals_and_declarations() {
	source := 'interface Compact {}\n\nstruct Between {}\n\ninterface Expanded {\n}\n\nenum CompactEnum {}\n\nstruct Between2 {}\n\nenum ExpandedEnum {\n}\n\nfn literal_layouts() {\n\tcompact := fn (_s string) {}\n\texpanded := fn (_s string) {\n\t}\n\t_ = compact\n\t_ = expanded\n}\n'
	out := vfmt('compact_empty_literals_declarations', source)
	assert out == source, out
	assert vfmt('compact_empty_literals_declarations_twice', out) == out
}

fn test_formatter_preserves_loop_labels_debugger_and_enum_groups() {
	source := 'enum Grouped {\n\taa = 1\n\tbbb\n\n\tcccc  = 5\n\tddddd = 10\n\n\t// final group\n\tee  = 20\n\tfff = 30\n}\n\nfn labelled_debugger() {\n\tL1: for {\n\t\t\$dbg;\n\t\tbreak L1\n\t}\n}\n'
	out := vfmt('loop_label_debugger_enum_groups', source)
	assert out == source, out
	assert vfmt('loop_label_debugger_enum_groups_twice', out) == out
}

fn test_formatter_splits_enum_value_alignment_at_standalone_comments() {
	source := 'pub enum Grouped as u8 {
	s = 0
	// long is an enum field
	long = 1
	x = 2
	// another group
	// with two comments
	a = 3
	bb = 4
	/* block comment
	separates groups */
	long_name = 5
	c = 6

	d = 7
	ee = 8
}
'
	expected := 'pub enum Grouped as u8 {
	s = 0
	// long is an enum field
	long = 1
	x    = 2
	// another group
	// with two comments
	a  = 3
	bb = 4
	/* block comment
	separates groups */
	long_name = 5
	c         = 6

	d  = 7
	ee = 8
}
'
	for newline in ['\n', '\r\n'] {
		out := vfmt('enum_comment_alignment_groups', source.replace('\n', newline))
		assert out == expected, out
		assert vfmt('enum_comment_alignment_groups_twice', out) == out
	}
}

fn test_formatter_keeps_enum_alignment_across_trailing_comments() {
	source := 'enum Trailing {
	a = 1 // trailing comment
	long_name = 2
	bb = 3 /* trailing block comment
	continued */
	c = 4
	implicit_member_with_a_long_name
	d = 5 /* inline block comment */
	ee = 6
}
'
	expected := 'enum Trailing {
	a         = 1 // trailing comment
	long_name = 2
	bb        = 3 /* trailing block comment
	continued */
	c         = 4
	implicit_member_with_a_long_name
	d         = 5 /* inline block comment */
	ee        = 6
}
'
	out := vfmt('enum_trailing_comment_alignment', source)
	assert out == expected, out
	assert vfmt('enum_trailing_comment_alignment_twice', out) == out
}

fn test_formatter_preserves_or_block_layout_and_lock_comments() {
	source := "fn block_boundaries() {\n\tempty_or_block() or {}\n\tempty_or_block() or {\n\t}\n\tfn_with_option() or { return }\n\tfn_with_option() or {\n\t\treturn\n\t}\n\tlock value {\n\t\tprintln('inside')\n\t\t// trailing lock\n\t}\n\tlock value {\n\t\t// comment only\n\t}\n}\n"
	out := vfmt('or_layout_lock_comments', source)
	assert out == source, out
	assert vfmt('or_layout_lock_comments_twice', out) == out
}

fn test_formatter_keeps_trailing_loop_comments_inside_body() {
	source := "fn loop_comments(items []int) {\n\tfor {\n\t\tprintln('regular')\n\t\t// trailing regular\n\t}\n\tfor {\n\t\t// comment-only regular\n\t}\n\tfor i := 0; i < 1; i++ {\n\t\tprintln(i)\n\t\t// trailing C-style\n\t}\n\tfor item in items {\n\t\tprintln(item)\n\t\t// trailing for-in\n\t}\n\tfor _ in items {\n\t\t// comment-only for-in\n\t}\n}\n"
	out := vfmt('trailing_loop_comments', source)
	assert out == source, out
	assert vfmt('trailing_loop_comments_twice', out) == out
}

fn test_formatter_keeps_loop_header_comments_after_the_opening_brace() {
	source := 'fn copy_range(items []int, start int, end int) {\n\tfor i in start .. end { // copy selected items\n\t\tprintln(items[i])\n\t}\n\tfor item in items { // copy every item\n\t\tprintln(item)\n\t}\n\tfor i := 0; i < end; i++ { // C-style loop\n\t\tprintln(i)\n\t}\n\tfor start < end { // conditional loop\n\t\tbreak\n\t}\n}\n'
	out := vfmt('loop_header_comments', source)
	assert out == source, out
	assert reparse_diagnostics('loop_header_comments_twice', out) == 0
	assert vfmt('loop_header_comments_twice', out) == out
}

fn test_formatter_keeps_trailing_comptime_for_comments_inside_body() {
	source := 'fn comptime_loop_comments[T]() {\n\t\$for field in T.fields {\n\t\tprintln(field.name)\n\t\t// trailing comptime loop\n\t}\n\t\$for method in T.methods {\n\t\t// comment-only comptime loop\n\t}\n}\n'
	out := vfmt('trailing_comptime_for_comments', source)
	assert out == source, out
	assert vfmt('trailing_comptime_for_comments_twice', out) == out
}

fn test_formatter_rewrites_c_string_selectors_by_backend() {
	source := "fn string_selector() {\n\ts := 'abc'.str\n}\n"
	c_expected := "fn string_selector() {\n\ts := c'abc'\n}\n"
	c_out := vfmt('c_string_selector', source)
	assert c_out == c_expected, c_out
	assert vfmt('c_string_selector_twice', c_out) == c_out
	for backend in ['js', 'js_node', 'js_browser', 'js_freestanding'] {
		js_out := vfmt_with_options('${backend}_string_selector', source, FormatOptions{
			backend: backend
		})
		assert js_out == source, '${backend}: ${js_out}'
		assert vfmt_with_options('${backend}_string_selector_twice', js_out, FormatOptions{
			backend: backend
		}) == js_out
	}
}

fn test_formatter_preserves_aggregate_member_blank_lines() {
	source := 'struct Grouped {\n\ta int\n\n\tbb string\n\tcc bool\n}\n\ninterface Contract {\n\ta int\n\n\tbb string\n\n\tfirst()\n\tsecond()\n}\n'
	out := vfmt('aggregate_member_blank_lines', source)
	assert out == source, out
	assert vfmt('aggregate_member_blank_lines_twice', out) == out
}

fn test_formatter_keeps_blank_lines_between_consecutive_enums() {
	source := 'enum First {\n\tone\n}\n\nenum Second {\n\ttwo\n}\n'
	out := vfmt('consecutive_enum_blank_lines', source)
	assert out == source, out
	assert vfmt('consecutive_enum_blank_lines_twice', out) == out
}

fn test_formatter_keeps_trailing_positional_struct_init_comments_inside() {
	source := 'struct Pair {\n\tfirst  int\n\tsecond int\n}\n\nfn positional() {\n\t_ := Pair{\n\t\t1,\n\t\t2,\n\t\t// trailing positional\n\t}\n}\n'
	expected := 'struct Pair {\n\tfirst  int\n\tsecond int\n}\n\nfn positional() {\n\t_ := Pair{1, 2,\n\t\t// trailing positional\n\t}\n}\n'
	out := vfmt('trailing_positional_struct_init_comment', source)
	assert out == expected, out
	assert vfmt('trailing_positional_struct_init_comment_twice', out) == out
}

fn test_formatter_preserves_compact_struct_updates() {
	source := 'struct Position {\n\tpos int\n\tlen int\n}\n\nfn compact(field Position, name_len int) {\n\t_ := Position{ ...field }\n\t_ := Position{ ...field, len: name_len }\n}\n'
	out := vfmt('compact_struct_updates', source)
	assert out == source, out
	assert vfmt('compact_struct_updates_twice', out) == out
}

fn test_formatter_expands_grouped_consts_and_keeps_trailing_global_comments_inside() {
	source := 'const (\n\t// first docs\n\tfirst = 1\n\tsecond = 2\n)\n\npub const (\n\tthird = 3\n)\n\n__global (\n\tvalue = 4\n\t// trailing global\n)\n'
	expected := '// first docs\nconst first = 1\nconst second = 2\n\npub const third = 3\n\n__global (\n\tvalue = 4\n\t// trailing global\n)\n'
	out := vfmt('grouped_consts_trailing_global_comment', source)
	assert out == expected, out
	second := vfmt('grouped_consts_trailing_global_comment_twice', out)
	assert second == out, second
}

fn test_formatter_keeps_trailing_array_initializer_comments_inside() {
	source := 'fn f() {\n\ta := []int{len: 1\n\t\t/* trailing initializer */\n\t}\n\t_ = a\n}\n'
	out := vfmt('trailing_array_initializer_comment', source)
	assert out == source, out
	assert vfmt('trailing_array_initializer_comment_twice', out) == out
}

// A `const` with a trailing `//` comment used to emit an extra newline after the
// comment, so every `v fmt -w` pass added one more blank line after it.
fn test_formatter_keeps_consts_adjacent_after_trailing_comment() {
	source := 'const first = u64(0x06)\nconst second = u64(0x08) // low 3 bits\nconst third = u64(0x10)\n\nconst fourth = 1 // spaced out\n\nconst fifth = 2\n\nfn main() {}\n'
	out := vfmt('const_trailing_comment_blank_lines', source)
	assert out == source, out
	assert vfmt('const_trailing_comment_blank_lines_twice', out) == out
}

fn test_formatter_keeps_type_constants() {
	source := 'struct User {}\n\npub const User.max_age = 150\nconst User.twice = User.max_age * 2\n\nconst User.hint int\n\nfn main() {\n\tprintln(User.twice)\n\tages := [User.max_age]int{}\n\tmatch ages.len {\n\t\tUser.max_age {}\n\t\telse {}\n\t}\n}\n'
	out := vfmt('type_constants', source)
	assert out == source, out
}

fn test_formatter_keeps_singleton_grouped_const_comments_before_declaration() {
	source := 'const (\n\t// only docs\n\tonly = 1\n)\n'
	expected := '// only docs\nconst only = 1\n'
	out := vfmt('singleton_grouped_const_comment', source)
	assert out == expected, out
	assert vfmt('singleton_grouped_const_comment_twice', out) == out
}

fn test_formatter_preserves_declaration_attribute_groups() {
	source := "@[deprecated: 'use bar() instead']\n@[foo: bar]\n@[if debug; inline]\nfn keep_attributes() {}\n\n@[deprecated(msg: 'use foo_v2() instead', after: '2026-06-01')]\n@[inline]\nfn call_syntax() {}\n\n@[inline]\n@[export: 'symbol']\n@[unsafe]\n@[tom: 'jerry']\nfn normalized() {}\n"
	expected := "@[deprecated: 'use bar() instead']\n@[foo: bar]\n@[if debug; inline]\nfn keep_attributes() {}\n\n@[deprecated(msg: 'use foo_v2() instead', after: '2026-06-01')]\n@[inline]\nfn call_syntax() {}\n\n@[export: 'symbol']\n@[tom: 'jerry']\n@[inline; unsafe]\nfn normalized() {}\n"
	out := vfmt('declaration_attribute_groups', source)
	assert out == expected, out
	assert vfmt('declaration_attribute_groups_twice', out) == out
}

fn test_formatter_keeps_module_qualified_attribute_names() {
	// A module-qualified custom attribute name (`@[mod.Tag]`, vlang/rfcs#35)
	// is one name, so the formatter must not split it back into `mod` and
	// `Tag` at declaration, field, or enum-value level.
	source := "module main\n\n@[mod.Skip]\nstruct Dotted {\n\tfield string @[mod.Other; mod.Tag: 'x']\n\tplain string @[mod.Third]\n}\n\nenum Level {\n\tone  @[mod.Fourth: 'y']\n\ttwo  @[mod.Fifth]\n}\n\nfn main() {}\n"
	out := vfmt('module_qualified_attribute_names', source)
	assert out == source, out
	assert vfmt('module_qualified_attribute_names_twice', out) == out
}

fn test_formatter_keeps_repeatable_attribute_order() {
	source := "@[left.Flag(param: 'first', default_value: true)]
@[inline]
@[right.Flag(param: 'second', default_value: false)]
fn separate() {}

@[Flag(param: 'first', default_value: true); inline; Flag(param: 'second', default_value: false)]
fn combined() {}
"
	formatted := vfmt('repeatable_attribute_order', source)
	assert formatted == source, formatted
	assert vfmt('repeatable_attribute_order_twice', formatted) == formatted
}

// A field attribute written with call syntax (`@[Range(min: 1, max: 10)]`) carries
// several arguments in one attribute. The formatter used to flatten it into
// `@[Range; Range_min: 1; Range_max: 10]`, which the compiler then rejects with
// `-W`/`-prod` as unknown attributes.
fn test_formatter_keeps_multi_argument_field_attributes() {
	source := "struct Config {\n\tport int @[Range(min: 1, max: 65535)]\n}\n\nstruct Named {\n\tname string @[json(name: 'user_name'); required]\n}\n"
	out := vfmt('multi_argument_field_attributes', source)
	assert out == source, out
	assert vfmt('multi_argument_field_attributes_twice', out) == out
}

// Input that already uses the flattened form must keep formatting as it is.
fn test_formatter_keeps_flattened_field_attributes() {
	source := 'struct Config {\n\tport int @[Range; Range_min: 1; Range_max: 65535]\n}\n'
	out := vfmt('flattened_field_attributes', source)
	assert out == source, out
	assert vfmt('flattened_field_attributes_twice', out) == out
}

fn test_formatter_keeps_comptime_branch_and_selective_import_comments_inside() {
	source := "import sample {\n\tOne,\n\tTwo,\n\t// trailing import\n}\n\n\$if linux {\n\tprintln('first')\n\t// trailing first\n} \$else \$if windows {\n\t// comment-only second\n} \$else {\n\tprintln('last')\n\t// trailing last\n}\n"
	out := vfmt('comptime_branch_selective_import_comments', source)
	assert out == source, out
	assert vfmt('comptime_branch_selective_import_comments_twice', out) == out
}

fn test_formatter_keeps_trailing_interface_comments_inside_body() {
	source := 'interface Speaker {
	// first
	speak() string
	// last
}
'
	out := vfmt('interface_trailing_comment', source)
	assert out == source, out
	assert vfmt('interface_trailing_comment_twice', out) == out
}

fn test_formatter_preserves_multiline_strings_and_trailing_struct_comments() {
	source := "const text = 'first\nsecond\nthird'\n\nstruct User {\n\tname string\n\t// trailing one\n\t// trailing two\n}\n"
	out := vfmt('multiline_string_struct_comments', source)
	assert out == source, out
	assert vfmt('multiline_string_struct_comments_twice', out) == out
}

fn test_formatter_preserves_declaration_list_layout() {
	input := 'fn wrapped(first_parameter string,\n\tsecond_parameter int, third_parameter bool) {\n\tprintln(first_parameter)\n}\n\ntype Long = FirstVeryLongVariant | SecondVeryLongVariant | ThirdVeryLongVariant | FourthVeryLongVariant | FifthVeryLongVariant\n\ntype Commented = First // first\n\t| Second\n\t// disabled\n\t| Third\n\nenum Code {\n\ta = 1\n\tlong_name = 2\n\t// trailing\n}\n'
	expected := 'fn wrapped(first_parameter string,\n\tsecond_parameter int, third_parameter bool) {\n\tprintln(first_parameter)\n}\n\ntype Long = FirstVeryLongVariant\n\t| SecondVeryLongVariant\n\t| ThirdVeryLongVariant\n\t| FourthVeryLongVariant\n\t| FifthVeryLongVariant\n\ntype Commented = First // first\n\t| Second\n\t// disabled\n\t| Third\n\nenum Code {\n\ta         = 1\n\tlong_name = 2\n\t// trailing\n}\n'
	out := vfmt('declaration_list_layout', input)
	assert out == expected, out
	assert vfmt('declaration_list_layout_twice', out) == out
}

fn test_formatter_keeps_comments_inside_fn_literals() {
	source := "fn main() {\n\tcomment_only := fn () {\n\t\t// only comment\n\t}\n\twith_statement := fn () {\n\t\tprintln('inside')\n\t\t// trailing comment\n\t}\n\t_ = comment_only\n\t_ = with_statement\n}\n"
	out := vfmt('fn_literal_comments', source)
	assert out == source, out
	assert vfmt('fn_literal_comments_twice', out) == out
}

fn test_struct_access_sections() {
	out := vfmt('struct', 'struct Point {\n\tid int\npub mut:\n\tx int\n\ty int = 3\n}\n')
	assert out == 'struct Point {
	id int
pub mut:
	x int
	y int = 3
}
'
}

fn test_formatter_preserves_selective_import_layout() {
	source := 'import math { max, min }
import os {
	file_ext,
	user_os,
}
'
	out := vfmt('selective_import_layout', source)
	assert out == source, out
	assert vfmt('selective_import_layout_twice', out) == out
}

fn test_formatter_aligns_aggregate_fields() {
	source := 'interface Hex {
	a     int
	ab    int
	abc   int
	abcd  int
	abcde int
mut:
	aaaaaaaaaaaaaaaaaa string
	b                  f64
}

struct Hex2 {
	a     int
	ab    int
	abc   int
	abcd  int
	abcde int
}
'
	out := vfmt('aggregate_field_alignment', source)
	assert out == source, out
	assert vfmt('aggregate_field_alignment_twice', out) == out
}

fn test_formatter_preserves_global_struct_sections() {
	source := 'struct State {
	local int
__global:
	shared_value int
}
'
	out := vfmt('global_struct_section', source)
	assert out.contains('__global:\n\tshared_value int'), out
	assert !out.contains('pub mut:'), out
	assert vfmt('global_struct_section_twice', out) == out
}

fn test_formatter_normalizes_legacy_const_decl_assign() {
	out := vfmt('legacy_const_decl_assign', 'const answer := 42\n')
	assert out == 'const answer = 42\n', out
	assert vfmt('legacy_const_decl_assign_twice', out) == out
}

fn test_formatter_honors_new_int_option() {
	c_source := 'module main

fn C.abc(a int, b []int, foreign C.int, foreign_values []C.int) int

fn C.foreign(value C.int) C.int

fn abc(a int) int
'
	c_out := vfmt_with_options('new_int_c_decl', c_source, is_new_int: true)
	assert c_out.contains('fn C.abc(a i32, b []i32, foreign C.int, foreign_values []C.int) i32'), c_out
	assert c_out.contains('fn C.foreign(value C.int) C.int'), c_out
	assert !c_out.contains('C.i32'), c_out
	assert c_out.contains('fn abc(a int) int'), c_out

	translated_source := '@[translated]
module translated

fn convert(value int) int {
	return int(value)
}
'
	translated_out := vfmt_with_options('new_int_translated', translated_source, is_new_int: true)
	assert translated_out.contains('fn convert(value i32) i32'), translated_out
	assert translated_out.contains('return i32(value)'), translated_out
}

fn test_formatter_preserves_function_exit_defer() {
	source := "fn cleanup() {\n\tdefer\n\t(fn)\n\t{\n\t\tprintln('done')\n\t}\n\tprintln('after')\n}\n"
	expected := "fn cleanup() {\n\tdefer(fn) {\n\t\tprintln('done')\n\t}\n\tprintln('after')\n}\n"
	out := vfmt('function_exit_defer', source)
	assert out == expected, out
	assert vfmt('function_exit_defer_twice', out) == out
}

fn test_formatter_reescapes_control_bytes() {
	source := "fn main() {\n\tprint('\\a\\b\\f\\v\\x01\\x1b\\x7f')\n}\n"
	out := vfmt('escaped_control_bytes', source)
	assert out == source, out
	assert vfmt('escaped_control_bytes_twice', out) == out
}

fn test_formatter_does_not_import_lexical_binders() {
	source := 'struct Item {\n\tname string\n}\n\nfn scan(items []Item, ch chan Item) {\n\tfor flag in items {\n\t\tprintln(flag.name)\n\t}\n\tselect {\n\t\ttime := <-ch {\n\t\t\tprintln(time.name)\n\t\t}\n\t}\n}\n\nfn fields[T]() {\n\t\$for json in T.fields {\n\t\tprintln(json.name)\n\t}\n}\n'
	out := vfmt('lexical_binder_imports', source)
	assert !out.contains('import flag'), out
	assert !out.contains('import time'), out
	assert !out.contains('import json'), out
	assert vfmt('lexical_binder_imports_twice', out) == out
}

fn test_formatter_uses_relocated_vlib_for_implied_imports() ! {
	root := os.join_path(os.vtmp_dir(), 'vfmt_relocated_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'vlib', 'relocatedmod'))!
	previous := os.getenv_opt('VEXE')
	defer {
		if old := previous {
			os.setenv('VEXE', old, true)
		} else {
			os.unsetenv('VEXE')
		}
		os.rmdir_all(root) or {}
	}
	os.setenv('VEXE', os.join_path(root, 'v'), true)
	source := 'fn main() {\n\trelocatedmod.run()\n\tprintln(time.now())\n}\n'
	out := vfmt('relocated_import', source)
	assert out.contains('import relocatedmod'), out
	assert !out.contains('import time'), out
	os.mkdir(os.join_path(root, 'vlib', 'time'))!
	assert vfmt('relocated_time', source).contains('import time')
}

fn test_formatter_resolves_implied_imports_in_selector_scope() {
	source := 'struct Clock {\n\tnow int\n}\n\nfn shadow(time Clock) {\n\tprintln(time.now)\n}\n\nfn use_module() {\n\tprintln(time.now())\n}\n'
	out := vfmt('scope_aware_implied_import', source)
	assert out.contains('import time'), out
	assert out.contains('fn shadow(time Clock)'), out
	assert out.contains('println(time.now)'), out
	assert out.contains('println(time.now())'), out
	assert vfmt('scope_aware_implied_import_twice', out) == out
}

fn test_formatter_does_not_infer_imports_for_translated_selectors() {
	// A translated project declares its C globals in another source file.
	// `trace.x` must keep referring to that global, not the vlib trace module.
	source := '@[translated]\nmodule main\n\nimport os\n\nfn read_value() int {\n\treturn trace.x + os.args.len\n}\n'
	out := vfmt('translated_global_selector', source)
	assert out.count('import os') == 1, out
	assert !out.contains('import trace'), out
	assert out.contains('trace.x + os.args.len'), out
	assert vfmt('translated_global_selector_twice', out) == out
	// Ordinary V files retain the existing implied-import behavior.
	native := vfmt('native_global_selector', source.replace('@[translated]\n', ''))
	assert native.contains('import trace'), native
}

fn test_formatter_does_not_duplicate_a_conditional_import() {
	source := 'module builtin\n\n\$if !nofloat ? {\n\timport strconv\n}\n\nfn format_float(x f64) string {\n\treturn strconv.f64_to_str_l(x)\n}\n'
	out := vfmt('conditional_implied_import', source)
	assert out == source, out
	assert out.count('import strconv') == 1
	assert vfmt('conditional_implied_import_twice', out) == out
}

fn test_formatter_preserves_isreftype_spelling() {
	source := 'fn check[T](value T) {\n\t_ = isreftype(T)\n\t_ = isreftype[T]()\n\t_ = isreftype(value)\n\t_ = isreftype(sizeof(T))\n}\n'
	out := vfmt('isreftype_spelling', source)
	assert !out.contains('__v_isreftype'), out
	assert out.contains('isreftype(T)'), out
	assert out.contains('isreftype[T]()'), out
	assert out.contains('isreftype(value)'), out
	assert out.contains('isreftype(sizeof(T))'), out
	assert vfmt('isreftype_spelling_twice', out) == out
}

fn test_formatter_preserves_anonymous_aggregate_types() {
	source := "struct Holder {\n\titem []struct {\n\t\t// keep anonymous field comment\n\t\tfoo string\n\t}\n\tchoice union { number int }\n}\n\nfn accept(value struct{ foo string }) {\n\tprintln(value.foo)\n}\n\nfn main() {\n\taccept(struct { foo: 'ok' })\n}\n"
	out := vfmt('anonymous_aggregate_types', source)
	assert !out.contains('AnonStruct_'), out
	assert !out.contains('AnonUnion_'), out
	assert out.contains('item   []struct {'), out
	assert out.count('// keep anonymous field comment') == 1, out
	assert out.contains('choice union { number int }'), out
	assert out.contains('value struct{ foo string }'), out
	assert out.contains("accept(struct { foo: 'ok' })"), out
	assert vfmt('anonymous_aggregate_types_twice', out) == out
}

fn test_formatter_preserves_anonymous_union_literals() {
	source := 'struct Box {\n\tvalue union { number int }\n}\n\nfn main() {\n\t_ = Box{ value: union { number: 42 } }\n}\n'
	out := vfmt('anonymous_union_literal', source)
	assert out.contains('union { number: 42 }'), out
	assert !out.contains('AnonUnion_'), out
	assert vfmt('anonymous_union_literal_twice', out) == out
}

fn test_formatter_fixes_indented_anonymous_union() {
	source := 'struct LaborUnion {\n\trespect_workers bool\n\tcontent         union {\nworkers []string\n\t}\n}\n'
	out := vfmt('indented_union', source)
	expected := 'struct LaborUnion {\n\trespect_workers bool\n\tcontent         union {\n\t\tworkers []string\n\t}\n}\n'
	assert out == expected, out
	assert vfmt('indented_union_twice', out) == out
}

fn test_formatter_indents_nested_anonymous_aggregates() {
	source := 'struct Holder {\nitem union {\nrecord struct {\nvalue int\n}\nother int\n}\n}\n'
	out := vfmt('nested_anonymous_aggregates', source)
	expected := 'struct Holder {\n\titem union {\n\t\trecord struct {\n\t\t\tvalue int\n\t\t}\n\t\tother int\n\t}\n}\n'
	assert out == expected, out
	assert vfmt('nested_anonymous_aggregates_twice', out) == out
}

fn test_formatter_preserves_anonymous_aggregate_literal_and_comment_continuations() {
	source := "struct Holder {\nitem struct {\ntext string = 'first {\n  second }\nthird'\n/* comment {\n  preserved }\n*/\n\ncount int\n}\n}\n"
	out := vfmt('anonymous_aggregate_continuations', source)
	assert out.contains("'first {\n  second }\nthird'"), out
	assert out.contains('\t\t/* comment {\n  preserved }\n*/\n\n\t\tcount int'), out
	assert !out.contains('\n\t\t\n'), out
	assert vfmt('anonymous_aggregate_continuations_twice', out) == out
}

fn test_formatter_indents_anonymous_aggregate_access_sections() {
	source := 'struct Holder {\nitem union {\npub:\nvalue int\nmut :\nother int\nmodule:\nprivate_value int\npub  mut:\nmutable_value int\npub module_mut :\nlegacy_value int\n}\n}\n'
	out := vfmt('anonymous_aggregate_access_sections', source)
	expected := 'struct Holder {\n\titem union {\n\tpub:\n\t\tvalue int\n\tmut :\n\t\tother int\n\tmodule:\n\t\tprivate_value int\n\tpub  mut:\n\t\tmutable_value int\n\tpub module_mut :\n\t\tlegacy_value int\n\t}\n}\n'
	assert out == expected, out
	assert vfmt('anonymous_aggregate_access_sections_twice', out) == out
}

fn test_formatter_preserves_mutable_match_subjects() {
	source := 'fn update(mut value int) {\n\tmatch mut value {\n\t\tint {\n\t\t\tvalue++\n\t\t}\n\t}\n}\n'
	out := vfmt('mutable_match_subject', source)
	assert out.contains('match mut value {'), out
	assert vfmt('mutable_match_subject_twice', out) == out
}

// The parser marks only the leftmost ident of `mut a.b` / `mut a[0]` as mutable, so the
// formatter must follow the selector/index chain or it silently drops the `mut` and turns
// the smartcast immutable (`nd.child.n = 2` then fails to compile).
fn test_formatter_preserves_mut_on_selector_and_index_smartcasts() {
	source := 'fn b(mut nd Node, mut arr []E) {\n\tif mut nd.child is A {\n\t\tnd.child.n = 2\n\t}\n\tif mut nd.child !is B {\n\t\tnd.child.n = 2\n\t}\n\tif mut arr[0] is A {\n\t\tarr[0].n = 2\n\t}\n\tmatch mut nd.child {\n\t\tA {\n\t\t\tnd.child.n = 3\n\t\t}\n\t\tB {}\n\t}\n\tmatch mut nd.a.b.c {\n\t\tA {\n\t\t\tnd.a.b.c.n = 3\n\t\t}\n\t\tB {}\n\t}\n}\n'
	out := vfmt('mut_selector_smartcast', source)
	assert out.contains('if mut nd.child is A {'), out
	assert out.contains('if mut nd.child !is B {'), out
	assert out.contains('if mut arr[0] is A {'), out
	assert out.contains('match mut nd.child {'), out
	assert out.contains('match mut nd.a.b.c {'), out
	assert vfmt('mut_selector_smartcast_twice', out) == out
}

// An `is` / `!is` / `!in` condition used to get a point span on the token after it (the
// `{`), so the block's trailing comment looked like it trailed the condition and was
// hoisted in front of the brace, which then no longer re-parsed the same way.
fn test_formatter_keeps_trailing_brace_comment_after_type_check_conditions() {
	source := "type S = int | string\n\nfn f(mut s S, name string) {\n\tif mut s is int { // is cmt\n\t\tprintln(s)\n\t}\n\tif s !is int { // not is cmt\n\t\tprintln(s)\n\t}\n\tif name !in [\n\t\t'aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa',\n\t\t'b',\n\t] { // not in cmt\n\t\tprintln(name)\n\t}\n\tif 1 !in 0 .. 3 { // range cmt\n\t\tprintln(name)\n\t}\n}\n"
	out := vfmt('type_check_brace_comment', source)
	assert out.contains('if mut s is int { // is cmt\n'), out
	assert out.contains('if s !is int { // not is cmt\n'), out
	assert out.contains('] { // not in cmt\n'), out
	assert out.contains('if 1 !in 0 .. 3 { // range cmt\n'), out
	assert vfmt('type_check_brace_comment_twice', out) == out
}

// A comment between `}` and `else if` used to be emitted as a leading comment on the
// condition after `} else if ` was already written, leaving that line with a trailing
// space (`v fmt -verify` accepts it, `v vet` rejects it). It stays on its own line.
fn test_formatter_keeps_comment_between_brace_and_else_if_clean() {
	source := 'fn f(name string, x int) {\n\tif x == 1 {\n\t\tprintln(1)\n\t}\n\t// pick the other branch\n\telse if !name.contains(".") {\n\t\tprintln(2)\n\t}\n\tif x == 2 {\n\t\tprintln(3)\n\t}\n\t// plain else\n\telse {\n\t\tprintln(4)\n\t}\n\tif x == 3 {\n\t\tprintln(5)\n\t} // trailing on brace\n\telse {\n\t\tprintln(6)\n\t}\n}\n'
	out := vfmt('comment_between_brace_and_else_if', source)
	assert !out.split_into_lines().any(it.ends_with(' ') || it.ends_with('\t')), out
	assert out.contains("\t}\n\t// pick the other branch\n\telse if !name.contains('.') {\n"), out
	assert out.contains('\t}\n\t// plain else\n\telse {\n'), out
	assert out.contains('\t} // trailing on brace\n\telse {\n'), out
	assert vfmt('comment_between_brace_and_else_if_twice', out) == out
}

// A whole-string field attribute must keep its quotes: `@[C\x5cnD]` is not valid syntax.
fn test_formatter_keeps_quotes_on_string_field_attributes() {
	source := "struct AttrHazardStruct {\n\ta int @[mytag: 'A\\x5cnB']\n\tb int @['C\\x5cnD']\n}\n"
	out := vfmt('string_field_attributes', source)
	assert out.contains("a int @[mytag: 'A\\x5cnB']"), out
	assert out.contains("b int @['C\\x5cnD']"), out
	assert vfmt('string_field_attributes_twice', out) == out
}

fn test_formatter_accepts_remaining_repository_syntax() {
	source := "module main\n\nimport underscore as _abc\n\nfn accepts[T]() bool { return true }\n\nfn check() {\n\tassert kind == .fn\n\tassert accepts[atomic fn (int) int]()\n\tassert sizeof(`€`) == 4\n\tassert sizeof(c'hello') == 6\n\tassert sizeof(r'hello') > 0\n}\n"
	out := vfmt('remaining_repository_syntax', source)
	assert out.contains('import underscore as _abc'), out
	assert out.contains('assert kind == .fn'), out
	assert out.contains('accepts[atomic fn (int) int]()'), out
	assert out.contains('sizeof(`€`)'), out
	assert out.contains("sizeof(c'hello')"), out
	assert out.contains("sizeof(r'hello')"), out
	assert vfmt('remaining_repository_syntax_twice', out) == out
}

fn test_attributes_and_pub() {
	out := vfmt('attrs', '@[heap]\npub struct Foo {\n\tx int\n}\n')
	assert out.starts_with('@[heap]\npub struct Foo {')
}

fn test_enum_and_types() {
	out := vfmt('enum', 'pub enum Color as u8 {\n\tred = 1\n\tgreen\n}\n\ntype MyInt = int\ntype Sum = Foo | Bar\n')
	assert out.contains('enum Color as u8 {')
	assert out.contains('red = 1')
	assert out.contains('type MyInt = int')
	assert out.contains('type Sum = Foo | Bar')
}

fn test_control_flow() {
	out := vfmt('flow', 'fn f(xs []int) {
	for i, x in xs {
		if x > 0 {
			println(x)
		} else {
			continue
		}
	}
	for j := 0; j < 3; j++ {
	}
}
')
	assert out.contains('for i, x in xs {')
	// C-style loop var must not gain a spurious `mut`
	assert out.contains('for j := 0; j < 3; j++ {')
	assert !out.contains('for mut j := 0')
	assert out.contains('} else {')
}

fn test_match() {
	out := vfmt('match', 'fn f(x int) string {\n\treturn match x {\n\t\t1, 2 { "a" }\n\t\telse { "b" }\n\t}\n}\n')
	assert out.contains('match x {')
	assert out.contains('1, 2 {')
	assert out.contains('else {')
}

fn test_string_escaping() {
	// Preserve a valid literal `$` spelling and an interpolation spelling.
	out := vfmt('stresc', "fn f() {\n\ta := 'price: \$5'\n\tb := '\${x}y'\n}\n")
	assert out.contains("'price: \$5'"), out
	assert out.contains("'\${x}y'"), out
}

fn test_c_string_escaping() {
	source := 'fn f() {\n\tmessage := c"Unknown game version \'%s\'"\n\tquoted := c\'He said "it\\\'s done"\'\n}\n'
	out := vfmt('c_string_escaping', source)
	assert out.contains('message := c"Unknown game version \'%s\'"'), out
	assert out.contains('quoted := c\'He said "it\\\'s done"\''), out
	assert vfmt('c_string_escaping_twice', out) == out
}

fn test_rune_literal_escaping() {
	source := 'fn f() {\n\tprintln(`\\n`)\n\tprintln(`\\``)\n}\n'
	out := vfmt('rune_literal_escaping', source)
	assert out == source, out
	assert escape_string('\n', `\``) == '\\n'
	assert escape_string('`', `\``) == '\\`'
	assert vfmt('rune_literal_escaping_twice', out) == out
}

fn test_formatter_preserves_source_only_syntax() {
	out := vfmt('source_only', '// docs\nfn f() {\n\tx := c\' \'\n\ty := r"raw \\\\ text"\n\t\$if windows {\n\t\tprintln(\'windows\')\n\t} \$else {\n\t\tprintln(\'other\')\n\t}\n\tasm amd64 {\n\t\tnop\n\t}\n\tprintln(@FN) // inline\n\t_ = x\n\t_ = y\n}\n')
	assert out.starts_with('// docs\nfn f() {'), out
	assert out.contains("x := c' '"), out
	assert out.contains('y := r"raw \\\\ text"'), out
	assert out.contains('\$if windows {'), out
	assert out.contains("println('windows')"), out
	assert out.contains("println('other')"), out
	assert out.contains('asm amd64 {\n\t\tnop\n\t}'), out
	assert out.contains('println(@FN) // inline'), out
}

fn test_formatter_preserves_comptime_calls_attributes_and_volatile_fields() {
	out := vfmt('more_source_only', "@[if missing_flag ?]\nfn guarded() {\n\ta := \$embed_file('./missing.txt')\n\tb := \$env('VFMT_SECRET')\n\tc := \$tmpl('./missing.html')\n\tprintln(@FILE)\n\t_ = a\n\t_ = b\n\t_ = c\n}\n\nstruct Counter {\n\tvolatile value u64\n}\n\nfn main() {\n\tmut volatile counter := u64(0)\n\t_ = counter\n}\n")
	assert out.contains('@[if missing_flag ?]'), out
	assert out.contains("\$embed_file('./missing.txt')"), out
	assert out.contains("\$env('VFMT_SECRET')"), out
	assert out.contains("\$tmpl('./missing.html')"), out
	assert out.contains('println(@FILE)'), out
	assert out.contains('volatile value u64'), out
	assert out.contains('mut volatile counter := u64(0)'), out
	assert vfmt('more_source_only_twice', out) == out
}

// `volatile` on a global is what keeps memory the bootloader or the hardware
// writes from being optimised away, so the formatter must not drop it: rewriting
// the declaration without it produces a different program from the same source.
fn test_formatter_preserves_volatile_globals() {
	grouped := '__global (
	volatile base_revision = u64(2)
	plain_counter = u64(0)
)
'
	grouped_out := vfmt('volatile_global_grouped', grouped)
	assert grouped_out.contains('volatile base_revision = u64(2)'), grouped_out
	assert !grouped_out.contains('volatile plain_counter'), grouped_out
	assert vfmt('volatile_global_grouped_twice', grouped_out) == grouped_out

	ungrouped := '__global volatile ticks = u64(3)\n'
	ungrouped_out := vfmt('volatile_global_ungrouped', ungrouped)
	assert ungrouped_out.contains('volatile ticks = u64(3)'), ungrouped_out
	assert vfmt('volatile_global_ungrouped_twice', ungrouped_out) == ungrouped_out

	// A `const` global keeps its qualifier, and the two do not borrow each
	// other's.
	both := '__global (
	const fixed_limit = u64(8)
	volatile live_counter = u64(0)
)
'
	both_out := vfmt('volatile_and_const_globals', both)
	// The qualifier widens the declaration head, so the values align past it.
	assert both_out.contains('const fixed_limit '), both_out
	assert both_out.contains('volatile live_counter = u64(0)'), both_out
	assert !both_out.contains('const volatile'), both_out
	assert !both_out.contains('volatile fixed_limit'), both_out
	assert vfmt('volatile_and_const_globals_twice', both_out) == both_out
}

fn test_formatter_preserves_fixed_array_literal_prefixes() {
	out := vfmt('fixed_array_literal_prefixes', 'fn main() {\n\ta := [4]f32[1, 2, 3, 4]\n\tb := [..]f32[1, 2, 3, 4]\n\t_ = a\n\t_ = b\n}\n')
	assert out.contains('a := [4]f32[1, 2, 3, 4]'), out
	assert out.contains('b := [..]f32[1, 2, 3, 4]\n'), out
}

fn test_formatter_preserves_and_wraps_array_layout() {
	vertical := 'fn f() {
	values := [
		[1, 2],
		[3, 4],
	]
	_ = values
}
'
	vertical_out := vfmt('vertical_array_layout', vertical)
	assert vertical_out == vertical, vertical_out

	wrapped_source := "const supported_platforms = ['windows', 'macos', 'linux', 'freebsd', 'openbsd', 'netbsd', 'dragonfly', 'android', 'js', 'solaris', 'haiku']\n"
	wrapped := vfmt('wrapped_array_layout', wrapped_source)
	assert wrapped.contains("'netbsd', 'dragonfly',\n\t'android', 'js'"), wrapped
	assert vfmt('wrapped_array_layout_twice', wrapped) == wrapped
}

fn test_formatter_preserves_multiline_map_layout() {
	source := "numbers := {'one': 1, 'twentytwo': 22}\n"
	out := vfmt('multiline_map_layout', source)
	assert out == "numbers := {\n\t'one':       1\n\t'twentytwo': 22\n}\n", out
	assert vfmt('multiline_map_layout_twice', out) == out

	unicode := vfmt('unicode_map_alignment', "values := {'ß': 1, 'abc': 2}\n")
	assert unicode.contains("\t'ß':   1\n\t'abc': 2"), unicode

	comments := "fn f() {
	values := {
		'a': 1 // after
		// between
		'b': 2
		// post
	}
}
"
	assert vfmt('map_comments', comments) == comments
}

fn test_formatter_keeps_comments_inside_construct_boundaries() {
	source := 'struct Foo {
	value int
}

fn comments(base Foo, condition bool) {
	updated := Foo{
		// before
		...base // after
	}
	empty := Foo{
		// inside struct init
	}
	values := [
		// inside array
	]
	if condition {
		// inside branch
	} else {
		// inside else branch
	}
	_ = updated
	_ = empty
	_ = values
}

fn only_comments() {
	// abc
}
'
	out := vfmt('construct_comment_boundaries', source)
	assert out == source, out
	assert vfmt('construct_comment_boundaries_twice', out) == out
}

fn test_formatter_emits_comments_before_struct_init_field_names() {
	source := 'struct Config {
	one int
	two int
}

fn config() Config {
	return Config{
		// before one
		one: 1 // after one

		// before two
		two: 2 // after two
	}
}
'
	out := vfmt('struct_init_field_comments', source)
	assert out == source, out
	assert vfmt('struct_init_field_comments_twice', out) == out
}

fn test_formatter_preserves_three_value_if_guard_bindings() {
	source := "fn create() ?(int, string, bool) {
	return 5, 'value', true
}

fn check() {
	if mut r1, mut r2, r3 := create() {
		_ = r1
		_ = r2
		_ = r3
	}
}
"
	out := vfmt('three_value_if_guard', source)
	assert out == source, out
	assert vfmt('three_value_if_guard_twice', out) == out
}

fn test_formatter_preserves_mut_if_guard_binding() {
	source := 'struct Item {
mut:
	value int
}

struct Holder {
mut:
	items map[u32]&Item
}

fn (mut holder Holder) update(id u32) {
	if mut item := holder.items[id] {
		item.value++
	}
}
'
	out := vfmt('mut_if_guard_binding', source)
	assert out == source, out
	assert vfmt('mut_if_guard_binding_twice', out) == out
}

fn test_formatter_keeps_or_block_leading_comment_inside_block() {
	source := 'fn read_frame() ?int {
	return 1
}

fn process() {
	frame := read_frame() or {
		// Treat a clean transport close as end of session.
		return
	}
	println(frame)
}
'
	out := vfmt('or_block_leading_comment', source)
	assert out == source, out
	assert vfmt('or_block_leading_comment_twice', out) == out
}

fn test_formatter_retains_expanded_call_argument_layout() {
	source := 'fn many(a int, b int, c int) int {
	return a + b + c
}

fn configure(config Config) {
}

fn calls() {
	x := many(
		1,
		// before two
		2, 3, // after three
	)
	configure(
		// before one
		one: 1 // after one
		two: 2
	)
	_ = x
}
'
	out := vfmt('expanded_call_arguments', source)
	assert out == source, out
	assert vfmt('expanded_call_arguments_twice', out) == out
}

fn test_formatter_expands_long_single_line_named_call_arguments() {
	source := "fn calls() {\n\tbar_func(x: 'a very long content should cause vfmt to use multiple lines instead of one.', y: 123456789)\n}\n"
	expected := "fn calls() {\n\tbar_func(\n\t\tx: 'a very long content should cause vfmt to use multiple lines instead of one.'\n\t\ty: 123456789\n\t)\n}\n"
	out := vfmt('long_single_line_named_call_arguments', source)
	assert out == expected, out
	assert vfmt('long_single_line_named_call_arguments_twice', out) == out
}

fn test_formatter_removes_redundant_parentheses() {
	source := 'fn predicate(char int) bool {\n\treturn (char >= 65 && char <= 90)\n}\n\nfn checks() {\n\tx := 3\n\t_ := &(((x)))\n\t_, _ := (((22 > 11))), (43 > 22)\n\t_ := ((10 + 11))\n\t_ := (cond1 && cond2) || (single_ident)\n\t_ := (\n\t\t// keep grouping\n\t\tx\n\t)\n\tassert (((((1 + 2) == 3))))\n\tassert (((true)))\n}\n'
	expected := 'fn predicate(char int) bool {\n\treturn char >= 65 && char <= 90\n}\n\nfn checks() {\n\tx := 3\n\t_ := &x\n\t_, _ := (22 > 11), (43 > 22)\n\t_ := (10 + 11)\n\t_ := (cond1 && cond2) || single_ident\n\t_ := (\n\t\t// keep grouping\n\t\tx\n\t)\n\tassert (1 + 2) == 3\n\tassert true\n}\n'
	out := vfmt('redundant_parentheses', source)
	assert out == expected, out
	assert vfmt('redundant_parentheses_twice', out) == out
}

fn test_formatter_emits_hash_directive_attributes() {
	source := '@[use_once] #include "header.h"
@[custom_tag; use_once] #flag -I @VMODROOT/c
'
	expected := '@[use_once]
#include "header.h"

@[custom_tag; use_once]
#flag -I @VMODROOT/c
'
	out := vfmt('hash_directive_attributes', source)
	assert out == expected, out
	assert vfmt('hash_directive_attributes_twice', out) == out
}

fn test_formatter_preserves_boolean_compound_assignment_spelling() {
	source := 'fn update() {
	mut flag := true
	flag ||= false
	flag &&= true
	mut flags := [true]
	flags[0] ||= false
	flags[0] &&= true
	mut bits := 1
	bits |= 2
	bits &= 1
}
'
	out := vfmt('boolean_compound_assignments', source)
	assert out == source, out
	assert vfmt('boolean_compound_assignments_twice', out) == out
}

fn test_formatter_preserves_capture_and_shared_parameter_qualifiers() {
	out := vfmt('capture_and_shared_qualifiers', 'struct St {}\n\nfn (shared receiver St) use(shared value St) {}\n\nfn consume[T](value T) {}\n\nfn main() {\n\tatomic counter := 0\n\tcallback := fn [mut item, atomic counter, shared state] () {}\n\tconsume[[]int]([]int{})\n\t_ = callback\n}\n')
	assert out.contains('fn (shared receiver St) use(shared value St)'), out
	assert out.contains('atomic counter := 0'), out
	assert out.contains('fn [mut item, atomic counter, shared state] ()'), out
	assert out.contains('consume[[]int]([]int{})'), out
	assert vfmt('capture_and_shared_qualifiers_twice', out) == out
}

fn test_formatter_preserves_atomic_parameter_qualifiers() {
	source := 'fn update(atomic value u64) {\n\t_ = value\n}\n'
	out := vfmt('atomic_parameter_qualifier', source)
	assert out == source, out
	assert vfmt('atomic_parameter_qualifier_twice', out) == out
}

fn test_formatter_preserves_comment_only_files() {
	source := '/*\nmodule acommentedmodule\n*/\n'
	out := vfmt_with_options('comment_only_file', source, FormatOptions{})
	assert out == source, out
	assert vfmt_with_options('comment_only_file_twice', out, FormatOptions{}) == out
}

fn test_formatter_preserves_comptime_match() {
	source := "\$match @OS {\n\t'linux' {\n\t\tconst platform = 'linux'\n\t}\n\t\$else {\n\t\tconst platform = 'other'\n\t}\n}\n\nfn main() {\n\tvalue := \$match @OS {\n\t\t'linux' { 'linux' }\n\t\t\$else { 'other' }\n\t}\n\t_ = value\n}\n"
	out := vfmt('comptime_match', source)
	assert out.count('\$match @OS') == 2, out
	assert out.contains("const platform = 'linux'"), out
	assert out.contains("const platform = 'other'"), out
	assert vfmt('comptime_match_twice', out) == out
}

fn test_formatter_preserves_inclusive_match_ranges() {
	source := "fn classify(value int) string {\n\treturn match value {\n\t\t32...126 { 'printable' }\n\t\telse { 'other' }\n\t}\n}\n"
	out := vfmt('inclusive_match_range', source)
	assert out.contains('32...126 {'), out
	assert !out.contains('32 .. 126'), out
	assert vfmt('inclusive_match_range_twice', out) == out
}

fn test_formatter_preserves_lifetime_annotations() {
	source := "interface Reader {\n\tread['a](value &'a string) &'a string\n}\n\nstruct Borrowed['a, T] {\n\tvalue &'a T\n}\n\nfn Borrowed.new['a, T](value &'a T) Borrowed['a, T] {\n\treturn Borrowed['a, T]{\n\t\tvalue: value\n\t}\n}\n\nfn (borrowed &'a Borrowed['a, T]) get['a]() &'a T {\n\treturn borrowed.value\n}\n"
	out := vfmt('lifetime_annotations', source)
	assert out.contains("read['a](value &'a string) &'a string"), out
	assert out.contains("struct Borrowed['a, T]"), out
	assert out.contains("value &'a T"), out
	assert out.contains("fn Borrowed.new['a, T](value &'a T) Borrowed['a, T]"), out
	assert out.contains("return Borrowed['a, T]{"), out
	assert out.contains("fn (borrowed &'a Borrowed['a, T]) get['a]() &'a T"), out
	assert vfmt('lifetime_annotations_twice', out) == out
}

fn test_formatter_distinguishes_logical_and_from_double_reference_lifetimes() {
	source := "fn yes() bool {
	return true
}

fn deref['a](p &&'a int) int {
	return unsafe { **p }
}

interface Reader {
	first() int
	second['a](p &'a int) &'a int
}

const enabled_by_default = true

struct Holder['a] {
	active bool =
		enabled_by_default && 'a b'.contains('b')
	grouped bool = (yes()
		&& 'grouped value'.contains('value'))
	nested []bool = [(yes()
		&& 'nested value'.contains('value'))]
	value && 'a int
	label string = '+'
}

fn main() {
	p := ['a b', 'c d']
	assert 'a b' in p && 'c d' in p
	assert p.len > 0 && 'c d' in p
	println('+')
}
"
	assert reparse_diagnostics('logical_and_lifetime_source', source, 'ownership') == 0
	out := vfmt('logical_and_lifetime', source)
	assert out.contains("'a b' in p && 'c d' in p"), out
	assert out.contains("p.len > 0 && 'c d' in p"), out
	assert out.contains("enabled_by_default && 'a b'.contains('b')"), out
	assert out.contains("'grouped value'.contains('value')"), out
	assert out.contains("'nested value'.contains('value')"), out
	assert out.contains("second['a](p &'a int) &'a int"), out
	assert out.replace(' ', '').contains("value&&'aint"), out
	assert out.replace(' ', '').contains("p&&'aint"), out
	assert reparse_diagnostics('logical_and_lifetime_formatted', out, 'ownership') == 0, out
	assert vfmt('logical_and_lifetime_twice', out) == out
}

fn test_formatter_preserves_modified_and_grouped_double_reference_fields() {
	fields := ['pub value', 'mut value', 'pub mut value', 'pub module_mut value', 'x, y', 'pub mut x, y',
		'pub: x, y']
	for i, field in fields {
		source := "struct Holder['a] {\n\t${field} &&'a int\n\tlabel string = '+'\n}\n"
		name := 'modified_double_reference_${i}'
		assert reparse_diagnostics(name, source, 'ownership') == 0, source
		out := vfmt(name, source)
		last_field := if field.contains(',') { 'y' } else { 'value' }
		assert out.replace(' ', '').replace('\t', '').contains("${last_field}&&'aint"), out
		assert out.contains("'+'"), out
		assert reparse_diagnostics(name + '_formatted', out, 'ownership') == 0, out
		assert vfmt(name + '_twice', out) == out
	}
}

fn test_formatter_preserves_lifetimes_inside_interpolation() {
	source := 'struct Slot[\'a] {\n\tvalue int\n}\n\nfn main() {\n\tprintln("prefix \${Slot[\'a]{value: 7}.value} suffix")\n}\n'
	assert reparse_diagnostics('lifetime_interpolation_source', source, 'ownership') == 0
	out := vfmt('lifetime_interpolation', source)
	assert out.contains("Slot['a]{ value: 7 }.value"), out
	assert out.contains('prefix ') && out.contains(' suffix'), out
	// Normalizing the outer quotes must not turn the inner lifetime into a string opener.
	assert reparse_diagnostics('lifetime_interpolation_formatted', out, 'ownership') == 0, out
	assert vfmt('lifetime_interpolation_twice', out) == out
}

fn test_formatter_ignores_vfmt_directives_inside_strings() {
	out := vfmt('vfmt_directives_in_strings', "fn main(){\n\toff := '// vfmt off'\n\ton := '// vfmt on'\n\tprintln(off + on)\n}\n\nfn format_me(){println('yes')}\n")
	assert out.contains("off := '// vfmt off'"), out
	assert out.contains("on := '// vfmt on'"), out
	assert out.contains("fn format_me() { println('yes') }"), out
}

fn test_formatter_preserves_go_legacy_dollar_builtins_and_bodyless_functions() {
	bodyless := vfmt('bodyless_functions', 'fn plain(value uint) uint\nfn C.c_call(value int) int\nfn JS.js_call(value int) int\n')
	assert bodyless.contains('fn plain(value uint) uint'), bodyless
	assert bodyless.contains('fn C.c_call(value int) int'), bodyless
	assert bodyless.contains('fn JS.js_call(value int) int'), bodyless
	assert !bodyless.contains('fn C.plain'), bodyless
	assert vfmt('bodyless_functions_twice', bodyless) == bodyless

	concurrency := vfmt('go_and_spawn', 'fn work() {}\n\nfn main() {\n\tgo work()\n\tspawn work()\n}\n')
	assert concurrency.contains('go work()'), concurrency
	assert concurrency.contains('spawn work()'), concurrency
	assert vfmt('go_and_spawn_twice', concurrency) == concurrency

	dollar := vfmt('legacy_dollar_builtins', "fn main() {\n\t// vfmt off\n\tn := 1\n\tassert \$typeof(n).name == 'int'\n\tassert \$sizeof(n) > 0\n\tassert !\$isreftype[int]()\n\tassert \$dump(n) == n\n\t// vfmt on\n}\n")
	assert dollar.contains('\$typeof(n).name'), dollar
	assert dollar.contains('\$sizeof(n)'), dollar
	assert dollar.contains('\$isreftype[int]()'), dollar
	assert dollar.contains('\$dump(n)'), dollar
	assert dollar.ends_with('\t// vfmt on\n}\n'), dollar
	assert vfmt('legacy_dollar_builtins_twice', dollar) == dollar
}

fn test_formatter_preserves_mixed_lock_modes() {
	source := 'struct St {}

fn f(shared a St, shared b St, shared c St) {
	rlock a; lock b; rlock c {
		println(1)
	}
}
'
	out := vfmt('mixed_lock_modes', source)
	assert out.contains('lock b; rlock a, c {'), out
	assert vfmt('mixed_lock_modes_twice', out) == out
}

fn test_json_migration_rejects_declaration_collisions() {
	const_source := 'import json

const json2 = 1

fn f() {
	println(json.encode(1))
}
'
	const_out := vfmt_with_json_migration('const_collision', const_source)
	assert const_out.contains('import json\n'), const_out
	assert const_out.contains('json.encode('), const_out
	assert !const_out.contains('import json2'), const_out

	global_source := 'import json

__global (
	json2 = 1
)

fn f() {
	println(json.encode(1))
}
'
	global_out := vfmt_with_json_migration('global_collision', global_source)
	assert global_out.contains('import json\n'), global_out
	assert global_out.contains('json.encode('), global_out
	assert !global_out.contains('import json2'), global_out

	fn_source := 'import json

fn json2() {}

fn f() {
	println(json.encode(1))
}
'
	fn_out := vfmt_with_json_migration('function_collision', fn_source)
	assert fn_out.contains('import json\n'), fn_out
	assert fn_out.contains('json.encode('), fn_out
	assert !fn_out.contains('import json2'), fn_out
}

fn test_json_migration_rejects_declaration_collisions_in_comptime_branches() {
	declarations := {
		'const':    'const json2 = 1'
		'global':   '__global json2 = 1'
		'function': 'fn json2() {}'
	}
	for name, declaration in declarations {
		source := 'import json

\$if custom ? {
	${declaration}
}

fn f() {
	println(json.encode(1))
}
'
		out := vfmt_with_json_migration('comptime_${name}_collision', source)
		assert out.contains('import json\n'), out
		assert out.contains('json.encode('), out
		assert !out.contains('import json2'), out
		assert vfmt_with_json_migration('comptime_${name}_collision_twice', out) == out
	}
}

fn test_json_migration_rejects_aliased_qualifier_local_collisions() {
	source := 'import json
import json2 as j2

struct Foo {}

fn already_new() {
	println(j2.encode(1))
}

fn encode_legacy() string {
	j2 := Foo{}
	return json.encode(j2)
}
'
	out := vfmt_with_json_migration('aliased_qualifier_local_collision', source)
	assert out.contains('import json\n'), out
	assert out.contains('import json2 as j2'), out
	assert out.contains('j2 := Foo{}'), out
	assert out.contains('return json.encode(j2)'), out
	assert !out.contains('return j2.encode(j2'), out
	assert vfmt_with_json_migration('aliased_qualifier_local_collision_twice', out) == out
}

fn test_json_migration_skips_vfmt_disabled_regions() {
	source := 'import json

fn f() {
	// vfmt off
	println(json.encode(1))
	// vfmt on
}
'
	out := vfmt_with_json_migration('disabled_json_migration', source)
	assert out.contains('import json\n'), out
	assert out.contains('json.encode(1)'), out
	assert !out.contains('import json2'), out
	assert !out.contains('json2.encode'), out
	assert vfmt_with_json_migration('disabled_json_migration_twice', out) == out
}

fn test_formatter_expands_grouped_const_fields_with_comments() {
	source := 'const (
	// pi documents pi
	pi = 3.14
	// phi documents phi
	phi = 1.618
)
'
	out := vfmt('grouped_const_comments', source)
	assert out.contains('// pi documents pi\nconst pi = 3.14'), out
	assert out.contains('// phi documents phi\nconst phi = 1.618'), out
	assert !out.contains('const ('), out
	assert !out.contains('pi =\n'), out
	second := vfmt('grouped_const_comments_twice', out)
	assert second == out, second
}

fn test_formatter_preserves_typed_map_entries_and_typeof_array_init() {
	map_source := "fn f() {\n\tm := map[string]int{'a': 1}\n\tprintln(m)\n}\n"
	map_out := vfmt('typed_map_entries', map_source)
	assert map_out.contains("map[string]int{\n\t\t'a': 1\n\t}"), map_out
	assert vfmt('typed_map_entries_twice', map_out) == map_out

	array_source := 'fn f() {
	fixed := [1, 2, 3]!
	dyn := []typeof(fixed[0]){}
	println(dyn)
}
'
	array_out := vfmt('typeof_array_init', array_source)
	assert array_out.contains('[]typeof(fixed[0]){}'), array_out
	assert vfmt('typeof_array_init_twice', array_out) == array_out
}

fn test_formatter_rewrites_legacy_it_only_in_array_init_expression() {
	source := 'fn f() {
	it := 3
	a := []int{len: it, cap: it + 1, init: it}
	println(a)
}
'
	out := vfmt('array_init_legacy_it_scope', source)
	assert out.contains('[]int{len: it, cap: it + 1, init: index}'), out
	assert vfmt('array_init_legacy_it_scope_twice', out) == out
}

fn test_formatter_preserves_multi_variable_c_style_loop_headers() {
	source := 'fn f() {
	L4: for a, b := 0, 10; a < 4; a++, b-- {
		if a < 2 {
			continue L4
		}
		break L4
	}
}
'
	out := vfmt('multi_variable_c_style_loop', source)
	assert out.contains('L4: for a, b := 0, 10; a < 4; a++, b-- {'), out
	assert !out.contains('\n\t{\n\t\tmut a, b := 0, 10'), out
	assert vfmt('multi_variable_c_style_loop_twice', out) == out
}

fn test_formatter_preserves_postfix_assignment_attributes() {
	source := 'fn f() {
	x := [1, 2, 3] @[freed]
	unsafe {
		x.free()
	}
}
'
	out := vfmt('postfix_assignment_attribute', source)
	assert out.contains('x := [1, 2, 3] @[freed]'), out
	assert vfmt('postfix_assignment_attribute_twice', out) == out
}

fn test_formatter_preserves_branch_prediction_builtins() {
	source := 'fn f(value int) bool {
	if _likely_(value > 0) {
		return true
	}
	return _unlikely_(value < 0)
}
'
	out := vfmt('branch_prediction_builtins', source)
	assert out.contains('if _likely_(value > 0) {'), out
	assert out.contains('return _unlikely_(value < 0)'), out
	assert vfmt('branch_prediction_builtins_twice', out) == out
}

fn test_formatter_emits_mut_before_static_declarations() {
	source := '@[unsafe]
fn next() int {
	mut static value := 1
	value++
	return value
}
'
	out := vfmt('mutable_static_declaration', source)
	assert out.contains('mut static value := 1'), out
	assert !out.contains('static mut value'), out
	assert vfmt('mutable_static_declaration_twice', out) == out
}

fn test_formatter_preserves_global_grouping_and_field_comments() {
	source := '@[c_extern]
__global errno C.int

__global enabled = bool(true)

__global (
	// typed global docs
	typed int
	// initialized global docs
	initialized = int(2)
)
'
	out := vfmt('global_grouping_and_comments', source)
	assert out.contains('@[c_extern]\n__global errno C.int'), out
	assert out.contains('__global enabled = bool(true)'), out
	assert out.contains('__global (\n\t// typed global docs\n\ttyped       int'), out
	assert out.contains('\t// initialized global docs\n\tinitialized = int(2)'), out
	assert !out.contains('__global (\n\terrno C.int'), out
	assert !out.contains('initialized =\n'), out
	assert vfmt('global_grouping_and_comments_twice', out) == out
}

fn test_formatter_preserves_js_string_prefixes() {
	source := "fn f() {\n\ts := js'hello V'\n\tassert s == js'hello V'\n}\n"
	out := vfmt('js_string_prefixes', source)
	assert out.contains("s := js'hello V'"), out
	assert out.contains("s == js'hello V'"), out
	assert vfmt('js_string_prefixes_twice', out) == out
}

fn test_formatter_preserves_sql_body() {
	out := vfmt('sql_body', 'struct User {\n\tid int\n}\n\nfn f(db DB) {\n\t_ := sql db {\n\t\tselect from User where id == 1\n\t}\n}\n')
	assert out.contains('sql db {\n\t\tselect from User where id == 1\n\t}'), out
}

fn test_formatter_preserves_mut_type_check() {
	out := vfmt('mut_type_check', 'fn f(mut writer io.Writer) {\n\tif mut writer is os.File {\n\t\twriter.flush()\n\t}\n}\n')
	assert out.contains('if mut writer is os.File {'), out
}

fn test_json_migration_keeps_unsafe_legacy_uses() {
	fixture_dir := os.join_path(@VEXEROOT, 'vlib/v/fmt/tests')
	mut files := os.walk_ext(fixture_dir, '_keep.vv')
	files = files.filter(os.file_name(it).starts_with('json_migrate_'))
	assert files.len > 0
	for path in files {
		source := os.read_file(path) or { panic(err) }
		out := vfmt_file_with_json_migration(path)
		if source.contains('import json\n') {
			assert out.contains('import json\n'), os.file_name(path)
		}
		if source.contains('json.encode') {
			assert out.contains('json.encode'), os.file_name(path)
		}
		if source.contains('json.decode') {
			assert out.contains('json.decode'), os.file_name(path)
		}
	}
}

fn test_json_migration_matches_formatter_fixtures() {
	fixture_dir := os.join_path(@VEXEROOT, 'vlib/v/fmt/tests')
	mut inputs := os.walk_ext(fixture_dir, '_input.vv')
	inputs = inputs.filter(os.file_name(it).starts_with('json_migrate_'))
	assert inputs.len > 0
	for input in inputs {
		expected_path := input.replace('_input.vv', '_expected.vv')
		expected := os.read_file(expected_path) or { panic(err) }
		actual := vfmt_file_with_json_migration(input)
		assert actual == expected, os.file_name(input)
		assert vfmt('json_fixed_point', actual) == actual, os.file_name(input)
	}
}

fn test_source_preservation_matches_formatter_fixtures() {
	fixture_dir := os.join_path(@VEXEROOT, 'vlib/v/fmt/tests')
	for name in ['conditional_import', 'struct_decl_with_comments', 'unsafe_interface_method',
		'vfmt_off_vfmt_on_with_crlf'] {
		input := os.join_path(fixture_dir, '${name}_input.vv')
		expected_path := os.join_path(fixture_dir, '${name}_expected.vv')
		expected := os.read_file(expected_path) or { panic(err) }
		actual := vfmt_file_with_json_migration(input)
		assert actual == expected, name
	}
	for name in ['global_keep.vv', 'language_prefixes_keep.vv', 'string_raw_and_cstr_keep.vv'] {
		path := os.join_path(fixture_dir, name)
		expected := os.read_file(path) or { panic(err) }
		actual := vfmt_file_with_json_migration(path)
		assert actual == expected, name
	}
}

// An embed with a default (`Inner = Inner{}`) is a field without a type. Its empty type column
// must not add a second space before the `=`, and the fields after it keep their alignment.
fn test_formatter_writes_embed_defaults_without_an_empty_type_column() {
	fixture_dir := os.join_path(@VEXEROOT, 'vlib/v/fmt/tests')
	keep := os.read_file(os.join_path(fixture_dir, 'struct_embed_with_default_keep.vv')) or {
		panic(err)
	}
	assert vfmt('embed_default_keep', keep) == keep
	input := os.read_file(os.join_path(fixture_dir, 'struct_embed_with_default_input.vv')) or {
		panic(err)
	}
	expected := os.read_file(os.join_path(fixture_dir, 'struct_embed_with_default_expected.vv')) or {
		panic(err)
	}
	formatted := vfmt('embed_default_input', input)
	assert formatted == expected
	assert vfmt('embed_default_twice', formatted) == formatted
}

// An imported embed is stored as an embed, not as a field without a type, and must keep its
// default too.
fn test_formatter_keeps_imported_embed_defaults() {
	source := 'module main\n\nimport mod\n\nstruct One {\n\tmod.Type = mod.Type{\n\t\tidx: 8\n\t}\nmut:\n\tone int\n}\n'
	assert vfmt('imported_embed_default', source) == source
}

// `typeof(expr)` in a type position is linked to its expression by the
// compiler's parser; vfmt must write back the source spelling, not the link.
fn test_formatter_round_trips_typeof_types() {
	fixture := os.join_path(@VEXEROOT, 'vlib/v/fmt/tests/typeof_as_type_keep.vv')
	source := os.read_file(fixture) or { panic(err) }
	out := vfmt('typeof_as_type', source)
	assert out == source
	assert !out.contains('__expr_')
	assert reparse_diagnostics('typeof_as_type_reparse', out) == 0
}

fn test_channel_ops() {
	out := vfmt('chan', 'fn f() {\n\tx := <-ch\n\tch <- 5\n}\n')
	assert out.contains('x := <-ch')
	assert out.contains('ch <- 5')
	assert !out.contains('->')
}

fn test_formatter_preserves_comptime_accessor_zero_values() {
	source := "fn main() {\n\tx := ?int(5)\n\tprintln(typeof(x).payload_type{})\n\tprintln(typeof(x){})\n\tprintln('__v_comptime_zero')\n}\n"
	assert vfmt('comptime_accessor_zero', source) == source
}

fn test_comptime_selector() {
	out := vfmt('ctsel', 'fn f[T](owned T) {\n\tdrop_owned(owned.\$(field.name))\n}\n')
	assert out.contains('owned.\$(field.name)')
}

fn test_comptime_method_shorthand_selector() {
	source := 'struct Dummy {}\n\nfn (d Dummy) sample(x int) int {\n\treturn x + 1\n}\n\nfn main() {\n\t\$for method in Dummy.methods {\n\t\tDummy{}.\$method(1)\n\t}\n}\n'
	out := vfmt('comptime_method_shorthand', source)
	assert out.contains('Dummy{}.\$method(1)'), out
	assert !out.contains('Dummy{}.\$(method)(1)'), out
	assert vfmt('comptime_method_shorthand_twice', out) == out
}

fn test_select_compound_receive_preserves_operator() {
	// A compound receive (`x += <-ch`) must keep its operator; emitting `=` would
	// silently change program semantics.
	out := vfmt('selcompound', 'fn f(ch chan int) {
	mut x := 0
	select {
		x += <-ch {
			println(x)
		}
	}
}
')
	assert out.contains('x += <-ch'), out
	assert !out.contains('x = <-ch'), out
}

fn test_select_receive_forms() {
	out := vfmt('selforms', 'fn f(ch chan int) {
	mut x := 0
	select {
		y := <-ch {
			println(y)
		}
		x = <-ch {
			println(x)
		}
	}
}
')
	assert out.contains('y := <-ch'), out
	assert out.contains('x = <-ch'), out
}

fn test_formatter_keeps_trailing_select_comments_inside_body() {
	source := 'fn receive(ch chan int) {
	mut n := 0
	select {
		n = <-ch {
			n++
		}
		// post comment
	}
	assert n >= 0
}
'
	out := vfmt('select_trailing_comment', source)
	assert out == source, out
	assert vfmt('select_trailing_comment_twice', out) == out
}

fn test_formatter_renders_comptime_if_expressions() {
	source := 'const enable_debug = \$if debug { true } \$else { false }

fn enabled() bool {
	return \$if prod { false } \$else \$if debug { true } \$else { false }
}
'
	out := vfmt('comptime_if_expressions', source)
	assert out == source, out
	assert !out.contains('/* comptime_if */'), out
	assert vfmt('comptime_if_expressions_twice', out) == out
}

fn test_generics_and_interface() {
	out := vfmt('gen', 'pub struct Stack[T] {\nmut:\n\tdata []T\n}\n\ninterface Reader {\n\tread(mut buf []u8) !int\nmut:\n\tpos int\n}\n')
	assert out.contains('struct Stack[T] {')
	assert out.contains('interface Reader {')
	assert out.contains('read(mut buf []u8) !int')
}

fn test_output_is_valid_and_idempotent() {
	src := 'module main

import os { join_path }

@[heap]
pub struct Node[T] {
pub mut:
	value T
	next  &Node[T] = unsafe { nil }
}

pub fn (mut n Node[T]) push(v T) {
	names := ["a", "b"]
	m := {"k": 1}
	for i, name in names {
		println("\${i}: \${name}")
	}
	x := if v == n.value { 1 } else { 2 }
	r := os.join_path("a", "b") or { panic(err) }
	match x {
		1, 2 { println("low") }
		else {}
	}
	assert x > 0, "positive"
}
'
	out1 := vfmt('rt', src)
	// the generated source must itself parse without diagnostics
	assert reparse_diagnostics('rt_valid', out1) == 0
	// and formatting is a fixed point
	out2 := vfmt('rt2', out1)
	assert out1 == out2
}

fn test_formatter_preserves_for_in_binder_mutability() {
	source := 'fn loops(mut values []int) {
	for mut index, _ in values {
		index++
	}
	for index, mut value in values {
		value++
		_ = index
	}
}
'
	out := vfmt('for_in_binder_mutability', source)
	assert out == source, out
	assert vfmt('for_in_binder_mutability_twice', out) == out
}

fn test_formatter_preserves_function_parameter_comments() {
	source := 'fn describe(
	// documents a
	a int // explains a
	// documents b
	b int // explains b
	// closes parameter list
) {
}
'
	expected := 'fn describe(
	// documents a
	a int, // explains a
	// documents b
	b int // explains b
	// closes parameter list
) {
}
'
	out := vfmt('function_parameter_comments', source)
	assert out == expected, out
	assert vfmt('function_parameter_comments_twice', out) == out
}

fn test_formatter_demangles_function_local_aggregate_types() {
	source := "fn local_types() {
	struct Tick {
		next  &Tick = unsafe { nil }
		value int
	}
	union Number {
		integer int
		decimal f64
	}
	struct Wrapper {
		Tick
		numbers map[string]Number
	}

	mut ticks := []Tick{}
	first := Tick{
		value: 1
	}
	ticks << Tick{
		...first
		value: 2
	}
	wrapper := Wrapper{
		Tick:    first
		numbers: {
			'one': Number{
				integer: 1
			}
		}
	}
	_ = ticks
	_ = wrapper
}
"
	out := vfmt('function_local_aggregate_types', source)
	assert out == source, out
	assert !out.contains('@local@'), out
	assert vfmt('function_local_aggregate_types_twice', out) == out
}

fn test_formatter_keeps_comma_expression_branches_unbraced() {
	source := 'fn pick(var1 string, var2 string) (int, int) {
	shorter, longer := if var1.len <= var2.len {
		var1.len, var2.len
	} else {
		var2.len, var1.len
	}
	return shorter, longer
}
'
	out := vfmt('comma_expression_branches', source)
	assert out == source, out
	assert vfmt('comma_expression_branches_twice', out) == out
}

fn test_formatter_keeps_comma_expressions_in_or_block() {
	source := "fn split(attr string) (string, string) {
	name, value := attr.split_once(':') or { '', '' }
	return name, value
}
"
	out := vfmt('comma_expressions_or_block', source)
	assert out == source, out
}

fn test_formatter_keeps_multiline_interpolated_string() {
	source := "fn query(table string) string {
	return '
		SELECT
			*
		FROM
			\${table}
		;
	'
}
"
	out := vfmt('multiline_interpolated_string', source)
	assert out == source, out
	assert vfmt('multiline_interpolated_string_twice', out) == out
}

fn test_formatter_reflows_interpolation_wrapped_across_lines() {
	source := "fn log(a string, b string, c string) {
	println('prefix \${join(a,
		b, c)}')
}
"
	expected := "fn log(a string, b string, c string) {
	println('prefix \${join(a, b, c)}')
}
"
	out := vfmt('interpolation_wrapped_across_lines', source)
	assert out == expected, out
}

fn test_formatter_keeps_blank_line_after_leading_comment() {
	source := '// Copyright header

module abc

const answer = 42
'
	out := vfmt_with_options('blank_line_after_leading_comment', source, FormatOptions{})
	assert out == source, out
}

fn test_formatter_keeps_doc_comments_below_access_specifiers() {
	source := 'pub struct Foo {
	a int
	// section comment before the specifier

pub:
	// docs for b
	b int
	c int
	// docs for d
mut:
	d int
}
'
	out := vfmt('doc_comments_below_access_specifiers', source)
	assert out == source, out
	assert vfmt('doc_comments_below_access_specifiers_twice', out) == out
}

fn test_formatter_keeps_logical_operator_line_breaks() {
	source := 'fn check(found Rec, actual Rec) {
	assert found.some_long_field_name_lalalala1 == actual.some_long_field_name_lalalala1
		&& found.some_long_field_name_lalalala2 == actual.some_long_field_name_lalalala2
}
'
	out := vfmt('logical_operator_line_breaks', source)
	assert out == source, out
	assert vfmt('logical_operator_line_breaks_twice', out) == out
}

fn test_formatter_keeps_logical_chain_joined_when_source_is_one_line() {
	source := "fn check(name string, sel bool) bool {
	return sel && name !in [
		'main',
		'init',
	] && name.len > 0
}
"
	out := vfmt('logical_chain_joined', source)
	assert out == source, out
}

fn test_formatter_keeps_assignment_value_on_its_own_line() {
	source := 'fn build(a []int) []int {
	expected :=
		a.map(it * 2).filter(it > 3).map(it + 1).filter(it < 100).map(it * 3).filter(it != 7)
	return expected
}
'
	out := vfmt('assignment_value_on_own_line', source)
	assert out == source, out
	assert vfmt('assignment_value_on_own_line_twice', out) == out
}

fn test_formatter_keeps_comments_inside_multiline_interpolation_once() {
	source := "fn describe(a int, b int) string {
	x := 'line1
line2 \${a + /* keep */ b}
line3'
	return x
}
"
	out := vfmt('comments_inside_multiline_interpolation', source)
	assert out == source, out
	assert out.count('/* keep */') == 1, out
	assert vfmt('comments_inside_multiline_interpolation_twice', out) == out
}

fn test_formatter_keeps_comment_after_multiline_interpolation() {
	source := "fn describe(table string) string {
	q := '
		SELECT *
		FROM \${table}
	' // trailing comment
	return q
}
"
	out := vfmt('comment_after_multiline_interpolation', source)
	assert out == source, out
}

fn test_formatter_reflows_interpolation_wrap_when_text_only_has_escaped_newline() {
	source := "fn describe(a int, b int) string {
	return 'a\\nb \${add(a,
		b)}'
}
"
	expected := "fn describe(a int, b int) string {
	return 'a\\nb \${add(a, b)}'
}
"
	out := vfmt('escaped_newline_interpolation_wrap', source)
	assert out == expected, out
}

fn test_formatter_keeps_expanded_array_after_a_single_line_sibling() {
	source := 'fn build() []Outer {
	return [
		Outer{
			list: [Elem{
				a: 1
			}]
		},
		Outer{
			list: [
				Elem{
					a: 2
				},
			]
		},
	]
}
'
	out := vfmt('expanded_array_after_single_line_sibling', source)
	assert out == source, out
	assert vfmt('expanded_array_after_single_line_sibling_twice', out) == out
}

fn test_formatter_keeps_rows_of_small_nested_arrays_on_one_line() {
	source := 'fn rows() [][]int {
	return [[1, 2], [3, 4], [5, 6]]
}
'
	out := vfmt('rows_of_small_nested_arrays', source)
	assert out == source, out
}

// A block comment's continuation lines already carry their own leading whitespace, so the
// formatter must write them through as they are. Indenting them again added one level per run:
// `v fmt` was not a fixed point, and each further run pushed the body one tab deeper.
fn test_formatter_keeps_block_comment_body_indentation_stable() {
	source := "fn probe() {\n\t/*\n\tfirst line\n\tsecond line\n\t*/\n\tprintln('x')\n}\n"
	out := vfmt('block_comment_indent', source)
	assert out == source, out
	twice := vfmt('block_comment_indent_twice', out)
	assert twice == out, twice
	thrice := vfmt('block_comment_indent_thrice', twice)
	assert thrice == out, thrice
}

// A comment after a match branch's closing brace belongs to that branch. Emitting it as the next
// branch's leading comment moved it onto its own line, and the following run then read it as a
// commented branch and inserted a blank line before it — so formatting twice differed from once.
fn test_formatter_keeps_a_trailing_comment_on_a_match_branch() {
	source := "fn pick(n int) string {\n\tmatch n {\n\t\t1 {\n\t\t\treturn 'a'\n\t\t} // leave it blank\n\t\telse {\n\t\t\treturn ''\n\t\t}\n\t}\n}\n"
	out := vfmt('match_branch_trailing_comment', source)
	assert out == source, out
	assert vfmt('match_branch_trailing_comment_twice', out) == out
}

fn test_formatter_keeps_trailing_comments_on_compact_match_branches() {
	source := 'fn foo(arg int) int {\n\treturn match arg {\n\t\t1 { 1 } // return 1\n\t\telse { 0 } // return 2\n\t}\n}\n'
	out := vfmt('compact_match_branch_trailing_comments', source)
	assert out == source, out
	assert vfmt('compact_match_branch_trailing_comments_twice', out) == out
}

// A blank separator line must carry no indentation. Writing it left a line of whitespace, which
// V source never carries and which the next run read back differently, so the formatter was not a
// fixed point.
fn test_formatter_writes_blank_lines_without_indentation() {
	source := 'fn probe() {\n\tassert 1 == 1 // first\n\tassert 2 == 2\n}\n'
	out := vfmt('blank_line_indentation', source)
	for line in out.split('\n') {
		assert line.trim_space() != '' || line == '', 'a blank line must carry no whitespace, got `${line}`'
	}
	assert vfmt('blank_line_indentation_twice', out) == out
}

// An `assert` whose condition carries the statement's trailing comment is already terminated by
// that comment, so terminating it again left a stray separator line after every commented
// `assert`. Every other statement kind already guarded this.
fn test_formatter_does_not_separate_a_commented_assert_from_the_next_statement() {
	source := 'fn p() {\n\tassert 1 == 1 // c\n\tassert 2 == 2\n}\n'
	out := vfmt('commented_assert', source)
	assert out == source, out
	assert vfmt('commented_assert_twice', out) == out

	// a blank line the source did have is still kept
	spaced := 'fn p() {\n\tassert 1 == 1 // c\n\n\tassert 2 == 2\n}\n'
	spaced_out := vfmt('commented_assert_spaced', spaced)
	assert spaced_out == spaced, spaced_out
}

// A `match` range pattern took the parser's position when its node was built, which by then was
// already past the branch's `{`. The formatter then read a comment written after that brace as
// directly following the pattern and pulled it above the brace — and the next run re-split the
// pattern list around it.
fn test_formatter_keeps_a_trailing_comment_on_a_range_match_branch() {
	source := "fn f(n int) string {\n\tmatch n {\n\t\t48...57, 97...122 { // 0-9a-z\n\t\t\treturn 'alnum'\n\t\t}\n\t\telse {\n\t\t\treturn ''\n\t\t}\n\t}\n}\n"
	out := vfmt('range_branch_comment', source)
	assert out == source, out
	assert vfmt('range_branch_comment_twice', out) == out
}

// A bare `return` closing an inline block took the parser's position when its node was built,
// which by then was past that block's `}`. The formatter read the statement's trailing comment as
// directly following the `return` and moved it inside the braces, leaving the `}` inside the
// comment and the file unparseable.
fn test_formatter_keeps_a_trailing_comment_outside_an_inline_or_block() {
	source := "fn get(k string) !bool {\n\treturn k != ''\n}\n\nfn probe() {\n\thelp_enabled := get('help') or { return } // ignore the error\n\tif help_enabled {\n\t\tprintln('yes')\n\t}\n}\n"
	out := vfmt('inline_or_trailing_comment', source)
	assert out == source, out
	assert !out.contains('return // ignore the error }'), out
	assert vfmt('inline_or_trailing_comment_twice', out) == out
}

// V spells a closure `fn [captures] [T](params)`. The formatter wrote the generic list first,
// producing `fn[T] [captures] (params)`, which does not parse; the run after that read the
// captures as the generic list and dropped whatever the two disagreed on, so a `mut` capture was
// silently lost.
fn test_formatter_keeps_closure_capture_and_generic_list_order() {
	source := 'fn run[T](items []T) {\n\tch := chan T{}\n\tmut total := 0\n\tspawn fn [ch, mut total] [T]() {\n\t\tfor _ in ch {\n\t\t\ttotal++\n\t\t}\n\t}()\n\tfor item in items {\n\t\tch <- item\n\t}\n}\n'
	out := vfmt('closure_capture_generics', source)
	assert out == source, out
	assert !out.contains('fn[T]'), out
	assert out.contains('mut total'), out
	assert vfmt('closure_capture_generics_twice', out) == out
}

// `break` and `continue` had the same wrong span as `return`: the node took the parser's position,
// already past the `}` of an inline block, so the statement's trailing comment was moved inside
// the braces and the `}` ended up commented out.
fn test_formatter_keeps_a_trailing_comment_outside_an_inline_break_or_continue() {
	source := 'fn f(items []int) int {\n\tmut n := 0\n\tfor i in items {\n\t\tw := pick(i) or { continue } // only numeric\n\t\tif w == 0 {\n\t\t\tbreak\n\t\t}\n\t\tn += w\n\t}\n\treturn n\n}\n\nfn pick(i int) ?int {\n\treturn i\n}\n'
	out := vfmt('inline_continue_comment', source)
	assert out == source, out
	assert !out.contains('continue // only numeric }'), out
	assert vfmt('inline_continue_comment_twice', out) == out
}

// Implied imports matched the module directory through `os.is_dir`, which answers the filesystem.
// On a case-insensitive one (macOS, Windows) `vlib/Time` is the `time` module, so a static call on
// a type named `Time` implied `import Time` — and the formatter wrote that bogus import into the
// file, breaking the build. On a case-sensitive filesystem this never fired, so the assert below
// only bites where the bug lived.
fn test_formatter_does_not_imply_an_import_from_a_type_named_like_a_module() {
	source := 'module time\n\npub struct Time {\n\tunix i64\n}\n\npub fn Time.new(unix i64) Time {\n\treturn Time{\n\t\tunix: unix\n\t}\n}\n\npub fn now() Time {\n\treturn Time.new(0)\n}\n'
	out := vfmt('implied_import_type_name', source)
	assert !out.contains('import Time'), out
	assert out == source, out
}

// A struct embed and a field whose name matches its type (`thread thread`) are stored the same
// way — `value == typ` — so the formatter collapsed the second into the first and wrote a bare
// `thread` embed, which no longer compiles. A user attribute must not be mistaken for that parser
// metadata either.
fn test_formatter_keeps_a_field_named_like_its_type() {
	source := 'struct Base {\n\tid int\n}\n\nstruct Child {\n\tBase\n\tname string\n}\n\nstruct Named {\n\tthread thread\n}\n\nstruct AttributedNamed {\n\tthread thread @[__v_embedded_field]\n}\n'
	out := vfmt('field_named_like_type', source)
	assert out == source, out
	assert vfmt('field_named_like_type_twice', out) == out
}

// V spells a function type with a space before the parameter list. The type system stores it
// without one (`fn(int) int`), so a type rendered straight from the internal name reformatted
// every function type in the file — in declarations, fields, parameters and return positions
// alike.
fn test_formatter_keeps_the_space_in_a_function_type() {
	source := 'pub type Cb = fn (a int, b string) !

struct Holder {
	cb     fn (int) int = unsafe { nil }
	cbs    []fn (int)
	m      map[string]fn (int) int
	opt    ?fn (int)
	nested fn (cb fn (int) int) fn (int) int
}

fn takes(cb fn (int) int) fn (int) int {
	return cb
}
'
	out := vfmt('fn_type_space', source)
	assert out == source, out
	assert !out.contains('fn('), out
}

// The optional-flag marker of a `$if` is written detached (`$if flag ? {`). The condition is
// stored without that space so flag lookups match on it, so the formatter has to put it back.
fn test_formatter_keeps_the_space_before_a_comptime_flag_marker() {
	source := "fn probe() {\n\t\$if !v3_no_parallel ? {\n\t\tprintln('a')\n\t}\n\t\$if linux {\n\t\tprintln('b')\n\t}\n}\n"
	out := vfmt('comptime_flag_marker', source)
	assert out == source, out
	assert !out.contains('parallel?'), out
	assert vfmt('comptime_flag_marker_twice', out) == out
}

// A NUL byte must be written as `\x00`, not `\0`. V's octal escape absorbs the digits that
// follow, so `\0` before an octal digit re-parses as a single escape and the formatter would
// silently rewrite the string's bytes: `'x\x0041y'` (x, NUL, `4`, `1`, y) came back as
// `'x\041y'`, which is `x!y`.
fn test_formatter_keeps_nul_escape_unambiguous() {
	source := "fn main() {\n\ta := 'x\\x0041y'\n\tb := 'p\\x00q'\n\tc := `\\x00`\n\tprintln(a + b + c.str())\n}\n"
	out := vfmt('nul_escape', source)
	assert out.contains("'x\\x0041y'"), out
	assert !out.contains('\\041'), out
	assert out.contains("'p\\x00q'"), out
	assert !out.contains("'p\\0q'"), out
	assert out.contains('`\\x00`'), out
	assert vfmt('nul_escape_twice', out) == out
}

// `!in` is only scanned as one token when a space follows it, so `$if T !in [...]` has to keep
// that space. Writing `!in[` made the next formatting run read `!` `in` and print `!in in[`.
fn test_formatter_keeps_comptime_type_list_membership_detached() {
	source := "fn probe[T]() {\n\t\$if T !in [i8, i16] {\n\t\tprintln('a')\n\t}\n\t\$if T in [i8, i16] {\n\t\tprintln('b')\n\t}\n}\n"
	out := vfmt('comptime_type_list', source)
	assert out == source, out
	assert !out.contains('!in['), out
	assert !out.contains(' in['), out
	assert vfmt('comptime_type_list_twice', out) == out
}

// A `$if` condition that wraps onto the next line gets an automatic semicolon, which has no
// textual form. Writing it left a double separator (`Time  ||`) that the next run collapsed.
fn test_formatter_keeps_wrapped_comptime_condition_single_spaced() {
	source := "fn probe[T]() {\n\t\$if T is string || T is int {\n\t\tprintln('a')\n\t}\n}\n"
	wrapped := "fn probe[T]() {\n\t\$if T is string\n\t\t|| T is int {\n\t\tprintln('a')\n\t}\n}\n"
	out := vfmt('wrapped_comptime_cond', wrapped)
	assert out == source, out
	assert !out.contains('string  ||'), out
	assert vfmt('wrapped_comptime_cond_twice', out) == out
}

// A compact block nested inside another inline construct must not end the line: the enclosing
// construct still owes its own `}`. `defer { unsafe { x } }` used to come out split in two.
fn test_formatter_keeps_compact_defer_with_nested_unsafe() {
	source := 'fn free_it(mut idxs []int) {\n\tdefer { unsafe { idxs.free() } }\n\tprintln(idxs.len)\n}\n'
	out := vfmt('compact_defer_unsafe', source)
	assert out == source, out
	assert vfmt('compact_defer_unsafe_twice', out) == out
}

// `spawn`/`go` nodes used to carry no source position and inherited the *next* token's span,
// which moved every blank line in a run of spawns one statement earlier.
fn test_formatter_keeps_blank_lines_around_spawn_statements() {
	source := 'fn run(a int, b int) {\n\tspawn work(1, 2)\n\tspawn work(3, 4)\n\tspawn work(1, 2)\n\n\tprintln(a + b)\n}\n'
	out := vfmt('spawn_blank_lines', source)
	assert out == source, out
	assert vfmt('spawn_blank_lines_twice', out) == out
}

// The closing `}` of a match branch is part of its span, but the statements inside only move
// `source_end` up to the last one of them, so a comment on the next line looked like it
// followed a blank line and one was invented before it.
fn test_formatter_keeps_comment_before_a_match_branch() {
	source := "fn pick(a int) int {\n\tmatch a {\n\t\t1 {\n\t\t\tprintln('one')\n\t\t\treturn 1\n\t\t}\n\t\t// why this branch exists\n\t\telse {\n\t\t\treturn 0\n\t\t}\n\t}\n}\n"
	out := vfmt('comment_before_match_branch', source)
	assert out == source, out
	assert vfmt('comment_before_match_branch_twice', out) == out
}

// Same for the first comment of a `$else` branch.
fn test_formatter_keeps_comment_before_a_comptime_else_branch() {
	source := "fn probe() {\n\t\$if linux {\n\t\tprintln('a')\n\t\tprintln('b')\n\t} \$else {\n\t\t// only here\n\t\tprintln('c')\n\t}\n}\n"
	out := vfmt('comment_before_comptime_else', source)
	assert out == source, out
	assert vfmt('comment_before_comptime_else_twice', out) == out
}

// A type declared inside a function gets a qualified internal name, so the initializer's span
// could not be found by subtracting that name's length from the `{`. The span then started
// inside the preceding tokens and the array layout heuristics read the wrong source.
fn test_formatter_keeps_layout_of_literals_of_a_function_local_struct() {
	source := "fn rows() {\n\tstruct Row { // inner\n\t\tname  string\n\t\tvalue int\n\t}\n\n\tok := [\n\t\tRow{'0', 0}, // zeroes\n\t\tRow{'+0', 0},\n\t\tRow{'-0', 0},\n\t]\n\t_ = ok\n}\n"
	out := vfmt('function_local_struct_literal_layout', source)
	assert out == source, out
	assert vfmt('function_local_struct_literal_layout_twice', out) == out
}

// A body-less `fn Type.method(...)` declaration keeps the internal static-method mangling in
// its name; the formatter has to print the source spelling instead of the marker.
fn test_formatter_keeps_bodyless_static_method_declaration() {
	source := "@[wasm_import_namespace: 'wasi_snapshot_preview1']\nfn WASM.args_get(argv &&u8, argv_buf &u8) int\n"
	out := vfmt('bodyless_static_method', source)
	assert out == source, out
	assert !out.contains('@static@'), out
	assert vfmt('bodyless_static_method_twice', out) == out
}

// The `...x` spread node had no span of its own and inherited the `)` after it, so the call's
// trailing comment was printed inside the argument list and the `)` was pushed onto its own line.
fn test_formatter_keeps_trailing_comment_after_a_spread_argument() {
	source := 'fn call(vi ...int) int {\n\tx := [1, 2]\n\t_ = call(...x) // OK\n\treturn 0\n}\n'
	out := vfmt('spread_trailing_comment', source)
	assert out == source, out
	assert vfmt('spread_trailing_comment_twice', out) == out
}

// Keyed initializer fields line their values up, and a blank line both survives and ends the
// alignment group. Merging the groups without recomputing the column was not a fixed point.
fn test_formatter_aligns_struct_literal_values_per_group() {
	source := 'struct Rec {\n\ta          int\n\tbbbbbbbbbb int\n}\n\nfn make() Rec {\n\treturn Rec{\n\t\ta:          1\n\t\tbbbbbbbbbb: 2\n\t}\n}\n'
	out := vfmt('struct_literal_alignment', source)
	assert out == source, out
	assert vfmt('struct_literal_alignment_twice', out) == out

	grouped := 'struct Rec {\n\ta          int\n\tbbbbbbbbbb int\n}\n\nfn make() Rec {\n\treturn Rec{\n\t\ta: 1\n\n\t\tbbbbbbbbbb: 2\n\t}\n}\n'
	out2 := vfmt('struct_literal_alignment_groups', grouped)
	assert out2 == grouped, out2
	assert vfmt('struct_literal_alignment_groups_twice', out2) == out2
}

// Everything that can follow a struct field's type gets its own column: the `= default`, the
// inline attributes and the trailing comment.
fn test_formatter_aligns_struct_field_defaults_and_comments() {
	source := "struct ToolCacheEntry {\n\tname       string   // the tool source name\n\tsource     string   // the tool source path\n\tbuild_args []string // the compiler flags used\n\theaders    bool   = true\n\tnullvalue  string = 'NULL'\n\tseparator  string = ','\n}\n"
	out := vfmt('struct_field_suffix_alignment', source)
	assert out == source, out
	assert vfmt('struct_field_suffix_alignment_twice', out) == out
}

fn test_formatter_aligns_struct_field_attributes_with_defaults() {
	source := 'struct Foo {\n\ta    int    @[some_attr]\n\tbeta string @[another]\n\tpi   f32 = 3.14    @[yet_another]\n\td    f64 = 2.9999999    @[yet_another]\n}\n\nfn main() {}\n'
	want := 'struct Foo {\n\ta    int             @[some_attr]\n\tbeta string          @[another]\n\tpi   f32 = 3.14      @[yet_another]\n\td    f64 = 2.9999999 @[yet_another]\n}\n\nfn main() {}\n'
	out := vfmt('struct_field_attribute_alignment', source)
	assert out == want, out
	assert vfmt('struct_field_attribute_alignment_twice', out) == want
}

fn test_formatter_aligns_attributes_across_mixed_volatile_fields() {
	for separator in ['; ', '\n\t'] {
		for fields in [
			'volatile a MyAlias @[a]${separator}b MyAlias = 0 @[b]',
			'a MyAlias @[a]${separator}volatile b MyAlias = 0 @[b]',
			'volatile a MyAlias = 0 @[a]${separator}b MyAlias @[b]',
			'volatile a int = 0 @[a]${separator}b MyAlias = 12 @[b]',
			'volatile a int = 0 @[a]${separator}volatile beta MyAlias = 12 @[b]',
			'volatile a MyAlias @[a]${separator}volatile beta MyAlias @[b]',
			'pub volatile a MyAlias @[a]${separator}b MyAlias = 0 @[b]',
		] {
			source := 'type MyAlias = int\n\nstruct Mixed {\n\t${fields}\n}\n'
			out := vfmt('struct_field_mixed_volatile_attributes', source)
			field_lines := out.split_into_lines().filter(it.contains('@['))
			assert field_lines.len == 2, out
			assert field_lines[0].all_before('@[').len == field_lines[1].all_before('@[').len, out
			assert vfmt('struct_field_mixed_volatile_attributes_twice', out) == out
		}
	}
}

fn test_formatter_aligns_struct_field_attributes_after_padded_defaults() {
	source := "struct Defaults {\n\ta int = 1 @[one] // first\n\tbeta string = 'x' @[two] // second\n\tc bool @[three] // third\n\n\tx int @[one]\n\ty string @[two]\n}\n"
	want := "struct Defaults {\n\ta    int    = 1   @[one]   // first\n\tbeta string = 'x' @[two]   // second\n\tc    bool         @[three] // third\n\n\tx int    @[one]\n\ty string @[two]\n}\n"
	out := vfmt('struct_field_padded_default_attributes', source)
	assert out == want, out
	assert vfmt('struct_field_padded_default_attributes_twice', out) == out
}

fn test_formatter_aligns_struct_field_attributes_after_formatted_defaults() {
	source := 'struct Expressions {\n\tn int=1+2 @[n]\n\ts string="" @[s]\n\tp voidptr=unsafe{nil} @[p]\n}\n'
	want := "struct Expressions {\n\tn int     = 1 + 2          @[n]\n\ts string  = ''             @[s]\n\tp voidptr = unsafe { nil } @[p]\n}\n"
	out := vfmt('struct_field_formatted_default_attributes', source)
	assert out == want, out
	assert vfmt('struct_field_formatted_default_attributes_twice', out) == out
}

fn test_formatter_does_not_align_attributes_across_wrapped_defaults() {
	source := 'struct Wrapped {\n\textremely_long_field_name_with_many_characters_to_move_default_values_right bool @[plain]\n\tvalues []int=[1,2,3,4,5] @[values]\n}\n'
	out := vfmt('struct_field_wrapped_default_attributes', source)
	assert out.contains('bool @[plain]\n'), out
	assert out.contains('[]int = [\n'), out
	assert out.contains('] @[values]\n'), out
	assert vfmt('struct_field_wrapped_default_attributes_twice', out) == out
}

fn test_formatter_ends_attribute_groups_at_skipped_wrapped_defaults() {
	field_name := 'extremely_long_field_name_with_many_characters_to_move_default_values_right'
	for separator in ['; ', '\n\t'] {
		source := 'struct Wrapped { a I @[a]${separator}${field_name} []int = [1, 2, 3] @[values]${separator}c Other @[c]${separator}d I @[d] }'
		out := vfmt('struct_field_skipped_wrapped_default_groups', source)
		assert out.contains(' I @[a]\n'), out
		assert out.contains('[]int = [\n'), out
		assert out.contains(' Other @[c]\n'), out
		assert out.contains(' I     @[d]\n'), out
		assert vfmt('struct_field_skipped_wrapped_default_groups_twice', out) == out
	}
}

fn test_formatter_aligns_attributes_at_array_default_wrap_boundary() {
	// The first array element reaches column 85 with the field's actual indentation.
	field_name := 'array_field_name_to_place_the_default_near_the_array_wrapping_boundary'
	source := 'struct Arrays {\n\t${field_name} []int = [1, 2] @[first]\n\tother []int = [3, 4, 5] @[second]\n}\n'
	out := vfmt('struct_field_array_wrap_boundary', source)
	assert out.contains('[]int = [1, 2]    @[first]\n'), out
	assert out.contains('[]int = [3, 4, 5] @[second]\n'), out
	assert vfmt('struct_field_array_wrap_boundary_twice', out) == out
}

fn test_formatter_aligns_attributes_at_call_default_wrap_boundary() {
	// The calls end at columns 98 and 99, just below the 100-column wrapping limit.
	field_name := 'call_field_name_to_place_the_default_near_function_call_wrapping_boundary'
	source := 'struct Calls {\n\t${field_name} int = make(value: 1) @[first]\n\tother int = make(value: 12) @[second]\n}\n'
	out := vfmt('struct_field_call_wrap_boundary', source)
	assert out.contains('int = make(value: 1)  @[first]\n'), out
	assert out.contains('int = make(value: 12) @[second]\n'), out
	assert vfmt('struct_field_call_wrap_boundary_twice', out) == out
}

fn test_formatter_keeps_comments_before_attributed_defaults_out_of_alignment() {
	source := 'struct Comments {\n\ta int = /* note a */ 1 @[a]\n\tb int = /* note b */ 1234567 @[b]\n\tc int = 0 @[c]\n\td int = 12 @[d]\n}\n'
	want := 'struct Comments {\n\ta int = /* note a */\n\t1 @[a]\n\tb int = /* note b */\n\t1234567 @[b]\n\tc int = 0  @[c]\n\td int = 12 @[d]\n}\n'
	out := vfmt('struct_field_leading_default_comments', source)
	assert out == want, out
	assert vfmt('struct_field_leading_default_comments_twice', out) == out
}

fn test_formatter_keeps_comments_after_defaults_with_their_attributes() {
	source := 'struct Comments {\n\ta int = 1 /* note a */ @[a]\n\tb int = 1234567 /* note b */ @[b]\n\tc int = 0 @[c]\n\td int = 12 @[d]\n}\n'
	want := 'struct Comments {\n\ta int = 1       @[a] /* note a */\n\tb int = 1234567 @[b] /* note b */\n\tc int = 0       @[c]\n\td int = 12      @[d]\n}\n'
	out := vfmt('struct_field_trailing_default_comments', source)
	assert out == want, out
	assert vfmt('struct_field_trailing_default_comments_twice', out) == out
}

fn test_formatter_aligns_deferred_default_comments_on_the_first_pass() {
	for tail in ['', ' // tail'] {
		source := 'struct Comments {\n\ta int = 1 /* a */ @[x]${tail}\n\tb int = 2 /* b */ @[long]${tail}\n}\n'
		want := 'struct Comments {\n\ta int = 1 @[x]    /* a */${tail}\n\tb int = 2 @[long] /* b */${tail}\n}\n'
		out := vfmt('struct_field_deferred_comment_alignment', source)
		assert out == want, out
		assert vfmt('struct_field_deferred_comment_alignment_twice', out) == out
	}
}

fn test_formatter_aligns_deferred_and_trailing_field_comments_together() {
	source := 'struct Comments {\n\ta int = 1 /* a */ @[x]\n\tb int = 2 @[long] // b\n}\n'
	want := 'struct Comments {\n\ta int = 1 @[x]    /* a */\n\tb int = 2 @[long] // b\n}\n'
	out := vfmt('struct_field_mixed_deferred_trailing_comments', source)
	assert out == want, out
	assert vfmt('struct_field_mixed_deferred_trailing_comments_twice', out) == out
}

fn test_formatter_preserves_deferred_comment_groups_for_semicolon_fields() {
	long_attr := 'long'.repeat(8)
	shorter_attr := 'long'.repeat(7)
	source := 'struct Comments { a int = 1 /* a */ @[x]; b int = 2 /* b */ @[${long_attr}]; c int = 3 /* c */ @[${shorter_attr}] }'
	want := 'struct Comments {\n\ta int = 1 @[x] /* a */\n\tb int = 2 @[${long_attr}] /* b */\n\tc int = 3 @[${shorter_attr}]     /* c */\n}\n'
	out := vfmt('struct_field_semicolon_deferred_comment_groups', source)
	assert out == want, out
	assert vfmt('struct_field_semicolon_deferred_comment_groups_twice', out) == out
}

fn test_formatter_ends_comment_groups_at_wrapping_attributed_defaults() {
	field_name := 'extremely_long_field_name_with_many_characters_to_move_default_values_right'
	for separator in ['; ', '\n\t'] {
		for middle_comment in [' /* middle */', ''] {
			source := 'struct Comments { a usize = 1 /* a */ @[x]${separator}${field_name} []int = [1, 2, 3]${middle_comment} @[long]${separator}c usize = 2 /* c */ @[x]${separator}d usize = 3 /* d */ @[xx] }'
			out := vfmt('struct_field_wrapped_default_comment_groups', source)
			assert out.contains('[]int = [\n'), out
			assert out.contains('@[x]  /* c */\n'), out
			assert out.contains('@[xx] /* d */\n'), out
			assert vfmt('struct_field_wrapped_default_comment_groups_twice', out) == out
		}
	}
}

fn test_formatter_keeps_multiple_default_comments_and_trailing_field_comments() {
	source := 'struct Comments {\n\ta int = 1 /* note a */ /* second a */ @[a] // tail a\n\tb int = 123 /* note b */ @[b] // tail b\n}\n'
	want := 'struct Comments {\n\ta int = 1   @[a] /* note a */ /* second a */ // tail a\n\tb int = 123 @[b] /* note b */ // tail b\n}\n'
	out := vfmt('struct_field_multiple_default_comments', source)
	assert out == want, out
	assert vfmt('struct_field_multiple_default_comments_twice', out) == out
}

fn test_formatter_preserves_attribute_groups_for_semicolon_fields() {
	source := 'struct S { a int @[a]; b int = 1234567890123456789012 @[b]; c int = 123456789012345 @[c] }'
	want := 'struct S {\n\ta int @[a]\n\tb int = 1234567890123456789012 @[b]\n\tc int = 123456789012345        @[c]\n}\n'
	out := vfmt('struct_field_semicolon_attribute_groups', source)
	assert out == want, out
	assert vfmt('struct_field_semicolon_attribute_groups_twice', out) == out
}

fn test_formatter_keeps_nested_default_comments_inside_calls() {
	for tail in ['', ' // tail'] {
		source := 'struct Comments {\n\tvalue int = make(inner(1 /* unit */)) /* after */ @[x]${tail}\n}\n'
		want := 'struct Comments {\n\tvalue int = make(inner(1 /* unit */)) @[x] /* after */${tail}\n}\n'
		out := vfmt('struct_field_nested_default_comments', source)
		assert out == want, out
		assert vfmt('struct_field_nested_default_comments_twice', out) == out
	}
}

fn test_formatter_keeps_consecutive_and_multiline_block_comments_inline_before_comma() {
	consecutive := 'fn f(a int, b int) int {\n\treturn a + b\n}\n\nfn main() {\n\t_ = f(1 /* a */ /* b */, 2)\n}\n'
	out1 := vfmt('consecutive_inline_block_comments', consecutive)
	assert out1 == consecutive, out1
	assert vfmt('consecutive_inline_block_comments_twice', out1) == out1

	multiline := 'fn f(a int, b int) int {\n\treturn a + b\n}\n\nfn main() {\n\t_ = f(1 /* line1\n\tline2 */, 2)\n}\n'
	want_multiline := 'fn f(a int, b int) int {\n\treturn a + b\n}\n\nfn main() {\n\t_ = f(1 /* line1\n\tline2 */,\n\t\t2)\n}\n'
	out2 := vfmt('multiline_inline_block_comment', multiline)
	assert out2 == want_multiline, out2
	assert vfmt('multiline_inline_block_comment_twice', out2) == out2

	nested_slash := 'fn f(a int, b int) int {\n\treturn a + b\n}\n\nfn main() {\n\t_ = f(1 /* outer */ /* a /*/, 2)\n}\n'
	out3 := vfmt('nested_slash_inline_block_comment', nested_slash)
	assert out3 == nested_slash, out3
	assert vfmt('nested_slash_inline_block_comment_twice', out3) == out3

	stmt_end := 'fn main() {\n\tfor {\n\t\tbreak /* done */ }\n}\n'
	want_stmt_end := 'fn main() {\n\tfor {\n\t\tbreak /* done */\n\t}\n}\n'
	out4 := vfmt('stmt_end_block_comment_before_brace', stmt_end)
	assert out4 == want_stmt_end, out4
	assert vfmt('stmt_end_block_comment_before_brace_twice', out4) == out4
}

fn test_formatter_defers_comments_after_the_last_default_operand() {
	source := 'struct Comments {\n\tvalue int = 1 + 2 /* after */ @[x]\n}\n'
	want := 'struct Comments {\n\tvalue int = 1 + 2 @[x] /* after */\n}\n'
	out := vfmt('struct_field_last_operand_default_comments', source)
	assert out == want, out
	assert vfmt('struct_field_last_operand_default_comments_twice', out) == out
}

fn test_formatter_preserves_off_directives_before_default_attributes() {
	for ending in ['\t// vfmt on\n\tb int = 2 @[b]\n}\n', '\tb   int=2 @[b]\n}\n'] {
		source := 'struct Directives {\n\ta int = 1 // vfmt off\n\t@[a]\n${ending}'
		out := vfmt('struct_field_off_directive_before_attrs', source)
		assert out == source, out
		assert out.count('@[a]') == 1, out
		assert vfmt('struct_field_off_directive_before_attrs_twice', out) == out
	}
}

fn test_formatter_preserves_on_directives_before_default_attributes() {
	source := 'struct Directives {\n\t// vfmt off\n\ta   int=1 // vfmt on\n\t@[a]\n\tb int = 2 @[b]\n}\n'
	want := 'struct Directives {\n\t// vfmt off\n\ta   int=1 // vfmt on\n\tb int = 2 @[a; b]\n}\n'
	out := vfmt('struct_field_on_directive_before_attrs', source)
	assert out == want, out
	assert out.count('@[a; b]') == 1, out
	assert vfmt('struct_field_on_directive_before_attrs_twice', out) == out
}

fn test_formatter_preserves_directives_between_default_attribute_groups() {
	source := 'struct Directives {\n\ta int = 1 // vfmt off\n\t@[a]\n\t// vfmt on\n\t@[b]\n\tc int = 3 @[c]\n}\n'
	out := vfmt('struct_field_directives_between_attr_groups', source)
	assert out == source, out
	assert out.count('@[a]') == 1, out
	assert out.count('@[b]') == 1, out
	assert vfmt('struct_field_directives_between_attr_groups_twice', out) == out
}

fn test_formatter_formats_leading_attributes_after_completed_directives() {
	declarations := ['@[a] value   int=1+2', '@[a] x, y   int']
	formatted_fields := ['value int = 1 + 2 @[a]', 'x int @[a]\n\ty int @[a]']
	for i, declaration in declarations {
		source := 'struct Completed {\n\tbefore int\n\t// vfmt off\n\t// vfmt on\n\t${declaration}\n}\n'
		want := 'struct Completed {\n\tbefore int\n\t// vfmt off\n\t// vfmt on\n\t${formatted_fields[i]}\n}\n'
		out := vfmt('struct_field_attrs_after_completed_directives_${i}', source)
		assert out == want, out
		assert vfmt('struct_field_attrs_after_completed_directives_${i}_twice', out) == out
	}
}

fn test_formatter_preserves_first_field_attributes_crossing_directives() {
	for attribute in ['@[required]', "@[json: 'value']"] {
		for declaration in ['a   int', 'a, b   int'] {
			for ending in ['\t// vfmt on\n\tc int @[c]\n}\n', '}\n'] {
				source := 'struct First {\n\t${attribute}\n\t// vfmt off\n\t${declaration}\n${ending}'
				out := vfmt('struct_first_field_attribute_directives', source)
				assert out == source, out
				assert out.count(attribute) == 1, out
				assert vfmt('struct_first_field_attribute_directives_twice', out) == out
			}
		}
	}
}

fn test_formatter_normalizes_crlf_in_directive_crossing_field_prefixes() {
	for preceding_field in ['', '\tz int\n'] {
		for declaration in ['a   int', 'a, b   int'] {
			for ending in ['\t// vfmt on\n\tc int @[c]\n}\n', '}\n'] {
				source := 'struct First {\n${preceding_field}\t@[required]\n\t// vfmt off\n\t${declaration}\n${ending}'
				out := vfmt('struct_field_directive_crlf_prefix', source.replace('\n', '\r\n'))
				assert out == source, out
				assert !out.contains('\r'), out
				assert vfmt('struct_field_directive_crlf_prefix_twice', out) == out
			}
		}
	}
}

fn test_formatter_formats_doc_commented_structs_with_pending_header_comments() {
	mut declarations := []string{cap: 256}
	for i in 0 .. 256 {
		declarations << '// Empty${i} is documented.\nstruct Empty${i} {}'
	}
	prefix := declarations.join('\n\n') + '\n\n'
	source := prefix + '// Last is documented.\nstruct /* { header } */ Last {\n\t@[required]\n\t// vfmt off\n\ta   int\n\t// vfmt on\n\tc int @[c]\n}\n'
	for line_ending in ['\n', '\r\n'] {
		out := vfmt('doc_commented_structs_header_comments', source.replace('\n', line_ending))
		assert out.starts_with(prefix), out
		assert out.count('// Last is documented.') == 1, out
		assert out.count('/* { header } */') == 1, out
		assert out.count('struct Last {') == 1, out
		assert out.count('@[required]') == 1, out
		assert out.contains('\n\t@[required]\n\t// vfmt off\n\ta   int\n'), out
		assert reparse_diagnostics('doc_commented_structs_header_comments', out) == 0
		assert vfmt('doc_commented_structs_header_comments_twice', out) == out
	}
}

fn test_formatter_preserves_first_field_directive_attributes_with_header_comments() {
	source := '@[heap]\nstruct /* { header } */ First {\n\t@[required]\n\t// vfmt off\n\ta   int\n\t// vfmt on\n\tc int @[c]\n}\n'
	out := vfmt('struct_first_field_directives_header_comment', source)
	assert out.count('/* { header } */') == 1, out
	assert out.contains('\n\t@[required]\n\t// vfmt off\n\ta   int\n'), out
	assert out.count('@[heap]') == 1, out
	assert out.count('struct First {') == 1, out
	assert vfmt('struct_first_field_directives_header_comment_twice', out) == out
}

fn test_formatter_preserves_directive_attributes_after_comptime_members() {
	for attribute in ['@[required]', "@[json: 'value']"] {
		for declaration in ['a   int', 'a, b   int'] {
			for ending in ['\t// vfmt on\n\tc int @[c]\n}\n', '}\n'] {
				source := 'struct After {\n\t\$if linux {\n\t}\n\t${attribute}\n\t// vfmt off\n\t${declaration}\n${ending}'
				for line_ending in ['\n', '\r\n'] {
					out := vfmt('struct_directive_attrs_after_comptime', source.replace('\n',
						line_ending))
					assert out == source, out
					assert out.count(attribute) == 1, out
					assert vfmt('struct_directive_attrs_after_comptime_twice', out) == out
				}
			}
		}
	}
}

fn test_formatter_keeps_header_line_comments_separate_from_directive_attributes() {
	for header in ['struct First\n\t// header\n{', 'struct First // header\n{',
		'struct // header\nFirst {'] {
		for declaration in ['a   int', 'a, b   int'] {
			for attribute_prefix in [' @[required]\n', '\n\t@[required]\n'] {
				source := '${header}${attribute_prefix}\t// vfmt off\n\t${declaration}\n\t// vfmt on\n\tc int @[c]\n}\n'
				for line_ending in ['\n', '\r\n'] {
					out := vfmt('struct_header_line_comment_directive_attrs', source.replace('\n',
						line_ending))
					assert out.split_into_lines().filter(it.trim_space() == '@[required]').len == 1, out
					assert !out.contains('// header\n\n'), out
					assert out.count('@[required]') == 1, out
					assert out.count('// header') == 1, out
					assert reparse_diagnostics('struct_header_line_comment_directive_attrs', out) == 0
					assert vfmt('struct_header_line_comment_directive_attrs_twice', out) == out
				}
			}
		}
	}
}

fn test_formatter_formats_first_field_after_completed_directives() {
	source := 'struct First {\n\t// vfmt off\n\t// vfmt on\n\t@[required] a, b   int\n}\n'
	want := 'struct First {\n\t// vfmt off\n\t// vfmt on\n\ta int @[required]\n\tb int @[required]\n}\n'
	out := vfmt('struct_first_field_completed_directives', source)
	assert out == want, out
	assert vfmt('struct_first_field_completed_directives_twice', out) == out
}

fn test_formatter_preserves_grouped_fields_crossing_attribute_directives_once() {
	source := 'struct Crossing {\n\tbefore int\n\t@[a]\n\t// vfmt off\n\t// vfmt on\n\tx, y   int\n}\n'
	out := vfmt('struct_grouped_field_attribute_directives', source)
	assert out == source, out
	assert vfmt('struct_grouped_field_attribute_directives_twice', out) == out
}

// Enum members and interface members align their trailing comments the same way.
fn test_formatter_aligns_enum_and_interface_trailing_comments() {
	source := 'enum Stage {\n\tcompile_begin // before\n\tcompile_end   // after\n\tcmd_begin     // before run\n}\n\ninterface Reporter {\n\tsession_start(message string) // at the start\n\tstop()                        // at the end\n}\n'
	out := vfmt('enum_interface_comment_alignment', source)
	assert out == source, out
	assert vfmt('enum_interface_comment_alignment_twice', out) == out
}

// A branch whose body is a single `return`/assignment/jump is as short as an expression body
// and stays on the branch line, instead of being expanded over three lines.
fn test_formatter_keeps_compact_match_branch_statements() {
	source := 'fn pick(a int) int {\n\tmut r := 0\n\tmatch a {\n\t\t1 { return 1 }\n\t\t2 { r = 2 }\n\t\t3 { r++ }\n\t\telse { return 0 }\n\t}\n\treturn r\n}\n'
	out := vfmt('compact_match_branch_statements', source)
	assert out == source, out
	assert vfmt('compact_match_branch_statements_twice', out) == out
}

// A truncated file must be refused rather than formatted: the parser balances the missing
// braces, so printing the result would hand back code the user never wrote.
fn test_formatter_reports_an_unterminated_block() {
	assert reparse_diagnostics('unterminated_block', 'module main\n\nfn main() {\n\tif {\n}\n') > 0
	assert reparse_diagnostics('unterminated_decl', 'module main\n\nfn main() {\n\tx :=\n}\n') > 0
	assert reparse_diagnostics('terminated_block', 'module main\n\nfn main() {\n\tprintln(1)\n}\n') == 0
}

// Formatting is a fixed point: running the formatter over its own output must change nothing.
// This is checked over the whole `vlib/v/fmt/tests` corpus, which covers far more syntax than
// the individual cases above.
fn test_formatter_output_is_a_fixed_point_over_the_fixture_corpus() {
	fixture_dir := os.join_path(@VEXEROOT, 'vlib/v/fmt/tests')
	mut files := os.walk_ext(fixture_dir, '.vv')
	files.sort()
	assert files.len > 0
	mut checked := 0
	for path in files {
		if os.file_name(path).starts_with('json_migrate_') {
			// those fixtures are driven through the migration pass instead
			continue
		}
		source := os.read_file(path) or { continue }
		once := vfmt('fixed_point_${checked}', source)
		twice := vfmt('fixed_point_${checked}_twice', once)
		assert twice == once, os.file_name(path)
		checked++
	}
	assert checked > 100
}

fn test_formatter_preserves_and_aligns_inline_struct_access() {
	source := 'pub struct Foobar {
	aaaaaa int
	mut b int
	pub ccccc int
	pub mut d int
	after int
}
'
	expected := 'pub struct Foobar {
	aaaaaa        int
	mut     b     int
	pub     ccccc int
	pub mut d     int
	after         int
}
'
	out := vfmt('inline_struct_access', source)
	assert out == expected, out
	assert vfmt('inline_struct_access_twice', out) == out
}

fn test_formatter_keeps_sections_with_inline_struct_access() {
	source := 'struct Mixed {
pub:
	a int
	mut b int
	c int
	pub mut d int
mut:
	e int
}
'
	out := vfmt('mixed_inline_struct_access', source)
	assert out.count('pub:') == 1, out
	assert out.count('mut:') == 1, out
	assert out.contains('mut     b'), out
	assert out.contains('pub mut d'), out
	assert vfmt('mixed_inline_struct_access_twice', out) == out
}

fn test_formatter_keeps_inline_access_before_volatile() {
	out := vfmt('inline_access_volatile', 'struct State {
	pub volatile value int
}
')
	assert out.contains('pub     volatile value int'), out
	assert vfmt('inline_access_volatile_twice', out) == out
}

fn test_formatter_keeps_comptime_string_expression_sources() {
	source := "fn main() {\n path := 'GET /users'.all_after(' ')\n \$for segment in path.trim_left('/').split('/') { println(segment) }\n \$for word in 'alpha beta'.fields() { println(word) }\n \$for part in 'a,b;c'.split_any(',;') { println(part) }\n \$if path[1..].starts_with('users') { println(path) }\n}\n"
	out := vfmt('comptime_string_sources', source)
	assert out.contains("\$for segment in path.trim_left('/').split('/') {")
	assert out.contains("\$for word in 'alpha beta'.fields() {")
	assert out.contains("\$for part in 'a,b;c'.split_any(',;') {")
	assert out.contains("path[1..].starts_with('users')"), out
	assert vfmt('comptime_string_sources_twice', out) == out
}

fn test_formatter_keeps_comptime_for_sources() {
	source := "fn main() {\n \$for a in ['a', 'b'] { println(a) }\n \$for b in (Point).fields { println(b) }\n \$for c in Box[map[string]int].fields { println(c) }\n \$for d in Box[[3]int].fields { println(d) }\n \$for e in Pair[[]int, map[string][]int].methods { println(e) }\n}\n"
	out := vfmt('comptime_for_sources', source)
	assert out.contains("\$for a in ['a', 'b'] {"), out
	assert out.contains('\$for b in Point.fields {'), out
	assert out.contains('\$for c in Box[map[string]int].fields {'), out
	assert out.contains('\$for d in Box[[3]int].fields {'), out
	assert out.contains('\$for e in Pair[[]int, map[string][]int].methods {'), out
	assert vfmt('comptime_for_sources_twice', out) == out
}

// format_text must produce byte-identical output to the file path, or a
// filesystem-less caller (like the Emscripten build) silently diverges from
// `v fmt`.
fn test_format_text_matches_file_path() {
	src := 'module main\nfn main() {\nprintln(  1+2  )\n}\n'
	assert format_text(src)! == vfmt('text_matches_file', src)
}

fn test_format_text_is_idempotent() {
	src := 'module main\nfn main() {\nprintln(1 + 2)\n}\n'
	once := format_text(src)!
	assert format_text(once)! == once
}

fn test_format_text_reports_parser_errors() {
	format_text('module main\nfn broken( {') or {
		assert err.msg().contains('main.v:2:12'), err.msg()
		return
	}
	assert false, 'expected a parser error'
}

fn test_parse_text_matches_parse_file() {
	src := 'module main\nfn main() {\nprintln(1)\n}\n'
	mut prefs := pref.new_preferences()
	prefs.is_fmt = true
	mut p := parser.Parser.new(prefs)
	a := p.parse_text('main.v', src)
	assert format(a) == vfmt('text_matches_file_ast', src)
}

fn test_format_text_honors_options() {
	source := "fn main() {\n\ts := 'abc'.str\n}\n"
	assert format_text(source)! == vfmt_with_options('text_default_options', source, FormatOptions{})
	assert format_text_with_options(source, backend: 'js')! == source
	assert format_text_with_options(source, backend: 'js')! == vfmt_with_options('text_js_options',
		source,
		backend: 'js'
	)
	assert format_text(source)! != source
	c_source := 'fn C.convert(value int) int\n'
	assert format_text_with_options(c_source, is_new_int: true)! == 'fn C.convert(value i32) i32\n'
	assert format_text_with_options(c_source, is_new_int: true)! == vfmt_with_options('text_int_options',
		c_source,
		is_new_int: true
	)
}

fn test_format_text_preserves_comments_and_comptime_branches() {
	source := 'module main\n// keep this comment\n\$if windows {\nfn selected() { println( 1 ) }\n} \$else {\nfn selected() { println( 2 ) }\n}\n'
	output := format_text(source)!
	assert output == vfmt('text_comptime_comments', source)
	assert output.contains('// keep this comment')
	assert output.contains('println(1)')
	assert output.contains('println(2)')
	assert format_text(output)! == output
}

fn test_format_text_recovers_after_invalid_input() {
	format_text_with_options('fn broken( {', backend: 'js') or {
		assert err.msg().starts_with('main.v:'), err.msg()
		valid := 'fn main() {}\n'
		assert format_text(valid)! == valid
		assert format_text_with_options(valid, backend: 'js')! == valid
		return
	}
	assert false, 'expected a parser error'
}

fn test_formatter_multiline_parenthesized_condition_with_comments() {
	source := "fn main() {\n one := 1\n two := 2\n three := 3\n if (one == 1 // one is one\n || two == 2) // two is two\n && three == 3 { // three is three\n println('hello')\n }\n}\n"
	formatted := vfmt('commented_parenthesized_condition', source)
	assert reparse_diagnostics('commented_parenthesized_condition', formatted) == 0
	for comment in ['one is one', 'two is two', 'three is three'] {
		assert formatted.count('// ' + comment) == 1
	}
	assert vfmt('commented_parenthesized_condition_again', formatted) == formatted
}

// test_json_migration_expands_long_encode_calls checks that a migrated `json2.encode`
// call too long for one line gets the named arguments one per line, as the formatter
// gives any call, so formatting the result again changes nothing.
fn test_json_migration_expands_long_encode_calls() {
	source := "import json\n\nstruct Config {\n\tname string\n}\n\nfn main() {\n\tconfig_with_a_long_name := Config{\n\t\tname: 'x'\n\t}\n\tprintln(json.encode_pretty(config_with_a_long_name))\n}\n"
	out := vfmt_with_json_migration('long_encode_pretty', source)
	assert out.contains('json2.encode(config_with_a_long_name,\n\t\tprettify:       true\n'), out
	assert vfmt('long_encode_pretty_twice', out) == out
	// A multi-line struct literal argument: the width counts from the call's first line, as
	// call_args_layout_source does, not from the literal's closing line.
	literal := "import json\n\nstruct Response {\n\tstatus string\n}\n\nfn reply() string {\n\treturn json.encode_pretty(Response{\n\t\tstatus: 'ok'\n\t})\n}\n"
	literal_out := vfmt_with_json_migration('long_encode_pretty_literal', literal)
	assert vfmt('long_encode_pretty_literal_twice', literal_out) == literal_out, literal_out
	// Without arguments the options alone push the call past 100 columns.
	empty := 'import json\n\nfn reply() string {\n\treturn json.encode_pretty()\n}\n'
	empty_out := vfmt_with_json_migration('encode_pretty_no_args', empty)
	assert vfmt('encode_pretty_no_args_twice', empty_out) == empty_out, empty_out
}

fn test_formatter_preserves_comptime_block() {
	source := 'fn main() {
	text := $comptime {
		n := 10
		n.str()
	}
	assert text == $comptime { 10.str() }
}
'
	assert vfmt('comptime_block', source) == source
}

fn test_deprecated_type_alias_preserves_distinctness() {
	source := '@[deprecated]\ntype Alias = int\n\ntype Count = distinct int\n'
	assert vfmt('deprecated_type_alias', source) == source
}
