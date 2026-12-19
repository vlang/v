module driver

import os
import v.flat
import v.parser
import v.pref
import v.types

fn test_default_bin_file_strips_backend_source_extension() {
	assert default_bin_file_for_input('foo.c.v') == 'foo'
	assert default_bin_file_for_input('foo.js.v') == 'foo'
	assert default_bin_file_for_input('foo.wasm.v') == 'foo'
	assert default_bin_file_for_input('foo.v') == 'foo'
	assert default_bin_file_for_input('foo.vv') == 'foo'
}

fn test_default_bin_file_for_directory_is_source_adjacent() {
	root := os.join_path(os.temp_dir(), 'v_default_bin_directory_${os.getpid()}')
	source_dir := os.join_path(root, 'app')
	os.rmdir_all(root) or {}
	os.mkdir_all(source_dir)!
	defer {
		os.rmdir_all(root) or {}
	}
	real_source_dir := os.real_path(source_dir)
	assert default_bin_file_for_input(source_dir) == os.join_path_single(real_source_dir, 'app')
}

fn test_profile_optional_arg_recognizes_vv_source() {
	value, consumed := v_profile_optional_arg_value(['-profile', 'fixture.vv', '-o', 'out'], 0, false)
	assert value == '-'
	assert !consumed
}

fn test_default_bin_file_uses_safe_hidden_source_name() {
	assert default_bin_file_for_input('.v') == '.v.out'
	assert default_bin_file_for_input('.vv') == '.vv.out'
	assert default_bin_file_for_input('.vsh') == '.vsh.out'
	assert default_bin_file_for_input(os.join_path('source', '.v')) == os.join_path('source', '.v.out')
	assert default_bin_file_for_input('unsafe\t.v') == 'unsafe_.v.out'
}

fn test_default_bin_file_resolves_source_symlink() {
	$if !windows {
		root := os.join_path(os.temp_dir(), 'v_default_bin_symlink_${os.getpid()}')
		os.rmdir_all(root) or {}
		os.mkdir_all(os.join_path(root, 'source'))!
		os.mkdir_all(os.join_path(root, 'links'))!
		defer {
			os.rmdir_all(root) or {}
		}
		target := os.join_path(root, 'source', 'app.v')
		link := os.join_path(root, 'links', 'app.v')
		os.write_file(target, 'fn main() {}\n')!
		os.symlink(target, link)!
		expected := os.join_path_single(os.dir(os.real_path(target)), 'app')
		assert default_bin_file_for_input(link) == expected
	}
}

fn test_c_executable_bin_file_uses_target_postfix() {
	assert c_executable_bin_file_for_target('app', 'windows', false, false, false) == 'app.exe'
	assert c_executable_bin_file_for_target('app.exe', 'windows', false, false, false) == 'app.exe'
	assert c_executable_bin_file_for_target('app', 'macos', false, false, false) == 'app'
	assert c_executable_bin_file_for_target('library', 'windows', true, false, false) == 'library'
	assert c_executable_bin_file_for_target('unit.o', 'windows', false, true, false) == 'unit.o'
	assert c_executable_bin_file_for_target('source', 'windows', false, false, true) == 'source'
}

fn test_c_compiler_output_name_uses_target_postfix() {
	assert c_compiler_output_name_for_target('windows', false, false, 'app.exe') == 'out.exe'
	assert c_compiler_output_name_for_target('linux', false, false, 'app') == 'out'
	assert c_compiler_output_name_for_target('windows', true, false, 'bin/library.dll') == 'library.dll'
	assert c_compiler_output_name_for_target('linux', true, false, 'bin/library.so') == 'out'
	assert c_compiler_output_name_for_target('windows', false, true, 'unit.o') == 'out.obj'
}

fn scan_implicit_import_source(name string, source string) ImplicitImportScan {
	path := os.join_path(os.temp_dir(), 'v_implicit_import_${name}_${os.getpid()}.v')
	os.write_file(path, source) or { panic(err) }
	defer {
		os.rm(path) or {}
	}
	prefs := pref.new_preferences()
	mut p := parser.Parser.new(prefs)
	a := p.parse_file(path)
	mut scan := ImplicitImportScan{}
	scan_implicit_imports(a, a.nodes.len, mut scan)
	return scan
}

fn test_continued_implicit_scan_reads_its_seeded_imports() {
	path := os.join_path(os.temp_dir(), 'v_implicit_import_continue_${os.getpid()}.v')
	os.write_file(path, '
fn run(f fn () int) int {
	return f()
}

fn use(x int) int {
	return run(fn [x] () int {
		return x
	})
}
') or { panic(err) }
	defer {
		os.rm(path) or {}
	}
	prefs := pref.new_preferences()
	mut p := parser.Parser.new(prefs)
	mut a := p.parse_file(path)
	mut scan := seed_implicit_imports(mut a, false, false)
	assert scan.needs_closure && scan.has_closure
	seeded := a.nodes.len
	// Continuing reads the import the seed added instead of adding it again,
	// and leaves the scan at the end of the tree for the next wave.
	continue_implicit_imports(mut a, mut scan, false, false)
	assert a.nodes.len == seeded
	assert scan.node_idx == a.nodes.len
	assert a.nodes.filter(it.kind == .import_decl && it.value == 'builtin.closure').len == 1
}

fn test_builtin_len_fields_do_not_require_closure_runtime() {
	scan := scan_implicit_import_source('builtin_len', '
fn lengths(s string, values []int, lookup map[string]int, fixed [4]int) int {
	selected := if s.len > 0 { s } else { s }
	return selected.len + values.len + lookup.len + fixed.len
}
')
	assert !scan.needs_closure
}

fn test_custom_len_method_value_requires_closure_runtime() {
	scan := scan_implicit_import_source('custom_len', '
struct Item {}

fn (item Item) len() int {
	return 1
}

fn use(item Item) {
	callback := item.len
	_ = callback
}
')
	assert scan.needs_closure
}

fn test_method_value_on_call_result_requires_closure_runtime() {
	scan := scan_implicit_import_source('call_result_method', '
struct Item {}

fn (item Item) value() int {
	return 1
}

fn make_item() Item {
	return Item{}
}

fn use() {
	callback := make_item().value
	_ = callback
}
')
	assert scan.needs_closure
}

fn test_strings_similarity_len_fields_do_not_require_closure_runtime() {
	path := os.join_path(@VEXEROOT, 'vlib', 'strings', 'similarity.v')
	prefs := pref.new_preferences()
	mut p := parser.Parser.new(prefs)
	a := p.parse_file(path)
	mut scan := ImplicitImportScan{}
	scan_implicit_imports(a, a.nodes.len, mut scan)
	assert !scan.needs_closure
}

fn test_multi_value_declaration_fields_do_not_require_closure_runtime() {
	scan := scan_implicit_import_source('multi_value_fields', '
struct Point {
	x int
}

fn pair() (string, []int) {
	return "a", [1]
}

fn triple() (int, Point, map[string]int) {
	return 1, Point{}, {}
}

fn lengths() int {
	text, values := pair()
	_, point, lookup := triple()
	return text.len + values.len + point.x + lookup.len
}
')
	assert !scan.needs_closure
}

fn test_multi_value_declaration_of_values_fields_do_not_require_closure_runtime() {
	scan := scan_implicit_import_source('multi_value_values', '
fn lengths() int {
	text, values := "a", [1]
	return text.len + values.len
}
')
	assert !scan.needs_closure
}

fn test_multi_value_declaration_of_an_option_fields_do_not_require_closure_runtime() {
	scan := scan_implicit_import_source('multi_value_option', '
fn pair() ?(string, []int) {
	return "a", [1]
}

fn pair_or_error() !(string, []int) {
	return "a", [1]
}

fn lengths() int {
	text, values := pair() or { return 0 }
	more, others := pair_or_error() or { return 0 }
	if guarded, numbers := pair() {
		return guarded.len + numbers.len
	}
	return text.len + values.len + more.len + others.len
}
')
	assert !scan.needs_closure
}

fn test_method_value_on_multi_value_declaration_requires_closure_runtime() {
	scan := scan_implicit_import_source('multi_value_method', '
struct Item {}

fn (item Item) len() int {
	return 1
}

fn pair() (string, Item) {
	return "a", Item{}
}

fn use() {
	_, item := pair()
	callback := item.len
	_ = callback
}
')
	assert scan.needs_closure
}

const implicit_import_item_with_len = '
struct Item {}

fn (item Item) len() int {
	return 1
}

fn pair() (string, []int) {
	return "a", [1]
}
'

// branches_that_do_not_require_closure_runtime returns the names of the pairs of
// branches with which a function does not load the closure runtime.
fn branches_that_do_not_require_closure_runtime(cases map[string][]string) []string {
	mut names := []string{}
	for name, branches in cases {
		scan := scan_implicit_import_source('branches_${name}', implicit_import_item_with_len +
			'
fn use(flag bool, items map[string]Item) {
	if flag {
		${branches[0]}
	} else {
		${branches[1]}
	}
}
')
		if !scan.needs_closure {
			names << name
		}
	}
	return names
}

// Branches of a function may each declare a name: one that they give two types
// is not known, in whatever order they come, and neither is what takes its type.
fn test_name_declared_with_two_types_requires_closure_runtime() {
	text := 'value, _ := pair()
		_ = value.len'
	item := 'value := Item{}
		callback := value.len
		_ = callback'
	item_copied := 'value := Item{}
		copied := value
		callback := copied.len
		_ = callback'
	assert branches_that_do_not_require_closure_runtime({
		'text_first':        [text, item]
		'item_first':        [item, text]
		'copied_text_first': ['value := "a"', item_copied]
		'copied_item_first': [item_copied, 'value := "a"']
	}) == []
}

// And one that a branch declares with a value of a type that is not known here.
fn test_name_declared_with_and_without_a_known_type_requires_closure_runtime() {
	unknown := 'value := items["a"]
		callback := value.len
		_ = callback'
	unknown_copied := 'value := items["a"]
		copied := value
		callback := copied.len
		_ = callback'
	assert branches_that_do_not_require_closure_runtime({
		'text_first':        ['value := "a"', unknown]
		'unknown_first':     [unknown, 'value := "a"']
		'several_first':     ['value, _ := pair()', unknown]
		'several_last':      [unknown, 'value, _ := pair()']
		'copied_text_first': ['value := "a"', unknown_copied]
		'copied_text_last':  [unknown_copied, 'value := "a"']
	}) == []
}

// The names beside it keep their types: the parameters, and what is declared
// from them, whatever the order of the declarations.
fn test_names_beside_one_that_is_not_known_do_not_require_closure_runtime() {
	scan := scan_implicit_import_source('beside_unknown', implicit_import_item_with_len +
		'
fn use(flag bool, text string, items map[string]Item) int {
	if flag {
		value := "a"
		_ = value
	} else {
		value := items["a"]
		_ = value
	}
	first := text
	second := first
	third := second
	_, numbers := pair()
	return text.len + third.len + numbers.len
}
')
	assert !scan.needs_closure
}

// scan_implicit_import_source_after_builtin scans `source` as the code of a user
// that follows `builtin_file`, a source of builtin.
fn scan_implicit_import_source_after_builtin(name string, builtin_file string, source string) ImplicitImportScan {
	path := os.join_path(os.temp_dir(), 'v_implicit_import_${name}_${os.getpid()}.v')
	os.write_file(path, source) or { panic(err) }
	defer {
		os.rm(path) or {}
	}
	prefs := pref.new_preferences()
	mut p := parser.Parser.new(prefs)
	p.parse_file(os.join_path(@VEXEROOT, 'vlib', 'builtin', builtin_file))
	mut a := p.a
	a.user_code_start = a.nodes.len
	p.parse_file(path)
	mut scan := ImplicitImportScan{}
	scan_implicit_imports(a, a.nodes.len, mut scan)
	return scan
}

fn test_number_arithmetic_str_len_field_does_not_require_closure_runtime() {
	scan := scan_implicit_import_source_after_builtin('number_arithmetic', 'int.v', '
fn digits(text string, shift int) int {
	exponent := text.len + shift - 1
	shown := (if exponent < 0 { -exponent } else { exponent }).str()
	scaled := (exponent * shift / 2 % 7).str()
	return shown.len + scaled.len
}
')
	assert !scan.needs_closure
}

fn test_method_value_on_overloaded_operator_result_requires_closure_runtime() {
	scan := scan_implicit_import_source('overloaded_operator', '
struct Vec {
	x int
}

struct Area {
	n int
}

fn (a Area) x() int {
	return a.n
}

fn (a Vec) * (b Vec) Area {
	return Area{a.x * b.x}
}

fn use(a Vec, b Vec) {
	area := a * b
	callback := area.x
	_ = callback
}
')
	assert scan.needs_closure
}

fn test_slice_len_fields_do_not_require_closure_runtime() {
	scan := scan_implicit_import_source('slice_len', '
fn lengths(s string, values []int, fixed [4]int) int {
	head := s[..1]
	tail := values[1..]
	part := fixed[..2]
	return head.len + tail.len + part.len
}
')
	assert !scan.needs_closure
}

fn test_string_concatenation_len_field_does_not_require_closure_runtime() {
	scan := scan_implicit_import_source('concat_len', '
fn joined(a string, b string, fraction bool) int {
	digits := a + b
	text := if fraction { "0." + digits } else { digits + ".0" }
	return digits.len + text.len
}
')
	assert !scan.needs_closure
}

fn test_match_smartcast_fields_do_not_require_closure_runtime() {
	scan := scan_implicit_import_source('match_smartcast', '
struct Separator {
	integer string
	decimal string
}

type SeparatorOptions = string | Separator

fn decimal_of(sep SeparatorOptions) string {
	separator := match sep {
		string {
			Separator{
				integer: sep
			}
		}
		Separator {
			sep
		}
	}
	return separator.decimal
}
')
	assert !scan.needs_closure
}

fn test_method_value_on_match_smartcast_requires_closure_runtime() {
	scan := scan_implicit_import_source('match_smartcast_method', '
struct Separator {
	decimal string
}

fn (s Separator) render() string {
	return s.decimal
}

type SeparatorOptions = string | Separator

fn use(sep SeparatorOptions) {
	separator := match sep {
		string { Separator{} }
		Separator { sep }
	}
	callback := separator.render
	_ = callback
}
')
	assert scan.needs_closure
}

fn test_shared_parameter_and_local_require_sync_runtime() {
	param_scan := scan_implicit_import_source('shared_param', '
struct State {}

fn use(shared state State) {}
')
	assert param_scan.needs_sync

	local_scan := scan_implicit_import_source('shared_local', '
struct State {}

fn main() {
	shared state := State{}
}
')
	assert local_scan.needs_sync
}

fn test_channel_generic_type_arguments_require_sync_runtime() {
	for type_arg in ['chan int', 'int', 'string'] {
		mut p := parser.Parser.new(pref.new_preferences())
		a := p.parse_text('generic_channel.v', 'module main
struct Holder[T] {
	v T
}
fn mk[T]() Holder[T] {
	return Holder[T]{}
}
fn main() {
	q := mk[${type_arg}]()
	println(typeof(q).name)
	println("chan int")
}
')
		assert p.diagnostics.len == 0, p.diagnostics.str()
		needs_sync := type_arg == 'chan int'
		mut scan := ImplicitImportScan{}
		scan_implicit_imports(a, a.nodes.len, mut scan)
		assert scan.needs_sync == needs_sync, type_arg
		flags := implicit_import_file_flags(a, 0, a.nodes.len)
		assert (flags & implicit_file_needs_sync != 0) == needs_sync, type_arg
	}
}

fn test_known_fields_and_call_returns_do_not_require_closure_runtime() {
	scan := scan_implicit_import_source('known_fields', '
type Builder = []u8

struct Info {
	value int
}

enum Kind {
	first
}

fn text() string {
	return "ok"
}

fn inspect(mut builder Builder, info Info) int {
	value := text()
	_ = builder.flags
	_ = info.value
	_ = Kind.first
	return value.len
}
')
	assert !scan.needs_closure
}

fn test_qualified_type_selector_does_not_require_closure_runtime() {
	scan := scan_implicit_import_source('qualified_type', '
import limine

fn use() {
	request := limine.LimineBaseRevision{}
	_ = request
}
')
	assert !scan.needs_closure
}

fn test_imported_constant_selector_does_not_require_closure_runtime() {
	scan := scan_implicit_import_source('imported_constant', '
import stat

fn use() {
	mode := stat.ifdir
	_ = mode
}
')
	assert !scan.needs_closure
}

fn test_generic_method_call_does_not_require_closure_runtime() {
	scan := scan_implicit_import_source('generic_method_call', '
struct Device {}

fn (device Device) read[T](offset u32) T {
	_ = offset
	return T{}
}

fn use(device Device) {
	value := device.read[u8](1)
	_ = value
}
')
	assert !scan.needs_closure
}

fn test_local_shadow_of_import_can_require_closure_runtime() {
	scan := scan_implicit_import_source('local_import_shadow', '
import stat

struct Item {}

fn (item Item) ifdir() int {
	return 1
}

fn use() {
	stat := Item{}
	callback := stat.ifdir
	_ = callback
}
')
	assert scan.needs_closure
}

fn test_synthetic_import_insertion_remaps_declaration_attribute_targets() {
	mut ast := flat.FlatAst.new()
	ast.add_node(flat.Node{
		kind:  .field_decl
		value: 'value'
	})
	struct_id := ast.add_node(flat.Node{
		kind:  .struct_decl
		value: 'Packed'
	})
	ast.add_node(flat.Node{
		kind:  .directive
		value: '@attributes:${int(struct_id)}'
	})
	insert_synthetic_imports(mut ast, [
		SyntheticInsertion{
			pos:  0
			node: flat.Node{
				kind:  .import_decl
				value: 'builtin'
			}
		},
	])
	assert ast.nodes[3].kind == .directive
	assert ast.nodes[3].value == '@attributes:2'
}

fn test_synthetic_import_insertion_reuses_capacity_and_remaps_edges() {
	// Exercise both an existing reservation and growth past a full buffer.
	for capacity in [6, 32] {
		mut ast := flat.FlatAst.new()
		ast.nodes = []flat.Node{cap: capacity}
		for name in ['a', 'b', 'c', 'd', 'e', 'f'] {
			ast.add_node(flat.Node{ kind: .ident, value: name })
		}
		ast.children = [flat.NodeId(0), 1, 2, 3, 4, 5, flat.empty_node]
		ast.nodes[5].typ = flat.source_type_id('[]typeof(__expr_4)')
		ast.nodes[5].children_start = 0
		ast.nodes[5].children_count = i32(ast.children.len)
		ast.user_code_start = 2
		data := ast.nodes.data
		insert_synthetic_imports(mut ast, [
			SyntheticInsertion{ pos: 0, node: flat.Node{ kind: .import_decl, value: 'first' } },
			SyntheticInsertion{ pos: 2, node: flat.Node{ kind: .import_decl, value: 'second' } },
			SyntheticInsertion{ pos: 2, node: flat.Node{ kind: .import_decl, value: 'third' } },
			SyntheticInsertion{ pos: 6, node: flat.Node{ kind: .import_decl, value: 'last' } },
		])
		assert ast.nodes.map(it.value) == ['first', 'a', 'b', 'second', 'third', 'c', 'd', 'e',
			'f', 'last']
		assert ast.children == [flat.NodeId(1), 2, 5, 6, 7, 8, flat.empty_node]
		assert flat.source_type_name(ast.nodes[8].typ) == '[]typeof(__expr_7)'
		assert ast.nodes[8].children_start == 0
		assert ast.nodes[8].children_count == ast.children.len
		assert ast.user_code_start == 5
		assert ast.text_values[ast.text_values.len - 4..] == ['first', 'second', 'third', 'last']
		if capacity == 32 {
			assert ast.nodes.data == data
			assert ast.nodes.cap == capacity
		}
		// A later import wave must retain the same reservation as well.
		grown_data := ast.nodes.data
		insert_synthetic_imports(mut ast, [
			SyntheticInsertion{ pos: 10, node: flat.Node{ kind: .import_decl, value: 'next' } },
		])
		assert ast.nodes.data == grown_data
		assert ast.nodes.last().value == 'next'
	}
}

fn test_synthetic_import_insertion_preserves_file_index_and_import_order() {
	root := os.join_path(os.vtmp_dir(), 'v_synthetic_file_index_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	first := os.join_path(root, 'first.v')
	second := os.join_path(root, 'second.v')
	os.write_file(first, 'module first\nimport math\nfn first() {}\n')!
	os.write_file(second, 'module second\nimport strings\nfn second() {}\n')!
	mut p := parser.Parser.new(pref.new_preferences())
	p.parse_file(first)
	mut ast := p.parse_file(second)
	assert p.diagnostics.len == 0
	boundary := ast.file_node_ids[2]
	insert_synthetic_imports(mut ast, [
		SyntheticInsertion{ pos: boundary, node: sync_import_node() },
		SyntheticInsertion{ pos: boundary, node: embed_file_import_node() },
		SyntheticInsertion{ pos: ast.nodes.len, node: closure_import_node() },
	])
	assert ast.file_node_ids.len == 4
	assert !ast.file_index_incomplete
	assert ast.file_node_ids[2] == boundary + 2
	for pair in 0 .. 2 {
		marker := ast.nodes[ast.file_node_ids[pair * 2]]
		trailing := ast.nodes[ast.file_node_ids[pair * 2 + 1]]
		assert marker.kind == .file && trailing.kind == .file
		assert marker.value == trailing.value
	}
	for region in [0, boundary] {
		mut expected := []i32{}
		for i in region .. ast.nodes.len {
			if ast.nodes[i].kind in [.file, .module_decl, .import_decl] {
				expected << i
			}
		}
		actual, _ := collect_import_scan_ids(ast, region, if region == 0 { 0 } else { 2 })
		assert actual == expected
	}
	defer { ast.free_parents() }
	mut indexed := types.TypeChecker.new(ast)
	indexed.collect(ast)
	ast.file_index_incomplete = true
	mut scanned := types.TypeChecker.new(ast)
	scanned.collect(ast)
	assert indexed.top_level_idx == scanned.top_level_idx
	assert indexed.file_imports == scanned.file_imports
	assert indexed.file_imports['${first}\nsync'] == 'sync'
	assert indexed.file_imports['${first}\nembed_file'] == 'v.embed_file'
	assert indexed.file_imports['${second}\n${closure_runtime_import_alias}'] == 'builtin.closure'
}

fn test_file_index_gap_preserves_bundle_file_context() {
	root := os.join_path(os.vtmp_dir(), 'v_file_index_gap_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	mut p := parser.Parser.new(pref.new_preferences())
	for name in ['first', 'bundle', 'last'] {
		path := os.join_path(root, '${name}.v')
		os.write_file(path, 'module ${name}\nimport math as m\nfn ${name}() {}\n')!
		p.parse_file(path)
	}
	mut ast := p.a
	defer { ast.free_parents() }
	assert p.diagnostics.len == 0
	// A synthesized bundle may have complete file nodes but no indexed pair.
	ast.file_node_ids = [ast.file_node_ids[0], ast.file_node_ids[1], ast.file_node_ids[4],
		ast.file_node_ids[5]]
	mut indexed := types.TypeChecker.new(ast)
	indexed.collect(ast)
	ast.file_index_incomplete = true
	mut scanned := types.TypeChecker.new(ast)
	scanned.collect(ast)
	assert indexed.top_level_idx == scanned.top_level_idx
	assert indexed.file_imports == scanned.file_imports
	for name in ['first', 'bundle', 'last'] {
		path := os.join_path(root, '${name}.v')
		assert indexed.file_imports['${path}\nm'] == 'math'
		assert '${name}.${name}' in indexed.fn_ret_types
	}
}

fn test_closure_prepass_preserves_remaining_implicit_import_flags() {
	for capturing_literal in [false, true] {
		mut a := flat.FlatAst.new()
		if capturing_literal {
			capture := a.add_val(.ident, 'captured')
			start := a.begin_children()
			a.add_child(capture)
			a.add_node(flat.Node{
				kind:           .fn_literal
				children_start: start
				children_count: 1
			})
		} else {
			a.add(.lambda_expr)
		}
		a.add_node(sync_import_node())
		a.add_node(embed_file_import_node())
		a.add_node(closure_import_node())
		a.add_node(debugger_import_node())
		a.add_node(overflow_import_node())
		a.add(.lock_expr)
		a.add_val(.struct_init, 'embed_file.EmbedFileData')
		a.add(.debugger_stmt)
		mut scan := ImplicitImportScan{}
		scan_implicit_imports(&a, a.nodes.len, mut scan)
		assert scan.node_idx == a.nodes.len
		assert scan.needs_closure && scan.has_closure
		assert scan.needs_sync && scan.has_sync
		assert scan.needs_embed && scan.has_embed_import
		assert scan.needs_debugger && scan.has_debugger
		assert scan.has_overflow
	}
}
