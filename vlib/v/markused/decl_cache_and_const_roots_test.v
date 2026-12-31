// vtest batch: allowed
module markused

import os
import v.flat
import v.parser
import v.pref
import v.types

fn checked_entry_files(name string, files map[string]string) (&flat.FlatAst, &types.TypeChecker) {
	root := os.join_path(os.vtmp_dir(), 'v_markused_entry_${name}_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	mut paths := []string{}
	for rel, source in files {
		path := os.join_path(root, rel)
		os.mkdir_all(os.dir(path)) or { panic(err) }
		os.write_file(path, source) or { panic(err) }
		paths << path
	}
	paths.sort()
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_files(paths)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := types.TypeChecker.new(a)
	tc.enable_globals = true
	tc.collect(a)
	for path in paths {
		tc.diagnostic_files[path] = true
	}
	tc.check_semantics()
	assert tc.errors.len == 0, tc.errors.str()
	return a, &tc
}

fn checked_entry_source(name string, source string) (&flat.FlatAst, &types.TypeChecker) {
	return checked_entry_files(name, {
		'main.v': source
	})
}

fn entry_node(mut a flat.FlatAst, node flat.Node, children []flat.NodeId) flat.NodeId {
	start := a.begin_children()
	for child in children {
		a.add_child(child)
	}
	return a.add_node(flat.Node{
		...node
		children_start: start
		children_count: flat.child_count(children.len)
	})
}

fn test_reachable_const_exprs_follows_references_once_and_skips_unknown_names() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	second_expr := a.add_val(.int_literal, '7')
	second_ref := a.add_val(.ident, 'second')
	one := a.add_val(.int_literal, '1')
	first_expr := entry_node(mut a, flat.Node{
		kind:  .infix
		value: '+'
	}, [second_ref, one])
	for name, expr_id in {
		'first':  first_expr
		'second': second_expr
		'alias':  first_expr
	} {
		tc.const_exprs[name] = expr_id
		tc.const_modules[name] = 'main'
	}
	first_root := a.add_val(.ident, 'first')
	alias_root := a.add_val(.ident, 'alias')
	missing_root := a.add_val(.ident, 'missing')
	roots := [first_root, alias_root, missing_root]
	got := reachable_const_exprs(&a, &tc, roots, ['main', 'main', 'main'], ['main.v', 'main.v',
		'main.v'])
	// `alias` shares the initializer of `first`, so it is returned once, while the
	// unknown root contributes nothing.
	assert got == [first_expr, second_expr]
}

fn test_reachable_const_exprs_keeps_qualified_selector_references() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	answer_expr := a.add_val(.int_literal, '42')
	tc.const_exprs['dep.answer'] = answer_expr
	tc.const_modules['dep.answer'] = 'dep'
	dep := a.add_val(.ident, 'dep')
	selector := entry_node(mut a, flat.Node{
		kind:  .selector
		value: 'answer'
	}, [dep])
	assert reachable_const_exprs(&a, &tc, [selector], ['main'], ['main.v']) == [answer_expr]
}

fn test_reachable_const_exprs_stops_at_the_shortest_root_list() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	first_expr := a.add_val(.int_literal, '1')
	second_expr := a.add_val(.int_literal, '2')
	tc.const_exprs['first'] = first_expr
	tc.const_exprs['second'] = second_expr
	first_root := a.add_val(.ident, 'first')
	second_root := a.add_val(.ident, 'second')
	roots := [first_root, second_root]
	assert reachable_const_exprs(&a, &tc, roots, ['main'], ['main.v']) == [first_expr]
	assert reachable_const_exprs(&a, &tc, roots, ['main', 'main'], []) == []
}

fn test_decl_cache_reuses_the_scan_until_the_ast_changes() {
	mut a, tc := checked_entry_source('cache', 'module main
fn helper() int { return 1 }
fn main() { println(helper()) }
')
	mut cache := new_markused_decl_cache()
	assert !cache.is_unscoped()
	assert !cache.ready
	first, first_generic := mark_used_with_generic_usage_cached(a, tc, cache)
	assert cache.ready
	assert cache.matches(a, tc)
	assert first['helper']
	second, second_generic := mark_used_with_generic_usage_cached(a, tc, cache)
	assert second == first
	assert second_generic == first_generic
	// A new node invalidates the cached indexes; the next pass rebuilds them and
	// still reaches the same declarations.
	a.nodes << flat.Node{
		kind:  .int_literal
		value: '0'
	}
	assert !cache.matches(a, tc)
	third, third_generic := mark_used_with_generic_usage_cached(a, tc, cache)
	assert third == first
	assert third_generic == first_generic
	assert cache.matches(a, tc)
	full, full_generic := mark_used_with_generic_usage_full_runtime_cached(a, tc, cache)
	assert full['helper']
	assert full_generic == first_generic
	cached, _ := mark_used_for_cache_with_generic_usage_cached(a, tc, []string{}, {
		'main': true
	}, cache)
	assert cached['helper']
	without := mark_used_for_cache_without_generic_detection(a, tc, []string{}, {
		'main': true
	})
	assert without['helper']
	cache.release()
	assert !cache.ready
}

fn test_unscoped_decl_cache_keeps_ast_indexes_in_the_caller_arena() {
	mut a, tc := checked_entry_source('unscoped', 'module main
struct Item {}
fn (item Item) read() int { return 1 }
fn main() { println(Item{}.read()) }
')
	mut cache := new_unscoped_markused_decl_cache()
	assert cache.is_unscoped()
	files := a.nodes.filter(it.kind == .file).map(it.value)
	first, _ := mark_used_for_tests_with_generic_usage_cached(a, tc, files, cache)
	assert first['Item.read']
	assert cache.matches(a, tc)
	assert cache.keeps_ast_indexes(a, tc)
	second, _ := mark_used_for_tests_with_generic_usage_cached(a, tc, files, cache)
	assert second == first
	cache.release()
	assert !cache.ready
	assert !cache.keeps_ast_indexes(a, tc)
}

fn test_full_runtime_library_bodies_keep_helpers_dropped_for_literal_output() {
	a, tc := checked_entry_source('full_runtime', 'module main
fn main() {
	println("hello")
}
')
	ordinary := mark_used(a, tc)
	assert !ordinary['f32.str']
	mut full_tc := tc
	full, _ := mark_used_checking_library_bodies_full_runtime(a, mut full_tc, false)
	assert full['f32.str']
}

fn test_generic_usage_detection_follows_comparison_operators() {
	declarations := 'module main
struct Version {
	n int
}
struct Release {
	version Version
}
struct Box[T] {
	value T
}
fn show[T](value T) string {
	return "show \${value}"
}
fn same_text(a Version, b Version) bool {
	return show(a.n) == show(b.n)
}
fn (a Box[T]) == (b Box[T]) bool {
	return a.value == b.value
}
'
	generic_equal := 'fn (a Version) == (b Version) bool {
	return same_text(a, b)
}
'
	generic_less := 'fn (a Version) < (b Version) bool {
	return show(a.n) < show(b.n)
}
'
	plain_equal := 'fn (a Version) == (b Version) bool {
	return a.n == b.n
}
'
	for i, case in [
		[generic_equal, 'println(Version{1} in [Version{1}])', 'true'],
		[generic_equal, 'println([Version{1}].contains(Version{1}))', 'true'],
		[generic_equal, 'println(Release{Version{1}} == Release{Version{1}})', 'true'],
		[generic_less, 'mut versions := [Version{2}, Version{1}]
	versions.sort()', 'true'],
		[plain_equal, 'println(Version{1} in [Version{1}])', 'false'],
	] {
		a, tc := checked_entry_source('comparison_operator_${i}', declarations + case[0] +
			'fn main() {\n\t' + case[1] + '\n}\n')
		_, uses_generics := mark_used_with_generic_usage(a, tc)
		assert uses_generics.str() == case[2], case[1]
	}
}

fn test_generic_usage_detection_follows_generic_struct_fields() {
	a, tc := checked_entry_source('generic_detection', 'module main
struct Box[T] {
	value T
}
fn identity[T](value T) T {
	return value
}
fn main() {
	box := Box[int]{value: identity(7)}
	println(box.value)
}
')
	_, uses_generics := mark_used_with_generic_usage(a, tc)
	assert uses_generics
	plain, plain_tc := checked_entry_source('non_generic_detection', 'module main
fn helper() int {
	return 1
}
fn main() {
	println(helper())
}
')
	_, plain_uses_generics := mark_used_with_generic_usage(plain, plain_tc)
	assert !plain_uses_generics
}

fn test_generic_usage_detection_counts_loops_that_transform_unrolls() {
	declarations := 'module main
struct Command {}
struct Amount {
	n int
}
enum Color {
	red
}
struct Holder {
	callback fn () = fn () {
		$for method in Command.methods {
			Command{}.$method()
		}
	}
}
struct Outer {
	Holder
}
struct Box[T] {
	value T
}
struct Sized {
	size int = Box{value: 4}.value
}
fn show[T](value T) {
	println(value)
}
fn (c Command) run() {
	show(1)
}
fn (a Amount) str() string {
	show(1)
	return "amount"
}
fn unused() {
	$for method in Command.methods {
		Command{}.$method()
	}
}
'
	methods_loop := '$for method in Command.methods {
		Command{}.$method()
	}'
	bodies := {
		'methods':          methods_loop
		'fields':           '$for field in Amount.fields {
		println(field.name)
	}'
		'values':           '$for value in Color.values {
		println(value.name)
	}'
		'default':          'holder := Holder{}
	holder.callback()'
		'embedded_default': 'outer := Outer{}
	outer.callback()'
		'receiver_default': 'Holder{}.callback()'
		'paren_default':    '(Holder{}.callback)()'
		'array_of_default': 'holders := []Holder{len: 1}
	holders[0].callback()'
		'array_receiver':   '[]Holder{len: 1}.clone()[0].callback()'
		'inferred_default': 'println(Sized{}.size)'
	}
	for name, body in bodies {
		a, tc := checked_entry_source('reflected_generic_call_${name}', declarations +
			'fn main() {\n\t' + body + '\n}\n')
		_, uses_generics := mark_used_with_generic_usage(a, tc)
		assert uses_generics, name
	}
	for name in ['methods', 'default'] {
		script, script_tc := checked_entry_source('script_reflected_generic_call_${name}',
			declarations + bodies[name] + '\n')
		_, script_uses_generics := mark_used_with_generic_usage(script, script_tc)
		assert script_uses_generics, name
	}
	for name, body in {
		'plain':            'println("plain")'
		'provided_default': 'holder := Holder{callback: unsafe { nil }}
	println(isnil(holder.callback))'
	} {
		plain, plain_tc := checked_entry_source('unreached_reflected_generic_call_${name}',
			declarations + 'fn main() {\n\t' + body + '\n}\n')
		plain_used, plain_uses_generics := mark_used_with_generic_usage(plain, plain_tc)
		assert !plain_uses_generics, name
		assert !plain_used['Command.run'], name
	}
}

fn test_index_overload_compound_assignment_keeps_operator_methods() {
	a, tc := checked_entry_source('index_overload', 'module main
struct Bag {
mut:
	items []int
}
fn (bag Bag) [] (index int) int {
	return bag.items[index]
}
fn (mut bag Bag) []= (index int, value int) {
	bag.items[index] = value
}
fn main() {
	mut bag := Bag{
		items: [1, 2]
	}
	bag[0] += 3
	println(bag[0])
}
')
	used := mark_used(a, tc)
	assert used['Bag.[]']
	assert used['Bag.[]=']
}

fn test_module_initializers_follow_reachable_modules_and_skip_cleanup_methods() {
	a, tc := checked_entry_files('init_roots', {
		'main.v': 'module main
import dep
fn main() {
	println(dep.value)
}
'
		'dep.v':  'module dep
pub const value = 1
fn init() {
	init_helper()
}
fn init_helper() {}
struct Resource {}
fn (r Resource) cleanup() {
	cleanup_helper()
}
fn cleanup_helper() {}
'
	})
	used := mark_used(a, tc)
	assert used['dep.init']
	assert used['dep.init_helper']
	assert !used['Resource.cleanup']
	assert !used['cleanup_helper']
}

fn test_dump_reaches_the_custom_str_method_of_its_value() {
	declarations := 'module main
struct Version {
	n int
}
struct Release {
	version Version
}
fn show[T](value T) string {
	return "show \${value}"
}
fn (v Version) str() string {
	return show(v.n)
}
fn pair() (Version, int) {
	return Version{1}, 2
}
fn find() ?Version {
	return Version{1}
}
'
	for i, statements in [
		'dump(Version{1})',
		'dump([Version{1}])',
		'dump({"a": Version{1}})',
		'dump(Release{Version{1}})',
		'version := &Version{1}\n\tlink := &version\n\tdump(link)',
		'found := find()\n\tlink := &found\n\tdump(link)',
		'dump(pair())',
		'dump([pair()])',
	] {
		source := declarations + 'fn main() {\n\t${statements}\n}\n'
		a, tc := checked_entry_source('dump_str_${i}', source)
		used, uses_generics := mark_used_with_generic_usage(a, tc)
		assert used['Version.str'], statements
		assert uses_generics, statements
	}
	script_source := declarations + 'version := Version{1}\ndump(version)\n'
	script, script_tc := checked_entry_source('dump_str_script', script_source)
	script_used, script_uses_generics := mark_used_with_generic_usage(script, script_tc)
	assert script_used['Version.str']
	assert script_uses_generics
	silent_source := declarations + 'fn main() {\n\tdump(Version{1})\n}\n'
	silent, mut silent_tc := checked_entry_source('dump_str_silent', silent_source)
	silent_tc.suppress_dump_output = true
	silent_used := mark_used(silent, silent_tc)
	assert !silent_used['Version.str']
}

fn test_exported_functions_are_roots_only_when_listed_for_export() {
	mut a, tc := checked_entry_files('export_roots', {
		'main.v': 'module main
import dep
fn main() {
	println(dep.value)
}
'
		'dep.v':  'module dep
pub const value = 1
pub fn entry() {
	helper()
}
fn helper() {}
'
	})
	plain := mark_used(a, tc)
	assert !plain['dep.entry']
	assert !plain['dep.helper']
	a.export_fn_names['dep.entry'] = 'dep.entry'
	exported := mark_used(a, tc)
	assert exported['dep.entry']
	assert exported['dep.helper']
}

fn test_veb_handler_detection_uses_receiver_and_context_types() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.structs[flat.source_type_id('Context')] = []
	app_param := a.add_node(flat.Node{
		kind: .param
		typ:  flat.source_type_id('&App')
	})
	start := a.begin_children()
	a.add_child(app_param)
	handler_id := a.add_node(flat.Node{
		kind:           .fn_decl
		value:          'App.handler'
		typ:            flat.source_type_id('veb.Result')
		children_start: start
		children_count: 1
	})
	handler := *a.node(handler_id)
	assert markused_fn_returns_veb_result(&tc, handler)
	assert markused_fn_has_receiver_param(&a, handler)
	assert !markused_fn_receiver_type_is_context(&a, handler)
	assert markused_fn_needs_implicit_veb_ctx(&a, &tc, 'main', handler)

	context_param := a.add_node(flat.Node{
		kind: .param
		typ:  flat.source_type_id('&Context')
	})
	context_start := a.begin_children()
	a.add_child(context_param)
	context_handler_id := a.add_node(flat.Node{
		kind:           .fn_decl
		value:          'Context.handler'
		typ:            flat.source_type_id('veb.Result')
		children_start: context_start
		children_count: 1
	})
	context_handler := *a.node(context_handler_id)
	assert markused_fn_receiver_type_is_context(&a, context_handler)
	assert !markused_fn_needs_implicit_veb_ctx(&a, &tc, 'main', context_handler)

	plain_fn := a.add_val(.fn_decl, 'plain')
	assert !markused_fn_returns_veb_result(&tc, *a.node(plain_fn))
	assert !markused_fn_has_receiver_param(&a, *a.node(plain_fn))
}

fn test_script_top_level_statements_follow_branches_globals_and_loops() {
	a, tc := checked_entry_source('script', 'module main

fn start() int {
	return 1
}

fn maybe() ?f64 {
	return none
}

fn scale(value f64) f64 {
	return value * 2
}

__global counter = start()

values := [1, 2]
first := values[0]
ratio := maybe() or { 0.0 }
if counter > 0 {
	println(scale(ratio))
} else {
	println(first)
}
for value in values {
	println(value.str())
}
')
	used := mark_used(a, tc)
	for name in ['start', 'scale', 'int.str'] {
		assert used[name], name
	}
}
