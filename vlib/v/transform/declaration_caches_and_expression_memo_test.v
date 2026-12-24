// vtest batch: allowed
module transform

import os
import v.flat
import v.gen.c as cgen
import v.parser
import v.pref
import v.types

fn test_anonymous_placeholder_queries_keep_exact_ids_and_ignore_module_context() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.skip_generics = true
	t.generic_unresolved_cache = &GenericUnresolvedCache{}
	for module_name in ['one', 'two', 'one'] {
		t.cur_module = module_name
		for text in ['struct', 'main.struct', '[]&?main.struct', 'map[main.struct]string'] {
			assert t.generic_arg_is_unresolved(flat.source_type_id(text)), text
		}
		for text in ['int', 'main.Struct', 'main.struct_value', '[]&main.Struct',
			'map[string]main.Struct'] {
			assert !t.generic_arg_is_unresolved(flat.source_type_id(text)), text
		}
	}
	placeholder := flat.source_type_id('collision.struct')
	mut collision := u32(0)
	for i in 0 .. 4096 {
		id := flat.source_type_id('CollisionType${i}')
		if id & 1023 == placeholder & 1023 {
			collision = id
			break
		}
	}
	assert collision != 0 && collision != placeholder
	for _ in 0 .. 3 {
		assert t.generic_arg_is_unresolved(placeholder)
		assert !t.generic_arg_is_unresolved(collision)
	}
}

fn test_alias_method_negative_index_does_not_hide_a_new_declaration() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.type_aliases.set_id(flat.source_type_id('Alias'), flat.source_type_int)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.collect_alias_methods()
	assert t.resolve_alias_receiver_method(flat.source_type_id('Alias'), 'touch') == none
	tc.fn_param_types['Alias.touch'] = [types.Type(types.int_)]
	tc.fn_ret_types['Alias.touch'] = types.Type(types.void_)
	assert (t.resolve_alias_receiver_method(flat.source_type_id('Alias'), 'touch') or {
		panic('missing alias method')
	}) == 'Alias.touch'
}

// These tests cover the lifecycle of the memoized name lookups: a cached
// negative answer must not survive a later registration, whether that
// registration lands in the transformer table, only in the checker, or in a
// scoped batch worker that is merged back into the master transformer.

fn new_late_registration_transformer(mut a flat.FlatAst, tc &types.TypeChecker) &Transformer {
	mut t := new_transformer(mut a, tc, map[string]bool{})
	t.fn_return_name_cache = unsafe { new_fn_return_name_cache() }
	t.receiver_method_cache = &ReceiverMethodCache{}
	t.cur_module = 'main'
	return t
}

// register_checker_only_signature mirrors generated specializations that are
// published to the checker and the signature log, but not to fn_ret_types.
fn register_checker_only_signature(mut t Transformer, mut tc types.TypeChecker, name string) {
	tc.ensure_private_transform_signatures()
	tc.register_generated_fn_return_type(name, types.Type(types.int_))
	tc.register_generated_fn_param_types(name, []types.Type{})
	t.tc_signature_names_log << name
}

fn test_late_registration_clears_cached_negative_fn_names() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_late_registration_transformer(mut a, &tc)
	for name in ['late_local', 'late_ret', 'late_params'] {
		for _ in 0 .. 2 {
			assert !t.is_known_fn_name(name), name
		}
	}
	t.set_fn_ret_type('late_local', flat.source_type_int)
	tc.register_generated_fn_return_type('late_ret', types.Type(types.int_))
	tc.register_generated_fn_param_types('late_params', []types.Type{})
	for name in ['late_local', 'late_ret', 'late_params'] {
		for _ in 0 .. 2 {
			assert t.is_known_fn_name(name), name
		}
	}
}

fn test_late_registration_clears_cached_receiver_method_misses() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_late_registration_transformer(mut a, &tc)
	foo := flat.source_type_id('Foo')
	for method in ['local', 'checker'] {
		for _ in 0 .. 2 {
			assert t.resolve_receiver_method_for_type(foo, method) == none, method
		}
	}
	// A checker-only registration leaves fn_ret_types untouched, so it must
	// invalidate the cached miss on its own.
	register_checker_only_signature(mut t, mut tc, 'Foo.checker')
	for _ in 0 .. 2 {
		assert t.resolve_receiver_method_for_type(foo, 'checker') or {
			panic('stale miss for checker')
		} == 'Foo.checker'
	}
	t.set_fn_ret_type('Foo.local', flat.source_type_int)
	for method in ['local', 'checker'] {
		for _ in 0 .. 2 {
			assert t.resolve_receiver_method_for_type(foo, method) or { panic('stale miss for ${method}') } == 'Foo.${method}'
		}
	}
}

fn test_late_registration_in_scoped_batch_reaches_master_caches() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_late_registration_transformer(mut a, &tc)
	foo := flat.source_type_id('Foo')
	fn_names := ['batch_local', 'batch_checker']
	methods := ['local', 'checker']
	// The master caches negative answers before the batch runs.
	for _ in 0 .. 2 {
		for name in fn_names {
			assert !t.is_known_fn_name(name), name
		}
		for method in methods {
			assert t.resolve_receiver_method_for_type(foo, method) == none, method
		}
	}
	mut wtc := tc.fork_for_parallel_transform(&a)
	mut w := t.fork_scoped_batch_worker(&a, wtc)
	$if !autofree ? {
		assert voidptr(w.fn_return_name_cache) != voidptr(t.fn_return_name_cache)
		assert voidptr(w.receiver_method_cache) != voidptr(t.receiver_method_cache)
	}
	w.cur_module = 'main'
	// The worker caches the same misses, then registers the names mid-batch.
	for _ in 0 .. 2 {
		for name in fn_names {
			assert !w.is_known_fn_name(name), name
		}
		for method in methods {
			assert w.resolve_receiver_method_for_type(foo, method) == none, method
		}
	}
	w.set_fn_ret_type('batch_local', flat.source_type_int)
	w.set_fn_ret_type('Foo.local', flat.source_type_int)
	register_checker_only_signature(mut w, mut wtc, 'batch_checker')
	register_checker_only_signature(mut w, mut wtc, 'Foo.checker')
	for name in fn_names {
		assert w.is_known_fn_name(name), name
	}
	for method in methods {
		assert w.resolve_receiver_method_for_type(foo, method) or { panic('worker stale miss for ${method}') } == 'Foo.${method}'
	}
	// Until the batch is merged, the master keeps its own view.
	for name in fn_names {
		assert !t.is_known_fn_name(name), name
	}
	t.merge_worker_signatures(w)
	for _ in 0 .. 2 {
		for name in fn_names {
			assert t.is_known_fn_name(name), name
		}
		for method in methods {
			assert t.resolve_receiver_method_for_type(foo, method) or { panic('master stale miss for ${method}') } == 'Foo.${method}'
		}
	}
	// A worker of the next batch starts from the merged signatures.
	wtc2 := tc.fork_for_parallel_transform(&a)
	mut w2 := t.fork_scoped_batch_worker(&a, wtc2)
	w2.cur_module = 'main'
	for name in fn_names {
		assert w2.is_known_fn_name(name), name
	}
	for method in methods {
		assert w2.resolve_receiver_method_for_type(foo, method) or { panic('next batch miss for ${method}') } == 'Foo.${method}'
	}
}

fn test_late_checker_only_registration_in_scoped_batch_reaches_master_caches() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_late_registration_transformer(mut a, &tc)
	foo := flat.source_type_id('Foo')
	for _ in 0 .. 2 {
		assert !t.is_known_fn_name('batch_only_checker')
		assert t.resolve_receiver_method_for_type(foo, 'only_checker') == none
	}
	// The worker publishes through the checker only, so neither the worker nor
	// the merge grows fn_ret_types.
	mut wtc := tc.fork_for_parallel_transform(&a)
	mut w := t.fork_scoped_batch_worker(&a, wtc)
	w.cur_module = 'main'
	assert w.resolve_receiver_method_for_type(foo, 'only_checker') == none
	fn_count := t.fn_ret_types.ids.len
	register_checker_only_signature(mut w, mut wtc, 'batch_only_checker')
	register_checker_only_signature(mut w, mut wtc, 'Foo.only_checker')
	assert w.fn_ret_types.ids.len == fn_count
	assert w.resolve_receiver_method_for_type(foo, 'only_checker') or {
		panic('worker stale miss for only_checker')
	} == 'Foo.only_checker'
	t.merge_worker_signatures(w)
	assert t.fn_ret_types.ids.len == fn_count
	for _ in 0 .. 2 {
		assert t.is_known_fn_name('batch_only_checker')
		assert t.resolve_receiver_method_for_type(foo, 'only_checker') or {
			panic('master stale miss for only_checker')
		} == 'Foo.only_checker'
	}
}

fn test_late_registration_cached_answers_follow_module_switches() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_late_registration_transformer(mut a, &tc)
	foo := flat.source_type_id('Foo')
	assert t.resolve_receiver_method_for_type(foo, 'switch') == none
	t.cur_module = 'other'
	assert t.resolve_receiver_method_for_type(foo, 'switch') == none
	t.set_fn_ret_type('Foo.switch', flat.source_type_int)
	t.cur_module = 'main'
	assert t.resolve_receiver_method_for_type(foo, 'switch') or { panic('stale miss after module switch') } == 'Foo.switch'
	// clear_fn_return_name_cache drops the direct-mapped front, but positive
	// answers must still be served from the backing entries afterwards.
	t.clear_fn_return_name_cache()
	assert t.resolve_receiver_method_for_type(foo, 'switch') or { panic('lost entry after clear') } == 'Foo.switch'
	assert t.is_known_fn_name('Foo.switch')
}

fn test_missed_call_retries_after_its_result_type_is_refreshed() {
	mut a := flat.FlatAst.new()
	a.add_val(.file, 'main.v')
	a.add_val(.module_decl, 'main')
	mut fn_node := flat.Node{ kind: .fn_decl, value: 'factory', typ: flat.source_type_id('T') }
	fn_node.set_generic_params(['T'])
	fn_id := a.add_node(fn_node)
	callee := a.add_val(.ident, 'factory')
	start := a.children.len
	a.children << callee
	call := flat.Node{
		kind:           .call
		children_start: start
		children_count: 1
	}
	id := a.add_node(call)
	decl := GenericFnDecl{ id: fn_id, node: fn_node, module: 'main', file: 'main.v', key: 'factory' }
	decls := {
		'factory': decl
	}
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.cur_module = 'main'
	t.cur_file = 'main.v'
	t.ensure_node_module_map()
	t.mark_node_context(id, 'main', 'main.v')
	assert t.node_file_or(int(id), '') == 'main.v'
	assert t.generic_call_specialization(id, call, 'main', decls) == none
	assert t.generic_call_spec_misses[int(id)]
	t.set_node_typ(int(id), flat.source_type_int)
	refreshed := t.a.nodes[int(id)]
	inferred := t.infer_generic_call_args(decl, id, refreshed, 'main') or {
		assert false, 'the refreshed result must make inference succeed'
		return
	}
	assert inferred == [flat.source_type_int]
	mut emitted := GenericFnSpecBoolMap{}
	emitted.set(generic_fn_spec_key('factory', [flat.source_type_int]), true)
	mut recorded := map[int]bool{}
	sites := t.collect_generic_call_sites_after_type_refresh(map[u32]u32{}, decls, []bool{},
		[int(id)], mut emitted, mut recorded)
	assert t.node_file_or(int(id), '') == 'main.v'
	assert sites.len == 1, 'a result-type refresh must retry the missed call'
}

fn test_cloned_inference_cache_preserves_expected_context() {
	mut a := flat.FlatAst.new()
	a.add_val(.file, 'main.v')
	a.add_val(.module_decl, 'main')
	mut factory := flat.Node{ kind: .fn_decl, value: 'factory', typ: flat.source_type_id('T') }
	factory.set_generic_params(['T'])
	fn_id := a.add_node(factory)
	callee := a.add_val(.ident, 'factory')
	start := a.children.len
	a.children << callee
	call := flat.Node{ kind: .call, children_start: start, children_count: 1 }
	first := a.add_node(call)
	second := a.add_node(call)
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.cur_module = 'main'
	t.cur_file = 'main.v'
	t.ensure_node_context_map_capacity()
	t.mark_node_context(first, 'main', 'main.v')
	t.mark_node_context(second, 'main', 'main.v')
	decl := GenericFnDecl{ id: fn_id, node: factory, module: 'main', file: 'main.v', key: 'factory' }
	decls := {
		'factory': decl
	}
	t.expected_expr_node = int(first)
	t.expected_expr_type = flat.source_type_id('int')
	_, first_args := t.cached_generic_call_specialization(first, call, 'main', decls) or { panic('no int inference') }
	assert first_args == [flat.source_type_id('int')]
	t.expected_expr_node = int(second)
	t.expected_expr_type = flat.source_type_string
	_, uncached_args := t.generic_call_specialization(second, call, 'main', decls) or { panic('no string inference') }
	assert uncached_args == [flat.source_type_string]
	_, cached_args := t.cached_generic_call_specialization(second, call, 'main', decls) or { panic('no cached string inference') }
	assert cached_args == uncached_args
}

fn test_missed_call_retries_when_expected_return_context_becomes_known() {
	mut a := flat.FlatAst.new()
	a.add_val(.file, 'main.v')
	a.add_val(.module_decl, 'main')
	mut factory := flat.Node{ kind: .fn_decl, value: 'factory', typ: flat.source_type_id('T') }
	factory.set_generic_params(['T'])
	fn_id := a.add_node(factory)
	callee := a.add_val(.ident, 'factory')
	start := a.children.len
	a.children << callee
	call := flat.Node{ kind: .call, children_start: start, children_count: 1 }
	id := a.add_node(call)
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.cur_module = 'main'
	t.cur_file = 'main.v'
	t.ensure_node_context_map_capacity()
	t.mark_node_context(id, 'main', 'main.v')
	decl := GenericFnDecl{ id: fn_id, node: factory, module: 'main', file: 'main.v', key: 'factory' }
	decls := {
		'factory': decl
	}
	assert t.cached_generic_call_specialization(id, call, 'main', decls) == none
	assert t.generic_call_spec_misses[int(id)]
	t.expected_expr_node = int(id)
	t.expected_expr_type = flat.source_type_int
	_, fresh_args := t.generic_call_specialization(id, call, 'main', decls) or {
		panic('expected return context must make inference succeed')
	}
	assert fresh_args == [flat.source_type_int]
	_, retried_args := t.cached_generic_call_specialization(id, call, 'main', decls) or {
		panic('the recorded miss must be retried when context changes')
	}
	assert retried_args == fresh_args
}

fn test_cloned_inference_preserves_struct_literal_fields() {
	mut a := flat.FlatAst.new()
	a.add_val(.file, 'main.v')
	a.add_val(.module_decl, 'main')
	param := a.add_node(flat.Node{ kind: .param, value: 'p', typ: flat.source_type_id('Box[T]') })
	fn_start := a.children.len
	a.children << param
	mut factory := flat.Node{ kind: .fn_decl, value: 'take', children_start: fn_start, children_count: 1 }
	factory.set_generic_params(['T'])
	fn_id := a.add_node(factory)
	callee := a.add_val(.ident, 'take')
	mut calls := []flat.NodeId{}
	for typ in [flat.source_type_int, flat.source_type_string] {
		value := a.add_node(flat.Node{ kind: .ident, value: 'item', typ: typ })
		field_start := a.children.len
		a.children << value
		field := a.add_node(flat.Node{ kind: .field_init, value: 'item', children_start: field_start, children_count: 1 })
		arg_start := a.children.len
		a.children << field
		arg := a.add_node(flat.Node{ kind: .struct_init, value: 'Box', children_start: arg_start, children_count: 1 })
		call_start := a.children.len
		a.children << callee
		a.children << arg
		calls << a.add_node(flat.Node{ kind: .call, children_start: call_start, children_count: 2 })
	}
	mut tc := types.TypeChecker.new(&a)
	tc.structs[flat.source_type_id('Box')] = [types.StructField{ name: 'item', typ: types.Type(types.Unknown{ placeholder: flat.source_type_id('T'), generic: true }) }]
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.cur_module = 'main'
	t.cur_file = 'main.v'
	t.structs[flat.source_type_id('Box')] = StructInfo{ fields: [FieldInfo{ name: 'item', typ: flat.source_type_id('T') }] }
	t.ensure_node_context_map_capacity()
	for id in calls {
		t.mark_node_context(id, 'main', 'main.v')
	}
	decl := GenericFnDecl{ id: fn_id, node: factory, module: 'main', file: 'main.v', key: 'take' }
	decls := {
		'take': decl
	}
	_, first_args := t.cached_generic_call_specialization(calls[0], a.nodes[int(calls[0])], 'main', decls) or { panic('no int inference') }
	assert first_args == [flat.source_type_int]
	_, uncached_args := t.generic_call_specialization(calls[1], a.nodes[int(calls[1])], 'main', decls) or { panic('no string inference') }
	assert uncached_args == [flat.source_type_string]
	_, cached_args := t.cached_generic_call_specialization(calls[1], a.nodes[int(calls[1])], 'main', decls) or { panic('no cached string inference') }
	assert cached_args == uncached_args
}

fn test_cloned_inference_preserves_live_scope_binding() {
	mut a := flat.FlatAst.new()
	a.add_val(.file, 'main.v')
	a.add_val(.module_decl, 'main')
	param := a.add_node(flat.Node{ kind: .param, value: 'p', typ: flat.source_type_id('T') })
	fn_start := a.children.len
	a.children << param
	mut factory := flat.Node{ kind: .fn_decl, value: 'take', children_start: fn_start, children_count: 1 }
	factory.set_generic_params(['T'])
	fn_id := a.add_node(factory)
	callee := a.add_val(.ident, 'take')
	arg := a.add_node(flat.Node{ kind: .ident, value: 'value' })
	call_start := a.children.len
	a.children << callee
	a.children << arg
	call := flat.Node{ kind: .call, children_start: call_start, children_count: 2 }
	first := a.add_node(call)
	second := a.add_node(call)
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.cur_module = 'main'
	t.cur_file = 'main.v'
	t.cloning_generic_fn_depth = 1
	t.ensure_node_context_map_capacity()
	t.mark_node_context(first, 'main', 'main.v')
	t.mark_node_context(second, 'main', 'main.v')
	decl := GenericFnDecl{ id: fn_id, node: factory, module: 'main', file: 'main.v', key: 'take' }
	decls := {
		'take': decl
	}
	t.set_var_type('value', flat.source_type_int)
	_, first_args := t.cached_generic_call_specialization(first, call, 'main', decls) or { panic('no scoped int inference') }
	assert first_args == [flat.source_type_int]
	t.set_var_type('value', flat.source_type_string)
	_, uncached_args := t.generic_call_specialization(second, call, 'main', decls) or { panic('no scoped string inference') }
	assert uncached_args == [flat.source_type_string]
	_, cached_args := t.cached_generic_call_specialization(second, call, 'main', decls) or { panic('no cached scoped string inference') }
	assert cached_args == uncached_args
}

fn numeric_infix_fixture_c(source string, shortcut bool) (string, int) {
	return numeric_infix_fixture_c_for(source, shortcut, false)
}

// numeric_infix_fixture_c_for lowers `source` as a program without generic declarations
// would be, or with `generic_program` as one that has them, where the shortcut is kept to
// the checked source of the function being lowered.
fn numeric_infix_fixture_c_for(source string, shortcut bool, generic_program bool) (string, int) {
	path := os.join_path(os.vtmp_dir(), 'numeric_infix_${os.getpid()}.v')
	os.write_file(path, source) or { panic(err) }
	defer { os.rm(path) or {} }
	mut p := parser.Parser.new(pref.new_preferences())
	mut a := p.parse_file(path)
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	tc.check_semantics()
	assert tc.errors.len == 0, tc.errors.str()
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.skip_generics = shortcut && !generic_program
	t.no_checked_numeric_infix = !shortcut
	t.cur_module = 'main'
	t.cur_file = path
	t.transformed_fns = []bool{len: a.nodes.len}
	t.prepare()
	mut hits := 0
	mut used := map[string]bool{}
	if generic_program {
		// Lowering sets the range of each function in turn; count over all of them.
		t.item_range_lo = 0
		t.item_range_hi = a.nodes.len - 1
	}
	for node in a.nodes {
		if node.kind == .infix && t.checked_numeric_infix_can_skip_handlers(node) {
			hits++
		}
		if node.kind == .fn_decl {
			used[node.value] = true
		}
	}
	t.item_range_lo = -1
	t.item_range_hi = -1
	t.transform_all()
	assert t.monomorph_errors.len == 0, t.monomorph_errors.str()
	mut gen := cgen.FlatGen.new()
	return gen.gen_with_used(a, used, &tc), hits
}

fn test_checked_numeric_infix_preserves_scalar_and_alias_emitted_c() {
	source := 'type Lane = u64
fn scalar(a u64, b u64, shift u32) u64 {
	mut value := (a ^ b) | (a & b)
	value += (a + b) * (a - b)
	value ^= (a / b) % b
	value += (a >> shift) + (a >>> shift) + (a << shift)
	if a < b || a == b || a >= b {
		value += b
	}
	return value
}
fn alias(a Lane, b Lane, values []Lane) Lane {
	return Lane((a ^ b) | (values[0] & values[1]))
}
fn floating(a f64, b f64) f64 {
	return (a + b) * (a - b) / b
}
fn main() {}
'
	actual, hits := numeric_infix_fixture_c(source, true)
	expected, _ := numeric_infix_fixture_c(source, false)
	assert hits >= 10
	assert actual == expected
}

fn test_checked_numeric_infix_covers_checked_functions_of_generic_programs() {
	source := 'type Lane = u64
type Count = int
fn (a Count) + (b Count) Count { return Count(int(a) + int(b) + 7) }
fn scalar(a u64, b u64, shift u32) u64 {
	mut value := (a ^ b) | (a & b)
	value += (a + b) * (a - b)
	if a < b || a == b || a >= b {
		value += b >> shift
	}
	return value
}
fn alias(a Lane, b Lane, values []Lane) Lane {
	return Lane((a ^ b) | (values[0] & values[1]))
}
fn overloaded(a Count, b Count) Count {
	return a + b
}
fn text(a string, b string) bool {
	return a + b == b + a || a < b
}
fn main() {}
'
	actual, hits := numeric_infix_fixture_c_for(source, true, true)
	expected, no_hits := numeric_infix_fixture_c_for(source, false, true)
	assert hits >= 8
	assert no_hits == 0
	assert actual == expected
	assert actual.contains('__internal_symbol_op_Count__plus(')
	assert actual.contains('string__plus(')
}

fn test_checked_numeric_infix_in_generic_programs_requires_checked_item_operands() {
	path := os.join_path(os.vtmp_dir(), 'numeric_infix_item_${os.getpid()}.v')
	os.write_file(path, 'fn add(a int, b int) int {\n\treturn a + b\n}\nfn main() {}\n') or {
		panic(err)
	}
	defer { os.rm(path) or {} }
	mut p := parser.Parser.new(pref.new_preferences())
	mut a := p.parse_file(path)
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	tc.check_semantics()
	assert tc.errors.len == 0, tc.errors.str()
	checked_nodes := a.nodes.len
	mut infix_id := -1
	for i, node in a.nodes {
		if node.kind == .infix && node.op == .plus {
			infix_id = i
		}
	}
	assert infix_id >= 0
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.skip_generics = false
	t.cur_module = 'main'
	t.cur_file = path
	// No function is being lowered.
	assert !t.checked_numeric_infix_can_skip_handlers(a.nodes[infix_id])
	t.item_range_lo = 0
	t.item_range_hi = checked_nodes - 1
	assert t.checked_numeric_infix_can_skip_handlers(a.nodes[infix_id])
	// A self-build may skip handlers only for the original checked range,
	// including when generic specialization is disabled.
	t.building_v = true
	t.skip_generics = true
	assert t.checked_numeric_infix_can_skip_handlers(a.nodes[infix_id])
	t.item_range_lo = checked_nodes
	assert !t.checked_numeric_infix_can_skip_handlers(a.nodes[infix_id])
	t.building_v = false
	t.skip_generics = false
	// The operands belong to another function.
	t.item_range_lo = checked_nodes
	t.item_range_hi = checked_nodes
	assert !t.checked_numeric_infix_can_skip_handlers(a.nodes[infix_id])
	// A copy made after checking, as a specialized clone is, was never typed.
	source_infix := a.nodes[infix_id]
	lhs := a.add_val(.ident, 'a')
	rhs := a.add_val(.ident, 'b')
	start := a.children.len
	a.children << [lhs, rhs]
	copy_id := a.add_node(flat.Node{
		kind:           .infix
		op:             source_infix.op
		children_start: start
		children_count: 2
	})
	tc.register_synth_type(lhs, types.Type(types.int_))
	tc.register_synth_type(rhs, types.Type(types.int_))
	t.item_range_lo = 0
	t.item_range_hi = a.nodes.len - 1
	assert !t.checked_numeric_infix_can_skip_handlers(a.nodes[int(copy_id)])
	t.skip_generics = true
	assert t.checked_numeric_infix_can_skip_handlers(a.nodes[int(copy_id)])
	t.skip_generics = false
	t.no_checked_numeric_infix = true
	t.item_range_hi = checked_nodes - 1
	assert !t.checked_numeric_infix_can_skip_handlers(a.nodes[infix_id])
}

fn test_checked_numeric_infix_preserves_alias_operator_and_index_lowering() {
	source := 'type Count = int
fn (a Count) + (b Count) Count { return Count(int(a) + int(b) + 7) }
fn (a Count) == (b Count) bool { return int(a) % 10 == int(b) % 10 }
fn (a Count) < (b Count) bool { return int(a) % 10 < int(b) % 10 }
fn overloaded(a Count, b Count, values []Count) Count {
	mut value := a + b
	value += values[0] + values[1]
	if a != b || values[0] >= values[1] || a <= b {
		value = b + a
	}
	return value
}
fn main() {}
'
	actual, _ := numeric_infix_fixture_c(source, true)
	expected, _ := numeric_infix_fixture_c(source, false)
	assert actual == expected
	assert actual.contains('__internal_symbol_op_Count__plus(')
	assert actual.contains('__internal_symbol_op_Count__eq(')
	assert actual.contains('__internal_symbol_op_Count__lt(')
}

fn test_checked_numeric_infix_preserves_value_branches_and_wide_operations() {
	source := 'fn value(a int) int { return a }
fn branching(a int, b int) int {
	return value(a) + (if b > 0 { value(b) } else { value(-b) })
}
fn wide(a u128, b u64, c i128) u128 {
	return a + u128(b) + u128(c)
}
fn main() {}
'
	actual, _ := numeric_infix_fixture_c(source, true)
	expected, _ := numeric_infix_fixture_c(source, false)
	assert actual == expected
	assert actual.contains('__v_u128_')
}

fn test_checked_numeric_infix_requires_ordinary_checked_operands() {
	mut a := flat.FlatAst.new()
	lhs := a.add_val(.ident, 'lhs')
	rhs := a.add_val(.ident, 'rhs')
	start := a.children.len
	a.children << [lhs, rhs]
	id := a.add_node(flat.Node{ kind: .infix, op: .plus, children_start: start, children_count: 2 })
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.skip_generics = true
	assert !t.checked_numeric_infix_can_skip_handlers(a.nodes[int(id)])
	for typ in [types.Type(types.u128_), types.Type(types.i128_),
		types.Type(types.Pointer{ base_type: types.Type(types.int_) }),
		types.Type(types.Array{ elem_type: types.Type(types.int_) }),
		types.Type(types.OptionType{ base_type: types.Type(types.int_) })] {
		tc.register_synth_type(lhs, typ)
		tc.register_synth_type(rhs, typ)
		assert !t.checked_numeric_infix_can_skip_handlers(a.nodes[int(id)])
	}
	tc.register_synth_type(lhs, types.Type(types.int_))
	tc.register_synth_type(rhs, types.Type(types.int_))
	assert t.checked_numeric_infix_can_skip_handlers(a.nodes[int(id)])
	t.skip_generics = false
	assert !t.checked_numeric_infix_can_skip_handlers(a.nodes[int(id)])
	t.skip_generics = true
	t.building_v = true
	assert !t.checked_numeric_infix_can_skip_handlers(a.nodes[int(id)])
	t.building_v = false
	t.validating_generic_spec = true
	assert !t.checked_numeric_infix_can_skip_handlers(a.nodes[int(id)])
	t.validating_generic_spec = false
	t.cur_fn_is_generic = true
	assert !t.checked_numeric_infix_can_skip_handlers(a.nodes[int(id)])
	t.cur_fn_is_generic = false
	t.active_generic_params = ['T']
	assert !t.checked_numeric_infix_can_skip_handlers(a.nodes[int(id)])
	t.active_generic_params = []string{}
	t.active_specialization_args = flat.TypeTextList.from_names(['int'])
	assert !t.checked_numeric_infix_can_skip_handlers(a.nodes[int(id)])
	t.active_specialization_args = flat.TypeTextList{}
	t.smartcast_stack = [SmartcastContext{}]
	assert !t.checked_numeric_infix_can_skip_handlers(a.nodes[int(id)])
}

fn test_checked_numeric_infix_recovers_index_alias_overrides_from_raw_element_type() {
	mut a := flat.FlatAst.new()
	base := a.add_val(.ident, 'values')
	index := a.add_val(.int_literal, '0')
	index_start := a.children.len
	a.children << [base, index]
	lhs := a.add_node(flat.Node{ kind: .index, children_start: index_start, children_count: 2 })
	rhs := a.add_val(.ident, 'other')
	start := a.children.len
	a.children << [lhs, rhs]
	id := a.add_node(flat.Node{ kind: .infix, op: .plus, children_start: start, children_count: 2 })
	mut tc := types.TypeChecker.new(&a)
	tc.type_aliases.set_id(flat.source_type_id('Count'), flat.source_type_int)
	// A flattened index sidecar alone must not hide a declared alias operator.
	tc.register_synth_type(lhs, types.Type(types.int_))
	tc.register_synth_type(rhs, types.Type(types.int_))
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.skip_generics = true
	t.cur_module = 'main'
	t.set_var_type_with_raw('values', flat.source_type_id('[]int'), flat.source_type_id('[]Count'))
	t.fn_ret_types.set_id('Count.+', flat.source_type_id('Count'))
	t.fn_ret_types.set_id('Count.==', flat.source_type_bool)
	t.fn_ret_types.set_id('Count.<', flat.source_type_bool)
	for op in [flat.Op.plus, .eq, .ne, .lt, .gt, .le, .ge] {
		a.nodes[int(id)].op = op
		assert flat.source_type_name(t.operator_alias_type_for_operand(lhs, op) or { u32(0) }) == 'Count'
		assert !t.checked_numeric_infix_can_skip_handlers(a.nodes[int(id)])
	}
	// The existing struct path dispatches on LHS, but the conservative shortcut
	// also keeps a RHS alias on that path instead of assuming scalar arithmetic.
	a.nodes[int(id)].op = .plus
	a.children[start] = rhs
	a.children[start + 1] = lhs
	assert !t.checked_numeric_infix_can_skip_handlers(a.nodes[int(id)])
}

fn test_checked_numeric_infix_keeps_named_annotations_and_casts_on_operator_path() {
	mut a := flat.FlatAst.new()
	lhs := a.add_val(.ident, 'lhs')
	rhs := a.add_val(.ident, 'rhs')
	start := a.children.len
	a.children << [lhs, rhs]
	id := a.add_node(flat.Node{ kind: .infix, op: .plus, children_start: start, children_count: 2 })
	mut tc := types.TypeChecker.new(&a)
	tc.type_aliases.set_id(flat.source_type_id('Count'), flat.source_type_int)
	tc.register_synth_type(lhs, types.Type(types.int_))
	tc.register_synth_type(rhs, types.Type(types.int_))
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.skip_generics = true
	t.cur_module = 'main'
	t.fn_ret_types.set_id('Count.+', flat.source_type_id('Count'))
	assert t.checked_numeric_infix_can_skip_handlers(a.nodes[int(id)])
	// Both textual candidates used by the original alias lookup must survive
	// a primitive sidecar; only builtin annotations are free of nominal lookup.
	a.nodes[int(lhs)].typ = flat.source_type_id('Count')
	assert flat.source_type_name(t.operator_alias_type_for_operand(lhs, .plus) or { u32(0) }) == 'Count'
	assert !t.checked_numeric_infix_can_skip_handlers(a.nodes[int(id)])
	a.nodes[int(lhs)].typ = flat.source_type_int
	assert t.checked_numeric_infix_can_skip_handlers(a.nodes[int(id)])
	a.nodes[int(lhs)].typ = u32(0)
	a.nodes[int(lhs)].kind = .cast_expr
	a.nodes[int(lhs)].set_source_value_id(flat.source_type_id('Count'))
	assert flat.source_type_name(t.operator_alias_type_for_operand(lhs, .plus) or { u32(0) }) == 'Count'
	assert !t.checked_numeric_infix_can_skip_handlers(a.nodes[int(id)])
	a.nodes[int(lhs)].set_source_value_id(flat.source_type_int)
	assert t.checked_numeric_infix_can_skip_handlers(a.nodes[int(id)])
}

fn test_checked_numeric_infix_infers_only_existing_handler_operands() {
	mut a := flat.FlatAst.new()
	literal := a.add_val(.int_literal, '7')
	cast_start := a.children.len
	a.children << literal
	lhs := a.add_node(flat.Node{ kind: .cast_expr, value: 'u64', children_start: cast_start, children_count: 1 })
	rhs := a.add_val(.ident, 'unresolved_rhs')
	start := a.children.len
	a.children << [lhs, rhs]
	id := a.add_node(flat.Node{ kind: .infix, op: .minus, children_start: start, children_count: 2 })
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.skip_generics = true
	// These handlers inspect only LHS, so the shortcut must not resolve RHS.
	for op in [flat.Op.minus, .mul, .div, .mod, .amp, .pipe, .xor, .right_shift, .right_shift_unsigned] {
		a.nodes[int(id)].op = op
		assert t.checked_numeric_infix_can_skip_handlers(a.nodes[int(id)])
		assert tc.expr_type(rhs) == none
	}
	// Addition and comparison inspect both operands and retain the uncertain path.
	for op in [flat.Op.plus, .eq, .ne, .lt, .gt, .le, .ge] {
		a.nodes[int(id)].op = op
		assert !t.checked_numeric_infix_can_skip_handlers(a.nodes[int(id)])
	}
}

fn test_checked_numeric_infix_preserves_mixed_width_and_string_paths() {
	source := 'type Count = int
fn (a Count) - (b Count) Count { return Count(int(a) - int(b) + 13) }
fn mix(a u64, b u128, c i128, shift u32) u128 {
	return (u128(a) - b) ^ (u128(c) >> shift)
}
fn scalar_alias(a int, b Count) int {
	return a - int(b)
}
fn overloaded(a Count, b Count, values []Count) Count {
	return a - b - values[0]
}
fn strings(a string, b string) bool {
	return a + b == b + a || a < b
}
fn main() {}
'
	actual, _ := numeric_infix_fixture_c(source, true)
	expected, _ := numeric_infix_fixture_c(source, false)
	assert actual == expected
	assert actual.contains('__internal_symbol_op_Count__minus(')
	assert actual.contains('string__plus(')
	assert actual.contains('string__lt(')
	assert actual.contains('__v_u128_')
}

fn test_numeric_infix_control_is_set_for_fresh_monomorphize_transformers() {
	previous := os.getenv_opt('V3_NO_CHECKED_NUMERIC_INFIX')
	defer {
		if value := previous {
			os.setenv('V3_NO_CHECKED_NUMERIC_INFIX', value, true)
		} else {
			os.unsetenv('V3_NO_CHECKED_NUMERIC_INFIX')
		}
	}
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	os.setenv('V3_NO_CHECKED_NUMERIC_INFIX', '1', true)
	t := new_transformer(mut a, &tc, map[string]bool{})
	assert t.no_checked_numeric_infix
	w := new_transformer_view(&a, &tc, map[string]bool{})
	assert w.no_checked_numeric_infix
	os.unsetenv('V3_NO_CHECKED_NUMERIC_INFIX')
	enabled := new_transformer(mut a, &tc, map[string]bool{})
	assert !enabled.no_checked_numeric_infix
}

fn test_expansion_type_memo_preserves_estimates_and_does_not_survive_context_changes() {
	saved_disable := os.getenv('V3_NO_NODE_TYPE_MEMO')
	os.unsetenv('V3_NO_NODE_TYPE_MEMO')
	defer {
		if saved_disable.len > 0 {
			os.setenv('V3_NO_NODE_TYPE_MEMO', saved_disable, true)
		}
	}
	mut a := flat.FlatAst.new()
	values := a.add_node(flat.Node{ kind: .ident, value: 'values' })
	key := a.add_node(flat.Node{ kind: .int_literal, value: '0' })
	start := a.children.len
	a.children << values
	a.children << key
	lookup := a.add_node(flat.Node{
		kind:           .index
		children_start: start
		children_count: 2
	})
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	hi := int(lookup) + 1
	large_map := 'map[int][4096][]int'
	for typ in [large_map, '[]int', 'map[int]int', large_map] {
		t.set_var_type('values', flat.source_type_id(typ))
		uncached := t.fn_span_map_expansion_estimate_uncached(0, hi)
		cached := t.fn_span_map_expansion_estimate(0, hi)
		assert cached == uncached
		assert (cached > deferred_map_expansion_threshold) == (typ == large_map)
		assert isnil(t.node_type_memo)
		assert !t.expansion_node_type_memo.active
		assert flat.source_type_name(t.node_type(values)) == typ
	}
	// The read-only analysis also runs while a body memo is active. Its scratch
	// tags must not clear that memo or change the range that the body owns.
	t.begin_node_type_memo(0, hi - 1)
	assert flat.source_type_name(t.node_type(values)) == large_map
	outer_memo := t.node_type_memo
	assert outer_memo.filled[int(values)] != 0
	assert t.fn_span_map_expansion_estimate(0, hi) == t.fn_span_map_expansion_estimate_uncached(0,
		hi)
	assert t.node_type_memo == outer_memo
	assert outer_memo.active
	assert outer_memo.lo == 0 && outer_memo.hi == hi - 1
	assert outer_memo.filled[int(values)] != 0
	assert flat.source_type_name(t.node_type(values)) == large_map
	assert t.fn_span_map_expansion_estimate(hi, hi) == 0
	assert t.node_type_memo == outer_memo && outer_memo.active
	t.end_node_type_memo()
	t.node_type_memo = unsafe { nil }
	// Changing a smartcast after the scan must resolve against the new context,
	// both in ordinary type queries and in the next expansion estimate.
	tc.sum_types.set(flat.source_type_id('Collection'), [large_map, '[]int'])
	t.sum_types.set(flat.source_type_id('Collection'), [large_map, '[]int'])
	t.set_var_type('values', flat.source_type_id('Collection'))
	for variant in [large_map, '[]int', large_map] {
		t.push_smartcast('values', flat.source_type_id(variant), flat.source_type_id('Collection'))
		uncached := t.fn_span_map_expansion_estimate_uncached(0, hi)
		cached := t.fn_span_map_expansion_estimate(0, hi)
		assert cached == uncached
		assert (cached > deferred_map_expansion_threshold) == (variant == large_map)
		assert flat.source_type_name(t.node_type(values)) == variant
		t.pop_smartcast()
		assert flat.source_type_name(t.node_type(values)) == 'Collection'
	}
	// Forks carry the declaration view, while each worker owns its scratch cache.
	worker := t.fork_scan_worker(&tc)
	assert isnil(worker.expansion_node_type_memo)
}

fn test_empty_disabled_function_map_skips_call_and_operator_resolution() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	assert !t.is_disabled_fn_call(flat.NodeId(-1), flat.Node{ kind: .call })
	assert t.disabled_struct_operator_zero_value_expansion_estimate(flat.NodeId(-1),
		flat.Node{ kind: .infix, children_count: 2, op: .plus }) == 0
}

fn test_expansion_memo_setting_is_shared_by_compilation_workers() {
	previous := os.getenv('V3_NO_NODE_TYPE_MEMO')
	os.setenv('V3_NO_NODE_TYPE_MEMO', '1', true)
	defer {
		if previous == '' {
			os.unsetenv('V3_NO_NODE_TYPE_MEMO')
		} else {
			os.setenv('V3_NO_NODE_TYPE_MEMO', previous, true)
		}
	}
	mut a := flat.FlatAst.new()
	a.add_node(flat.Node{ kind: .int_literal, value: '0' })
	mut tc := types.TypeChecker.new(&a)
	mut disabled := new_transformer(mut a, &tc, map[string]bool{})
	os.unsetenv('V3_NO_NODE_TYPE_MEMO')
	worker := disabled.fork_scan_worker(&tc)
	assert !worker.memo_expansion_node_types
	assert disabled.fn_span_map_expansion_estimate(0, 1) == 0
	assert isnil(disabled.expansion_node_type_memo)
	mut enabled := new_transformer(mut a, &tc, map[string]bool{})
	assert enabled.memo_expansion_node_types
	assert enabled.fn_span_map_expansion_estimate(0, 1) == 0
	assert !isnil(enabled.expansion_node_type_memo)
}
